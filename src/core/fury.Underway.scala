                                                                                                  /*
┏━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓
┃                                                                                                  ┃
┃                                 ╭───╮╭───╮                                                       ┃
┃                                 │   ││   │                                                       ┃
┃                                 │   │╰───╯                                                       ┃
┃                                 │   │╭───╮╭───╮╌────╮╭─────────╮                                 ┃
┃                                 │   ││   ││   ╭──╮  ││   ╭─╮   │                                 ┃
┃                                 │   ││   ││   │  ╰──╯│   │ │   │                                 ┃
┃                                 │   ││   ││   │      │   │ │   │                                 ┃
┃                                 │   ││   ││   │      │   ╰─╯   │                                 ┃
┃                                 ╰───╯╰───╯╰───╯      ╰─────╌╰──╯                                 ┃
┃                                                                                                  ┃
┃    LIRA, version 0.1.0.                                                                          ┃
┃    © Copyright 2026 Jon Pretty, Propensive OÜ.                                                   ┃
┃                                                                                                  ┃
┃    The primary distribution site is:                                                             ┃
┃                                                                                                  ┃
┃        https://lira.nexus/                                                                       ┃
┃                                                                                                  ┃
┃    Licensed under the Apache License, Version 2.0 (the "License"); you may not use this file     ┃
┃    except in compliance with the License. You may obtain a copy of the License at                ┃
┃                                                                                                  ┃
┃        https://www.apache.org/licenses/LICENSE-2.0                                               ┃
┃                                                                                                  ┃
┃    Unless required by applicable law or agreed to in writing,  software distributed under the    ┃
┃    License is distributed on an "AS IS" BASIS,  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND,    ┃
┃    either express or implied. See the License for the specific language governing permissions    ┃
┃    and limitations under the License.                                                            ┃
┃                                                                                                  ┃
┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛
                                                                                                  */
package fury

import soundness.*

import java.util.concurrent as juc
import java.util.concurrent.atomic as juca

// The steps this daemon is compiling, by their keys, whichever build each is for. A step's key
// is a digest of everything it is made from (`Caching`), so two builds which ask for one key
// ask for one thing; and where the second asks while the first is still compiling it, it is
// referred to the first: it waits, and is given what the first made and what its compiler
// said, and compiles nothing. So a module which a command and an editor both want, as a file
// of it is saved, is compiled once.
//
// A build claims a key before it compiles it. The first to claim leads: it compiles, and says
// how it ended (`land`), or that it did not get so far (`abandon`). Whatever claims the key in
// the meantime follows, and is told how the leader's compiler is getting on as the leader
// is. A follower whose leader gave up has nothing, and compiles the step for itself.
//
// What was made is in the cache from then on, and is found there. What failed is not: the
// cache keeps nothing of a step which did not compile. So the failures are remembered here,
// the newest of them, for as long as the daemon runs, and a build which asks for a key which
// failed is told what its compiler said without compiling it again. A key is everything the
// compiler was given, so it would say the same. A crash is not remembered, since a compiler
// may crash for want of memory and not for anything it was given.
//
// A build which is stopped (`Halting`) leaves what it claimed. A step's compiler is stopped
// when every build which wanted the step has left it, and not before: a leader which is
// stopped while another build follows it leaves its compiler running for that build.
object Underway:
  // How a step ended, where it was compiled: what its compiler said, what the cache kept of
  // it, and the root of the build it was compiled for, which is where its compiler's notices
  // say its sources are.
  case class Landed(run: Dotty.Run, entry: Optional[Caching.Entry], root: Text)

  private final class Flight(val key: Text, val by: Text):
    // How many builds want what is being compiled: the leader, and each which follows. When
    // none does, the compiler is stopped.
    val wanted: juca.AtomicInteger = juca.AtomicInteger(1)
    val stop: Halting.Stop = Halting.Stop()

    def unwanted(): Unit = if wanted.decrementAndGet() <= 0 then stop.stop()

    private val over: juc.CountDownLatch = juc.CountDownLatch(1)
    private val ending: juca.AtomicReference[Optional[Landed]] = juca.AtomicReference(Unset)
    private val ended: juca.AtomicBoolean = juca.AtomicBoolean(false)

    private val heeding: juc.CopyOnWriteArrayList[Compiler.Progress -> Unit] =
      juc.CopyOnWriteArrayList()

    def heed(listener: Compiler.Progress -> Unit): Unit = heeding.add(listener)

    def advance(progress: Compiler.Progress): Unit =
      heeding.forEach { listener => listener.nn(progress) }

    // The flight is over, as `landed` or with nothing to show; it is over only once.
    def end(landed: Optional[Landed]): Boolean =
      if !ended.compareAndSet(false, true) then false else
        ending.set(landed)
        true

    def release(): Unit = over.countDown()

    // An `Unset` is a null, so what is read here is not said to be anything else.
    def outcome: Optional[Landed] = ending.get match
      case landed: Landed => landed
      case _              => Unset

    def await(): Optional[Landed] =
      over.await()
      outcome

  private val flights: juc.ConcurrentHashMap[Text, Flight] = juc.ConcurrentHashMap()

  // How many failures are remembered.
  private val recalled: Int = 256

  private val failures: java.util.LinkedHashMap[Text, Landed] =
    new java.util.LinkedHashMap[Text, Landed](16, 0.75f, true):
      override def removeEldestEntry(eldest: java.util.Map.Entry[Text, Landed] | Null): Boolean =
        size > recalled

  private def failed(key: Text): Optional[Landed] = failures.synchronized:
    failures.get(key) match
      case landed: Landed => landed
      case _              => Unset

  // The claim of the build which compiles the step.
  final class Lead private[Underway] (flight: Flight):
    private val left: juca.AtomicBoolean = juca.AtomicBoolean(false)

    def advance(progress: Compiler.Progress): Unit = flight.advance(progress)

    // What stops the step's compiler, which whatever runs the compiler arms.
    def stop: Halting.Stop = flight.stop

    // The leader's build was stopped, and no longer wants the step. Its compiler is stopped
    // with it unless another build follows, when it goes on for that build's sake; which of
    // the two is the answer.
    def leave(): Boolean =
      if left.compareAndSet(false, true) then flight.unwanted()
      flight.stop.stopped

    // The step was compiled, or failed to be. Whatever follows is told once the table no
    // longer has the key, so that a follower which then asks for it again leads.
    def land(run: Dotty.Run, entry: Optional[Caching.Entry], root: Text): Unit =
      val landed: Landed = Landed(run, entry, root)

      if flight.end(landed) then
        failures.synchronized:
          if run.result == Compiler.Result.Failure then failures.put(flight.key, landed)
          else failures.remove(flight.key)

        flights.remove(flight.key, flight)
        flight.release()

    // The step was not compiled, and nothing is known of it. It does nothing once the step
    // has landed, so it may be said whenever a leader is done, however it ended.
    def abandon(): Unit =
      if flight.end(Unset) then
        flights.remove(flight.key, flight)
        flight.release()

  // The claim of a build which found the step being compiled, or found that it had failed.
  final class Follow private[Underway] (flight: Flight, val settled: Boolean):
    private val left: juca.AtomicBoolean = juca.AtomicBoolean(false)

    // What the leader's build is of.
    def by: Text = flight.by

    // The follower's build was stopped, and no longer wants the step: where the leader's was
    // too, and nothing else follows, the step's compiler is stopped, and the answer is that
    // it was.
    def leave(): Boolean =
      if left.compareAndSet(false, true) then flight.unwanted()
      flight.stop.stopped

    def heed(listener: Compiler.Progress -> Unit): Unit = flight.heed(listener)

    // How the leader ended, once it has: nothing, if it gave up.
    def await(): Optional[Landed] = flight.await()

    // The same, without waiting.
    def outcome: Optional[Landed] = flight.outcome

  // A build of `by` is about to compile the step of `key`. Where `again` is set, a failure
  // which is remembered is not heeded, and the step is compiled once more.
  def claim(key: Text, by: Text, again: Boolean = false): Lead | Follow =
    val remembered: Optional[Landed] = if again then Unset else failed(key)

    remembered.lay[Lead | Follow](fresh(key, by)): landed =>
      val flight: Flight = Flight(key, by)
      flight.end(landed)
      flight.release()
      Follow(flight, true)

  private def fresh(key: Text, by: Text): Lead | Follow =
    val mine: Flight = Flight(key, by)

    flights.putIfAbsent(key, mine) match
      case prior: Flight =>
        prior.wanted.incrementAndGet()
        Follow(prior, false)

      case _ =>
        Lead(mine)

  // How many steps are being compiled.
  def count: Int = flights.size

  // What is remembered of the steps which failed is forgotten.
  def forget(): Unit = failures.synchronized(failures.clear())

  // An artifact is linked by one build at a time: a second which wants the same one waits for
  // the first, and then finds in the cache what the first linked. There are a fixed number of
  // locks, and a key has one of them, so nothing is kept of a key once it is linked.
  private val stripes: juc.ConcurrentHashMap[Int, Object] = juc.ConcurrentHashMap()

  def alone[result](key: Text)(body: => result): result =
    val stripe: Object = stripes.computeIfAbsent((key.s.hashCode & 0x7fffffff)%64, _ => new Object).nn
    stripe.synchronized(body)
