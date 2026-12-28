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

import sortingAlgorithms.timsort

import java.util.concurrent as juc
import java.util.concurrent.atomic as juca

// Stopping what is under way, when whoever asked for it no longer wants it.
//
// A build is stopped by its `Halt`, which belongs to the invocation it is of: Ctrl+C stops
// it, as leaving the build's board does, and so does `fury cancel`, from any terminal, which
// is the only way to stop a build which was started in the background. A build which is
// stopped starts no further step, and tells each compiler it is waiting on that it is not
// wanted (`Underway`): a compiler which no build wants is stopped, by its `Stop`, and one
// which another build still waits on is left to finish for that build.
//
// A compiler which is stopped has made part of what it was asked for, or all of it, and
// which is not known; so whatever it made is thrown away, nothing is kept of it in the cache,
// and it is not remembered to have failed. The step is as if it had never been started.
object Halting:
  // What stops one compilation. Whatever runs the compilation says how it is stopped
  // (`arm`), as soon as it can be; and it is stopped once, whichever of the two comes first.
  final class Stop:
    private val asked: juca.AtomicBoolean = juca.AtomicBoolean(false)
    private val armed: juc.CopyOnWriteArrayList[Runnable] = juc.CopyOnWriteArrayList()

    def stopped: Boolean = asked.get

    def arm(action: Runnable): Unit =
      armed.add(action)
      if asked.get then act(action)

    def stop(): Unit = if asked.compareAndSet(false, true) then armed.forEach(act(_))

    // An action may be carried out twice, where it is armed as the stop is asked for: each
    // is one which does nothing the second time.
    private def act(action: Runnable | Null): Unit =
      try if action != null then action.run() catch case _: Exception => ()

  // What stops the builds of one invocation: `label` is what it builds, as it is spoken of,
  // and `directory` where it was asked for.
  final class Halt
    ( val label: Text = t"", val directory: Text = t"", val background: Boolean = false ):

    private[Halting] val id: Long = serial.incrementAndGet()
    private val asked: juca.AtomicBoolean = juca.AtomicBoolean(false)
    val began: Long = java.lang.System.currentTimeMillis

    def stopped: Boolean = asked.get
    def stop(): Unit = asked.set(true)

    // What the invocation is called, for as long as it is under way: an animal no other
    // has. One which was never opened has no name.
    private val named: juca.AtomicReference[Text] = juca.AtomicReference(t"")
    def name: Text = named.get.nn

    // Where the invocation comes among those under way: the least first. It is the order
    // they began in, until one is boosted, which puts it before every other.
    private[Halting] val rank: juca.AtomicLong = juca.AtomicLong(id)
    def boosted: Boolean = rank.get < 0L

    // Whether the invocation alone is paused; and whether it is held, as it is while it or
    // the whole daemon is paused, when it starts nothing.
    val paused: juca.AtomicBoolean = juca.AtomicBoolean(false)
    def held: Boolean = paused.get || Scheduling.paused.get

    // What the invocation has yet to finish, as a forecast needs it, for whichever build
    // works out how many steps the daemon should be compiling for all of them.
    val pending: juca.AtomicReference[List[Scheduling.Pending]] = juca.AtomicReference(Nil)

    // How many steps the invocation has ready and has not started: what it would compile
    // now, if it were let.
    val wanting: juca.AtomicInteger = juca.AtomicInteger(0)

    // How many steps are being compiled for the invocation on this machine.
    val compiling: juca.AtomicInteger = juca.AtomicInteger(0)

    // The invocation is beginning, and `fury cancel` may stop it until it is closed.
    def open(): Unit = live.synchronized:
      if name == t"" then named.set(fresh())
      live.put(java.lang.Long.valueOf(id), this)

    // The invocation is over, and there is no longer anything of it to stop.
    def close(): Unit =
      wanting.set(0)
      compiling.set(0)
      pending.set(Nil)
      live.remove(java.lang.Long.valueOf(id))

  private val serial: juca.AtomicLong = juca.AtomicLong(0L)

  // By the order in which they began.
  private val live: juc.ConcurrentSkipListMap[java.lang.Long, Halt] = juc.ConcurrentSkipListMap()

  // An invocation which is beginning.
  def open(label: Text, directory: Text, background: Boolean = false): Halt =
    val halt: Halt = Halt(label, directory, background)
    halt.open()
    halt

  // The invocations which are under way and have not been stopped, the oldest first.
  def under: List[Halt] = List.build[Halt]: halts =>
    live.values.nn.forEach { halt => if halt != null && !halt.stopped then halts.add(halt) }

  // The animals invocations are named after, as Flame names its sessions: those of
  // Nomenclature's lexicon, which has them as a resource, and these few should that not be
  // readable.
  private val few: List[Text] =
    List
      ( t"aardvark", t"badger", t"cheetah", t"dolphin", t"eagle", t"ferret", t"gazelle",
        t"heron", t"ibis", t"jaguar", t"koala", t"lemur", t"marmot", t"newt", t"otter",
        t"penguin", t"quokka", t"raccoon", t"salmon", t"tapir", t"urchin", t"vulture",
        t"walrus", t"yak", t"zebra" )

  lazy val animals: List[Text] =
    val read: List[Text] =
      try
        val stream: java.io.InputStream | Null =
          getClass.getClassLoader.nn.getResourceAsStream("nomenclature/animals.txt")

        if stream == null then Nil else
          try String(stream.readAllBytes(), "UTF-8").tt.cut(t"\n").map(_.trim).filter(_ != t"")
          finally stream.close()
      catch case _: Exception => Nil

    if read.nil then few else read

  private val chooser: java.util.Random = java.util.Random()

  private def taken(name: Text): Boolean =
    var found: Boolean = false
    live.values.nn.forEach { halt => if halt != null && halt.name == name then found = true }
    found

  // An animal which no invocation under way is called: any of those free, or, should every
  // one be taken, one of them with a number after it.
  private def fresh(): Text =
    val free: List[Text] = animals.filter(!taken(_))

    def pick(names: List[Text]): Text =
      var index: Int = chooser.nextInt(names.count { _ => true }.max(1))
      var chosen: Text = t"build"

      names.each: name =>
        if index == 0 then chosen = name
        index -= 1

      chosen

    if !free.nil then pick(free) else
      val base: Text = pick(animals)
      var number: Int = 2
      while taken(t"$base$number") do number += 1
      t"$base$number"

  // The invocation under way which is called `name`.
  def named(name: Text): Optional[Halt] =
    var found: Optional[Halt] = Unset
    live.values.nn.forEach { halt => if halt != null && halt.name == name then found = halt }
    found

  private val boosts: juca.AtomicLong = juca.AtomicLong(0L)

  // The invocation called `name` is put before every other, the last to be boosted first.
  def boost(name: Text): Optional[Halt] =
    named(name).let: halt =>
      halt.rank.set(boosts.decrementAndGet())
      halt

  // How many steps the invocations which come before one have ready and have not started.
  // They come in the order they began, but for those which were boosted. Every build is
  // let compile as many steps as the machine has room for between them all, so a build has a
  // step waiting only when there is no room; what room there is goes to whichever comes
  // first, so that of several builds one is over as soon as it can be, and no room is left
  // empty for its sake.
  def elder(halt: Halt): Int =
    var count: Int = 0
    val rank: Long = halt.rank.get

    live.values.nn.forEach: other =>
      if other != null && !other.stopped && other.rank.get < rank then count += other.wanting.get

    count

  // The invocation called `name` is paused, and no other; it is unset if there is none.
  def pause(name: Text): Optional[Halt] =
    named(name).let: halt =>
      halt.paused.set(true)
      halt

  // The invocation called `name` is resumed, and no other. If every build was paused, the
  // rest stay so, each for itself: one which starts later is not paused.
  def resume(name: Text): Optional[Halt] =
    named(name).let: halt =>
      if Scheduling.paused.getAndSet(false) then under.each(_.paused.set(true))
      halt.paused.set(false)
      halt

  // Every invocation is resumed, however it was paused; whether any was.
  def resume(): Boolean =
    var any: Boolean = Scheduling.paused.getAndSet(false)
    under.each { halt => if halt.paused.getAndSet(false) then any = true }
    any

  // The invocations under way, in the order they come in.
  def ranked: List[Halt] = under.order(_.rank.get)

  // The invocations under way which are admitted, by their names and with what each is, as
  // suggestions for an argument which names one.
  def suggest(argument: Argument)(admit: Halt => Boolean)(using Cli): Unit =
    val builds: List[Suggestion] = ranked.filter(admit(_)).map: halt =>
      Suggestion(halt.name, halt.label, operand = true)

    summon[Cli].suggest(argument, builds, t"", t"")

  // What every invocation under way has yet to finish, together.
  def pending: List[Scheduling.Pending] =
    var all: List[Scheduling.Pending] = Nil
    live.values.nn.forEach { halt => if halt != null && !halt.stopped then all = halt.pending.get.nn + all }
    all

  // How many steps are being compiled for the invocations which began after one. A build
  // does not count them against itself: they had the room while it had nothing ready, and
  // it does not wait for them to end before it starts what it now has.
  def younger(halt: Halt): Int =
    var count: Int = 0
    val rank: Long = halt.rank.get

    live.values.nn.forEach: other =>
      if other != null && other.rank.get > rank then count += other.compiling.get

    count

  // Every invocation under way is stopped; those which were are the result.
  def cancel(): List[Halt] =
    val halts: List[Halt] = under
    halts.each(_.stop())
    halts

  // Ctrl+C, where the terminal sends it as a key and not as a signal: the launcher forwards
  // the byte, and Ctrl+D beside it, on the input of an invocation whose input is a terminal.
  // Whatever else is typed is discarded. Nothing is read where a board has the keys.
  def keys(halt: Halt)(using resident: Resident, stdio: Stdio): Unit =
    if typed then read(halt)

  // Whether the invocation's input is a terminal, whose keys may stop a build.
  def typed(using resident: Resident): Boolean = resident.cliInput == ethereal.Terminus.Terminal

  // The keys which have been typed, read whoever's terminal it is.
  def read(halt: Halt)(using stdio: Stdio): Unit =
    try
      while stdio.in.available() > 0 do
        val byte: Int = stdio.in.read()
        if byte == 3 || byte == 4 then halt.stop()

    catch case _: Exception => ()
