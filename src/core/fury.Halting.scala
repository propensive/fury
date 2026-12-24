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

    // How many steps the invocation has ready and has not started: what it would compile
    // now, if it were let.
    val wanting: juca.AtomicInteger = juca.AtomicInteger(0)

    // How many steps are being compiled for the invocation on this machine.
    val compiling: juca.AtomicInteger = juca.AtomicInteger(0)

    // The invocation is beginning, and `fury cancel` may stop it until it is closed.
    def open(): Unit = live.put(java.lang.Long.valueOf(id), this)

    // The invocation is over, and there is no longer anything of it to stop.
    def close(): Unit =
      wanting.set(0)
      compiling.set(0)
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

  // How many steps the invocations which began before one have ready and have not started.
  // The build which began first has the machine first, so that of several builds one is
  // over as soon as it can be, and not all of them late together.
  def elder(halt: Halt): Int =
    var count: Int = 0

    live.headMap(java.lang.Long.valueOf(halt.id)).nn.values.nn.forEach: other =>
      if other != null && !other.stopped then count += other.wanting.get

    count

  // How many steps are being compiled for the invocations which began after one. A build
  // does not count them against itself: they had the room while it had nothing ready, and
  // it does not wait for them to end before it starts what it now has.
  def younger(halt: Halt): Int =
    var count: Int = 0

    live.tailMap(java.lang.Long.valueOf(halt.id), false).nn.values.nn.forEach: other =>
      if other != null then count += other.compiling.get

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
    if resident.cliInput == ethereal.Terminus.Terminal then
      try
        while stdio.in.available() > 0 do
          val byte: Int = stdio.in.read()
          if byte == 3 || byte == 4 then halt.stop()

      catch case _: Exception => ()
