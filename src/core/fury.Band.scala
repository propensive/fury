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

import java.util.concurrent as juc

import soundness.*

// How far the compiler of a step has got, and at what, while it runs: written by its task, and
// read by whichever thread paints the gauges. `ended` is when it ended, and is negative until
// it has.
final class Advance(val step: Plan.Step):
  val state: Atomic.Ref[Compiler.Progress] =
    Atomic.Ref(Compiler.Progress(0.0, t""))

  val ended: Atomic[Long] = Atomic(-1L)
  def over: Boolean = ended() >= 0L

// The band of gauges at the foot of a build's board: a row for each step being compiled, in
// the order they started. A band which changed height with every step that started or ended
// would move everything above it each time, so it grows at once and shrinks slowly: a step
// which has ended keeps its row, full, for `linger` milliseconds, and then the rows of such
// steps are taken away one at a time, the first to end first, and no sooner than `linger`
// after the last was. A step which starts while another's row is waiting to go takes that
// row, where it is, so the band is no taller than the most steps that were compiled at once.
//
// Every time is in milliseconds, and is given, so that a band can be put through its paces
// without waiting.
final class Band(linger: Long = 500L, owner: Text = t""):
  private val rows: Atomic.Ref[List[Advance]] = Atomic.Ref(Nil)
  private val shrunk: Atomic[Long] = Atomic(0L)

  // Of some rows, that whose step ended first.
  private def first(rows: List[Advance]): Optional[Advance] =
    var first: Optional[Advance] = Unset

    rows.each: row =>
      if first.lay(true)(_.ended() > row.ended()) then first = row

    first

  def begin(step: Plan.Step): Advance = synchronized:
    val advance: Advance = Advance(step)
    Band.active.put(advance, owner)
    val known: List[Advance] = rows()

    rows() =
      first(known.filter(_.over)).lay(known + List(advance)): gone =>
        known.map { row => if row.step == gone.step then advance else row }

    advance

  def end(advance: Advance, now: Long): Unit =
    advance.ended() = now.max(0L)
    Band.active.remove(advance)

  // The rows at a moment, once any which is due to go by then has gone.
  def shown(now: Long): List[Advance] = synchronized:
    val known: List[Advance] = rows()

    if now - shrunk() >= linger then
      first(known.filter { row => row.over && now - row.ended() >= linger }).let: gone =>
        rows() = known.filter(_.step != gone.step)
        shrunk() = now

    rows()

object Band:
  // Every step which is being compiled, and the name of the build it is compiled for: what
  // a pause waits for.
  val active: juc.ConcurrentHashMap[Advance, Text] = juc.ConcurrentHashMap()
