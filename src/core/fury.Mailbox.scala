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

// What is said to whoever waits for it: each thing in the order it was said, and to one
// taker. A taker waits for the next for as long as it says, and no longer, which is how a
// step handed to another machine is known to have been forgotten there.
final class Mailbox[item]:
  private val mutex: Mutex = Mutex()
  private val arrived: Mutex.Condition = mutex.condition()
  private val items: Atomic.Ref[List[item]] = Atomic.Ref(Nil)

  def offer(item: item): Unit = mutex:
    items() = items() + List(item)
    arrived.broadcast()

  // The next, where one comes within `millis`; nothing, where none does.
  def poll(millis: Long): Optional[item] = mutex:
    val limit: Long = now().long + millis
    while items().nil && now().long < limit do arrived.await((limit - now().long).max(1L))

    var next: Optional[item] = Unset

    items() match
      case item :: more =>
        items() = more
        next = item

      case _ =>
        ()

    next

// Something which happens once, and is waited for: by as many as wait, each for as long as
// it says, or until it happens.
final class Latch:
  private val mutex: Mutex = Mutex()
  private val changed: Mutex.Condition = mutex.condition()
  private val done: Atomic[Boolean] = Atomic(false)

  def release(): Unit = mutex:
    done() = true
    changed.broadcast()

  def released: Boolean = done()

  // Whether it had happened when `millis` had passed, or before.
  def await(millis: Long): Boolean = mutex:
    val limit: Long = now().long + millis
    while !done() && now().long < limit do changed.await((limit - now().long).max(1L))
    done()

  def await(): Unit = mutex(changed.until(done()))

// Something which happens again and again, and is waited for by one: each time it happens
// is waited for once, and one which happened while nobody waited is found by whoever waits
// next.
final class Pulse:
  private val mutex: Mutex = Mutex()
  private val changed: Mutex.Condition = mutex.condition()
  private val beats: Atomic[Int] = Atomic(0)

  def release(): Unit = mutex:
    beats.since(_ + 1)
    changed.signal()

  // Whether it happened within `millis`.
  def await(millis: Long): Boolean = mutex:
    val limit: Long = now().long + millis
    while beats() <= 0 && now().long < limit do changed.await((limit - now().long).max(1L))

    if beats() <= 0 then false else
      beats.since(_ - 1)
      true
