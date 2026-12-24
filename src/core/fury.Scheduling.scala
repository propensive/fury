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

import java.util.concurrent.atomic as juca

import soundness.*

// What decides when a step is compiled. A build offers the scheduler every step which is
// ready, which is each whose needs are all met and which has something to compile: one
// event may make several ready together, and each is a decision of its own. The scheduler
// answers with the step to start now, or with none, which defers them all until something
// changes: a step ends, or a moment passes.
//
// A policy is how it decides. `Fixed` compiles no more than a number of steps on this
// machine at once, and gives any more to whatever links have room, as every build did before
// there were policies; `unbounded` is a `Fixed` with no limit. The order steps are taken in is
// the plan's, or by how much of the build waits on each (`critical`: the heaviest chain of
// steps which follows it), or by how large each is (`largest`).
object Scheduling:
  enum Order:
    case Planned, Critical, Largest

  enum Policy:
    case Fixed(limit: Int, order: Order)

    def width: Int = this match
      case Fixed(limit, _) => limit

    def name: Text = this match
      case Fixed(width, order) =>
        val size: Text = if width == Int.MaxValue then t"unbounded" else t"fixed $width"

        order match
          case Order.Planned  => size
          case Order.Critical => t"$size critical"
          case Order.Largest  => t"$size largest"

  val standard: Policy = Policy.Fixed(4, Order.Planned)

  // A policy from the words which name it: `fixed 4`, `fixed 3 critical`, `unbounded largest`.
  def parse(words: List[Text]): Optional[Policy] =
    def order(words: List[Text]): Optional[Order] = words match
      case Nil                   => Order.Planned
      case t"planned" :: Nil     => Order.Planned
      case t"critical" :: Nil    => Order.Critical
      case t"largest" :: Nil     => Order.Largest
      case _                     => Unset

    words match
      case t"unbounded" :: rest =>
        order(rest).let(Policy.Fixed(Int.MaxValue, _))

      case t"fixed" :: count :: rest =>
        val width: Int = try count.s.toInt catch case _: Exception => 0
        if width < 1 then Unset else order(rest).let(Policy.Fixed(width, _))

      case _ =>
        Unset

  // Whether some words say nothing, which asks what the policy is, or name a policy.
  def asked(words: List[Text]): Boolean =
    val said: List[Text] = words.filter(_ != t"")
    said.nil || parse(said).present

  // Where the policy this machine's builds use is kept, between daemons.
  private def file: java.nio.file.Path =
    java.nio.file.Paths.get(java.lang.System.getProperty("user.home").nn, ".local", "state", "fury", "schedule").nn

  private def kept(): Policy =
    try
      val line: String = String(java.nio.file.Files.readAllBytes(file), "UTF-8").trim.nn
      val words: List[Text] = line.tt.cut(t" ").filter(_ != t"")
      parse(words).or(standard)
    catch case _: Exception => standard

  private val chosen: juca.AtomicReference[Policy] = juca.AtomicReference(kept())

  def policy: Policy = chosen.get.nn

  def choose(policy: Policy): Unit =
    chosen.set(policy)

    try
      java.nio.file.Files.createDirectories(file.getParent)
      java.nio.file.Files.write(file, (policy.name.s+"\n").getBytes("UTF-8"))
    catch case _: Exception => ()

  // What is known of a step before it is compiled: how many sources it has and how large
  // they are together, how many steps need it, and the weight of the heaviest chain of steps
  // from it to a step nothing needs, itself included.
  case class Task(step: Text, files: Int, bytes: Long, dependents: Int, chain: Double)

  // What is happening as a decision is made: how many steps this machine is compiling, how
  // many more the links would take, and how many this build is waiting on wherever they are.
  case class State(local: Int, spare: Int, running: Int)

  // Of the steps which are ready, the one to start now, or none.
  def decide(policy: Policy, ready: List[Task], state: State): Optional[Task] = policy match
    case Policy.Fixed(width, order) =>
      if ready.nil || (state.local >= width && state.spare == 0) then Unset else
        var best: Optional[Task] = Unset

        ready.each: task =>
          val better: Boolean = best.lay(true): best =>
            order match
              case Order.Planned  => false
              case Order.Critical => task.chain > best.chain
              case Order.Largest  => task.bytes > best.bytes

          if better then best = task

        best
