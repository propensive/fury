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

import java.io as ji
import java.util.concurrent as juc
import java.util.concurrent.atomic as juca

import soundness.*

import environments.javaBaseEnvironment
import probates.cancelProbate
import termcapDefinitions.basicTermcap
import threads.platformThreads

// A build the daemon carries out itself, for a caller which is not at a terminal — its MCP
// server (`McpServer`) — outside any invocation: there is no board and no working directory
// but the one the caller names, what the build would have printed is kept for the caller to
// read, and the environment is the daemon's own. The launch returns at once, and the build
// is followed by asking for it again; `cancel` abandons it, as leaving its board would. The
// build is the one `fury build` carries out (`Building.unattended`), so it is charted by the
// web front-end as any other is.
//
// Two launches of the same modules of the same build file, for the same universe, are one
// build: the second is given the first while the first is still being carried out.
object Headless:
  private val kept: Int = 50

  // The width a launched build's output is laid out for.
  val width: Int = 100

  final class Launch
    ( val id:        Text,
      val workspace: Text,
      val root:      Text,
      val targets:   List[Text],
      val universe:  Optional[Text],
      val fresh:     Boolean ):

    val started: Long = java.lang.System.currentTimeMillis
    val asking: Builds.Unattended = Builds.Unattended()

    private val bytes: ji.ByteArrayOutputStream = ji.ByteArrayOutputStream()
    private val endings: juca.AtomicLong = juca.AtomicLong(0L)
    private val outcomes: juca.AtomicReference[Text] = juca.AtomicReference(t"")
    private val reasons: juca.AtomicReference[Text] = juca.AtomicReference(t"")

    // Where the build prints: one stream for what it says and what it says is wrong, in the
    // order they are said.
    private[Headless] val stream: ji.PrintStream = ji.PrintStream(bytes, true, "UTF-8")

    def output: Text = bytes.toString("UTF-8").nn.tt
    def outcome: Text = outcomes.get.nn
    def reason: Text = reasons.get.nn
    def running: Boolean = outcome == t""

    def elapsed: Long =
      val end: Long = endings.get
      (if end == 0L then java.lang.System.currentTimeMillis else end) - started

    // The launch is over, as `outcome`, for `reason` where it has one. It is over only once.
    private[Headless] def close(outcome: Text, reason: Text): Unit =
      if outcomes.compareAndSet(t"", outcome) then
        reasons.set(reason)
        endings.set(java.lang.System.currentTimeMillis)

  private val launches: juc.ConcurrentLinkedDeque[Launch] = juc.ConcurrentLinkedDeque()
  private val serial: juca.AtomicLong = juca.AtomicLong(0L)
  private val lock: juc.locks.ReentrantLock = juc.locks.ReentrantLock()

  // Every launch which is kept, the newest first.
  def all: List[Launch] = List.build: all => launches.forEach { launch => all.add(launch.nn) }

  def find(id: Text): Optional[Launch] = all.seek(_.id == id)

  // Starts a build of `targets`, of the build file at or above `workspace`, and returns at
  // once; or returns the launch which is already carrying out the same build.
  def launch(workspace: Text, targets: List[Text], universe: Optional[Text], fresh: Boolean)
  :   Launch =

    val root: Text = Buildfile.locate(workspace).let(_.parent).let(_.encode).or(workspace)

    def same(launch: Launch): Boolean =
      launch.running && launch.root == root && launch.universe == universe &&
        launch.fresh == fresh && launch.targets.to[Set] == targets.to[Set]

    lock.lock()

    try
      all.seek(same(_)).or:
        val launch: Launch =
          Launch(t"launch-${serial.incrementAndGet()}", workspace, root, targets, universe, fresh)

        launches.addFirst(launch)
        while launches.size > kept do launches.pollLast()

        // On a thread of its own, supervised there: the request which launched it has returned.
        val work: Runnable = () => carry(launch)
        val thread = Thread(work, s"fury-${launch.id.s}")
        thread.setDaemon(true)
        thread.start()
        launch
    finally lock.unlock()

  // Abandons a launch which is being carried out; `false` for one which is over, or unknown.
  def cancel(id: Text): Boolean =
    find(id).lay(false): launch =>
      if !launch.running then false else
        launch.asking.halt.set(true)
        true

  private def carry(launch: Launch): Unit =
    given Stdio = Stdio(launch.stream, launch.stream, null, basicTermcap)

    try
      val outcome: Building.Outcome =
        unsafely:
          supervise:
            Building.unattended
              ( launch.workspace, launch.targets, launch.universe, width, Nil, launch.fresh,
                launch.asking )

      launch.stream.flush()

      if launch.asking.halt.get then launch.close(Builds.abandoned, t"")
      else if outcome == Exit.Ok then launch.close(Builds.built, t"")
      else launch.close(Builds.failed, reason(outcome))
    catch case error: Throwable =>
      launch.stream.println(s"fury: the build could not be carried out: $error")
      launch.close(Builds.failed, t"the build could not be carried out")

  // Why a build ended as it did, where that is not that a step of it failed.
  private def reason(outcome: Building.Outcome): Text =
    if outcome == NoBuildFile then NoBuildFile.description
    else if outcome == CheckFailed then CheckFailed.description
    else if outcome == NoPlan then NoPlan.description
    else if outcome == Unfinished then Unfinished.description
    else t""
