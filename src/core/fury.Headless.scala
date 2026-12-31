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

import soundness.*

import environments.javaBaseEnvironment
import probates.cancelProbate
import termcapDefinitions.basicTermcap
import threads.platformThreads

import pyrocosm.Jobs

// A build the daemon carries out itself, for a caller which is not at a terminal — its MCP
// server (`McpServer`) — outside any invocation: there is no board and no working directory
// but the one the caller names, what the build would have printed is kept for the caller to
// read, and the environment is the daemon's own. The launch returns at once, and the build
// is followed by asking for it again; `cancel` abandons it, as leaving its board would. The
// build is the one `fury build` carries out (`Building.unattended`), so it is charted by the
// web front-end as any other is, and it is a job of the daemon's (`Jobs.shared`) under the
// launch's id, which calling that job off abandons too.
//
// Two askings for the same modules of the same build file, for the same universe, are one
// build: a launch is given the launch which is already carrying that build out, and where it
// is somebody at a terminal who is having it carried out (`fury build`), the launch joins
// theirs, to follow it as its own, though it has none of what is printed, which is on their
// terminal, and it is not this launch's to abandon.
object Headless:
  private val kept: Int = 50

  // The width a launched build's output is laid out for.
  val width: Int = 100

  // A launch, of the build `asking` is for: one which was started here, or one which was
  // being carried out for somebody else already and was `joined`.
  final class Launch
    ( val id: Text, val workspace: Text, val asking: Builds.Asking, val joined: Boolean ):

    // A `Stdio` writes to a `java.io.PrintStream`, so what a launch prints is gathered by
    // one, over an array of bytes.
    private val bytes: ji.ByteArrayOutputStream = ji.ByteArrayOutputStream()

    // Where the build prints: one stream for what it says and what it says is wrong, in the
    // order they are said.
    private[Headless] val stream: ji.PrintStream = ji.PrintStream(bytes, true, "UTF-8")

    def output: Text = bytes.toString("UTF-8").nn.tt
    def targets: List[Text] = asking.targets
    def universe: Optional[Text] = asking.universe
    def fresh: Boolean = asking.fresh
    def started: Long = asking.started
    def elapsed: Long = asking.elapsed
    def outcome: Text = asking.outcome
    def reason: Text = asking.reason
    def running: Boolean = asking.running

  private val launches: Atomic.Ref[List[Launch]] = Atomic.Ref(Nil)
  private val serial: Atomic[Long] = Atomic(0L)
  private val mutex: Mutex = Mutex()

  // Every launch which is kept, the newest first.
  def all: List[Launch] = launches()

  def find(id: Text): Optional[Launch] = all.seek(_.id == id)

  // Starts a build of `targets`, of the build file at or above `workspace`, and returns at
  // once; or returns the launch which is already carrying out the same build, or one which
  // joins the same build where it is being carried out for somebody else.
  def launch(workspace: Text, targets: List[Text], universe: Optional[Text], fresh: Boolean)
  :   Launch =

    val root: Text = Building.root(workspace)

    def same(launch: Launch): Boolean =
      launch.running && launch.asking.same(root, targets, universe, Nil, fresh)

    def id(): Text = t"launch-${serial.since(_ + 1L)}"

    mutex:
      all.seek(same(_)).or:
        val launch: Launch = Builds.asked(root, targets, universe, Nil, fresh) match
          case asking: Builds.Asking =>
            Launch(id(), workspace, asking, true)

          case _ =>
            val launch: Launch =
              Launch(id(), workspace, Builds.ask(root, targets, universe, Nil, fresh), false)

            // As a task of its own, which belongs to nothing: the request which launched it
            // has returned.
            given Monitor =
              scala.caps.unsafe.unsafeAssumePure:
                scala.caps.unsafe.unsafeDiscardUses(unsupervised.orphanMonitor)

            val carried: Task[Unit] = scala.caps.unsafe.unsafeAssumePure(async(carry(launch)))
            launch

        var count: Int = 0

        launches() = launch :: launches().filter: _ =>
          count += 1
          count < kept

        launch

  // Abandons a launch which is being carried out; `false` for one which is over, is unknown,
  // or joined a build which is somebody else's to abandon. The launch's job is called off
  // with it, where its build has got as far as being one.
  def cancel(id: Text): Boolean =
    find(id).lay(false): launch =>
      if !launch.running || launch.joined then false else
        launch.asking.halt() = true
        Jobs.shared.cancel(id)
        true

  // The build says how it ended to the launch's asking (`Building.unattended`), which is how
  // the launch knows; one which could not be carried out at all is said to have failed here.
  // It is carried out from the build file's own directory, as that directory is and not as
  // the workspace named it, so that what is built is kept where a build of it at a terminal
  // keeps it.
  private def carry(launch: Launch): Unit =
    given Stdio = Stdio(launch.stream, launch.stream, null, basicTermcap)

    try
      // The threads the build is supervised on are ended with it, and are nobody's to account
      // for: the request which launched it has returned.
      scala.caps.unsafe.unsafeDiscardUses:
        unsafely:
          supervise(Building.unattended(launch.asking.root, width, launch.asking, launch.id))

      launch.stream.flush()
    catch case error: Throwable =>
      launch.stream.println(t"fury: the build could not be carried out: ${error.toString.tt}".s)
      launch.asking.close(Builds.failed, t"the build could not be carried out")
