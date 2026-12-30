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

import pyrocosm.McpService

// Fury as an MCP server: the tools an agent calls to ask what the daemon has built and is
// building, what a project's build file declares and what is wrong with it, and to have a
// build carried out; and the resources describing them. Every answer is a JSON value of an
// `Api` type, made by `Answering`.
//
// The server is a service of the daemon (`McpService`), which every Fury daemon runs from its
// start, on a port of its own; the machine's Pyrocosm hub finds it there, and serves its
// tools with every other tool's at the one address, `http://localhost:8090/mcp`, each under
// Fury's name: `fury_builds`, `fury_launch`. The web front-end answers `/mcp` too, for a hub
// which finds a tool by its front-end alone.
//
// A build is not waited for: `launch` answers at once, and `launched` is asked again as the
// build goes, since a call's answer is passed back whole, and a call which waited for a build
// would be given up on before it came.
//
// The server is made from Pyrocosm's (`pyrocosm.McpServer`), which every tool's is: its
// session, its version, its documentation, and the four tools every daemon answers, of what
// it is and serves (`daemon`) and of its jobs (`jobs`, `job`, `cancel`). A build is a job,
// whoever asked for it (`Construction`), and a launch's is under the launch's id.
object McpServer extends pyrocosm.McpServer(t"fury"):
  def description: Text =
    t"The builds of the Fury daemon, the build file of a project, and the launching of a build"

  def release: Text = Fury.version

  // The documentation is `doc/guide/agents.md`, which travels in the jar as `fury/agents.md`.
  override def document: Text = t"agents.md"

  override def daemon(): pyrocosm.McpServer.Daemon = super.daemon()
  override def jobs(): List[pyrocosm.McpServer.Job] = super.jobs()
  override def job(id: Text): List[pyrocosm.McpServer.Job] = super.job(id)

  @tool
  @about
    ( "The builds the Fury daemon has carried out and is carrying out, those in flight first " +
      "and the newest first of each, however they were asked for. `workspace` keeps those of " +
      "the build file at or above that directory; `limit` caps how many, 20 where it is not " +
      "given" )
  def builds(workspace: Optional[Text], limit: Optional[Int]): List[Api.Build] =
    Answering.builds(workspace, limit)

  @tool
  @about
    ( "One build in detail, by its id or by the animal it is called (its `name`): each step " +
      "with how it stands, how far its compiler has got, and the steps it needs" )
  def build(id: Text): Api.BuildDetail = Answering.build(id)

  @tool
  @about
    ( "What is wrong with the build file at or above the directory `workspace`, as `fury check` " +
      "finds it: each error and warning with its code, its place, and the lines it is about. " +
      "Nothing is built" )
  def check(workspace: Text): Api.Checked = Answering.check(workspace)

  @tool
  @about
    ( "The modules and the commands the build file at or above the directory `workspace` " +
      "declares. A module's `reference` is what `launch` is given to build it" )
  def modules(workspace: Text): Api.Declared = Answering.modules(workspace)

  @tool
  @about
    ( "Starts a build of the modules `targets`, each as `project/module`, of the build file at " +
      "or above the directory `workspace`, and answers at once; ask `launched` with the id it " +
      "gives until `running` is false. `universe` builds for that universe where the JVM is " +
      "otherwise built for; `fresh` compiles every step, using nothing which is kept. A build " +
      "of the same modules which is already being carried out is the answer, and is not " +
      "started twice: an earlier launch, or one which has `joined` the build somebody at a " +
      "terminal asked for" )
  def launch
    ( workspace: Text, targets: List[Text], universe: Optional[Text], fresh: Optional[Boolean] )
  :   Api.Launch =

    Answering.launch(workspace, targets, universe, fresh)

  @tool
  @about
    ( "A build which `launch` started, by the id it gave: whether it is still running, how it " +
      "ended, everything it has printed so far — each step as it ends, and every compiler " +
      "diagnostic — and the builds it has started, which `build` shows step by step" )
  def launched(id: Text): Api.Launch = Answering.launched(id)

  // A launch is called off by the id `launch` gave, as it was before a build was a job: the
  // steps being compiled are finished, and no more are started, and it is `false` for a
  // launch which `joined` a build asked for at a terminal, which is theirs to abandon. Any
  // other id is a job's, and a build asked for at a terminal is called off by its own.
  override def cancel(id: Text): Boolean =
    if Headless.find(id).present then Answering.cancel(id) else super.cancel(id)

  @resource("fury://docs")
  @about("How to use this server: its tools, what they answer with, and how a build is followed")
  def docs: Text = documentation

  // The server as the daemon serves it, and as the web front-end answers `/mcp` with it. Its
  // port is a setting the service declares (`ui.McpPort`), so that `--mcp-port` is read where
  // the daemon starts as `mcp-port` in a configuration is.
  val service: McpService =
    unsafely:
      McpService(McpServer, fury.ui.McpPort.default, declared = List(fury.ui.McpPort.setting))
