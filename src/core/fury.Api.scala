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

import errorDiagnostics.emptyDiagnostics

// The JSON an agent sees: the types the MCP server's tools answer with (`McpServer`), each
// made by `Answering` of what the daemon knows. An instant is ISO 8601 text in UTC, and a
// duration is in milliseconds. The texts which are vocabularies are Fury's own words: a
// build's `outcome` is `built`, `failed` or `abandoned`, and absent while it runs; a step's
// `standing` is `waiting`, `compiling`, `done`, `failed` or `skipped`; a diagnostic's
// `severity` is `error` or `warning`.
object Api:
  // What a tool says when it cannot answer: ↯/f.33.24, with a variant for each reason. The
  // message is the whole explanation, and says what to ask instead.
  object Error:
    object Reason:
      given communicable: Reason is Communicable =
        case UnknownBuild(id) =>
          m"no build is known as $id; `builds` lists those which are kept"

        case UnknownLaunch(id) =>
          m"no launch is known as $id; `launch` gives the id of each it starts"

        case NoBuildFile(workspace) =>
          m"there is no build.tel at or above $workspace"

        case Invalid(file) =>
          m"the build file $file has errors, which `check` lists"

        case NoTargets =>
          m"no module was named to build; `modules` lists those of a build file"

    enum Reason(val number: Int):
      case UnknownBuild(id: Text)       extends Reason(1)
      case UnknownLaunch(id: Text)      extends Reason(2)
      case NoBuildFile(workspace: Text) extends Reason(3)
      case Invalid(file: Text)          extends Reason(4)
      case NoTargets                    extends Reason(5)

  case class Error(reason: Error.Reason)(using Diagnostics)
  extends fulminate.Error(m"$reason"):
    override def bolt: fulminate.Bolt = FuryBolts(FuryBolts.core, 24, reason.number)

  // The descriptions too long for a line of their own, for the `@memo`s below to name.
  private[fury] val standingMemo: Text =
    t"how the step stands: `waiting`, `compiling`, `done`, `failed`, or `skipped` since a step " +
      t"it needs was not built"

  private[fury] val joinedMemo: Text =
    t"whether it joined a build of the same which somebody at a terminal was already having " +
      t"carried out: what that build prints is on their terminal and not in `output`, and " +
      t"`cancel` does not abandon it"

  private[fury] val outputMemo: Text =
    t"what `fury build` would have printed so far: each step as it ends, and every compiler " +
      t"diagnostic"

  private[fury] val nameMemo: Text =
    t"what the build is called, as `brave-otter`, which the terminal and the web front-end " +
      t"show: nothing else on the machine, of any Pyrocosm tool, is called it while " +
      t"the build is listed, and `build` takes it in place of the id; " +
      t"the builds of one invocation share it"

  case class Build
    ( @memo(t"the build's id, by which `build` names it; ids start again with the daemon")
      id: Text,
      @memo(nameMemo)
      name: Optional[Text],
      @memo(t"what was built: the modules asked for, and the universe they were built for")
      label: Text,
      @memo(t"the directory of the build file the build was of")
      workspace: Text,
      @memo(t"when the build started")
      started: Text,
      @memo(t"how long the build has taken, or took, in milliseconds")
      elapsed: Long,
      @memo(t"whether the build is still being carried out")
      running: Boolean,
      @memo(t"how the build ended: `built`, `failed` or `abandoned`; absent while it runs")
      outcome: Optional[Text],
      @memo(t"how many steps the build has")
      steps: Int,
      @memo(t"how many of its steps have ended, however they ended")
      ended: Int,
      @memo(t"how much of the build is done, from 0 to 1, each step counting for its size")
      fraction: Double )

  case class Step
    ( @memo(t"the step's module, as `project/module`")
      name: Text,
      @memo(standingMemo)
      standing: Text,
      @memo(t"how far the step's compiler has got, from 0 to 1")
      completion: Double,
      @memo(t"the steps this one needs, which are built before it")
      needs: List[Text] )

  case class BuildDetail
    ( @memo(t"the build")
      build: Build,
      @memo(t"each step of the build, in the order of their names")
      steps: List[Step] )

  case class Diagnostic
    ( @memo(t"`error` or `warning`")
      severity: Text,
      @memo(t"the diagnostic's bolt code, where it has one")
      code: Optional[Text],
      @memo(t"the file the diagnostic is about")
      file: Optional[Text],
      @memo(t"the line of the file, counted from one")
      line: Optional[Int],
      @memo(t"the column of the line, counted from one")
      column: Optional[Int],
      @memo(t"the diagnostic as `fury check` prints it: its message, and the lines it is about")
      text: Text )

  case class Checked
    ( @memo(t"the build file which was read")
      file: Text,
      @memo(t"whether the build file can be built from: it was read, and has no errors")
      valid: Boolean,
      @memo(t"how many of the diagnostics are errors")
      errors: Int,
      @memo(t"how many of the diagnostics are warnings")
      warnings: Int,
      @memo(t"what is wrong with the build file, and what the lint finds in it")
      diagnostics: List[Diagnostic] )

  case class Artifact
    ( @memo(t"where the artifact is made, under the module's artifacts")
      path: Text,
      @memo(t"what kind of artifact it is, as the build file names it")
      kind: Text )

  case class Module
    ( @memo(t"the module, as `project/module`, which is how `launch` is given it")
      reference: Text,
      @memo(t"what the module is, as its build file describes it or its project")
      description: Optional[Text],
      @memo(t"the modules it is compiled against")
      includes: List[Text],
      @memo(t"the universes it names; it is for whichever it is asked for where it names none")
      universes: List[Text],
      @memo(t"the artifacts which are made of it")
      artifacts: List[Artifact] )

  case class Command
    ( @memo(t"the command, which `fury <name>` runs")
      name: Text,
      @memo(t"what the command does")
      description: Text,
      @memo(t"the arguments it takes, each as it is given on the command line")
      arguments: List[Text] )

  case class Declared
    ( @memo(t"the build file which was read")
      file: Text,
      @memo(t"every module of the build file")
      modules: List[Module],
      @memo(t"every command the build file declares")
      commands: List[Command] )

  case class Launch
    ( @memo(t"the launch's id, by which `launched` and `cancel` name it")
      id: Text,
      @memo(t"the directory the build was launched for")
      workspace: Text,
      @memo(t"the modules which were asked for")
      targets: List[Text],
      @memo(t"the universe which was asked for, where one was")
      universe: Optional[Text],
      @memo(t"when the launch started")
      started: Text,
      @memo(t"how long it has taken, or took, in milliseconds")
      elapsed: Long,
      @memo(t"whether it is still being carried out")
      running: Boolean,
      @memo(joinedMemo)
      joined: Boolean,
      @memo(t"how it ended: `built`, `failed` or `abandoned`; absent while it runs")
      outcome: Optional[Text],
      @memo(t"why it failed, where it failed before anything was built")
      reason: Optional[Text],
      @memo(outputMemo)
      output: Text,
      @memo(t"the builds it has started so far, one for each universe which is built")
      builds: List[Build] )
