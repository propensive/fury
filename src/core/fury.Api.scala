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

        case UnknownModule(reference) =>
          m"the build file has no module $reference; `modules` lists those it has"

    enum Reason(val number: Int):
      case UnknownBuild(id: Text)       extends Reason(1)
      case UnknownLaunch(id: Text)      extends Reason(2)
      case NoBuildFile(workspace: Text) extends Reason(3)
      case Invalid(file: Text)          extends Reason(4)
      case NoTargets                    extends Reason(5)
      case UnknownModule(reference: Text) extends Reason(6)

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

  // The build file as it is written, whole: every keyword of it is a field, named as the
  // keyword is, and a keyword which may be written more than once is a list in the order of
  // the file. So where something is in the answer is where it is in the file: the second
  // module of the first project is `build.project[0].module[1]`.
  case class Contents
    ( @memo(t"the build file which was read")
      file: Text,
      @memo(t"all the build file declares, each keyword a field of its own name")
      build: Model.Build )

  private[fury] val originMemo: Text =
    t"who says it: `default` (what the tool has before anything is said), `toolchain <name>`, " +
      t"`module` (the module's own `tool` block), `universe` (the block of the universe it is " +
      t"built for), or `option <name> <case>` (the case which stands of an option)"

  case class Said
    ( @memo(originMemo)
      origin: Text,
      @memo(t"what is said of the tool there: what it sets and unsets, and its edges")
      tool: Model.Tool )

  case class Values
    ( @memo(t"the setting, as `set <key> <value>` names it")
      key: Text,
      @memo(t"the values it has: one, or each it was given where it takes several")
      values: List[Text] )

  case class Told
    ( @memo(t"the tool, by the name the build file declares it with")
      name: Text,
      @memo(t"the flags which are set once everything said of the tool has been heard")
      flags: List[Text],
      @memo(t"the settings which have values once everything has been heard")
      settings: List[Values],
      @memo(t"the options the tool is given for them, as on its command line; none for a tool " +
              t"Fury gives no options of the build file's")
      options: List[Text] )

  case class Choice
    ( @memo(t"the option")
      option: Text,
      @memo(t"the case of it which stands: the one chosen, or else its first")
      chosen: Text,
      @memo(t"every case it has")
      cases: List[Text] )

  case class Crossing
    ( @memo(t"the other universe the module is had for as well")
      universe: Text,
      @memo(t"the module, as `project/module`")
      module: Text )

  // One module as it is built for one universe, once toolchains, defaults, the universe's
  // block and the cases of its options have each had their say.
  case class Resolved
    ( @memo(t"the build file which was read")
      file: Text,
      @memo(t"the module, as `project/module`")
      module: Text,
      @memo(t"the universe this is for")
      universe: Text,
      @memo(t"whether the module is built for that universe at all")
      built: Boolean,
      @memo(t"the toolchains it is built with and all they extend, each after those it extends")
      toolchains: List[Text],
      @memo(t"the Scala sources it compiles, each a glob as the build file writes it")
      sources: List[Text],
      @memo(t"its Java sources")
      java: List[Text],
      @memo(t"its Rust sources")
      rust: List[Text],
      @memo(t"its resources, which are copied and not compiled")
      resources: List[Text],
      @memo(t"the modules of the build it includes: it is compiled against them, and so is " +
              t"whatever includes it")
      includes: List[Text],
      @memo(t"the modules of the build its compiler alone needs, as a macro's library is")
      requires: List[Text],
      @memo(t"what it includes from beyond the build, each an address and the hash of it")
      external: List[Model.Dependency],
      @memo(t"what it requires from beyond the build")
      supplied: List[Model.Dependency],
      @memo(t"the modules of the build which are its compiler's plugins")
      plugins: List[Text],
      @memo(t"the modules it includes which are had for another universe as well")
      crossings: List[Crossing],
      @memo(t"what its code runs on, and what it uses of each")
      hosts: List[Model.Host],
      @memo(t"each option it has, with the case which stands")
      options: List[Choice],
      @memo(t"each tool something is said of, with what stands of it")
      tools: List[Told],
      @memo(t"everything said of its tools, in the order it is heard: a later one has the " +
              t"last word over an earlier")
      said: List[Said],
      @memo(t"the artifacts which are made of it")
      artifacts: List[Model.Product],
      @memo(t"why it cannot be built yet, where something it asks for is not yet done")
      obstacles: List[Text] )

  case class PlannedStep
    ( @memo(t"the step's module, as `project/module`")
      name: Text,
      @memo(t"the steps it needs, which are built before it")
      needs: List[Text] )

  // The plan of a build which is not carried out. A build file which declares what cannot be
  // planned is no failure of the question: the answer says what is wrong.
  case class Planned
    ( @memo(t"the build file which was read")
      file: Text,
      @memo(t"the modules which were asked for")
      targets: List[Text],
      @memo(t"the universe the build would be for")
      universe: Text,
      @memo(t"whether there is a plan")
      planned: Boolean,
      @memo(t"why there is no plan: a module which does not exist, is not for the universe, " +
              t"or needs itself")
      fault: Optional[Text],
      @memo(t"the fault's bolt code")
      code: Optional[Text],
      @memo(t"each step the build would take, every step after those it needs")
      steps: List[PlannedStep] )

  case class Platform
    ( @memo(t"the platform, as an artifact's type or a universe names it: `linux/arm64`")
      name: Text,
      @memo(t"the triple a linker is given for it")
      triple: Text )

  case class Deliverable
    ( @memo(t"the artifact type, as `artifact <path> <type>` names it")
      name: Text,
      @memo(t"whether a platform follows it, as `exe/linux/arm64`: `none`, `optional` or " +
              t"`required`")
      platform: Text )

  case class FlagWord
    ( @memo(t"the flag, as `set <name>` names it")
      name: Text,
      @memo(t"the option the tool is given for it")
      option: Text,
      @memo(t"whether it is set before anything is said, and is taken away with `unset`")
      default: Boolean,
      @memo(t"whether it changes what is made, and not just what is printed")
      output: Boolean )

  case class SettingWord
    ( @memo(t"the setting, as `set <name> <value>` names it")
      name: Text,
      @memo(t"the option the tool is given for it; absent for one which is of how Fury runs " +
              t"the tool")
      option: Optional[Text],
      @memo(t"whether it takes every value it is given, where another takes the last")
      repeats: Boolean,
      @memo(t"the values it has before anything is said")
      defaults: List[Text] )

  case class EdgeWord
    ( @memo(t"the universe the edge compiles for")
      universe: Text,
      @memo(t"the components which may be named in it")
      components: List[Text],
      @memo(t"the settings which are the edge's own")
      settings: List[SettingWord] )

  case class ToolWord
    ( @memo(t"the tool, as `tool <name>` names it")
      name: Text,
      @memo(t"whether Fury knows its flags and settings; what is said of another is not checked")
      described: Boolean,
      @memo(t"its flags")
      flags: List[FlagWord],
      @memo(t"its settings")
      settings: List[SettingWord],
      @memo(t"its edges, one for each universe it compiles for")
      edges: List[EdgeWord] )

  case class TemplateParameter
    ( @memo(t"the parameter, which `fury init <template>` takes as the option `--<name>`")
      name: Text,
      @memo(t"`choice`, which takes one of `values`; `switch`, which takes no value; or " +
              t"`variable`, which takes text that `pattern` matches")
      kind: Text,
      @memo(t"what it says of the project")
      description: Text,
      @memo(t"the values of a choice, the default first")
      values: List[Text],
      @memo(t"what it is where it is not given; a variable which has none must be given")
      default: Optional[Text],
      @memo(t"the RE2 regular expression which the whole of a variable's value must match")
      pattern: Optional[Text] )

  case class Template
    ( @memo(t"the template, as `fury init <name>` names it")
      name: Text,
      @memo(t"what it makes")
      description: Text,
      @memo(t"what may be said of it, each an option after its name")
      parameters: List[TemplateParameter] )

  // What a build file may say which its schema cannot: the names Fury knows.
  case class Vocabulary
    ( @memo(t"the universes a module is built for; a platform may follow one, as `nir/linux`")
      universes: List[Text],
      @memo(t"the platforms")
      platforms: List[Platform],
      @memo(t"the artifact types")
      artifacts: List[Deliverable],
      @memo(t"the kinds of presumption")
      presumptions: List[Text],
      @memo(t"the tools")
      tools: List[ToolWord],
      @memo(t"the templates `fury init` makes a project from")
      templates: List[Template] )

  case class Schema
    ( @memo(t"the schema's signature, which the first line of a build file may name")
      signature: Optional[Text],
      @memo(t"the schema, in TEL: every keyword of a build file, where it may be written, " +
              t"and how often")
      text: Text )
