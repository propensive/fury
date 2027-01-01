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
import pyrocosm.standardRendering.given
import pyrocosm.{Block, TerminalRenderer, Tone}
import sortingAlgorithms.timsort

// What the daemon tells its MCP server (`McpServer`): each tool's answer, as an `Api` type,
// from the builds it has watched (`Builds`), the build files it has read (`Buildfile`) and
// the builds it has launched itself (`Headless`). A question which cannot be answered is an
// `Api.Error`, which says why.
object Answering:
  // How many builds are listed where no limit is given.
  val limit: Int = 20

  private def instant(millis: Long): Text = java.time.Instant.ofEpochMilli(millis).nn.toString.tt

  private def unanswerable(reason: Api.Error.Reason): Nothing =
    unsafely(abort(Api.Error(reason)))

  // The directory of the build file at or above `workspace`, which is what a build is of; or
  // `workspace` itself, where there is none.
  private def root(workspace: Text): Text =
    Buildfile.locate(workspace).let(_.parent).let(_.encode).or(workspace)

  private def build(watch: Builds.Watch): Api.Build =
    Api.Build
      ( watch.id, if watch.name == t"" then Unset else watch.name, watch.label, watch.root,
        instant(watch.started), watch.elapsed, watch.running,
        if watch.running then Unset else watch.outcome, watch.count, watch.ended, watch.fraction )

  private def standing(standing: Builds.Standing): Text = standing match
    case Builds.Standing.Waiting   => t"waiting"
    case Builds.Standing.Compiling => t"compiling"
    case Builds.Standing.Done      => t"done"
    case Builds.Standing.Failed    => t"failed"
    case Builds.Standing.Skipped   => t"skipped"

  // The builds which are kept, those being carried out first, and the newest first of each;
  // of the build file at or above `workspace` alone, where one is given.
  def builds(workspace: Optional[Text], limit: Optional[Int]): List[Api.Build] =
    val place: Optional[Text] = workspace.let(root(_))
    val all: List[Builds.Watch] = Builds.all.filter: watch => place.lay(true)(_ == watch.root)
    val ordered: List[Builds.Watch] = all.filter(_.running) + all.filter(!_.running)

    val most: Int = limit.or(this.limit)

    ordered.indexed.filter { (_, ordinal) => ordinal.n0 < most }.map: (watch, _) => build(watch)

  // A build is asked for by its id, or by what it is called: the newest so called, where an
  // invocation has built more than once.
  def build(id: Text): Api.BuildDetail =
    val all: List[Builds.Watch] = Builds.all
    val found: Optional[Builds.Watch] = all.seek(_.id == id).or(all.seek(_.name == id))

    found.lay(unanswerable(Api.Error.Reason.UnknownBuild(id))): watch =>
      val steps: List[Api.Step] =
        watch.steps.nodes.to[List].order(_.s).map: step =>
          Api.Step
            ( step, standing(watch.standing(step)), watch.completion(step),
              watch.steps.successors(step).to[List].order(_.s) )

      Api.BuildDetail(build(watch), steps)

  private def reading(workspace: Text): Buildfile.Reading =
    Buildfile.in(workspace).or(unanswerable(Api.Error.Reason.NoBuildFile(workspace)))

  private def diagnostic(diagnostic: Block.Diagnostic): Api.Diagnostic =
    Api.Diagnostic
      ( if diagnostic.tone == Tone.Failure then t"error" else t"warning",
        diagnostic.code.let(_.label),
        diagnostic.location.let(_.path),
        diagnostic.location.let(_.line),
        diagnostic.location.let(_.column),
        TerminalRenderer().plain(List(diagnostic), Headless.width) )

  // What `fury check` finds: what is wrong with the build file, where it cannot be read, and
  // otherwise what the lint finds in it.
  def check(workspace: Text): Api.Checked =
    val read: Buildfile.Reading = reading(workspace)
    val all: List[Block.Diagnostic] = read.problems + read.findings
    val errors: Int = all.count(_.tone == Tone.Failure)

    Api.Checked
      ( read.file.encode, read.build.present && errors == 0, errors, all.count(_ => true) - errors,
        all.map(diagnostic(_)) )

  // The modules and the commands a build file declares.
  def modules(workspace: Text): Api.Declared =
    val read: Buildfile.Reading = reading(workspace)
    val file: Text = read.file.encode

    read.build.lay(unanswerable(Api.Error.Reason.Invalid(file))): build =>
      val modules: List[Api.Module] =
        build.project.bind: project =>
          project.module.map: module =>
            Api.Module
              ( t"${project.id}/${module.name}",
                module.description.or(project.description),
                module.include.map(_.module),
                module.universe.bind(_.name),
                module.artifact.map { product => Api.Artifact(product.path, product.`type`) } )

      val commands: List[Api.Command] =
        Commanding.declared(workspace).map: command =>
          Api.Command(command.name, Commanding.description(command), command.argument.map(_.name))

      Api.Declared(file, modules, commands)

  private def launch(launch: Headless.Launch): Api.Launch =
    Api.Launch
      ( launch.id, launch.workspace, launch.targets, launch.universe, instant(launch.started),
        launch.elapsed, launch.running, launch.joined,
        if launch.running then Unset else launch.outcome,
        if launch.reason == t"" then Unset else launch.reason, launch.output,
        launch.asking.watches.map(build(_)) )

  // Starts a build of `targets`, and answers at once with the launch, which `launched`
  // follows; a build of the same modules which is already being carried out is the answer
  // where there is one.
  def launch
    ( workspace: Text, targets: List[Text], universe: Optional[Text], fresh: Optional[Boolean] )
  :   Api.Launch =

    val named: List[Text] = targets.map(_.trim).filter(_ != t"")
    reading(workspace)
    if named.nil then unanswerable(Api.Error.Reason.NoTargets)
    launch(Headless.launch(workspace, named, universe, fresh.or(false)))

  def launched(id: Text): Api.Launch =
    Headless.find(id).lay(unanswerable(Api.Error.Reason.UnknownLaunch(id)))(launch(_))

  def cancel(id: Text): Boolean =
    if Headless.find(id).absent then unanswerable(Api.Error.Reason.UnknownLaunch(id))
    Headless.cancel(id)

  // The build a build file declares, or the refusal of one which has errors.
  private def declared(workspace: Text): (Text, Model.Build) =
    val read: Buildfile.Reading = reading(workspace)
    val file: Text = read.file.encode
    (file, read.build.or(unanswerable(Api.Error.Reason.Invalid(file))))

  // The build file, whole; or, where modules are named, with those modules alone, and the
  // projects which have them: a build file of many modules is more than can be read at once.
  def model(workspace: Text, modules: Optional[List[Text]]): Api.Contents =
    val (file, build) = declared(workspace)

    modules.lay(Api.Contents(file, build)): named =>
      val wanted: List[Plan.Step] = named.map(_.trim).filter(_ != t"").map: reference =>
        Plan.local(reference, t"").let { step =>
          val found: Boolean =
            build.project.exists { project =>
              project.id == step.project && project.module.exists(_.name == step.module) }

          if found then step else Unset }
        . or(unanswerable(Api.Error.Reason.UnknownModule(reference)))

      val kept: List[Model.Project] = build.project.bind: project =>
        val chosen: List[Model.Module] = project.module.filter: module =>
          wanted.exists(_ == Plan.Step(project.id, module.name))

        if chosen.nil then Nil else List(project.copy(module = chosen))

      Api.Contents(file, build.copy(project = kept))

  // The cases which are chosen, each given as `option=case`: of every module which has the
  // option, as an editor's `set` line chooses.
  private def choices(chosen: List[Text]): Recipe.Choices =
    Recipe.Choices:
      Map.build: everywhere =>
        chosen.each: choice =>
          choice.cut(t"=") match
            case option :: standing :: Nil => everywhere(option.trim) = standing.trim
            case _                         => ()

  // One module as it is built for a universe: its recipe, by the names a build file has for
  // what is in it, and all that is said of its tools.
  def resolved
    ( workspace: Text, module: Text, universe: Optional[Text], chosen: Optional[List[Text]] )
  :   Api.Resolved =

    val (file, build) = declared(workspace)
    val realm: Text = universe.or(Plan.jvm)
    val picked: Recipe.Choices = choices(chosen.or(Nil))
    val step: Optional[Plan.Step] = Plan.local(module.trim, t"")

    val found: Optional[(Model.Project, Model.Module, Recipe)] = step.let: step =>
      build.project.seek(_.id == step.project).let: project =>
        project.module.seek(_.name == step.module).let: written =>
          Recipe(build, realm, picked).at(step).let((project, written, _))

    found.lay(unanswerable(Api.Error.Reason.UnknownModule(module))): (project, written, recipe) =>
      val own: Optional[Model.Universe] = written.within(realm)

      val options: List[Api.Choice] =
        (written.option + own.lay(List[Model.Axis]())(_.option)).bind: axis =>
          picked.standing(recipe.step, axis).lay(List[Api.Choice]()): standing =>
            List(Api.Choice(axis.name, standing.name, axis.`case`.map(_.name)))

      // The tools something is said of, each once; the compiler by the name it is first
      // declared with, which is the one whose defaults it has.
      val named: List[Text] = List.build: named =>
        var compiled: Boolean = false

        val seen: Set[Text] = Set.build: seen =>
          recipe.said.each: said =>
            val name: Text = said.tool.name
            val compiler: Boolean = Builtins.compilers.has(name)

            if !seen.has(name) && !(compiler && compiled) then
              seen.add(name)
              if compiler then compiled = true
              named.add(name)

      val tools: List[Api.Told] = named.map: name =>
        val compiler: Boolean = Builtins.compilers.has(name)

        val deltas: List[Model.Tool] =
          recipe.said.map(_.tool).filter: tool =>
            tool.name == name || (compiler && Builtins.compilers.has(tool.name))

        val settings: List[Api.Values] = Builtins.tools.at(name).lay(List[Api.Values]()): known =>
          Recipe.valued(deltas, known).map { (key, values) => Api.Values(key, values) }

        val options: List[Text] =
          if compiler then recipe.options else if name == Rust.tool then recipe.rustc else Nil

        Api.Told(name, Recipe.set(deltas), settings, options)

      Api.Resolved
        ( file       = file,
          module     = recipe.step.reference,
          universe   = realm,
          built      = written.builds(realm),
          toolchains = Inheritance.lineage(Inheritance.declared(build), written.used(project))
                       . map(_.name),
          sources    = recipe.sources,
          java       = recipe.java,
          rust       = recipe.rust,
          resources  = recipe.resources,
          includes   = recipe.includes.map(_.reference),
          requires   = recipe.requires.map(_.reference),
          external   = recipe.external,
          supplied   = recipe.supplied,
          plugins    = recipe.plugins.map(_.reference),
          crossings  = recipe.crossings.map { crossing =>
                         Api.Crossing(crossing.universe, crossing.step.reference) },
          hosts      = written.hosts(project, realm),
          options    = options,
          tools      = tools,
          said       = recipe.said.map { said => Api.Said(said.origin, said.tool) },
          artifacts  = written.artifact,
          obstacles  = recipe.obstacles )

  // The plan of a build of `targets`, which is not carried out: each step after those it
  // needs, or why there is none.
  def plan(workspace: Text, targets: List[Text], universe: Optional[Text]): Api.Planned =
    val (file, build) = declared(workspace)
    val named: List[Text] = targets.map(_.trim).filter(_ != t"")
    if named.nil then unanswerable(Api.Error.Reason.NoTargets)
    val realm: Text = universe.or(Plan.jvm)

    Plan.of(build, named, realm) match
      case fault: Plan.Fault =>
        Api.Planned(file, named, realm, false, fault.message, fault.bolt.text, Nil)

      case planned: Plan.Planned =>
        val steps: List[Api.PlannedStep] =
          planned.steps.linearized.map: step =>
            Api.PlannedStep
              ( step.reference, planned.steps.successors(step).to[List].map(_.reference).order(_.s) )

        Api.Planned(file, named, planned.universe, true, Unset, Unset, steps)

  private def setting(name: Text, setting: Builtins.Setting, defaults: List[Model.Assignment])
  :   Api.SettingWord =

    Api.SettingWord
      ( name, setting.option, setting.repeats,
        defaults.filter(_.key == name).bind { assignment => assignment.value.lay(Nil)(List(_)) } )

  // The names Fury knows, which a build file is held to.
  def vocabulary(): Api.Vocabulary =
    val tools: List[Api.ToolWord] = Builtins.names.to[List].order(_.s).map: name =>
      Builtins.tools.at(name).lay(Api.ToolWord(name, false, Nil, Nil, Nil)): tool =>
        val flags: List[Api.FlagWord] = tool.flags.to[List].order(_(0).s).map: (flag, known) =>
          Api.FlagWord
            ( flag, known.option, tool.standing.has(flag), known.effect == Builtins.Effect.Output )

        val settings: List[Api.SettingWord] =
          tool.settings.to[List].order(_(0).s).map { (key, known) => setting(key, known, tool.defaults) }

        val edges: List[Api.EdgeWord] = tool.edges.to[List].order(_(0).s).map: (universe, edge) =>
          Api.EdgeWord
            ( universe, edge.components.to[List].order(_.s),
              edge.settings.to[List].order(_(0).s).map { (key, known) => setting(key, known, Nil) } )

        Api.ToolWord(name, true, flags, settings, edges)

    val platforms: List[Api.Platform] =
      Builtins.platforms.to[List].order(_(0).s).map { (name, triple) => Api.Platform(name, triple) }

    val artifacts: List[Api.Deliverable] =
      Builtins.deliverables.to[List].order(_(0).s).map: (name, parameter) =>
        val platform: Text = parameter match
          case Builtins.Parameter.None     => t"none"
          case Builtins.Parameter.Optional => t"optional"
          case Builtins.Parameter.Required => t"required"

        Api.Deliverable(name, platform)

    Api.Vocabulary
      ( Builtins.universes.to[List].order(_.s), platforms, artifacts,
        Builtins.kinds.to[List].order(_.s), tools,
        templates() )

  // Fury's own templates, but for any which cannot be used, each with what may be said of
  // it: a choice with its values, the one which is the default first; a switch; and a
  // variable with its pattern, and its default where it has one.
  private def templates(): List[Api.Template] =
    val bundle: Template.Bundle = Template.Bundle.Own

    bundle.names.bind: name =>
      bundle.template(name) match
        case template: Template =>
          val parameters: List[Api.TemplateParameter] = template.parameters.map:
            case choice: Template.Choice =>
              val values: List[Text] = choice.values.map(_(0))

              Api.TemplateParameter
                ( choice.name, t"choice", choice.description,
                  choice.default :: values.filter(_ != choice.default), choice.default, Unset )

            case switch: Template.Switch =>
              Api.TemplateParameter(switch.name, t"switch", switch.description, Nil, Unset, Unset)

            case variable: Template.Variable =>
              Api.TemplateParameter
                ( variable.name, t"variable", variable.description, Nil, variable.default,
                  variable.pattern )

          List(Api.Template(template.name, template.description, parameters))

        case _ =>
          Nil

  // The schema of a build file, as this Fury reads it.
  def schema(): Api.Schema =
    Api.Schema(safely(Schemas.signature), Schemas.source(t"build.schema.tel").or(t""))

