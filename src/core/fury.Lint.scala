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

import scala.collection.immutable as sci

import soundness.*

// What `fury check` finds in a build file which is valid against its schema (fury.md §9): what
// the schema cannot say, because it depends on the registry or on another part of the file.
//
//  - What the registry does not have: a universe, an application type, a presumption kind, a
//    tool which is neither built in nor given by a module, and a flag, a setting or an edge
//    which a built-in tool does not have. None of these can be classified, so none can be
//    hashed (builds.md §3.1).
//  - What names something the file does not declare: a toolchain a project or a module
//    applies, the module a command builds or runs, the artifact or the option it selects, the
//    argument a `run` line refers to, the module a module assembles or a constituent is built
//    from, and the tool a `generate` line names.
//  - What is declared twice where it may be once, and an `unflag` with nothing to take away.
//
// A finding is an error, but for a subtraction which subtracts nothing, which is a warning.
// Whether a dependency resolves is not looked at: an `include` no source satisfies is `fury
// resolve`'s finding, and so is the release of a tool, of a constituent or of a host contract.
//
// The lint once refused whatever the first milestone could not build — every universe but
// `jvm`, child toolchains, artifacts, `run` — and warned of what it would ignore. Nothing is
// built by `fury check`, so it no longer does: a build file is held to what it says, and what
// a Fury cannot yet build is for the command which builds to refuse.
//
// Each finding has a bolt code: one error for each kind of construct the lint looks at, from
// ↯/f.35.1 to ↯/f.35.9, and one variant for each thing it finds in that construct. A code is
// never reused, so the codes of the findings which are no longer made stay retired: ↯/f.35.2,
// ↯/f.35.3, ↯/f.35.4.1 to ↯/f.35.4.5, ↯/f.35.5, ↯/f.35.6.2, ↯/f.35.6.3, ↯/f.35.6.5,
// ↯/f.35.6.7, ↯/f.35.7 and ↯/f.35.8.2 to ↯/f.35.8.12.
//
// A finding also has its place: the keyword path (a TELP's components) of the line it is about,
// by which `Buildfile` finds that line in the file.
object Lint:
  case class Finding(error: Boolean, code: fulminate.Bolt, message: Text, place: sci.List[Text]):
    def severity: Text = if error then t"error" else t"warning"

  // A keyword path under construction: a keyword, and its index among the lines of that keyword
  // where the keyword repeats.
  private case class Place(components: sci.List[Text] = sci.Nil):
    def /(keyword: Text): Place = Place(components :+ keyword)
    def /(keyword: Text, index: Int): Place = Place(components :+ keyword :+ t"$index")

  // A tool as a toolchain makes it usable: the flags which are set, and whether its descriptor
  // is its release's rather than the registry's.
  private case class Usable(flags: sci.Set[Text], distributed: Boolean)
  private type Tools = sci.Map[Text, Usable]

  // What the whole file declares, which a part of it may name.
  private case class Scope
    ( modules:    sci.Map[(Text, Text), Model.Module],
      toolchains: sci.Map[Text, Tools] )

  def apply(build: Model.Build): List[Finding] =
    // A name which is declared twice is that of its first declaration.
    val modules: sci.Map[(Text, Text), Model.Module] =
      build.project.stdlib.flatMap: project =>
        project.module.stdlib.map { module => (project.id, module.name) -> module }

      . reverse.toMap

    val scope = Scope(modules, toolchains(build))

    val registries = build.registry.stdlib.zipWithIndex.map: (registry, index) =>
      val place = Place() / (t"registry", index)
      val layer = t"registry layer ${registry.coordinate}"
      refuse(code(1), place, t"$layer: registry layers are not supported")

    val commands = build.command.stdlib.zipWithIndex.flatMap: (command, index) =>
      this.command(scope, command, Place() / (t"command", index))

    val declared = build.toolchain.stdlib.zipWithIndex.flatMap: (toolchain, index) =>
      val place = Place() / (t"toolchain", index)
      this.toolchain(scope, toolchain, toolchain.name, place, Unset)

    val projects = build.project.stdlib.zipWithIndex.flatMap: (project, index) =>
      this.project(scope, project, Place() / (t"project", index))

    val all: sci.List[Finding] =
      registries ++
        commands ++
        duplicates(build.toolchain.stdlib.map(_.name), Place(), t"toolchain", code(5, 1), t"") ++
        declared ++
        duplicates(build.project.stdlib.map(_.id), Place(), t"project", code(7, 1), t"") ++
        projects ++
        extractions(build)

    List.from(all)

  private def code(error: Int, variant: Int = 0): fulminate.Bolt =
    FuryBolts(FuryBolts.lint, error, variant)

  private def refuse(code: fulminate.Bolt, place: Place, message: Text): Finding =
    Finding(true, code, message, place.components)

  private def caution(code: fulminate.Bolt, place: Place, message: Text): Finding =
    Finding(false, code, message, place.components)

  // Each name after the first of those which are the same, at its own line.
  private def duplicates
    ( names: sci.List[Text], parent: Place, keyword: Text, code: fulminate.Bolt, at: Text )
  :   sci.List[Finding] =

    names.zipWithIndex.flatMap: (name, index) =>
      if names.indexOf(name) == index then sci.Nil
      else sci.List(refuse(code, parent / (keyword, index), t"$at$keyword $name is declared twice"))

  // The tools each toolchain makes usable, by the toolchain's path: a child's are its parent's,
  // changed by its own declarations.
  private def toolchains(build: Model.Build): sci.Map[Text, Tools] =
    def recur(toolchain: Model.Toolchain, path: Text, inherited: Tools): sci.List[(Text, Tools)] =
      val tools: Tools = varied(inherited, toolchain.tool.stdlib)

      (path -> tools) :: toolchain.toolchain.stdlib.flatMap: child =>
        recur(child, t"$path/${child.name}", tools)

    build.toolchain.stdlib.flatMap(toolchain => recur(toolchain, toolchain.name, sci.Map())).toMap

  // The tools of a toolchain after declarations which are deltas over it.
  private def varied(tools: Tools, deltas: sci.List[Model.Tool]): Tools =
    deltas.foldLeft(tools): (tools, delta) =>
      val prior: Usable = tools.getOrElse(delta.name, Usable(sci.Set(), false))
      val flags: sci.Set[Text] = prior.flags ++ delta.flag.stdlib -- delta.unflag.stdlib
      tools.updated(delta.name, Usable(flags, prior.distributed || delta.module.present))

  // A module of the build by a reference to it from `project`, or from no project: `Unset` when
  // the reference is to a module of this build which does not exist, and the reference itself
  // when it is to something beyond the build, which is not looked for here.
  private def resolve(scope: Scope, reference: Text, project: Optional[Text])
  :   Optional[Text | Model.Module] =

    reference.cut(t"/").stdlib match
      case sci.List(name) =>
        project.lay(Unset): project =>
          if name.contains(t".") then reference else scope.modules.get((project, name)) match
            case Some(module) => module
            case None         => Unset

      case sci.List(owner, name) =>
        if owner.contains(t".") then reference else scope.modules.get((owner, name)) match
          case Some(module) => module
          case None         => Unset

      case _ =>
        Unset

  private def local(scope: Scope, reference: Text, project: Optional[Text])
  :   Optional[Model.Module] =

    resolve(scope, reference, project) match
      case module: Model.Module => module
      case _                    => Unset

  private def command(scope: Scope, command: Model.Command, place: Place): sci.List[Finding] =
    val at = t"command ${command.name}"
    val arguments: sci.Set[Text] = command.arg.stdlib.map(_.name).toSet

    def missing(keyword: Text, reference: Text, place: Place): Finding =
      refuse(code(4, 11), place, t"$at: $keyword $reference: there is no such module in this build")

    def selections(module: Model.Module, set: sci.List[Model.Selection], step: Place, line: Text)
    :   sci.List[Finding] =

      set.zipWithIndex.flatMap: (selection, index) =>
        val here = t"$at: $line: set ${selection.option} ${selection.`case`}"
        val place = step / (t"set", index)

        module.option.stdlib.find(_.name == selection.option) match
          case None =>
            sci.List:
              refuse(code(4, 6), place, t"$here: the module has no option ${selection.option}")

          case Some(axis) =>
            if axis.`case`.stdlib.exists(_.name == selection.`case`) then sci.Nil else sci.List:
              val option = t"option ${selection.option}"
              refuse(code(4, 7), place, t"$here: $option has no case ${selection.`case`}")

    val builds = command.build.stdlib.zipWithIndex.flatMap: (build, index) =>
      val step = place / (t"build", index)
      val line = t"build ${build.module}"

      val absent = sci.List(missing(t"build", build.module, step))

      local(scope, build.module, Unset).lay(absent): module =>
        val names: sci.List[Text] = module.artifact.stdlib.map(_.name)

        val artifacts = build.artifact.stdlib.zipWithIndex.flatMap: (artifact, index) =>
          if names.contains(artifact) then sci.Nil else sci.List:
            val message = t"$at: $line: artifact $artifact: the module has no artifact of that name"
            refuse(code(4, 8), step / (t"artifact", index), message)

        val unselected =
          if names.length < 2 || !build.artifact.nil then sci.Nil else sci.List:
            val list = names.mkString(", ").tt
            val message = t"$at: $line: the module has several artifacts, and none is named: $list"
            refuse(code(4, 9), step, message)

        artifacts ++ unselected ++ selections(module, build.set.stdlib, step, line)

    val runs = command.run.stdlib.zipWithIndex.flatMap: (run, index) =>
      val step = place / (t"run", index)
      val line = t"run ${run.module}"

      val undeclared = run.argument.stdlib.flatMap: argument =>
        if !argument.starts(t"$$") || arguments.contains(argument.skip(1)) then sci.Nil
        else sci.List:
          refuse(code(4, 10), step, t"$at: $line: $argument is not an argument of the command")

      undeclared ++
        local(scope, run.module, Unset).lay(sci.List(missing(t"run", run.module, step))): module =>
          selections(module, run.set.stdlib, step, line)

    val extracts = command.extract.stdlib.zipWithIndex.flatMap: (extract, index) =>
      if local(scope, extract.module, Unset).present then sci.Nil
      else sci.List(missing(t"extract", extract.module, place / (t"extract", index)))

    builds ++ runs ++ extracts

  private def toolchain
    ( scope:     Scope,
      toolchain: Model.Toolchain,
      path:      Text,
      place:     Place,
      inherited: Optional[Tools] )
  :   sci.List[Finding] =

    val at = t"toolchain $path"
    val tools = toolchain.tool.stdlib

    val declared = tools.zipWithIndex.flatMap: (tool, index) =>
      val before: Tools = varied(inherited.or(sci.Map()), tools.take(index))
      this.tool(scope, tool, at, place / (t"tool", index), before, inherited.absent)

    val children = toolchain.toolchain.stdlib.zipWithIndex.flatMap: (child, index) =>
      val usable: Tools = varied(inherited.or(sci.Map()), tools)
      this.toolchain(scope, child, t"$path/${child.name}", place / (t"toolchain", index), usable)

    val names = toolchain.toolchain.stdlib.map(_.name)

    declared ++ duplicates(names, place, t"toolchain", code(5, 1), t"$at: ") ++ children

  // One declaration of a tool, in a toolchain or as a delta over one: `inherited` is what was
  // usable before it, and `root` says that nothing was.
  private def tool
    ( scope:     Scope,
      tool:      Model.Tool,
      at:        Text,
      place:     Place,
      inherited: Tools,
      root:      Boolean )
  :   sci.List[Finding] =

    val here = t"$at: tool ${tool.name}"
    val prior: Option[Usable] = inherited.get(tool.name)
    val descriptor: Option[Builtins.Tool] = Builtins.tools.get(tool.name)
    val distributed: Boolean = tool.module.present || prior.exists(_.distributed)

    val unknown =
      if Builtins.names.contains(tool.name) || distributed then sci.Nil else sci.List:
        val message = t"$here: it is not a built-in tool, and no module is named to provide it"
        refuse(code(6, 1), place, message)

    val unflags = tool.unflag.stdlib.zipWithIndex.flatMap: (flag, index) =>
      val line = place / (t"unflag", index)

      if root then sci.List:
        val message = t"$here: unflag $flag: a root toolchain has nothing to take a flag from"
        caution(code(6, 9), line, message)
      else if prior.exists(_.flags.contains(flag)) then sci.Nil
      else sci.List(caution(code(6, 10), line, t"$here: unflag $flag: the flag is not set"))

    val constituents = tool.edge.stdlib.zipWithIndex.flatMap: (edge, index) =>
      val block = place / (t"edge", index)

      edge.component.stdlib.zipWithIndex.flatMap: (component, index) =>
        component.module.lay(sci.Nil): module =>
          if resolve(scope, module, Unset).present then sci.Nil else sci.List:
            val what = t"$here: edge ${edge.name}: component ${component.name}"
            val message = t"$what: there is no module $module in this build"
            refuse(code(6, 11), block / (t"component", index) / t"module", message)

    val described = descriptor.fold(sci.Nil): descriptor =>
      val name = tool.name

      val flags = (tool.flag.stdlib.map(_ -> t"flag") ++ tool.unflag.stdlib.map(_ -> t"unflag"))
      val counts = scala.collection.mutable.Map[Text, Int]()

      val unknownFlags = flags.flatMap: (flag, keyword) =>
        val index = counts.getOrElse(keyword, 0)
        counts(keyword) = index + 1

        if descriptor.flags.contains(flag) then sci.Nil
        else sci.List:
          val message = t"$here: $keyword $flag: $name has no such flag"
          refuse(code(6, 4), place / (keyword, index), message)

      val settings = tool.set.stdlib.zipWithIndex.flatMap: (setting, index) =>
        if descriptor.settings.contains(setting.key) then sci.Nil else sci.List:
          val message = t"$here: set ${setting.key}: $name has no such setting"
          refuse(code(6, 6), place / (t"set", index), message)

      val edges = tool.edge.stdlib.zipWithIndex.flatMap: (edge, index) =>
        val block = place / (t"edge", index)

        descriptor.edges.get(edge.name) match
          case None =>
            sci.List(refuse(code(6, 8), block, t"$here: edge ${edge.name}: $name has no such edge"))

          case Some(known) =>
            edge.set.stdlib.zipWithIndex.flatMap: (setting, index) =>
              val key = setting.key

              if known.settings.contains(key) || descriptor.settings.contains(key) then sci.Nil
              else sci.List:
                val message = t"$here: edge ${edge.name}: set $key: $name has no such setting"
                refuse(code(6, 6), block / (t"set", index), message)

      unknownFlags ++ settings ++ edges

    unknown ++ described ++ unflags ++ constituents

  private def project(scope: Scope, project: Model.Project, place: Place): sci.List[Finding] =
    val at = t"project ${project.id}"

    def applied(reference: Optional[Text], at: Text, place: Place, code: fulminate.Bolt)
    :   sci.List[Finding] =

      reference.lay(sci.Nil): reference =>
        if scope.toolchains.contains(reference) then sci.Nil else sci.List:
          refuse(code, place / t"apply", t"$at: apply $reference: there is no such toolchain")

    val modules = project.module.stdlib.zipWithIndex.flatMap: (module, index) =>
      val here = t"$at: module ${module.name}"
      val line = place / (t"module", index)
      val path: Optional[Text] = module.apply.or(project.apply)
      val inherited: Tools = path.let(scope.toolchains.get(_).getOrElse(sci.Map())).or(sci.Map())
      val deltas = module.tool.stdlib
      val usable: Tools = varied(inherited, deltas)

      val tools = deltas.zipWithIndex.flatMap: (tool, index) =>
        val before: Tools = varied(inherited, deltas.take(index))
        this.tool(scope, tool, here, line / (t"tool", index), before, false)

      val universes = module.universe.stdlib.zipWithIndex.flatMap: (universe, index) =>
        val block = line / (t"universe", index)

        val unknown =
          if Builtins.universes.contains(universe.name) then sci.Nil else sci.List:
            val message = t"$here: universe ${universe.name}: the registry has no such universe"
            refuse(code(8, 1), block, message)

        val there = t"$here: universe ${universe.name}"

        val axes = (universe.integration, universe.option)

        unknown ++ overlay(scope, there, block, usable, universe.tool, universe.presume, axes)

      val assemble = module.assemble.lay(sci.Nil): assembly =>
        if resolve(scope, assembly.module, project.id).present then sci.Nil else sci.List:
          val message = t"$here: assemble ${assembly.module}: there is no such module in this build"
          refuse(code(8, 15), line / t"assemble", message)

      val artifacts = module.artifact.stdlib.zipWithIndex.flatMap: (artifact, index) =>
        val family: Text = artifact.`type`.cut(t"/").stdlib.head
        val bound: Boolean = artifact.`type`.contains(t"/")
        val what = t"$here: artifact ${artifact.name}"
        val block = line / (t"artifact", index)

        Builtins.deliverables.get(family) match
          case None =>
            val message = t"$what: the registry has no application type $family"
            sci.List(refuse(code(8, 16), block, message))

          case Some(Builtins.Parameter.None) if bound =>
            val message = t"$what: the application type $family takes no parameter"
            sci.List(refuse(code(8, 16), block, message))

          case Some(Builtins.Parameter.Required) if !bound =>
            val message = t"$what: the application type $family needs a parameter after a /"
            sci.List(refuse(code(8, 16), block, message))

          case _ =>
            sci.Nil

      val generates = module.generate.stdlib.zipWithIndex.flatMap: (generator, index) =>
        if usable.contains(generator) then sci.Nil else sci.List:
          val where: Text = path.lay(t"the module applies no toolchain which has"): path =>
            t"toolchain $path has no"

          val message = t"$here: generate $generator: $where tool $generator"
          refuse(code(8, 18), line / (t"generate", index), message)

      val artifactNames = module.artifact.stdlib.map(_.name)

      applied(module.apply, here, line, code(8, 14)) ++
        tools ++
        kinds(here, line, t"presume", module.presume) ++
        kinds(here, line, t"guarantee", module.guarantee) ++
        assemble ++
        artifacts ++
        duplicates(artifactNames, line, t"artifact", code(8, 17), t"$here: ") ++
        generates ++
        axes(scope, here, line, usable, (module.integration, module.option)) ++
        universes ++
        duplicates(module.universe.stdlib.map(_.name), line, t"universe", code(8, 20), t"$here: ")

    applied(project.apply, at, place, code(7, 2)) ++
      duplicates(project.module.stdlib.map(_.name), place, t"module", code(8, 13), t"$at: ") ++
      modules

  // A presumption or a guarantee is of a kind, which decides the discipline it is held to.
  private def kinds(at: Text, place: Place, keyword: Text, presumptions: List[Model.Presumption])
  :   sci.List[Finding] =

    presumptions.stdlib.zipWithIndex.flatMap: (presumption, index) =>
      if Builtins.kinds.contains(presumption.kind) then sci.Nil else sci.List:
        val what = t"$keyword ${presumption.kind} ${presumption.name}"
        val message = t"$at: $what: the registry has no presumption kind ${presumption.kind}"
        refuse(code(8, 19), place / (keyword, index), message)

  // What a universe's block or an axis's case says over its module: its tools are deltas over
  // the module's, and its axes have cases of their own.
  private def overlay
    ( scope:       Scope,
      at:          Text,
      place:       Place,
      usable:      Tools,
      tools:       List[Model.Tool],
      presume:     List[Model.Presumption],
      axes:        (List[Model.Axis], List[Model.Axis]) )
  :   sci.List[Finding] =

    val deltas = tools.stdlib

    val declared = deltas.zipWithIndex.flatMap: (tool, index) =>
      val before: Tools = varied(usable, deltas.take(index))
      this.tool(scope, tool, at, place / (t"tool", index), before, false)

    declared ++
      kinds(at, place, t"presume", presume) ++
      this.axes(scope, at, place, varied(usable, deltas), axes)

  // A module's axes, or a block's: the integrations, then the options.
  private def axes
    ( scope:  Scope,
      at:     Text,
      place:  Place,
      usable: Tools,
      axes:   (List[Model.Axis], List[Model.Axis]) )
  :   sci.List[Finding] =

    def each(keyword: Text, axes: List[Model.Axis]): sci.List[Finding] =
      axes.stdlib.zipWithIndex.flatMap: (axis, index) =>
        val block = place / (keyword, index)
        val here = t"$at: $keyword ${axis.name}"

        duplicates(axis.`case`.stdlib.map(_.name), block, t"case", code(8, 22), t"$here: ") ++
          axis.`case`.stdlib.zipWithIndex.flatMap: (choice, index) =>
            val there = t"$here: case ${choice.name}"
            val line = block / (t"case", index)
            val nested = (choice.integration, choice.option)
            overlay(scope, there, line, usable, choice.tool, choice.presume, nested)

    each(t"integration", axes(0)) ++ each(t"option", axes(1))

  // The feedback-loop lint (builds.md §14.5): an extraction destination matched by any source
  // glob would feed the next build's inputs.
  private def extractions(build: Model.Build): sci.List[Finding] =
    val globs: sci.List[Text] =
      build.project.stdlib.flatMap(_.module.stdlib.flatMap(_.source.stdlib.map(_.glob)))

    build.command.stdlib.zipWithIndex.flatMap: (command, index) =>
      command.extract.stdlib.zipWithIndex.flatMap: (extract, step) =>
        globs.filter { glob => globMatches(glob, extract.path) }.map: glob =>
          val at = t"command ${command.name}: extract to ${extract.path}"
          val place = Place() / (t"command", index) / (t"extract", step)
          refuse(code(9), place, t"$at matches source $glob (a feedback loop)")

  // `**` spans directories, `*` a name, `?` a character; everything else is literal, as
  // kaleidoscope reads a glob.
  private def globMatches(glob: Text, path: Text): Boolean = Glob.parse(glob).matches(path)
