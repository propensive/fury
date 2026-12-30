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

// What `fury check` finds in a build file which is valid against its schema (fury.md §9): what
// the schema cannot say, because it depends on the registry or on another part of the file.
//
//  - What the registry does not have: a universe, an application type, a presumption kind, a
//    tool which is neither built in nor given by a module, and a flag, a setting or an edge
//    which a built-in tool does not have. None of these can be classified, so none can be
//    hashed (builds.md §3.1).
//  - What names something the file does not declare: a toolchain a project or a module
//    uses or another extends, the module a command builds or runs or an editor is shown, the artifact or the option it selects, the
//    argument a `run` line refers to, the module a module assembles or a constituent is built
//    from, and the tool a `generate` line names.
//  - What is declared twice where it may be once, and an `unset` with nothing to take away.
//  - A module which, in a universe it names, needs a module which names universes and not
//    that one.
//  - A requirement of the host (`require java.base`) where no `host` line says which release
//    of the host is meant, which is a warning.
//  - What toolchains leave undecided: one which extends itself, and two which say different
//    things of one flag, setting or constituent where nothing which extends or uses them
//    both says which it is to be (`Inheritance`).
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
// ↯/f.35.1 to ↯/f.35.10, and one variant for each thing it finds in that construct. A code is
// never reused, so the codes of the findings which are no longer made stay retired: ↯/f.35.2,
// ↯/f.35.3, ↯/f.35.4.1 to ↯/f.35.4.5, ↯/f.35.5, ↯/f.35.6.2, ↯/f.35.6.3, ↯/f.35.6.5,
// ↯/f.35.6.7, ↯/f.35.7 and ↯/f.35.8.2 to ↯/f.35.8.12.
//
// A finding also has its place: the keyword path (a TELP's components) of the line it is about,
// by which `Buildfile` finds that line in the file. It is held last component first, as it is
// made: a line's place is its parent's with a keyword and an index before it.
object Lint:
  case class Finding(error: Boolean, code: fulminate.Bolt, message: Text, place: List[Text]):
    def severity: Text = if error then t"error" else t"warning"

  // A keyword path under construction: a keyword, and its index among the lines of that keyword
  // where the keyword repeats.
  private case class Place(components: List[Text] = Nil):
    def /(keyword: Text): Place = Place(keyword :: components)
    def /(keyword: Text, index: Ordinal): Place = Place(t"${index.n0}" :: keyword :: components)

  // A tool as a toolchain makes it usable: the flags which are set, and whether its descriptor
  // is its release's rather than the registry's.
  private case class Usable(flags: Set[Text], distributed: Boolean)
  private type Tools = Map[Text, Usable]

  // What the whole file declares, which a part of it may name.
  private case class Scope
    ( modules:    Map[(Text, Text), Model.Module],
      toolchains: Map[Text, Model.Toolchain] ):

    // The tools which some toolchains, and all they extend, make usable.
    def tools(names: List[Text]): Tools = varied(Map(), Inheritance.deltas(toolchains, names))

  def apply(build: Model.Build): List[Finding] =
    // A name which is declared twice is that of its first declaration.
    val modules: Map[(Text, Text), Model.Module] = Map.build: modules =>
      build.project.each: project =>
        project.module.each: module =>
          val name = (project.id, module.name)
          if !modules.defines(name) then modules(name) = module

    val scope = Scope(modules, Inheritance.declared(build))

    val registries = build.registry.indexed.map: (registry, index) =>
      val place = Place() / (t"registry", index)
      val layer = t"registry layer ${registry.coordinate}"
      refuse(code(1), place, t"$layer: registry layers are not supported")

    val commands = build.command.indexed.bind: (command, index) =>
      this.command(scope, command, Place() / (t"command", index))

    val declared = build.toolchain.indexed.bind: (toolchain, index) =>
      val place = Place() / (t"toolchain", index)
      this.toolchain(scope, toolchain, place)

    val projects = build.project.indexed.bind: (project, index) =>
      this.project(scope, project, Place() / (t"project", index))

    val editors = build.editor.lay(List[Finding]())(editor(scope, _, Place() / t"editor"))

    registries +
        commands +
        editors +
        duplicates(build.toolchain.map(_.name), Place(), t"toolchain", code(5, 1), t"") +
        declared +
        duplicates(build.project.map(_.id), Place(), t"project", code(7, 1), t"") +
        projects +
        extractions(build)

  private def code(error: Int, variant: Int = 0): fulminate.Bolt =
    FuryBolts(FuryBolts.lint, error, variant)

  private def refuse(code: fulminate.Bolt, place: Place, message: Text): Finding =
    Finding(true, code, message, place.components)

  private def caution(code: fulminate.Bolt, place: Place, message: Text): Finding =
    Finding(false, code, message, place.components)

  // Each name after the first of those which are the same, at its own line.
  private def duplicates
    ( names: List[Text], parent: Place, keyword: Text, code: fulminate.Bolt, at: Text )
  :   List[Finding] =

    names.indexed.group(_(0)).values.bind:
      case _ :: again =>
        again.map: (name, index) =>
          refuse(code, parent / (keyword, index), t"$at$keyword $name is declared twice")

      case _ =>
        Nil

  // The flags a tool has set before anything is said of it.
  private def standing(tool: Text): Set[Text] =
    Builtins.tools.at(tool).lay(Set[Text]())(_.standing)

  // The Scala compiler is one tool with two names, and a module has it by one: where what is
  // usable has it by both, nothing says which defaults it began with.
  private def twice(tools: Tools, place: Place, at: Text): List[Finding] =
    if !Builtins.compilers.to[List].all(tools.defines(_)) then Nil else List:
      val message = t"$at: the Scala compiler is declared as both scalac and proscala"
      refuse(code(6, 15), place, message)

  // As `twice`, of what some toolchains come to with declarations over them, where no one of
  // the toolchains has the compiler by both names itself, which is found where it is declared.
  private def mixed(scope: Scope, names: List[Text], usable: Tools, place: Place, at: Text)
  :   List[Finding] =

    if names.exists { name => !twice(scope.tools(List(name)), place, at).nil } then Nil
    else twice(usable, place, at)

  // The tools of a toolchain after declarations which are deltas over it.
  private def varied(tools: Tools, deltas: List[Model.Tool]): Tools =
    if deltas.nil then tools else
      val varied = Map.thaw(tools)

      deltas.each: delta =>
        val prior: Usable = varied.fetch(delta.name, Usable(standing(delta.name), false))
        val unset: Set[Text] = delta.unset.filter(_.value.absent).map(_.key).to[Set]

        val flags: Set[Text] = Set.build: flags =>
          prior.flags.each { flag => if !unset.has(flag) then flags.add(flag) }
          delta.set.each { set => if set.value.absent then flags.add(set.key) }

        varied(delta.name) = Usable(flags, prior.distributed || delta.module.present)

      Map.freeze(varied)

  // A module of the build by a reference to it from `project`, or from no project: `Unset` when
  // the reference is to a module of this build which does not exist, and the reference itself
  // when it is to something beyond the build, which is not looked for here.
  private def resolve(scope: Scope, reference: Text, project: Optional[Text])
  :   Optional[Text | Model.Module] =

    reference.cut(t"/") match
      case name :: Nil =>
        project.lay(Unset): project =>
          if name.contains(t".") then reference else scope.modules.at((project, name))

      case owner :: name :: Nil =>
        if owner.contains(t".") then reference else scope.modules.at((owner, name))

      case _ =>
        Unset

  private def local(scope: Scope, reference: Text, project: Optional[Text])
  :   Optional[Model.Module] =

    resolve(scope, reference, project) match
      case module: Model.Module => module
      case _                    => Unset

  private def command(scope: Scope, command: Model.Command, place: Place): List[Finding] =
    val at = t"command ${command.name}"
    val arguments: Set[Text] = command.argument.map(_.key).to[Set]

    def missing(keyword: Text, reference: Text, place: Place): Finding =
      refuse(code(4, 11), place, t"$at: $keyword $reference: there is no such module in this build")

    def selections(module: Model.Module, set: List[Model.Selection], step: Place, line: Text)
    :   List[Finding] =

      set.indexed.bind: (selection, index) =>
        val here = t"$at: $line: set ${selection.option} ${selection.`case`}"
        val place = step / (t"set", index)

        val absent: List[Finding] =
          List(refuse(code(4, 6), place, t"$here: the module has no option ${selection.option}"))

        module.option.seek(_.name == selection.option).lay(absent): axis =>
          if axis.`case`.exists(_.name == selection.`case`) then Nil else List:
            val option = t"option ${selection.option}"
            refuse(code(4, 7), place, t"$here: $option has no case ${selection.`case`}")

    val builds = command.build.indexed.bind: (build, index) =>
      val step = place / (t"build", index)
      val line = t"build ${build.module}"

      val absent = List(missing(t"build", build.module, step))

      local(scope, build.module, Unset).lay(absent): module =>
        val names: List[Text] = module.artifact.map(_.path)

        val artifacts = build.artifact.indexed.bind: (artifact, index) =>
          if names.exists(_ == artifact) then Nil else List:
            val message = t"$at: $line: artifact $artifact: the module has no artifact at that path"
            refuse(code(4, 8), step / (t"artifact", index), message)

        val unselected =
          val several: Boolean = names match
            case _ :: _ :: _ => true
            case _           => false

          if !several || !build.artifact.nil then Nil else List:
            val list = names.join(t", ")
            val message = t"$at: $line: the module has several artifacts, and none is chosen: $list"
            refuse(code(4, 9), step, message)

        artifacts + unselected + selections(module, build.set, step, line)

    val runs = command.run.indexed.bind: (run, index) =>
      val step = place / (t"run", index)
      val line = t"run ${run.module}"

      val undeclared = run.argument.bind: argument =>
        if !argument.starts(t"$$") || arguments.has(argument.skip(1)) then Nil
        else List:
          refuse(code(4, 10), step, t"$at: $line: $argument is not an argument of the command")

      undeclared +
        local(scope, run.module, Unset).lay(List(missing(t"run", run.module, step))): module =>
          selections(module, run.set, step, line)

    val extracts = command.extract.indexed.bind: (extract, index) =>
      if local(scope, extract.module, Unset).present then Nil
      else List(missing(t"extract", extract.module, place / (t"extract", index)))

    // A command is run by its name, as `fury <name>`, so it may not have the name of one of
    // Fury's own subcommands.
    val shadowed =
      if !Commanding.reserved.has(command.name) then Nil else List:
        val message = t"$at: fury ${command.name} is fury's own command, so no command may have its name"
        refuse(code(4, 12), place, message)

    shadowed + builds + runs + extracts

  // What an editor is shown (↯/f.35.10): each module it names is one of the build, and is
  // named once; each universe it prefers is one the registry has, and is preferred once; and
  // each case it chooses is of an option which a module it is shown has, is a case which that
  // option has in one of them, and is the one case chosen of that option.
  private def editor(scope: Scope, editor: Model.Editor, place: Place): List[Finding] =
    val at = t"editor"

    val absent = editor.module.indexed.bind: (reference, index) =>
      if local(scope, reference, Unset).present then Nil else List:
        val message = t"$at: module $reference: there is no such module in this build"
        refuse(code(10, 1), place / (t"module", index), message)

    val shown: List[Model.Module] =
      if editor.module.nil then scope.modules.values.to[List]
      else editor.module.bind { reference => local(scope, reference, Unset).lay(List[Model.Module]())(List(_)) }

    val universes = editor.preferred.bind: name =>
      if Universes.known(name) then Nil else List:
        val message = t"$at: universe $name: the registry has no such universe"
        refuse(code(10, 3), place / t"universe", message)

    val repeated = editor.preferred.indexed.group(_(0)).values.bind:
      case _ :: again =>
        again.map: (name, _) =>
          refuse(code(10, 4), place / t"universe", t"$at: universe $name is preferred twice")

      case _ =>
        Nil

    val selections = editor.set.indexed.bind: (selection, index) =>
      val here = t"$at: set ${selection.option} ${selection.`case`}"
      val line = place / (t"set", index)

      val axes: List[Model.Axis] = shown.bind: module =>
        (module.option + module.universe.bind(_.option)).filter(_.name == selection.option)

      if axes.nil then
        List(refuse(code(10, 5), line, t"$here: no module the editor is shown has an option ${selection.option}"))
      else if axes.exists(_.`case`.exists(_.name == selection.`case`)) then Nil
      else List(refuse(code(10, 6), line, t"$here: option ${selection.option} has no case ${selection.`case`}"))

    val chosen = editor.set.map(_.option).indexed.group(_(0)).values.bind:
      case _ :: again =>
        again.map: (name, index) =>
          refuse(code(10, 7), place / (t"set", index), t"$at: a case of option $name is chosen twice")

      case _ =>
        Nil

    absent + duplicates(editor.module, place, t"module", code(10, 2), t"$at: ") + universes +
      repeated + selections + chosen

  // The toolchains among `names` which the file does not declare, at the line which names them.
  private def undeclared
    ( scope: Scope, names: List[Text], at: Text, line: Place, keyword: Text, code: fulminate.Bolt )
  :   List[Finding] =

    names.filter(!scope.toolchains.defines(_)).map: name =>
      refuse(code, line, t"$at: $keyword $name: there is no such toolchain")

  // What some toolchains which are used or extended together leave undecided, for all that
  // `own` says after them. `known` has the subjects of conflicts which have been found where
  // they arise, in one of the toolchains itself, and are not found again here.
  private def undecided
    ( scope: Scope,
      names: List[Text],
      own:   List[Model.Tool],
      known: List[Inheritance.Subject],
      at:    Text,
      line:  Place,
      code:  fulminate.Bolt )
  :   List[Finding] =

    Inheritance.conflicts(scope.toolchains, names, own)
    . filter { conflict => !known.exists(_ == conflict.subject) }
    . map: conflict =>
        refuse(code, line, t"$at: ${conflict.message}, and nothing here says which it is to be")

  // The subjects of the conflicts which each of some toolchains has in itself.
  private def inherent(scope: Scope, names: List[Text]): List[Inheritance.Subject] =
    names.bind { name => Inheritance.conflicts(scope.toolchains, List(name), Nil).map(_.subject) }

  private def toolchain(scope: Scope, toolchain: Model.Toolchain, place: Place): List[Finding] =
    val at = t"toolchain ${toolchain.name}"
    val tools = toolchain.tool
    val extended: List[Text] = toolchain.extended
    val root: Boolean = extended.nil
    val line = place / t"extend"

    val circular = Inheritance.circle(scope.toolchains, toolchain.name).lay(Nil): circle =>
      List(refuse(code(5, 3), line, t"$at: it extends itself: ${circle.join(t" → ")}"))

    val conflicts =
      undecided(scope, extended, tools, inherent(scope, extended), at, line, code(5, 4))

    // Each declaration is a delta over those before it.
    var before: Tools = scope.tools(extended)

    val declared = tools.indexed.bind: (tool, index) =>
      val found = this.tool(scope, tool, at, place / (t"tool", index), before, root)
      before = varied(before, List(tool))
      found

    undeclared(scope, extended, at, line, t"extend", code(5, 2)) + circular + conflicts +
      declared + twice(before, place, at)

  // One declaration of a tool, in a toolchain or as a delta over one: `inherited` is what was
  // usable before it, and `root` says that nothing was.
  private def tool
    ( scope:     Scope,
      tool:      Model.Tool,
      at:        Text,
      place:     Place,
      inherited: Tools,
      root:      Boolean )
  :   List[Finding] =

    val here = t"$at: tool ${tool.name}"
    val descriptor: Optional[Builtins.Tool] = Builtins.tools.at(tool.name)
    val defaulted: Text => Boolean = key => descriptor.lay(false)(_.defaulted(key))

    // A tool which nothing has declared yet has what it has by default.
    val prior: Optional[Usable] = inherited.at(tool.name)
    val set: Set[Text] = prior.lay(standing(tool.name))(_.flags)
    val distributed: Boolean = tool.module.present || prior.lay(false)(_.distributed)

    val unknown =
      if Builtins.names.has(tool.name) || distributed then Nil else List:
        val message = t"$here: it is not a built-in tool, and no module is named to provide it"
        refuse(code(6, 1), place, message)

    // An `unset` which takes nothing away. Only a flag is followed from the toolchains one
    // extends, so only a flag is known not to be set; a setting is held to this in a
    // toolchain which extends none alone.
    val flagged: Text => Boolean = key => descriptor.lay(false)(_.flags.defines(key))

    val unsets = tool.unset.indexed.bind: (unset, index) =>
      val line = place / (t"unset", index)
      val key = unset.key

      if defaulted(key) && (unset.value.present || set.has(key) || !flagged(key)) then Nil
      else if root then List:
        val message = t"$here: unset $key: the toolchain extends none to take it from"
        caution(code(6, 9), line, message)
      else if unset.value.present || set.has(key) then Nil
      else if descriptor.lay(false)(_.settings.defines(key)) then Nil
      else List(caution(code(6, 10), line, t"$here: unset $key: the flag is not set"))

    val constituents = tool.edge.indexed.bind: (edge, index) =>
      val block = place / (t"edge", index)

      edge.component.indexed.bind: (component, index) =>
        component.module.lay(Nil): module =>
          if resolve(scope, module, Unset).present then Nil else List:
            val what = t"$here: edge ${edge.name}: component ${component.name}"
            val message = t"$what: there is no module $module in this build"
            refuse(code(6, 11), block / (t"component", index) / t"module", message)

    val described = descriptor.lay(List[Finding]()): descriptor =>
      val name = tool.name

      // A name with no value is a flag's, and one with a value a setting's key; an `unset`
      // of a setting may be of its key alone.
      // A setting which is a size has one for its value.
      def sized(line: Place, keyword: Text, key: Text, value: Optional[Text]): List[Finding] =
        val size: Boolean = descriptor.settings.at(key).lay(false)(_.size)

        value.lay(List[Finding]()): value =>
          if !size || Builtins.size(value).present then Nil else List:
            val form = t"a size is a whole number and K, M or G, from 64K to 4G"
            refuse(code(6, 14), line, t"$here: $keyword $key $value: $form")

      def assignments(keyword: Text, assignments: List[Model.Assignment]): List[Finding] =
        assignments.indexed.bind: (assignment, index) =>
          val key = assignment.key
          val line = place / (keyword, index)
          val flag = descriptor.flags.defines(key)
          val setting = descriptor.settings.defines(key)

          if assignment.value.absent then
            if flag || setting && keyword == t"unset" then Nil
            else if setting then List:
              refuse(code(6, 12), line, t"$here: $keyword $key: the setting needs a value")
            else List(refuse(code(6, 4), line, t"$here: $keyword $key: $name has no such flag"))
          else
            if setting then sized(line, keyword, key, assignment.value)
            else if flag then List:
              refuse(code(6, 13), line, t"$here: $keyword $key: a flag takes no value")
            else List(refuse(code(6, 6), line, t"$here: $keyword $key: $name has no such setting"))

      val assigned = assignments(t"set", tool.set) + assignments(t"unset", tool.unset)

      val edges = tool.edge.indexed.bind: (edge, index) =>
        val block = place / (t"edge", index)

        val absent: List[Finding] =
          List(refuse(code(6, 8), block, t"$here: edge ${edge.name}: $name has no such edge"))

        descriptor.edges.at(edge.name).lay(absent): known =>
          edge.set.indexed.bind: (setting, index) =>
            val key = setting.key

            if known.settings.defines(key) || descriptor.settings.defines(key) then
              sized(block / (t"set", index), t"edge ${edge.name}: set", key, setting.value)
            else List:
              val message = t"$here: edge ${edge.name}: set $key: $name has no such setting"
              refuse(code(6, 6), block / (t"set", index), message)

      assigned + edges

    unknown + described + unsets + constituents

  private def project(scope: Scope, project: Model.Project, place: Place): List[Finding] =
    val at = t"project ${project.id}"

    // A conflict among the toolchains the project uses is found once, here, and not again in
    // each module which uses them because the project does.
    val shared: List[Text] = project.used
    val known: List[Inheritance.Subject] = inherent(scope, shared)
    val unsettled = undecided(scope, shared, Nil, known, at, place / t"use", code(7, 3))
    val doubled = mixed(scope, shared, scope.tools(shared), place / t"use", at)

    val modules = project.module.indexed.bind: (module, index) =>
      val here = t"$at: module ${module.name}"
      val line = place / (t"module", index)
      val names: List[Text] = module.used(project)
      val inherited: Tools = scope.tools(names)
      val deltas = module.tool

      val own: List[Text] = module.use.lay(List[Text]())(_.toolchain)

      val conflicts =
        undecided(scope, own, deltas, inherent(scope, own), here, line / t"use", code(8, 23))
      val usable: Tools = varied(inherited, deltas)

      // The project's toolchains are held to this once, for the project.
      val doubled =
        if module.use.absent && deltas.nil then Nil
        else mixed(scope, names, usable, line, here)

      var before: Tools = inherited

      val tools = deltas.indexed.bind: (tool, index) =>
        val found = this.tool(scope, tool, here, line / (t"tool", index), before, false)
        before = varied(before, List(tool))
        found

      val universes = module.universe.indexed.bind: (universe, index) =>
        val block = line / (t"universe", index)

        // What the module is compiled against in this universe must be for it too.
        val needed: List[Text] =
          module.include.map(_.module).filter(!universe.exclude.has(_)) +
            universe.include.map(_.module) +
            module.require.map(_.module).filter(!universe.obviate.has(_)) +
            universe.require.map(_.module)

        val unfit = needed.bind: reference =>
          local(scope, reference, project.id).lay(List[Finding]()): need =>
            universe.name.bind: name =>
              if need.builds(name) then Nil else List:
                val message =
                  t"$here: universe $name: it needs $reference, which is not for $name"

                refuse(code(8, 25), block, message)

        val unknown = universe.name.bind: name =>
          if Universes.known(name) then Nil else List:
            val message = t"$here: universe $name: the registry has no such universe"
            refuse(code(8, 1), block, message)

        val there = t"$here: universe ${universe.name.join(t" ")}"

        val axes = (universe.integration, universe.option)

        unknown + unfit + overlay(scope, there, block, usable, universe.tool, universe.presume, axes)

      // A universe is named by one block, and once in it: each name after the first of those
      // which are the same, at the line of the block which names it again.
      val again: List[Finding] =
        module.universe.indexed.bind { (universe, index) => universe.name.map((_, index)) }
        . group(_(0)).values.bind:
            case _ :: again =>
              again.map: (name, index) =>
                val message = t"$here: universe $name is declared twice"
                refuse(code(8, 20), line / (t"universe", index), message)

            case _ =>
              Nil

      val assemble = module.assemble.lay(Nil): assembly =>
        if resolve(scope, assembly.module, project.id).present then Nil else List:
          val message = t"$here: assemble ${assembly.module}: there is no such module in this build"
          refuse(code(8, 15), line / t"assemble", message)

      val artifacts = module.artifact.indexed.bind: (artifact, index) =>
        val family: Text = artifact.`type`.cut(t"/").head
        val bound: Boolean = artifact.`type`.contains(t"/")
        val platform: Text = artifact.`type`.skip(family.length + 1)
        val what = t"$here: artifact ${artifact.path}"
        val block = line / (t"artifact", index)

        // The path is beneath wherever the artifact is put, and names a file there.
        val parts: List[Text] = artifact.path.cut(t"/")

        val astray: List[Finding] =
          if !parts.exists { part => part == t"" || part == t"." || part == t".." } then Nil
          else List:
            val message = t"$what: an artifact's path is relative, and has no empty, . or .. part"
            refuse(code(8, 26), block, message)

        val unknown: List[Finding] =
          List(refuse(code(8, 16), block, t"$what: the registry has no application type $family"))

        astray + Builtins.deliverables.at(family).lay(unknown):
          case Builtins.Parameter.None if bound =>
            val message = t"$what: the application type $family takes no parameter"
            List(refuse(code(8, 16), block, message))

          case Builtins.Parameter.Required if !bound =>
            val message = t"$what: the application type $family needs a parameter after a /"
            List(refuse(code(8, 16), block, message))

          case _ if bound && Builtins.native.has(family) && !Builtins.platforms.defines(platform) =>
            val message =
              t"$what: the registry has no platform $platform; it is named as linux/amd64 is"

            List(refuse(code(8, 16), block, message))

          case _ if bound && family == Linking.packaged && !Builtins.clients.defines(platform) =>
            val message = t"$what: xek has no client for $platform"
            List(refuse(code(8, 16), block, message))

          case _ =>
            Nil

      // What a host provides is not required, as a module is: it is an interface of its host.
      val hosts = module.require.indexed.bind: (require, index) =>
        if require.module.contains(t"/") || !require.module.contains(t".") then Nil else List:
          val message =
            t"$here: require ${require.module}: what a host provides is an interface of its "+
              t"host line, and is not required"

          refuse(code(8, 24), line / (t"require", index), message)

      // What is had by its address is known by its hash, and by nothing else.
      def addressed(keyword: Text, written: List[Model.Dependency], parent: Place): List[Finding] =
        written.indexed.bind: (dependency, index) =>
          val at: Place = parent / (keyword, index)

          // What is had for another universe as well is a module of the build which is built
          // for it, and is included: a compiler plugin, or a file, is of one universe.
          val crossings: List[Finding] = dependency.cross.bind: universe =>
            val what: Text = t"$here: $keyword ${dependency.module}: cross $universe"

            val target: Optional[Model.Module] =
              Plan.local(dependency.module, project.id).let: step =>
                scope.modules.at((step.project, step.module))

            if keyword != t"include" then List(refuse(code(8, 31), at, t"$what: only what is included is had for another universe"))
            else if !Universes.known(universe) then List(refuse(code(8, 31), at, t"$what: the registry has no universe $universe"))
            else target.lay(List(refuse(code(8, 31), at, t"$what: only a module of the build is had for another universe"))): module =>
              if module.builds(universe) then Nil
              else List(refuse(code(8, 31), at, t"$what: ${dependency.module} is not built for $universe"))

          crossings + (if Fetching.remote(dependency.module) then
            if dependency.hash.present then Nil else List:
              val message =
                t"$here: $keyword ${dependency.module}: it has no hash; `fury edit hash` writes it"

              caution(code(8, 27), at, message)
          else if dependency.hash.absent then Nil else List:
            val message =
              t"$here: $keyword ${dependency.module}: a hash is of a file which is had by its address"

            refuse(code(8, 28), at, message))

      val addresses: List[Finding] =
        addressed(t"include", module.include, line) + addressed(t"require", module.require, line) +
          module.universe.indexed.bind: (universe, index) =>
            val block = line / (t"universe", index)
            addressed(t"include", universe.include, block) +
              addressed(t"require", universe.require, block)

      val generates = module.generate.indexed.bind: (generator, index) =>
        if usable.defines(generator) then Nil else List:
          val where: Text =
            if names.nil then t"the module uses no toolchain which has"
            else t"${names.join(t", ")} has no"

          val message = t"$here: generate $generator: $where tool $generator"
          refuse(code(8, 18), line / (t"generate", index), message)

      val artifactNames = module.artifact.map(_.path)

      undeclared(scope, own, here, line / t"use", t"use", code(8, 14)) +
        conflicts +
        doubled +
        tools +
        kinds(here, line, t"presume", module.presume) +
        kinds(here, line, t"guarantee", module.guarantee) +
        assemble +
        artifacts +
        duplicates(artifactNames, line, t"artifact", code(8, 17), t"$here: ") +
        generates +
        hosts +
        hosted(module.host, line, here) +
        addresses +
        axes(scope, here, line, usable, (module.integration, module.option)) +
        universes +
        again

    undeclared(scope, shared, at, place / t"use", t"use", code(7, 2)) +
      unsettled +
      doubled +
      hosted(project.host, place, at) +
      duplicates(project.module.map(_.name), place, t"module", code(8, 13), t"$at: ") +
      modules

  // A host is known by the domain of its steward and a name of that steward's choosing, and
  // is written once in one place.
  private def hosted(hosts: List[Model.Host], place: Place, at: Text): List[Finding] =
    hosts.indexed.bind: (host, index) =>
      val line = place / (t"host", index)

      val named: List[Finding] = host.name.cut(t"/") match
        case domain :: name :: Nil if domain.contains(t".") && name != t"" => Nil

        case _ =>
          val message = t"$at: host ${host.name} is not the domain of its steward and a name"
          List(refuse(code(8, 30), line, t"$message (openjdk.org/jdk)"))

      val twice: List[Finding] =
        if !hosts.indexed.exists { (other, earlier) => earlier < index && other.name == host.name }
        then Nil
        else List(refuse(code(8, 29), line, t"$at: host ${host.name} is written twice"))

      named + twice

  // A presumption or a guarantee is of a kind, which decides the discipline it is held to.
  private def kinds(at: Text, place: Place, keyword: Text, presumptions: List[Model.Presumption])
  :   List[Finding] =

    presumptions.indexed.bind: (presumption, index) =>
      if Builtins.kinds.has(presumption.kind) then Nil else List:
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
  :   List[Finding] =

    val deltas = tools

    var before: Tools = usable

    val declared = deltas.indexed.bind: (tool, index) =>
      val found = this.tool(scope, tool, at, place / (t"tool", index), before, false)
      before = varied(before, List(tool))
      found

    declared +
      kinds(at, place, t"presume", presume) +
      this.axes(scope, at, place, varied(usable, deltas), axes)

  // A module's axes, or a block's: the integrations, then the options.
  private def axes
    ( scope:  Scope,
      at:     Text,
      place:  Place,
      usable: Tools,
      axes:   (List[Model.Axis], List[Model.Axis]) )
  :   List[Finding] =

    def each(keyword: Text, axes: List[Model.Axis]): List[Finding] =
      axes.indexed.bind: (axis, index) =>
        val block = place / (keyword, index)
        val here = t"$at: $keyword ${axis.name}"

        duplicates(axis.`case`.map(_.name), block, t"case", code(8, 22), t"$here: ") +
          axis.`case`.indexed.bind: (choice, index) =>
            val there = t"$here: case ${choice.name}"
            val line = block / (t"case", index)
            val nested = (choice.integration, choice.option)
            overlay(scope, there, line, usable, choice.tool, choice.presume, nested)

    each(t"integration", axes(0)) + each(t"option", axes(1))

  // The feedback-loop lint (builds.md §14.5): an extraction destination matched by any source
  // glob would feed the next build's inputs.
  private def extractions(build: Model.Build): List[Finding] =
    val globs: List[Text] = build.project.bind(_.module.bind(_.source.map(_.glob)))

    build.command.indexed.bind: (command, index) =>
      command.extract.indexed.bind: (extract, step) =>
        globs.filter { glob => globMatches(glob, extract.path) }.map: glob =>
          val at = t"command ${command.name}: extract to ${extract.path}"
          val place = Place() / (t"command", index) / (t"extract", step)
          refuse(code(9), place, t"$at matches source $glob (a feedback loop)")

  // `**` spans directories, `*` a name, `?` a character; everything else is literal, as
  // kaleidoscope reads a glob.
  private def globMatches(glob: Text, path: Text): Boolean = Glob.parse(glob).matches(path)
