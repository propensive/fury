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

// What building one step takes, as the build file says it, for one universe: the sources
// to compile and the resources to copy, the options its compiler is given, the steps whose
// output it is compiled against, what it takes from beyond the build, and the compiler plugins
// which are steps of the build themselves.
//
// What a step needs to be compiled is of two kinds (fury.md §6). An inclusion is part of what
// the step is: whatever includes the step is compiled against it too, and it is there when
// the step runs. A requirement is needed by the compiler alone, as a macro's own library is,
// or a file a macro reads: the step is compiled against it, and nothing else is. It is always
// a module which is required, with `require`: a file a macro reads is a resource of a module
// of its own, which has nothing to compile, and that module is required.
//
// What the code needs of where it runs is no requirement of this kind (hosts.md §8), and is
// not in a recipe: it is an `interface` of a `host` line, which `Hosts` reads.
//
// A module's toolchain is a chain of deltas (fury.md §5): the toolchains it uses and all they
// extend, each after every one it extends (`Inheritance`), then the module's own `tool`
// blocks, then those of the universe it is built for. Each may set a flag or unset one, and give a
// setting a value; a flag's last word stands, as does a setting's, unless the setting is one
// which takes every value it is given.
//
// Nothing is read from disk here, and nothing is resolved: a recipe is the build file's own
// words about one step, put in the order a compiler wants them.
case class Recipe
  ( step:      Plan.Step,
    sources:   List[Text],
    java:      List[Text],
    rust:      List[Text],
    rustc:     List[Text],
    release:   Optional[Text],
    resources: List[Text],
    options:   List[Text],
    stack:     Optional[Memory],
    javaStack: Optional[Memory],
    includes:  List[Plan.Step],
    requires:  List[Plan.Step],
    external:  List[Model.Dependency],
    supplied:  List[Model.Dependency],
    plugins:   List[Plan.Step],
    unapplied: List[Text],
    obstacles: List[Text],
    crossings: List[Recipe.Crossing],
    said:      List[Recipe.Said] )

object Recipe:
  // A step which is had for another universe than the one its includer is built for.
  case class Crossing(universe: Text, step: Plan.Step)

  // One thing which is said of a tool, and who says it: a tool's `default`, a toolchain
  // (`toolchain <name>`), the `module` itself, the block of the `universe` it is built for,
  // or the case which stands of an option (`option <name> <case>`). A recipe has them in the
  // order they are heard, so that whoever asks why a tool is given what it is can see which
  // of them had the last word.
  case class Said(origin: Text, tool: Model.Tool)

  // The cases which are chosen of the options modules declare (`set <option> <case>`): those
  // chosen of every module which has the option, as an editor chooses, and those chosen of
  // one module alone, as a command's `build` line does, which stand over them. An option of
  // which nothing is chosen has its first case, and so has one of which a case is chosen
  // which it does not have.
  case class Choices
    ( everywhere: Map[Text, Text] = Map(), modules: Map[Text, Map[Text, Text]] = Map() ):

    def chosen(step: Plan.Step, option: Text): Optional[Text] =
      modules.at(step.reference).let(_.at(option)).or(everywhere.at(option))

    // The case of an option which stands for a step.
    def standing(step: Plan.Step, axis: Model.Axis): Optional[Model.Case] =
      chosen(step, axis.name).let { name => axis.`case`.seek(_.name == name) }
      . or(axis.`case`.seek { _ => true })

    def nil: Boolean = everywhere.nil && modules.nil

  private val compiler: Text = t"scalac"

  // Each of some texts once, where it first is.
  private def once(texts: List[Text]): List[Text] =
    List.build: once =>
      val seen: Set[Text] = Set.build: seen =>
        texts.each: text =>
          if !seen.has(text) then
            seen.add(text)
            once.add(text)

  // The flags which are set once every delta has had its say, as the compiler's options, in
  // the order they were first set. A delta's `unset` is heard before its `set`.
  private def flags(deltas: List[Model.Tool], descriptor: Builtins.Tool): List[Text] =
    set(deltas).bind: flag =>
      descriptor.flags.at(flag).lay(List[Text]()) { known => List(known.option) }

  // The flags which are set once every delta has had its say, by the names a build file has
  // for them, whether or not the tool has such a flag.
  def set(deltas: List[Model.Tool]): List[Text] =
    val standing: Map[Text, Boolean] = Map.build: standing =>
      deltas.each: delta =>
        delta.unset.each { unset => if unset.value.absent then standing(unset.key) = false }
        delta.set.each { set => if set.value.absent then standing(set.key) = true }

    once(deltas.bind(_.set).filter(_.value.absent).map(_.key)).filter(standing.at(_).or(false))

  // The tool's settings once every delta has had its say, in the order their keys were first
  // given: one which repeats has each value it was given and has not since lost, and any other
  // its last. An `unset` with no value takes every value of its key away.
  private def assigned(deltas: List[Model.Tool], descriptor: Builtins.Tool): List[Text] =
    valued(deltas, descriptor).bind: (key, values) =>
      descriptor.settings.at(key).lay(List[Text]()): known =>
        values.bind { value => known.option.lay(List[Text]())(argument(_, value)) }

  // The settings of the tool which have values once every delta has had its say, each with
  // its values, by the keys a build file has for them.
  def valued(deltas: List[Model.Tool], descriptor: Builtins.Tool): List[(Text, List[Text])] =
    val standing: Map[Text, List[Text]] = Map.build: standing =>
      deltas.each: delta =>
        delta.unset.each: unset =>
          if descriptor.settings.defines(unset.key) then
            val prior: List[Text] = standing.fetch(unset.key, Nil)
            standing(unset.key) = unset.value.lay(List[Text]()) { value => prior.filter(_ != value) }

        delta.set.each: set =>
          set.value.let: value =>
            descriptor.settings.at(set.key).let: known =>
              val prior: List[Text] = standing.fetch(set.key, Nil)

              standing(set.key) =
                if !known.repeats then List(value)
                else if prior.exists(_ == value) then prior
                else prior + List(value)

    once(deltas.bind(_.set).filter(_.value.present).map(_.key)).bind: key =>
      if descriptor.settings.defines(key) then List((key, standing.at(key).or(Nil))) else Nil

  // A setting as the compiler is given it: an option which ends in a colon or an equals sign
  // takes its value in the same argument, and any other takes it in the next.
  private def argument(option: Text, value: Text): List[Text] =
    if option.ends(t":") || option.ends(t"=") then List(t"$option$value") else List(option, value)

  // The settings, in the order their keys were first given: one which repeats with each of
  // its values, and any other with its last.
  private def settings(settings: List[Model.Setting], known: Text => Optional[Builtins.Setting])
  :   List[Text] =

    val last: Map[Text, Text] = Map.build: last =>
      settings.each { setting => last(setting.key) = setting.value }

    once(settings.map(_.key)).bind: key =>
      known(key).lay(List[Text]()): descriptor =>
        val values: List[Text] =
          if descriptor.repeats then once(settings.filter(_.key == key).map(_.value))
          else last.at(key).lay(List[Text]())(List(_))

        values.bind { value => descriptor.option.lay(List[Text]())(argument(_, value)) }

  // The stack a tool is to run on, once every delta has had its say: the last size it was
  // given and has not since lost, or what its edge for the universe was given, which stands
  // over that.
  private def stack(deltas: List[Model.Tool], universe: Text): Optional[Memory] =
    var size: Optional[Text] = Unset

    deltas.each: delta =>
      delta.unset.each { unset => if unset.key == Builtins.stack then size = Unset }
      delta.set.each { set => if set.key == Builtins.stack then set.value.let { said => size = said } }

    deltas.each: delta =>
      delta.edge.each: edge =>
        if edge.name == universe then
          edge.set.each { set => if set.key == Builtins.stack then size = set.value }

    size.let(Builtins.size(_))

  // The constituents of the universe's edge, by name, in the order they were first named: a later
  // delta's word about one replaces an earlier's.
  private def components(deltas: List[Model.Tool], universe: Text): List[Model.Component] =
    val named: List[Model.Component] =
      deltas.bind(_.edge.filter(_.name == universe).bind(_.component))

    val last: Map[Text, Model.Component] = Map.build: last =>
      named.each { component => last(component.name) = component }

    once(named.map(_.name)).bind { name => last.at(name).lay(List[Model.Component]())(List(_)) }

  private def scala(glob: Text): Boolean = glob.ends(t".scala")
  private def java(glob: Text): Boolean = glob.ends(t".java")

  def apply(build: Model.Build, universe: Text = Plan.jvm, choices: Choices = Choices())
  :   Map[Plan.Step, Recipe] =

    val toolchains: Map[Text, Model.Toolchain] = Inheritance.declared(build)
    val descriptor: Optional[Builtins.Tool] = Builtins.tools.at(compiler)

    // A tool's edge is of a form, whichever platform the universe is for.
    val form: Text = Universes.base(universe)

    Map.build: recipes =>
      build.project.each: project =>
        project.module.each: module =>
          val step = Plan.Step(project.id, module.name)
          val own: Optional[Model.Universe] = module.within(universe)

          // The case which stands of each option the module has, or has in this universe.
          // An option's case says how the module is compiled and of which sources, and
          // nothing of what it is compiled against: an option is not seen from outside.
          val chosen: List[(Model.Axis, Model.Case)] =
            (module.option + own.lay(List[Model.Axis]())(_.option)).bind: axis =>
              choices.standing(step, axis).lay(List[(Model.Axis, Model.Case)]()): standing =>
                List((axis, standing))

          val cases: List[Model.Case] = chosen.map(_(1))

          val omitted: Set[Text] = own.lay(List[Text]())(_.omit).to[Set]
          val dropped: Set[Text] = cases.bind(_.omit).to[Set]
          val excluded: Set[Text] = own.lay(List[Text]())(_.exclude).to[Set]
          val obviated: Set[Text] = own.lay(List[Text]())(_.obviate).to[Set]

          // A universe leaves out sources of the module, and a case of the module or of its
          // universe.
          val written: List[Model.Source] =
            ( module.source.filter { source => !omitted.has(source.glob) } +
                own.lay(List[Model.Source]())(_.source) )
            . filter { source => !dropped.has(source.glob) } + cases.bind(_.source)

          val included: List[Model.Dependency] =
            module.include.filter { include => !excluded.has(include.module) } +
              own.lay(List[Model.Dependency]())(_.include)

          // A requirement is no part of what the step puts before others, whether it is a
          // step of the build or is from beyond it.
          val required: List[Model.Dependency] =
            module.require.filter { require => !obviated.has(require.module) } +
              own.lay(List[Model.Dependency]())(_.require)

          val heard: List[Said] =
            Inheritance.lineage(toolchains, module.used(project)).bind { toolchain =>
              toolchain.tool.map(Said(t"toolchain ${toolchain.name}", _)) } +
              module.tool.map(Said(t"module", _)) +
              own.lay(List[Model.Tool]())(_.tool).map(Said(t"universe", _)) +
              chosen.bind { (axis, standing) =>
                standing.tool.map(Said(t"option ${axis.name} ${standing.name}", _)) }

          val told: List[Model.Tool] = heard.map(_.tool)

          // The compiler is declared as `scalac` or as `proscala`, and by whichever name the
          // module has it first: what that name has by default is heard before anything
          // which is said of it. A module which has it by both is the lint's to refuse.
          val named: List[Model.Tool] = told.filter { tool => Builtins.compilers.has(tool.name) }

          val preset: List[Model.Tool] =
            named.seek { _ => true }.lay(List[Model.Tool]()): first =>
              Builtins.preset(first.name)

          val deltas: List[Model.Tool] = preset + named

          val constituents: List[Model.Component] = components(deltas, form)

          // What Rust's compiler is told, which is nothing unless the step is a crate.
          val rusty: List[Model.Tool] = told.filter(_.name == Rust.tool)

          var release: Optional[Text] = Unset
          rusty.each { tool => tool.selector.let { selector => release = selector } }

          val rustc: List[Text] = Builtins.tools.at(Rust.tool).lay(List[Text]()): descriptor =>
            flags(rusty, descriptor) + assigned(rusty, descriptor)

          val options: List[Text] = descriptor.lay(List[Text]()): descriptor =>
            val edges: List[Model.Setting] =
              deltas.bind(_.edge.filter(_.name == form).bind(_.set))

            val edge: Map[Text, Builtins.Setting] =
              descriptor.edges.at(form).let(_.settings).or(Map())

            // An edge may set what is its own, or anything the tool has, for its universe alone.
            flags(deltas, descriptor) + assigned(deltas, descriptor) +
              settings(edges, key => edge.at(key).or(descriptor.settings.at(key)))

          val obstacles: List[Text] = List.build: obstacles =>
            module.generate.each: generator =>
              obstacles.add(t"its sources are generated by $generator, which nothing runs yet")

          recipes(step) =
            Recipe
              ( step      = step,
                sources   = written.filter { source => source.form.absent && scala(source.glob) }
                            . map(_.glob),
                java      = written.filter { source => source.form.absent && java(source.glob) }
                            . map(_.glob),
                rust      = written.filter { source => source.form.absent && Rust.source(source.glob) }
                            . map(_.glob),
                rustc     = rustc,
                release   = release,
                resources = written.filter(_.form == t"resource").map(_.glob),
                options   = options,
                stack     = stack(deltas, form),
                javaStack = stack(told.filter(_.name == t"javac"), form),
                includes  = included.bind { include =>
                              Plan.local(include.module, project.id).lay(List[Plan.Step]()): need =>
                                if need == step then Nil else List(need) },
                requires  = required.bind { require =>
                              Plan.local(require.module, project.id).lay(List[Plan.Step]()): need =>
                                if need == step then Nil else List(need) },
                external  = included.filter { include =>
                              Plan.local(include.module, project.id).absent },
                supplied  = required.filter { require =>
                              Plan.local(require.module, project.id).absent },
                plugins   = constituents.bind { component =>
                              component.module.let(Plan.local(_, project.id))
                              . lay(List[Plan.Step]())(List(_)) },
                unapplied = constituents.filter(_.module.absent).map(_.name),
                obstacles = obstacles,
                crossings = included.bind { include =>
                              Plan.local(include.module, project.id).lay(List[Crossing]()): need =>
                                include.cross.map(Crossing(_, need)) },
                said      = preset.map(Said(t"default", _)) + heard )
