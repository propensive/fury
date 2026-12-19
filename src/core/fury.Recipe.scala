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

// What building one step takes, as the build file says it, for the `jvm` universe: the sources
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
// A module's toolchain is a chain of deltas (fury.md §5): the toolchain it applies, from the
// root of that toolchain's path down to its last name, then the module's own `tool` blocks,
// then those of its `universe jvm`. Each may set a flag or unset one, and give a setting a
// value; a flag's last word stands, as does a setting's, unless the setting is one which takes
// every value it is given.
//
// Nothing is read from disk here, and nothing is resolved: a recipe is the build file's own
// words about one step, put in the order a compiler wants them.
case class Recipe
  ( step:      Plan.Step,
    sources:   List[Text],
    resources: List[Text],
    options:   List[Text],
    includes:  List[Plan.Step],
    requires:  List[Plan.Step],
    external:  List[Model.Dependency],
    supplied:  List[Model.Dependency],
    plugins:   List[Plan.Step],
    unapplied: List[Text],
    obstacles: List[Text] )

object Recipe:
  private val compiler: Text = t"scalac"
  private val universe: Text = t"jvm"

  // The `tool` blocks of each toolchain, by its path: a child's are its parent's, then its own.
  private def chains(build: Model.Build): Map[Text, List[Model.Tool]] =
    Map.build: chains =>
      def recur(toolchain: Model.Toolchain, path: Text, inherited: List[Model.Tool]): Unit =
        val all: List[Model.Tool] = inherited + toolchain.tool
        chains(path) = all
        toolchain.toolchain.each { child => recur(child, t"$path/${child.name}", all) }

      build.toolchain.each { toolchain => recur(toolchain, toolchain.name, Nil) }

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
    val standing: Map[Text, Boolean] = Map.build: standing =>
      deltas.each: delta =>
        delta.unset.each { unset => if unset.value.absent then standing(unset.key) = false }
        delta.set.each { set => if set.value.absent then standing(set.key) = true }

    once(deltas.bind(_.set).filter(_.value.absent).map(_.key))
    . filter(standing.at(_).or(false))
    . bind: flag =>
        descriptor.flags.at(flag).lay(List[Text]()) { known => List(known.option) }

  // The tool's settings once every delta has had its say, in the order their keys were first
  // given: one which repeats has each value it was given and has not since lost, and any other
  // its last. An `unset` with no value takes every value of its key away.
  private def assigned(deltas: List[Model.Tool], descriptor: Builtins.Tool): List[Text] =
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
      descriptor.settings.at(key).lay(List[Text]()): known =>
        standing.at(key).or(Nil).bind(argument(known.option, _))

  // A setting as the compiler is given it: an option which ends in a colon takes its value in
  // the same argument, and any other takes it in the next.
  private def argument(option: Text, value: Text): List[Text] =
    if option.ends(t":") then List(t"$option$value") else List(option, value)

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

        values.bind(argument(descriptor.option, _))

  // The constituents of the `jvm` edge, by name, in the order they were first named: a later
  // delta's word about one replaces an earlier's.
  private def components(deltas: List[Model.Tool]): List[Model.Component] =
    val named: List[Model.Component] =
      deltas.bind(_.edge.filter(_.name == universe).bind(_.component))

    val last: Map[Text, Model.Component] = Map.build: last =>
      named.each { component => last(component.name) = component }

    once(named.map(_.name)).bind { name => last.at(name).lay(List[Model.Component]())(List(_)) }

  private def scala(glob: Text): Boolean = glob.ends(t".scala")
  private def java(glob: Text): Boolean = glob.ends(t".java")

  def apply(build: Model.Build): Map[Plan.Step, Recipe] =
    val chains: Map[Text, List[Model.Tool]] = this.chains(build)
    val descriptor: Optional[Builtins.Tool] = Builtins.tools.at(compiler)

    Map.build: recipes =>
      build.project.each: project =>
        project.module.each: module =>
          val step = Plan.Step(project.id, module.name)
          val jvm: Optional[Model.Universe] = module.universe.seek(_.name == universe)
          val omitted: Set[Text] = jvm.lay(List[Text]())(_.omit).to[Set]
          val excluded: Set[Text] = jvm.lay(List[Text]())(_.exclude).to[Set]

          val written: List[Model.Source] =
            (module.source + jvm.lay(List[Model.Source]())(_.source)).filter: source =>
              !omitted.has(source.glob)

          val included: List[Model.Dependency] =
            (module.include + jvm.lay(List[Model.Dependency]())(_.include)).filter: include =>
              !excluded.has(include.module)

          // A requirement is no part of what the step puts before others, whether it is a
          // step of the build or is from beyond it.
          val required: List[Model.Dependency] =
            (module.require + jvm.lay(List[Model.Dependency]())(_.require)).filter: require =>
              !excluded.has(require.module)

          val deltas: List[Model.Tool] =
            ( module.apply.or(project.apply).let(chains.at(_)).or(Nil) + module.tool +
                jvm.lay(List[Model.Tool]())(_.tool) )
            . filter(_.name == compiler)

          val constituents: List[Model.Component] = components(deltas)

          val options: List[Text] = descriptor.lay(List[Text]()): descriptor =>
            val edges: List[Model.Setting] =
              deltas.bind(_.edge.filter(_.name == universe).bind(_.set))

            val edge: Map[Text, Builtins.Setting] =
              descriptor.edges.at(universe).let(_.settings).or(Map())

            // An edge may set what is its own, or anything the tool has, for its universe alone.
            flags(deltas, descriptor) + assigned(deltas, descriptor) +
              settings(edges, key => edge.at(key).or(descriptor.settings.at(key)))

          val obstacles: List[Text] = List.build: obstacles =>
            module.generate.each: generator =>
              obstacles.add(t"its sources are generated by $generator, which nothing runs yet")

            if written.exists { source => source.form.absent && java(source.glob) }
            then obstacles.add(t"it has Java sources, which nothing compiles yet")

          recipes(step) =
            Recipe
              ( step      = step,
                sources   = written.filter { source => source.form.absent && scala(source.glob) }
                            . map(_.glob),
                resources = written.filter(_.form == t"resource").map(_.glob),
                options   = options,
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
                obstacles = obstacles )
