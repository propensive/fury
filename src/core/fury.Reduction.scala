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

import charsets.utf8Charset
import errorDiagnostics.emptyDiagnostics
import filesystemBackends.javaBaseFilesystem
import parsing.trackPositions
import textSanitizers.skipSanitizer
import pyrocosm.{Filing, Tool}

object EditFailed extends Status(33, t"the build file could not be rewritten")

// `fury edit reduce`: rewrite the build file as its transitive reduction, with no dependency
// written which a module has anyway.
//
// A module is compiled against what it includes and what it requires, and against whatever
// those include, and so on (`Recipe`). So an `include` says nothing where another of the
// module's includes already reaches the same module through includes alone; and a `require`
// says nothing where any other of its includes or requirements does. Only those are taken
// away: an inclusion which is reached only through a requirement stays, because a requirement
// is not passed on to whatever includes the module, and the inclusion is.
//
// A module is built for each universe it names, or for whichever is asked for if it names
// none, and what it needs may differ between them: a universe has dependencies of its own, and takes others away (`exclude`,
// `obviate`). A dependency written for the whole module is taken away only if it says nothing
// in every universe it is for, and one written for a universe if it says nothing there. A
// module which names universes reaches nothing in one it does not name. What is from beyond the build
// is never taken away, since nothing here knows what it reaches.
//
// The file is not written out anew: each line is deleted from the document as it was read,
// by TEL's own operation for that (TEL §22.2, `Tel.Mutation.Op.Delete`), which keeps every
// comment, blank line and remark of what is left. The result is read again before it is
// written, and is written only if every module is compiled against just what it was.
object Reduction:
  type Outcome = Exit | Tool.Missing.type | Tool.Failed.type | EditFailed.type

  private val jvm: Text = t"jvm"

  // One line which need not be written: the `index`th `keyword` (`include` or `require`) of a
  // module, or of the `universe`th universe of it, counting each from nought.
  case class Excess
    ( project:   Int,
      module:    Int,
      universe:  Optional[Int],
      keyword:   Text,
      index:     Int,
      owner:     Plan.Step,
      reference: Text )
  derives Discernible:

    def pointer: Tel.Pointer =
      val module: Tel.Pointer =
        Tel.Pointer.Empty / (t"project", project) / (t"module", this.module)

      universe.lay(module)(module / (t"universe", _)) / (keyword, index)

  // What each module is, by the step it is, and what it reaches in each universe.
  private class Reach(build: Model.Build):
    val modules: Map[Plan.Step, Model.Module] = Map.build: modules =>
      build.project.each: project =>
        project.module.each { module => modules(Plan.Step(project.id, module.name)) = module }

    val universes: List[Text] =
      (jvm :: build.project.bind(_.module).bind(_.universe).bind(_.name)).to[Set].to[List]

    def named(module: Model.Module, universe: Text): Optional[Model.Universe] =
      module.within(universe)

    def builds(module: Model.Module, universe: Text): Boolean = module.builds(universe)

    def available(step: Plan.Step, universe: Text): Boolean =
      modules.at(step).lay(false)(builds(_, universe))

    private def steps(step: Plan.Step, references: List[Text], universe: Text): List[Plan.Step] =
      references.bind: reference =>
        Plan.local(reference, step.project).lay(List[Plan.Step]()): need =>
          if need == step || !available(need, universe) then Nil else List(need)

    // The modules of the build a module includes in a universe, and those it requires.
    def includes(step: Plan.Step, universe: Text): List[Plan.Step] =
      modules.at(step).lay(List[Plan.Step]()): module =>
        if !builds(module, universe) then Nil else
          val own: Optional[Model.Universe] = named(module, universe)
          val excluded: List[Text] = own.lay(List[Text]())(_.exclude)

          val written: List[Text] =
            module.include.map(_.module).filter(!excluded.has(_)) +
              own.lay(List[Text]())(_.include.map(_.module))

          steps(step, written, universe)

    def requires(step: Plan.Step, universe: Text): List[Plan.Step] =
      modules.at(step).lay(List[Plan.Step]()): module =>
        if !builds(module, universe) then Nil else
          val own: Optional[Model.Universe] = named(module, universe)
          val obviated: List[Text] = own.lay(List[Text]())(_.obviate)

          val written: List[Text] =
            module.require.map(_.module).filter(!obviated.has(_)) +
              own.lay(List[Text]())(_.require.map(_.module))

          steps(step, written, universe)

    // What each module passes on in each universe: every module its includes reach. A step is
    // given nothing before it is visited, so that a build whose modules need each other in a
    // circle, which has no plan, still has an answer here.
    private val reached: Map[Text, Map[Plan.Step, Set[Plan.Step]]] = Map.build: reached =>
      universes.each: universe =>
        reached(universe) = Map.build: reach =>
          def visit(step: Plan.Step): Set[Plan.Step] =
            if reach.defines(step) then reach.fetch(step, Set()) else
              reach(step) = Set()

              val found: Set[Plan.Step] = Set.build: found =>
                includes(step, universe).each: need =>
                  found.add(need)
                  visit(need).each(found.add(_))

              reach(step) = found
              found

          build.project.each: project =>
            project.module.each { module => visit(Plan.Step(project.id, module.name)) }

    def reach(step: Plan.Step, universe: Text): Set[Plan.Step] =
      reached.at(universe).let(_.at(step)).or(Set())

    // Whether one of some modules, other than `need` itself, passes `need` on.
    def covered(need: Plan.Step, providers: List[Plan.Step], universe: Text): Boolean =
      providers.exists { provider => provider != need && reach(provider, universe).has(need) }

    // What a module is compiled against in a universe, and what it passes on.
    def classpath(step: Plan.Step, universe: Text): Set[Plan.Step] = Set.build: classpath =>
      (includes(step, universe) + requires(step, universe)).each: need =>
        classpath.add(need)
        reach(need, universe).each(classpath.add(_))

  // Every line of the build which need not be written, in the order they are in.
  def excesses(build: Model.Build): List[Excess] =
    val reach = Reach(build)

    List.build: excesses =>
      build.project.indexed.each: (project, projectIndex) =>
        project.module.indexed.each: (module, moduleIndex) =>
          val step = Plan.Step(project.id, module.name)

          def need(reference: Text): Optional[Plan.Step] =
            Plan.local(reference, project.id).let { need => if need == step then Unset else need }

          // The universes a dependency written for the whole module is for.
          def relevant(reference: Text, need: Plan.Step, removed: Model.Universe => List[Text])
          :   List[Text] =

            reach.universes.filter: universe =>
              reach.builds(module, universe) && reach.available(need, universe) &&
                !reach.named(module, universe).lay(false)(removed(_).has(reference))

          def providers(universe: Text, requirement: Boolean): List[Plan.Step] =
            if requirement then reach.includes(step, universe) + reach.requires(step, universe)
            else reach.includes(step, universe)

          def whole(keyword: Text, written: List[Model.Dependency], requirement: Boolean): Unit =
            written.indexed.each: (dependency, index) =>
              need(dependency.module).let: need =>
                val universes: List[Text] =
                  relevant
                    ( dependency.module,
                      need,
                      universe => if requirement then universe.obviate else universe.exclude )

                val excess: Boolean =
                  !universes.nil && universes.all: universe =>
                    reach.covered(need, providers(universe, requirement), universe)

                if excess then
                  excesses.add:
                    Excess
                      ( projectIndex.n0, moduleIndex.n0, Unset, keyword, index.n0, step,
                        dependency.module )

          def variant
            ( keyword:     Text,
              universe:    Model.Universe,
              position:    Int,
              written:     List[Model.Dependency],
              requirement: Boolean )
          :   Unit =

            // A block which names several universes says the same of each, so a line of it need
            // not be written only if it need not be in any of them.
            written.indexed.each: (dependency, index) =>
              need(dependency.module).let: need =>
                val excess: Boolean =
                  !universe.name.nil && universe.name.all: name =>
                    reach.available(need, name) &&
                      reach.covered(need, providers(name, requirement), name)

                if excess then
                  excesses.add:
                    Excess
                      ( projectIndex.n0, moduleIndex.n0, position, keyword, index.n0, step,
                        dependency.module )

          whole(t"include", module.include, false)
          whole(t"require", module.require, true)

          module.universe.indexed.each: (universe, index) =>
            variant(t"include", universe, index.n0, universe.include, false)
            variant(t"require", universe, index.n0, universe.require, true)

  // Whether every module of one build is compiled against just what it is in another, and
  // passes on just the same, in every universe.
  def equivalent(before: Model.Build, after: Model.Build): Boolean =
    val left = Reach(before)
    val right = Reach(after)

    def same(one: Set[Plan.Step], other: Set[Plan.Step]): Boolean =
      one.to[List].all(other.has(_)) && other.to[List].all(one.has(_))

    left.modules.keys.to[List].all: step =>
      left.universes.all: universe =>
        same(left.classpath(step, universe), right.classpath(step, universe)) &&
          same(left.reach(step, universe), right.reach(step, universe))

  // The build file's text without some of its lines, each deleted from the document as it was
  // read. The last is deleted first, so that those before it are still where they were.
  def rewritten(source: Text, excesses: List[Excess]): Optional[Text] =
    val deletions: List[Tel.Mutation.Op] =
      excesses.reverse.map(_.pointer).map(Tel.Mutation.Op.Delete(_))

    val parsed: Optional[Tel] =
      recover:
        case error: Tel.Error => Unset

      . protect(source.load[Tel].root)

    parsed.let: document =>
      safely(Tel.Mutation(document, deletions)).let(_.show)

  def run(directory: Text)(using Stdio, Environment): Outcome =
    Buildfile.in(directory).lay[Outcome](Check.missing(directory)): reading =>
      reading.build.lay[Outcome](Tool.Failed): build =>
        val file: Text = reading.file.encode
        val found: List[Excess] = excesses(build)

        def refuse(reason: Text): Outcome =
          Err.println(t"fury: $file was not rewritten: $reason")
          EditFailed

        if found.nil then
          Out.println(t"fury: $file is its transitive reduction already")
          Exit.Ok
        else
          safely(reading.file.read[Text]).lay(refuse(t"it could not be read")): source =>
            rewritten(source, found).lay(refuse(t"its lines could not be deleted")): text =>
              val (reduced, problems) = Buildfile.parse(text, file)

              reduced.lay(refuse(t"what was left of it was not a build")): reduced =>
                if !problems.nil then refuse(t"what was left of it had problems")
                else if !equivalent(build, reduced)
                then refuse(t"a module would be compiled against something else")
                else
                  Filing.replace(reading.file, text)
                  val modules: Int = found.map(_.owner).to[Set].to[List].count(_ => true)
                  val left: Int = excesses(reduced).count(_ => true)

                  val count: Int = found.count(_ => true)
                  Out.println(t"fury: $file: $count dependencies deleted from $modules modules")

                  if left > 0 then Out.println(t"fury: $left more may be deleted by running it again")
                  Exit.Ok
