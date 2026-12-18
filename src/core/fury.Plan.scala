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

// The plan of a build (fury.md §1): the steps which building one module takes, and which of
// them each needs first. It is a DAG, and it is known from the build file alone, before
// anything runs.
//
// So far a step is a module, and not yet an edge at a cell: a module's universes, its
// artifacts and its axes do not multiply its steps. A step needs:
//
//  - each module of the build it includes, in its own body or in a universe's;
//  - the module it assembles;
//  - each constituent its toolchain names by a module of the build, as a compiler plugin the
//    build builds is, whether the toolchain it applies says so, or one that toolchain is a
//    child of, or the module's own `tool` block.
//
// What comes from beyond the build — a dependency by its coordinate, a tool by its release —
// is no step, and is not in the plan: resolving it is `fury resolve`'s business.
//
// The whole build is first a `Digraph`, each module pointing at what it needs, since a build
// file may say anything; the plan for one module is what that module reaches in it, which must
// be a `Dag`.
object Plan:
  case class Step(project: Text, module: Text) derives Discernible:
    def reference: Text = t"$project/$module"

  // Why a build has no plan: the module to build is not one of the build's (↯/f.33.15), a step
  // needs a module which is not (↯/f.33.16), or the steps need each other in a circle
  // (↯/f.33.17), which is given from one step round to the same step.
  enum Fault(val number: Int):
    case Unknown(reference: Text)            extends Fault(15)
    case Absent(step: Step, needed: Step)    extends Fault(16)
    case Circular(steps: List[Step])         extends Fault(17)

    def bolt: fulminate.Bolt = FuryBolts(FuryBolts.core, number)

    def message: Text = this match
      case Unknown(reference) =>
        t"there is no module $reference in this build"

      case Absent(step, needed) =>
        t"${step.reference} needs ${needed.reference}, which is not a module of this build"

      case Circular(steps) =>
        t"these modules need each other: ${steps.map(_.reference).join(t" → ")}"

  // The module a reference names from within `project`, when it is to a module of the build at
  // all: one name is a sibling, and two are a project and its module. A name with a dot is a
  // domain or a host contract, which is from beyond the build.
  private def local(reference: Text, project: Text): Optional[Step] =
    reference.cut(t"/") match
      case name :: Nil          => if name.contains(t".") then Unset else Step(project, name)
      case owner :: name :: Nil => if owner.contains(t".") then Unset else Step(owner, name)
      case _                    => Unset

  // The modules of the build which each of some tools, and each of its constituents, is built
  // from, added to `modules`.
  private def provided(tools: List[Model.Tool], modules: List.Builder[Text]^): Unit =
    tools.each: tool =>
      tool.module.let(modules.add(_))
      tool.edge.each(_.component.each(_.module.let(modules.add(_))))

  // The same for each toolchain, by its path: a child's are its parent's and its own.
  private def provisions(build: Model.Build): Map[Text, List[Text]] =
    Map.build: provisions =>
      def recur(toolchain: Model.Toolchain, path: Text, inherited: List[Text]): Unit =
        val all: List[Text] = List.build: all =>
          inherited.each(all.add(_))
          provided(toolchain.tool, all)

        provisions(path) = all
        toolchain.toolchain.each { child => recur(child, t"$path/${child.name}", all) }

      build.toolchain.each { toolchain => recur(toolchain, toolchain.name, Nil) }

  // The whole build: each module of the build file, pointing at each step it needs. A step
  // which is needed and is no module of the build file is a node here all the same.
  def graph(build: Model.Build): Digraph[Step] =
    val provisions: Map[Text, List[Text]] = this.provisions(build)

    val needs: Map[Step, Set[Step]] = Map.build: needs =>
      build.project.each: project =>
        project.module.each: module =>
          val step = Step(project.id, module.name)

          // What the step needs, as it is written: each a reference from the step's project.
          val written: List[Text] = List.build: written =>
            module.include.each { include => written.add(include.module) }
            module.universe.each(_.include.each { include => written.add(include.module) })
            module.assemble.let { assembly => written.add(assembly.module) }
            module.apply.or(project.apply).let(provisions.at(_)).let(_.each(written.add(_)))
            provided(module.tool, written)
            module.universe.each { universe => provided(universe.tool, written) }

          needs(step) = Set.build: needed =>
            written.each: reference =>
              local(reference, project.id).let { need => if need != step then needed.add(need) }

    Digraph(needs)

  case class Planned(target: Step, steps: Dag[Step])

  // The plan to build the module `reference` names: the steps it reaches, itself among them.
  def apply(build: Model.Build, reference: Text): Planned | Fault =
    val modules: Set[Step] = Set.build: modules =>
      build.project.each: project =>
        project.module.each { module => modules.add(Step(project.id, module.name)) }

    local(reference, t"").let { step => if modules.has(step) then step else Unset }
    . lay[Planned | Fault](Fault.Unknown(reference)): target =>
        safely(graph(build).descendants(target)).lay[Planned | Fault](Fault.Unknown(reference)):
          reached =>
            val absent: Optional[Fault] =
              reached.edges.to[List].seek { (step, needed) => !modules.has(needed) }.let:
                (step, needed) => Fault.Absent(step, needed)

            absent.or:
              reached.cycle.let(Fault.Circular(_)).or:
                safely(reached.acyclic).let(Planned(target, _)).or(Fault.Circular(Nil))
