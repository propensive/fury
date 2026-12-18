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

  // The modules of the build which a tool, or one of its constituents, is built from.
  private def provided(tools: List[Model.Tool]): List[Text] =
    tools.bind: tool =>
      val constituents: List[Text] = tool.edge.bind(_.component.bind(_.module.let(List(_)).or(Nil)))
      tool.module.lay(constituents)(_ :: constituents)

  // The same for each toolchain, by its path: a child's are its parent's and its own.
  private def provisions(build: Model.Build): Map[Text, List[Text]] =
    def recur(toolchain: Model.Toolchain, path: Text, inherited: List[Text])
    :   List[(Text, List[Text])] =

      val all: List[Text] = provided(toolchain.tool).fold(inherited) { (all, one) => one :: all }

      val children: List[(Text, List[Text])] = toolchain.toolchain.bind: child =>
        recur(child, t"$path/${child.name}", all)

      (path -> all) :: children

    build.toolchain.bind { toolchain => recur(toolchain, toolchain.name, Nil) }.to[Map]

  // The whole build: each module of the build file, pointing at each step it needs. A step
  // which is needed and is no module of the build file is a node here all the same.
  def graph(build: Model.Build): Digraph[Step] =
    val provisions: Map[Text, List[Text]] = this.provisions(build)

    val needs: List[(Step, Set[Step])] = build.project.bind: project =>
      project.module.map: module =>
        val step = Step(project.id, module.name)
        val applied: Optional[Text] = module.apply.or(project.apply)

        val written: List[List[Text]] =
          List
            ( module.include.map(_.module),
              module.universe.bind(_.include.map(_.module)),
              module.assemble.let { assembly => List(assembly.module) }.or(Nil),
              applied.let(provisions.at(_)).or(Nil),
              provided(module.tool),
              module.universe.bind { universe => provided(universe.tool) } )

        val needed: List[Step] = written.bind(_.bind(local(_, project.id).let(List(_)).or(Nil)))
        step -> needed.filter(_ != step).to[Set]

    Digraph(needs.to[Map])

  case class Planned(target: Step, steps: Dag[Step])

  // The plan to build the module `reference` names: the steps it reaches, itself among them.
  def apply(build: Model.Build, reference: Text): Planned | Fault =
    val modules: Set[Step] =
      build.project.bind: project =>
        project.module.map { module => Step(project.id, module.name) }

      . to[Set]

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
