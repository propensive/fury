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
//    build builds is, whether a toolchain it uses says so, or one that toolchain extends,
//    or the module's own `tool` block.
//
// What comes from beyond the build — a dependency by its coordinate, a tool by its release —
// is no step, and is not in the plan: resolving it is `fury resolve`'s business.
//
// The whole build is first a `Digraph`, each module pointing at what it needs, since a build
// file may say anything; the plan for one module is what that module reaches in it, which must
// be a `Dag`.
object Plan:
  // The universe a build is for where none is asked for.
  val jvm: Text = t"jvm"

  case class Step(project: Text, module: Text) derives Discernible:
    def reference: Text = t"$project/$module"

  // Why a build has no plan: the module to build is not one of the build's (↯/f.33.15), a step
  // needs a module which is not (↯/f.33.16), or the steps need each other in a circle
  // (↯/f.33.17), which is given from one step round to the same step.
  enum Fault(val number: Int):
    case Unknown(reference: Text)            extends Fault(15)
    case Absent(step: Step, needed: Step)    extends Fault(16)
    case Circular(steps: List[Step])         extends Fault(17)
    case Unfit(step: Step, universe: Text)   extends Fault(21)

    def bolt: fulminate.Bolt = FuryBolts(FuryBolts.core, number)

    def message: Text = this match
      case Unknown(reference) =>
        t"there is no module $reference in this build"

      case Absent(step, needed) =>
        t"${step.reference} needs ${needed.reference}, which is not a module of this build"

      case Unfit(step, universe) =>
        t"${step.reference} is not for $universe: it names the universes it is for, and not that one"

      case Circular(steps) =>
        t"these modules need each other: ${steps.map(_.reference).join(t" → ")}"

  // The module a reference names from within `project`, when it is to a module of the build at
  // all: one name is a sibling, and two are a project and its module. A name with a dot is a
  // domain or a host contract, which is from beyond the build.
  def local(reference: Text, project: Text): Optional[Step] =
    reference.cut(t"/") match
      case name :: Nil          => if name.contains(t".") then Unset else Step(project, name)
      case owner :: name :: Nil => if owner.contains(t".") then Unset else Step(owner, name)
      case _                    => Unset

  // Whether a reference is to a host contract (hosts.md §3): a module of the platform the code
  // runs on, as `java.base` is, which is one name with a dot in it and no domain before it.
  // Nothing fetches it or builds it: whatever hosts the code provides it.
  def hosted(reference: Text): Boolean = !reference.contains(t"/") && reference.contains(t".")

  // A contract may also be named as what is fetched is, by a domain and a name within it
  // (`openssl.org/libssl`): it is of the host where a `host` line of the module, or of its
  // project, is of that domain, and says which release is meant. With no such line the same
  // words are of something to be fetched.
  def hosted(reference: Text, hosts: List[Model.Host]): Boolean =
    hosted(reference) || host(reference, hosts).present

  def host(reference: Text, hosts: List[Model.Host]): Optional[Model.Host] =
    reference.cut(t"/") match
      case owner :: _ :: Nil => hosts.seek(_.domain == owner)
      case _                 => Unset

  // The modules of the build which each of some tools, and each of its constituents, is built
  // from, added to `modules`.
  private def provided(tools: List[Model.Tool], modules: List.Builder[Text]^): Unit =
    tools.each: tool =>
      tool.module.let(modules.add(_))
      tool.edge.each(_.component.each(_.module.let(modules.add(_))))

  // The whole build: each module of the build file, with each step it needs. A step which is
  // needed and is no module of the build file has no entry of its own.
  private def needs(build: Model.Build, universe: Text): Map[Step, Set[Step]] =
    val toolchains: Map[Text, Model.Toolchain] = Inheritance.declared(build)

    Map.build: needs =>
      build.project.each: project =>
        project.module.each: module =>
          val step = Step(project.id, module.name)

          // What the step needs, as it is written: each a reference from the step's project.
          val own: Optional[Model.Universe] = module.within(universe)
          val excluded: List[Text] = own.lay(List[Text]())(_.exclude)
          val obviated: List[Text] = own.lay(List[Text]())(_.obviate)

          val written: List[Text] = List.build: written =>
            module.include.each: include =>
              if !excluded.has(include.module) then written.add(include.module)

            module.require.each: require =>
              if !obviated.has(require.module) then written.add(require.module)

            own.let: own =>
              own.include.each { include => written.add(include.module) }
              own.require.each { require => written.add(require.module) }
              provided(own.tool, written)

            module.assemble.let { assembly => written.add(assembly.module) }
            provided(Inheritance.deltas(toolchains, module.used(project)), written)
            provided(module.tool, written)

          needs(step) = Set.build: needed =>
            written.each: reference =>
              local(reference, project.id).let { need => if need != step then needed.add(need) }


  def graph(build: Model.Build, universe: Text = jvm): Digraph[Step] =
    Digraph(needs(build, universe))

  // A plan has the steps which were asked for, and every step any of them needs.
  case class Planned(targets: List[Step], steps: Dag[Step], universe: Text = jvm):
    // What the plan is of, which is too much to say where it is of many modules.
    def label: Text =
      val count: Int = targets.count { _ => true }
      if count > 4 then t"$count modules" else targets.map(_.reference).join(t", ")

  // The plan to build the module `reference` names: the steps it reaches, itself among them.
  def apply(build: Model.Build, reference: Text, universe: Text = jvm): Planned | Fault =
    of(build, List(reference), universe)

  // The plan to build each module some references name: the steps they reach between them.
  def of(build: Model.Build, references: List[Text], universe: Text = jvm): Planned | Fault =
    val needs: Map[Step, Set[Step]] = this.needs(build, universe)

    val modules: Map[Step, Model.Module] = Map.build: modules =>
      build.project.each: project =>
        project.module.each { module => modules(Step(project.id, module.name)) = module }

    val unknown: Optional[Fault] =
      references.seek { reference => !local(reference, t"").lay(false)(needs.defines(_)) }
      . let(Fault.Unknown(_))

    unknown.or:
      val targets: List[Step] = references.bind { reference => local(reference, t"").lay(Nil)(List(_)) }

      // What the targets reach, each step with what it needs; a step which is needed and is
      // no module of the build is reached too, and needs nothing.
      val reached: Map[Step, Set[Step]] = Map.build: reached =>
        def visit(step: Step): Unit =
          if !reached.defines(step) then
            val needed: Set[Step] = needs.at(step).or(Set())
            reached(step) = needed
            needed.each(visit(_))

        targets.each(visit(_))

      val absent: Optional[Fault] =
        reached.to[List].bind { (step, needed) => needed.to[List].map((step, _)) }
        . seek { (step, needed) => !needs.defines(needed) }
        . let { (step, needed) => Fault.Absent(step, needed) }

      // A step which names the universes it is for, and not the one the build is for
      val unfit: Optional[Fault] =
        (targets + reached.to[List].map(_(0)))
        . seek { step => modules.at(step).lay(false)(!_.builds(universe)) }
        . let(Fault.Unfit(_, universe))

      absent.or(unfit).or:
        val graph: Digraph[Step] = Digraph(reached)

        graph.cycle.let(Fault.Circular(_)).or:
          safely(graph.acyclic).let(Planned(targets, _, universe)).or(Fault.Circular(Nil))
