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

import pyrocosm.{Attend, Manner, Tool}

// What an editor is shown of the build (`fury editor`).
//
// A source file may be compiled in more than one way: for each universe its module is built
// for, and with each case of each option its module has. Whoever reads the file in an editor
// wants one of them, and the same one whatever else is being built at the time; the `editor`
// block of the build file says which. It chooses, of everything the build could make, the
// part an editor sees: the modules it is shown, the universe each is compiled for, and the
// cases of their options. It adds nothing to what the build file's modules say, and a build
// file with no such block has an editor which is shown every module, each for the universe it
// would be built for alone, with the first case of each option.
//
// `fury editor` builds that part from the files as they are on disk, and builds it again
// whenever one of them changes (`Rebuilding`), until Ctrl+C: it is the build an editor's
// language server is told of, where a command's is the build its author asked for. Nothing
// is linked, since an editor is shown what compilers say and not what is made. A step the
// editor wants which a command is compiling at the time is compiled once (`Underway`), and
// where the two would compile a module differently, that is said.
//
// A crate is not shown yet: nothing here knows what an editor would want of Rust.
object Editing:
  object ui:
    val Editor = Subcommand("editor", "build what an editor is shown, and again as its files change")
    val Once = Switch("once", false, Nil, "build once, and not again as files change")

  // What a build which is kept up for an editor is called, where it is spoken of.
  val label: Text = t"the editor"

  // Whether the build is carried out once, and is not kept up: the option of `fury editor`,
  // which reading it offers as a command line is completed, unless it is given.
  def once(using Cli, Interpreter): Boolean = Tool.flagPresent(ui.Once)

  // Modules which are compiled for one universe.
  case class Slice(universe: Text, modules: List[Text])

  // The editor of a build file which does not say what its editor is shown.
  private val unsaid: Model.Editor = Model.Editor()

  // The modules of a build which are crates, which an editor is not shown.
  def crates(build: Model.Build): List[Text] =
    val editor: Model.Editor = build.editor.or(unsaid)

    build.project.bind: project =>
      project.module.filter(Rust.made(_)).map { module => t"${project.id}/${module.name}" }

    . filter { name => editor.module.nil || editor.module.has(name) }

  // What the editor is shown: its modules, by the universe each is compiled for, in the order
  // the universes are first needed. A module is compiled for the first universe the editor
  // prefers which it is built for, and otherwise for the one it would be built for alone.
  def slices(build: Model.Build): List[Slice] =
    val editor: Model.Editor = build.editor.or(unsaid)

    val declared: List[(Text, Model.Module)] =
      build.project.bind: project =>
        project.module.map { module => (t"${project.id}/${module.name}", module) }

    val shown: List[(Text, Model.Module)] =
      ( if editor.module.nil then declared
        else editor.module.bind { name => declared.filter(_(0) == name) } )
      . filter { (_, module) => !Rust.made(module) }

    def universe(name: Text, module: Model.Module): Text =
      editor.preferred.seek { preferred => !module.universe.nil && module.builds(preferred) }
      . or(editor.preferred.seek { _ => module.universe.nil })
      . or(Building.universe(build, name))

    val placed: List[(Text, Text)] = List.build: placed =>
      val seen: Set[Text] = Set.build: seen =>
        shown.each: (name, module) =>
          if !seen.has(name) then
            seen.add(name)
            placed.add((universe(name, module), name))

    val universes: List[Text] = List.build: universes =>
      val seen: Set[Text] = Set.build: seen =>
        placed.each: (universe, _) =>
          if !seen.has(universe) then
            seen.add(universe)
            universes.add(universe)

    universes.map { universe => Slice(universe, placed.filter(_(0) == universe).map(_(1))) }

  // The cases the editor chooses, each of every module which has its option.
  def choices(build: Model.Build): Recipe.Choices =
    val chosen: Map[Text, Text] = Map.build: chosen =>
      build.editor.let(_.set.each { selection => chosen(selection.option) = selection.`case` })

    Recipe.Choices(everywhere = chosen)

  // Every file the editor's build is made from, with the build file: what it is built again
  // for. A build file which cannot be read is the only one, until it can be.
  private def watched(directory: Text, root: Text): Rebuilding.Inputs =
    val file: List[Text] = Buildfile.locate(directory).lay(List[Text]()) { path => List(path.encode) }

    val found: List[(List[Text], List[Text])] =
      Buildfile.in(directory).let(_.build).lay(List[(List[Text], List[Text])]()): build =>
        val choices: Recipe.Choices = this.choices(build)
        slices(build).map { slice => Rebuilding.sources(build, slice.modules, slice.universe, choices, root) }

    Rebuilding.inputs(root, file + found.bind(_(0)), found.bind(_(1)))

  def run
    ( directory: Text,
      width:     Int,
      manner:    Manner,
      kept:      Boolean,
      halt:      Halting.Halt = Halting.Halt(),
      watch:     Optional[Attend.Watch] = Unset )
    ( using Stdio, Console, Environment, Monitor, Resident, Watcher )
  :   Building.Outcome =

    def once(first: Boolean, record: Optional[Rebuilding.Account]): Building.Outcome =
      Buildfile.in(directory).lay[Building.Outcome](Check.missing(directory)): reading =>
        reading.build.lay[Building.Outcome](Check.failed(reading, manner)): build =>
          if !Check.report(reading, manner) then Tool.Failed else
            val root: Text = reading.file.parent.let(_.encode).or(t"/")
            carry(build, root, width, manner, first, record, halt, watch)

    if !kept then once(true, Unset) else
      Buildfile.locate(directory).lay[Building.Outcome](Check.missing(directory)): file =>
        val root: Text = file.parent.let(_.encode).or(t"/")

        // As a command which is kept up is (`Commanding.run`): vouched pure, since what is
        // carried out holds the monitor and the resident which `keep` is given too.
        val files: () -> Rebuilding.Inputs =
          scala.caps.unsafe.unsafeAssumePure(() => watched(directory, root))

        val again: (Boolean, Rebuilding.Account) -> Building.Outcome =
          scala.caps.unsafe.unsafeAssumePure: (first: Boolean, record: Rebuilding.Account) =>
            once(first, record)

        Rebuilding.keep[Building.Outcome](label, root, halt)(files)(again)

  // What the editor is shown, said in a line for each universe.
  private def describe(build: Model.Build, slices: List[Slice])(using Stdio): Unit =
    slices.each: slice =>
      val count: Int = slice.modules.count { _ => true }
      val modules: Text = if count > 4 then t"$count modules" else slice.modules.join(t", ")
      Err.println(t"fury: an editor is shown $modules, compiled for ${slice.universe}")

    build.editor.let: editor =>
      editor.set.each: selection =>
        Err.println(t"fury: with case ${selection.`case`} of option ${selection.option}")

    crates(build).each: crate =>
      Err.println(t"fury: an editor is not shown $crate, which is a crate")

  private def carry
    ( build:  Model.Build,
      root:   Text,
      width:  Int,
      manner: Manner,
      first:  Boolean,
      record: Optional[Rebuilding.Account],
      halt:   Halting.Halt,
      watch:  Optional[Attend.Watch] )
    ( using Stdio, Console, Environment, Monitor, Resident )
  :   Building.Outcome =

    val slices: List[Slice] = this.slices(build)
    val choices: Recipe.Choices = this.choices(build)

    if slices.nil then
      Err.println(t"fury: an editor is shown nothing: the build has no module for it")
      NoPlan
    else
      if first then
        describe(build, slices)
        Err.println(t"")

      val outcomes: List[Building.Outcome] = slices.map: slice =>
        // No artifact of any module is made: each chooses none.
        val none: Map[Text, List[Text]] = Map.build: none =>
          slice.modules.each { module => none(module) = Nil }

        // An editor's build which was stopped builds nothing more, for any universe.
        if halt.stopped then Tool.Aborted
        else if !Building.built.has(Universes.base(slice.universe)) then
          val what: Text = t"nothing builds ${slice.universe} yet"
          val unbuilt: Text = t"$what, which an editor is shown modules for"
          Fury.complain(FuryBolts(FuryBolts.core, 23), unbuilt)
          Tool.Unimplemented
        else Plan.of(build, slice.modules, slice.universe) match
          case fault: Plan.Fault =>
            Fury.complain(fault.bolt, fault.message)
            NoPlan

          case plan: Plan.Planned =>
            Construction.run
              ( build, plan, root, width, manner, none, slice.universe, choices = choices,
                record = record, halt = halt, watch = watch )

      outcomes.seek(_ != Exit.Ok).or(Exit.Ok)
