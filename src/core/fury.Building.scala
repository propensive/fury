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

import pyrocosm.{Block, Inline, TerminalRenderer, Tone, Tool}
import pyrocosm.standardRendering.given

// Fury's own exit statuses, which are numbered from 32 as every Pyrocosm tool's are: the rest
// are every tool's (`pyrocosm.Tool`), so a build which failed ends with `Tool.Failed`, as a
// build file with errors does, and one with no build file with `Tool.Missing`.
object NoPlan extends Status(32, t"the build has no plan")

// `fury build <module>`: find the build file, plan the build of one of its modules (`Plan`),
// show the plan as a lane diagram, each step beneath the steps it needs, and carry it out
// (`Construction`), showing what each step's compiler says.
//
// A build is for one universe: the one `--universe` names (`--universe=sjsir`, or `--universe
// sjsir`), or else the JVM, unless the module names universes and the JVM is not one of them,
// when it is the one universe it names. A module which names no universe is built for
// whichever that is, and one which names any only for those it names.
//
// `--force`, or `-f`, compiles every step whether or not its like was compiled before, and
// `--background` starts the build and does not wait for it: it is carried out by the daemon
// with nothing shown, and `fury cancel` stops it (`Halting`).
//
// Every universe is built. The artifacts of a module which are made from the universe the
// build is for are made once the module is built: all of them, or those `--artifact` names by
// their paths.
//
// The module is named as `<project>/<module>`, and the modules of the build file at or above
// the working directory are what tab-completion offers for it.
object Building:
  type Outcome =
    Exit | Tool.Missing.type | Tool.Failed.type | NoPlan.type | Tool.Unimplemented.type |
      Tool.Aborted.type

  // The options of `fury build`, each of which is offered as a command line is completed,
  // and described in the manual page. They are read by `asked`, and not through these: a word
  // which follows an option that takes no value is a module, where a `Flag` would have it as
  // the option's operand.
  object ui:
    val Force =
      Switch("force", false, List('f'), "compile every step, using nothing which is kept")

    val Background =
      Switch("background", false, Nil, "start the build and return at once, showing nothing of it")

    val Universe =
      Flag[Text]("universe", false, Nil, "the universe to build for, where the JVM is otherwise")

    val Artifact =
      Flag[Text]("artifact", true, Nil, "make only the artifact at this path; may be repeated")

  // Each way an option may be written.
  private def spellings(flag: Flag): List[Text] =
    (flag.name :: flag.aliases).map(Flag.serialize(_))

  // The modules of a build, as `<project>/<module>`, each with its description, or its
  // project's name.
  private def modules(build: Model.Build): List[Suggestion] =
    build.project.bind: project =>
      project.module.map: module =>
        val description: Optional[Text] = module.description.or(project.name)
        Suggestion(t"${project.id}/${module.name}", description, operand = true)

  // The universes a build may be for: those Fury knows of, and each the build file names.
  private def universes(build: Optional[Model.Build]): List[Suggestion] =
    val named: List[Text] = build.lay(List[Text]()): build =>
      build.project.bind(_.module).bind(_.universe).bind(_.name)

    val all: List[Text] = List.build: all =>
      val seen: Set[Text] = Set.build: seen =>
        (Builtins.universes.to[List] + named).each: universe =>
          if !seen.has(universe) then
            seen.add(universe)
            all.add(universe)

    import sortingAlgorithms.timsort
    all.order(_.s).map(Suggestion(_, operand = true))

  // The artifacts of some modules of a build, or of every module if none is named, by their
  // paths, each with its type and the module it is of.
  private def artifacts(build: Optional[Model.Build], targets: List[Text]): List[Suggestion] =
    build.lay(List[Suggestion]()): build =>
      build.project.bind: project =>
        project.module.bind: module =>
          val name: Text = t"${project.id}/${module.name}"

          if !targets.nil && !targets.has(name) then Nil else module.artifact.map: product =>
            Suggestion(product.path, t"${product.`type`}, of $name", operand = true)

  // What a `fury build` command line is offered as it is completed: at each word which names
  // a module, the modules of the build file at or above the directory, but for those which
  // are named already; each option; and for the value of an option, after it or after its
  // `=`, the universes, or the artifacts of the modules which are named.
  //
  // The options are registered after the modules are offered, since an option which is
  // registered before anything is offered is taken to be one of every subcommand.
  def suggest(arguments: List[Argument], directory: Text)(using Cli): Unit =
    val build: Optional[Model.Build] = Buildfile.in(directory).let(_.build)
    val words: List[Text] = arguments.map: (argument: Argument) => argument()
    val asked: Asked = this.asked(words)
    val named: List[Text] = asked.operands.filter: word => word != t"" && !word.starts(t"-")
    val valued: List[Text] = spellings(ui.Universe) + spellings(ui.Artifact)

    // The modules which are not named by any other word than the one they are offered for.
    def unnamed(word: Text): List[Suggestion] =
      val others: List[Text] =
        if named.count(_ == word) == 1 then named.filter(_ != word) else named

      build.lay(List[Suggestion]())(modules(_)).filter: module => !others.has(module.core)

    def recur(arguments: List[Argument], value: Boolean): Unit = arguments match
      case argument :: rest =>
        val word: Text = argument()
        if !value && !word.starts(t"-") then summon[Cli].suggest(argument, unnamed(word), t"", t"")
        recur(rest, !value && valued.has(word))

      case _ =>
        ()

    recur(arguments, false)

    val offered: Text is Discoverable = (operand, tab) => universes(build)
    val made: Text is Discoverable = (operand, tab) => artifacts(build, named)
    summon[Cli].register(ui.Force, Discoverable.noSuggestions[Unit], Unset)
    summon[Cli].register(ui.Background, Discoverable.noSuggestions[Unit], Unset)
    summon[Cli].register(ui.Universe, offered, t"universe")
    summon[Cli].register(ui.Artifact, made, t"path")

    // An option which is given, and which may be given only once, is not offered again.
    if asked.fresh then summon[Cli].present(ui.Force)
    if asked.background then summon[Cli].present(ui.Background)
    if asked.universe.present then summon[Cli].present(ui.Universe)

  // What some words of a command line ask for: the universe, as `--universe=<name>` or as
  // `--universe <name>`, and each artifact, as `--artifact=<path>` or `--artifact <path>`;
  // with the words which are left.
  case class Asked
    ( operands: List[Text], universe: Optional[Text], artifacts: List[Text],
      fresh: Boolean = false, background: Boolean = false )

  // Nothing which was made before is used, and what is made stands in its place.
  val forced: List[Text] = spellings(ui.Force)

  // The build is started, and is not waited for.
  val backgrounded: Text = Flag.serialize(ui.Background.name)

  def asked(words: List[Text]): Asked =
    val universal: Text = Flag.serialize(ui.Universe.name)
    val artifact: Text = Flag.serialize(ui.Artifact.name)
    var universe: Optional[Text] = Unset
    var awaited: Optional[Text] = Unset
    var operands: List[Text] = Nil
    var fresh: Boolean = false
    var background: Boolean = false

    val artifacts: List[Text] = List.build: artifacts =>
      def take(flag: Text, value: Text): Unit =
        if flag == universal then universe = value else artifacts.add(value)

      operands = List.build: operands =>
        words.each: word =>
          if awaited.present then
            awaited.let(take(_, word))
            awaited = Unset
          else if forced.has(word) then fresh = true
          else if word == backgrounded then background = true
          else if word == universal || word == artifact then awaited = word
          else if word.starts(t"$universal=") then take(universal, word.skip(universal.length + 1))
          else if word.starts(t"$artifact=") then take(artifact, word.skip(artifact.length + 1))
          else operands.add(word)

    Asked(operands, universe, artifacts, fresh, background)

  // What a build of some modules is called, where it is spoken of.
  def label(targets: List[Text]): Text =
    if targets.nil then t"a build" else t"the build of ${targets.join(t", ")}"

  // The build is started, and is not waited for (`--background`): the daemon carries it out
  // on a thread of its own, with nowhere to say anything, and it is over when it is over.
  // What it compiles is kept as any build's is, so the same build run again, in a terminal,
  // is told what this one made, and waits for whatever it is still compiling. A build file
  // which cannot be found or read is said to be so, since nothing would be started.
  def background
    ( directory: Text,
      targets:   List[Text],
      asked:     Optional[Text],
      width:     Int,
      artifacts: List[Text],
      fresh:     Boolean )
    ( using Stdio, Environment, Monitor, Resident )
  :   Outcome =

    Buildfile.in(directory).lay[Outcome](Check.missing(directory)): reading =>
      reading.build.lay[Outcome](Check.failed(reading, width)): build =>
        val halt: Halting.Halt = Halting.open(label(targets), directory, background = true)
        val environment: Environment = summon[Environment]

        // The build holds the daemon's monitor, which outlives whatever asked for it, and is
        // vouched pure so that a thread can be given it. It has no terminal: nothing it
        // prints is shown, and it has no board.
        val work: Runnable = scala.caps.unsafe.unsafeAssumePure: () =>
          try
            given Stdio = stdios.muteStdio
            given Console = Console(stdios.muteStdio)
            given Environment = environment
            run(directory, targets, asked, width, artifacts, fresh, halt, quiet = true)
            ()

          catch case _: Throwable => ()
          finally halt.close()

        val thread: Thread = Thread(work, "fury-background")
        thread.setDaemon(true)
        thread.start()
        Exit.Ok

  // The universes which are built, and not only planned.
  val built: Set[Text] = Set(Plan.jvm, Scalajs.universe, Scalanative.universe, Rust.universe)

  // The universe some modules are built for where none is asked for: the one each of them
  // would be built for alone, where that is the same for them all, and the JVM where it is not.
  def universe(build: Model.Build, targets: List[Text]): Text =
    targets.map(universe(build, _)) match
      case first :: rest if rest.exists(_ != first) == false => first
      case _                                                 => Plan.jvm

  // The universe a module is built for where none is asked for: the JVM, unless the module
  // names universes of which the JVM is not one and there is one alone. A crate is built for
  // platforms, each of which an executable of it names.
  def universe(build: Model.Build, target: Text): Text =
    val modules: List[Model.Module] =
      build.project.bind: project =>
        project.module.filter { module => t"${project.id}/${module.name}" == target }

    if modules.exists(Rust.made(_)) then Rust.universe else modules.bind(_.universe.bind(_.name)) match
      case only :: Nil if only != Plan.jvm => only
      case _                               => Plan.jvm

  // What carries out one plan of a build: the build, the plan, the root of the project, the
  // artifacts chosen of each module, the universe which was asked for, and the ledger.
  private type Constructing =
    (Model.Build, Plan.Planned, Text, Map[Text, List[Text]], Text, Construction.Ledger) =>
      Exit | Tool.Failed.type | Tool.Aborted.type

  // The directory of the build file at or above `directory`, as the one place it is, however
  // it was come to: by this two askings are known to be of the same build file.
  def root(directory: Text): Text =
    val found: Text = Buildfile.locate(directory).let(_.parent).let(_.encode).or(directory)
    safely(java.io.File(found.s).getCanonicalPath.nn.tt).or(found)

  // The build, for whoever asked for it at a terminal. It is known for as long as it is
  // carried out (`Builds.ask`), so that another asking for the same can be referred to it.
  def run
    ( directory: Text,
      targets:   List[Text],
      asked:     Optional[Text],
      width:     Int,
      artifacts: List[Text] = Nil,
      fresh:     Boolean    = false,
      halt:      Halting.Halt = Halting.Halt(),
      quiet:     Boolean    = false )
    ( using Stdio, Console, Environment, Monitor, Resident )
  :   Outcome =

    val asking: Builds.Asking = Builds.ask(root(directory), targets, asked, artifacts, fresh)

    answered(asking):
      conduct(directory, targets, asked, width, artifacts, fresh, halt, asking):
        (build, plan, root, chosen, universe, ledger) =>
          Construction.run
            ( build, plan, root, width, chosen, universe, fresh, ledger, halt = halt, quiet = quiet,
              asking = asking )

  // The build, with nobody at a terminal to see it (`Construction.unattended`), for an
  // `asking` which whoever asked has made already, to follow it by.
  def unattended
    ( directory: Text,
      width:     Int,
      asking:    Builds.Asking )
    ( using Stdio, Environment, Monitor )
  :   Outcome =

    val fresh: Boolean = asking.fresh

    // It is a build like any other to those beside it: it has a name, and its place among them.
    val halt: Halting.Halt = Halting.open(label(asking.targets), directory, background = true)

    try
      answered(asking):
        conduct
          ( directory, asking.targets, asking.universe, width, asking.artifacts, fresh, halt,
            asking ):
          (build, plan, root, chosen, universe, ledger) =>
            Construction.unattended
              ( build, plan, root, width, chosen, universe, fresh, ledger, asking, halt )

    finally halt.close()

  // An asking is over when its build is, however that ends: abandoned, where it was told to
  // halt or a board of it was left; built; or failed, for the reason the outcome gives.
  private def answered(asking: Builds.Asking)(outcome: => Outcome): Outcome =
    try
      val result: Outcome = outcome

      val abandoned: Boolean =
        asking.halt.get || asking.watches.exists(_.outcome == Builds.abandoned)

      if abandoned || result == Tool.Aborted then asking.close(Builds.abandoned, t"")
      else if result == Exit.Ok then asking.close(Builds.built, t"")
      else asking.close(Builds.failed, reason(result))

      result
    finally asking.close(Builds.failed, t"the build could not be carried out")

  // Why a build ended as it did, where that is not that a step of it failed, nor that its
  // build file has errors: the two end alike, with `Tool.Failed`, so the second is said where
  // it is found (`unreadable`).
  private def reason(outcome: Outcome): Text =
    if outcome == Tool.Missing then t"no build.tel was found at or above the working directory"
    else if outcome == NoPlan then NoPlan.description
    else if outcome == Tool.Unimplemented
    then t"the command has steps which nothing carries out yet"
    else t""

  // The asking of a build whose build file has errors is over at once, for that reason.
  private def unreadable(asking: Builds.Asking, outcome: Tool.Failed.type = Tool.Failed)
  :   Tool.Failed.type =

    asking.close(Builds.failed, t"the build file has errors")
    outcome

  private def conduct
    ( directory: Text,
      targets:   List[Text],
      asked:     Optional[Text],
      width:     Int,
      artifacts: List[Text],
      fresh:     Boolean,
      halt:      Halting.Halt,
      asking:    Builds.Asking )
    ( construct: Constructing )
    ( using Stdio, Environment )
  :   Outcome =

    Buildfile.in(directory).lay[Outcome](Check.missing(directory)): reading =>
      reading.build.lay[Outcome](unreadable(asking, Check.failed(reading, width))): build =>
        if !Check.report(reading, width) then unreadable(asking) else
          val universe: Text = asked.or(this.universe(build, targets))

          if !Universes.known(universe) then
            val label: Text = FuryBolts(FuryBolts.core, 22).label
            val known: Text = Builtins.universes.to[List].join(t", ")
            val platform: Text = t"each alone, or with a platform after it, as nir/linux/arm64"
            Out.println(t"fury: $label there is no universe $universe: the registry has $known, $platform")
            NoPlan
          else if targets.nil then unnamed(build) else
            // An artifact which is asked for is one which a module to be built has,
            // and is made for each of them which has it.
            def products(target: Text): List[Model.Product] =
              build.project.bind: project =>
                project.module.filter { module => t"${project.id}/${module.name}" == target }
                . bind(_.artifact)

            def crate(target: Text): Boolean =
              build.project.exists: project =>
                project.module.exists: module =>
                  t"${project.id}/${module.name}" == target && Rust.made(module)

            def origin(target: Text, kind: Text): Optional[Text] =
              if crate(target) && Linking.family(kind) == Linking.executable then Rust.realm(kind)
              else Linking.universe(kind)

            def paths(target: Text): List[Text] = products(target).map(_.path)

            // The LIRA files to make of a module, and the universes each has a section for:
            // those the module names, as far as each is built, or the one universe the build
            // is for where it names none.
            def files(target: Text): List[Model.Product] =
              products(target).filter: product =>
                Linking.family(product.`type`) == Linking.lira &&
                  (artifacts.nil || artifacts.has(product.path))

            def forms(target: Text): List[Text] =
              val named: List[Text] =
                build.project.bind: project =>
                  project.module.filter { module => t"${project.id}/${module.name}" == target }
                  . bind(_.universe.bind(_.name))
                  . map(Universes.base(_))
                  . filter(built.has(_))

              if named.nil then List(universe) else named

            val chosen: Map[Text, List[Text]] = Map.build: chosen =>
              if !artifacts.nil then targets.each: target =>
                chosen(target) = artifacts.filter(paths(target).has(_))

            // The universes to build for. An artifact for a platform is made from the universe
            // for that platform, so there is one for each platform the artifacts are for; and
            // where nothing which is built differs by platform, they are all one build.
            val wanted: List[Text] =
              val made: List[Text] = targets.bind: target =>
                products(target).filter { product => artifacts.nil || artifacts.has(product.path) }
                . bind { product => origin(target, product.`type`).lay(List[Text]())(List(_)) }
                . bind: from =>
                    if Universes.covers(universe, from) then List(from)
                    else if Universes.covers(from, universe) then List(universe)
                    else Nil

              val filed: List[Text] = targets.bind { target => if files(target).nil then Nil else forms(target) }

              if made.nil && filed.nil then List(universe) else made + filed

            val planned: List[Plan.Planned | Plan.Fault] = wanted.map(Plan.of(build, targets, _))

            val fault: Optional[Plan.Fault] =
              planned.bind { case fault: Plan.Fault => List(fault); case _ => Nil }.seek { _ => true }

            val plans: List[Plan.Planned] = List.build: plans =>
              val seen: Set[Text] = Set.build: seen =>
                planned.each:
                  case plan: Plan.Planned =>
                    if !seen.has(plan.universe) then
                      seen.add(plan.universe)
                      plans.add(plan)

                  case _ =>
                    ()

            val absent: List[Text] =
              artifacts.filter { path => !targets.exists(paths(_).has(path)) }

            fault.lay[Outcome]
              ( if !absent.nil then
                  absent.each: path =>
                    Out.println(t"fury: ${targets.join(t", ")} has no artifact $path")

                  NoPlan
                else
                  val root: Text = reading.file.parent.let(_.encode).or(t"/")

                  val ledger: Construction.Ledger = Construction.Ledger()

                  // What any step of a plan crosses to another universe for is built for that
                  // universe before the plan is: every such module, as one build for each.
                  val crossings: List[Recipe.Crossing] = plans.bind: plan =>
                    val recipes: Map[Plan.Step, Recipe] = Recipe(build, plan.universe)
                    plan.steps.linearized.bind { step => recipes.at(step).lay(List[Recipe.Crossing]())(_.crossings) }

                  val crossed: List[Outcome] =
                    crossings.map(_.universe).to[Set].to[List].map: universe =>
                      val needed: List[Text] =
                        crossings.filter(_.universe == universe).map(_.step.reference).to[Set].to[List]

                      Plan.of(build, needed, universe) match
                        case fault: Plan.Fault =>
                          Out.println(t"fury: ${fault.bolt.label} ${fault.message}")
                          NoPlan

                        case plan: Plan.Planned =>
                          val count: Int = needed.count { _ => true }
                          Out.println(t"fury: for $universe, which $count of the modules are had for as well:")
                          Out.println(t"")
                          if halt.stopped then Tool.Aborted
                          else construct(build, plan, root, Map(), universe, ledger)

                  // A build which was cancelled builds nothing more, for any universe.
                  val outcomes: List[Outcome] = plans.map: plan =>
                    if halt.stopped then Tool.Aborted else
                      if !plans.seek { _ => true }.lay(false)(_.universe == plan.universe) then Out.println(t"")
                      if plans.count { _ => true } > 1 then Out.println(t"fury: for ${plan.universe}:")
                      show(plan, width)
                      Out.println(t"")

                      // The plan is that of any universe, and the building only of some yet.
                      if !built.has(Universes.base(plan.universe)) then
                        val label: Text = FuryBolts(FuryBolts.core, 23).label
                        val what: Text = t"this is the plan for ${plan.universe}"
                        Out.println(t"fury: $label $what, which nothing builds yet")
                        Tool.Unimplemented
                      else
                        construct(build, plan, root, chosen, universe, ledger)

                  // A module's LIRA file is made when every universe it has a section for is
                  // built: of what each made, the first of them its root.
                  val unfiled: Int =
                    if outcomes.exists(_ != Exit.Ok) then 0 else
                      targets.map: target =>
                        files(target).count: product =>
                          val parts: List[Liras.Part] = plans.bind: plan =>
                            if !forms(target).has(plan.universe) then Nil else
                              ledger.part(target, plan.universe).lay(List[Liras.Part]())(List(_))

                          val file: Text = t"${Construction.home(root)}/$target/artifacts/${product.path}"
                          !filed(target, product.path, parts, file)

                      . total

                  if unfiled > 0 then Tool.Failed
                  else (crossed + outcomes).seek(_ != Exit.Ok).or(Exit.Ok) ):
              fault =>
                Out.println(t"fury: ${fault.bolt.label} ${fault.message}")
                NoPlan

  // A LIRA file of a module is assembled and written, and what became of it is said. One
  // whose atoms cannot be made, or whose sections do not have one interface, is not made:
  // a file which says nothing of its module's interface is not one to release.
  private def filed(target: Text, path: Text, parts: List[Liras.Part], file: Text)(using Stdio): Boolean =
    val began: Long = java.lang.System.nanoTime
    val name: Text = t"$target $path"
    def took: Text = t"${(java.lang.System.nanoTime - began)/1000000L}ms"

    if parts.nil then
      Out.println(t"  ✗ $name: not made, since nothing was built for it")
      false
    else Liras.assemble(target, parts, Dotty.version, false) match
      case Liras.Made.File(data, _) =>
        val written: Boolean =
          try
            val place = java.nio.file.Paths.get(file.s).nn
            java.nio.file.Files.createDirectories(place.getParent.nn)
            java.nio.file.Files.write(place, Array.unsafeJvm(data))
            true
          catch case _: Exception => false

        val sections: Text = parts.map(_.universe).join(t", ")

        if written
        then Out.println(t"  ✓ $name: ${data.length/1024} KiB in $took, at $file, of $sections")
        else Out.println(t"  ✗ $name: not made, since it could not be written to $file")

        written

      case Liras.Made.Refused(reason) =>
        Out.println(t"  ✗ $name: not made, in $took")
        Out.println(t"      $reason")
        false

  // No module was named (↯/f.33.18): the commands of the build file say what its author means
  // to be built, so they are listed.
  private def unnamed(build: Model.Build)(using Stdio): NoPlan.type =
    val label: Text = FuryBolts(FuryBolts.core, 18).label
    Out.println(t"fury: $label name the module to build, as fury build <project>/<module>")

    build.command.each: command =>
      command.build.each: step =>
        Out.println(t"  command ${command.name} builds ${step.module}")

    NoPlan

  // The plan as Pyrocosm's graph, which the terminal draws in lanes: a vertex for each step,
  // the one to be built marked, and an edge from each step to one it needs.
  //
  // Not every need is an edge. A step which needs two others, one of which needs the other,
  // is drawn with an edge to the first alone: the second is reached through it, and an edge
  // for each need of a module which everything needs would be most of the diagram. This is the
  // plan's transitive reduction, which has the same steps.
  def graph(plan: Plan.Planned): Block.Graph =
    val reduced: Dag[Plan.Step] = plan.steps.reduction

    val vertices: List[Block.Vertex] = reduced.linearized.map: step =>
      val tone: Optional[Tone] = if plan.targets.exists(_ == step) then Tone.Accent else Unset
      Block.Vertex(step.reference, Inline.text(step.reference), tone)

    val edges: List[Block.Edge] = reduced.edges.to[List].map: (step, needed) =>
      Block.Edge(step.reference, needed.reference)

    Block.Graph(vertices, edges)

  def show(plan: Plan.Planned, width: Int)(using Stdio, Environment): Unit =
    val count: Int = plan.steps.size
    val steps: Text = if count == 1 then t"1 step" else t"$count steps"
    Out.println(t"$steps to build ${plan.label}, each beneath those it needs:")
    Out.println(t"")
    TerminalRenderer().printOut(List(graph(plan)), width)
