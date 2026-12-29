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

import pyrocosm.{Attend, CliBolts, Manner, Tool}

// A `command` of the build file is a subcommand of `fury`: `command test` is run as `fury
// test`, and is offered when a command line is completed, as each of its arguments is.
//
// An argument is declared as it is given, `argument --only *`, and given as `--only <value>`
// or `--only=<value>`. One which is not declared is an error, as is a word which is no
// argument at all: a command takes nothing it does not say it takes (fury.md §12).
//
// A command is carried out as far as Fury can yet carry anything out: the modules it builds,
// and those it runs, are built together, as one plan. A `set` line beneath a module chooses a
// case of an option of that module, and so does an argument which names an option, which
// stands over the line. Nothing runs a module yet, or extracts from the store, so each of
// these is said, and a command with a `run` or an `extract` does not succeed.
//
// A command with a `watch` line is kept up (`Rebuilding`): it is carried out, and again
// whenever a file its `watch` lines name changes, until Ctrl+C. A `watch` line names files by
// a glob from the root of the build, as a `source` line does; and `watch *` is every file the
// command is built from, with the build file itself.
//
// Fury's own subcommands are not to be had: a command with the name of one is an error of the
// build file, and is never run.
object Commanding:
  type Outcome = Building.Outcome | Tool.UsageError.type

  // The first words of a command line which are Fury's own (`ui.own`), or Pyrocosm's for every
  // tool (`Tool.reserved`): each list is the one its usage is printed from, so a subcommand
  // which is added to either is reserved with no more said. `stop` is not among them: it is
  // a word of `fury serve stop`, and not one a command line begins with, so a command of a
  // build file may have it.
  val reserved: Set[Text] = (fury.ui.own.map(_.name) + Tool.reserved.to[List]).to[Set]

  // The commands of the build file at or above a directory, but for any with a name of Fury's
  // own, which `fury check` refuses.
  def declared(directory: Text): List[Model.Command] =
    Buildfile.in(directory).let(_.build).lay(List[Model.Command]()): build =>
      build.command.filter { command => !reserved.has(command.name) }

  // What a command does, in a line, for the list of subcommands.
  def description(command: Model.Command): Text =
    def listed(verb: Text, modules: List[Text]): List[Text] =
      if modules.nil then Nil else List(t"$verb ${modules.join(t", ")}")

    val parts: List[Text] =
      listed(t"build", command.build.map(_.module)) + listed(t"run", command.run.map(_.module)) +
        listed(t"extract from", command.extract.map(_.module))

    if parts.nil then t"a command of the build file which does nothing" else parts.join(t"; ")

  def subcommand(command: Model.Command): Subcommand =
    Subcommand(command.name, description(command))

  // One word of a command line, read: an argument's value by its key, or what is wrong.
  private enum Reading:
    case Value(key: Text, value: Text)
    case Fault(message: Text)

  private def readings(command: Model.Command, words: List[Text]): List[Reading] = words match
    case word :: rest =>
      if word == t"" then readings(command, rest)
      else if !word.starts(t"--") then
        Reading.Fault(t"$word: command ${command.name} takes no operands") ::
          readings(command, rest)
      else
        val equals: Int = word.s.indexOf('=')
        val name: Text = if equals < 0 then word else word.keep(equals)

        command.argument.seek(_.name == name) match
          case argument: Model.Argument =>
            if equals >= 0
            then Reading.Value(argument.key, word.skip(equals + 1)) :: readings(command, rest)
            else rest match
              case value :: more if !value.starts(t"--") && value != t"" =>
                Reading.Value(argument.key, value) :: readings(command, more)

              case _ =>
                Reading.Fault(t"$name needs a value, as $name <value> or $name=<value>") ::
                  readings(command, rest)

          case _ =>
            Reading.Fault(t"$name is not an argument of command ${command.name}") ::
              readings(command, rest)

    case _ =>
      Nil

  // The value of each argument of a command, by its key, from the words it was given and the
  // defaults of those it was not; and each thing which is wrong with the words.
  def read(command: Model.Command, words: List[Text]): (Map[Text, Text], List[Text]) =
    val readings: List[Reading] = this.readings(command, words)

    val values: Map[Text, Text] = Map.build: values =>
      command.argument.each { argument => argument.default.let(values(argument.key) = _) }

      readings.each:
        case Reading.Value(key, value) => values(key) = value
        case _                         => ()

    val faults: List[Text] = readings.bind:
      case Reading.Fault(message) => List(message)
      case _                      => Nil

    (values, faults)

  // The cases an argument may be given: those of the option it names which the command's
  // modules have, each once. An argument which names no option may be given anything.
  private def cases(build: Optional[Model.Build], command: Model.Command, argument: Model.Argument)
  :   List[Suggestion] =

    val found: List[Text] = argument.option.lay(List[Text]()): option =>
      build.lay(List[Text]()): build =>
        val declared: Map[Text, Model.Module] = modules(build)

        (command.build.map(_.module) + command.run.map(_.module)).bind: module =>
          declared.at(module).lay(List[Text]()): module =>
            options(module).filter(_.name == option).bind(_.`case`.map(_.name))

    val each: List[Text] = List.build: each =>
      val seen: Set[Text] = Set.build: seen =>
        found.each: name =>
          if !seen.has(name) then
            seen.add(name)
            each.add(name)

    each.map: name =>
      val description: Optional[Text] = if argument.default == name then t"the default" else Unset
      Suggestion(name, description, operand = true)

  // What a command's line is offered as it is completed: its arguments, at each word which
  // is not the value of the argument before it, but for those it has been given; and for the
  // value of an argument which names an option, after it or after its `=`, the cases of that
  // option. The value after an `=` is offered alone, since whatever is offered for a part of
  // a word is put after the part before it.
  def suggest(command: Model.Command, arguments: List[Argument], directory: Text)(using Cli): Unit =
    val build: Optional[Model.Build] = Buildfile.in(directory).let(_.build)

    def name(word: Text): Text =
      val equals: Int = word.s.indexOf('=')
      if equals < 0 then word else word.keep(equals)

    val said: List[Text] = arguments.map: (argument: Argument) => name(argument())

    def offered(word: Text): List[Suggestion] = command.argument.bind: argument =>
      if argument.name != word && said.has(argument.name) then Nil else
        List(Suggestion(argument.name, argument.default.let { default => t"by default, $default" }))

    def recur(arguments: List[Argument], awaited: Optional[Model.Argument]): Unit = arguments match
      case argument :: rest =>
        val word: Text = argument()
        val key: Text = name(word)
        val named: Optional[Model.Argument] = command.argument.seek(_.name == key)

        awaited match
          case expected: Model.Argument if !word.starts(t"--") =>
            summon[Cli].suggest(argument, cases(build, command, expected), t"", t"")
            recur(rest, Unset)

          case _ =>
            if key != word then
              val values: List[Suggestion] = named.lay(List[Suggestion]())(cases(build, command, _))
              summon[Cli].suggest(argument, values, t"", t"")
              recur(rest, Unset)
            else
              summon[Cli].suggest(argument, offered(word), t"", t"")
              recur(rest, named)

      case _ =>
        ()

    recur(arguments, Unset)

  // What a command builds: its modules, each once, where it is first named; the universes
  // they are built for; the artifacts each chooses; and the cases each chooses of its options.
  case class Scope
    ( modules: List[Text],
      realms:  List[Text],
      chosen:  Map[Text, List[Text]],
      choices: Recipe.Choices )

  // The modules of a build, by their names.
  private def modules(build: Model.Build): Map[Text, Model.Module] = Map.build: modules =>
    build.project.each: project =>
      project.module.each: module =>
        val name: Text = t"${project.id}/${module.name}"
        if !modules.defines(name) then modules(name) = module

  // The options of a module: its own, and those of its universes' blocks.
  private def options(module: Model.Module): List[Model.Axis] =
    module.option + module.universe.bind(_.option)

  def scope(build: Model.Build, command: Model.Command, values: Map[Text, Text]): Scope =
    // Each module once, where it is first named: those to build, then those to run.
    val modules: List[Text] = List.build: modules =>
      val seen: Set[Text] = Set.build: seen =>
        (command.build.map(_.module) + command.run.map(_.module)).each: module =>
          if !seen.has(module) then
            seen.add(module)
            modules.add(module)

    // The universe the command's modules are built for: the one each of them would be built
    // for alone, where that is the same for them all, and the JVM where it is not.
    val universe: Text = Building.universe(build, modules)

    // The artifacts each step chooses, by its module.
    val chosen: Map[Text, List[Text]] = Map.build: chosen =>
      command.build.each: step =>
        if !step.artifact.nil then chosen(step.module) = step.artifact

    // The universes to build for, which is the one, unless the modules are crates: a crate is
    // built for the platform of each executable of it which is to be made.
    val realms: List[Text] = if universe != Rust.universe then List(universe) else
      List.build: realms =>
        val seen: Set[Text] = Set.build: seen =>
          build.project.each: project =>
            project.module.each: module =>
              val name: Text = t"${project.id}/${module.name}"

              if modules.has(name) then module.artifact.each: product =>
                if chosen.at(name).lay(true)(_.has(product.path)) then
                  Rust.realm(product.`type`).let: realm =>
                    if !seen.has(realm) then
                      seen.add(realm)
                      realms.add(realm)

    // The case each module chooses of each of its options: what its lines say, and over that
    // what an argument which names an option was given, for each module which has the option.
    val declared: Map[Text, Model.Module] = this.modules(build)

    val selected: List[(Text, Model.Selection)] =
      command.build.bind { step => step.set.map((step.module, _)) } +
        command.run.bind { step => step.set.map((step.module, _)) }

    val argued: List[(Text, Text)] = command.argument.bind: argument =>
      argument.option.lay(List[(Text, Text)]()): option =>
        values.at(argument.key).lay(List[(Text, Text)]()) { value => List((option, value)) }

    val choices: Map[Text, Map[Text, Text]] = Map.build: choices =>
      modules.each: module =>
        val own: Map[Text, Text] = Map.build: own =>
          selected.each { (name, selection) => if name == module then own(selection.option) = selection.`case` }

          argued.each: (option, value) =>
            if declared.at(module).lay(false)(options(_).exists(_.name == option)) then own(option) = value

        if !own.nil then choices(module) = own

    Scope(modules, realms, chosen, Recipe.Choices(modules = choices))

  // What is wrong with the cases a command's arguments choose: an argument which names an
  // option is given a case, and a module of the command which has that option has that case.
  def unchosen(build: Model.Build, command: Model.Command, values: Map[Text, Text])
  :   List[Text] =

    val declared: Map[Text, Model.Module] = modules(build)

    command.argument.bind: argument =>
      argument.option.lay(List[Text]()): option =>
        values.at(argument.key).lay(List[Text]()): value =>
          (command.build.map(_.module) + command.run.map(_.module)).bind: module =>
            declared.at(module).lay(List[Text]()): found =>
              options(found).filter(_.name == option).bind: axis =>
                if axis.`case`.exists(_.name == value) then Nil
                else List(t"${argument.name} $value: option $option of $module has no case $value")

  // The files whose changes carry a command out again: those its `watch` lines name, each a
  // glob from the root, where `*` is every file the command is built from and the build file.
  // A build file which cannot be read is watched alone, until it can.
  private def watched(directory: Text, name: Text, words: List[Text], root: Text): Rebuilding.Inputs =
    val file: List[Text] = Buildfile.locate(directory).lay(List[Text]()) { path => List(path.encode) }

    val found: Optional[(List[Text], List[Text])] =
      Buildfile.in(directory).let(_.build).let: build =>
        build.command.seek(_.name == name).let: command =>
          val scope: Scope = this.scope(build, command, read(command, words)(0))

          val all: List[(List[Text], List[Text])] = scope.realms.map: realm =>
            Rebuilding.sources(build, scope.modules, realm, scope.choices, root)

          val named: List[Text] = command.watch.map(_.pattern).filter(_ != t"*")
          val every: Boolean = command.watch.exists(_.pattern == t"*")

          ( (if every then file + all.bind(_(0)) else Nil) + named.bind(Construction.files(root, _)),
            (if every then all.bind(_(1)) else Nil) + named )

    found.lay(Rebuilding.inputs(root, file, Nil)) { (files, globs) => Rebuilding.inputs(root, files, globs) }

  def run
    ( directory: Text,
      command:   Model.Command,
      words:     List[Text],
      width:     Int,
      manner:    Manner,
      halt:      Halting.Halt = Halting.Halt(),
      watch:     Optional[Attend.Watch] = Unset )
    ( using Stdio, Console, Environment, Monitor, Resident, Watcher )
  :   Outcome =

    // The command as the build file has it now, which is not as it had it when a file of
    // it has since changed.
    def once(first: Boolean, record: Optional[Rebuilding.Account]): Outcome =
      Buildfile.in(directory).lay[Outcome](Check.missing(directory)): reading =>
        reading.build.lay[Outcome](Check.failed(reading, manner)): build =>
          if !Check.report(reading, manner) then Tool.Failed else
            val current: Model.Command = build.command.seek(_.name == command.name).or(command)
            val (values, faults) = read(current, words)
            val wrong: List[Text] = faults + (if faults.nil then unchosen(build, current, values) else Nil)

            // A command given words it does not take is a command line which was not
            // understood, as any is (`↯/f.14.1`): each thing wrong with it is said, and then
            // how the command is written.
            if !wrong.nil then
              wrong.each: fault => Fury.complain(CliBolts(CliBolts.usage), fault)
              Fury.misuse(synopsis(current))
            else
              val root: Text = reading.file.parent.let(_.encode).or(t"/")
              carry(build, current, values, root, width, manner, first, record, halt, watch)

    if command.watch.nil then once(true, Unset) else
      Buildfile.locate(directory).lay[Outcome](Check.missing(directory)): file =>
        val root: Text = file.parent.let(_.encode).or(t"/")

        // What is carried out holds the monitor and the resident which `keep` is given too,
        // which the two do not contend for; it is vouched pure, as the work of a board is.
        val files: () -> Rebuilding.Inputs =
          scala.caps.unsafe.unsafeAssumePure(() => watched(directory, command.name, words, root))

        val again: (Boolean, Rebuilding.Account) -> Outcome =
          scala.caps.unsafe.unsafeAssumePure: (first: Boolean, record: Rebuilding.Account) =>
            once(first, record)

        Rebuilding.keep[Outcome](t"command ${command.name}", root, halt)(files)(again)

  // How a command is given its arguments.
  private def synopsis(command: Model.Command): Text =
    val arguments: List[Text] = command.argument.map { argument => t"[${argument.name} <value>]" }
    t"fury ${(command.name :: arguments).join(t" ")}"

  private def carry
    ( build:   Model.Build,
      command: Model.Command,
      values:  Map[Text, Text],
      root:    Text,
      width:   Int,
      manner:  Manner,
      first:   Boolean                       = true,
      record:  Optional[Rebuilding.Account]  = Unset,
      halt:    Halting.Halt                  = Halting.Halt(),
      watch:   Optional[Attend.Watch]        = Unset )
    ( using Stdio, Console, Environment, Monitor, Resident )
  :   Outcome =

    val code: fulminate.Bolt = FuryBolts(FuryBolts.core, 20)
    val scope: Scope = this.scope(build, command, values)
    val modules: List[Text] = scope.modules
    val realms: List[Text] = scope.realms
    val chosen: Map[Text, List[Text]] = scope.chosen

    // What the command says which is not done at all.
    val undone: List[Text] = List.build: undone =>
      command.run.each: step =>
        val told: List[Text] = step.argument.map: argument =>
          if argument.starts(t"$$") then values.at(argument.skip(1)).or(t"") else argument

        val line: Text = (step.module :: told).join(t" ")
        undone.add(t"run $line: nothing runs a module yet")

      command.extract.each: step =>
        undone.add(t"extract ${step.module} ${step.entry}: nothing is extracted yet")

    def made(universe: Text): Building.Outcome =
      Plan.of(build, modules, universe) match
        case fault: Plan.Fault =>
          Fury.complain(fault.bolt, fault.message)
          NoPlan

        case plan: Plan.Planned =>
          if realms.count { _ => true } > 1 then Err.println(t"fury: for ${plan.universe}:")

          // A command which is kept up shows its plan once, and not each time it is built.
          if first then
            Building.show(plan, width, manner)
            Err.println(t"")

          Construction.run
            ( build, plan, root, width, manner, chosen, choices = scope.choices, record = record,
              halt = halt, watch = watch )

    val built: Building.Outcome =
      if modules.nil then Exit.Ok else
        var outcome: Building.Outcome = Exit.Ok
        realms.each { realm => if outcome == Exit.Ok && !halt.stopped then outcome = made(realm) }
        outcome

    if built != Exit.Ok then built
    else if undone.nil then Exit.Ok
    else
      undone.each: message => Fury.complain(code, t"command ${command.name}: $message")
      Tool.Unimplemented
