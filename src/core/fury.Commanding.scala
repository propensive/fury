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

object Misused extends Status(6, t"the command was given arguments it does not take")
object Unfinished extends Status(7, t"the command has steps which nothing carries out yet")

// A `command` of the build file is a subcommand of `fury`: `command test` is run as `fury
// test`, and is offered when a command line is completed, as each of its arguments is.
//
// An argument is declared as it is given, `argument --only *`, and given as `--only <value>`
// or `--only=<value>`. One which is not declared is an error, as is a word which is no
// argument at all: a command takes nothing it does not say it takes (fury.md §12).
//
// A command is carried out as far as Fury can yet carry anything out: the modules it builds,
// and those it runs, are built together, as one plan. Nothing runs a module yet, extracts from
// the store or watches a file, and a step's choice of option changes nothing, so each of
// these is said, and a command with a `run` or an `extract` does not succeed.
//
// Fury's own subcommands are not to be had: a command with the name of one is an error of the
// build file, and is never run.
object Commanding:
  type Outcome = Building.Outcome | Misused.type | Unfinished.type

  // The subcommands which are Fury's own, or Pyrocosm's for every tool.
  val reserved: Set[Text] =
    Set(t"check", t"build", t"edit", t"about", t"install", t"quit", t"upgrade", t"swarm", t"serve", t"stop")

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

  // The arguments of a command, as suggestions for each word after its name which is not the
  // value of the argument before it.
  def suggest(command: Model.Command, arguments: List[Argument])(using Cli): Unit =
    val offered: List[Suggestion] = command.argument.map: argument =>
      Suggestion(argument.name, argument.default.let { default => t"by default, $default" })

    def recur(arguments: List[Argument], value: Boolean): Unit = arguments match
      case argument :: rest =>
        if !value then summon[Cli].suggest(argument, offered, t"", t"")
        val word: Text = argument()
        recur(rest, !value && command.argument.exists(_.name == word))

      case _ =>
        ()

    recur(arguments, false)

  def run(directory: Text, command: Model.Command, words: List[Text], width: Int)
    ( using Stdio, Console, Environment, Monitor, Resident )
  :   Outcome =

    Buildfile.in(directory).lay[Outcome](Check.missing(directory)): reading =>
      reading.build.lay[Outcome](Check.failed(reading, width)): build =>
        if !Check.report(reading, width) then CheckFailed else
          val (values, faults) = read(command, words)

          if !faults.nil then
            val label: Text = FuryBolts(FuryBolts.core, 19).label
            faults.each { fault => Out.println(t"fury: $label $fault") }
            usage(command)
            Misused
          else
            val root: Text = reading.file.parent.let(_.encode).or(t"/")
            carry(build, command, values, root, width)

  // How a command is given its arguments.
  private def usage(command: Model.Command)(using Stdio): Unit =
    val arguments: List[Text] = command.argument.map { argument => t"[${argument.name} <value>]" }
    Out.println(t"usage: fury ${(command.name :: arguments).join(t" ")}")

  private def carry
    ( build: Model.Build, command: Model.Command, values: Map[Text, Text], root: Text, width: Int )
    ( using Stdio, Console, Environment, Monitor, Resident )
  :   Outcome =

    val label: Text = FuryBolts(FuryBolts.core, 20).label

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

    // What the command says which changes nothing yet.
    val ignored: List[Text] = List.build: ignored =>
      if !command.watch.nil then ignored.add(t"it is built once: nothing watches a file yet")

      command.build.each: step =>
        if !step.set.nil
        then ignored.add(t"build ${step.module}: its options are not chosen yet")


    // What the command says which is not done at all.
    val undone: List[Text] = List.build: undone =>
      command.run.each: step =>
        val told: List[Text] = step.argument.map: argument =>
          if argument.starts(t"$$") then values.at(argument.skip(1)).or(t"") else argument

        val line: Text = (step.module :: told).join(t" ")
        undone.add(t"run $line: nothing runs a module yet")

      command.extract.each: step =>
        undone.add(t"extract ${step.module} ${step.entry}: nothing is extracted yet")

    ignored.each { message => Out.println(t"fury: command ${command.name}: $message") }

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

    def made(universe: Text): Building.Outcome =
      Plan.of(build, modules, universe) match
        case fault: Plan.Fault =>
          Out.println(t"fury: ${fault.bolt.label} ${fault.message}")
          NoPlan

        case plan: Plan.Planned =>
          if realms.count { _ => true } > 1 then Out.println(t"fury: for ${plan.universe}:")
          Building.show(plan, width)
          Out.println(t"")
          Construction.run(build, plan, root, width, chosen)

    val built: Building.Outcome =
      if modules.nil then Exit.Ok else
        var outcome: Building.Outcome = Exit.Ok
        realms.each { realm => if outcome == Exit.Ok then outcome = made(realm) }
        outcome

    if built != Exit.Ok then built
    else if undone.nil then Exit.Ok
    else
      undone.each { message => Out.println(t"fury: $label command ${command.name}: $message") }
      Unfinished
