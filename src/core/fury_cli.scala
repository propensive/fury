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

// `pyrocosm.Tool` is imported explicitly, so that it outranks the `Tool` the `soundness.*`
// wildcard exports (anthology's); `standard` is a package-level extension on it.
import backstops.silentBackstop
import interpreters.posixInterpreter
import pyrocosm.{ambient, Tool}
import systems.javaBaseSystem
import threads.platformThreads

// Fury as a Pyrocosm tool (fury.md): `about`, `install`, `quit` and `--version` come from `Tool`,
// as does its configuration — the flag, then a `fury.`-prefixed system property, a `FURY_`-
// prefixed environment variable, the project's `.pyrocosm/fury/config.tel` and the user's
// `~/.config/fury/config.tel`. That file has one role — how the Fury program runs on this
// machine (daemon, web front-end, swarm membership) — and never affects what a build produces
// (fury.md §11). The daemon is a node of the Pyrocosm swarm, as every tool's is: `fury swarm`
// and its subcommands come from `Tool`. It serves an MCP server too (`McpServer`), which every
// Fury daemon runs, and which the machine's hub serves with every other tool's.
val Fury: Tool =
  Tool
    ( t"fury",
      prose = t"Fury is the LIRA build tool: it reads a build file, plans a static DAG of steps " +
        t"and runs them through tools, memoized in the content-addressed store, on this " +
        t"machine or across a swarm of them.",
      web      = Watching.web,
      services = List(Farm.service, McpServer.service) )

object ui:
  val Check = Subcommand("check", "parse and validate the build file")
  val Build = Subcommand("build", "build a module, and each module it needs")
  val Cancel = Subcommand("cancel", "stop every build which is under way")
  val Schedule = Subcommand("schedule", "say how builds decide when to compile each step, or change it")
  val Telemetry = Subcommand("telemetry", "say where builds record what they measure of themselves")
  val Engine = Subcommand("engine", "say whether builds are paused, or pause or resume them")
  val Pause = Subcommand("pause", "start no more steps, in any build, until resumed")
  val Resume = Subcommand("resume", "let builds start steps again")
  val Boost = Subcommand("boost", "put a build, by its name, before every other")
  val Edit = Subcommand("edit", "rewrite the build file, keeping what it says")
  val Reduce = Subcommand("reduce", "delete each dependency a module has anyway")
  val Hash = Subcommand("hash", "fetch each file named by its address, and write its hash")
  val Cache = Subcommand("cache", "say what is kept of earlier builds, or clear it")
  val Clear = Subcommand("clear", "delete everything which is kept of earlier builds")

  // The subcommands which are Fury's own, as its usage lists them: each is matched in
  // `dispatch`, which is what offers it as a command line is completed, and none may be the
  // name of a command of a build file (`Commanding.reserved`).
  val own: List[Subcommand] =
    List(Check, Build, Cancel, Schedule, Engine, Telemetry, Editing.ui.Editor, Edit, Cache)

object Client uses parasite.threads, surveillance.Watcher:
  def run(): Unit =
    // The completions executive supervises under the global `threads`, a capability it declares it
    // uses; `cli` takes a pure executive, so it is vouched pure here.
    given executive: exoskeleton.executives.CompletionsExecutive =
      scala.caps.unsafe.unsafeAssumePure(executives.completionsExecutive)

    // Proscala 1.8.1 checks the block given to `standard` as an argument, though `standard` is
    // inline and expands it in place: it holds the `Cli`, the `Resident` and the `Monitor`
    // which `standard` is given too, and separation checking refuses that. It is vouched pure,
    // since `standard` does no more with it than call it.
    cli:
      val work: Configurator -> Execution =
        scala.caps.unsafe.unsafeAssumePure: (configurator: Configurator) =>
          given Configurator = configurator
          dispatch()

      Fury.standard(work(summon[Configurator]))

// The dispatch is a method rather than the body of the `cli` block: that block runs on a
// connection's task and may retain only what is durable, a rule the inline body's closures fail
// under, where a method's are typed on their own.
//
// It is given the `Watcher` which a build that is kept up listens to its directories with:
// a top-level definition can carry no `uses` clause, so `Client`, which has one, gives it.
// What stops the builds of this invocation (`Halting`), which Ctrl+C does: the signal, where
// the terminal sends one. `fury cancel` may stop it too, between its being opened and closed,
// which is while the command runs: a command line which is only being completed opens nothing.
private def halting(label: Text, directory: Text)(using Cli): Halting.Halt =
  val halt: Halting.Halt = Halting.Halt(label, directory)

  trap:
    case profanity.Signal(Interrupt.Int, _, _, _) =>
      halt.stop()
      Signal.Response.Accept

  halt

private def dispatch()
  ( using Cli, Resident, Monitor, Environment, Interpreter, Configurator, Watcher )
:   Execution =

  val width: Int = Fury.columns

  arguments match
    case ui.Check() :: _ =>
      ambient:
        Check.run(summon[WorkingDirectory].directory(), width)

    // The suggestions are made here, and not in the command: they are asked for as a command
    // line is completed, when no command runs.
    case ui.Build() :: rest =>
      val directory: Text = summon[Cli].workingDirectory.directory()
      val words: List[Text] = rest.map { (argument: Argument) => argument() }
      val asked: Building.Asked = Building.asked(words)

      val targets: List[Text] =
        asked.operands.filter { word => word != t"" && !word.starts(t"-") }

      Building.suggest(rest, directory)

      // A build asks the `Resident` whether it has a terminal to draw on, and `ambient` is
      // given the `Resident` too, to ask it the same of what is printed: separation checking
      // refuses that. Each is vouched pure, since the two do not contend for it: `ambient` does
      // no more than call it.
      //
      // A build in the background is not this invocation's to stop: only `fury cancel` does.
      if asked.background then
        val work: (Stdio, Environment, Text) -> Building.Outcome =
          scala.caps.unsafe.unsafeAssumePure:
            (stdio: Stdio, environment: Environment, directory: Text) =>
              given Stdio = stdio
              given Environment = environment

              Building.background
                ( directory, targets, asked.universe, width, asked.artifacts, asked.fresh )

        ambient:
          work(summon[Stdio], summon[Environment], summon[WorkingDirectory].directory())
      else
        val halt: Halting.Halt = halting(Building.label(targets), directory)

        val work: (Stdio, Console, Environment, Text) -> Building.Outcome =
          scala.caps.unsafe.unsafeAssumePure:
            (stdio: Stdio, console: Console, environment: Environment, directory: Text) =>
              given Stdio = stdio
              given Console = console
              given Environment = environment

              Building.run
                ( directory, targets, asked.universe, width, asked.artifacts, asked.fresh, halt )

        ambient:
          try
            halt.open()

            work
              ( summon[Stdio], summon[Console], summon[Environment],
                summon[WorkingDirectory].directory() )

          finally halt.close()

    case ui.Cancel() :: _ =>
      ambient:
        val stopped: List[Halting.Halt] = Halting.cancel()

        if stopped.nil then Out.println(t"fury: no build is under way") else stopped.each: halt =>
          val where: Text = if halt.background then t", which was in the background" else t""
          Out.println(t"fury: cancelled ${halt.label}$where")

        Exit.Ok

    // The policy the daemon's builds are scheduled by, which a build takes as it starts. The
    // words which name one are offered here, as a command line is completed.
    case ui.Schedule() :: rest =>
      Scheduling.suggest(rest)
      val words: List[Text] = rest.map { (argument: Argument) => argument() }.filter(_ != t"")

      if Scheduling.asked(words) then
        ambient:
          Scheduling.parse(words).let(Scheduling.choose(_))
          val now: Text = if words.nil then t"" else t" now"
          Out.println(t"fury: builds are$now scheduled as `${Scheduling.policy.name}`")
          Exit.Ok
      else
        ambient:
          Out.println(t"Usage: fury schedule [fixed <count>|unbounded] [planned|critical|largest]")
          Tool.UsageError

    // Every build of the daemon starts nothing new while it is paused, which leaves the
    // machine quiet for as long as something else needs it so. A build is named by the word
    // after `pause`, `resume` or `boost`, and those it might be are offered for that word as a
    // command line is completed: whether or not any of it is written yet, so in each case.
    case ui.Engine() :: ui.Pause() :: name :: _ if name() != t"" =>
      Halting.suggest(name)(!_.paused.get)

      // As a build is: what waits for the steps under way asks the `Resident` for a screen.
      val settle: (Stdio, Console, Environment, Text) -> Boolean =
        scala.caps.unsafe.unsafeAssumePure:
          (stdio: Stdio, console: Console, environment: Environment, name: Text) =>
            given Stdio = stdio
            given Console = console
            given Environment = environment
            Construction.settle(name)

      ambient:
        Halting.pause(name()).lay(Out.println(t"fury: no build under way is called ${name()}")): halt =>
          // What the build is compiling goes on to its end, and the command waits for it.
          if settle(summon[Stdio], summon[Console], summon[Environment], halt.name)
          then Out.println(t"fury: ${halt.name}, ${halt.label}, is paused, and nothing is being compiled for it")
          else Out.println(t"fury: ${halt.name}, ${halt.label}, is paused, though ${halt.compiling.get} of its steps are still being compiled")

        Exit.Ok

    case ui.Engine() :: ui.Pause() :: rest =>
      rest.head.let(Halting.suggest(_)(!_.paused.get))

      // As a build is: what waits for the steps under way asks the `Resident` for a screen.
      val settle: (Stdio, Console, Environment) -> Boolean =
        scala.caps.unsafe.unsafeAssumePure:
          (stdio: Stdio, console: Console, environment: Environment) =>
            given Stdio = stdio
            given Console = console
            given Environment = environment
            Construction.settle()

      ambient:
        val already: Boolean = Scheduling.paused.getAndSet(true)

        // What is being compiled goes on to its end, and the command waits for it, so that
        // whatever follows it has the machine to itself.
        val quiet: Boolean = settle(summon[Stdio], summon[Console], summon[Environment])
        val paused: Text = if already then t"were paused already" else t"are paused"

        if quiet then Out.println(t"fury: builds $paused, and nothing is being compiled")
        else Out.println(t"fury: builds $paused, though ${Scheduling.active.get} of their steps are still being compiled")

        Exit.Ok

    case ui.Engine() :: ui.Resume() :: name :: _ if name() != t"" =>
      Halting.suggest(name)(_.paused.get)

      ambient:
        Halting.resume(name()).lay(Out.println(t"fury: no build under way is called ${name()}")): halt =>
          Out.println(t"fury: ${halt.name}, ${halt.label}, is resumed")

        Exit.Ok

    case ui.Engine() :: ui.Resume() :: rest =>
      rest.head.let(Halting.suggest(_)(_.paused.get))

      ambient:
        Out.println(t"fury: builds ${if Halting.resume() then t"are resumed" else t"were not paused"}")
        Exit.Ok

    case ui.Engine() :: ui.Boost() :: name :: _ =>
      Halting.suggest(name)(!_.boosted)

      ambient:
        Halting.boost(name()).lay(Out.println(t"fury: no build under way is called ${name()}")): halt =>
          Out.println(t"fury: ${halt.name}, ${halt.label}, now comes before every other build")

        Exit.Ok

    case ui.Engine() :: Nil =>
      ambient:
        val active: Int = Scheduling.active.get
        val steps: Text = if active == 1 then t"1 step is" else t"$active steps are"
        val state: Text = if Scheduling.paused.get then t"paused" else t"not paused"
        Out.println(t"fury: builds are $state; $steps being compiled")

        // The builds under way, in the order they come in: the first has the machine first.
        Halting.ranked.each: halt =>
          val boosted: Text = if halt.boosted then t", boosted" else t""
          val paused: Text = if halt.paused.get then t", paused" else t""
          val waiting: Text = if halt.wanting.get > 0 then t", ${halt.wanting.get} waiting" else t""
          Out.println(t"  ${halt.name}: ${halt.label}; ${halt.compiling.get} compiling$waiting$boosted$paused")

        Exit.Ok

    case ui.Engine() :: _ =>
      ambient:
        Out.println(t"Usage: fury engine [pause [<build>]|resume [<build>]|boost <build>]")
        Tool.UsageError

    case ui.Telemetry() :: _ =>
      ambient:
        Out.println(t"fury: builds on this machine record themselves in ${Telemetry.file.toString.tt}")
        Exit.Ok

    case Editing.ui.Editor() :: rest =>
      val words: List[Text] = rest.map { (argument: Argument) => argument() }
      Editing.suggest(words)
      val halt: Halting.Halt = halting(Editing.label, summon[Cli].workingDirectory.directory())

      // A build which is kept up waits on the command line for Ctrl+C, so it holds the `Cli`
      // which `ambient` is given too, and separation checking refuses that. It is vouched
      // pure, since the two do not contend for it: `ambient` does no more than call it.
      val work: (Stdio, Console, Environment, Text) -> Building.Outcome =
        scala.caps.unsafe.unsafeAssumePure:
          (stdio: Stdio, console: Console, environment: Environment, directory: Text) =>
            given Stdio = stdio
            given Console = console
            given Environment = environment
            Editing.run(directory, width, !words.has(Editing.once), halt)

      ambient:
        try
          halt.open()

          work
            ( summon[Stdio], summon[Console], summon[Environment],
              summon[WorkingDirectory].directory() )

        finally halt.close()

    case ui.Cache() :: ui.Clear() :: _ =>
      ambient:
        val found = Caching.measure()
        Caching.clear()
        val bytes: Long = found.filed + found.unpacked
        Out.println(t"fury: cleared ${found.entries} entries, of ${bytes/(1024*1024)} MiB, from ${Caching.store}")
        Exit.Ok

    case ui.Cache() :: _ =>
      ambient:
        Caching.settled(60000L)
        val found = Caching.measure()
        def mib(bytes: Long): Text = t"${bytes/(1024*1024)} MiB"
        def seconds(millis: Long): Text = t"${millis/1000}.${(millis%1000)/100}s"
        Out.println(t"fury: ${found.entries} entries, of ${mib(found.filed)}, are kept in ${Caching.store}")
        Out.println(t"fury: unpacked, for the compiler, they are ${mib(found.unpacked)} in ${Caching.worked}")

        Out.println
          ( t"fury: their files took ${seconds(found.packing)} to make, and their steps " +
              t"${seconds(found.compiling)} to compile" )

        if found.opaque > 0
        then Out.println(t"fury: ${found.opaque} of them have no atoms, as no discipline could make any")

        Out.println(t"fury: `fury cache clear` deletes them")
        Exit.Ok

    case ui.Edit() :: ui.Reduce() :: _ =>
      ambient:
        Reduction.run(summon[WorkingDirectory].directory())

    case ui.Edit() :: ui.Hash() :: _ =>
      ambient:
        Hashes.run(summon[WorkingDirectory].directory())

    case ui.Edit() :: _ =>
      ambient:
        Out.println(t"Usage: fury edit <reduce|hash>")
        Out.println(t"")
        Out.println(t"  reduce  delete each dependency a module has anyway")
        Out.println(t"  hash    fetch each file named by its address, and write its hash")
        Tool.UsageError

    // A command of the build file. Each is tried, so that each is offered as a command line
    // is completed, when none is yet matched.
    case head :: rest =>
      val directory: Text = summon[Cli].workingDirectory.directory()
      val commands: List[Model.Command] = Commanding.declared(directory)
      val subcommands: List[Subcommand] = commands.map(Commanding.subcommand(_))

      commands.seek { command => Commanding.subcommand(command).unapply(head) } match
        case command: Model.Command =>
          Commanding.suggest(command, rest, directory)
          val words: List[Text] = rest.map { (argument: Argument) => argument() }
          val halt: Halting.Halt = halting(t"command ${command.name}", directory)

          // As `fury editor` is, since a command may be kept up too.
          val work: (Stdio, Console, Environment, Text) -> Commanding.Outcome =
            scala.caps.unsafe.unsafeAssumePure:
              (stdio: Stdio, console: Console, environment: Environment, directory: Text) =>
                given Stdio = stdio
                given Console = console
                given Environment = environment
                Commanding.run(directory, command, words, width, halt)

          ambient:
            try
              halt.open()

              work
                ( summon[Stdio], summon[Console], summon[Environment],
                  summon[WorkingDirectory].directory() )

            finally halt.close()

        case _ =>
          ambient(Fury.usage(ui.own + subcommands))

    case _ =>
      val directory: Text = summon[Cli].workingDirectory.directory()

      val subcommands: List[Subcommand] =
        Commanding.declared(directory).map(Commanding.subcommand(_))

      ambient(Fury.usage(ui.own + subcommands))
