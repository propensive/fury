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
import interpreters.posixInterpreter
import pyrocosm.{ambient, operands, strays, Attend, Manner, Tool}
import systems.javaBaseSystem
import threads.platformThreads

// Fury as a Pyrocosm tool (fury.md): `about`, `install`, `quit` and `--version` come from `Tool`,
// as does its configuration — the flag, then a `fury.`-prefixed system property, a `FURY_`-
// prefixed environment variable, the project's `.pyrocosm/fury/config.tel` and the user's
// `~/.config/fury/config.tel`. That file has one role — how the Fury program runs on this
// machine (daemon, web front-end, swarm membership) — and never affects what a build produces
// (fury.md §11). The daemon is a node of the Pyrocosm swarm, as every tool's is: `fury hub`
// and its subcommands come from `Tool`. It serves an MCP server too (`McpServer`), which every
// Fury daemon runs, and which the machine's hub serves with every other tool's. It takes the
// work of other machines' Furies (`Farm.service`) only where it is asked to, as every tool's
// daemon does: where a configuration says `listen`, or for as long as `fury listen` runs.
// Its `own` subcommands are named, since a build file's commands are subcommands too, where
// one is: the manpage, which is installed once for every project, has none of those.
val Fury: Tool =
  Tool
    ( t"fury",
      prose = t"Fury is the LIRA build tool: it reads a build file, plans a static DAG of steps " +
        t"and runs them through tools, memoized in the content-addressed store, on this " +
        t"machine or across a swarm of them.",
      web      = Watching.web,
      services = List(Farm.service, McpServer.service, Counselling.service),
      own      = fury.ui.own.map(_.name).to[Set] )

object ui:
  val Check = Subcommand("check", "parse and validate the build file")
  val Build = Subcommand("build", "build a module, and each module it needs")
  val Cancel = Subcommand("cancel", "stop every build which is under way")
  val Listen = Subcommand("listen", "compile steps for Fury on other machines until Ctrl+C")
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
  val Init = Subcommand("init", "make a new project in this directory, from a template")

  // The port a daemon which takes the work of other machines' Furies takes it on
  // (`Farm.service`, which declares it): `--work-port`, or `work-port` in a configuration, and
  // Pyrocosm's port for it where neither says. What is written for it must be a port
  // (`Ports.parse`), or the service is not started, and every command says so. The port
  // alone starts nothing: a daemon takes work where a configuration says `listen`.
  val WorkPort: Tool.PortSetting =
    Tool.port
      ( t"workPort", pyrocosm.Ports.furyWork,
        t"the port on which the daemon takes the work of other machines" )

  // The port the daemon serves its MCP server on (`McpServer.service`, which declares it):
  // `--mcp-port`, or `mcp-port` in a configuration, and any free port where neither says,
  // since the machine's hub finds the server by its advert and not by a port it knows.
  val McpPort: Tool.PortSetting =
    Tool.port(t"mcpPort", 0, t"the port on which the daemon serves the MCP server")

  // The subcommands which are Fury's own, as its usage lists them: each is matched in
  // `dispatch`, which is what offers it as a command line is completed, and none may be the
  // name of a command of a build file (`Commanding.reserved`).
  val own: List[Subcommand] =
    List
      ( Init, Check, Build, Cancel, Schedule, Engine, Telemetry, Editing.ui.Editor, Edit, Cache,
        Listen )

object Client uses parasite.threads, surveillance.Watcher:
  def run(): Unit =
    // What escapes a command is reported, on standard error and with `Tool.Crashed`, and never
    // silently.
    given Backstop = Fury.backstop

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
// the terminal sends one, which Pyrocosm watches for as it does for every tool (`Attend`),
// and tells the invocation of. `fury cancel` may stop it too, between its being opened and
// closed, which is while the command runs: a command line which is only being completed
// opens nothing.
//
// What stops the invocation is told of the signal on the thread which delivers it, and only
// sets a flag; it is vouched pure, as what a watch is given must be.
private case class Stopping(halt: Halting.Halt, watch: Attend.Watch):
  // How a command which may be stopped ends: with `Tool.Aborted`, status 130, where it was
  // stopped, by the signal, by a key of its terminal, by its board being left or by `fury
  // cancel`, whatever it had made by then; and as it ended, otherwise.
  def outcome[ended >: Tool.Aborted.type](result: ended): ended =
    if halt.stopped then Tool.Aborted else watch.outcome(result)

private def halting(label: Text, directory: Text)(using Cli): Stopping =
  val halt: Halting.Halt = Halting.Halt(label, directory)
  val stop: () -> Unit = scala.caps.unsafe.unsafeAssumePure { () => halt.stop() }
  Stopping(halt, Attend.watch(stop))

// How `fury engine` is written, for whoever writes it otherwise.
private object Engine:
  val synopsis: Text = t"fury engine [pause [<build>]|resume [<build>]|boost <build>]"

// The options a subcommand does not take, for it to refuse (`Fury.misuse`): an option which
// nothing reads would otherwise be dropped without a word. `accepted` are its own; the
// settings of the daemon's services are no one subcommand's, and are taken by them all.
private def unknown(rest: List[Argument], accepted: List[Flag | Setting] = Nil): List[Text] =
  rest.strays(accepted + Fury.serviceSettings)

// The words after a subcommand which are neither options nor the values of options. A word
// which is empty is one a command line being completed has not yet got.
private def said(rest: List[Argument]): List[Text] =
  rest.operands(Fury.serviceSettings).map { (argument: Argument) => argument() }.filter(_ != t"")

private def dispatch()
  ( using Cli, Resident, Monitor, Environment, Interpreter, Configurator, Watcher )
:   Execution =

  val width: Int = Fury.columns

  // A command which did what was asked, as the `Exit` it is: beside a misuse, the type of the
  // one value alone would be inferred, and nothing admits that as how a command ends.
  val done: Exit = Exit.Ok

  arguments match
    // A report is terse where `--terse` asks, as it is to a pipe, an agent or a workflow
    // without being asked (`Manner.detect`); the option is read here, outside the command.
    case ui.Check() :: rest =>
      val terse: Boolean = Tool.terse
      val refused: List[Text] = unknown(rest, List(Tool.ui.Terse))
      val surplus: Boolean = !said(rest).nil

      ambient:
        if !refused.nil || surplus then Fury.misuse(t"fury check [--terse]", refused)
        else Check.run(summon[WorkingDirectory].directory(), Manner.detect(terse))

    // A new project, from the template which is named, in the directory the command is run
    // in, and not in one above it which has a build file: or, with none named, the templates.
    // What a template takes is its own to say, so the words are the command's to read; they
    // are offered what they may be as a command line is completed. `--force` and `--from`
    // are read here, which is what has them offered, and in the manual.
    case ui.Init() :: rest =>
      val more: List[Text] = Fury.serviceSettings.bind: setting =>
        (setting.flag.name :: setting.flag.aliases).map(Flag.serialize(_))

      Initializing.suggest(rest, summon[Cli].workingDirectory.directory(), more)
      Tool.flagPresent(Initializing.ui.Force)
      summon[Cli].parameter[Text](Initializing.ui.From)(using summon, Discoverable.noSuggestions[Text])
      val words: List[Text] = rest.map { (argument: Argument) => argument() }

      ambient(Initializing.run(summon[WorkingDirectory].directory(), words, more))

    // The suggestions are made here, and not in the command: they are asked for as a command
    // line is completed, when no command runs.
    case ui.Build() :: rest =>
      val directory: Text = summon[Cli].workingDirectory.directory()

      val asked: Building.Asked =
        Building.asked(rest, Buildfile.in(directory).let(_.build), Fury.serviceSettings)

      val targets: List[Text] = asked.operands

      // A build in the background is not this invocation's to stop: only `fury cancel` does.
      if !asked.strays.nil then
        ambient(Fury.misuse(t"fury build [options] <project>/<module>...", asked.strays))
      else if asked.background then
        ambient:
          Building.background
            ( summon[WorkingDirectory].directory(), targets, asked.universe, width,
              Manner.detect(asked.terse), asked.artifacts, asked.fresh )
      else
        val stopping: Stopping = halting(Building.label(targets), directory)
        val halt: Halting.Halt = stopping.halt

        ambient:
          try
            halt.open()

            stopping.outcome[Building.Outcome]:
              Building.run
                ( summon[WorkingDirectory].directory(), targets, asked.universe, width,
                  Manner.detect(asked.terse), asked.artifacts, asked.fresh, halt,
                  watch = stopping.watch )

          finally halt.close()

    case ui.Cancel() :: rest =>
      val refused: List[Text] = unknown(rest)
      val surplus: Boolean = !said(rest).nil

      ambient:
        if !refused.nil || surplus then Fury.misuse(t"fury cancel", refused) else
          val stopped: List[Halting.Halt] = Halting.cancel()

          if stopped.nil then Out.println(t"fury: no build is under way") else stopped.each: halt =>
            val where: Text = if halt.background then t", which was in the background" else t""
            Out.println(t"fury: cancelled ${halt.label}$where")

          done

    // `fury listen [--work-port <port>]`: this machine compiles steps for the Fury of other
    // machines, and has them compile for it, until Ctrl+C; as the daemon does for as long as
    // it lives where a configuration says `listen`. The listener is advertised on the swarm,
    // so a machine which has joined this one finds it; `fury hub invite` is how it joins.
    // Its settings are read here, while the command line is there to read.
    case ui.Listen() :: rest =>
      val port: Tool.Ported = Fury.port(ui.WorkPort)
      Fury.declare()
      val settings: Text -> Optional[Text] = Fury.reader(Farm.service)
      val refused: List[Text] = unknown(rest)
      val surplus: Boolean = !said(rest).nil

      ambient:
        import probates.cancelProbate

        if !refused.nil || surplus
        then Fury.misuse(t"fury listen [--work-port <port>] [--capability <words>]", refused)
        else if !port.valid then Fury.misported(port)
        else
          val number: Int = port.number.or(ui.WorkPort.default)
          val stopped: Atomic[Boolean] = Atomic(false)

          // The service holds the monitor which the wait for Ctrl+C is given too, which the
          // two do not contend for; it is vouched pure for the task which runs it.
          val serve: () -> Unit =
            scala.caps.unsafe.unsafeAssumePure { () => Fury.run(Farm.service, number, settings) }

          Err.println(t"fury: taking the work of other machines on port $number (Ctrl+C to stop)")

          async:
            try serve() finally stopped() = true

          Attend.until(stopped())(())
          Farm.service.stop()
          Err.println(t"fury: no longer taking the work of other machines")
          done

    // The policy the daemon's builds are scheduled by, which a build takes as it starts. The
    // words which name one are offered here, as a command line is completed.
    case ui.Schedule() :: rest =>
      Scheduling.suggest(rest)
      val refused: List[Text] = unknown(rest)
      val words: List[Text] = said(rest)

      if refused.nil && Scheduling.asked(words) then
        ambient:
          Scheduling.parse(words).let(Scheduling.choose(_))
          val now: Text = if words.nil then t"" else t" now"
          Out.println(t"fury: builds are$now scheduled as `${Scheduling.policy.name}`")
          Exit.Ok
      else
        val order: Text = t"[planned|critical|largest]"
        val synopsis: Text = t"fury schedule [learned|unbounded $order|fixed <count> $order]"
        ambient(Fury.misuse(synopsis, refused))

    // Every build of the daemon starts nothing new while it is paused, which leaves the
    // machine quiet for as long as something else needs it so. A build is named by the word
    // after `pause`, `resume` or `boost`, and those it might be are offered for that word as a
    // command line is completed: whether or not any of it is written yet, so in each case.
    case ui.Engine() :: rest if !unknown(rest).nil =>
      val refused: List[Text] = unknown(rest)
      ambient(Fury.misuse(Engine.synopsis, refused))

    case ui.Engine() :: ui.Pause() :: name :: _ if name() != t"" =>
      Halting.suggest(name)(!_.paused())
      val watch: Attend.Watch = Attend.watch()

      ambient:
        Halting.pause(name()).lay(Out.println(t"fury: no build under way is called ${name()}")): halt =>
          // What the build is compiling goes on to its end, and the command waits for it.
          if Construction.settle(halt.name, watch)
          then Out.println(t"fury: ${halt.name}, ${halt.label}, is paused, and nothing is being compiled for it")
          else Out.println(t"fury: ${halt.name}, ${halt.label}, is paused, though ${halt.compiling()} of its steps are still being compiled")

        watch.outcome[Exit | Tool.Aborted.type](Exit.Ok)

    case ui.Engine() :: ui.Pause() :: rest =>
      rest.head.let(Halting.suggest(_)(!_.paused()))

      // The wait is behind a board, which may be left: the command was then interrupted,
      // and ends as one which was, with the builds paused all the same.
      val watch: Attend.Watch = Attend.watch()

      ambient:
        val already: Boolean = Scheduling.paused.swap(true)

        // What is being compiled goes on to its end, and the command waits for it, so that
        // whatever follows it has the machine to itself.
        val quiet: Boolean = Construction.settle(watch = watch)
        val paused: Text = if already then t"were paused already" else t"are paused"

        if quiet then Out.println(t"fury: builds $paused, and nothing is being compiled")
        else Out.println(t"fury: builds $paused, though ${Scheduling.active()} of their steps are still being compiled")

        watch.outcome[Exit | Tool.Aborted.type](Exit.Ok)

    case ui.Engine() :: ui.Resume() :: name :: _ if name() != t"" =>
      Halting.suggest(name)(_.paused())

      ambient:
        Halting.resume(name()).lay(Out.println(t"fury: no build under way is called ${name()}")): halt =>
          Out.println(t"fury: ${halt.name}, ${halt.label}, is resumed")

        Exit.Ok

    case ui.Engine() :: ui.Resume() :: rest =>
      rest.head.let(Halting.suggest(_)(_.paused()))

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
        val active: Int = Scheduling.active()
        val steps: Text = if active == 1 then t"1 step is" else t"$active steps are"
        val state: Text = if Scheduling.paused() then t"paused" else t"not paused"
        Out.println(t"fury: builds are $state; $steps being compiled")

        // The builds under way, in the order they come in: the first has the machine first.
        Halting.ranked.each: halt =>
          val boosted: Text = if halt.boosted then t", boosted" else t""
          val paused: Text = if halt.paused() then t", paused" else t""
          val waiting: Text = if halt.wanting() > 0 then t", ${halt.wanting()} waiting" else t""
          Out.println(t"  ${halt.name}: ${halt.label}; ${halt.compiling()} compiling$waiting$boosted$paused")

        Exit.Ok

    case ui.Engine() :: _ =>
      ambient(Fury.misuse(Engine.synopsis))

    case ui.Telemetry() :: rest =>
      val refused: List[Text] = unknown(rest)
      val surplus: Boolean = !said(rest).nil

      ambient:
        if !refused.nil || surplus then Fury.misuse(t"fury telemetry", refused) else
          val file: Text = Telemetry.file
          Out.println(t"fury: builds on this machine record themselves in $file")
          done

    case Editing.ui.Editor() :: rest =>
      val once: Boolean = Editing.once
      val terse: Boolean = Tool.terse
      val refused: List[Text] = unknown(rest, List(Editing.ui.Once, Tool.ui.Terse))
      val surplus: Boolean = !said(rest).nil

      val stopping: Stopping =
        halting(Editing.label, summon[Cli].workingDirectory.directory())

      val halt: Halting.Halt = stopping.halt

      ambient:
        if !refused.nil || surplus then Fury.misuse(t"fury editor [--once] [--terse]", refused)
        else
          try
            halt.open()

            stopping.outcome[Building.Outcome]:
              Editing.run
                ( summon[WorkingDirectory].directory(), width, Manner.detect(terse), !once,
                  halt, stopping.watch )

          finally halt.close()

    case ui.Cache() :: ui.Clear() :: rest =>
      val refused: List[Text] = unknown(rest)
      val surplus: Boolean = !said(rest).nil

      ambient:
        if !refused.nil || surplus then Fury.misuse(t"fury cache clear", refused) else
          val found = Caching.measure()
          Caching.clear()
          val size: Text = t"${(found.filed + found.unpacked)/(1024*1024)} MiB"
          Out.println(t"fury: cleared ${found.entries} entries, of $size, from ${Caching.store}")
          done

    case ui.Cache() :: rest if !unknown(rest).nil || !said(rest).nil =>
      val refused: List[Text] = unknown(rest)
      ambient(Fury.misuse(t"fury cache [clear]", refused))

    case ui.Cache() :: _ =>
      ambient:
        Caching.settled(60000L)
        val found = Caching.measure()
        def mib(bytes: Long): Text = t"${bytes/(1024*1024)} MiB"
        Out.println(t"fury: ${found.entries} entries, of ${mib(found.filed)}, are kept in ${Caching.store}")
        Out.println(t"fury: unpacked, for the compiler, they are ${mib(found.unpacked)} in ${Caching.worked}")

        val packing: Text = pyrocosm.Timing.show(found.packing)
        val compiling: Text = pyrocosm.Timing.show(found.compiling)

        Out.println
          ( t"fury: their files took $packing to make, and their steps $compiling to compile" )

        if found.opaque > 0
        then Out.println(t"fury: ${found.opaque} of them have no atoms, as no discipline could make any")

        Out.println(t"fury: `fury cache clear` deletes them")
        Exit.Ok

    case ui.Edit() :: ui.Reduce() :: rest =>
      val refused: List[Text] = unknown(rest)
      val surplus: Boolean = !said(rest).nil

      ambient:
        if !refused.nil || surplus then Fury.misuse(t"fury edit reduce", refused)
        else Reduction.run(summon[WorkingDirectory].directory())

    case ui.Edit() :: ui.Hash() :: rest =>
      val refused: List[Text] = unknown(rest)
      val surplus: Boolean = !said(rest).nil

      ambient:
        if !refused.nil || surplus then Fury.misuse(t"fury edit hash", refused)
        else Hashes.run(summon[WorkingDirectory].directory())

    // What each does is said by `fury help edit`.
    case ui.Edit() :: rest =>
      val refused: List[Text] = unknown(rest)
      ambient(Fury.misuse(t"fury edit <reduce|hash>", refused))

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
          val stopping: Stopping = halting(t"command ${command.name}", directory)
          val halt: Halting.Halt = stopping.halt

          ambient:
            try
              halt.open()

              // The words after a command of the build file are its own, so `--terse` is
              // not read of them: its report is terse where it would be without being asked.
              stopping.outcome[Commanding.Outcome]:
                Commanding.run
                  ( summon[WorkingDirectory].directory(), command, words, width,
                    Manner.detect(), halt, stopping.watch )

            finally halt.close()

        case _ =>
          ambient(Fury.usage(ui.own + subcommands))

    case _ =>
      val directory: Text = summon[Cli].workingDirectory.directory()

      val subcommands: List[Subcommand] =
        Commanding.declared(directory).map(Commanding.subcommand(_))

      ambient(Fury.usage(ui.own + subcommands))
