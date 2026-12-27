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
  val Edit = Subcommand("edit", "rewrite the build file, keeping what it says")
  val Reduce = Subcommand("reduce", "delete each dependency a module has anyway")
  val Hash = Subcommand("hash", "fetch each file named by its address, and write its hash")
  val Cache = Subcommand("cache", "say what is kept of earlier builds, or clear it")
  val Clear = Subcommand("clear", "delete everything which is kept of earlier builds")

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
private def dispatch()(using Cli, Resident, Monitor, Environment, Interpreter, Configurator)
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

      ambient:
        Building.run
          ( summon[WorkingDirectory].directory(), targets, asked.universe, width, asked.artifacts,
            asked.fresh )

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
          Commanding.suggest(command, rest)
          val words: List[Text] = rest.map { (argument: Argument) => argument() }

          ambient:
            Commanding.run(summon[WorkingDirectory].directory(), command, words, width)

        case _ =>
          ambient(Fury.usage(List(ui.Check, ui.Build, ui.Edit) + subcommands))

    case _ =>
      val directory: Text = summon[Cli].workingDirectory.directory()

      val subcommands: List[Subcommand] =
        Commanding.declared(directory).map(Commanding.subcommand(_))

      ambient(Fury.usage(List(ui.Check, ui.Build, ui.Edit) + subcommands))
