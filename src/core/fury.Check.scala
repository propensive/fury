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

import pyrocosm.{Manner, TerminalRenderer, Tool}
import pyrocosm.standardRendering.given

// `fury check` (fury.md §15, step 1): find the build file, read it (`Buildfile`), print what it
// declares, and then what the lint finds in it (`Lint`), each finding with the lines of the
// file it is about. Nothing is resolved and nothing is built.
//
// What is wrong with the build file is printed as every Pyrocosm tool prints a report
// (`Fury.report`), in the `manner` the invocation calls for: at a terminal each problem with
// its lines of the file, and to a pipe, an agent or a workflow a line for each. A problem is
// on standard error, whichever command found it; what `fury check` was asked for, which is
// what the build file declares and how many problems it has, is on standard output.
//
// A build file which cannot be found is ↯/f.33.1; the others are the errors of what reads and
// checks it, each reported with its own code.
object Check:
  type Outcome = Exit | Tool.Missing.type | Tool.Failed.type

  def run(directory: Text, manner: Manner)(using Stdio, Environment): Outcome =
    Buildfile.in(directory).lay[Outcome](missing(directory)): reading =>
      reading.build.lay[Outcome](failed(reading, manner)): build =>
        summarize(reading.file, build)
        if report(reading, manner, asked = true) then Exit.Ok else Tool.Failed

  // The lint's findings, shown, with how many there are: `false` when any is an error. How
  // many is what `fury check` was asked for (`asked`), and is on standard output; to any
  // other command it is said of the build file it needs, on standard error, as the findings
  // are for both.
  def report(reading: Buildfile.Reading, manner: Manner, asked: Boolean = false)
    ( using Stdio, Environment )
  :   Boolean =

    val findings = reading.findings
    val errors: Int = findings.count(_.tone == pyrocosm.Tone.Failure)
    val warnings: Int = findings.count(_.tone != pyrocosm.Tone.Failure)
    val count: Text = t"$errors errors and $warnings warnings"

    if !findings.nil then
      if !manner.terse then Err.println(t"")
      Fury.report(findings, manner, TerminalRenderer())
      if asked then Out.println(count) else Err.println(count)

    errors == 0

  // What any command which needs the build does when there is none to be had: the reason is
  // printed, and the status says which it was.
  def missing(directory: Text)(using Stdio): Tool.Missing.type =
    Fury.complain(FuryBolts(FuryBolts.core, 1), t"no build.tel at or above $directory")
    Tool.Missing

  // Each problem as Pyrocosm's diagnostic: the file and the position, the code, the message, the
  // lines of the build file around it highlighted as TEL with the place marked, and, after, the
  // keyword path it was found at; or, in a terse report, as one line.
  def failed(reading: Buildfile.Reading, manner: Manner)(using Stdio, Environment)
  :   Tool.Failed.type =

    Fury.report(reading.problems, manner, TerminalRenderer())
    Tool.Failed

  private def summarize(file: Path on Linux, build: Model.Build)(using Stdio): Unit =
    Out.println(t"${file.encode}: valid")

    build.command.each: (command: Model.Command) =>
      Out.println(t"  command ${command.name}")

    build.toolchain.each: (toolchain: Model.Toolchain) =>
      val tools: Text = toolchain.tool.map(_.name).join(t", ")
      Out.println(t"  toolchain ${toolchain.name}: $tools")

    build.project.each: (project: Model.Project) =>
      Out.println(t"  project ${project.id}")

      project.module.each: (module: Model.Module) =>
        val sources: Int = module.source.count(_ => true)
        val includes: Text = module.include.map(_.module).join(t", ")
        Out.println(t"    module ${module.name}: $sources source globs; includes $includes")
