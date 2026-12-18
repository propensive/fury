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

import pyrocosm.TerminalRenderer
import pyrocosm.standardRendering.given

object CheckFailed extends Status(1, t"the build file has errors")
object NoBuildFile extends Status(3, t"no build.tel was found at or above the working directory")

// `fury check` (fury.md §15, step 1): find the build file, read it (`Buildfile`), print what it
// declares, and then what the lint finds in it (`Lint`), each finding with the lines of the
// file it is about. Nothing is resolved and nothing is built.
//
// A build file which cannot be found is ↯/f.33.1; the others are the errors of what reads and
// checks it, each reported with its own code.
object Check:
  type Outcome = Exit | NoBuildFile.type | CheckFailed.type

  def run(directory: Text, width: Int)(using Stdio, Environment): Outcome =
    Buildfile.in(directory).lay[Outcome](missing(directory)): reading =>
      reading.build.lay[Outcome](failed(reading, width)): build =>
        summarize(reading.file, build)
        if report(reading, width) then Exit.Ok else CheckFailed

  // The lint's findings, shown, with how many there are: `false` when any is an error.
  def report(reading: Buildfile.Reading, width: Int)(using Stdio, Environment): Boolean =
    val findings = reading.findings
    val errors: Int = findings.count(_.tone == pyrocosm.Tone.Failure)
    val warnings: Int = findings.count(_.tone != pyrocosm.Tone.Failure)

    if !findings.nil then
      Out.println(t"")
      TerminalRenderer().printOut(findings, width)
      Out.println(t"$errors errors and $warnings warnings")

    errors == 0

  // What any command which needs the build does when there is none to be had: the reason is
  // printed, and the status says which it was.
  def missing(directory: Text)(using Stdio): NoBuildFile.type =
    val label: Text = FuryBolts(FuryBolts.core, 1).label
    Out.println(t"fury: $label no build.tel at or above $directory")
    NoBuildFile

  // Each problem as Pyrocosm's diagnostic: the file and the position, the code, the message, the
  // lines of the build file around it highlighted as TEL with the place marked, and, after, the
  // keyword path it was found at.
  def failed(reading: Buildfile.Reading, width: Int)(using Stdio, Environment): CheckFailed.type =
    TerminalRenderer().printOut(reading.problems, width)
    CheckFailed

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
