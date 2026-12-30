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

import sortingAlgorithms.timsort
import pyrocosm.{Resources, Tool}

object Uninitialized extends Status(34, t"the directory was not made a project")

// `fury init <template>`: a new project, written into the directory the command is run in.
//
// A template is a few files which are a project as they stand: a build file, and a source
// which says hello. They are files of the repository, under `templates/<name>`, so each is
// what it will be in a user's directory, and the suite builds each as a user would. The build
// copies them into the jar, with an `index` which names each, a path to a line.
//
// The files are written as they are. Nothing in one is changed for whoever asks, so that what
// is written is exactly what was checked; a template whose files are made by a program, from
// what its user chooses, is to be a template which names that program, beside these.
//
// The directory must have nothing in it but what begins with a `.`, as `.git` does, unless
// `--force` says otherwise; and whatever is said, no file which is there is written over.
// Everything is looked at before anything is written.
object Initializing:
  type Outcome = Exit | Uninitialized.type

  object ui:
    val Force =
      Switch("force", false, List('f'), "write the files where the directory already has others")

  def force(using Cli, Interpreter): Boolean = Tool.flagPresent(ui.Force)

  val synopsis: Text = t"fury init [<template>] [--force]"

  // A template: its name, what it makes, and the command which builds it once it is written,
  // which may depend on the machine.
  case class Template(name: Text, description: Text, build: () => Text)

  private val module: Text = t"fury build hello/app"

  // An executable is for one platform, and a machine links for its own alone.
  private def native: Text =
    val platform: pyrocosm.Platform = pyrocosm.Platform.host

    val os: Optional[Text] = platform.os.let:
      case pyrocosm.Platform.Os.Macos   => t"darwin"
      case pyrocosm.Platform.Os.Linux   => t"linux"
      case pyrocosm.Platform.Os.Windows => Unset

    val arch: Optional[Text] = platform.arch.let:
      case pyrocosm.Platform.Arch.Arm64 => t"arm64"
      case pyrocosm.Platform.Arch.X64   => t"amd64"

    os.lay(module) { os => arch.lay(module) { arch => t"$module --artifact $os/$arch/hello" } }

  val templates: List[Template] =
    List
      ( Template(t"jar", t"a program which runs on the JVM, as a jar", () => module),
        Template(t"js", t"a JavaScript module, compiled by Scala.js", () => module),
        Template(t"native", t"a native executable, compiled by Scala Native", () => native),
        Template(t"android", t"an Android application, as a package", () => module) )

  private val root: Text = t"templates"

  // The files of a template, each by its path within the project.
  def files(template: Text): List[Text] =
    val prefix: Text = t"$template/"

    Resources.text(t"$root/index").lay(List[Text]()): index =>
      index.cut(t"\n").filter(_.starts(prefix)).map(_.skip(prefix.length))

  def suggest(argument: Argument)(using Cli): Unit =
    val names: List[Suggestion] = templates.map: template =>
      Suggestion(template.name, template.description, operand = true)

    summon[Cli].suggest(argument, names, t"", t"")

  // What is in a directory which a new project may not be written beside: everything whose
  // name does not begin with a `.`.
  def occupants(directory: Text): List[Text] =
    Disk.children(directory).map(Disk.name(_)).filter(!_.starts(t".")).order(_.s)

  private def refuse(variant: Int, message: Text)(using Stdio): Outcome =
    Fury.complain(FuryBolts(FuryBolts.core, 25, variant), message)
    Uninitialized

  // With no template named, the templates are listed.
  def list()(using Stdio): Outcome =
    Out.println(t"fury: a new project is made from a template, by `fury init <template>`:")

    templates.each: template =>
      Out.println(t"  ${template.name}: ${template.description}")

    Exit.Ok

  def run(directory: Text, template: Text, force: Boolean)(using Stdio): Outcome =
    templates.seek(_.name == template).lay(unknown(template)): found =>
      val paths: List[Text] = files(found.name)
      val present: List[Text] = occupants(directory)
      val taken: List[Text] = paths.filter { path => Disk.exists(t"$directory/$path") }

      val contents: List[(Text, Optional[Text])] =
        paths.map { path => (path, Resources.text(t"$root/${found.name}/$path")) }

      if paths.nil || contents.exists(_(1).absent)
      then refuse(4, t"the files of the template ${found.name} are not in this Fury")
      else if !present.nil && !force then
        val some: Text = shown(present)
        val forced: Text = t"`--force` writes the project there anyway"
        refuse(2, t"$directory is not empty: it has $some; $forced")
      else if !taken.nil
      then refuse(3, t"nothing was written, since these are there already: ${taken.join(t", ")}")
      else
        val unwritten: List[Text] = contents.bind: (path, text) =>
          if text.lay(false)(Disk.replace(t"$directory/$path", _)) then Nil else List(path)

        if !unwritten.nil
        then refuse(4, t"these could not be written: ${unwritten.join(t", ")}")
        else
          Out.println(t"fury: a new project, ${found.description}, in $directory:")
          paths.each { path => Out.println(t"  $path") }
          Out.println(t"fury: build it with `${found.build()}`")
          Exit.Ok

  private def unknown(template: Text)(using Stdio): Outcome =
    val names: Text = templates.map(_.name).join(t", ")
    refuse(1, t"there is no template $template; the templates are $names")

  // A few names, and how many more there are.
  private def shown(names: List[Text]): Text =
    val few: List[Text] = names.indexed.filter { (_, ordinal) => ordinal.n0 < 3 }.map(_(0))
    val more: Int = names.count(_ => true) - few.count(_ => true)
    if more > 0 then t"${few.join(t", ")} and $more more" else few.join(t", ")
