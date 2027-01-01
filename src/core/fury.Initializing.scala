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
import pyrocosm.Tool

object Uninitialized extends Status(34, t"the directory was not made a project")

// `fury init <template>`: a new project, written into the directory the command is run in.
//
// A template is a `template.tel` and a Jiku store (`Template`), in a directory of its name;
// and a bundle is a directory of templates. Fury's own bundle is `templates` in the
// repository, which the build copies into the jar; `--from <directory>` names another, from
// the directory the command is run in.
//
// What a template's `template.tel` declares are options of the command, after the template's
// name: `--<choice> <value>` and `--<switch>` say which of the store's files are wanted, and
// `--<variable> <value>` is text which is written into them. So the options are not known
// until the template is, and the words are gone over here (`said`) and not by a `Flag` for
// each. Whatever is wrong with them is said with what would be right: the options a template
// has, the values a choice has, the pattern a variable's value must match.
//
// The directory must have nothing in it but what begins with a `.`, as `.git` does, unless
// `--force` says otherwise; and whatever is said, no file which is there is written over.
// Everything is looked at before anything is written.
object Initializing:
  type Outcome = Exit | Uninitialized.type | Tool.UsageError.type

  object ui:
    val Force =
      Switch("force", false, List('f'), "write the files where the directory already has others")

    val From =
      Flag[Text]("from", false, Nil, "a directory of templates, to use in place of Fury's own")

  val synopsis: Text =
    t"fury init [--from <directory>] [<template> [--<parameter> [<value>]]...] [--force]"

  private val force: List[Text] = List(t"--force", t"-f")
  private val from: Text = t"--from"

  // A word of the command line, or two of them: an option, with its value where it has one,
  // or a word which is neither.
  enum Said:
    case Operand(text: Text)
    case Option(flag: Text, value: Optional[Text])

  // The words as options and operands, where `valued` are the options which take a value: one
  // has it after an `=`, or as the next word, unless that is an option itself. Every word
  // after a `--` is an operand, and a word which is empty is one a command line being
  // completed has not yet got.
  def said(words: List[Text], valued: List[Text]): List[Said] =
    def plain(word: Text): Boolean = !word.starts(t"-") || word == t"-"

    // An option which takes a value has the next word, where that is not an option.
    def awaited(flag: Text, more: List[Text], done: List[Said]): List[Said] = more match
      case value :: rest if valued.has(flag) && value != t"" && plain(value) =>
        recur(rest, Said.Option(flag, value) :: done)

      case _ =>
        recur(more, Said.Option(flag, Unset) :: done)

    def recur(todo: List[Text], done: List[Said]): List[Said] = todo match
      case word :: more =>
        val equals: Int = word.s.indexOf('=')

        if word == t"--" then
          more.filter(_ != t"").fold(done) { (done, word) => Said.Operand(word) :: done }.reverse
        else if word == t"" then recur(more, done)
        else if plain(word) then recur(more, Said.Operand(word) :: done)
        else if !word.starts(t"--") then
          if word.length > 2 then recur(more, Said.Option(word.keep(2), word.skip(2)) :: done)
          else awaited(word, more, done)
        else if equals >= 0
        then recur(more, Said.Option(word.keep(equals), word.skip(equals + 1)) :: done)
        else awaited(word, more, done)

      case _ =>
        done.reverse

    recur(words, Nil)

  private def operands(said: List[Said]): List[Text] = said.bind:
    case Said.Operand(text) => List(text)
    case _                  => Nil

  private def options(said: List[Said]): List[Said.Option] = said.bind:
    case option: Said.Option => List(option)
    case _                   => Nil

  // The bundle the words name, with `--from`, or Fury's own: or nothing, where `--from` is
  // written twice, or without a directory. A directory is from the one the command is run in.
  private def bundle(directory: Text, said: List[Said]): Optional[Template.Bundle] =
    options(said).filter(_.flag == from) match
      case Nil           => Template.Bundle.Own
      case option :: Nil => option.value.let: value =>
        Template.Bundle.Folder(Tool.absolute(directory, value).encode)
      case _             => Unset

  // The options a template's parameters are, which take a value.
  private def valued(template: Template): List[Text] =
    (template.choices.map(_.flag): List[Text]) + template.variables.map(_.flag)

  // How a parameter is written, and what is said of it.
  private def usage(parameter: Template.Parameter): Text = parameter match
    case _: Template.Switch => parameter.flag
    case _                  => t"${parameter.flag} <value>"

  private def described(parameter: Template.Parameter): Text = parameter match
    case choice: Template.Choice =>
      val values: List[Text] = choice.values.map: (value, _) =>
        if value == choice.default then t"$value (the default)" else value

      t"${choice.description}: ${values.join(t", ")}"

    case switch: Template.Switch =>
      switch.description

    case variable: Template.Variable =>
      val default: Text =
        variable.default.lay(t"it must be given") { default => t"by default, $default" }

      t"${variable.description}, which matches `${variable.pattern}`; $default"

  // What a template's options are, for whoever wrote one it does not have.
  private def taken(template: Template): Text =
    if template.parameters.nil then t"it has no options of its own"
    else t"its options are ${template.parameters.map(usage(_)).join(t", ")}"

  // What is in a directory which a new project may not be written beside: everything whose
  // name does not begin with a `.`.
  def occupants(directory: Text): List[Text] =
    Disk.children(directory).map(Disk.name(_)).filter(!_.starts(t".")).order(_.s)

  private def refuse(refusal: Template.Refusal)(using Stdio): Outcome =
    Fury.complain(refusal.bolt, refusal.message)
    Uninitialized

  private def refuse(variant: Int, message: Text)(using Stdio): Outcome =
    refuse(Template.Refusal(variant, message))

  // What some words ask of `fury init`: a project, whose files are all that is left to write;
  // the templates; or nothing, since the words are not a command line (`Misuse`, with the
  // options which are nobody's), or are one which cannot be done (`Refused`).
  enum Asked:
    case Misuse(strays: List[Text])
    case Refused(refusal: Template.Refusal)
    case Listing(bundle: Template.Bundle)

    case Project
      ( template: Template, files: List[(Text, Text)], force: Boolean, build: Optional[Text] )

  // What `fury init` is asked by some words, in a directory. `more` are options which are
  // not its own and are taken all the same, each with a value: the settings of the daemon's
  // services, as they are written.
  def asked(directory: Text, words: List[Text], more: List[Text] = Nil): Asked =
    val first: List[Said] = said(words, from :: more)

    bundle(directory, first).lay(Asked.Misuse(Nil): Asked): bundle =>
      operands(first) match
        case name :: _ =>
          bundle.template(name) match
            case refusal: Template.Refusal => Asked.Refused(refusal)
            case template: Template        =>
              chosen(template, said(words, (from :: more) + valued(template)), more)

        case _ =>
          val strays: List[Text] = options(first).map(_.flag).filter: flag =>
            flag != from && !force.has(flag) && !more.has(flag)

          if !strays.nil then Asked.Misuse(strays.distinct) else Asked.Listing(bundle)

  def run(directory: Text, words: List[Text], more: List[Text] = Nil)(using Stdio): Outcome =
    asked(directory, words, more) match
      case Asked.Misuse(strays)   => Fury.misuse(synopsis, strays)
      case Asked.Refused(refusal) => refuse(refusal)
      case Asked.Listing(bundle)  => list(bundle)

      case Asked.Project(template, files, force, build) =>
        write(directory, template, files, force, build)

  // The templates of a bundle, a line for each and for each thing which may be said of it;
  // and why each which cannot be used cannot.
  def listing(bundle: Template.Bundle): (List[Text], List[Template.Refusal]) =
    val refusals: List[Template.Refusal] = bundle.names.bind: name =>
      bundle.template(name) match
        case refusal: Template.Refusal => List(refusal)
        case _                         => Nil

    val lines: List[Text] = bundle.names.bind: name =>
      bundle.template(name) match
        case template: Template =>
          t"  ${template.name}: ${template.description}" ::
            template.parameters.map: parameter =>
              t"    ${usage(parameter)}: ${described(parameter)}"

        case _ =>
          Nil

    (lines, refusals)

  // With no template named, the templates are listed, each with what may be said of it. One
  // which cannot be used is said to be so, with why.
  def list(bundle: Template.Bundle)(using Stdio): Outcome =
    val (lines, refusals) = listing(bundle)

    if bundle.names.nil
    then refuse(Template.Refusal.bundle, t"there are no templates in ${bundle.label}")
    else
      Out.println(t"fury: a new project is made from a template, by `fury init <template>`:")
      lines.each(Out.println(_))
      refusals.each { refusal => Fury.complain(refusal.bolt, refusal.message) }
      Exit.Ok

  // A project from a template, as the words after its name choose it.
  private def chosen(template: Template, said: List[Said], more: List[Text]): Asked =
    val name: Text = template.name

    val stated: List[Said.Option] =
      options(said).filter { option => option.flag != from && !more.has(option.flag) }

    val forced: List[Said.Option] = stated.filter { option => force.has(option.flag) }
    val own: List[Said.Option] = stated.filter { option => !force.has(option.flag) }
    val flags: List[Text] = own.map(_.flag)

    def option(parameter: Template.Parameter): Optional[Said.Option] =
      own.seek(_.flag == parameter.flag)

    val unknown: List[Template.Refusal] =
      flags.filter { flag => !template.parameters.exists(_.flag == flag) }.distinct.map: flag =>
        Template.Refusal
          ( Template.Refusal.parameter,
            t"the template $name has no option $flag; ${taken(template)}" )

    val unchosen: List[Template.Refusal] = template.choices.bind: choice =>
      val values: List[Text] = choice.values.map(_(0))

      option(choice).lay(List[Template.Refusal]()): option =>
        if option.value.lay(false)(values.has(_)) then Nil else
          val lack: Text =
            option.value.lay(t"is given no value") { value => t"has no value $value" }

          List:
            Template.Refusal
              ( Template.Refusal.value,
                t"${choice.flag} $lack; it is one of ${values.join(t", ")}, and " +
                  t"${choice.default} where it is not given" )

    val unswitched: List[Template.Refusal] = template.switches.bind: switch =>
      option(switch).let(_.value).lay(List[Template.Refusal]()): value =>
        List:
          Template.Refusal
            ( Template.Refusal.value,
              t"${switch.flag} takes no value, and is given $value: it is so where it is written" )

    // The value of each variable: what it is given, or its default.
    val values: List[(Template.Variable, Optional[Text])] = template.variables.map: variable =>
      (variable, option(variable).lay(variable.default)(_.value))

    val unvalued: List[Template.Refusal] = values.bind: (variable, value) =>
      if value.present then Nil else
        val wanted: Text =
          if option(variable).present then t"${variable.flag} is given no value"
          else t"the template $name needs ${variable.flag} <value>"

        List:
          Template.Refusal
            ( Template.Refusal.unvalued,
              t"$wanted: ${variable.description}, which matches `${variable.pattern}`" )

    val unaccepted: List[Template.Refusal] = values.bind: (variable, value) =>
      value.lay(List[Template.Refusal]()): value =>
        if Template.accepts(variable.pattern, value).or(false) then Nil else
          List:
            Template.Refusal
              ( Template.Refusal.unaccepted,
                t"${variable.flag} does not accept `$value`: the whole of it must match " +
                  t"`${variable.pattern}`" )

    val problems: List[Template.Refusal] = unknown + unchosen + unswitched + unvalued + unaccepted

    // An option which is nobody's is said to be so before anything else is made of the
    // words, since a word after it may have been meant as its value.
    val misused: Boolean =
      unknown.nil &&
        ( operands(said) != List(name) || forced.exists(_.value.present) ||
            flags.distinct.count(_ => true) != flags.count(_ => true) )

    if misused then Asked.Misuse(Nil) else problems match
      case problem :: _ =>
        Asked.Refused(problem)

      case _ =>
        val point: Map[Text, Text] = Map.build: point =>
          template.choices.each: choice =>
            option(choice).let(_.value).let(point(choice.name) = _)

          template.switches.each: switch =>
            option(switch).let { _ => point(switch.name) = switch.on }

        val texts: Map[Text, Text] = Map.build: texts =>
          values.each { (variable, value) => value.let(texts(variable.name) = _) }

        template.derive(point, texts) match
          case refusal: Template.Refusal => Asked.Refused(refusal)
          case files: Template.Files     =>
            val build: Optional[Text] = template.build.let(Template.substitute(_, texts))
            Asked.Project(template, files.each, !forced.nil, build)

  // The files are written, if every one of them can be: none is, where the directory has
  // something in it and is not forced, or has one of them already.
  private def write
    ( directory: Text,
      template:  Template,
      files:     List[(Text, Text)],
      force:     Boolean,
      build:     Optional[Text] )
    ( using Stdio )
  :   Outcome =

    val paths: List[Text] = files.map(_(0))
    val present: List[Text] = occupants(directory)
    val taken: List[Text] = paths.filter { path => Disk.exists(t"$directory/$path") }

    if paths.nil
    then refuse(Template.Refusal.unwritten, t"the template ${template.name} has no files")
    else if !present.nil && !force then
      val some: Text = shown(present)
      val forced: Text = t"`--force` writes the project there anyway"
      refuse(Template.Refusal.occupied, t"$directory is not empty: it has $some; $forced")
    else if !taken.nil then
      refuse
        ( Template.Refusal.present,
          t"nothing was written, since these are there already: ${taken.join(t", ")}" )
    else
      val unwritten: List[Text] = files.bind: (path, text) =>
        if Disk.replace(t"$directory/$path", text) then Nil else List(path)

      if !unwritten.nil then
        refuse(Template.Refusal.unwritten, t"these could not be written: ${unwritten.join(t", ")}")
      else
        Out.println(t"fury: a new project, ${template.description}, in $directory:")
        paths.each { path => Out.println(t"  $path") }
        build.let { build => Out.println(t"fury: build it with `$build`") }
        Exit.Ok

  // A few names, and how many more there are.
  private def shown(names: List[Text]): Text =
    val few: List[Text] = names.indexed.filter { (_, ordinal) => ordinal.n0 < 3 }.map(_(0))
    val more: Int = names.count(_ => true) - few.count(_ => true)
    if more > 0 then t"${few.join(t", ")} and $more more" else few.join(t", ")

  // What a command line is offered as it is completed: the templates, for the word which
  // names one; then that template's options, but for those it has been given; and for the
  // value of a choice, after it or after its `=`, the values it has. The bundle is the one
  // `--from` names, where it is there to be read.
  def suggest(arguments: List[Argument], directory: Text, more: List[Text] = Nil)(using Cli): Unit =
    val words: List[Text] = arguments.map { (argument: Argument) => argument() }
    val first: List[Said] = said(words, from :: more)
    val bundle: Template.Bundle = this.bundle(directory, first).or(Template.Bundle.Own)
    val names: List[Text] = bundle.names

    val template: Optional[Template] = operands(first) match
      case name :: _ if names.has(name) =>
        bundle.template(name) match
          case template: Template => template
          case _                  => Unset

      case _ =>
        Unset

    def key(word: Text): Text =
      val equals: Int = word.s.indexOf('=')
      if equals < 0 then word else word.keep(equals)

    val written: List[Text] = words.map(key(_))

    val templates: List[Suggestion] = names.map: name =>
      val description: Optional[Text] = bundle.template(name) match
        case template: Template => template.description
        case _                  => Unset

      Suggestion(name, description, operand = true)

    def offered(word: Text): List[Suggestion] = template.lay(List[Suggestion]()): template =>
      template.parameters.bind: parameter =>
        if parameter.flag != word && written.has(parameter.flag) then Nil
        else List(Suggestion(parameter.flag, parameter.description))

    def values(flag: Text): List[Suggestion] =
      template.let(_.choices.seek(_.flag == flag)).lay(List[Suggestion]()): choice =>
        choice.values.map: (value, description) =>
          val default: Optional[Text] = if value == choice.default then t"the default" else Unset
          Suggestion(value, description.or(default), operand = true)

    val takers: List[Text] = (from :: more) + template.lay(List[Text]())(valued(_))

    // `awaited` is the option whose value the next word is, where there is one; and `named`
    // is whether the template's name has been met.
    def recur(arguments: List[Argument], awaited: Optional[Text], named: Boolean): Unit =
      arguments match
        case argument :: rest =>
          val word: Text = argument()
          val flag: Text = key(word)

          if word.starts(t"-") && word != t"-" then
            if flag != word then
              summon[Cli].suggest(argument, values(flag), t"", t"")
              recur(rest, Unset, named)
            else
              summon[Cli].suggest(argument, offered(word), t"", t"")
              recur(rest, if takers.has(flag) then flag else Unset, named)
          else
            if awaited.present then
              summon[Cli].suggest(argument, values(awaited.or(t"")), t"", t"")
              recur(rest, Unset, named)
            else
              if named then summon[Cli].suggest(argument, offered(word), t"", t"")
              else summon[Cli].suggest(argument, templates, t"", t"")

              recur(rest, Unset, named || word != t"")

        case _ =>
          ()

    recur(arguments, Unset, false)
