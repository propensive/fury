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

import pyrocosm.Resources
import sortingAlgorithms.timsort

// A template of `fury init`: a `template.tel`, and the Jiku store beside it.
//
// The store holds the template's files as documents, each at every point of its axes. An
// axis is something which may be chosen of the template, its root is what is chosen where
// nothing is said, and a point is one combination of what is chosen: so the files for a
// combination are derived, and no file is kept for each. `template.tel` says what the axes
// are for, as a `choice` of several values or a `switch` which is off or on, and declares the
// template's `variable`s besides.
//
// A variable is free text, and is no part of the store. Once the files are derived, a
// `{{name}}` in one of them, or in its path, is replaced by the value of the variable `name`;
// and `{{other}}` is left as it is written wherever `other` is no variable of the template.
// The text is gone over once, so nothing in a value is replaced in its turn. A value is
// accepted only if the whole of it matches the pattern its variable declares, which is an RE2
// regular expression, so that what it takes to decide is bounded by the value's length.
//
// A template is held to all of this when it is read, and is not used if it fails any of it:
// each failure is a variant of ↯/f.33.25 (`Refusal`), and none is an exception.
object Template:
  // Why a template cannot be used, or cannot be made into a project: the variant of
  // ↯/f.33.25 which says so, and the code of what was found beneath it, where there is one.
  case class Refusal(variant: Int, message: Text, cause: Optional[fulminate.Bolt] = Unset):
    def bolt: fulminate.Bolt =
      val code: fulminate.Bolt = FuryBolts(FuryBolts.core, 25, variant)
      cause.lay(code)(code.carrying(_))

  // The variants of ↯/f.33.25. The first four are as they were when a template was files
  // alone; a number is never given to another.
  object Refusal:
    final val unknown     = 1   // there is no such template
    final val occupied    = 2   // the directory is not empty
    final val present     = 3   // a file to be written is there already
    final val unwritten   = 4   // the template has no files, or one could not be written
    final val parameter   = 5   // an option which the template does not have
    final val value       = 6   // a value which a choice does not have
    final val unaccepted  = 7   // a value which a variable's pattern does not accept
    final val unvalued    = 8   // a variable which must be given, and has no value
    final val path        = 9   // a path which is not one within the project
    final val bundle      = 10  // a directory which has no templates
    final val document    = 11  // a `template.tel` which cannot be read
    final val store       = 12  // a store which cannot be read
    final val undeclared  = 13  // an axis which no choice or switch declares
    final val axis        = 14  // a choice or a switch which has no axis
    final val values      = 15  // a choice whose values are not its axis's
    final val switch      = 16  // a switch whose axis is not `off` and `on`
    final val name        = 17  // a parameter's name which may not be one
    final val duplicate   = 18  // two parameters of one name
    final val pattern     = 19  // a pattern which is not RE2
    final val default     = 20  // a default which its pattern does not accept
    final val work        = 21  // a point at which the store has work outstanding
    final val misnamed    = 22  // a template which is not named as its directory is

  // `template.tel` as it is written: each class a record of template.schema.tel, as the
  // classes of `Model` are records of the build schema.
  object Written:
    case class Value(name: Text, description: Optional[Text] = Unset)
    case class Choice(name: Text, description: Text, value: List[Value] = Nil)
    case class Switch(name: Text, description: Text)

    case class Variable
      ( name: Text, description: Text, pattern: Text, default: Optional[Text] = Unset )

    case class Spec
      ( name:        Text,
        description: Text,
        choice:      List[Choice]   = Nil,
        switch:      List[Switch]   = Nil,
        variable:    List[Variable] = Nil,
        build:       Optional[Text] = Unset )

    case class Document(template: Spec)

  // What may be said of a template: each is the option `--<name>` of `fury init <template>`.
  sealed trait Parameter:
    def name: Text
    def description: Text
    def flag: Text = t"--$name"

  // A choice's values are its axis's, in the order they are written, each with what is said of
  // it; `default` is the axis's root.
  case class Choice
    ( name: Text, description: Text, values: List[(Text, Optional[Text])], default: Text )
  extends Parameter

  // A switch's axis has two values: `off`, its root, and `on`, which `--<name>` chooses.
  case class Switch(name: Text, description: Text, off: Text, on: Text) extends Parameter

  case class Variable(name: Text, description: Text, pattern: Text, default: Optional[Text])
  extends Parameter

  // The files of a project, each by its path within it, with its text.
  case class Files(each: List[(Text, Text)])

  // The options of `fury init` itself, which no parameter may be named as.
  val reserved: List[Text] = List(t"force", t"from")

  // Whether the whole of a value matches a pattern, by Soundness's RE2 engine; or nothing,
  // where the pattern is not an RE2 regular expression: one with a backreference is not, nor
  // one which looks ahead or behind.
  def accepts(pattern: Text, value: Text): Optional[Boolean] =
    safely(Regex(pattern).re2).let(_.matches(value))

  // Whether a name is one a parameter may have: a letter, then letters, digits and hyphens.
  private def nameable(name: Text): Boolean = name match
    case r"[a-z][a-z0-9-]*" => true
    case _                  => false

  private[fury] def listed(names: List[Text]): Text = names.map { name => t"`$name`" }.join(t", ")

  // A text with each `{{name}}` which names a variable replaced by its value. It is gone over
  // once, from its start: a value is written as it is and is not looked into, and braces
  // which name no variable are text like any other.
  def substitute(text: Text, values: Map[Text, Text]): Text =
    val source: String = text.s
    val builder: java.lang.StringBuilder = java.lang.StringBuilder()

    def recur(from: Int): Unit =
      val open: Int = source.indexOf("{{", from)

      if open < 0 then builder.append(source.substring(from).nn) else
        val close: Int = source.indexOf("}}", open + 2)
        val value: Optional[Text] =
          if close < 0 then Unset else values.at(source.substring(open + 2, close).nn.tt)

        if value.absent then
          builder.append(source.substring(from, open + 1).nn)
          recur(open + 1)
        else
          builder.append(source.substring(from, open).nn)
          builder.append(value.or(t"").s)
          recur(close + 2)

    recur(0)
    builder.toString.nn.tt

  // Whether a path is one within the project: relative, with a name for each of its parts,
  // none of which is `.` or `..`, or begins with a `.`, as what a project's directory may
  // already have does (`Initializing.occupants`); and with no `\`, which is a separator to
  // some systems.
  def contained(path: Text): Boolean =
    !path.contains(t"\\") && !path.s.chars().nn.anyMatch(_ < 32) &&
      path.cut(t"/").all { part => part != t"" && !part.starts(t".") }

  // A store among Fury's resources: the paths of its files, which the build wrote into an
  // index, since a jar cannot be asked what is beneath a path.
  case class Packed(root: Text, paths: List[Text])

  object Packed:
    given perusable: (Packed is jiku.Perusable) = new jiku.Perusable:
      type Self = Packed

      def name(home: Packed): Text = home.root

      def entries(home: Packed, directory: Text)
      :   List[jiku.Perusable.Entry] raises jiku.Store.Error =

        val prefix: Text = t"$directory/"

        home.paths.filter(_.starts(prefix)).map(_.skip(prefix.length)).map: rest =>
          rest.cut(t"/") match
            case name :: Nil => jiku.Perusable.Entry(name, jiku.Perusable.Kind.File)
            case name :: _   => jiku.Perusable.Entry(name, jiku.Perusable.Kind.Directory)
            case _           => jiku.Perusable.Entry(rest, jiku.Perusable.Kind.Other)

        . distinct

      def data(home: Packed, file: Text): Optional[Data] raises jiku.Store.Error =
        Resources.data(t"${home.root}/$file")

  // Where templates are: a directory of them, each a directory of its template's name. Fury's
  // own are among its resources, under `templates`; another bundle is a directory which
  // `--from` names.
  enum Bundle:
    case Own
    case Folder(directory: Text)

    def label: Text = this match
      case Own               => t"Fury's own templates"
      case Folder(directory) => directory

    // The templates, by name, in the order of their names.
    def names: List[Text] = this match
      case Own =>
        val found: List[Text] = index.bind: path =>
          path.cut(t"/") match
            case name :: _ :: _ => List(name)
            case _              => Nil

        found.distinct.order(_.s)

      case Folder(directory) =>
        Disk.children(directory).filter { child => Disk.file(t"$child/$document") }
        . map(Disk.name(_)).order(_.s)

    def template(name: Text): Template | Refusal = this match
      case Own               => Bundle.own.at(name).or(absent(name))
      case Folder(directory) => read(name)

    private def absent(name: Text): Refusal =
      val known: List[Text] = names

      if known.nil then Refusal(Refusal.bundle, t"there are no templates in $label")
      else
        Refusal
          ( Refusal.unknown,
            t"there is no template $name; the templates are ${known.join(t", ")}" )

    private def read(name: Text): Template | Refusal =
      if !names.has(name) then absent(name) else this match
        case Own =>
          val prefix: Text = t"$name/"
          val paths: List[Text] = index.filter(_.starts(prefix)).map(_.skip(prefix.length))

          load(name, Resources.text(t"$root/$name/$document")):
            opened(name)(jiku.Store.open(Packed(t"$root/$name", paths)))

        case Folder(directory) =>
          import filesystemBackends.javaBaseFilesystem
          val home: Text = t"$directory/$name"

          load(name, Disk.text(t"$home/$document")):
            val nowhere: jiku.Store | Refusal =
              Refusal(Refusal.store, t"$home is not a directory a store can be in")

            Disk.path(home).lay(nowhere) { path => opened(name)(jiku.Store.open(path)) }

  object Bundle:
    // Fury's own templates are read once: they are the same for as long as it runs.
    private lazy val own: Map[Text, Template | Refusal] = Map.build: templates =>
      Own.names.each { name => templates(name) = Own.read(name) }

  private val root: Text = t"templates"
  private val document: Text = t"template.tel"
  private def index: List[Text] =
    Resources.text(t"$root/index").lay(List[Text]())(_.cut(t"\n").filter(_ != t""))

  private def opened(name: Text)(store: Tactic[jiku.Store.Error] ?=> jiku.Store)
  :   jiku.Store | Refusal =

    recover:
      case error: jiku.Store.Error =>
        Refusal
          ( Refusal.store,
            t"the store of the template $name cannot be read: ${jiku.Jiku.prose(error)}",
            error.bolt )

    . protect[jiku.Store | Refusal](store)

  // What `template.tel` says, where it can be read and is what its schema allows.
  private def written(name: Text, source: Text): Written.Spec | Refusal =
    def unread(detail: Text, cause: Optional[fulminate.Bolt]): Refusal =
      Refusal
        ( Refusal.document, t"the $document of the template $name cannot be read: $detail",
          cause )

    recover:
      case error: Tel.Error   => unread(error.message.text, error.bolt)
      case error: SchemaError => unread(error.message.text, error.bolt)

    . protect[Written.Spec | Refusal]:
        val tel: Tel = source.read[Tel]

        Buildfile.invalidities(tel, Schemas.template) match
          case (_, error) :: _ =>
            unread(error.message.text, error.bolt)

          case _ =>
            var spec: Optional[Written.Spec] = Unset

            Buildfile.violations { spec = tel.as[Written.Document].template } match
              case (_, error) :: _ => unread(error.message.text, error.bolt)
              case _               => spec.or(unread(t"it says nothing", Unset))

  // A template, from what its `template.tel` says and the store beside it, if they agree.
  // The store is not opened unless the file can be read.
  def load(name: Text, source: Optional[Text])(store: => jiku.Store | Refusal): Template | Refusal =
    val absent: Template | Refusal =
      Refusal(Refusal.document, t"the template $name has no $document")

    source.lay(absent):
      source =>
        written(name, source) match
          case refusal: Refusal   => refusal
          case spec: Written.Spec =>
            if spec.name != name then
              Refusal
                ( Refusal.misnamed,
                  t"the template in the directory $name says that it is ${spec.name}: a template " +
                    t"is named as its directory is" )
            else store match
              case refusal: Refusal  => refusal
              case store: jiku.Store => checked(spec, store)

  private def checked(spec: Written.Spec, store: jiku.Store): Template | Refusal =
    val name: Text = spec.name
    val axes: List[Text] = spec.choice.map(_.name) + spec.switch.map(_.name)
    val names: List[Text] = axes + spec.variable.map(_.name)
    def axis(name: Text): Optional[jiku.Axis] = store.axes.seek(_.name == name)
    def of(axis: jiku.Axis): List[Text] = axis.values.map(_.name)

    val unnameable: Optional[Text] = names.seek { name => !nameable(name) || reserved.has(name) }
    val twice: Optional[Text] = names.seek { name => names.count(_ == name) > 1 }
    val undeclared: Optional[jiku.Axis] = store.axes.seek { axis => !axes.has(axis.name) }
    val baseless: Optional[Text] = axes.seek(axis(_).absent)

    // A choice's values are those of its axis, each once.
    val unequal: Optional[Written.Choice] = spec.choice.seek: choice =>
      val values: List[Text] = choice.value.map(_.name)

      axis(choice.name).lay(false): axis =>
        values.distinct.count(_ => true) != values.count(_ => true) ||
          values.order(_.s) != of(axis).order(_.s)

    // The values of a switch's axis. No two axes of a store may have a value of one name, so
    // a template which has more than one switch names the values of each after it.
    def switched(switch: Written.Switch): Optional[(Text, Text)] = axis(switch.name).let: axis =>
      List((t"off", t"on"), (t"${switch.name}-off", t"${switch.name}-on")).seek: (off, on) =>
        axis.root == off && of(axis).order(_.s) == List(off, on).order(_.s)

    val unswitched: Optional[Written.Switch] =
      spec.switch.seek { switch => axis(switch.name).present && switched(switch).absent }

    val irregular: Optional[Written.Variable] =
      spec.variable.seek { variable => accepts(variable.pattern, t"").absent }

    val unfit: Optional[Written.Variable] = spec.variable.seek: variable =>
      variable.default.lay(false) { default => !accepts(variable.pattern, default).or(true) }

    def refuse(variant: Int, message: Text): Template | Refusal =
      Refusal(variant, t"the template $name cannot be used: $message")

    unnameable.let: parameter =>
      if reserved.has(parameter)
      then refuse(Refusal.name, t"its parameter $parameter is an option of `fury init` itself")
      else
        refuse
          ( Refusal.name,
            t"`$parameter` is no name for a parameter, which is a lowercase letter and then " +
              t"lowercase letters, digits and hyphens" )

    . or:
        twice.let: parameter =>
          refuse(Refusal.duplicate, t"it has more than one parameter $parameter")

    . or:
        undeclared.let: axis =>
          refuse
            ( Refusal.undeclared,
              t"its store has the axis ${axis.name}, which neither a choice nor a switch declares" )

    . or:
        baseless.let: parameter =>
          val found: Text = if store.axes.nil then t"none" else store.axes.map(_.name).join(t", ")
          refuse(Refusal.axis, t"its store has no axis $parameter; its axes are: $found")

    . or:
        unequal.let: choice =>
          val stored: Text = axis(choice.name).lay(t"")(of(_).join(t", "))

          refuse
            ( Refusal.values,
              t"the values of its choice ${choice.name} are " +
                t"${choice.value.map(_.name).join(t", ")}, and those of the axis are $stored" )

    . or:
        unswitched.let: switch =>
          val stored: Text = axis(switch.name).lay(t"")(of(_).join(t", "))

          refuse
            ( Refusal.switch,
              t"the axis of its switch ${switch.name} has the values $stored, and not `off`, as " +
                t"its root, and `on`; or `${switch.name}-off` and `${switch.name}-on`" )

    . or:
        irregular.let: variable =>
          refuse
            ( Refusal.pattern,
              t"the pattern of its variable ${variable.name}, `${variable.pattern}`, is not an " +
                t"RE2 regular expression" )

    . or:
        unfit.let: variable =>
          refuse
            ( Refusal.default,
              t"the default of its variable ${variable.name}, `${variable.default.or(t"")}`, is " +
                t"not accepted by its pattern, `${variable.pattern}`" )

    . or:
        val choices: List[Parameter] = spec.choice.map: choice =>
          Choice
            ( choice.name, choice.description,
              choice.value.map { value => (value.name, value.description) },
              axis(choice.name).lay(t"")(_.root) )

        val switches: List[Parameter] = spec.switch.bind: switch =>
          switched(switch).lay(List[Parameter]()): (off, on) =>
            List(Switch(switch.name, switch.description, off, on))

        val variables: List[Parameter] = spec.variable.map: variable =>
          Variable(variable.name, variable.description, variable.pattern, variable.default)

        Template(name, spec.description, choices + switches + variables, spec.build, store)

// A template as it is used: what it is named, what it makes, what may be said of it, the
// command which builds what it makes, and the store its files are derived from.
case class Template
  ( name:        Text,
    description: Text,
    parameters:  List[Template.Parameter],
    build:       Optional[Text],
    store:       jiku.Store ):

  import Template.{Choice, Files, Parameter, Refusal, Switch, Variable}
  import Template.{contained, listed, substitute}

  def choices: List[Choice] = parameters.bind:
    case choice: Choice => List(choice)
    case _              => Nil

  def switches: List[Switch] = parameters.bind:
    case switch: Switch => List(switch)
    case _              => Nil

  def variables: List[Variable] = parameters.bind:
    case variable: Variable => List(variable)
    case _                  => Nil

  def parameter(name: Text): Optional[Parameter] = parameters.seek(_.name == name)

  // Every combination of what may be chosen, each as the value of every axis by its name.
  def points: List[Map[Text, Text]] =
    safely(store.points).or(Nil).map: point =>
      Map.build: values =>
        store.axes.each { axis => values(axis.name) = point(axis) }

  // The point at which each axis has the value chosen for it, and its root where none is.
  private def point(chosen: Map[Text, Text]): jiku.Point =
    store.axes.fold(store.space.root): (point: jiku.Point, axis: jiku.Axis) =>
      chosen.at(axis.name).lay(point): value =>
        if axis.has(value) then point.move(axis, value) else point

  private def described(chosen: Map[Text, Text]): Text =
    if store.axes.nil then t"as it is" else
      val values: List[Text] = store.axes.map: axis =>
        t"${axis.name}=${chosen.at(axis.name).or(axis.root)}"

      t"at ${values.join(t", ")}"

  // The files of the project which is made where `chosen` has a value for each axis which
  // is not at its root, and `values` one for every variable: each by its path, with its
  // text. The store must have nothing left to do there, since a file which it derives from
  // a change that no longer fits is not one anybody wrote; and each path, once its variables
  // have their values, must be one within the project.
  def derive(chosen: Map[Text, Text], values: Map[Text, Text]): Files | Refusal =
    val point: jiku.Point = this.point(chosen)
    val where: Text = described(chosen)

    def underived(error: jiku.Store.Error): Files | Refusal =
      Refusal
        ( Refusal.work,
          t"the template $name cannot be derived $where: ${jiku.Jiku.prose(error)}",
          error.bolt )

    val derived: Files | Refusal =
      recover:
        case error: jiku.Store.Error => underived(error)

      . protect[Files | Refusal]:
          val work: jiku.Survey.Sum = store.work(point)

          if work.wanting then
            val stale: Text = t"${work.stale} stale, ${work.faults} in conflict or with no place"

            Refusal
              ( Refusal.work,
                t"the store of the template $name has work outstanding $where: $stale; " +
                  t"`jiku status` says what it is" )
          else
            val files: List[(Text, Text)] = store.documents.bind: document =>
              store.content(document, point).lay(List[(Text, Text)]()): lines =>
                List((document, jiku.Store.text(lines)))

            Files(files)

    derived match
      case refusal: Refusal =>
        refusal

      case files: Files =>
        val written: List[(Text, Text)] = files.each.map: (path, text) =>
          (substitute(path, values), substitute(text, values))

        val paths: List[Text] = written.map(_(0))
        val outside: List[Text] = paths.filter(!contained(_))
        val twice: List[Text] = paths.filter { path => paths.count(_ == path) > 1 }.distinct

        if !outside.nil then
          Refusal
            ( Refusal.path,
              t"the template $name would write ${listed(outside)}, which is no path within " +
                t"the project: a path has a name for each part, and none is `..` or begins " +
                t"with a `.`" )
        else if !twice.nil then
          Refusal(Refusal.path, t"the template $name would write ${listed(twice)} more than once")
        else Files(written)
