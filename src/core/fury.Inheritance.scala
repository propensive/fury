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

// Toolchains are a flat set, each with a name, and one may extend others (`extend`). What a
// toolchain has is what those it extends have, and then what it says itself; a project or a
// module which uses several (`use test checked`) has what one which extended them all, and
// said nothing itself, would have.
//
// A toolchain's `tool` blocks are deltas, as they always were, so what several toolchains come
// to is still a list of deltas, each heard after those before it. The order is the lineage:
// every toolchain which is used or extended, once, and after every one it extends. A toolchain
// therefore has the last word over what it extends, however many ways it is reached.
//
// The order says nothing between two toolchains neither of which extends the other, and nor
// may the build file leave it to the order: where two such toolchains say different things of
// one flag, setting or constituent, and nothing which extends them both says which it is to
// be, that is a conflict, which the lint refuses.
object Inheritance:
  // Each toolchain by its name: the first, where a name is declared twice.
  def declared(build: Model.Build): Map[Text, Model.Toolchain] =
    Map.build: declared =>
      build.toolchain.each: toolchain =>
        if !declared.defines(toolchain.name) then declared(toolchain.name) = toolchain

  // The toolchains of some names and all they extend, each once, and each after every one it
  // extends. A name which is not declared is passed over, and so is one which is reached again
  // from itself: both are the lint's to find.
  def lineage(declared: Map[Text, Model.Toolchain], names: List[Text]): List[Model.Toolchain] =
    List.build: lineage =>
      val begun: Set[Text] = Set.build: begun =>
        def visit(name: Text): Unit =
          if !begun.has(name) then
            begun.add(name)

            declared.at(name).let: toolchain =>
              toolchain.extended.each(visit(_))
              lineage.add(toolchain)

        names.each(visit(_))

  // The `tool` blocks of some toolchains and all they extend, in the order they are heard.
  def deltas(declared: Map[Text, Model.Toolchain], names: List[Text]): List[Model.Tool] =
    lineage(declared, names).bind(_.tool)

  // The names from which a toolchain is reached again by what it extends, if it is.
  def circle(declared: Map[Text, Model.Toolchain], name: Text): Optional[List[Text]] =
    var found: Optional[List[Text]] = Unset

    Set.build[Text]: seen =>
      def search(current: Text, path: List[Text]): Unit =
        declared.at(current).let: toolchain =>
          toolchain.extended.each: next =>
            if found.absent then
              if next == name then found = (next :: current :: path).reverse
              else if !seen.has(next) then
                seen.add(next)
                search(next, current :: path)

      search(name, Nil)

    found

  // One thing a tool may be told, which toolchains may tell it differently: a flag, a setting
  // of one value, one value of a setting which takes several, a constituent of an edge, or
  // where the tool is from.
  case class Subject(tool: Text, description: Text) derives Discernible

  // What two toolchains, neither of which extends the other, say differently of one subject.
  case class Conflict(subject: Subject, first: Text, former: Text, second: Text, latter: Text):
    def message: Text =
      t"tool ${subject.tool}: ${subject.description} is $former in $first and $latter in $second"

  private val set: Text = t"set"
  private val unset: Text = t"unset"

  private def repeats(tool: Text, edge: Optional[Text], key: Text): Boolean =
    Builtins.tools.at(tool).lay(false): descriptor =>
      val own: Optional[Builtins.Setting] =
        edge.let(descriptor.edges.at(_)).let(_.settings.at(key))

      own.or(descriptor.settings.at(key)).lay(false)(_.repeats)

  private def setting(tool: Text, key: Text): Boolean =
    Builtins.tools.at(tool).lay(false)(_.settings.defines(key))

  private def constituent(component: Model.Component): Text =
    val parts: List[Text] =
      component.selector.lay(List[Text]())(List(_)) +
        component.module.lay(List[Text]()) { module => List(t"module $module") } +
        component.set.map { setting => t"${setting.key} ${setting.value}" }

    if parts.nil then t"given" else t"given as ${parts.join(t", ")}"

  // What some `tool` blocks say, each subject with the last thing said of it. `values` has
  // every value a setting which takes several is given anywhere, since an `unset` of the
  // setting alone is of each of them.
  private def statements(tools: List[Model.Tool], values: Map[(Text, Text), List[Text]])
  :   Map[Subject, Text] =

    Map.build: said =>
      tools.each: tool =>
        val name = tool.name

        tool.module.let: module =>
          said(Subject(name, t"its release")) =
            tool.selector.lay(module) { selector => t"$module $selector" }

        tool.version.let { version => said(Subject(name, t"its version")) = version }

        tool.unset.each: assignment =>
          val key = assignment.key
          val several: Boolean = repeats(name, Unset, key)

          if assignment.value.absent then
            if several then
              values.at((name, key)).or(Nil).each: value =>
                said(Subject(name, t"$key $value")) = unset
            else if setting(name, key) then said(Subject(name, t"setting $key")) = unset
            else said(Subject(name, t"flag $key")) = unset

          assignment.value.let: value =>
            if several then said(Subject(name, t"$key $value")) = unset
            else said(Subject(name, t"setting $key")) = unset

        tool.set.each: assignment =>
          val key = assignment.key
          if assignment.value.absent then said(Subject(name, t"flag $key")) = set

          assignment.value.let: value =>
            if repeats(name, Unset, key) then said(Subject(name, t"$key $value")) = set
            else said(Subject(name, t"setting $key")) = value

        tool.edge.each: edge =>
          edge.set.each: setting =>
            val key = setting.key

            if repeats(name, edge.name, key)
            then said(Subject(name, t"edge ${edge.name}: $key ${setting.value}")) = set
            else said(Subject(name, t"edge ${edge.name}: setting $key")) = setting.value

          edge.component.each: component =>
            said(Subject(name, t"edge ${edge.name}: component ${component.name}")) =
              constituent(component)

  // Every toolchain a toolchain extends, however far.
  private def ancestry(declared: Map[Text, Model.Toolchain], name: Text): Set[Text] =
    val extended: List[Text] = declared.at(name).lay(List[Text]())(_.extended)
    lineage(declared, extended).map(_.name).to[Set]

  // The conflicts among some toolchains and all they extend, which `own`, heard after them
  // all, does not settle. A toolchain's word on a subject does not count where another which
  // extends it has its own; of those which are left, the first two to differ are a conflict.
  def conflicts(declared: Map[Text, Model.Toolchain], names: List[Text], own: List[Model.Tool])
  :   List[Conflict] =

    val lineage: List[Model.Toolchain] = this.lineage(declared, names)

    val values: Map[(Text, Text), List[Text]] = Map.build: values =>
      lineage.bind(_.tool).each: tool =>
        tool.set.each: assignment =>
          assignment.value.let: value =>
            val key = (tool.name, assignment.key)
            values(key) = values.fetch(key, Nil) + List(value)

    val settled: Map[Subject, Text] = statements(own, values)

    val said: List[(Text, Map[Subject, Text])] =
      lineage.map { toolchain => (toolchain.name, statements(toolchain.tool, values)) }

    val ancestries: Map[Text, Set[Text]] = Map.build: ancestries =>
      lineage.each { toolchain => ancestries(toolchain.name) = ancestry(declared, toolchain.name) }

    val subjects: List[Subject] = List.build: subjects =>
      val seen: Set[Subject] = Set.build: seen =>
        said.each: (_, statements) =>
          statements.keys.each: subject =>
            if !seen.has(subject) then
              seen.add(subject)
              subjects.add(subject)

    subjects.filter(!settled.defines(_)).bind: subject =>
      val speakers: List[(Text, Text)] = said.bind: (name, statements) =>
        statements.at(subject).lay(List[(Text, Text)]()) { value => List((name, value)) }

      val standing: List[(Text, Text)] = speakers.filter: (name, _) =>
        !speakers.exists { (other, _) => ancestries.at(other).lay(false)(_.has(name)) }

      standing match
        case (first, former) :: rest =>
          rest.seek(_(1) != former).lay(List[Conflict]()): (second, latter) =>
            List(Conflict(subject, first, former, second, latter))

        case _ =>
          Nil
