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

import java.nio.file as jnf

import _root_.lira.{Atom, Atomization, Discipline, Lira, LiraAssembler, TastyDiscipline, TreePath,
    Verification}

import degustation.{ScalaAtom, ScalaReference}
import errorDiagnostics.emptyDiagnostics

// What a step made, as a LIRA file: its classes, TASTy and whatever else it made, each stored
// once however many universes have it, with the atoms of its interface. The cache keeps each
// entry as such a file of one section (`Caching`), and a module's `lira` artifact is one file
// of a section for every universe the module is built for.
//
// The atoms are those the `tasty/2` discipline makes. A step's interface has usually been
// worked out already when its file is assembled, from the same atoms, and they are not made
// twice: `Atoms.Known` has them. Where no discipline can make atoms of a step, its file holds
// what it made with no atoms at all, which LIRA calls opaque: it is kept, and can be given to
// a compiler, and says nothing of what its interface is.
object Liras:
  // What is known of a section's atoms when its file is assembled.
  enum Atoms:
    case Known(atoms: List[ScalaAtom])
    case Filed(atomization: Atomization)
    case Sought(classpath: List[Text])
    case Opaque

  // A section to assemble: the form what it holds has, the directory it is in, and its atoms.
  case class Part(universe: Text, classes: Text, atoms: Atoms)

  enum Made:
    case File(data: Data, opaque: Boolean)
    case Refused(reason: Text)

  // The directories of what a step made which hold registries, of services and of givens: one
  // line for each thing of a kind which the step has. What is registered may differ from one
  // universe to another, where the sources do, and so these are no part of the one interface
  // every section of a file has; LIRA calls them scanned.
  val registries: List[Text] = List(t"META-INF/givens", t"META-INF/services")

  // The realm of a universe is its form: a universe for one platform is of the same form.
  def realm(universe: Text): Text = universe.cut(t"/").head

  // A module's name in a file: a step's reference is its name in the build, and a `/` is no
  // part of a name.
  def name(reference: Text): Text = reference.sub(t"/", t"-")

  private def native(text: Text): jnf.Path = jnf.Paths.get(text.s).nn

  // Every file beneath a directory, in the order of its path.
  private def content(directory: Text): List[(TreePath, Data)] =
    val root: jnf.Path = native(directory)
    val found: java.util.TreeMap[String, Data] = java.util.TreeMap()

    try
      val walk: java.util.stream.Stream[jnf.Path] = jnf.Files.walk(root).nn

      try
        val paths: java.util.Iterator[jnf.Path] = walk.iterator.nn

        while paths.hasNext do
          val path: jnf.Path = paths.next.nn

          if jnf.Files.isRegularFile(path) then
            val name: String = root.relativize(path).nn.toString.replace('\\', '/').nn
            found.put(name, Array.unsafeFrozen(jnf.Files.readAllBytes(path).nn))

      finally walk.close()
    catch case _: Exception => ()

    List.build: files =>
      found.forEach: (name, data) =>
        // A name which is no path of a tree is a file LIRA cannot hold, and is left out.
        safely(TreePath(name.nn.tt)).let { path => files.add((path, data.nn)) }

  // The atoms a step's interface was made from, as the discipline would have made them.
  private def atomization(atoms: List[ScalaAtom]): Atomization raises Discipline.Error =
    val id: Text = TastyDiscipline.id

    Atomization.of
      ( id,
        atoms.map: atom =>
          val references = atom.references.map:
            case ScalaReference.Own(key)     => Atom.Reference.Own(key)
            case ScalaReference.Foreign(key) => Atom.Reference.Foreign(key)

          Atom
            ( atom.key,
              if atom.replaceable then Atom.Class.Replaceable else Atom.Class.Rigid,
              Lira.Hash(Lira.Hash.Domain.Atom(id), atom.encoding).bytes,
              references ) )

  // The `tasty/2` discipline, answering with atoms which were made before for what each realm
  // holds, and making them itself for a realm it was given none for.
  private class Held(known: Map[Text, Atoms]) extends Discipline:
    def id: Text = TastyDiscipline.id
    def claims(path: TreePath, data: Data): Boolean = TastyDiscipline.claims(path, data)
    def domain: Discipline.Domain = TastyDiscipline.domain
    def keying: Discipline.Keying = TastyDiscipline.keying
    def guarantees(universe: Text): Set[Discipline.Guarantee] = TastyDiscipline.guarantees(universe)

    def atomize(content: List[(TreePath, Data)], context: Discipline.Context)
    :   Atomization raises Discipline.Error =

      known.at(context.realm) match
        case Atoms.Known(atoms)       => atomization(atoms)
        case Atoms.Filed(atomization) => atomization
        case _                        => TastyDiscipline.atomize(content, context)

  // A file of the sections given, the first of which is its root. Where the atoms of a section
  // cannot be made, the file is made again with none, if `lenient`; and otherwise it is
  // refused, with what the discipline said.
  def assemble(module: Text, parts: List[Part], compiler: Text, lenient: Boolean): Made =
    val sections: List[LiraAssembler.SectionInput] =
      parts.map { part => LiraAssembler.SectionInput(realm(part.universe), content(part.classes)) }

    val known: Map[Text, Atoms] = Map.build: known =>
      parts.each { part => known(realm(part.universe)) = part.atoms }

    val around: Map[Text, List[Text]] = Map.build: around =>
      parts.each: part =>
        part.atoms match
          case Atoms.Sought(classpath) => around(realm(part.universe)) = part.classes :: classpath
          case _                       => ()

    val opaque: Boolean = parts.all(_.atoms == Atoms.Opaque)
    val tools: List[Lira.Manifest.Tool] = List(Lira.Manifest.Tool(t"scala", compiler))

    def attempt(registry: Discipline.Registry): Optional[Data] | Text =
      try
        unsafely:
          LiraAssembler.assemble
            ( name(module), sections, registry, toolchain = tools,
              resource  = registries.map { path => Lira.Manifest.Resource(Lira.Manifest.ResourceMode.Scan, TreePath(path)) },
              classpath = section => around.at(section.realm).or(Nil) )
      catch
        case error: Discipline.Error                 => error.message.text
        case error: Lira.Error                       => error.message.text
        case error: (Exception | StackOverflowError) => t"${error.getClass.getName.nn}"

    def plain: Made = attempt(Discipline.Registry(Nil)) match
      case data: Data   => Made.File(data, true)
      case reason: Text => Made.Refused(reason)
      case _            => Made.Refused(t"nothing was made")

    if opaque then plain else attempt(Discipline.Registry(List(Held(known)))) match
      case data: Data   => Made.File(data, false)
      case reason: Text => if lenient then plain else Made.Refused(reason)
      case _            => Made.Refused(t"nothing was made")

  // The atoms a file has of the `tasty/2` discipline, which are those of each of its sections.
  def atoms(file: Text): Optional[Atomization] =
    try
      val data: Data = Array.unsafeFrozen(jnf.Files.readAllBytes(native(file)).nn)
      unsafely(Verification.install(Lira.read(data)).atomizations.seek(_.discipline == TastyDiscipline.id))
    catch case _: (Exception | StackOverflowError) => Unset

  // What a file's section for a universe holds, written beneath a directory.
  def unpack(file: Text, universe: Text, directory: Text): Boolean =
    try
      val data: Data = Array.unsafeFrozen(jnf.Files.readAllBytes(native(file)).nn)

      unsafely:
        val report = Verification.install(Lira.read(data))

        report.tree(realm(universe), Unset).lay(false): tree =>
          tree.entries.each: entry =>
            val target: jnf.Path = native(t"$directory/${entry.path.text}")
            jnf.Files.createDirectories(target.getParent.nn)
            jnf.Files.write(target, Array.unsafeJvm(report.blobstore.resolve(entry.blob)))

          true
    catch case _: (Exception | StackOverflowError) => false
