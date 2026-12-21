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

import filesystemBackends.javaBaseFilesystem
import systems.javaBaseSystem
import pyrocosm.{Digests, Filing}

import java.nio.file as jnf

// What was made, kept by what it was made from. A step's output is in a directory of its own,
// named by its key: a digest of everything the compiler was given (its version and options,
// each source and resource, each file from beyond the build) and of what each step it was
// compiled against shows of itself. A step with the same key is not compiled again, in any
// workspace of the machine.
//
// What a step shows of itself is its interface: the atoms LIRA's `tasty/2` discipline makes
// of its TASTy (`degustation`), which are its signatures and the bodies of its inline
// definitions, and nothing of how it does what it does. So a step whose interface is the
// same is the same to those compiled against it, and they are not compiled again because its
// insides changed. Two things are beyond that. A macro runs, in the compiler of whoever
// calls it, code which no interface shows: so a step which has a macro, and every step it is
// itself compiled against, is known to those compiled against it by its content, which is
// every byte it made. And a step whose TASTy the discipline cannot read, or which has Java
// sources, is known by its content too, until a discipline can say what its interface is.
//
// An entry is added whole or not at all. The compiler writes beneath `pending`, which nothing
// reads; when it has succeeded, and the entry's record has been written beside what it made,
// the directory is moved to its key in one step which the filesystem does atomically. A build
// which fails or is killed leaves nothing under a key, and at most a directory in `pending`.
// An entry is never changed once it is there.
object Caching:
  // The form of an entry and of a key: a change to either makes every earlier entry one
  // which is never found.
  val version: Text = t"1"

  def store(using Environment): Text = unsafely(Xdg.cacheHome[Path on Linux] / t"fury" / t"store").encode
  private def waiting(using Environment): Text = t"$store/pending"

  // What is recorded of an entry, beside what was made: `interface` and `content` as above,
  // whether it has a macro, and what its compiler said of it.
  case class Entry
    ( key:       Text,
      directory: Text,
      interface: Text,
      content:   Text,
      macros:    Boolean,
      sources:   Int,
      warnings:  Int,
      millis:    Long ):

    def classes: Text = t"$directory/classes"

  private def path(text: Text): Optional[Path on Linux] = safely(text.as[Path on Linux])
  private def native(text: Text): jnf.Path = jnf.Paths.get(text.s).nn

  def key(parts: List[Text]): Text = Digests.of((t"fury-cache $version" :: parts)*)

  // The digest of a file, which is asked for of the same libraries by every step, and so is
  // remembered for as long as the file is as large and as old as it was.
  private val digests: java.util.concurrent.ConcurrentHashMap[Text, Text] =
    java.util.concurrent.ConcurrentHashMap()

  def digest(file: Text): Text =
    val stamp: Text =
      try
        val found: jnf.Path = native(file)
        t"$file ${jnf.Files.size(found)} ${jnf.Files.getLastModifiedTime(found).nn.toMillis}"
      catch case _: Exception => file

    digests.computeIfAbsent
      ( stamp,
        _ =>
          path(file).lay(t"absent"): found =>
            if Filing.directory(found) then Digests.tree(found)
            else Filing.data(found).lay(t"absent")(Digests.of(_)) )
    . nn

  // A file as a line of a key: where it is, from the root, and what is in it.
  def line(kind: Text, root: Text, file: Text): Text =
    t"$kind ${Filing.relative(root, file)} ${path(file).let(Filing.data(_)).lay(t"absent")(Digests.of(_))}"

  private def beneath(directory: Text): List[Text] =
    path(directory).lay(List[Text]())(Filing.beneath(_).map(_.encode))

  private def contains(data: Data, word: Text): Boolean =
    java.lang.String(Array.unsafeJvm(data), java.nio.charset.StandardCharsets.ISO_8859_1).contains(word.s)

  // Whether what was made has a macro: something in it names the compiler's own `Quotes`,
  // which whatever a macro runs must be given. It is asked of the bytes, and not of the atoms,
  // so that it is known of a step whose atoms cannot be made; and it is true of a step which
  // names `Quotes` and has no macro, which costs only what is compiled again for nothing.
  def macros(classes: Text): Boolean =
    beneath(classes).exists: file =>
      if file.ends(t".class") then
        path(file).let(Filing.data(_)).lay(false)(contains(_, t"scala/quoted/Quotes"))
      else if file.ends(t".tasty") then
        path(file).let(Filing.data(_)).lay(false)(contains(_, t"Quotes"))
      else false

  // Everything a step made, by where each file is and what is in it.
  def content(classes: Text): Text = path(classes).lay(t"absent")(Digests.tree(_))

  // What a step shows of itself to those compiled against it, and whether a discipline made
  // it: the atoms of its TASTy, each by its key, its class and the digest of its encoding,
  // with every file which is neither TASTy nor made from it. Where no discipline can say,
  // it is the content.
  def interface(classes: Text, classpath: List[Text], java: Boolean): (Text, Boolean) =
    val files: List[Text] = beneath(classes)
    val tasty: List[Text] = files.filter(_.ends(t".tasty"))
    val derived: List[Text] = List(t".tasty", t".class", t".sjsir", t".nir")

    val others: List[Text] =
      files.filter { file => !derived.exists(file.ends(_)) }.map(line(t"file", classes, _))

    if java then (content(classes), false)
    else if tasty.nil then (Digests.of((t"interface" :: others)*), true)
    else
      val atoms: Optional[List[Text]] =
        try
          safely(degustation.Inspection.atomize(tasty, classes :: classpath)).let: atoms =>
            atoms.map: atom =>
              val kind: Text = if atom.replaceable then t"replaceable" else t"rigid"
              t"atom $kind ${Digests.of(atom.encoding)} ${atom.key}"
        catch case _: (Exception | StackOverflowError) => Unset

      atoms.lay((content(classes), false)): atoms =>
        val sorted: List[Text] = (atoms + others).stdlibSorted
        (Digests.of((t"interface" :: sorted)*), true)

  extension (texts: List[Text])
    private def stdlibSorted: List[Text] =
      val ordered: java.util.TreeSet[String] = java.util.TreeSet()
      texts.each { text => ordered.add(text.s) }
      List.build { sorted => ordered.forEach { text => sorted.add(text.nn.tt) } }

  private val recorded: Text = t"entry.tel"

  private def write(directory: Text, entry: Entry, step: Text, universe: Text): Boolean =
    val lines: List[Text] =
      List
        ( t"key ${entry.key}", t"step $step", t"universe $universe",
          t"interface ${entry.interface}", t"content ${entry.content}",
          t"macros ${if entry.macros then t"yes" else t"no"}", t"sources ${entry.sources}",
          t"warnings ${entry.warnings}", t"millis ${entry.millis}",
          t"made ${java.lang.System.currentTimeMillis}" )

    path(t"$directory/$recorded").lay(false)(Filing.replace(_, lines.join(t"", t"\n", t"\n")))

  // The entry of a key, where one is there whole: its record is the last thing written before
  // it is moved to its key, so what has a record has everything.
  def lookup(key: Text)(using Environment): Optional[Entry] =
    val directory: Text = t"$store/$key"

    path(t"$directory/$recorded").let(Filing.text(_)).let: text =>
      val fields: Map[Text, Text] = Map.build: fields =>
        text.cut(t"\n").each: line =>
          line.cut(t" ") match
            case name :: value :: Nil => fields(name) = value
            case _                    => ()

      def number(name: Text): Long =
        try java.lang.Long.parseLong(fields.at(name).or(t"0").s) catch case _: Exception => 0L

      fields.at(t"interface").let: interface =>
        fields.at(t"content").let: content =>
          Entry
            ( key, directory, interface, content, fields.at(t"macros").or(t"no") == t"yes",
              number(t"sources").toInt, number(t"warnings").toInt, number(t"millis") )

  // A directory nothing reads, for what is being made.
  def pending()(using Environment): Optional[Text] =
    val directory: Text = t"$waiting/${java.util.UUID.randomUUID.toString.tt}"

    try
      jnf.Files.createDirectories(native(t"$directory/classes"))
      directory
    catch case _: Exception => Unset

  def discard(directory: Text): Unit = path(directory).let(Filing.wipe(_))

  def ensure(directory: Text): Unit =
    try jnf.Files.createDirectories(native(directory)) catch case _: Exception => ()

  // What was made is given its record, and moved to its key. Where an entry is there already,
  // another build made the same thing first, and that one stands; unless this one is to stand
  // in its place, when the other is moved aside first. Where it cannot be moved in one step,
  // nothing is kept, and what was made is used from where it is for as long as the build runs.
  def commit(directory: Text, entry: Entry, step: Text, universe: Text, replace: Boolean)
    ( using Environment )
  :   Entry =

    val unkept: Entry = entry.copy(directory = directory)

    if !write(directory, entry, step, universe) then unkept
    else settle(directory, entry.key, replace).lay(unkept): target =>
      if replace then entry.copy(directory = target) else lookup(entry.key).or(unkept)

  // A directory which is whole is moved to its key, in one step, and where it is then is the
  // answer; or there is none, and it is where it was.
  def settle(directory: Text, key: Text, replace: Boolean)(using Environment): Optional[Text] =
    val target: Text = t"$store/$key"

    def move(from: Text, to: Text): Boolean =
      try
        jnf.Files.move(native(from), native(to), jnf.StandardCopyOption.ATOMIC_MOVE)
        true
      catch case _: Exception => false

    def there: Boolean = path(t"$target/$recorded").let(Filing.exists(_)).or(false)

    if move(directory, target) then target
    else if !there then Unset
    else if !replace then
      discard(directory)
      target
    else
      val aside: Text = t"$waiting/${java.util.UUID.randomUUID.toString.tt}"

      if move(target, aside) && move(directory, target) then
        discard(aside)
        target
      else Unset

  // An artifact's entry: what was linked, beneath `artifact`, and a record of what it is.
  def artifact(key: Text)(using Environment): Optional[Text] =
    val directory: Text = t"$store/$key"
    if path(t"$directory/$recorded").let(Filing.exists(_)).or(false) then directory else Unset

  def keep(directory: Text, key: Text, name: Text, replace: Boolean)(using Environment)
  :   Optional[Text] =

    val lines: List[Text] =
      List(t"key $key", t"artifact $name", t"made ${java.lang.System.currentTimeMillis}")

    if !path(t"$directory/$recorded").lay(false)(Filing.replace(_, lines.join(t"", t"\n", t"\n")))
    then Unset
    else settle(directory, key, replace)

  // Each file of an entry's artifact, copied to where the build's own tree has its artifacts.
  def deliver(entry: Text, to: Text): Boolean =
    val from: Text = t"$entry/artifact"
    beneath(from).all { file => copy(file, t"$to/${Filing.relative(from, file)}") }

  def size(file: Text): Long = try jnf.Files.size(native(file)) catch case _: Exception => 0L

  // What was left in `pending` by a build which did not end: anything there for a day.
  def sweep()(using Environment): Unit =
    val limit: Long = java.lang.System.currentTimeMillis - 24L*60*60*1000

    try
      val found = jnf.Files.list(native(waiting)).nn

      try
        found.forEach: directory =>
          if jnf.Files.getLastModifiedTime(directory).nn.toMillis < limit
          then discard(directory.nn.toString.tt)
      finally found.close()
    catch case _: Exception => ()

  // How many entries there are, and how many bytes they are of.
  def measure()(using Environment): (Int, Long) =
    var entries: Int = 0
    var bytes: Long = 0L

    try
      val found = jnf.Files.list(native(store)).nn

      try found.forEach { directory => if directory.nn.getFileName.nn.toString != "pending" then entries += 1 }
      finally found.close()

      val all = jnf.Files.walk(native(store)).nn

      try all.forEach { file => if jnf.Files.isRegularFile(file) then bytes += jnf.Files.size(file) }
      finally all.close()
    catch case _: Exception => ()

    (entries, bytes)

  def clear()(using Environment): Unit = discard(store)

  // A file of an entry, where a build's own tree has it: a copy, so that nothing done to it
  // there is done to the entry.
  def copy(from: Text, to: Text): Boolean =
    try
      val target: jnf.Path = native(to)
      jnf.Files.createDirectories(target.getParent.nn)

      jnf.Files.copy
        ( native(from), target, jnf.StandardCopyOption.REPLACE_EXISTING,
          jnf.StandardCopyOption.COPY_ATTRIBUTES )

      true
    catch case _: Exception => false

  // Where a build's own tree says a step's output is: a link to the entry.
  def point(link: Text, target: Text): Unit =
    try
      val found: jnf.Path = native(link)

      if jnf.Files.isSymbolicLink(found) then jnf.Files.delete(found)
      else if jnf.Files.exists(found) then discard(link)

      jnf.Files.createDirectories(found.getParent.nn)
      jnf.Files.createSymbolicLink(found, native(target))
    catch case _: Exception => ()
