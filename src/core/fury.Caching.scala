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
import probates.cancelProbate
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
// An entry is a LIRA file (`Liras`) of one section, which holds everything the step made, with
// a record beside it; that is what is kept, and what could be given to another machine. A
// compiler cannot read it, so what it holds is also kept unpacked, in a directory by the same
// key beneath `classes`: that is where the compiler wrote it, and it is what is given to the
// steps compiled against it. Nothing depends on the directory but speed: where it is gone, it
// is unpacked again from the file. The file is written after the step is done, by a thread of
// its own, so that no step waits for it; a build which ends before then leaves the directory
// with its record, and the next build which finds it writes the file.
//
// An entry is added whole or not at all. The compiler writes beneath `pending`, which nothing
// reads; when it has succeeded, and the entry's record has been written beside what it made,
// the directory is moved to its key in one step which the filesystem does atomically. A build
// which fails or is killed leaves nothing under a key, and at most a directory in `pending`.
// An entry is never changed once it is there.
object Caching:
  // The form of an entry and of a key: a change to either makes every earlier entry one
  // which is never found.
  val version: Text = t"2"

  // Each is beneath Fury's cache directory, which is Pyrocosm's to place (`Fury.cachePath`):
  // `$XDG_CACHE_HOME/fury`, which is `~/.cache/fury` where that is not set.
  def store(using Environment): Text = unsafely(Fury.cachePath(t"store").assume).encode
  def worked(using Environment): Text = unsafely(Fury.cachePath(t"classes").assume).encode
  private def waiting(using Environment): Text = t"$worked/pending"
  private def filing(using Environment): Text = t"$store/pending"
  private val filed: Text = t"step.lira"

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
      millis:    Long,
      unfiled:   Boolean = false ):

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

  // Whether what was made has a macro: a class of it names the compiler's own `Quotes`,
  // which whatever a macro runs must be given, and a step has classes whichever universe it
  // is for. It is asked of the bytes, and not of the atoms, so that it is known of a step
  // whose atoms cannot be made; and it is true of a step which names `Quotes` and has no
  // macro, which costs only what is compiled again for nothing.
  def macros(classes: Text): Boolean =
    beneath(classes).exists: file =>
      file.ends(t".class") &&
        path(file).let(Filing.data(_)).lay(false)(contains(_, t"scala/quoted/Quotes"))

  // Everything a step made, by where each file is and what is in it.
  def content(classes: Text): Text = path(classes).lay(t"absent")(Digests.tree(_))

  // What a step shows of itself to those compiled against it, and whether a discipline made
  // it: the atoms of its TASTy, each by its key, its class and the digest of its encoding,
  // with every file which is neither TASTy nor made from it. Where no discipline can say,
  // it is the content.
  def interface(classes: Text, classpath: List[Text], java: Boolean): (Text, Boolean) =
    val found = inspect(classes, classpath, java)
    (found(0), found(1))

  // The same, with the atoms it was made from, where a discipline made it of atoms.
  def inspect(classes: Text, classpath: List[Text], java: Boolean)
  :   (Text, Boolean, Optional[List[degustation.ScalaAtom]]) =

    val files: List[Text] = beneath(classes)
    val tasty: List[Text] = files.filter(_.ends(t".tasty"))
    val derived: List[Text] = List(t".tasty", t".class", t".sjsir", t".nir")

    val others: List[Text] =
      files.filter { file => !derived.exists(file.ends(_)) }.map(line(t"file", classes, _))

    if java then (content(classes), false, Unset)
    else if tasty.nil then (Digests.of((t"interface" :: others)*), true, List[degustation.ScalaAtom]())
    else
      val made: Optional[List[degustation.ScalaAtom]] =
        try safely(degustation.Inspection.atomize(tasty, classes :: classpath))
        catch case _: (Exception | StackOverflowError) => Unset

      made.lay((content(classes), false, Unset)): made =>
        val atoms: List[Text] = made.map: atom =>
          val kind: Text = if atom.replaceable then t"replaceable" else t"rigid"
          t"atom $kind ${Digests.of(atom.encoding)} ${atom.key}"

        val sorted: List[Text] = (atoms + others).stdlibSorted
        (Digests.of((t"interface" :: sorted)*), true, made)

  extension (texts: List[Text])
    private def stdlibSorted: List[Text] =
      val ordered: java.util.TreeSet[String] = java.util.TreeSet()
      texts.each { text => ordered.add(text.s) }
      List.build { sorted => ordered.forEach { text => sorted.add(text.nn.tt) } }

  private val recorded: Text = t"entry.tel"

  private def lines(entry: Entry, step: Text, universe: Text): List[Text] =
    List
      ( t"key ${entry.key}", t"step $step", t"universe $universe",
        t"interface ${entry.interface}", t"content ${entry.content}",
        t"macros ${if entry.macros then t"yes" else t"no"}", t"sources ${entry.sources}",
        t"warnings ${entry.warnings}", t"millis ${entry.millis}",
        t"made ${java.lang.System.currentTimeMillis}" )

  private def write(directory: Text, lines: List[Text]): Boolean =
    path(t"$directory/$recorded").lay(false)(Filing.replace(_, lines.join(t"", t"\n", t"\n")))

  // What a record says, by the name of each line of it.
  private def record(directory: Text): Optional[Map[Text, Text]] =
    path(t"$directory/$recorded").let(Filing.text(_)).let: text =>
      Map.build: fields =>
        text.cut(t"\n").each: line =>
          line.cut(t" ") match
            case name :: value :: Nil => fields(name) = value
            case _                    => ()

  private def number(fields: Map[Text, Text], name: Text): Long =
    try java.lang.Long.parseLong(fields.at(name).or(t"0").s) catch case _: Exception => 0L

  private def entry(key: Text, directory: Text, fields: Map[Text, Text], unfiled: Boolean)
  :   Optional[Entry] =

    fields.at(t"interface").let: interface =>
      fields.at(t"content").let: content =>
        Entry
          ( key, directory, interface, content, fields.at(t"macros").or(t"no") == t"yes",
            number(fields, t"sources").toInt, number(fields, t"warnings").toInt,
            number(fields, t"millis"), unfiled )

  // The entry of a key, where one is there whole: its record is the last thing written before
  // it is moved to its key, so what has a record has everything. What the file holds is
  // unpacked, if it is not there unpacked already; and where there is no file yet, but what a
  // build made and did not live to file, that is the entry, and it is said to be unfiled.
  def lookup(key: Text)(using Environment): Optional[Entry] =
    val kept: Text = t"$store/$key"
    val local: Text = t"$worked/$key"

    record(kept).lay(record(local).let(entry(key, local, _, true))): fields =>
      if record(local).present then entry(key, local, fields, false)
      else pending().let: directory =>
        val universe: Text = fields.at(t"universe").or(Plan.jvm)
        val unpacked: Boolean = Liras.unpack(t"$kept/$filed", universe, t"$directory/classes")
        val written: Boolean = unpacked && path(t"$kept/$recorded").let(Filing.text(_)).lay(false): text =>
          path(t"$directory/$recorded").lay(false)(Filing.replace(_, text))

        if !written then
          discard(directory)
          Unset
        else settle(worked, directory, key, false).let(entry(key, _, fields, false))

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
  def commit
    ( directory: Text,
      entry:     Entry,
      step:      Text,
      universe:  Text,
      replace:   Boolean,
      atoms:     Liras.Atoms = Liras.Atoms.Opaque )
    ( using Environment )
  :   Entry =

    val unkept: Entry = entry.copy(directory = directory)

    if !write(directory, lines(entry, step, universe)) then unkept
    else settle(worked, directory, entry.key, replace).lay(unkept): target =>
      val kept: Entry = entry.copy(directory = target)
      file(kept, step, universe, atoms, replace)
      kept

  // The files which are still to be written, and what writes them: two threads at most, each
  // of which lasts only for as long as there is a file to write, so that nothing is left
  // running by a daemon, or by a test, which has written all it had to. A file is assembled
  // by recursion as deep as what it holds is nested, so a writer's thread has a deep stack.
  private val owed: Atomic[Int] = Atomic(0)
  private val mutex: Mutex = Mutex()
  private val limit: Int = 2
  private val deep: Memory = 256.mib
  private val queued: Atomic.Ref[List[() -> Unit]] = Atomic.Ref(Nil)
  private val writers: Atomic[Int] = Atomic(0)

  // The next file to write, for a writer which has written its last: where there is none,
  // the writer is counted out in the same step, and ends.
  private def next(): Optional[() -> Unit] = mutex:
    queued() match
      case work :: more =>
        queued() = more
        work

      case _ =>
        writers.since(_ - 1)
        Unset

  private def drain(): Unit =
    // Soundness has no way to say how urgent a thread's work is: the writers are of the
    // least priority, since nothing waits for what they do.
    Thread.currentThread.nn.setPriority(Thread.MIN_PRIORITY)

    def recur(): Unit = next().let: work =>
      work()
      recur()

    recur()

  // A writer is under no supervisor: it outlives the build which gave it its first file.
  private def enqueue(work: () -> Unit): Unit =
    val begin: Boolean = mutex:
      queued() = queued() + List(work)

      if writers() >= limit then false else
        writers.since(_ + 1)
        true

    if begin then
      given Threading = threads.stackThreads(deep)
      given Monitor = scala.caps.unsafe.unsafeAssumePure(unsupervised.orphanMonitor)

      try
        val writer: Task[Unit] = scala.caps.unsafe.unsafeAssumePure(async(drain()))
      catch case _: Exception =>
        // No thread could be had: what is queued is not written, and the next build which
        // finds each entry unfiled writes its file.
        val dropped: Int = mutex:
          val count: Int = queued().count { _ => true }
          queued() = Nil
          writers.since(_ - 1)
          count

        owed.since(_ - dropped)

  // Waits until every file which is to be written has been, for as long as `millis`.
  def settled(millis: Long = 600000L): Boolean =
    val limit: Long = java.lang.System.currentTimeMillis + millis
    while owed() > 0 && java.lang.System.currentTimeMillis < limit do Thread.sleep(10)
    owed() == 0

  // An entry's file is written, from what is unpacked, and moved to its key with its record:
  // which says, beside what the entry's own record says, how long the file took to make, how
  // large it is, and whether it has atoms.
  def file(entry: Entry, step: Text, universe: Text, atoms: Liras.Atoms, replace: Boolean = false)
    ( using Environment )
  :   Unit =

    val target: Text = store
    val scratch: Text = t"$filing/${java.util.UUID.randomUUID.toString.tt}"
    val compiler: Text = Dotty.version
    val told: List[Text] = lines(entry, step, universe)
    owed.since(_ + 1)

    val work: () -> Unit = () =>
      try
        val began: Long = java.lang.System.nanoTime
        val part: Liras.Part = Liras.Part(universe, entry.classes, atoms)

        Liras.assemble(step, List(part), compiler, true) match
          case Liras.Made.File(data, opaque) =>
            val took: Long = (java.lang.System.nanoTime - began)/1000000L
            jnf.Files.createDirectories(native(scratch))
            jnf.Files.write(native(t"$scratch/$filed"), Array.unsafeJvm(data))

            val more: List[Text] =
              List
                ( t"packing $took", t"packed ${data.length}",
                  t"atoms ${if opaque then t"no" else t"yes"}" )

            if !write(scratch, told + more) || place(target, scratch, entry.key, replace).absent
            then discard(scratch)

          case Liras.Made.Refused(_) =>
            ()

      catch case _: (Exception | StackOverflowError) => discard(scratch)
      finally owed.since(_ - 1)

    enqueue(work)

  // A directory which is whole is moved to its key, in one step, and where it is then is the
  // answer; or there is none, and it is where it was.
  def settle(directory: Text, key: Text, replace: Boolean)(using Environment): Optional[Text] =
    settle(store, directory, key, replace)

  def settle(base: Text, directory: Text, key: Text, replace: Boolean)(using Environment)
  :   Optional[Text] =

    place(base, directory, key, replace, t"$waiting/${java.util.UUID.randomUUID.toString.tt}")

  // The same, of a thread which has no environment to ask where anything is: what is moved
  // aside is moved beside what it was.
  private def place
    ( base: Text, directory: Text, key: Text, replace: Boolean, aside0: Optional[Text] = Unset )
  :   Optional[Text] =

    val target: Text = t"$base/$key"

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
      val aside: Text = aside0.or(t"$base/pending/${java.util.UUID.randomUUID.toString.tt}")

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

    List(waiting, filing).each: left =>
      try
        val found = jnf.Files.list(native(left)).nn

        try
          found.forEach: directory =>
            if jnf.Files.getLastModifiedTime(directory).nn.toMillis < limit
            then discard(directory.nn.toString.tt)
        finally found.close()
      catch case _: Exception => ()

  // What the cache holds: how many entries are filed, and how many of them have no atoms; how
  // many bytes the files are, and how many what is unpacked of them is; and how long the
  // steps they are of took to compile, and their files to make.
  case class Measure
    ( entries: Int, opaque: Int, filed: Long, unpacked: Long, compiling: Long, packing: Long )

  private def bytes(directory: Text): Long =
    var total: Long = 0L

    try
      val all = jnf.Files.walk(native(directory)).nn
      try all.forEach { file => if jnf.Files.isRegularFile(file) then total += jnf.Files.size(file) }
      finally all.close()
    catch case _: Exception => ()

    total

  def measure()(using Environment): Measure =
    var entries: Int = 0
    var opaque: Int = 0
    var compiling: Long = 0L
    var packing: Long = 0L

    try
      val found = jnf.Files.list(native(store)).nn

      try
        found.forEach: directory =>
          record(directory.nn.toString.tt).let: fields =>
            if fields.defines(t"packed") then
              entries += 1
              if fields.at(t"atoms").or(t"yes") == t"no" then opaque += 1
              compiling += number(fields, t"millis")
              packing += number(fields, t"packing")

      finally found.close()
    catch case _: Exception => ()

    Measure(entries, opaque, bytes(store), bytes(worked), compiling, packing)

  def clear()(using Environment): Unit =
    discard(store)
    discard(worked)

  // One entry is forgotten: its file, and what was unpacked of it.
  def forget(key: Text)(using Environment): Unit =
    discard(t"$store/$key")
    discard(t"$worked/$key")

  // Whether an entry's file has been written.
  // The atoms an entry's file has, where it has a file, and that has any.
  def atomization(key: Text)(using Environment): Optional[_root_.lira.Atomization] =
    if filed(key) then Liras.atoms(t"$store/$key/$filed") else Unset

  def filed(key: Text)(using Environment): Boolean =
    path(t"$store/$key/$filed").let(Filing.exists(_)).or(false)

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

  // Where a build's own tree says a step's output is: a link to the entry. Another build of
  // the same tree may be compiling against the link as it is put, so one which says the same
  // already is left as it is, which is the usual case; and one which says something else is
  // replaced by a new link, made beside it and moved onto it, so that the link is never
  // absent. (On macOS a path through a link may still not resolve for an instant as the
  // link is replaced, though the link is there throughout.)
  private val points: java.util.concurrent.atomic.AtomicLong = java.util.concurrent.atomic.AtomicLong(0L)

  def point(link: Text, target: Text): Unit =
    try
      val found: jnf.Path = native(link)
      val aim: jnf.Path = native(target)

      if jnf.Files.isSymbolicLink(found) && jnf.Files.readSymbolicLink(found) == aim then ()
      else
        if !jnf.Files.isSymbolicLink(found) && jnf.Files.exists(found) then discard(link)
        jnf.Files.createDirectories(found.getParent.nn)

        val beside: jnf.Path =
          found.resolveSibling(s".${found.getFileName}.${ProcessHandle.current.nn.pid}.${points.incrementAndGet()}").nn

        jnf.Files.createSymbolicLink(beside, aim)

        try jnf.Files.move(beside, found, jnf.StandardCopyOption.ATOMIC_MOVE, jnf.StandardCopyOption.REPLACE_EXISTING)
        catch case error: Exception =>
          jnf.Files.deleteIfExists(beside)
          throw error
    catch case _: Exception => ()
