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
  // whether it has a macro, and what its compiler said of it: how many things, and, as
  // `said`, what they were (`noted`), so that a step which is not compiled again can say
  // them again. An entry which was made before they were kept has none, and of one which
  // has something to say it is then not known what.
  case class Entry
    ( key:       Text,
      directory: Text,
      interface: Text,
      content:   Text,
      macros:    Boolean,
      sources:   Int,
      warnings:  Int,
      millis:    Long,
      unfiled:   Boolean        = false,
      said:      Optional[Text] = Unset ):

    def classes: Text = t"$directory/classes"

  private def path(text: Text): Optional[Path on Linux] = Disk.path(text)
  private def unique(): Text = Uuid()(using capricious.Random.secure).show

  def key(parts: List[Text]): Text = Digests.of((t"fury-cache $version" :: parts)*)

  // The digest of a file, which is asked for of the same libraries by every step, and so is
  // remembered for as long as the file is as large and as old as it was.
  private val digests: TrieMap[Text, Text] = TrieMap()

  def digest(file: Text): Text =
    val stamp: Text = Digests.stamp(file).lay(file) { stamp => t"$file ${stamp.text}" }

    digests.getOrElseUpdate
      ( stamp,
        path(file).lay(t"absent"): found =>
          if Filing.directory(found) then Digests.tree(found)
          else Filing.data(found).lay(t"absent")(Digests.of(_)) )

  // A file as a line of a key: where it is, from the root, and what is in it.
  def line(kind: Text, root: Text, file: Text): Text =
    t"$kind ${Filing.relative(root, file)} ${path(file).let(Filing.data(_)).lay(t"absent")(Digests.of(_))}"

  private def beneath(directory: Text): List[Text] = Disk.beneath(directory)

  // Whether the bytes of a word, which is of ASCII, are among those of a file.
  private def contains(data: Data, word: Text): Boolean =
    val all: scala.Array[Byte] = Array.unsafeJvm(data)
    val sought: scala.Array[Byte] = Array.unsafeJvm(word.sysData)
    val last: Int = all.length - sought.length
    var index: Int = 0
    var found: Boolean = sought.length == 0

    while !found && index <= last do
      var matched: Int = 0
      while matched < sought.length && all(index + matched) == sought(matched) do matched += 1
      found = matched == sought.length
      index += 1

    found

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

  // The lines of an interface are in the order the JVM has its strings in, each once: that is
  // the order every interface kept so far was digested in, and Soundness's own orderings of
  // text are not promised to be the same for every character, so the JVM is still asked.
  extension (texts: List[Text])
    private def stdlibSorted: List[Text] =
      val ordered: java.util.TreeSet[String] = java.util.TreeSet()
      texts.each { text => ordered.add(text.s) }
      List.build { sorted => ordered.forEach { text => sorted.add(text.nn.tt) } }

  private val recorded: Text = t"entry.tel"

  // What a compiler said, as one word of an entry's record. Each notice is its importance
  // (0 for a note, 1 for a warning, 2 for an error), its file, its message, its span as
  // the one number it is, its markup and its code, with a unit separator between them, and
  // a record separator between notices; the whole, as UTF-8, in the alphabet of Base64 which
  // has no space in it, after an `n`, so that the word of a step of which nothing was said
  // is not empty. A file beneath the root of the build is kept as where it is from there,
  // after `./`, since an entry is the same entry wherever its build is kept; and any other
  // as it is. What a notice says of other places, and of how it may be mended, is not
  // kept.
  private val unit: Char = '\u001f'
  private val separator: Char = '\u001e'

  // The parts of a text between each of a character and the next, the empty ones too.
  private def parts(text: String, at: Char): List[String] =
    var found: List[String] = Nil
    var from: Int = 0
    var next: Int = text.indexOf(at)

    while next >= 0 do
      found = text.substring(from, next).nn :: found
      from = next + 1
      next = text.indexOf(at, from)

    (text.substring(from).nn :: found).reverse

  def noted(notices: List[Compiler.Notice], root: Text): Text =
    def plain(text: Text): Text = text.s.replace(unit, ' ').nn.replace(separator, ' ').nn.tt

    val notes: List[Text] = notices.map: notice =>
      val importance: Int = notice.importance match
        case Compiler.Importance.Info    => 0
        case Compiler.Importance.Warning => 1
        case Compiler.Importance.Error   => 2

      val file: Text =
        if !notice.file.starts(t"$root/") then notice.file
        else t"./${notice.file.skip(root.length + 1)}"

      // A span is one number, which is how it is kept.
      val span: Text = notice.span.lay(t"")(_.bits.toString.tt)

      List
        ( importance.toString.tt, plain(file), plain(notice.message), span,
          plain(notice.markup.or(t"")), plain(notice.code.lay(t"")(_.text)) )

      . join(unit.toString.tt)

    val bytes: scala.Array[Byte] = notes.join(separator.toString.tt).s.getBytes("UTF-8").nn
    t"n${java.util.Base64.getUrlEncoder.nn.withoutPadding.nn.encodeToString(bytes).nn.tt}"

  // What such a word says, for a build whose root is `root`; or nothing, if it is not one.
  def notices(said: Text, root: Text): Optional[List[Compiler.Notice]] =
    def notice(note: String): Compiler.Notice = parts(note, unit) match
      case grade :: place :: message :: extent :: markup :: bolt :: _ =>
        val importance: Compiler.Importance = grade match
          case "0" => Compiler.Importance.Info
          case "1" => Compiler.Importance.Warning
          case _   => Compiler.Importance.Error

        val kept: Text = place.tt
        val file: Text = if kept.starts(t"./") then t"$root/${kept.skip(2)}" else kept
        // A span is made of the number it is, as it is where it travels (`Farm`).
        val span: Optional[Span] =
          if extent.isEmpty then Unset else extent.toLong.asInstanceOf[Span]

        val code: Optional[fulminate.Bolt] =
          if bolt.isEmpty then Unset else safely(fulminate.Bolt.parse(bolt.tt))

        Compiler.Notice
          ( importance, file, message.tt, span, if markup.isEmpty then Unset else markup.tt, code )

      case _ =>
        throw IllegalArgumentException("not a notice")

    try
      if !said.starts(t"n") then Unset else
        val bytes: scala.Array[Byte] = java.util.Base64.getUrlDecoder.nn.decode(said.skip(1).s).nn
        val text: String = String(bytes, "UTF-8")
        if text.isEmpty then Nil else parts(text, separator).map(notice(_))

    catch case _: Exception => Unset

  private def lines(entry: Entry, step: Text, universe: Text): List[Text] =
    val said: List[Text] = entry.said.lay(List[Text]()): said => List(t"said $said")

    List
      ( t"key ${entry.key}", t"step $step", t"universe $universe",
        t"interface ${entry.interface}", t"content ${entry.content}",
        t"macros ${if entry.macros then t"yes" else t"no"}", t"sources ${entry.sources}",
        t"warnings ${entry.warnings}", t"millis ${entry.millis}",
        t"made ${now().long}" ) +
      said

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
    try fields.at(name).or(t"0").s.toLong catch case _: Exception => 0L

  private def entry(key: Text, directory: Text, fields: Map[Text, Text], unfiled: Boolean)
  :   Optional[Entry] =

    fields.at(t"interface").let: interface =>
      fields.at(t"content").let: content =>
        val warnings: Int = number(fields, t"warnings").toInt

        // An entry from before what was said was kept says nothing of what it was, which is
        // known all the same where there was nothing.
        val said: Optional[Text] = fields.at(t"said").or(if warnings == 0 then t"n" else Unset)

        Entry
          ( key, directory, interface, content, fields.at(t"macros").or(t"no") == t"yes",
            number(fields, t"sources").toInt, warnings, number(fields, t"millis"), unfiled,
            said )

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
    val directory: Text = t"$waiting/${unique()}"
    if Disk.ensure(t"$directory/classes") then directory else Unset

  def discard(directory: Text): Unit = path(directory).let(Filing.wipe(_))

  def ensure(directory: Text): Unit = Disk.ensure(directory)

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
  private val written: Mutex.Condition = mutex.condition()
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
      // Its thread is the machine's, as its monitor is nobody's: neither is what queued the
      // work's to account for.
      given Threading = scala.caps.unsafe.unsafeDiscardUses(threads.stackThreads(deep))

      given Monitor =
        scala.caps.unsafe.unsafeAssumePure:
          scala.caps.unsafe.unsafeDiscardUses(unsupervised.orphanMonitor)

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

        paid(dropped)

  // Waits until every file which is to be written has been, for as long as `millis`.
  def settled(millis: Long = 600000L): Boolean = mutex:
    val limit: Long = now().long + millis
    while owed() > 0 && now().long < limit do written.await((limit - now().long).max(1L))
    owed() == 0

  // A file has been written, or will not be: whoever waits for them all is told.
  private def paid(count: Int = 1): Unit = mutex:
    owed.since(_ - count)
    written.broadcast()

  // An entry's file is written, from what is unpacked, and moved to its key with its record:
  // which says, beside what the entry's own record says, how long the file took to make, how
  // large it is, and whether it has atoms.
  def file(entry: Entry, step: Text, universe: Text, atoms: Liras.Atoms, replace: Boolean = false)
    ( using Environment )
  :   Unit =

    val target: Text = store
    val scratch: Text = t"$filing/${unique()}"
    val compiler: Text = Dotty.version
    val told: List[Text] = lines(entry, step, universe)
    owed.since(_ + 1)

    val work: () -> Unit = () =>
      try
        val began: Long = monotonic().long
        val part: Liras.Part = Liras.Part(universe, entry.classes, atoms)

        Liras.assemble(step, List(part), compiler, true) match
          case Liras.Made.File(data, opaque) =>
            val took: Long = (monotonic().long - began)/1000000L

            val more: List[Text] =
              List
                ( t"packing $took", t"packed ${data.length}",
                  t"atoms ${if opaque then t"no" else t"yes"}" )

            val kept: Boolean =
              Disk.replace(t"$scratch/$filed", data) && write(scratch, told + more) &&
                place(target, scratch, entry.key, replace).present

            if !kept then discard(scratch)

          case Liras.Made.Refused(_) =>
            ()

      catch case _: (Exception | StackOverflowError) => discard(scratch)
      finally paid()

    enqueue(work)

  // A directory which is whole is moved to its key, in one step, and where it is then is the
  // answer; or there is none, and it is where it was.
  def settle(directory: Text, key: Text, replace: Boolean)(using Environment): Optional[Text] =
    settle(store, directory, key, replace)

  def settle(base: Text, directory: Text, key: Text, replace: Boolean)(using Environment)
  :   Optional[Text] =

    place(base, directory, key, replace, t"$waiting/${unique()}")

  // The same, of a thread which has no environment to ask where anything is: what is moved
  // aside is moved beside what it was.
  private def place
    ( base: Text, directory: Text, key: Text, replace: Boolean, aside0: Optional[Text] = Unset )
  :   Optional[Text] =

    val target: Text = t"$base/$key"

    def move(from: Text, to: Text): Boolean = Disk.move(from, to)
    def there: Boolean = path(t"$target/$recorded").let(Filing.exists(_)).or(false)

    if move(directory, target) then target
    else if !there then Unset
    else if !replace then
      discard(directory)
      target
    else
      val aside: Text = aside0.or(t"$base/pending/${unique()}")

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
      List(t"key $key", t"artifact $name", t"made ${now().long}")

    if !path(t"$directory/$recorded").lay(false)(Filing.replace(_, lines.join(t"", t"\n", t"\n")))
    then Unset
    else settle(directory, key, replace)

  // Each file of an entry's artifact, copied to where the build's own tree has its artifacts.
  def deliver(entry: Text, to: Text): Boolean =
    val from: Text = t"$entry/artifact"
    beneath(from).all { file => copy(file, t"$to/${Filing.relative(from, file)}") }

  def size(file: Text): Long = Disk.size(file)

  // What was left in `pending` by a build which did not end: anything there for a day.
  def sweep()(using Environment): Unit =
    val limit: Long = now().long - 24L*60*60*1000

    List(waiting, filing).each: left =>
      Disk.children(left).each: directory =>
        if Disk.modified(directory).lay(false)(_ < limit) then discard(directory)

  // What the cache holds: how many entries are filed, and how many of them have no atoms; how
  // many bytes the files are, and how many what is unpacked of them is; and how long the
  // steps they are of took to compile, and their files to make.
  case class Measure
    ( entries: Int, opaque: Int, filed: Long, unpacked: Long, compiling: Long, packing: Long )

  private def bytes(directory: Text): Long =
    var total: Long = 0L
    Disk.beneath(directory).each { file => total += Disk.size(file) }
    total

  def measure()(using Environment): Measure =
    var entries: Int = 0
    var opaque: Int = 0
    var compiling: Long = 0L
    var packing: Long = 0L

    Disk.children(store).each: directory =>
      record(directory).let: fields =>
        if fields.defines(t"packed") then
          entries += 1
          if fields.at(t"atoms").or(t"yes") == t"no" then opaque += 1
          compiling += number(fields, t"millis")
          packing += number(fields, t"packing")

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
  // there is done to the entry. The copy is as old as the file and may be run if the file
  // may, which galilei's copy does not promise, so the JVM's own is asked for it.
  def copy(from: Text, to: Text): Boolean =
    try
      val target: jnf.Path = jnf.Paths.get(to.s).nn
      Disk.ensure(Disk.parent(to))

      jnf.Files.copy
        ( jnf.Paths.get(from.s).nn, target, jnf.StandardCopyOption.REPLACE_EXISTING,
          jnf.StandardCopyOption.COPY_ATTRIBUTES )

      true
    catch case _: Exception => false

  // Where a build's own tree says a step's output is: a link to the entry. Another build of
  // the same tree may be compiling against the link as it is put, so one which says the same
  // already is left as it is, which is the usual case; and one which says something else is
  // replaced by a new link, made beside it and moved onto it, so that the link is never
  // absent. (On macOS a path through a link may still not resolve for an instant as the
  // link is replaced, though the link is there throughout.)
  private val points: Atomic[Long] = Atomic(0L)

  def point(link: Text, target: Text): Unit =
    val current: Optional[Text] = Disk.aim(link)

    if current != target then
      if current.absent && Disk.exists(link) then discard(link)

      val beside: Text =
        t"${Disk.parent(link)}/.${Disk.name(link)}.${pyrocosm.Platform.pid}.${points.since(_ + 1L)}"

      if Disk.link(beside, target) && !Disk.move(beside, link) then Disk.unlink(beside)
