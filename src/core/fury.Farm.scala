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

import alphabets.hexLowerCase
import environments.javaBaseEnvironment
import probates.cancelProbate
import pyrocosm.{Blobs, Channel, Digests, Machine, Peer, Swarm, Tool}

import java.nio.file as jnf
import java.util.concurrent as juc

// Files as one, to be sent: a jar whose entries are in the order of their names and have no
// times, so that the same files are the same bytes, and have the same digest, wherever and
// whenever they are put together.
object Bundles:
  private def native(text: Text): jnf.Path = jnf.Paths.get(text.s).nn

  def pack(files: List[(Text, Data)]): Data =
    val sorted: java.util.TreeMap[String, Data] = java.util.TreeMap()
    files.each { (name, bytes) => sorted.put(name.s, bytes) }
    val bytes: java.io.ByteArrayOutputStream = java.io.ByteArrayOutputStream()
    val out: java.util.zip.ZipOutputStream = java.util.zip.ZipOutputStream(bytes)
    val names: java.util.Iterator[String] = sorted.keySet.nn.iterator.nn

    while names.hasNext do
      val name: String = names.next.nn
      val entry: java.util.zip.ZipEntry = java.util.zip.ZipEntry(name)
      entry.setTime(0L)
      out.putNextEntry(entry)
      out.write(Array.unsafeJvm(sorted.get(name).nn))
      out.closeEntry()

    out.close()
    Array.unsafeFrozen(bytes.toByteArray.nn)

  // Every file beneath a directory, each by its path from it.
  def tree(directory: Text): Optional[Data] =
    try
      val root: jnf.Path = native(directory)
      val found: java.util.ArrayList[(Text, Data)] = java.util.ArrayList()
      val walk: java.util.stream.Stream[jnf.Path] = jnf.Files.walk(root).nn

      try
        val paths: java.util.Iterator[jnf.Path] = walk.iterator.nn

        while paths.hasNext do
          val path: jnf.Path = paths.next.nn

          if jnf.Files.isRegularFile(path) then
            val name: Text = root.relativize(path).nn.toString.replace('\\', '/').nn.tt
            found.add((name, Array.unsafeFrozen(jnf.Files.readAllBytes(path).nn)))

      finally walk.close()

      val files: List[(Text, Data)] = List.build: files =>
        found.forEach { file => files.add(file.nn) }

      pack(files)

    catch case _: Exception => Unset

  // Each entry is written beneath `directory`, and nowhere else, whatever it is named.
  def unpack(data: Data, directory: Text): Boolean =
    try
      val root: jnf.Path = native(directory).toAbsolutePath.nn.normalize.nn
      val bytes: java.io.ByteArrayInputStream = java.io.ByteArrayInputStream(Array.unsafeJvm(data))
      val in: java.util.zip.ZipInputStream = java.util.zip.ZipInputStream(bytes)
      var entry: java.util.zip.ZipEntry | Null = in.getNextEntry
      var sound: Boolean = true

      while entry != null do
        val target: jnf.Path = root.resolve(entry.nn.getName).nn.normalize.nn

        if !target.startsWith(root) then sound = false
        else if !entry.nn.isDirectory then
          jnf.Files.createDirectories(target.getParent)
          jnf.Files.write(target, in.readAllBytes)

        entry = in.getNextEntry

      in.close()
      sound

    catch case _: Exception => false

// Steps compiled for this machine by another, and for another by this one. Every Fury daemon
// takes work (`Farm.service`, which a daemon always runs), on the port its node advertises to
// the swarm; and every daemon keeps a link to the Fury of each machine its own machine is
// linked to and may call. The machine which was invited cannot call the one which joined it,
// so a link is made by whichever end may, and either end asks the other along it.
//
// A build which is about to compile a step asks for somewhere to do it (`seat`): this
// machine, or a link, each in its turn. A step given to a link is compiled here after all if
// the other machine will not or cannot, if it is not heard from for `quiet`, or if the link is
// lost. Nothing a build shows says which it was.
object Farm:
  // How long an asker waits to hear of a step it has handed over, before it compiles it
  // itself; how often a worker says how far it has got, whether or not that has changed; and
  // how long a worker waits to be sent what it lacks.
  val quiet: Long = 20000L
  val tick: Long = 3000L
  val supply: Long = 600000L

  // How many steps a link is given at once, and how many a daemon compiles for others at once.
  val share: Int = 4
  def room: Int = (java.lang.Runtime.getRuntime.nn.availableProcessors/2).max(1)

  // What a step is made from, as its build knows it: each file where it is on this machine.
  // `resources` are each a file and where it is to be among the classes, and `pending` is
  // where what is made is to be put.
  case class Job
    ( key:       Text,
      step:      Text,
      universe:  Text,
      root:      Text,
      options:   List[Text],
      plugins:   List[Text],
      classpath: List[Text],
      scala:     List[Text],
      java:      List[Text],
      resources: List[(Text, Text)],
      stack:     Memory,
      javaStack: Memory,
      pending:   Text,
      work:      Double = 0.0 )

  // How a step which was handed over ended: what the compiler said, and for one which
  // compiled, what the worker's cache recorded of what it made, which is now in `pending`.
  case class Result(run: Dotty.Run, interface: Text, content: Text, macros: Boolean)

  private val served: juc.atomic.AtomicInteger = juc.atomic.AtomicInteger(0)
  private val turn: juc.atomic.AtomicInteger = juc.atomic.AtomicInteger(0)
  private val links: juc.ConcurrentHashMap[Text, Line] = juc.ConcurrentHashMap()
  private val dialling: juc.ConcurrentHashMap[Text, Boolean] = juc.ConcurrentHashMap()

  // A directory of classes as a jar in the store of blobs, by where it is: what is kept by
  // its key never changes, so it is bundled once.
  private val bundled: juc.ConcurrentHashMap[Text, Blobs.Entry] = juc.ConcurrentHashMap()

  private def path(text: Text): jnf.Path = jnf.Paths.get(text.s).nn
  private def uuid(): Text = java.util.UUID.randomUUID.toString.tt

  private def open: List[Line] = List.build: open =>
    links.values.nn.forEach { link => if link.nn.live then open.add(link.nn) }

  // Ends every link, each of which is made again if the machines still want it.
  def hangup(): Unit = open.each(_.close())

  // How many steps this machine would compile at once, by the schedule its builds keep.
  def capacity: Int = Scheduling.policy match
    case Scheduling.Policy.Learned      => Scheduling.best(Scheduling.Model.here)
    case Scheduling.Policy.Fixed(limit, _) => limit.min(java.lang.Runtime.getRuntime.nn.availableProcessors)

  // How many more steps the links would take now, by what each last said of itself.
  def vacancies: Int =
    var sum: Int = 0
    open.each { link => sum += link.vacant }
    sum

  // What a path of a classpath is known by, to say whether a machine has it: the key of the
  // step it was made by, where it is kept by one, and otherwise itself.
  private def token(file: Text): Text =
    val marker: Text = t"/fury/store/"
    val start: Int = file.s.indexOf(marker.s)

    if start < 0 then file else
      val rest: String = file.s.substring(start + marker.length).nn
      val end: Int = rest.indexOf('/')
      (if end < 0 then rest else rest.substring(0, end).nn).tt

  // How large a file is, or all the files of a directory, which is found once for each.
  private val weights: juc.ConcurrentHashMap[Text, java.lang.Long] = juc.ConcurrentHashMap()

  private def weight(file: Text): Long =
    weights.computeIfAbsent
      ( file,
        _ =>
          var sum: Long = 0L

          try
            val found: jnf.Path = path(file)

            if jnf.Files.isRegularFile(found) then sum = jnf.Files.size(found)
            else if jnf.Files.isDirectory(found) then
              val walk = jnf.Files.walk(found).nn
              try walk.forEach { each => if jnf.Files.isRegularFile(each) then sum += jnf.Files.size(each) }
              finally walk.close()
          catch case _: Exception => ()

          java.lang.Long.valueOf(sum) )
    . nn.longValue

  // Where a step of the learned schedule is compiled: on the link which would have it done
  // soonest, or here, where the answer is `Unset`. Here it takes its work at the rate this
  // machine would then compile at. On a link it takes what that link has been seen to take
  // for work of its size, and the time to send whatever of its classpath that machine has
  // not been sent and did not make: so a step tends to follow the steps it is compiled
  // against to the machine which made them. A link which says it is full is not asked, and
  // where this machine is full too the step waits here for its turn.
  def place(local: Boolean, work: Double, rate: Double, classpath: List[Text]): Optional[Line] =
    val here: Double = if local then work/rate.max(0.01) else Double.MaxValue
    var best: Optional[Line] = Unset
    var least: Double = here

    open.each: link =>
      if link.vacant > 0 then
        var lacking: Long = 0L
        classpath.each { file => if !link.holds(token(file)) then lacking += weight(file) }
        val cost: Double = link.cost(work, lacking)

        if cost < least then
          least = cost
          best = link

    best.let(_.active.incrementAndGet())
    best

  // How many more steps the links would take now.
  def spare: Int =
    var sum: Int = 0
    open.each { link => sum += (share - link.active.get).max(0) }
    sum

  // Where the next step is compiled: on a link, or, where the answer is `Unset`, here. Each
  // link with room has its turn, and so does this machine while `local` says it has room.
  def seat(local: Boolean): Optional[Line] =
    val free: List[Line] = open.filter(_.active.get < share)
    val seats: Int = free.count { _ => true } + (if local then 1 else 0)

    if free.nil then Unset else
      val chosen: Int = (turn.getAndIncrement & 0x7fffffff)%seats
      var index: Int = 0
      var found: Optional[Line] = Unset

      free.each: link =>
        if index == chosen then found = link
        index += 1

      found.let(_.active.incrementAndGet())
      found

  // ── a link ──────────────────────────────────────────────────────────────────────────────

  final class Line(val name: Text, session: Peer.Session[Handoff], store: Blobs.Store):
    val active: juc.atomic.AtomicInteger = juc.atomic.AtomicInteger(0)
    private val assembly: Blobs.Assembly = Blobs.Assembly(store)

    // What the other machine last said of itself: how many steps it is compiling, and how
    // many it would. Until it has said, it is taken to have room for `share`.
    private val busy: juc.atomic.AtomicInteger = juc.atomic.AtomicInteger(0)
    private val wide: juc.atomic.AtomicInteger = juc.atomic.AtomicInteger(share)
    def heard(active: Int, room: Int): Unit =
      busy.set(active)
      wide.set(room)

    // How many more steps it would take: what it says it has room for, less those it is
    // compiling, or those it has been given, which it may not yet have counted.
    def vacant: Int = (wide.get - busy.get.max(active.get)).max(0)

    // What it has of what steps are compiled against: each thing it was sent, and each it made.
    private val held: juc.ConcurrentHashMap[Text, java.lang.Boolean] = juc.ConcurrentHashMap()
    def holds(token: Text): Boolean = held.containsKey(token)
    def hold(token: Text): Unit = held.put(token, java.lang.Boolean.TRUE)

    // What has been learned of it: the seconds it takes for each second of work, and the
    // bytes it is sent in a second. Each is moved a part of the way to what was last seen.
    private val pace: juc.atomic.AtomicReference[java.lang.Double] = juc.atomic.AtomicReference(java.lang.Double.valueOf(1.0))
    private val speed: juc.atomic.AtomicReference[java.lang.Double] = juc.atomic.AtomicReference(java.lang.Double.valueOf(3.0e7))

    def cost(work: Double, lacking: Long): Double =
      0.3 + work*pace.get.nn.doubleValue + lacking/speed.get.nn.doubleValue

    def learn(work: Double, seconds: Double, sent: Long, sending: Double): Unit =
      if work >= 1.0 && seconds > sending then
        val seen: Double = ((seconds - sending)/work).max(0.2).min(10.0)
        pace.set(java.lang.Double.valueOf(pace.get.nn.doubleValue + 0.2*(seen - pace.get.nn.doubleValue)))

      if sent > 1000000L && sending > 0.02 then
        val seen: Double = sent/sending
        speed.set(java.lang.Double.valueOf(speed.get.nn.doubleValue + 0.3*(seen - speed.get.nn.doubleValue)))

    def described: Text = s"pace ${pace.get} speed ${speed.get} busy ${busy.get} room ${wide.get}".tt
    private val waiting: juc.ConcurrentHashMap[Text, juc.LinkedBlockingQueue[Handoff]] = juc.ConcurrentHashMap()

    private val ended: juc.atomic.AtomicBoolean = juc.atomic.AtomicBoolean(false)
    def live: Boolean = !ended.get
    def blobs: Blobs.Store = store

    def send(message: Handoff): Boolean =
      try
        session.send(message)
        true
      catch case _: Exception =>
        close()
        false

    // A blob is sent whole before another is begun, so that two steps which lack the same one
    // do not have its chunks arrive among each other's.
    def ship(digest: Text, data: Data): Boolean = synchronized:
      try
        Blobs.chunks(data).each: (offset, chunk) =>
          session.send(Handoff.Blob(digest, offset, offset + chunk.length >= data.length), chunk)

        true
      catch case _: Exception =>
        close()
        false

    // What is said of a step from now on is put where whoever is waiting for it will find it.
    def await(id: Text): juc.LinkedBlockingQueue[Handoff] =
      val queue: juc.LinkedBlockingQueue[Handoff] = juc.LinkedBlockingQueue()
      waiting.put(id, queue)
      queue

    def forget(id: Text): Unit = waiting.remove(id)

    // A link which is lost tells everyone waiting on it, once.
    def close(): Unit =
      if !ended.getAndSet(true) then
        try session.close() catch case _: Exception => ()

        waiting.forEach: (id, queue) =>
          queue.nn.offer(Handoff.Unmade(id.nn, t"the link was lost"))

    // Reads the link until it ends. A step which is offered is served on a task of its own.
    def pump()(using Monitor): Unit =
      try
        while live do
          session.receive() match
            case Channel.Frame.Message(Handoff.Blob(digest, _, last)) =>
              session.receive() match
                case Channel.Frame.Raw(data) => assembly.receive(digest, data, last)
                case _                       => close()

            case Channel.Frame.Message(offer: Handoff.Offer) =>
              val queue: juc.LinkedBlockingQueue[Handoff] = await(offer.id)
              val link: Line = this

              val task: Task[Unit] =
                scala.caps.unsafe.unsafeAssumePure:
                  async:
                    try serve(link, offer, queue) finally forget(offer.id)

            case Channel.Frame.Message(Handoff.Beat) =>
              ()

            case Channel.Frame.Message(Handoff.Load(active, room)) =>
              heard(active, room)

            case Channel.Frame.Message(message) =>
              Handoff.id(message).let: id =>
                Optional(waiting.get(id)).let(_.offer(message))

            case Channel.Frame.Closed =>
              close()

            case _ =>
              ()

      catch case _: Exception => ()
      finally close()

  // ── asking ──────────────────────────────────────────────────────────────────────────────

  private def note(notice: Compiler.Notice, root: Text): Handoff.Note =
    val importance: Int = notice.importance match
      case Compiler.Importance.Info    => 0
      case Compiler.Importance.Warning => 1
      case Compiler.Importance.Error   => 2

    val prefix: Text = t"$root/"
    val file: Text = if notice.file.starts(prefix) then notice.file.skip(prefix.length) else notice.file

    // A span is one number, which is how it travels.
    val span: Long = notice.span.lay(0L)(_.asInstanceOf[Long])

    Handoff.Note
      ( importance, file, notice.message, notice.span.present, span, notice.markup.or(t""),
        notice.code.lay(t"")(_.text) )

  private def notice(note: Handoff.Note, root: Text): Compiler.Notice =
    val importance: Compiler.Importance =
      if note.importance == 0 then Compiler.Importance.Info
      else if note.importance == 1 then Compiler.Importance.Warning
      else Compiler.Importance.Error

    val file: Text = if note.file.starts(t"/") || note.file == t"" then note.file else t"$root/${note.file}"
    val span: Optional[Span] = if note.spanned then note.span.asInstanceOf[Span] else Unset
    val code: Optional[fulminate.Bolt] = if note.code == t"" then Unset else safely(fulminate.Bolt.parse(note.code))

    Compiler.Notice
      ( importance, file, note.message, span, if note.markup == t"" then Unset else note.markup, code )

  private def relative(root: Text, file: Text): Text =
    val prefix: Text = t"$root/"
    if file.starts(prefix) then file.skip(prefix.length) else file.skip(1)

  // A file or a directory as a blob: a file is what it is, and a directory is its files as
  // one jar, which is kept among the blobs so that it need not be made again to be sent.
  private def blob(link: Line, file: Text): Optional[Blobs.Entry] =
    try
      if jnf.Files.isDirectory(path(file)) then
        Optional(bundled.get(file)).or:
          Bundles.tree(file).let: data =>
            val digest: Text = Blobs.digest(data)
            link.blobs.put(digest, data)
            val entry: Blobs.Entry = Blobs.Entry(digest, true, file)
            if file.contains(t"/fury/store/") then bundled.put(file, entry)
            entry

      else if jnf.Files.isRegularFile(path(file)) then Blobs.Entry(Caching.digest(file), false, file)
      else Unset

    catch case _: Exception => Unset

  private def bytes(link: Line, entry: Blobs.Entry): Optional[Data] =
    try
      if entry.directory then link.blobs.get(entry.digest)
      else Array.unsafeFrozen(jnf.Files.readAllBytes(path(entry.name)).nn)
    catch case _: Exception => Unset

  // Hands a step to a link, and waits for it. `Unset` is the answer whenever the step is
  // still to be compiled, for whatever reason: the link's seat is given back either way.
  def compile(link: Line, job: Job)(progress: Compiler.Progress -> Unit): Optional[Result] =
    val id: Text = uuid()
    val queue: juc.LinkedBlockingQueue[Handoff] = link.await(id)
    val began: Long = java.lang.System.nanoTime
    val sent: juc.atomic.AtomicLong = juc.atomic.AtomicLong(0L)
    val sending: juc.atomic.AtomicLong = juc.atomic.AtomicLong(0L)

    // What the link took is learned from, and it is recorded beside what the builds record.
    def account(how: Text): Unit =
      val seconds: Double = (java.lang.System.nanoTime - began)/1.0e9
      if how == t"made" then link.learn(job.work, seconds, sent.get, sending.get/1.0e9)

      Telemetry.event:
        s"handoff\t${job.step}\t${link.name}\t$how\t${job.work}\t$seconds\t${sent.get}\t${sending.get/1.0e9}\t${link.described}".tt

    def abandon(): Optional[Result] =
      link.send(Handoff.Cancel(id))
      Unset

    try
      val files: List[(Text, Data)] =
        (job.scala + job.java + job.resources.map(_(0))).map: file =>
          (relative(job.root, file), Array.unsafeFrozen(jnf.Files.readAllBytes(path(file)).nn))

      val inputs: Data = Bundles.pack(files)
      val bundle: Blobs.Entry = Blobs.Entry(Blobs.digest(inputs), true, t"inputs")
      val classpath: List[Optional[Blobs.Entry]] = job.classpath.map(blob(link, _))
      val plugins: List[Optional[Blobs.Entry]] = job.plugins.map(blob(link, _))

      if classpath.exists(_.absent) || plugins.exists(_.absent) then Unset else
        val entries: List[Blobs.Entry] = classpath.bind(_.lay(List[Blobs.Entry]())(List(_)))
        val added: List[Blobs.Entry] = plugins.bind(_.lay(List[Blobs.Entry]())(List(_)))

        val offer: Handoff =
          Handoff.Offer
            ( id, job.key, job.step, job.universe, Dotty.version, job.options, entries, added,
              bundle, job.scala.map(relative(job.root, _)), job.java.map(relative(job.root, _)),
              job.resources.map { (file, to) => Handoff.Placed(relative(job.root, file), to) },
              job.stack.long, job.javaStack.long )

        def shipped(digest: Text, data: Data): Boolean =
          val start: Long = java.lang.System.nanoTime
          val done: Boolean = link.ship(digest, data)
          sending.addAndGet(java.lang.System.nanoTime - start)
          sent.addAndGet(data.length.toLong)
          done

        def supplied(digests: List[Text]): Boolean =
          digests.all: digest =>
            if digest == bundle.digest then shipped(digest, inputs)
            else (entries + added).seek(_.digest == digest).let(bytes(link, _)).lay(false): data =>
              shipped(digest, data)

        def made(made: Handoff.Made): Optional[Result] =
          link.blobs.get(made.output.digest).let: data =>
            val classes: Text = t"${job.pending}/classes"

            if !Bundles.unpack(data, classes) || Caching.content(classes) != made.content then Unset
            else
              val run: Dotty.Run =
                Dotty.Run(Compiler.Result.Success, made.notes.map(notice(_, job.root)), made.millis)

              Result(run, made.interface, made.content, made.macros)

        def hear(): Optional[Result] =
          queue.poll(quiet, juc.TimeUnit.MILLISECONDS) match
            case null =>
              // A machine which says nothing is not given the next step either.
              link.close()
              Unset

            case Handoff.Need(_, digests) =>
              if supplied(digests) && link.send(Handoff.Start(id)) then
                // It now has everything the step is compiled against.
                (job.classpath + job.plugins).each { file => link.hold(token(file)) }
                hear()
              else abandon()

            case Handoff.Progress(_, permille, stage) =>
              progress(Compiler.Progress(permille/1000.0, stage))
              hear()

            case message: Handoff.Made =>
              val result: Optional[Result] = made(message)

              // What it made it has, by the key it was made for.
              if result.present then link.hold(job.key)
              account(if result.present then t"made" else t"unreadable")
              result

            // A compiler which fails says why. One which is said to have failed and to have
            // said nothing did not fail at the step: the step is compiled here, as one
            // which the other machine could not compile is.
            case Handoff.Failed(_, notes, millis) =>
              account(if notes.nil then t"failed-silent" else t"failed")

              if notes.nil then Unset
              else Result(Dotty.Run(Compiler.Result.Failure, notes.map(notice(_, job.root)), millis), t"", t"", false)

            case Handoff.Unmade(_, reason) =>
              account(t"unmade: $reason")
              Unset

            case _ =>
              Unset

        if link.send(offer) then hear() else Unset

    catch case _: Exception => abandon()

    finally
      link.forget(id)
      link.active.decrementAndGet()

  // ── serving ─────────────────────────────────────────────────────────────────────────────

  // One step, compiled for the other end of a link, as this machine would compile it for
  // itself: into a directory which nothing reads, and from there to its key, so that it is
  // kept here too, for whoever asks next.
  private def serve(link: Line, offer: Handoff.Offer, queue: juc.LinkedBlockingQueue[Handoff])
    ( using Monitor )
  :   Unit =

    val id: Text = offer.id
    def unmade(reason: Text): Unit = link.send(Handoff.Unmade(id, reason))

    // What is kept is sent as it is: its classes as one jar, and what was recorded of them.
    def reply(entry: Caching.Entry, notes: List[Handoff.Note], millis: Long): Unit =
      Bundles.tree(entry.classes).lay(unmade(t"what was made could not be read")): data =>
        val digest: Text = Blobs.digest(data)

        // What was made is kept as it is sent, so that a step compiled against it, which
        // is offered next, need not have it sent back.
        link.blobs.put(digest, data)

        if link.ship(digest, data) then
          link.send:
            Handoff.Made
              ( id, Blobs.Entry(digest, true, t"classes"), entry.interface, entry.content,
                entry.macros, entry.sources, notes, millis )

    def compiled(): Unit =
      val all: List[Blobs.Entry] = offer.inputs :: (offer.classpath + offer.plugins)
      link.send(Handoff.Need(id, link.blobs.missing(all.map(_.digest).distinct)))

      val started: Boolean = queue.poll(supply, juc.TimeUnit.MILLISECONDS) match
        case Handoff.Start(_) => true
        case _                => false

      if !started then unmade(t"what it lacked was not sent")
      else if !link.blobs.missing(all.map(_.digest)).nil then unmade(t"what it lacked did not arrive")
      else Caching.pending().lay(unmade(t"it has nowhere to compile")): pending =>
        Caching.pending().lay(unmade(t"it has nowhere to compile")): scratch =>
          try
            val root: Text = t"$scratch/root"
            val classes: Text = t"$pending/classes"
            val sound: Boolean = link.blobs.get(offer.inputs.digest).lay(false)(Bundles.unpack(_, root))

            if !sound then
              Caching.discard(pending)
              unmade(t"its sources could not be laid out")
            else
              offer.resources.each: placed =>
                val target: jnf.Path = path(t"$classes/${placed.to}")
                jnf.Files.createDirectories(target.getParent)
                jnf.Files.copy(path(t"$root/${placed.from}"), target, jnf.StandardCopyOption.REPLACE_EXISTING)

              def texts(files: List[Text]): Map[Text, Text] = Map.build: texts =>
                files.each: file =>
                  texts(t"$root/$file") = String(jnf.Files.readAllBytes(path(t"$root/$file")), "UTF-8").tt

              val entries: List[Text] = offer.classpath.map { entry => link.blobs.path(entry.digest).encode }

              val options: List[Text] =
                offer.options + offer.plugins.map { plugin => t"-Xplugin:${link.blobs.path(plugin.digest).encode}" } +
                  List(t"-sourceroot", root)

              // How far the compiler has got is said when it changes, and again every few
              // seconds whether it has or not, so that the asker knows the step is alive.
              val latest: juc.atomic.AtomicReference[Handoff] =
                juc.atomic.AtomicReference(Handoff.Progress(id, 0, t""))

              val told: Compiler.Progress -> Unit =
                scala.caps.unsafe.unsafeAssumePure: (progress: Compiler.Progress) =>
                  val permille: Int = (progress.complete*1000).toInt.max(0).min(1000)
                  val next: Handoff = Handoff.Progress(id, permille, progress.stage)

                  if latest.getAndSet(next) != next then link.send(next)

              val done: juc.atomic.AtomicBoolean = juc.atomic.AtomicBoolean(false)

              val ticker: Task[Unit] =
                scala.caps.unsafe.unsafeAssumePure:
                  async:
                    while !done.get && link.live do
                      snooze(tick.toDouble/1000.0*Second)
                      if !done.get then link.send(latest.get.nn)

              Scheduling.active.incrementAndGet()

              val run: Dotty.Run =
                try
                  unsafely(classes.as[Path on Linux]).pipe: target =>
                    Dotty.both
                      ( options, entries, texts(offer.scala + offer.java), texts(offer.java),
                        !offer.scala.nil, target, classes, Memory(offer.stack), Memory(offer.javaStack) )
                      ( told )
                finally
                  Scheduling.active.decrementAndGet()
                  done.set(true)

              val notes: List[Handoff.Note] = run.notices.map(note(_, root))

              run.result match
                case Compiler.Result.Success =>
                  val found = Caching.inspect(classes, entries, !offer.java.nil)
                  val interface: Text = found(0)
                  val atoms: Liras.Atoms = found(2).lay(Liras.Atoms.Opaque)(Liras.Atoms.Known(_))
                  val count: Int = (offer.scala + offer.java).count { _ => true }

                  val entry: Caching.Entry =
                    Caching.Entry
                      ( offer.key, pending, interface, Caching.content(classes),
                        Caching.macros(classes), count, notes.count { _ => true }, run.millis )

                  reply(Caching.commit(pending, entry, offer.step, offer.universe, false, atoms), notes, run.millis)

                case Compiler.Result.Failure =>
                  Caching.discard(pending)
                  link.send(Handoff.Failed(id, notes, run.millis))

                case Compiler.Result.Crash(_) =>
                  Caching.discard(pending)
                  unmade(t"its compiler crashed")

          finally Caching.discard(scratch)

    try
      if offer.compiler != Dotty.version then unmade(t"its compiler is ${Dotty.version}")
      else Caching.lookup(offer.key) match
        case entry: Caching.Entry =>
          reply(entry, Nil, entry.millis)

        case _ =>
          if Scheduling.paused.get then unmade(t"it is paused")
          else if served.incrementAndGet() > room.max(capacity) || Scheduling.active.get >= capacity then
            served.decrementAndGet()
            unmade(t"it is busy")
          else try compiled() finally served.decrementAndGet()

    catch case error: Exception => unmade(t"it failed: ${error.toString.tt}")

  // ── the daemon's part ───────────────────────────────────────────────────────────────────

  // A link, from when it is made until it ends.
  private def keep(name: Text, session: Peer.Session[Handoff])(using Monitor): Unit =
    Blobs.store.let: store =>
      val link: Line = new Line(name, session, store)
      links.put(name, link)

      // Each end says how busy it is, once a second, for as long as the link lasts.
      val teller: Task[Unit] =
        scala.caps.unsafe.unsafeAssumePure:
          async:
            while link.live do
              link.send(Handoff.Load(Scheduling.active.get, capacity))
              snooze(1.0*Second)

      try link.pump() finally links.remove(name, link)

  // A link is made to the Fury of each machine this one is linked to, may call, and has heard
  // of taking work: which is said by its node's advertisement, with the port it takes it on.
  private def dial()(using Monitor): Unit =
    Swarm.of(t"fury").let: swarm =>
      val heard: List[Text] = swarm.connections.filter(_.standing.heard.present).map(_.machine.name)
      val known: List[Machine] = Machine.resolve(List(Fury.userConfig, Machine.shared))

      known.filter { machine => heard.has(machine.name) }.each: machine =>
        val fingerprint: Text = machine.identity.let(_.serialize[Hex]).or(t"")

        val port: Optional[Int] =
          swarm.nodes().to[List].seek: advert =>
            advert.node.tool == t"fury" && advert.node.identity == fingerprint &&
              advert.services.exists(_.name == service.keyword)

          . let(_.services.seek(_.name == service.keyword)).let(_.port)

        port.let: port =>
          if !links.containsKey(machine.name) && dialling.putIfAbsent(machine.name, true) == null then
            val task: Task[Unit] =
              scala.caps.unsafe.unsafeAssumePure:
                async:
                  try call(machine.copy(port = port)) finally dialling.remove(machine.name)

  // Makes a link to the Fury of a machine, and keeps it until it ends.
  def call(machine: Machine)(using Monitor): Unit =
    Peer.exchange[Handoff, Unit](machine, t"fury", Fury.version, Handoff.codec, Handoff.port):
      session => keep(machine.name, session)

    ()

  // What takes the calls of other machines' Furies, each of which is a link from then on.
  def listener(identity: Peer.Identity, token: Text)(using Monitor): Peer.Listener[Handoff] =
    Peer.Listener[Handoff]
      ( t"fury", Fury.version, Handoff.codec, token, identity, Nil, () => Unset )
      ( session => keep(t"${session.peer.identity.hostname}:${uuid()}", session) )

  // The service: a listener for the Fury of another machine, and the making of links to
  // those this machine may call. It is run by every daemon, since a swarm is of use only if
  // its machines take each other's work.
  val service: Tool.Service = new Tool.Service:
    def keyword: Text = t"work"
    def portKeyword: Text = fury.ui.WorkPort.setting.name
    def port: Int = fury.ui.WorkPort.default
    override def always: Boolean = true

    // The port is a setting like any other, with a flag, `--work-port`, which the daemon is
    // started with by the command that starts it; `work-port` in a configuration is for
    // every daemon.
    override def declared: List[Setting of Text] = List(fury.ui.WorkPort.setting)

    @scala.caps.unsafe.untrackedCaptures
    @volatile
    private var listener: Optional[Peer.Listener[Handoff]] = Unset

    private val stopped: juc.atomic.AtomicBoolean = juc.atomic.AtomicBoolean(false)

    def serve(port: Int, settings: Text => Optional[Text])(using monitor: Monitor, probate: Probate)
    :   Unit =

      safely(Peer.identity).let: identity =>
        Peer.token.let: token =>
          val made: Peer.Listener[Handoff] = Farm.listener(identity, token)

          listener = made

          val dialler: Task[Unit] =
            scala.caps.unsafe.unsafeAssumePure:
              async:
                while !stopped.get do
                  try dial() catch case _: Exception => ()
                  snooze(5.0*Second)

          made.serve(port)

    def stop(): Unit =
      stopped.set(true)
      listener.let(_.stop())
