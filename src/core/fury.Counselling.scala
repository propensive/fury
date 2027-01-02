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

import java.util.concurrent as juc
import java.util.concurrent.atomic as juca

import soundness.*

import pyrocosm.{Block, Counsel, Counsels, Finding, Findings, Grade, Gravity, Interest}
import pyrocosm.{LspService, TerminalRenderer, Tone}

// Fury's part in the language server (doc/lsp.md §2 to §4), which every daemon of Fury runs
// from its start: it links to the machine's hub, where the front is, says what a source is
// compiled with when the front asks, which is when an editor opens one, and compiles what
// is saved and says what the compiler said of it. It is asked nothing of Scala, and heeds
// nothing of what is typed.
//
// What it says a source is compiled with is `Configuring`'s, for which nothing is built; so
// a source whose module's dependencies are not built yet has a configuration which is not
// ready, and is given another when something has built them. When a build ends here, or a
// build file it has spoken of is written, it says that configurations should be asked for
// again, and the front asks for each document which is open.
//
// A source whose module is not ready has what the module is compiled against built
// (`Headless`), from disk, as soon as it is asked about: the modules it needs, and not the
// module, whose own sources may not compile and are not what is wanted. When the build
// ends, however it ends, the front is told to ask again. Where what the module needs is
// all there and it is still not ready, something of its own is missing which only a build
// of it has: a file from beyond the build which it alone takes, or a plugin's jar; then
// the module is built. A build which did not make the module ready is not begun again
// until something it would read has been written, so that what cannot be built is not
// built without end.
//
// A source which is saved has its module built, from disk (§4); and so has one which is
// asked about, if its module has been built before and something it is built from has been
// written since it was last built here, so that an editor which opens a module that is
// already built is shown what its compiler had to say. A save while such a build is being
// carried out stops it, since what it would say is of a text which is no longer on disk,
// and the module is built again when it has stopped: to stop a build is to withdraw its own
// want of each step, and a step which another build wants goes on (`Underway`).
//
// What a compiler said is every build's to tell its watch (`Builds.Watch.hear`), whoever
// began it: of each step which was compiled, or was compiled before and is kept with what
// was said of it then (`Caching.Entry.said`), each source with the digest of it as it was
// read, and each notice. It is gathered here from every build of this daemon, kept by
// source, and published for each source an editor has open: a slice of the grade `full`,
// for every session, of the text of that digest, which is the saved text as the front
// knows it. A source which is opened later is published then.
//
// A build which is begun here is said to the front as work which is under way (`Activity`):
// what it is of, how far it has got and the step it is on, as often as either changes, and
// that it is over when it is.
//
// **Not yet.** The build at a save is of the saved source's module, and not of every module
// the `editor` block shows: what depends on it is built when a source of it is asked about
// again, which it is when the build ends. The build which replaces one that was stopped
// claims nothing before the old one leaves, so a step they would share is stopped and
// started again. A source which is written by something other than an editor is not seen
// until one is saved or asked about. A notice's markup, the other places it concerns and
// how it may be mended are not published; nor is a notice which names no source.
object Counselling:
  // How often it is looked at whether a configuration may have changed, in milliseconds.
  val interval: Long = 1000L

  // And how often while a build which was begun here is being carried out, so that how far
  // it has got, and what its compilers have said, is said as it gets there.
  val brisk: Long = 200L

  // How long it is between looks at whether what a build would read has been written, in
  // milliseconds: that is to ask when each source was written, which is more to ask.
  val patience: Long = 5000L

  // A build which was begun for a module: the name the front knows its progress by and what
  // it is said to be; whether it is still being carried out; how far it has got, in
  // thousandths, and the step it is on, where either is known; and that whoever began it
  // no longer wants it.
  abstract class Begun:
    def token: Text
    def title: Text
    def running: Boolean
    def permille: Optional[Int]
    def stage: Text
    def stop(): Unit

  // A module a build was begun for: a source of it, the build, and what that build had to
  // read, as it was when the build began and as it was when it was last looked at. `told`
  // is what was last said of how far the build had got, and `again` a source of the module
  // which was saved while the build was being carried out, for which it is to be built
  // again.
  private final class Attended(val path: Text, val begun: Begun, val state: Text):
    val seen: juca.AtomicReference[Text] = juca.AtomicReference(state)
    val over: juca.AtomicBoolean = juca.AtomicBoolean(false)
    val told: juca.AtomicReference[Text] = juca.AtomicReference(t"")
    val again: juca.AtomicReference[Text] = juca.AtomicReference(t"")

  // What a compiler last said of a source, and the digest of the source as it then was.
  private case class Said(digest: Text, findings: Findings)

  // What the front is given of a source: Fury's own account of it, for a session's document.
  def said(session: Text, path: Text, found: Configuring.Configuration): Counsel.Configured =
    Counsel.Configured
      ( session, path, found.build, found.module, found.universe, found.compiler,
        found.release, found.options, found.classpath, found.sources, found.output,
        found.ready, found.stamp )

  // What is built for a module which is not ready: the modules it is compiled against, while
  // something of theirs is not there; and the module itself once they are all there, since
  // only a build of it fetches what it alone takes from beyond the build, and packs its
  // plugins.
  def targets(found: Configuring.Configuration): List[Text] =
    if found.unbuilt && !found.needs.nil then found.needs else List(found.module)

  // A notice as the front is told it (§4 point 4): how grave it is, its message and its
  // code, and where it is in the source as the compiler read it. A span is of lines and
  // columns, each from nothing, and its end is the column after its last; or of an offset
  // and a length. The front takes lines and columns from one, and the end as the column
  // after the last.
  def finding(notice: Compiler.Notice): Finding =
    val gravity: Gravity = notice.importance match
      case Compiler.Importance.Info    => Gravity.Information
      case Compiler.Importance.Warning => Gravity.Warning
      case Compiler.Importance.Error   => Gravity.Error

    val span: Optional[Span] = notice.span
    val start: Optional[Int] = span.let(_.offset).let(_.n0)

    Finding
      ( gravity   = gravity,
        message   = notice.message,
        start     = start,
        end       = start.let { start => start + span.let(_.length).or(0) },
        line      = span.let(_.startLine).let(_.n1),
        column    = span.let(_.startColumn).let(_.n1),
        endLine   = span.let(_.endLine).let(_.n1),
        endColumn = span.let(_.endColumn).let(_.n1),
        code      = notice.code.let(_.text) )

  // What is wrong with a build file as the front is told it: a problem which keeps it from
  // being read, or a finding of the lint, with its message as plain words, and where it is,
  // which is a line and a column, each from one.
  def finding(problem: Block.Diagnostic): Finding =
    import pyrocosm.standardRendering.given

    val gravity: Gravity = problem.tone match
      case Tone.Failure => Gravity.Error
      case Tone.Warning => Gravity.Warning
      case _            => Gravity.Information

    Finding
      ( gravity = gravity,
        message = TerminalRenderer().plain(problem.message, 10000).trim,
        line    = problem.location.let(_.line),
        column  = problem.location.let(_.column),
        code    = problem.code.let(_.text) )

  // What an editor is alerted with when a build file cannot be built from: the first thing
  // which is wrong with it, where it is, and how many more there are.
  def alert(file: Text, wrong: List[Finding]): Optional[Text] = wrong match
    case first :: more =>
      val place: Text = first.line.lay(file): line => t"$file:$line"
      val others: Text = if more.nil then t"" else t" (and ${more.count(_ => true)} more)"
      t"Fury cannot build from $place: ${first.message}$others"

    case Nil =>
      Unset

  // What a module is known by among those a build was begun for.
  private def key(found: Configuring.Configuration): Text =
    t"${found.build}\n${found.module}\n${found.universe}"

  // When a file was last written, or nothing if it is not there.
  private def written(file: Text): Long =
    try java.nio.file.Files.getLastModifiedTime(java.nio.file.Path.of(file.s)).nn.toMillis
    catch case _: Exception => 0L

  // How many builds have ended in this daemon.
  private def ended: Int = Builds.all.count(!_.running)

  class Counsellor(release: Text) extends LspService(t"fury", release):
    // The build files it has spoken of, each with when it was written as it was read.
    private val spoken: juc.ConcurrentHashMap[Text, java.lang.Long] = juc.ConcurrentHashMap()
    private val watching: juca.AtomicBoolean = juca.AtomicBoolean(false)

    // The build files whose problems have been said, each for a session, with when it was
    // written as it was read.
    private val surveyed: juc.ConcurrentHashMap[Text, java.lang.Long] = juc.ConcurrentHashMap()
    private val troubled: juc.ConcurrentHashMap[Text, java.lang.Boolean] = juc.ConcurrentHashMap()

    // The modules which were not ready when last asked about, and those which were built
    // for what their compiler would say, each by build file, module and universe; and of
    // the second, what each was last seen to be built from, and when.
    private val wanting: juc.ConcurrentHashMap[Text, Attended] = juc.ConcurrentHashMap()
    private val compiling: juc.ConcurrentHashMap[Text, Attended] = juc.ConcurrentHashMap()
    private val glimpses: juc.ConcurrentHashMap[Text, (Long, Text)] = juc.ConcurrentHashMap()

    // The modules a source of which was saved while they were not ready, which are built
    // when they are; and the sources which have been saved and are not yet attended to.
    private val owed: juc.ConcurrentHashMap[Text, Text] = juc.ConcurrentHashMap()
    private val saves: juc.LinkedBlockingQueue[Text] = juc.LinkedBlockingQueue()

    // The sources an editor has open, each by its session and its path; what was last said
    // of each source a build of this daemon compiled; and how far each build's watch has
    // been gathered from, with the steps of it which have been.
    private val shown: juc.ConcurrentHashMap[Text, Text] = juc.ConcurrentHashMap()
    private val sayings: juc.ConcurrentHashMap[Text, Said] = juc.ConcurrentHashMap()
    private val gathered: juc.ConcurrentHashMap[Text, java.lang.Long] = juc.ConcurrentHashMap()
    private val taken: juc.ConcurrentHashMap[Text, java.lang.Boolean] = juc.ConcurrentHashMap()

    def launcher: List[Text] = List(t"fury", t"about")

    // It says what a Scala source is compiled with; and it is told when one is opened,
    // saved and closed, of which it heeds nothing that is typed.
    def interests: List[Interest] =
      List
        ( Interest(Counsels.configuration, t"primary", List(t"scala"), Nil, false, 100),
          Interest(t"textDocument/didSave", t"observer", List(t"scala"), Nil, false, 0) )

    // How long it is between looks at what a build would read.
    protected def scanning: Long = patience

    // A build of `modules` is begun for a module, as the daemon builds for a caller which is
    // not at a terminal.
    protected def begin(found: Configuring.Configuration, modules: List[Text]): Begun =
      val launch: Headless.Launch =
        Headless.launch(Disk.parent(found.build), modules, found.universe, false)

      val named: Text =
        if modules == List(found.module) then found.module else t"what ${found.module} needs"

      // The build is watched once it has a plan, which is a moment after it is launched.
      def watched: Optional[Builds.Watch] = launch.asking.watches match
        case watch :: _ => watch
        case _          => Unset

      new Begun:
        def token: Text = t"fury/${launch.id}"
        def title: Text = t"Building $named"
        def running: Boolean = launch.running
        def permille: Optional[Int] = watched.let(_.fraction*1000.0).let(_.toInt)
        def stop(): Unit = Headless.cancel(launch.id).unit

        def stage: Text = watched.lay(t""): watch =>
          watch.standing(Builds.Standing.Compiling) match
            case step :: _ => step
            case _         => t""

    // What a build of the module of a source would read of what the module needs; and what
    // a build of the module itself would read.
    protected def state(path: Text): Text =
      import environments.javaBaseEnvironment

      val read: Optional[Text] = try Configuring.state(path) catch case _: Exception => Unset
      read.or(t"")

    protected def whole(path: Text): Text =
      import environments.javaBaseEnvironment

      val read: Optional[Text] = try Configuring.whole(path) catch case _: Exception => Unset
      read.or(t"")

    // What a module which is not ready is compiled against is built, unless a build for it
    // is being carried out, or one of the same modules has ended and nothing it would read
    // has been written since.
    private def provide(path: Text, found: Configuring.Configuration): Unit =
      val modules: List[Text] = targets(found)
      val now: Text = t"${state(path)} ${modules.join(t" ")}"

      def begun(): Attended =
        val wanted: Attended = Attended(path, begin(found, modules), now)
        tell(wanted)
        wanted

      def next(before: Attended | Null): Attended =
        if before == null then begun()
        else if !before.begun.running && before.state != now then begun()
        else before

      wanting.compute(key(found), (_, before) => next(before)).unit

    // What a module would be built from, as it was last seen: which is looked at again if
    // it is to be `fresh`, or was last looked at a second ago, since it is to ask when each
    // of its sources was written.
    private def glimpse(name: Text, path: Text, fresh: Boolean): Text =
      val now: Long = java.lang.System.currentTimeMillis
      val before: (Long, Text) | Null = glimpses.get(name)

      if !fresh && before != null && now - before(0) < interval then before(1) else
        val read: Text = whole(path)
        glimpses.put(name, (now, read))
        read

    // A module which is ready is built, for what its compiler has to say: when a source of
    // it has been saved, or was while it was not ready; and when it has been built before,
    // so that nothing is compiled for an editor which only opens a source. It is built once
    // for what it would be built from. A build of an earlier text which is still being
    // carried out is stopped, and the module built again when it has stopped.
    private def compile(path: Text, found: Configuring.Configuration, saved: Boolean): Unit =
      val name: Text = key(found)
      val owing: Boolean = owed.remove(name) != null

      if saved || owing || Disk.exists(found.output) then
        val now: Text = t"${found.classpath.join(t":")} ${glimpse(name, path, saved || owing)}"

        def begun(): Attended =
          val built: Attended = Attended(path, begin(found, List(found.module)), now)
          tell(built)
          built

        def next(before: Attended | Null): Attended =
          if before == null then begun()
          else if before.state == now then before
          else if !before.begun.running then begun()
          else
            before.again.set(path)
            before.begun.stop()
            before

        compiling.compute(name, (_, before) => next(before)).unit

    // A source has been saved: its module is built, or what its module needs is, and the
    // module when that is there.
    private def attend(path: Text): Unit =
      import environments.javaBaseEnvironment

      val found: Optional[Configuring.Configuration] =
        try Configuring.of(path) catch case _: Exception => Unset

      found.let: found =>
        if found.ready then compile(path, found, true) else
          owed.put(key(found), path)
          provide(path, found)

    // How far a build has got is said if it is not what was last said of it; and that it
    // is over, once.
    private def tell(attended: Attended): Unit =
      val begun: Begun = attended.begun

      if begun.running then
        val permille: Optional[Int] = begun.permille
        val stage: Text = begun.stage
        val now: Text = t"${permille.or(0)} $stage"

        if attended.told.getAndSet(now).nn != now
        then activity(begun.token, begun.title, permille, stage, false).unit

      else if attended.told.getAndSet(t"over").nn != t"over" then
        activity(begun.token, begun.title, 1000, t"", true).unit

    // What a compiler said of a step's sources is kept, each source's for itself, and
    // published for each an editor has open: of a source of which nothing is said, that
    // nothing is, if something was.
    private def take(heard: Builds.Heard): Unit =
      heard.sources.each: (file, digest) =>
        val findings: Findings = Findings(heard.notices.filter(_.file == file).map(finding(_)))

        val before: Said | Null =
          if findings.findings.nil then sayings.remove(file)
          else sayings.put(file, Said(digest, findings))

        if shown.containsValue(file) && (before != null || !findings.findings.nil)
        then publish(Unset, file, Grade.Full, Unset, digest, findings).unit

    // What the compilers of this daemon's builds have said since it was last gathered, the
    // oldest build first, so that what is kept of a source is the last that was said of it.
    private def gather(): Unit =
      val watches: List[Builds.Watch] = Builds.all

      watches.reverse.each: watch =>
        val revision: Long = watch.revision
        val before: java.lang.Long | Null = gathered.put(watch.id, java.lang.Long.valueOf(revision))

        if before == null || before.longValue != revision then
          watch.hearing.each: step =>
            if taken.putIfAbsent(t"${watch.id}\n$step", java.lang.Boolean.TRUE) == null
            then watch.heard(step).let(take(_))

      // What is kept of a build which is no longer kept is of no use.
      if gathered.size > 200 then
        val kept: Set[Text] = watches.map(_.id).to[Set]
        def of(step: Text): Text = step.keep(step.s.indexOf('\n').max(0))
        gathered.keySet.nn.removeIf: id => !kept.has(id.nn)
        taken.keySet.nn.removeIf: step => !kept.has(of(step.nn))
        ()

    // A document's events, each of which returns at once. A source which is opened is
    // published, if a compiler has said something of it; and one which is saved is built
    // by the thread which watches.
    override def opened(session: Text, path: Text, kind: Text, version: Int, text: Text): Unit =
      shown.put(t"$session\n$path", path)

      Optional(sayings.get(path)).let: said =>
        publish(Unset, path, Grade.Full, Unset, said.digest, said.findings)

      . unit

    override def closed(session: Text, path: Text): Unit = shown.remove(t"$session\n$path").unit

    override def saved(session: Text, path: Text, version: Int, digest: Text): Unit =
      saves.offer(path).unit

    override def parted(): Unit = shown.clear()

    // A source's configuration is said, and then the request is answered; a file of no
    // build, or of no module of its build, is one Fury knows nothing of. What a module
    // which is not ready is compiled against is then built; and a module which is ready
    // is, if it is to be (`compile`).
    override def ask(request: LspService.Request): Unit =
      import environments.javaBaseEnvironment

      if request.method != Counsels.configuration then request.fail(LspService.unknown).unit
      else
        survey(request.session, request.path)

        val found: Optional[Configuring.Configuration] =
          try Configuring.of(request.path) catch case _: Exception => Unset

        found.lay(request.fail(LspService.unknown).unit): found =>
          spoken.put(found.build, java.lang.Long.valueOf(written(found.build)))
          configure(said(request.session, request.path, found))
          request.answer()

          if !found.ready then provide(request.path, found) else
            wanting.remove(key(found))
            compile(request.path, found, false)

    // What is wrong with the build file of a source is said when the source is asked about,
    // once for a session and for the file as it was then written: its problems and the
    // lint's findings are published as the build file's own, which no editor need have
    // open; and an editor is alerted if any of them is an error, since nothing of the build
    // can then be built, and nothing would otherwise say why no source of it is typed. A
    // build file with nothing wrong is published only if something was, which takes that
    // away. One which cannot be read is spoken of, so that configurations are asked for
    // again when it is written.
    private def survey(session: Text, path: Text): Unit =
      try
        Buildfile.in(Disk.parent(path)).let: reading =>
          val file: Text = reading.file.encode
          val now: java.lang.Long = java.lang.Long.valueOf(written(file)).nn

          if surveyed.put(t"$session\n$file", now) != now then
            val all: List[Finding] = (reading.problems + reading.findings).map(finding(_))
            if reading.build.absent then spoken.put(file, now)

            if !all.nil || troubled.containsKey(file) then
              if all.nil then troubled.remove(file) else troubled.put(file, java.lang.Boolean.TRUE)
              publish(Unset, file, Grade.Full, Unset, Caching.digest(file), Findings(all))

            alert(file, all.filter(_.gravity == Gravity.Error)).let: message =>
              notice(t"error", message, true)
      catch case _: Exception => ()

    // Whether a build has ended since `builds` had, or a build file which was spoken of has
    // been written since, or a build which was begun here is over: what was said may then
    // no longer be so. And, when it is `thorough`, whether what a build which is over would
    // read has been written since: a module which is still not ready may then be built.
    private def stale(builds: Int, thorough: Boolean): Boolean =
      var changed: Boolean = ended != builds

      spoken.forEach: (file, before) =>
        val now: Long = written(file.nn)

        if now != before.nn.longValue then
          spoken.put(file.nn, java.lang.Long.valueOf(now))
          changed = true

      wanting.forEach: (_, module) =>
        val wanted: Attended = module.nn
        tell(wanted)

        if !wanted.over.get() then
          if !wanted.begun.running then
            wanted.over.set(true)
            changed = true
        else if thorough then
          val now: Text = state(wanted.path)

          if now != wanted.seen.get().nn then
            wanted.seen.set(now)
            changed = true

      compiling.forEach: (_, module) =>
        val built: Attended = module.nn
        tell(built)

        if !built.over.get() && !built.begun.running then
          built.over.set(true)
          changed = true

      changed

    // The modules whose build was stopped for a save, and has stopped, are built again.
    private def resume(): Unit =
      var paths: List[Text] = Nil

      compiling.forEach: (_, module) =>
        val built: Attended = module.nn

        if !built.begun.running then
          val path: Text = built.again.getAndSet(t"").nn
          if path != t"" then paths = path :: paths

      paths.each(attend(_))

    // Whether a build which was begun here is being carried out.
    private def busy: Boolean =
      var found: Boolean = false
      wanting.forEach: (_, module) => if module.nn.begun.running then found = true
      compiling.forEach: (_, module) => if module.nn.begun.running then found = true
      found

    // While there is a front, it is looked at each second whether what was said may have
    // changed, and the front is told if it may have; more often while a build which was
    // begun here is being carried out; and at once when a source is saved. What compilers
    // have said is gathered and published at each look.
    override def joined(): Unit =
      if watching.compareAndSet(false, true) then
        val watch: Thread = Thread(new Runnable:
          def run(): Unit =
            var builds: Int = ended
            var scanned: Long = java.lang.System.currentTimeMillis

            try
              while attached do
                val wait: Long = if busy then brisk else interval
                var saved: Text | Null = saves.poll(wait, juc.TimeUnit.MILLISECONDS)
                var paths: List[Text] = Nil

                while saved != null do
                  val path: Text = saved.nn
                  if !paths.has(path) then paths = path :: paths
                  saved = saves.poll()

                paths.each(attend(_))
                resume()
                gather()
                val now: Long = java.lang.System.currentTimeMillis
                val thorough: Boolean = now - scanned >= scanning
                if thorough then scanned = now

                if stale(builds, thorough) then
                  builds = ended
                  refresh(Counsels.configuration).unit

            finally
              wanting.clear()
              compiling.clear()
              watching.set(false))

        watch.setDaemon(true)
        watch.setName("fury-counselling")
        watch.start()

  // Its release is the tool's own, read as `Tool#version` reads it, since the tool is made
  // with the service.
  private def release: Text =
    pyrocosm.Resources.text(t"META-INF/pyrocosm/fury/version").let(_.trim).or(t"unknown")

  val service: Counsellor = Counsellor(release)
