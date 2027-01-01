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
import threads.platformThreads
import pyrocosm.{Attend, Block, Board, Boards, Digests, Filing, Manner, Notices}
import pyrocosm.{TerminalRenderer, Timing, Tool}
import pyrocosm.standardRendering.given

// The plan, carried out, for the JVM, Scala.js or Scala Native (`Backend`): each step's
// sources compiled against the output of the steps it includes, a step as soon as those it
// needs are done, and several at once; and then each artifact of the modules the build is of
// which is made from that universe (`Linking`).
//
// This is Fever's work (fury.md §4), done here until Fever can `compile`: the compiler is the
// one Fury itself was built with, which Anthology drives (`Dotty`), so a build file's own word about its compiler's
// version is not yet heeded. What a step takes from beyond the build is had only where that
// compiler's own distribution has it, which is most `scala-lang.org` coordinates; a step which
// needs anything else, or a generator, or a Java compiler, is not built, and nor is a step
// which needs it. A constituent of a toolchain which is from beyond the build, as a released
// compiler plugin is, is left out, and said to be. What a step made is kept by what it was
// made from (`Caching`), and a step whose like was made before is not compiled again.
//
// On a terminal the build runs behind a board (`pyrocosm.Board`), as Fuel's compile does: what
// each step's compiler says, as it ends, above a gauge for each step being compiled, of how far
// its compiler has got, and beneath those a gauge of the steps which are done. A step's gauge
// is there from when its compiler starts until a moment after it ends, so the band of gauges
// grows at once and shrinks slowly (`Band`). The same is printed once the board has closed,
// so that it is there to scroll back to. Where the input or the output is not a terminal there is no board,
// and each step is printed as it ends.
//
// A build is cancelled by leaving its board (Escape, Ctrl+C), by Ctrl+C where there is no
// board, or by `fury cancel` (`Halting`). No further step is then started, and each compiler
// the build was waiting on is told that the build no longer wants its step: one which nothing
// else wants is stopped, and whatever it had made is thrown away. The build waits a moment
// for them to stop, and no longer: a compiler which cannot be stopped, or which another
// build still wants, ends in its own time, and clears up after itself when it does.
object Construction:
  enum Verdict:
    case Compiled
      ( notices: List[Compiler.Notice], sources: Int, millis: Long, origin: Optional[Text] = Unset )

    case Failed(notices: List[Compiler.Notice], millis: Long, origin: Optional[Text] = Unset)
    case Crashed(trace: Optional[StackTrace])
    case Cancelled
    case Vacant
    case Reused(entry: Caching.Entry)
    case Obstructed(reasons: List[Text])
    case Unreached(need: Plan.Step)

    def done: Boolean = this match
      case Compiled(_, _, _, _) | Vacant | Reused(_) => true
      case _                                         => false


  // How long a build which was cancelled waits for its compilers to stop, in milliseconds.
  private val grace: Long = 2000L

  // What Fury asks of the compiler for its own sake, none of which changes anything that is
  // compiled: the code of each diagnostic, its message with its markup, and no colour. A
  // compiler colours its messages with escape sequences unless it is told not to, whoever is
  // to read them, and they would be in what is printed to a pipe and in a terse line; what is
  // coloured at a terminal is coloured from the markup, by whatever renders it.
  private val reporting: List[Text] =
    pyrocosm.ScalacOptions.reporting + List(t"-color:never")

  // What answers a coordinate from beyond the build, or nothing.
  private def supplied(include: Model.Dependency): Optional[List[Text]] =
    include.module.cut(t"/") match
      case t"scala-lang.org" :: artifact :: Nil =>
        Dotty.distribution.at(artifact).let(Dotty.jars(_)).let: found =>
          if found.nil then Unset else found

      case _ =>
        Unset

  // The notices as diagnostics, each with the lines of its source about it. Pyrocosm's
  // highlighter recurses once for each token of a file, which is more than an ordinary
  // thread's stack holds of a long one, so the work is given a thread with a deep stack; and
  // should that not be enough, the notices are shown without their sources.
  private def rendered(notices: List[Compiler.Notice], root: Text): List[Block] =
    given Threading = scala.caps.unsafe.unsafeDiscardUses(threads.stackThreads(512.mib))
    def plain: List[Block] = Notices.diagnostics(notices, _ => Unset, root)

    val work: () -> List[Block] = () =>
      try Notices.diagnostics(notices, path(_).let(Filing.text(_)), root)
      catch case _: (StackOverflowError | Exception) => plain

    // The thread is ended before the diagnostics are returned: not the caller's to account for.
    scala.caps.unsafe.unsafeDiscardUses(safely(supervise(async(work()).await()))).or(plain)

  private def distinct(entries: List[Text]): List[Text] =
    List.build: distinct =>
      val seen: Set[Text] = Set.build: seen =>
        entries.each: entry =>
          if !seen.has(entry) then
            seen.add(entry)
            distinct.add(entry)

  private def path(text: Text): Optional[Path on Linux] = safely(text.as[Path on Linux])

  // The files a glob names, beneath `root`: those of a directory with one ending
  // (`dir/*.scala`), everything beneath a directory (`dir/**`), or one file.
  def files(root: Text, glob: Text): List[Text] =
    val whole: Text = t"$root/$glob"

    if whole.ends(t"/**") then
      path(whole.skip(3, Rtl)).lay(List[Text]())(Filing.beneath(_).map(_.encode))
    else if whole.contains(t"/**/*") then
      // Every file beneath a directory which has one ending (`dir/**/*.java`).
      whole.cut(t"/**/*") match
        case directory :: ending :: Nil if !ending.contains(t"/") =>
          path(directory).lay(List[Text]())(Filing.beneath(_).map(_.encode).filter(_.ends(ending)))

        case _ =>
          Nil
    else whole.cut(t"/*") match
      case directory :: ending :: Nil if !ending.contains(t"/") =>
        path(directory).lay(List[Text]()): directory =>
          val prefix: Text = t"${directory.encode}/"

          Filing.beneath(directory).map(_.encode).filter: file =>
            file.ends(ending) && !file.skip(prefix.length).contains(t"/")

      case _ =>
        if path(whole).let(Filing.exists(_)).or(false) then List(whole) else Nil

  private def now(): Long = aviation.now().long

  // What the build has to say, in order: a line, what a compiler found, or the trace of one
  // which crashed. With no board each is printed as it comes; with one, each is shown on it,
  // and kept to be printed after it.
  //
  // All of it is on standard error, since it is how the build went and not what it made. What
  // a compiler found is printed as every Pyrocosm tool prints a report (`Fury.report`), in the
  // build's `manner`: each diagnostic with its lines of the source at a terminal, and as one
  // line, `src/Foo.scala:12:5: error: ↯/p.1.7 what is wrong`, to a pipe, an agent or a
  // workflow, which has an annotation for it too. A trace is no diagnostic, and a report
  // would print it as a result, on standard output; so it is printed here, plainly in a terse
  // report, where a line which is empty is left out as well.
  private enum Entry:
    case Line(text: Text)
    case Found(diagnostics: List[Block])
    case Trace(blocks: List[Block])

  private final class Journal(board: Optional[Board], columns: Int, manner: Manner)
    ( using Stdio, Environment ):

    private val kept: Atomic.Ref[List[Entry]] = Atomic.Ref(Nil)

    private def print(entry: Entry): Unit = entry match
      case Entry.Line(text) =>
        if text != t"" || !manner.terse then Err.println(text)

      case Entry.Found(diagnostics) =>
        Fury.report(diagnostics, manner, TerminalRenderer())

      case Entry.Trace(blocks) =>
        if manner.terse then Err.println(TerminalRenderer().plain(blocks, columns))
        else TerminalRenderer().print(blocks, columns)

    def line(text: Text): Unit = board.lay(print(Entry.Line(text))): board =>
      kept.since(Entry.Line(text) :: _)
      if text != t"" then board.append(Block.paragraph(text))

    def found(diagnostics: List[Block]): Unit =
      board.lay(print(Entry.Found(diagnostics))): board =>
        kept.since(Entry.Found(diagnostics) :: _)
        diagnostics.each(board.append(_))

    def trace(blocks: List[Block]): Unit = board.lay(print(Entry.Trace(blocks))): board =>
      kept.since(Entry.Trace(blocks) :: _)
      blocks.each(board.append(_))

    def replay(): Unit = kept().reverse.each(print(_))

  // A step being compiled: where its compiler writes, which nothing reads until it is done.
  // One which another build is compiling (`Underway`) has nowhere of its own, and is followed.
  // `over` is released when its task has ended, and `leave` says that this build no longer
  // wants it, which stops its compiler if nothing else does: its answer is whether it did.
  private case class Running
    ( step:    Plan.Step,
      task:    Task[Dotty.Run],
      sources: Int,
      pending: Optional[Text],
      over:    Latch,
      leave:   () -> Boolean,
      follow:  Optional[Underway.Follow] = Unset )

  // A notice of a step which was compiled for a build with another root, as this build has
  // its sources: the same file, beneath this build's root.
  private def rebased(notice: Compiler.Notice, from: Text, to: Text): Compiler.Notice =
    if from == to || !notice.file.starts(t"$from/") then notice
    else notice.copy(file = t"$to/${notice.file.skip(from.length + 1)}")

  // A notice about more lines than a reader wants to be shown is about the first of them.
  private val tall: Int = 12

  private def brief(notice: Compiler.Notice): Compiler.Notice =
    notice.span.let: span =>
      if span.lineCount.or(1) <= tall then notice else
        span.startLine.lay(notice): line =>
          notice.copy(span = Span.line(line, span.startColumn.or(Prim), 1))
    . or(notice)

  // What each module a build was of made, for each universe it was built for, by the module's
  // reference and that universe: a section of the module's LIRA file, which is assembled from
  // them all when every universe has been built.
  //
  // And what each such module puts before a compiler there: its own output and all it is
  // compiled against, each file or directory with a digest of what it holds, for a step of
  // another universe which crosses to this one (`cross`).
  class Ledger:
    val parts: TrieMap[Text, Liras.Part] = TrieMap()

    val paths: TrieMap[Text, List[(Text, Text)]] = TrieMap()

    def part(module: Text, universe: Text): Optional[Liras.Part] =
      parts.getOrElse[Optional[Liras.Part]](t"$module $universe", Unset) match
        case part: Liras.Part => part
        case _                => Unset

    def path(module: Text, universe: Text): Optional[List[(Text, Text)]] =
      paths.getOrElse[Optional[List[(Text, Text)]]](t"$module $universe", Unset) match
        case path: List[(Text, Text)] @unchecked => path
        case _                                   => Unset

  // Where the scripts a macro links of a step's quotes are kept, between builds.
  def scripts(using Environment): Text = unsafely(Fury.cachePath(t"scripts").assume).encode

  // Waits for every step which is being compiled to end, once the daemon is paused and no
  // more are started: behind a board with one gauge, of how far those steps have got
  // together, where there is a screen for one. It is `false` if the board was left before
  // they had ended, which leaves the daemon paused all the same.
  // With `only`, it is the steps of the build of that name alone which are waited for.
  // The invocation's `watch` is told when the board is left, as it is told of the signal.
  def settle(only: Optional[Text] = Unset, watch: Optional[Attend.Watch] = Unset)
    ( using Stdio, Console, Environment, Monitor, Resident )
  :   Boolean =

    val seen: TrieMap[Advance, Boolean] = TrieMap()
    val board: Optional[Board] = Boards.board(t"fury: pausing builds")
    watch.let(_.attend(board))

    def left: Boolean = board.let(_.aborted).or(false)

    // How far the steps which were being compiled have got: each counts alike, one which
    // has ended as done.
    def active: List[Advance] = List.build[Advance]: active =>
      Band.active.foreach: (advance, owner) =>
        if only.lay(true)(_ == owner) then active.add(advance)

    def gauge(): Unit =
      active.each { advance => seen(advance) = true }
      var done: Double = 0.0
      var over: Int = 0

      seen.keys.foreach: advance =>
        if advance.over then
          done += 1.0
          over += 1
        else done += advance.state().complete.max(0.0).min(1.0)

      val count: Int = seen.size
      val steps: Text = if count == 1 then t"1 step" else t"$count steps"

      board.let: board =>
        board.interface.activities() =
          List
            ( pyrocosm.Activity
                ( t"pausing",
                  pyrocosm.Inline.text(t"$over of $steps which were being compiled have ended"),
                  pyrocosm.Status.Fraction(if count == 0 then 1.0 else done/count) ) )
          . to[Sequence]

    def idle: Boolean =
      active.nil && only.lay(Scheduling.active() <= 0) { name => Halting.named(name).lay(true)(_.compiling() <= 0) }

    def waited(): Boolean =
      while !idle && !left do
        gauge()
        snooze(0.1*Second)

      gauge()
      idle

    // Behind the board, where there is one; a terminal which will not show it costs the
    // board and not the wait (`Boards.showing`).
    // (The threads it is supervised on are ended before it returns.)
    scala.caps.unsafe.unsafeDiscardUses(unsafely(supervise(Boards.showing(board)(waited()))))

  def store(using Environment): Text = unsafely(Fury.cachePath(t"build").assume).encode

  // Where what is built of the build file in a directory is kept.
  def home(root: Text)(using Environment): Text = t"$store/${Digests.of(root)}"

  // The plan carried out for whoever asked for it at a terminal: behind a board, where the
  // terminal will show one, which they may leave to abandon the build. Their `asking` is told
  // of the build, as it is of one nobody is at a terminal for. A build in the background
  // (`quiet`) has no terminal, and so no board. The board is made here, after the invocation
  // began to watch for an interrupt: its `watch` is told of the board, so that leaving it, by
  // a key or by the signal while it is on the screen, is the interrupt it watches for.
  def run
    ( build:   Model.Build,
      plan:    Plan.Planned,
      root:    Text,
      columns: Int,
      manner:  Manner,
      chosen:  Map[Text, List[Text]] = Map(),
      asked:   Optional[Text]        = Unset,
      fresh:   Boolean               = false,
      ledger:  Optional[Ledger]      = Unset,
      choices: Recipe.Choices        = Recipe.Choices(),
      record:  Optional[Rebuilding.Account] = Unset,
      halt:    Halting.Halt          = Halting.Halt(),
      quiet:   Boolean               = false,
      asking:  Optional[Builds.Asking] = Unset,
      watch:   Optional[Attend.Watch] = Unset )
    ( using Stdio, Console, Environment, Monitor, Resident )
  :   Exit | Tool.Failed.type | Tool.Aborted.type =

    registered(plan.label, halt, asking, invoker, Unset): job =>
      // A board is a rich report's: a terse one has each step as a line when it ends. It is
      // the job's own board, so the build is one row of it and not two.
      val board: Optional[Board] =
        if quiet then Unset else Boards.board(t"fury: build ${plan.label}", manner, job)

      watch.let(_.attend(board))

      val typed: Boolean = !quiet && Halting.typed

      conduct
        ( build, plan, root, columns, manner, chosen, asked, fresh, ledger, choices, record,
          halt, quiet, board, asking, typed, job ): work =>
        scala.caps.unsafe.unsafeDiscardUses(unsafely(supervise(Boards.showing(board)(work()))))

  // Who asked for a build at a terminal, as a job says it.
  private def invoker(using Environment): Text = pyrocosm.Invoker.detect match
    case pyrocosm.Invoker.Human         => t"human"
    case pyrocosm.Invoker.Claude        => t"claude"
    case pyrocosm.Invoker.Codex         => t"codex"
    case pyrocosm.Invoker.GithubActions => t"github-actions"

  // A build is a job of the daemon's (`Jobs.shared`) for as long as it is carried out,
  // whoever asked for it and whether or not it has a board: every board, the dashboard and
  // the MCP server's `jobs` show it, and calling the job off abandons the build as leaving
  // its board would. `id` is the id of a launch, which is the job's too.
  private def registered
    ( label:   Text,
      halt:    Halting.Halt,
      asking:  Optional[Builds.Asking],
      invoker: Text,
      id:      Optional[Text] )
    ( work: Text => Exit | Tool.Failed.type | Tool.Aborted.type )
  :   Exit | Tool.Failed.type | Tool.Aborted.type =

    // The job says what the build is called, as the terminal and the front-end's list do.
    val called: Text = if halt.name == t"" then t"" else t", as ${halt.name}"
    val title: List[pyrocosm.Inline] = pyrocosm.Inline.text(t"build $label$called")

    val job: pyrocosm.Job =
      pyrocosm.Jobs.shared.begin(title, invoker, id = id): () =>
        halt.stop()
        asking.let(_.halt() = true)

    var outcome: pyrocosm.Job.Outcome = pyrocosm.Job.Outcome.Failed

    try
      val result: Exit | Tool.Failed.type | Tool.Aborted.type = work(job.id)

      outcome =
        if result == Exit.Ok then pyrocosm.Job.Outcome.Succeeded
        else if result == Tool.Aborted then pyrocosm.Job.Outcome.Cancelled
        else pyrocosm.Job.Outcome.Failed

      result

    finally pyrocosm.Jobs.shared.finish(job.id, outcome)

  // The plan carried out with nobody at a terminal to see it, as the daemon carries out a
  // build it was asked for from elsewhere (`Headless`): there is no board, each step is
  // printed as it ends, tersely, and the build is abandoned by whoever asked for it (`asking`).
  def unattended
    ( build:   Model.Build,
      plan:    Plan.Planned,
      root:    Text,
      columns: Int,
      chosen:  Map[Text, List[Text]],
      asked:   Optional[Text],
      fresh:   Boolean,
      ledger:  Optional[Ledger],
      asking:  Builds.Asking,
      halt:    Halting.Halt,
      id:      Optional[Text] = Unset )
    ( using Stdio, Environment, Monitor )
  :   Exit | Tool.Failed.type | Tool.Aborted.type =

    registered(plan.label, halt, asking, t"mcp", id): job =>
      conduct
        ( build, plan, root, columns, Manner.Terse, chosen, asked, fresh, ledger,
          Recipe.Choices(), Unset, halt, true, Unset, asking, false, job )
        ( _() )

  // What each step of a plan is compiled against and with, as far as that can be said without
  // building anything: where what it makes is kept, what it puts on the classpath of a step
  // which includes it, and the options its compiler is given whatever it made. `conduct`
  // carries a plan out by this, and places each step's entry as it is made. With nothing
  // placed, what a step made is the link to what was last made of it, which is what a
  // document's configuration is told of (`Configuring`).
  class Provision(build: Model.Build, plan: Plan.Planned, root: Text, choices: Recipe.Choices)
    ( using Environment ):
    val recipes: Map[Plan.Step, Recipe] = Recipe(build, plan.universe, choices)
    val order: List[Plan.Step] = plan.steps.linearized
    val store: Text = Construction.store
    val home: Text = Construction.home(root)
    val backend: Optional[Backend] = Backend.of(plan.universe)

    // The universe a step is built for: the plan's, as the step and those it is compiled
    // against know it. A step of which nothing differs for a platform is the same step in a
    // build for any, and is built once for them all.
    val realms: Map[Plan.Step, Text] = Map.build: realms =>
      order.each: step =>
        val named: Set[Text] = Set.build: named =>
          build.project.each: project =>
            if project.id == step.project then project.module.each: module =>
              if module.name == step.module then module.named.each(named.add(_))

        val own: Text = Universes.settled(plan.universe, named)

        val needed: List[Text] = recipes.at(step).lay(List[Text]()): recipe =>
          (recipe.includes + recipe.requires + recipe.plugins).bind: need =>
            realms.at(need).lay(List[Text]())(List(_))

        var longest: Text = own
        needed.each { next => if next.length > longest.length then longest = next }
        realms(step) = longest

    // What a step makes is kept by the universe it was made for, unless that is the JVM.
    def kept(step: Plan.Step): Text =
      val module: Text = t"$home/${step.project}/${step.module}"
      val realm: Text = realms.at(step).or(plan.universe)
      if realm == Plan.jvm then module else t"$module/$realm"

    // What each step made is an entry of the cache (`Caching`), by the key of what it was
    // made from; where that is, is known once the step is done. A step is given a name in
    // the meantime, which stands for its output wherever a classpath is worked out before
    // the build has begun.
    val placed: TrieMap[Plan.Step, Caching.Entry] = TrieMap()

    def entry(step: Plan.Step): Optional[Caching.Entry] = placed.getOrElse[Optional[Caching.Entry]](step, Unset) match
      case entry: Caching.Entry => entry
      case _                    => Unset

    def out(step: Plan.Step): Text = entry(step).lay(t"${kept(step)}/classes")(_.classes)
    def token(step: Plan.Step): Text = t"step:${step.reference}"

    val made: Map[Text, Plan.Step] = Map.build: made =>
      order.each { step => made(token(step)) = step }

    def resolved(entries: List[Text]): List[Text] =
      entries.map { entry => made.at(entry).lay(entry)(out(_)) }

    def among(entries: List[Text]): List[Plan.Step] =
      entries.bind { entry => made.at(entry).lay(List[Plan.Step]())(List(_)) }

    def place(step: Plan.Step, entry: Caching.Entry): Unit =
      placed(step) = entry
      Caching.point(t"${kept(step)}/classes", entry.classes)
    val fetched: Text = Fetching.store

    // The libraries every step has: the compiler's own, and before them, for Scala.js, the
    // builds of them which have its IR.
    lazy val platform: List[Text] = backend.lay(List[Text]())(_.libraries(fetched))
    lazy val standard: List[Text] = platform + Dotty.jars(Dotty.library)
    lazy val faults: List[Text] = backend.lay(List[Text]())(_.faults(fetched))

    // What an artifact is made with, beside what its step made: the libraries of its universe.
    lazy val runtime: List[Text] = if backend.absent then standard else platform

    val modules: Map[Plan.Step, (Model.Project, Model.Module)] = Map.build: modules =>
      build.project.each: project =>
        project.module.each: module =>
          modules(Plan.Step(project.id, module.name)) = (project, module)

    def hosts(step: Plan.Step): List[Model.Host] =
      modules.at(step).lay(List[Model.Host]()): (project, module) =>
        module.hosts(project, plan.universe)

    // Android, where it is a step's host (`host android.com/platform 34`): the classes of that
    // platform, which the step is compiled against and is not made of. They are those of the
    // Android SDK the environment names.
    def android(step: Plan.Step): Optional[Text] =
      Hosts.platform(hosts(step)).let(_.release).let: release =>
        summon[Environment].variable(t"ANDROID_HOME").let: home =>
          val jar: Text = t"$home/platforms/android-$release/android.jar"
          if path(jar).let(Filing.exists(_)).or(false) then jar else Unset

    def hosting(step: Plan.Step): List[Text] =
      Hosts.platform(hosts(step)).lay(List[Text]()): host =>
        if android(step).present then Nil
        else host.release.lay(List(t"its host is Android, and no release of it is said")): release =>
          List(t"its host is Android $release, which ANDROID_HOME has no platform of")

    // What answers a dependency from beyond the build: a file which was fetched from its
    // address, or what the compiler's own distribution has.
    def beyond(need: Model.Dependency): Optional[List[Text]] =
      if !Fetching.remote(need.module) then supplied(need)
      else Fetching.kept(fetched, need.module).let(List(_))

    // What a step puts on the classpath of one which includes it: its own output, what its
    // includes put there, and what it takes from beyond the build and does not keep to itself.
    // It is worked out when it is first asked for, which is after the files from beyond the
    // build were fetched: one which is not yet kept would otherwise be on no classpath.
    lazy val exports: Map[Plan.Step, List[Text]] = Map.build: exports =>
      order.each: step =>
        recipes.at(step).let: recipe =>
          val taken: List[Text] =
            recipe.external.bind(beyond(_).or(Nil))

          exports(step) =
            distinct(token(step) :: recipe.includes.bind(exports.fetch(_, Nil)) + taken)

    // The libraries of the machine which a step is linked with: its own, and those of each
    // step it includes, since what binds a library is seldom what is linked (hosts.md §10).
    // Each is a name and the release of it which is meant, or no release.
    val bound: Map[Plan.Step, List[Text]] = Map.build: bound =>
      order.each: step =>
        recipes.at(step).let: recipe =>
          val own: List[Text] = Hosts.linked(hosts(step)).map: library =>
            library.release.lay(library.name) { release => t"${library.name} $release" }

          bound(step) = distinct(own + recipe.includes.bind(bound.fetch(_, Nil)))

    // Where each such library is, and what is to be said of each which is nowhere.
    def libraries(step: Plan.Step): (List[Text], List[Text]) =
      val found: List[(Text, Optional[Text])] = bound.at(step).or(Nil).map: library =>
        library.cut(t" ") match
          case name :: release :: Nil => (library, Linking.library(name, release))
          case _                      => (library, Linking.library(library, Unset))

      ( distinct(found.bind(_(1).lay(List[Text]())(List(_)))),
        found.filter(_(1).absent).map { (library, _) => t"this machine has no library $library" } )

    // What a step is compiled against: what its inclusions and its requirements put before it,
    // and what it takes from beyond the build.
    def classpath(recipe: Recipe): List[Text] =
      distinct
        ( resolved((recipe.includes + recipe.requires).bind(exports.at(_).or(Nil))) +
            (recipe.external + recipe.supplied).bind(beyond(_).or(Nil)) +
            android(recipe.step).lay(List[Text]())(List(_)) + standard )

    // The options every step of the plan's universe is given, which the step does not say
    // itself; and what a step's compiler is told whatever was built before it: those, the
    // step's own, and what Fury asks for its own sake. The rest of what a compiler is given
    // is of what was built: its plugins, and what its macros may know.
    def universal(recipe: Recipe): List[Text] =
      backend.lay(List[Text]())(_.options(fetched)).filter(!recipe.options.has(_))

    def stated(recipe: Recipe): List[Text] = universal(recipe) + recipe.options + reporting
    val rooted: List[Text] = List(t"-sourceroot", root)

    // Where the one jar a compiler plugin is given as is kept, once it is made.
    def packed(plugin: Plan.Step): Text = t"${kept(plugin)}/plugin.jar"

  // `shown` is given the work, and carries it out as it is to be seen: behind the board, or
  // as it is. `typed` is that someone is at a terminal, whose keys stop a build with no board.
  private def conduct
    ( build:    Model.Build,
      plan:     Plan.Planned,
      root:     Text,
      columns:  Int,
      manner:   Manner,
      chosen:   Map[Text, List[Text]],
      asked:    Optional[Text],
      fresh:    Boolean,
      ledger:   Optional[Ledger],
      choices:  Recipe.Choices,
      record:   Optional[Rebuilding.Account],
      halt:     Halting.Halt,
      quiet:    Boolean,
      board:    Optional[Board],
      asking:   Optional[Builds.Asking],
      typed:    Boolean,
      job:      Text )
    ( shown: (() -> Map[Plan.Step, Verdict]) => Map[Plan.Step, Verdict] )
    ( using Stdio, Environment, Monitor )
  :   Exit | Tool.Failed.type | Tool.Aborted.type =

    // What each step is compiled against and with is the provision's to say, which is had
    // without a build too (`Configuring`).
    val provision: Provision = Provision(build, plan, root, choices)
    import provision.*
    val store: Text = provision.store
    val home: Text = provision.home

    // Each source a step was keyed by, with the digest of its bytes as it was then read.
    val sourced: TrieMap[Text, List[(Text, Text)]] = TrieMap()

    // A compiler plugin is given to a compiler as one jar, of what the step made and all it
    // needs to run: a plugin is known, to the compiler and to itself, by the one file it is.
    // It is made once, when the first step to use the plugin starts, which is after the
    // plugin was built.
    val jars: TrieMap[Text, Text] = TrieMap()
    val packing: Mutex = Mutex()

    def packaged(plugin: Plan.Step): Text =
      val entries: List[Text] = resolved(exports.at(plugin).or(Nil))

      packing:
        jars.getOrElseUpdate
          ( plugin.reference,
            Jars.assemble(entries, packed(plugin)).or(entries.join(t":")) )

    // The artifact another is made of: that of the module its module assembles, at the path
    // it is assembled from.
    def assembled(step: Plan.Step, product: Model.Product): Optional[(Plan.Step, Model.Product)] =
      if Linking.family(product.`type`) != Linking.image then Unset else
        modules.at(step).let(_(1).assemble).let: assembly =>
          Plan.local(assembly.module, step.project).let: source =>
            modules.at(source).let: (_, module) =>
              module.artifact.seek { made => assembly.path.lay(true)(_ == made.path) }
              . let((source, _))

    // What a step has of the modules it crosses to another universe for: what each puts
    // before a compiler there, as the build for that universe left it.
    def crossed(recipe: Recipe): List[(Text, List[(Text, Text)])] =
      recipe.crossings.map(_.universe).to[Set].to[List].map: universe =>
        val entries: List[(Text, Text)] =
          recipe.crossings.filter(_.universe == universe).bind: crossing =>
            ledger.let(_.path(crossing.step.reference, universe)).or(Nil)

        ( universe,
          List.build: once =>
            val seen: Set[Text] = Set.build: seen =>
              entries.each: entry =>
                if !seen.has(entry(0)) then
                  seen.add(entry(0))
                  once.add(entry) )

    // The compiler plugin of each universe a step crosses to which is compiled with one, as
    // it is kept: what a macro must give a compiler of its own to compile for that universe.
    def plugged(recipe: Recipe): List[(Text, Text)] =
      recipe.crossings.map(_.universe).to[Set].to[List].bind: universe =>
        Backend.of(universe).let(_.plugin).let(Fetching.kept(fetched, _)).lay(List[(Text, Text)]()): jar =>
          List((universe, jar))

    def uncrossed(recipe: Recipe): List[Text] =
      recipe.crossings.bind: crossing =>
        val name: Text = crossing.step.reference

        if ledger.let(_.path(name, crossing.universe)).present then Nil
        else List(t"it needs $name for ${crossing.universe} as well, which was not built for it")

    // What a step's macros may know of how it is built, as a file whose name is its key, so
    // that it is another file whenever anything in it is otherwise: the module and its
    // universe, each option its compiler is given, and each entry of the classpath it has
    // for another universe and the plugin that universe is compiled with, with somewhere to
    // keep what is linked from it.
    def manifest(recipe: Recipe, key: Text, told: List[Text]): Optional[Text] =
      val file: Text = t"$home/manifests/$key.manifest"

      val lines: List[Text] =
        List
          ( t"module\t${recipe.step.reference}",
            t"universe\t${realms.at(recipe.step).or(plan.universe)}" ) +
          told.map { option => t"option\t$option" } +
          crossed(recipe).bind { (universe, entries) => entries.map { entry => t"classpath\t$universe\t${entry(0)}" } } +
          plugged(recipe).map { (universe, jar) => t"plugin\t$universe\t$jar" } +
          List(t"cache\t${Construction.scripts}")

      path(file).let: target =>
        Filing.replace(target, lines.join(t"", t"\n", t"\n"))
        file

    def realm(step: Plan.Step): Text = realms.at(step).or(plan.universe)

    // A step which is a crate, and so is Rust's compiler's to build: one built for a
    // platform's own universe, from Rust or from the archive of a crate.
    def archive(recipe: Recipe): Optional[Text] = recipe.external.map(_.module).seek(Rust.archive(_))

    def crate(recipe: Recipe): Boolean =
      Universes.base(realm(recipe.step)) == Rust.universe && (!recipe.rust.nil || archive(recipe).present)

    def triple(step: Plan.Step): Optional[Text] =
      Universes.platform(realm(step)).let(Builtins.platforms.at(_))

    // Where a crate is: the build's own root, or where its archive was unpacked.
    def situated(recipe: Recipe): Optional[Text] =
      archive(recipe).lay[Optional[Text]](root): address =>
        Fetching.kept(fetched, address).let(Rust.unpacked(_))

    // The file a crate is compiled from, which names the rest of it: the one its tool
    // names, or `src/lib.rs` of an archive, or of its sources the `main.rs` or `lib.rs`
    // which is nearest the root.
    def pivot(recipe: Recipe, base: Text, files: List[Text]): Optional[Text] =
      Rust.root(recipe.rustc).let { named => t"$base/$named" }.or:
        if archive(recipe).present then t"$base/src/lib.rs" else
          var found: Optional[Text] = Unset

          files.each: file =>
            if file.ends(t"/main.rs") || file.ends(t"/lib.rs") then
              if found.lay(true)(_.length > file.length) then found = file

          found

    def rust(recipe: Recipe): List[Text] =
      if archive(recipe).present then Nil else recipe.rust.bind(files(root, _))

    // What a crate cannot be built without, and has not: its platform, a compiler which has
    // that platform's standard library, and for an executable the linker.
    def lacking(recipe: Recipe): List[Text] = if !crate(recipe) then Nil else
      val unnamed: List[Text] =
        List(t"a crate is built for one platform, which its universe names: native/linux/arm64")

      triple(recipe.step).lay(unnamed): triple =>
        val wanted: Text = recipe.release.lay(t"Rust") { release => t"Rust $release" }

        Rust.compiler(recipe.release).lay(List(t"it needs $wanted, which rustup has not installed")): compiler =>
          val library: List[Text] =
            if Rust.targets(compiler, triple) then Nil
            else List(t"its Rust has no standard library for $triple, which `rustup target add $triple` adds")

          val binary: Boolean =
            situated(recipe).let(pivot(recipe, _, rust(recipe))).lay(false)(_.ends(t"/main.rs"))

          val linker: List[Text] =
            if !binary then Nil
            else if Rust.zig.absent then List(t"it is linked by Zig, which this machine does not have")
            else if Rust.target(triple).absent then List(t"nothing links for $triple yet")
            else Nil

          library + linker

    def obstacles(recipe: Recipe): List[Text] =
      faults + hosting(recipe.step) + lacking(recipe) + recipe.obstacles + uncrossed(recipe) + (recipe.external + recipe.supplied).bind: need =>
        if !Fetching.remote(need.module) then
          if supplied(need).present then Nil
          else List(t"it needs ${need.module} from beyond the build, which nothing resolves yet")
        else if Fetching.kept(fetched, need.module).absent
        then List(t"it needs ${need.module}, which could not be fetched")
        else
          val actual: Text = Fetching.hash(fetched, need.module).or(t"")

          need.hash.lay(List[Text]()): hash =>
            if hash == actual then Nil
            else List(t"${need.module} has the hash $actual, and not $hash which the build file gives")

    val journal: Journal = Journal(board, columns, manner)

    // Whether the build has been cancelled: by its board, by whatever stops its invocation, or
    // by whoever asked for it from elsewhere.
    def cancelled: Boolean =
      halt.stopped || board.let(_.aborted).or(false) || asking.let(_.halt()).or(false)

    // The steps this build is waiting on, each by its name; and when the build was first
    // seen to be cancelled, which is 0 until it is.
    val current: TrieMap[Text, Running] = TrieMap()
    val halted: Atomic[Long] = Atomic(0L)

    def enrolled(running: Running): Running =
      current(running.step.reference) = running
      running

    // A build which is cancelled leaves every step it is waiting on, and is overdue once it
    // has waited as long as it will for them to end: which is no time at all where none of
    // them is being stopped, each being wanted by another build.
    def overdue(): Boolean =
      if board.absent && typed then Halting.read(halt)

      if !cancelled then false else
        halted.replace(0L, now())
        val stopping: Atomic[Boolean] = Atomic(false)

        current.values.foreach: running =>
          if running.leave() then stopping() = true

        !stopping() || now() - halted() >= grace

    // The artifacts to make once their module is built: those of each module the build is of
    // which are made from the universe it is for, or of them the ones which were chosen for
    // it. An artifact which is made of another, as an image is of the component its module
    // assembles, has that one made before it.
    val products: List[(Plan.Step, Model.Product)] =
      val wanted: List[(Plan.Step, Model.Product)] = plan.targets.bind: step =>
        val paths: Optional[List[Text]] = chosen.at(step.reference)

        modules.at(step).lay(List[Model.Product]())(_(1).artifact)
        . filter { product => paths.lay(true)(_.exists(_ == product.path)) }
        . filter: product =>
            modules.at(step).let { (_, module) => Linking.universe(product.`type`, module) }
            . lay(false)(plan.makes(_, asked.or(plan.universe)))
        . map((step, _))

      List.build: products =>
        val seen: Set[Text] = Set.build: seen =>
          def add(step: Plan.Step, product: Model.Product): Unit =
            val name: Text = t"${step.reference} ${product.path}"

            if !seen.has(name) then
              assembled(step, product).let(add(_, _))
              seen.add(name)
              products.add((step, product))

          wanted.each(add(_, _))

    val total: Int = order.count { _ => true } + products.count { _ => true }

    // The artifact being linked, by its name, which is empty while none is: an absent value
    // is no value at all, and a reference cannot tell it from its own emptiness.
    val linking: Atomic.Ref[Text] = Atomic.Ref(t"")
    val ended: Atomic[Int] = Atomic(0)

    // The rows of the gauges: one for each step being compiled, and for each which ended a
    // moment ago (`Band`).
    // How many steps are being compiled on this machine, which is no more than `width` of
    // those which are running where other machines are compiling some.
    val locals: Atomic[Int] = Atomic(0)

    // How this build decides when each step is compiled (`Scheduling`), what it records of
    // itself for the scheduler to learn from (`Telemetry`), and what is released whenever a
    // step it waits on has ended, so that the build need not ask each in turn.
    val policy: Scheduling.Policy = Scheduling.policy
    val pulse: Pulse = Pulse()

    val telemetry: Telemetry.Recording =
      Telemetry.open(plan.label, plan.universe, policy.name, fresh, Scheduling.active)

    // How large some files are, together.
    def heft(files: List[Text]): Long =
      var bytes: Long = 0L

      files.each: file =>
        bytes += Disk.size(file)

      bytes

    def ending(run: Dotty.Run): Text =
      if run.cancelled then t"cancelled" else run.result match
        case Compiler.Result.Success  => t"compiled"
        case Compiler.Result.Failure  => t"failed"
        case Compiler.Result.Crash(_) => t"crashed"

    val band: Band = Band(owner = halt.name)
    def begun(step: Plan.Step): Advance = band.begin(step)

    // The gauges: one for each step being compiled, of how far its compiler has got and at
    // what, and beneath them the steps whose end is known over all of them. A step which has
    // just ended has a full gauge, until its row goes. It is painted whenever a step starts or
    // ends, whenever a compiler says it has got further, and several times a second besides,
    // for the rows which go when nothing else happens.
    // The job is told how far the build is whenever another step of it is done, which is
    // what a build with no board has to show.
    val told: Atomic[Int] = Atomic(-1)

    def gauge(): Unit =
      tell()
      board.let(paint(_))

    def tell(): Unit =
      val count: Int = ended()

      if told.swap(count) != count then
        pyrocosm.Jobs.shared.progress
          ( job,
            pyrocosm.Status.Fraction(count.toDouble/total.max(1)),
            pyrocosm.Inline.text(t"$count of $total steps done") )

    def paint(board: Board): Unit =
      val count: Int = ended()

      val compiling: List[pyrocosm.Activity] =
        band.shown(now()).map: advance =>
          val progress: Compiler.Progress =
            if advance.over then Compiler.Progress(1.0, t"") else advance.state()

          // Several phases which the compiler runs as one are named by the first of them.
          val stage: Text =
            if !progress.stage.starts(t"MegaPhase{") then progress.stage
            else progress.stage.skip(10).cut(t",").head.cut(t"}").head

          pyrocosm.Activity
            ( advance.step.reference,
              pyrocosm.Inline.text(advance.step.reference),
              pyrocosm.Status.Fraction(progress.complete),
              state = if stage == t"" then Nil else pyrocosm.Inline.text(stage) )

      // A build which starts nothing says why: the daemon is paused, or a build which began
      // before this one has steps waiting.
      val standing: Text =
        if halt.held then t", paused"
        else if halt.wanting() > 0 && Halting.elder(halt) > 0 then t", behind another build"
        else t""

      val whole: pyrocosm.Activity =
        pyrocosm.Activity
          ( job,
            pyrocosm.Inline.text(t"$count of $total steps done$standing"),
            pyrocosm.Status.Fraction(count.toDouble/total.max(1)) )

      // An artifact being linked has a row too, though a linker does not say how far it is.
      val linked: List[pyrocosm.Activity] =
        List(linking()).filter(_ != t"").map: name =>
          pyrocosm.Activity
            ( name,
              pyrocosm.Inline.text(name),
              pyrocosm.Status.Fraction(0.0),
              state = pyrocosm.Inline.text(t"linking") )

      board.interface.activities() = (compiling + linked + List(whole)).to[Sequence]

    // What the build is called, by which `fury engine boost` knows it.
    val called: Text = if halt.name == t"" then t"" else t", as ${halt.name}"

    Caching.sweep()
    if Universes.base(plan.universe) == Rust.universe
    then journal.line(t"fury: building ${plan.label} for ${plan.universe} with rustc$called")
    else journal.line(t"fury: building ${plan.label} with Scala ${Dotty.version}$called")

    val unapplied: List[Text] =
      distinct(order.bind { step => recipes.at(step).lay(List[Text]())(_.unapplied) })
      . filter { name => backend.lay(true)(_.component != name) }

    if !unapplied.nil then
journal.line(t"fury: not applied, being from beyond the build: ${unapplied.join(t", ")}")

    // Each file a step needs by its address is fetched before anything is compiled, unless
    // it is kept already; `fetching` has those which this build had to fetch.
    val fetching: TrieMap[Text, Boolean] = TrieMap()

    distinct:
      order.bind: step =>
        recipes.at(step).lay(List[Text]()): recipe =>
          (recipe.external + recipe.supplied).map(_.module).filter(Fetching.remote(_))

    . each: address =>
        if Fetching.kept(fetched, address).absent then
          journal.line(t"fury: fetching $address")
          fetching(address) = true
          Fetching.fetch(fetched, address)

    // And so are the libraries of the universe, where the build is not for the JVM.
    backend.let: backend =>
      backend.version.let: version =>
        journal.line(t"fury: for ${backend.component} $version")

      backend.addresses.each: address =>
        if Fetching.kept(fetched, address).absent then
          journal.line(t"fury: fetching $address")
          Fetching.fetch(fetched, address)

        if Fetching.kept(fetched, address).present && !backend.hashes.defines(address) then
          journal.line(t"fury: $address is used as it was fetched: Fury has no hash for it")

    def sources(recipe: Recipe): List[Text] = recipe.sources.bind(files(root, _))

    def copy(globs: List[Text], directory: Text): Unit =
      globs.each: glob =>
        val base: Text = if glob.ends(t"/**") then t"$root/${glob.skip(3, Rtl)}" else root

        files(root, glob).each: file =>
          path(file).let(Filing.data(_)).let: data =>
            path(t"$directory/${Filing.relative(base, file)}").let(Filing.replace(_, data))

    // What a step is made from, as its key: the compiler and what it is told, each source
    // and resource, each file from beyond the build, and each step it is compiled against,
    // by its interface; or by its content, where it has a macro or is what a step with a
    // macro is itself compiled against, since a macro runs what no interface shows.
    def keyed(recipe: Recipe, files: List[Text], javas: List[Text]): Text =
      // Each source is in the key as a line which ends with the digest of its bytes, which
      // is what whoever is told what the compiler said of it knows it by.
      val scalas: List[Text] = files.map(Caching.line(t"source", root, _))
      val others: List[Text] = javas.map(Caching.line(t"java", root, _))

      def digested(file: Text, line: Text): (Text, Text) =
        (file, line.skip(line.s.lastIndexOf(' ') + 1))

      sourced(recipe.step.reference) =
        List.from(files.stdlib.zip(scalas.stdlib).map(digested(_, _))) +
          List.from(javas.stdlib.zip(others.stdlib).map(digested(_, _)))

      val against: List[Plan.Step] =
        among(distinct((recipe.includes + recipe.requires).bind(exports.at(_).or(Nil))))

      val deep: Set[Plan.Step] = Set.build: deep =>
        against.each: need =>
          if entry(need).lay(true)(_.macros) then
            deep.add(need)
            among(exports.at(need).or(Nil)).each(deep.add(_))

      val needs: List[Text] = against.map: need =>
        entry(need).lay(t"step ${need.reference} absent"): entry =>
          if deep.has(need) then t"step ${need.reference} content ${entry.content}"
          else t"step ${need.reference} interface ${entry.interface}"

      val libraries: List[Text] =
        ( (recipe.external + recipe.supplied).bind(beyond(_).or(Nil)) +
            android(recipe.step).lay(List[Text]())(List(_)) + standard )
        . map { file => t"library ${Caching.digest(file)}" }

      val plugins: List[Text] = recipe.plugins.bind: plugin =>
        val entries: List[Text] = exports.at(plugin).or(Nil)

        among(entries).map { step => t"plugin ${step.reference} ${entry(step).lay(t"absent")(_.content)}" } +
          entries.filter(!made.defines(_)).map { file => t"plugin ${Caching.digest(file)}" }

      val universal: List[Text] = provision.universal(recipe)

      val told: List[Text] = (universal + recipe.options).map { option => t"option $option" }

      val resources: List[Text] = recipe.resources.bind: glob =>
        t"resources $glob" :: Construction.files(root, glob).map(Caching.line(t"resource", root, _))

      val tools: List[Text] =
        List
          ( t"compiler ${Dotty.version}",
            t"universe ${realms.at(recipe.step).or(plan.universe)}",
            t"backend ${backend.lay(t"none") { backend => t"${backend.component} ${backend.version.or(t"")}" }}" )

      // What a step crosses to another universe for is in its key by every byte: what a
      // macro links from it is of what it does, and not of its interface.
      val crossings: List[Text] = crossed(recipe).bind: (universe, entries) =>
        entries.map { entry => t"cross $universe ${entry(1)}" }

      val read: List[Text] = tools + told + scalas + others + resources
      Caching.key(read + libraries + plugins + needs + crossings)

    // What was made is given its interface, and moved to its key (`Caching.commit`), with
    // what its compiler said of it.
    def seal
      ( recipe:  Recipe,
        pending: Text,
        key:     Text,
        sources: Int,
        notices: List[Compiler.Notice],
        millis:  Long )
    :   Caching.Entry =

      val classes: Text = t"$pending/classes"
      val found = Caching.inspect(classes, classpath(recipe), !recipe.java.nil)

      val made: Caching.Entry =
        Caching.Entry
          ( key, pending, found(0), Caching.content(classes), Caching.macros(classes), sources,
            notices.count { _ => true }, millis, false, Caching.noted(notices, root) )

      // The atoms the interface was made from are the file's, which are not made again.
      val atoms: Liras.Atoms = found(2).lay(Liras.Atoms.Opaque)(Liras.Atoms.Known(_))
      val universe: Text = realms.at(recipe.step).or(plan.universe)

      val kept: Caching.Entry =
        Caching.commit(pending, made, recipe.step.reference, universe, fresh, atoms)
      place(recipe.step, kept)
      kept

    // What another machine made, and recorded of what it made, is moved to its key as it is.
    def take(recipe: Recipe, pending: Text, key: Text, sources: Int, result: Farm.Result)
    :   Caching.Entry =

      val made: Caching.Entry =
        Caching.Entry
          ( key, pending, result.interface, result.content, result.macros, sources,
            result.run.notices.count { _ => true }, result.run.millis, false,
            Caching.noted(result.run.notices, root) )

      // Its atoms were made where it was compiled, and are made here again for its file, by
      // the thread which writes it.
      val universe: Text = realms.at(recipe.step).or(plan.universe)
      val atoms: Liras.Atoms = if recipe.java.nil then Liras.Atoms.Sought(classpath(recipe)) else Liras.Atoms.Opaque

      val kept: Caching.Entry =
        Caching.commit(pending, made, recipe.step.reference, universe, fresh, atoms)

      place(recipe.step, kept)
      kept

    // Each file of a step's resources, and where it is to be among the classes (`copy`).
    // The build as whatever watches the daemon's builds sees it: its steps, each with the
    // number of its sources for its weight, since that is all that is known of how long it
    // will take before it has been compiled. A step which is only files from beyond the
    // build, all of them kept before this build began, is no work of this build's and is left
    // out: whatever needed it needs what it needed instead.
    val watch: Builds.Watch =
      val weights: Map[Text, Double] = Map.build: weights =>
        order.each: step =>
          weights(step.reference) =
            recipes.at(step).lay(0.0) { recipe => sources(recipe).count { _ => true }.toDouble }

      def held(step: Plan.Step): Boolean = recipes.at(step).lay(false): recipe =>
        val addresses: List[Text] =
          (recipe.external + recipe.supplied).map(_.module).filter(Fetching.remote(_))

        weights.at(step.reference).or(0.0) <= 0.0 && !addresses.nil &&
          addresses.all(!fetching.contains(_))

      val found: TrieMap[Plan.Step, Set[Text]] = TrieMap()

      // What a step needs of the steps which are shown, through those which are not.
      def needs(step: Plan.Step): Set[Text] =
        found.getOrElse[Optional[Set[Text]]](step, Unset).or:
          val direct: List[Text] = plan.steps.successors(step).to[List].bind: need =>
            if held(need) then needs(need).to[List] else List(need.reference)

          val all: Set[Text] = direct.to[Set]
          found(step) = all
          all

      val shown: List[Plan.Step] = order.filter(!held(_))
      val named: Map[Text, Plan.Step] = shown.map { step => step.reference -> step }.to[Map]

      val steps: Dag[Text] =
        // The plan's steps are a graph without a cycle already, so these are too.
        unsafely:
          Dag(shown.map(_.reference).to[Set]) { reference => named.at(reference).lay(Set[Text]())(needs(_)) }

      val opened: Builds.Watch = Builds.open(plan.label, root, steps, weights, halt.name)
      asking.let(_.note(opened))
      opened

    def laid(globs: List[Text]): List[(Text, Text)] =
      globs.bind: glob =>
        val base: Text = if glob.ends(t"/**") then t"$root/${glob.skip(3, Rtl)}" else root
        files(root, glob).map { file => (file, Filing.relative(base, file)) }

    // A step which another build of this daemon is compiling, or which is remembered to have
    // failed, is not compiled (`Underway`): it has a gauge, which is the leader's, and when
    // the leader has ended it has what the leader made and what its compiler said.
    def followed(step: Plan.Step, follow: Underway.Follow, count: Int): Running | Verdict =
      val advance: Advance = begun(step)

      val progress: Compiler.Progress -> Unit =
        scala.caps.unsafe.unsafeAssumePure: (progress: Compiler.Progress) =>
          advance.state() = progress
          watch.advance(step.reference, progress.complete)
          gauge()

      follow.heed(progress)
      val over: Latch = Latch()

      val task: Task[Dotty.Run] =
        scala.caps.unsafe.unsafeAssumePure:
          async:
            try
              follow.await().lay(Dotty.Run(Compiler.Result.Failure, Nil, 0L)): landed =>
                landed.entry.let(place(step, _))
                landed.run.copy(notices = landed.run.notices.map(rebased(_, landed.root, root)))

            finally
              band.end(advance, now())
              gauge()
              over.release()
              pulse.release()

      enrolled(Running(step, task, count, Unset, over, () => follow.leave(), follow))

    // A step this build is to compile, since no other is: unless another compiled it between
    // this build's looking for it and its claiming it, when it is there to be had. A leader
    // which does not get as far as compiling says so, so that nothing waits on it.
    def leading(lead: Underway.Lead, key: Text)
      ( reused: Caching.Entry => Running | Verdict )
      ( led: => Running | Verdict )
    :   Running | Verdict =

      val late: Optional[Caching.Entry] = if fresh then Unset else Caching.lookup(key)

      val begun: Running | Verdict =
        try late.lay(led)(reused(_))
        catch case error: Throwable =>
          lead.abandon()
          throw error

      begun match
        case _: Verdict => lead.abandon()
        case _          => ()

      begun

    // A crate is given its key, which is every byte it is made from: its own, its
    // compiler's and those of each crate it is compiled against, since what Rust makes of a
    // crate has in it whatever it took from another.
    def forged(recipe: Recipe): Running | Verdict =
      val unstarted: Running | Verdict = Verdict.Crashed(Unset)
      val step: Plan.Step = recipe.step
      val files: List[Text] = rust(recipe)

      situated(recipe).lay(unstarted): base =>
       pivot(recipe, base, files).lay(unstarted): main =>
        triple(step).lay(unstarted): triple =>
         Rust.compiler(recipe.release).lay(unstarted): compiler =>
          val binary: Boolean = main.ends(t"/main.rs")
          val name: Text = Rust.name(step.module, recipe.rustc)
          val closure: List[Plan.Step] = among(distinct(recipe.includes.bind(exports.at(_).or(Nil))))

          val externs: List[(Text, Text)] = recipe.includes.bind: need =>
            recipes.at(need).lay(List[(Text, Text)]()): made =>
              if !crate(made) then Nil else
                val library: Text = Rust.library(out(need), Rust.name(need.module, made.rustc))
                Rust.names(need.module, made.rustc).map((_, library))

          val searches: List[Text] = (step :: closure).bind: part =>
            recipes.at(part).lay(List[Text]()): made =>
              situated(made).lay(List[Text]()): place =>
                Rust.searches(made.rustc).map { directory => t"$place/$directory" }

          val key: Text =
            Caching.key
              ( List
                  ( t"rustc ${Rust.version(compiler)}",
                    t"universe ${realm(step)}",
                    t"crate $name ${if binary then t"bin ${Rust.linker}" else t"rlib"}",
                    t"identity ${step.reference}",
                    t"root ${Filing.relative(base, main)}" ) +
                  recipe.rustc.map { option => t"option $option" } +
                  files.map(Caching.line(t"source", root, _)) +
                  recipe.external.bind(beyond(_).or(Nil)).map { file => t"library ${Caching.digest(file)}" } +
                  closure.map { need => t"step ${need.reference} content ${entry(need).lay(t"absent")(_.content)}" } )

          val count: Int = if files.nil then 1 else files.count { _ => true }
          record.let(_.note(step.reference, realm(step), key, recipe.rustc))

          def stamp(pending: Text, warnings: Int, millis: Long): Caching.Entry =
            val content: Text = Caching.content(t"$pending/classes")
            val made: Caching.Entry = Caching.Entry(key, pending, content, content, false, count, warnings, millis)

            val kept: Caching.Entry =
              Caching.commit(pending, made, step.reference, realm(step), fresh, Liras.Atoms.Opaque)

            place(step, kept)
            kept

          val found: Optional[Caching.Entry] = if fresh then Unset else Caching.lookup(key)

          def reused(entry: Caching.Entry): Running | Verdict =
            place(step, entry)
            if entry.unfiled then Caching.file(entry, step.reference, realm(step), Liras.Atoms.Opaque)
            Verdict.Reused(entry)

          def led(lead: Optional[Underway.Lead]): Running | Verdict = Caching.pending().lay(unstarted): pending =>
            val directory: Text = t"$pending/classes"
            Caching.ensure(directory)
            val scripts: Text = t"$home/rust"

            val job: Rust.Job =
              Rust.Job
                ( compiler     = compiler,
                  crate        = name,
                  binary       = binary,
                  root         = main,
                  options      = recipe.rustc,
                  triple       = triple,
                  externs      = externs,
                  dependencies = closure.map(out(_)),
                  searches     = searches,
                  directory    = directory,
                  linker       = if binary then Rust.zig.let(Rust.linking(scripts, _, triple)) else Unset,
                  dlltool      = if Rust.windows(triple) then Rust.zig.let(Rust.dlltool(scripts, _)) else Unset,
                  foreign      = archive(recipe).present,
                  base         = base,
                  identity     = step.reference )

            // What the compiler was given, beside what it made, for whoever wonders.
            Caching.ensure(kept(step))
            path(t"${kept(step)}/options").let: file =>
              Filing.replace(file, Rust.command(job).join(t"", t"\n", t"\n"))

            val advance: Advance = begun(step)
            locals.since(_ + 1)
            Scheduling.active.since(_ + 1)
            telemetry.start(step.reference)
            val how: Atomic.Ref[Text] = Atomic.Ref(t"unknown")
            val took: Atomic[Long] = Atomic(-1L)
            val over: Latch = Latch()
            val stop: Halting.Stop = lead.lay(Halting.Stop())(_.stop)
            val leave: () -> Boolean =
              lead.lay[() -> Boolean] { () => stop.stop(); true } { lead => () => lead.leave() }

            // A compiler which was stopped has made nothing which is kept, and is not said
            // to have failed: its leader gives the step up, as if it had not been started.
            val task: Task[Dotty.Run] =
              scala.caps.unsafe.unsafeAssumePure:
                async:
                  try
                    val run: Dotty.Run = Rust.compile(job, stop)
                    how() = ending(run)
                    took() = run.millis

                    val kept: Optional[Caching.Entry] =
                      if run.result == Compiler.Result.Success && !run.cancelled
                      then stamp(pending, run.notices.count { _ => true }, run.millis)
                      else
                        Caching.discard(pending)
                        Unset

                    if !run.cancelled then lead.let(_.land(run, kept, root))
                    run

                  finally
                    lead.let(_.abandon())
                    locals.since(_ - 1)
                    Scheduling.active.since(_ - 1)
                    telemetry.end(step.reference, t"here", how(), took())
                    band.end(advance, now())
                    gauge()
                    over.release()
                    pulse.release()

            enrolled(Running(step, task, count, pending, over, leave))

          if found.present then found.lay(unstarted)(reused(_))
          else Underway.claim(key, plan.label, fresh) match
            case follow: Underway.Follow => if fresh then led(Unset) else followed(step, follow, count)
            case lead: Underway.Lead     => leading(lead, key)(reused(_))(led(lead))

    def start(recipe: Recipe): Running | Verdict =
      if crate(recipe) then forged(recipe) else compiled(recipe)

    def compiled(recipe: Recipe): Running | Verdict =
      val files: List[Text] = sources(recipe)
      val javas: List[Text] = recipe.java.bind(Construction.files(root, _))
      val key: Text = keyed(recipe, files, javas)
      val found: Optional[Caching.Entry] = if fresh then Unset else Caching.lookup(key)
      val unstarted: Running | Verdict = Verdict.Crashed(Unset)

      // What this build chose of how the step is compiled, for whatever keeps the build up.
      record.let: record =>
        val chose: List[Text] = provision.universal(recipe) + recipe.options

        record.note(recipe.step.reference, realm(recipe.step), key, chose)

      def reused(entry: Caching.Entry): Running | Verdict =
        place(recipe.step, entry)

        // What a build made and did not live to file is filed by the build which finds it.
        if entry.unfiled then
          val universe: Text = realms.at(recipe.step).or(plan.universe)
          val atoms: Liras.Atoms = if recipe.java.nil then Liras.Atoms.Sought(classpath(recipe)) else Liras.Atoms.Opaque
          Caching.file(entry, recipe.step.reference, universe, atoms)

        if entry.sources == 0 then Verdict.Vacant else Verdict.Reused(entry)

      def led(lead: Optional[Underway.Lead]): Running | Verdict = Caching.pending().lay(unstarted): pending =>
       val directory: Text = t"$pending/classes"

       path(directory).lay(unstarted): target =>
        copy(recipe.resources, directory)

        if files.nil && javas.nil then
          seal(recipe, pending, key, 0, Nil, 0L)
          Verdict.Vacant
        else
          val jars: List[Text] = recipe.plugins.map(packaged(_))
          val plugins: List[Text] = jars.map { jar => t"-Xplugin:$jar" }

          val universal: List[Text] = provision.universal(recipe)

          val informed: List[Text] =
            manifest(recipe, key, universal + recipe.options).lay(List[Text]()): file =>
              List(t"-Xmacro-settings:build.manifest=$file")

          val options: List[Text] =
            stated(recipe) + plugins + informed + rooted

          val entries: List[Text] = classpath(recipe)

          // What the compiler was given, beside what it made, for whoever wonders.
          Caching.ensure(kept(recipe.step))
          path(t"${kept(recipe.step)}/options").let: file =>
            val written: List[Text] =
              options + List(t"-d", directory, t"-classpath", entries.join(t":"))

            Filing.replace(file, written.join(t"", t"\n", t"\n"))

          // The task holds the monitor it runs under, which outlives the build; it is vouched
          // pure so that those running can be kept in a list. Each source is read in it, and
          // is named by its path, which is how a diagnostic names it.
          val advance: Advance = begun(recipe.step)

          // Where the step is compiled: on another machine of the swarm, if one has its turn
          // and room, and otherwise here. A plugin the compiler's own backend needs is one
          // of its options, and travels as the others do.
          // A step which crosses to another universe is compiled here, where that is.
          val labour: Double =
            Scheduling.Model.here.work(t"${plan.universe} ${recipe.step.reference}", heft(files + javas))

          val seat: Optional[Farm.Line] =
            if !recipe.crossings.nil then Unset else policy match
              case Scheduling.Policy.Learned =>
                val state: Scheduling.State =
                  Scheduling.State
                    ( locals(), 0, 0, Scheduling.active(), telemetry.outside, telemetry.pressure )

                Farm.place
                  ( Scheduling.roomy(Scheduling.Model.here, state), labour,
                    Scheduling.Model.here.rate(Scheduling.active() + 1), entries )

              case _ =>
                Farm.seat(locals() < policy.width)
          if seat.absent then
            locals.since(_ + 1)
            Scheduling.active.since(_ + 1)

          telemetry.start(recipe.step.reference)
          val how: Atomic.Ref[Text] = Atomic.Ref(t"unknown")
          val took: Atomic[Long] = Atomic(-1L)
          val place: Atomic.Ref[Text] = Atomic.Ref(seat.lay(t"here")(_.name))
          val told: List[Text] = stated(recipe)
          val carried: List[Text] = told.filter(_.starts(t"-Xplugin:")).map(_.skip(9))

          val job: Farm.Job =
            Farm.Job
              ( key, recipe.step.reference, realms.at(recipe.step).or(plan.universe), root,
                told.filter(!_.starts(t"-Xplugin:")), carried + jars, entries, files, javas,
                laid(recipe.resources), recipe.stack.or(Dotty.stack),
                recipe.javaStack.or(Dotty.stack), pending, labour )

          val progress: Compiler.Progress -> Unit =
            scala.caps.unsafe.unsafeAssumePure: (progress: Compiler.Progress) =>
              advance.state() = progress
              watch.advance(recipe.step.reference, progress.complete)
              lead.let(_.advance(progress))
              gauge()

          val over: Latch = Latch()
          val stop: Halting.Stop = lead.lay(Halting.Stop())(_.stop)
          val leave: () -> Boolean =
            lead.lay[() -> Boolean] { () => stop.stop(); true } { lead => () => lead.leave() }

          val task: Task[Dotty.Run] =
            scala.caps.unsafe.unsafeAssumePure:
              async:
                def read(files: List[Text]): Map[Text, Text] = Map.build: texts =>
                  files.each: file =>
                    texts(file) = path(file).let(Filing.text(_)).or(t"")

                def both(): Dotty.Run =
                  Dotty.both
                    ( options, entries, read(files + javas), read(javas), !files.nil, target,
                      directory, recipe.stack.or(Dotty.stack), recipe.javaStack.or(Dotty.stack) )
                    ( progress, stop )

                val count: Int = (files + javas).count { _ => true }
                val here: Atomic[Boolean] = Atomic(seat.absent)

                // What was compiled is kept before the step is said to be done, so that
                // whatever is compiled against it finds it where it is kept; and what was
                // not is thrown away. A step which another machine was given, and did not
                // compile or fail to, is compiled here as if it had never been given.
                //
                // A compiler which was stopped may have written some of the step's classes
                // and not the rest, and what it says its result was means nothing: so where
                // it wrote is thrown away, nothing of it is kept, and its leader gives the
                // step up without saying how it ended, so that it is not remembered to have
                // failed and whatever follows it compiles the step for itself.
                try
                  seat.let(Farm.compile(_, job)(progress)) match
                    case result: Farm.Result =>
                      how() = ending(result.run)
                      took() = result.run.millis

                      val kept: Optional[Caching.Entry] =
                        if result.run.result == Compiler.Result.Success
                        then take(recipe, pending, key, count, result)
                        else
                          Caching.discard(pending)
                          Unset

                      lead.let(_.land(result.run, kept, root))
                      result.run

                    case _ =>
                      if !here.swap(true) then
                        locals.since(_ + 1)
                        Scheduling.active.since(_ + 1)
                        place() = t"here, after ${place()}"

                      val run: Dotty.Run = both()
                      how() = ending(run)
                      took() = run.millis

                      val kept: Optional[Caching.Entry] =
                        if run.result == Compiler.Result.Success && !run.cancelled
                        then seal(recipe, pending, key, count, run.notices, run.millis)
                        else
                          Caching.discard(pending)
                          Unset

                      if !run.cancelled then lead.let(_.land(run, kept, root))
                      run

                finally
                  lead.let(_.abandon())
                  if here() then
                    locals.since(_ - 1)
                    Scheduling.active.since(_ - 1)

                  telemetry.end(recipe.step.reference, place(), how(), took())
                  band.end(advance, now())
                  gauge()
                  over.release()
                  pulse.release()

          enrolled(Running(recipe.step, task, (files + javas).count { _ => true }, pending, over, leave))

      // A step with nothing to compile is made at once, and is not worth waiting on another for.
      if found.present then found.lay(unstarted)(reused(_))
      else if files.nil && javas.nil then led(Unset)
      else Underway.claim(key, plan.label, fresh) match
        case follow: Underway.Follow =>
          if fresh then led(Unset) else followed(recipe.step, follow, (files + javas).count { _ => true })

        case lead: Underway.Lead =>
          leading(lead, key)(reused(_))(led(lead))

    def finish(running: Running): Verdict =
      def crashed: Verdict =
        running.pending.let(Caching.discard(_))
        Verdict.Crashed(Unset)

      // The step, started again: by a build whose leader gave up, which now leads or finds
      // another to follow.
      def again: Verdict =
        recipes.at(running.step).lay[Running | Verdict](Verdict.Vacant)(start(_)) match
          case verdict: Verdict => verdict
          case started: Running => finish(started)

      // Where what is said of the step is from, if this build did not compile it.
      val origin: Optional[Text] = running.follow.let: follow =>
        if follow.settled then t"as when it was last compiled"
        else t"as it was compiled for another build, of ${follow.by}"

      // The step is waited for until it ends, or until the build has been cancelled for
      // as long as it will wait. A step which has not ended by then is left: whatever is
      // compiling it clears up after it, when it ends.
      var ended: Boolean = false
      var left: Boolean = false

      while !ended && !left do
        ended = running.over.await(50L)
        if !ended then left = overdue()

      current.remove(running.step.reference)

      if !ended then Verdict.Cancelled else safely(running.task.await()).lay[Verdict](crashed): run =>
        if run.cancelled then Verdict.Cancelled
        else if running.follow.lay(false)(_.outcome.absent) then (if cancelled then Verdict.Cancelled else again)
        else run.result match
          case Compiler.Result.Success =>
            Verdict.Compiled(run.notices, running.sources, run.millis, origin)

          case Compiler.Result.Failure =>
            Verdict.Failed(run.notices, run.millis, origin)

          case Compiler.Result.Crash(trace) =>
            if running.follow.present then again else Verdict.Crashed(trace)

    def notices(notices: List[Compiler.Notice]): Unit =
      val diagnostics: List[Block] = rendered(notices.map(brief(_)), root)

      if !diagnostics.nil then
        journal.found(diagnostics)
        journal.line(t"")

    def report(step: Plan.Step, verdict: Verdict): Unit =
      ended.since(_ + 1)

      watch.end
        ( step.reference,
          verdict match
            case Verdict.Unreached(_) | Verdict.Cancelled => Builds.Standing.Skipped
            case verdict => if verdict.done then Builds.Standing.Done else Builds.Standing.Failed )

      heard(step, verdict)
      said(step, verdict)

    // What the step's compiler said is the watch's to keep, for whatever publishes it: as
    // it was said now, or as the entry records it of when the step was last compiled.
    def heard(step: Plan.Step, verdict: Verdict): Unit =
      val notices: Optional[List[Compiler.Notice]] = verdict match
        case Verdict.Compiled(found, _, _, _) => found
        case Verdict.Failed(found, _, _)      => found
        case Verdict.Reused(entry)            => entry.said.let(Caching.notices(_, root))
        case _                                => Unset

      notices.let: notices =>
        sourced.getOrElse[Optional[List[(Text, Text)]]](step.reference, Unset).let: sources =>
          watch.hear(step.reference, Builds.Heard(sources, notices))

    def said(step: Plan.Step, verdict: Verdict): Unit = verdict match
      case Verdict.Compiled(found, sources, millis, origin) =>
        val files: Text = if sources == 1 then t"1 file" else t"$sources files"
        val from: Text = origin.lay(t"") { origin => t", $origin" }
        journal.line(t"  ✓ ${step.reference}: $files in ${Timing.show(millis)}$from")
        notices(found)

      case Verdict.Failed(found, millis, origin) =>
        val from: Text = origin.lay(t"") { origin => t", $origin" }
        journal.line(t"  ✗ ${step.reference}: failed in ${Timing.show(millis)}$from")
        notices(found)

      case Verdict.Crashed(trace) =>
        journal.line(t"  ✗ ${step.reference}: the compiler crashed")
        trace.let: trace => journal.trace(List(Block.Trace.of(trace)))

      case Verdict.Cancelled =>
        journal.line(t"  - ${step.reference}: cancelled")

      case Verdict.Vacant =>
        journal.line(t"  · ${step.reference}: nothing to compile")

      case Verdict.Reused(entry) =>
        val files: Text = if entry.sources == 1 then t"1 file" else t"${entry.sources} files"

        val noted: Text =
          if entry.warnings == 0 then t""
          else if entry.warnings == 1 then t"; its compiler had 1 thing to say of it"
          else t"; its compiler had ${entry.warnings} things to say of it"

        journal.line(t"  ✓ ${step.reference}: $files, as compiled before$noted")

      case Verdict.Obstructed(reasons) =>
        journal.line(t"  ✗ ${step.reference}: not built")
        reasons.each { reason => journal.line(t"      $reason") }

      case Verdict.Unreached(need) =>
        journal.line(t"  - ${step.reference}: not built, since ${need.reference} was not")

    // What is known of each step before any is compiled, by its name: how much there is of
    // it, and how much of the build waits on it. A step's chain is its own weight and that of
    // the heaviest chain of the steps which need it, and its weight is the size of its
    // sources, until how long it takes is known.
    val tasks: TrieMap[Text, Scheduling.Task] = TrieMap()

    def survey(): Unit =
      val dependents: TrieMap[Text, List[Text]] = TrieMap()
      val chains: TrieMap[Text, Double] = TrieMap()
      val sizes: TrieMap[Text, (Int, Long)] = TrieMap()

      def size(file: Text): Long = Disk.size(file)

      order.each: step =>
        val files: List[Text] = recipes.at(step).lay(List[Text]()): recipe =>
          sources(recipe) + recipe.java.bind(Construction.files(root, _))

        var bytes: Long = 0L
        files.each { file => bytes += size(file) }
        sizes(step.reference) = (files.count { _ => true }, bytes)

        plan.steps.successors(step).to[List].each: need =>
          dependents(need.reference) = step.reference :: dependents.getOrElse(need.reference, Nil)

      def chain(step: Text): Double =
        chains.getOrElse[Optional[Double]](step, Unset).or:
          var most: Double = 0.0
          dependents.getOrElse(step, Nil).each { dependent => most = most.max(chain(dependent)) }
          val bytes: Long = sizes.getOrElse(step, (0, 0L))(1)

          // A chain is weighed in the seconds its steps take, where the policy has learned
          // them, and otherwise in the bytes of their sources.
          val own: Double = policy match
            case Scheduling.Policy.Learned => labour(step, bytes)
            case _                         => bytes.toDouble + 1.0

          chains(step) = own + most
          own + most

      def labour(step: Text, bytes: Long): Double =
        Scheduling.Model.here.work(t"${plan.universe} $step", bytes)

      order.each: step =>
        val name: Text = step.reference
        val (files, bytes) = sizes.getOrElse(name, (0, 0L))
        val needed: Int = dependents.getOrElse(name, Nil).count { _ => true }
        val work: Double = if policy == Scheduling.Policy.Learned then labour(name, bytes) else 0.0
        val task: Scheduling.Task = Scheduling.Task(name, files, bytes, needed, chain(name), work)
        tasks(name) = task
        telemetry.task(task, plan.steps.successors(step).to[List].map(_.reference))

    // The build, a step at a time. A step is ready once every step it needs has its verdict.
    // One which is ready and has nothing to compile is dealt with at once: it has no
    // sources, or was compiled before, or cannot be compiled at all. The rest are offered to
    // the scheduler together, which says which to start now, if any, and it is asked again
    // whenever anything has changed: a step has started, or one has ended, or a moment has
    // passed. Whichever step ends first is the next whose verdict is known. `verdicts` is
    // every step whose end is known.
    def proceed
      ( waiting0: List[Plan.Step], running0: List[Running], verdicts0: Map[Plan.Step, Verdict] )
    :   Map[Plan.Step, Verdict] =

      var waiting: List[Plan.Step] = waiting0
      var running: List[Running] = running0
      var verdicts: Map[Plan.Step, Verdict] = verdicts0
      var over: Boolean = false
      var aimed: Int = 0
      var aimedAt: Int = -1
      var aimedWhen: Long = 0L
      val begun0: TrieMap[Text, Long] = TrieMap()

      def settled(step: Plan.Step): Boolean =
        plan.steps.successors(step).to[List].exists { need => !verdicts.defines(need) } == false

      def unmet(step: Plan.Step): Optional[Plan.Step] =
        plan.steps.successors(step).to[List].seek: need =>
          !verdicts.at(need).let(_.done).or(false)

      // Whether a step would be compiled if it were started now.
      def heavy(step: Plan.Step): Boolean =
        if unmet(step).present then false else recipes.at(step).lay(false): recipe =>
          if crate(recipe) then true else
            val files: List[Text] = sources(recipe)
            val javas: List[Text] = recipe.java.bind(Construction.files(root, _))

            if files.nil && javas.nil then false
            else fresh || Caching.lookup(keyed(recipe, files, javas)).absent

      def tasked(step: Plan.Step): Scheduling.Task =
        tasks.getOrElse(step.reference, Scheduling.Task(step.reference, 0, 0L, 0, 0.0))

      // How many steps at once the rest of the build is forecast to end soonest with. It is
      // worked out again when a step has ended or a second has passed, and not for every
      // step which is offered. A step being compiled is taken to have left what it has not
      // had time to do; one compiled before is counted as if it were not, until it is ready.
      def aim(): Int =
        val now: Long = aviation.now().long
        val ended: Int = verdicts.size

        if aimed > 0 && ended == aimedAt && now - aimedWhen < 1000L then aimed else
          val model: Scheduling.Model = Scheduling.Model.here
          val rate: Double = model.rate(Scheduling.active().max(1))
          var pending: List[Scheduling.Pending] = Nil
          val mine: Text = t"${halt.name}/${plan.universe}:"

          def add(step: Plan.Step, begun: Boolean): Unit =
            val task: Scheduling.Task = tasked(step)

            val work: Double =
              if !begun then task.work else
                val since: Long = begun0.getOrElse(step.reference, now)
                (task.work - (now - since)/1000.0*rate).max(task.work*0.1)

            val needs: List[Text] =
              plan.steps.successors(step).to[List].filter { need => !verdicts.defines(need) }
              . map { need => t"$mine${need.reference}" }

            pending = Scheduling.Pending(t"$mine${step.reference}", work, task.chain, needs, begun) :: pending

          waiting.each(add(_, false))
          running.each { running => add(running.step, true) }

          // The forecast is of every build the daemon is carrying out, since the machine is
          // theirs together: each says what it has left, and all aim for the same number.
          halt.pending() = pending
          val all: List[Scheduling.Pending] = if halt.name == t"" then pending + Halting.pending else Halting.pending
          aimed = Scheduling.aim(model, all, telemetry.outside/Scheduling.appetite)
          aimedAt = ended
          aimedWhen = now
          aimed

      def choose(ready: List[Plan.Step]): Optional[Plan.Step] =
        if ready.nil then Unset else
          val state: Scheduling.State =
            Scheduling.State
              ( locals(), if policy == Scheduling.Policy.Learned then Farm.vacancies else Farm.spare,
                running.count { _ => true }, (Scheduling.active() - Halting.younger(halt)).max(locals()),
                telemetry.outside,
                telemetry.pressure, if policy == Scheduling.Policy.Learned then aim() else 0,
                Halting.elder(halt) )

          Scheduling.decide(policy, ready.map(tasked(_)), state).let: task =>
            ready.seek(_.reference == task.step)

      def begin(step: Plan.Step): Unit =
        waiting = waiting.filter(_ != step)

        def attempt(): Running | Verdict =
          recipes.at(step).lay[Running | Verdict](Verdict.Vacant): recipe =>
            val reasons: List[Text] = obstacles(recipe)
            if reasons.nil then start(recipe) else Verdict.Obstructed(reasons)

        val need: Optional[Plan.Step] = unmet(step)

        val begun: Running | Verdict =
          if need.absent then attempt() else need.lay[Running | Verdict](Verdict.Vacant): need =>
            Verdict.Unreached(need)

        begun match
          case verdict: Verdict =>
            report(step, verdict)
            verdicts = verdicts + Map(step -> verdict)

          case started: Running =>
            begun0(step.reference) = now()
            running = running + List(started)

      def conclude(ended: Running): Unit =
        val verdict: Verdict = finish(ended)
        report(ended.step, verdict)
        running = running.filter(_.step != ended.step)
        verdicts = verdicts + Map(ended.step -> verdict)

      while !over do
        gauge()
        val ready: List[Plan.Step] = if cancelled then Nil else waiting.filter(settled(_))
        val light: Optional[Plan.Step] = ready.seek(!heavy(_))
        val held: Boolean = halt.held

        // A build which is paused has nothing for the forecast, and nothing waiting which
        // another build should make room for.
        if held then halt.pending() = Nil

        val next: Optional[Plan.Step] =
          if light.present then light else if held then Unset else choose(ready)

        // What is ready and was not started is what this build would compile if it were
        // let, which the builds that began after it wait for.
        halt.wanting() = if next.present || held then 0 else ready.count { _ => true }
        halt.compiling() = locals()

        if next.present then next.let(begin(_)) else
          val ended: Optional[Running] = running.seek(_.over.released)

          if ended.present then ended.let(conclude(_))
          else if running.nil then
            // Nothing is being compiled for this build, so nothing of its own will change:
            // a step which was deferred is started whatever the scheduler said, and with
            // none the build is over. A build which is paused, or which waits for one that
            // began before it, waits on.
            if ready.nil then over = true
            else if held || Halting.elder(halt) > 0 then pulse.await(50L)
            else ready.seek { _ => true }.let(begin(_))
          else if overdue() then running.seek { _ => true }.let(conclude(_))
          else pulse.await(50L)

      verdicts

    // Each artifact of a module which was built is linked, one at a time: a linker has the
    // whole machine to itself. What it says is shown, and whether it failed is counted.
    val unlinked: Atomic[Int] = Atomic(0)

    // The key of each artifact, by its name, for one which is made of another.
    val keys: TrieMap[Text, Text] = TrieMap()

    def link(verdicts: Map[Plan.Step, Verdict]): Unit = products.each: (step, product) =>
      val name: Text = t"${step.reference} ${product.path}"
      val abandoned: Boolean = cancelled

      // Where an artifact is, which is by the universe it is made from.
      def place(step: Plan.Step, product: Model.Product): Text =
        t"${kept(step)}/artifacts/${product.path}"

      def wit(step: Plan.Step): Optional[Text] =
        modules.at(step).let: (_, module) =>
          module.source.seek(_.form == t"wit").let: source =>
            val glob: Text = source.glob
            t"$root/${if glob.ends(t"/**") then glob.skip(3, Rtl) else glob}"

      if !verdicts.at(step).let(_.done).or(false) then
        unlinked.since(_ + 1)
        journal.line(t"  - $name: not made, since ${step.reference} was not built")
      else if abandoned then
        unlinked.since(_ + 1)
        journal.line(t"  - $name: not made, since the build was cancelled")
      else
        // Nothing is linked while the daemon is paused.
        while halt.held && !cancelled do
          gauge()
          pulse.await(200L)

        linking() = name
        gauge()

        // An image is of a component, and is described by the WIT and the world of it.
        val source: Optional[(Plan.Step, Model.Product)] = assembled(step, product)
        val origin: Plan.Step = source.lay(step)(_(0))

        val world: Optional[Text] =
          source.lay(product)(_(1)).set.seek(_.key == Linking.world).let(_.value)

        val native: (List[Text], List[Text]) =
          if Linking.family(product.`type`) != Linking.executable then (List[Text](), List[Text]())
          else libraries(step)

        // An artifact is kept as a step is, by what it is made from: every byte of every
        // step it is made of, since a linker is given bytes and not interfaces, with what
        // the artifact is and is told, and whatever else its linker is given.
        val entries: List[Text] = exports.at(step).or(Nil)

        val key: Text =
          Caching.key
            ( List
                ( t"artifact ${product.`type`} ${product.path}",
                  t"linker ${Dotty.version} ${backend.lay(t"none")(_.version.or(t""))}",
                  t"world ${world.or(t"")}" ) +
                product.set.map { setting => t"set ${setting.key} ${setting.value}" } +
                among(entries).map { part => t"step ${entry(part).lay(t"absent")(_.content)}" } +
                (entries.filter(!made.defines(_)) + runtime).map { file => t"library ${Caching.digest(file)}" } +
                bound.at(step).or(Nil).map { library => t"bound $library" } +
                Linking.clients(product.`type`) +
                native(0).map { directory => t"at $directory" } +
                wit(origin).lay(List[Text]()) { wit => List(t"wit ${Caching.digest(wit)}") } +
                android(step).lay(List[Text]()) { jar => List(t"platform ${Caching.digest(jar)}") } +
                source.lay(List[Text]()) { (from, part) => List(t"of ${keys.getOrElse(t"${from.reference} ${part.path}", t"")}") } )

        keys(name) = key
        val file: Text = place(step, product)
        val had: Optional[Text] = if fresh || !native(1).nil then Unset else Caching.artifact(key)
        val began: Long = now()

        def linked(): Linking.Linked = Caching.pending().lay(Linking.Linked.Failed(Nil, 0L)): pending =>
          // An executable of a crate was linked when the crate was compiled, and is where
          // the crate is.
          def taken(): Linking.Linked =
            val made: Optional[Text] = recipes.at(step).let: recipe =>
              triple(step).let: triple =>
                t"${out(step)}/${Rust.program(Rust.name(step.module, recipe.rustc), triple)}"

            val target: Text = t"$pending/artifact/${product.path}"

            made.let(path(_)).let(Filing.data(_)).lay(Linking.Linked.Failed(List(t"its crate made no executable, having no main.rs"), now() - began)): data =>
              path(target).let(Filing.replace(_, data))
              Rust.runnable(target)
              Linking.Linked.Done(target, Caching.size(target), now() - began, Nil)

          val outcome: Linking.Linked =
            if recipes.at(step).lay(false)(crate(_)) then taken() else Linking.link:
              Linking.Job
                ( kind      = product.`type`,
                  classes   = out(step),
                  classpath = distinct(resolved(entries).filter(_ != out(step)) + runtime),
                  settings  = product.set,
                  scratch   = t"${kept(step)}/link",
                  file      = t"$pending/artifact/${product.path}",
                  wit       = wit(origin),
                  made      = source.let(place(_, _)),
                  world     = world,
                  platform  = android(step),
                  keystore  = if Linking.family(product.`type`) != Linking.apk then Unset
                              else Linking.keystore(t"$store/android"),
                  libraries = native(0),
                  lacking   = native(1) )

          outcome match
            case Linking.Linked.Done(_, bytes, millis, said) =>
              val entry: Text = Caching.keep(pending, key, name, fresh).or(pending)

              if Caching.deliver(entry, t"${kept(step)}/artifacts")
              then Linking.Linked.Done(file, bytes, millis, said)
              else Linking.Linked.Failed(List(t"it could not be written to $file"), millis)

            case failed =>
              Caching.discard(pending)
              failed

        // One which is kept is copied to where the build has its artifacts, and not linked.
        val again: Boolean = had.lay(false)(Caching.deliver(_, t"${kept(step)}/artifacts"))

        // One which another build is linking is waited for, and is then kept (`Underway`).
        def alone(): Linking.Linked = Underway.alone(key):
          val late: Optional[Text] = if fresh || !native(1).nil then Unset else Caching.artifact(key)

          if late.lay(false)(Caching.deliver(_, t"${kept(step)}/artifacts"))
          then Linking.Linked.Done(file, Caching.size(file), now() - began, List(t"as linked before"))
          else linked()

        val result: Linking.Linked =
          if again then Linking.Linked.Done(file, Caching.size(file), now() - began, List(t"as linked before"))
          else alone()

        linking() = t""

        result match
          case Linking.Linked.Done(file, bytes, millis, said) =>
            journal.line(t"  ✓ $name: ${bytes/1024} KiB in ${Timing.show(millis)}, at $file")
            said.each { message => journal.line(t"      $message") }

          case Linking.Linked.Failed(said, millis) =>
            unlinked.since(_ + 1)
            journal.line(t"  ✗ $name: not made, in ${Timing.show(millis)}")
            said.each { message => journal.line(t"      $message") }

      ended.since(_ + 1)
      gauge()

    def carried(): Map[Plan.Step, Verdict] =
      survey()
      val verdicts: Map[Plan.Step, Verdict] = try proceed(order, Nil, Map()) finally telemetry.close()

      // What the build measured of its steps is learned from, unless it was stopped.
      if !cancelled && Telemetry.recording then
        Scheduling.Model.here.learn(telemetry.observations(t"${plan.universe} "))
        Scheduling.Model.keep()

      link(verdicts)
      verdicts

    val began: Long = now()
    // The work is done once, however it is come by: behind the board, or without it if the
    // terminal will not show one.
    lazy val outcome: Map[Plan.Step, Verdict] =
      if board.absent then carried() else
        // The band's rows go by the clock, and not only when a step says something, so
        // while there is a board its gauges are painted several times a second.
        val ticking: Atomic[Boolean] = Atomic(true)

        val ticker: Task[Unit] =
          scala.caps.unsafe.unsafeAssumePure:
            async:
              while ticking() do
                snooze(0.1*Second)
                if ticking() then try gauge() catch case _: Exception => ()

        try carried() finally ticking() = false

    // The work holds the monitor the board's painter is also given, which the two do not
    // contend for; it is vouched pure so that it can be handed to the board.
    val work: () -> Map[Plan.Step, Verdict] =
      scala.caps.unsafe.unsafeAssumePure(() => outcome)

    val verdicts: Map[Plan.Step, Verdict] = shown(work)

    val steps: Int = order.count { _ => true }
    val built: Int = order.count { step => verdicts.at(step).let(_.done).or(false) }

    // A board which was left stops the invocation, whatever else it was to build.
    val stopped: Boolean = cancelled

    if stopped then
      halt.stop()
      record.let(_.abandoned() = true)

    watch.close:
      if stopped then Builds.abandoned
      else if built < steps || unlinked() > 0 then Builds.failed
      else Builds.built
    val links: Int = products.count { _ => true }

    journal.replay()
    Err.println(t"")
    val time: Text = Timing.show(now() - began)

    val artifacts: Text =
      if links == 0 then t"" else if links == 1 then t" and 1 artifact" else t" and $links artifacts"

    if stopped && (built < steps || unlinked() > 0) then
      val target: Text = plan.label
      Err.println(t"fury: the build of $target was cancelled: $built of $steps steps were built, in $time")
      Tool.Aborted
    else if built < steps then
      val target: Text = plan.label
      Err.println(t"fury: $target was not built: $built of $steps steps were, in $time")
      Tool.Failed
    else if unlinked() > 0 then
      val count: Int = unlinked()
      Err.println(t"fury: built ${plan.label}, and $count of its $links artifacts were not linked")
      Tool.Failed
    else
      val reused: Int =
        order.count { step => verdicts.at(step).lay(false) { case Verdict.Reused(_) => true; case _ => false } }

      val again: Text = if reused == 0 then t"" else t" ($reused as compiled before)"

      // What a file of the modules built is made from: each as it is in the cache, with the
      // atoms its file there has, once that is written; and where it has none, the atoms are
      // to be made again, so that what stops them is said.
      ledger.let: ledger =>
        Caching.settled()

        plan.targets.each: step =>
          entry(step).let: entry =>
            val atoms: Liras.Atoms =
              Caching.atomization(entry.key).lay[Liras.Atoms]
                ( recipes.at(step).lay[Liras.Atoms](Liras.Atoms.Opaque): recipe =>
                    Liras.Atoms.Sought(classpath(recipe)) )
                ( Liras.Atoms.Filed(_) )

            ledger.parts(t"${step.reference} ${plan.universe}") = Liras.Part(plan.universe, entry.classes, atoms)

            val entries: List[Text] = exports.at(step).or(Nil)

            val before: List[(Text, Text)] =
              among(entries).bind { part => placed.getOrElse[Optional[Caching.Entry]](part, Unset) match { case kept: Caching.Entry => List((kept.classes, kept.content)); case _ => List[(Text, Text)]() } } +
                (entries.filter(!made.defines(_)) + standard).map { file => (file, Caching.digest(file)) }

            ledger.paths(t"${step.reference} ${plan.universe}") = before

      val count: Text = if steps == 1 then t"1 step" else t"$steps steps"
      Out.println(t"fury: built ${plan.label}: $count$again$artifacts in $time, into $home")
      Exit.Ok
