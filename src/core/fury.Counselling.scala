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

import pyrocosm.{Counsel, Counsels, Interest, LspService}

// Fury's part in the language server (doc/lsp.md §2, §3), which every daemon of Fury runs
// from its start: it links to the machine's hub, where the front is, and says what a source
// is compiled with when the front asks, which is when an editor opens one. It is asked
// nothing of Scala, and is told nothing of what is typed.
//
// What it says is `Configuring`'s, for which nothing is built; so a source whose module's
// dependencies are not built yet has a configuration which is not ready, and is given
// another when something has built them. Fury is not told which documents an editor has, so
// it does not say which have changed: when a build ends here, or a build file it has spoken
// of is written, it says that configurations should be asked for again, and the front asks
// for each document which is open.
//
// A source whose module is not ready has that module built (`Headless`), from disk, as soon
// as it is asked about: the build fetches what the module takes from beyond the build and
// makes what it is compiled against, and when it ends, however it ends, the front is told
// to ask again. A build which did not make the module ready is not begun again until
// something it would read has been written, so that what cannot be built is not built
// without end.
//
// **Not yet.** It publishes nothing a compiler said (§4), and the build it begins is shown
// where the daemon's builds are, and not in the editor.
object Counselling:
  // How often it is looked at whether a configuration may have changed, in milliseconds.
  val interval: Long = 1000L

  // How many times it is looked at whether a configuration may have changed, between
  // looking at whether what a build would read has: that is to ask when each source was
  // written, which is more to ask.
  val patience: Int = 5

  // A build which was begun for a module which was not ready: all that is asked of it is
  // whether it is still being carried out.
  abstract class Begun:
    def running: Boolean

  // A module which was not ready when it was last asked about: a source of it, the build
  // which was begun for it, and what that build had to read (`Configuring.state`), as it
  // was when the build began and as it was when it was last looked at.
  private final class Wanting(val path: Text, val begun: Begun, val state: Text):
    val seen: juca.AtomicReference[Text] = juca.AtomicReference(state)
    val over: juca.AtomicBoolean = juca.AtomicBoolean(false)

  // What the front is given of a source: Fury's own account of it, for a session's document.
  def said(session: Text, path: Text, found: Configuring.Configuration): Counsel.Configured =
    Counsel.Configured
      ( session, path, found.build, found.module, found.universe, found.compiler,
        found.release, found.options, found.classpath, found.sources, found.output,
        found.ready, found.stamp )

  // What a module is known by among those which were not ready.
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

    // The modules which were not ready when last asked about, by build file, module and
    // universe.
    private val wanting: juc.ConcurrentHashMap[Text, Wanting] = juc.ConcurrentHashMap()

    def launcher: List[Text] = List(t"fury", t"about")

    def interests: List[Interest] =
      List(Interest(Counsels.configuration, t"primary", List(t"scala"), Nil, false, 100))

    // How often what a build would read is looked at, in looks at everything else.
    protected def scanned: Int = patience

    // A build of a module is begun, as the daemon builds for a caller which is not at a
    // terminal: the module itself, since only a build of it fetches what it alone takes
    // from beyond the build. Whether the module's own sources compile is not what is
    // wanted of it, and does not matter to it.
    protected def begin(found: Configuring.Configuration): Begun =
      val launch: Headless.Launch =
        Headless.launch(Disk.parent(found.build), List(found.module), found.universe, false)

      new Begun:
        def running: Boolean = launch.running

    // What a build of the module of a source would read of what the module needs.
    protected def state(path: Text): Text =
      import environments.javaBaseEnvironment

      val read: Optional[Text] = try Configuring.state(path) catch case _: Exception => Unset
      read.or(t"")

    // A module which is not ready is built, unless a build of it is being carried out, or
    // one has ended and nothing it would read has been written since.
    private def provide(path: Text, found: Configuring.Configuration): Unit =
      val now: Text = state(path)

      def next(before: Wanting | Null): Wanting =
        if before == null then Wanting(path, begin(found), now)
        else if !before.begun.running && before.state != now then Wanting(path, begin(found), now)
        else before

      wanting.compute(key(found), (_, before) => next(before)).unit

    // A source's configuration is said, and then the request is answered; a file of no
    // build, or of no module of its build, is one Fury knows nothing of. A module which is
    // not ready is then built.
    override def ask(request: LspService.Request): Unit =
      import environments.javaBaseEnvironment

      if request.method != Counsels.configuration then request.fail(LspService.unknown).unit
      else
        val found: Optional[Configuring.Configuration] =
          try Configuring.of(request.path) catch case _: Exception => Unset

        found.lay(request.fail(LspService.unknown).unit): found =>
          spoken.put(found.build, java.lang.Long.valueOf(written(found.build)))
          configure(said(request.session, request.path, found))
          request.answer()

          if found.ready then wanting.remove(key(found)).unit else provide(request.path, found)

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
        val wanted: Wanting = module.nn

        if !wanted.over.get() then
          if !wanted.begun.running then
            wanted.over.set(true)
            changed = true
        else if thorough then
          val now: Text = state(wanted.path)

          if now != wanted.seen.get().nn then
            wanted.seen.set(now)
            changed = true

      changed

    // While there is a front, it is looked at each second whether what was said may have
    // changed, and the front is told if it may have.
    override def joined(): Unit =
      if watching.compareAndSet(false, true) then
        val watch: Thread = Thread(new Runnable:
          def run(): Unit =
            var builds: Int = ended
            var looks: Int = 0

            try
              while attached do
                Thread.sleep(interval)
                looks += 1

                if stale(builds, looks%scanned == 0) then
                  builds = ended
                  refresh(Counsels.configuration).unit

            finally
              wanting.clear()
              watching.set(false))

        watch.setDaemon(true)
        watch.setName("fury-counselling")
        watch.start()

  // Its release is the tool's own, read as `Tool#version` reads it, since the tool is made
  // with the service.
  private def release: Text =
    pyrocosm.Resources.text(t"META-INF/pyrocosm/fury/version").let(_.trim).or(t"unknown")

  val service: Counsellor = Counsellor(release)
