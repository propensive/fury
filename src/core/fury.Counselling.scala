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
// **Not yet.** It builds nothing itself: a module's dependencies are built by whoever
// builds, with `fury build` or `fury editor`. It publishes nothing a compiler said (§4).
object Counselling:
  // How often it is looked at whether a configuration may have changed, in milliseconds.
  val interval: Long = 1000L

  // What the front is given of a source: Fury's own account of it, for a session's document.
  def said(session: Text, path: Text, found: Configuring.Configuration): Counsel.Configured =
    Counsel.Configured
      ( session, path, found.build, found.module, found.universe, found.compiler,
        found.release, found.options, found.classpath, found.sources, found.output,
        found.ready, found.stamp )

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

    def launcher: List[Text] = List(t"fury", t"about")

    def interests: List[Interest] =
      List(Interest(Counsels.configuration, t"primary", List(t"scala"), Nil, false, 100))

    // A source's configuration is said, and then the request is answered; a file of no
    // build, or of no module of its build, is one Fury knows nothing of.
    override def ask(request: LspService.Request): Unit =
      import environments.javaBaseEnvironment

      if request.method != Counsels.configuration then request.fail(LspService.unknown).unit
      else
        val found: Optional[Configuring.Configuration] =
          try Configuring.of(request.path) catch case _: Exception => Unset

        found.lay(request.fail(LspService.unknown).unit): found =>
          spoken.put(found.build, java.lang.Long.valueOf(written(found.build)))
          configure(said(request.session, request.path, found))
          request.answer().unit

    // Whether a build has ended since `builds` had, or a build file which was spoken of has
    // been written since: what was said may then no longer be so.
    private def stale(builds: Int): Boolean =
      var changed: Boolean = ended != builds

      spoken.forEach: (file, before) =>
        val now: Long = written(file.nn)

        if now != before.nn.longValue then
          spoken.put(file.nn, java.lang.Long.valueOf(now))
          changed = true

      changed

    // While there is a front, it is looked at each second whether what was said may have
    // changed, and the front is told if it may have.
    override def joined(): Unit =
      if watching.compareAndSet(false, true) then
        val watch: Thread = Thread(new Runnable:
          def run(): Unit =
            var builds: Int = ended

            try
              while attached do
                Thread.sleep(interval)

                if stale(builds) then
                  builds = ended
                  refresh(Counsels.configuration).unit

            finally watching.set(false))

        watch.setDaemon(true)
        watch.setName("fury-counselling")
        watch.start()

  // Its release is the tool's own, read as `Tool#version` reads it, since the tool is made
  // with the service.
  private def release: Text =
    pyrocosm.Resources.text(t"META-INF/pyrocosm/fury/version").let(_.trim).or(t"unknown")

  val service: Counsellor = Counsellor(release)
