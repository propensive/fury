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

import codepages.utf8Codepage
import errorDiagnostics.emptyDiagnostics
import proscenium.List
import pyrocosm.{Filing, Loopback}
import strategies.throwUnsafely

// Tests for what an agent is told over MCP: each answer `Answering` makes of the daemon's
// builds, of a build file in a scratch directory and of a build launched there; and the server
// itself (`McpServer`), asked as a client asks it, in JSON-RPC, by the way the web front-end
// answers `/mcp`. Nothing is compiled: the build which is launched is of a module the build
// file does not have, and is over as soon as that is found.
object McpTests extends Suite(m"Fury MCP tests"):
  private val source: Text = List(
    t"tel 1.0",
    t"",
    t"command image",
    t"  build lira/lira",
    t"",
    t"toolchain tools",
    t"  tool scalac",
    t"    version 3.9",
    t"    set encoding UTF-8",
    t"  tool javac",
    t"",
    t"project lira",
    t"  use tools",
    t"",
    t"  module lira",
    t"    source src/core/*.scala",
    t"").join(t"\n")

  // A project in a scratch directory, whose build file is `source`: `block` is given its root.
  private def project[result](source: Text)(block: Text => result): result =
    Filing.temporary: scratch =>
      val root: Text = scratch.encode
      java.nio.file.Files.writeString(java.nio.file.Path.of(root.s, "build.tel"), source.s)
      block(root)

  // The code of the error a question is refused with, or nothing if it is answered.
  private def refused(question: => Any): Text =
    try
      question
      t""
    catch case error: Api.Error => error.bolt.text

  // Elsinore needs Hamlet, which needs Yorick: a build of the build file in `root`.
  private def elsinore(root: Text): Builds.Watch =
    val needs: Map[Text, Set[Text]] =
      Map(t"elsinore" -> Set(t"hamlet"), t"hamlet" -> Set(t"yorick"), t"yorick" -> Set[Text]())

    val steps: Dag[Text] =
      unsafely(Dag(Set(t"elsinore", t"hamlet", t"yorick")) { step => needs.at(step).or(Set()) })

    Builds.open
      ( t"elsinore", root, steps, Map(t"elsinore" -> 1.0, t"hamlet" -> 2.0, t"yorick" -> 1.0) )

  private def wait(attempts: Int)(condition: => Boolean): Unit =
    if attempts > 0 && !condition then
      Thread.sleep(100)
      wait(attempts - 1)(condition)

  // A request to the server, as a client would POST it, answered in-process.
  private def post(session: Optional[Text], body: Text): Optional[Http.Response] =
    val headers: List[Http.Header] =
      List
        ( Http.Header(t"content-type", t"application/json"),
          Http.Header(t"accept", t"application/json, text/event-stream") ) +
        session.lay(Nil: List[Http.Header]): id => List(Http.Header(t"mcp-session-id", id))

    val request: Http.Request =
      Http.Request
        ( Http.Post, 1.1, Loopback.loopback, t"/mcp", headers, Loopback.spring(body.in[Data]) )

    McpServer.service.answer(request)

  private def rpc(id: Int, method: Text, params: Text): Text =
    t"""{"jsonrpc":"2.0","id":$id,"method":"$method","params":$params}"""

  private def call(session: Optional[Text], id: Int, tool: Text, arguments: Text): Text =
    post(session, rpc(id, t"tools/call", t"""{"name":"$tool","arguments":$arguments}"""))
    . let(Loopback.text(_)).or(t"")

  def run(): Unit =
    Leftovers.begin()

    suite(m"What the daemon answers"):
      test(m"the builds of a build file are listed, those in flight first"):
        val over: Builds.Watch = elsinore(t"/denmark/listed")
        val newer: Builds.Watch = elsinore(t"/denmark/listed")
        val running: Builds.Watch = elsinore(t"/denmark/listed")
        elsinore(t"/norway")
        over.close(Builds.built)
        newer.close(Builds.failed)
        val builds: List[Api.Build] = Answering.builds(t"/denmark/listed", Unset)

        ( builds.map(_.id) == List(running.id, newer.id, over.id),
          builds.map(_.outcome),
          builds.map(_.workspace).to[Set] )

      . assert(_ == (true, List(Unset, t"failed", t"built"), Set(t"/denmark/listed")))

      test(m"no more builds are listed than are asked for"):
        elsinore(t"/denmark/limited")
        elsinore(t"/denmark/limited")
        elsinore(t"/denmark/limited")
        Answering.builds(t"/denmark/limited", 2).count(_ => true)

      . assert(_ == 2)

      test(m"a build is shown step by step, each with what it needs"):
        val watch: Builds.Watch = elsinore(t"/denmark/shown")
        watch.end(t"yorick", Builds.Standing.Done)
        watch.advance(t"hamlet", 0.5)
        val detail: Api.BuildDetail = Answering.build(watch.id)

        ( detail.build.running, detail.build.ended, detail.steps.map(_.name),
          detail.steps.map(_.standing), detail.steps.map(_.completion),
          detail.steps.map(_.needs) )

      . assert:
          _ ==
            ( true, 1, List(t"elsinore", t"hamlet", t"yorick"),
              List(t"waiting", t"compiling", t"done"), List(0.0, 0.5, 1.0),
              List(List(t"hamlet"), List(t"yorick"), Nil) )

      test(m"a build nobody knows is refused with its code"):
        refused(Answering.build(t"nonesuch"))

      . assert(_ == t"↯/f.33.24.1")

      test(m"a build file with nothing wrong with it is valid"):
        project(source): root =>
          val checked: Api.Checked = Answering.check(root)
          (checked.file.ends(t"/build.tel"), checked.valid, checked.errors)

      . assert(_ == (true, true, 0))

      test(m"what is wrong with a build file is said, at its place and as it is printed"):
        project(t"tel 1.0\n\nproject lira\n  use Tools\n\n  module lira\n    sauce src\n"): root =>
          val checked: Api.Checked = Answering.check(root)

          ( checked.valid, checked.errors > 0, checked.diagnostics.map(_.severity).to[Set],
            checked.diagnostics.exists(_.line.present),
            checked.diagnostics.exists(_.text.contains(t"sauce")) )

      . assert(_ == (false, true, Set(t"error"), true, true))

      test(m"the modules and commands of a build file are listed"):
        project(source): root =>
          val declared: Api.Declared = Answering.modules(root)
          (declared.modules.map(_.reference), declared.commands.map(_.name))

      . assert(_ == (List(t"lira/lira"), List(t"image")))

      test(m"a directory with no build file is refused, whatever is asked of it"):
        Filing.temporary: scratch =>
          val root: Text = scratch.encode

          ( refused(Answering.check(root)), refused(Answering.modules(root)),
            refused(Answering.launch(root, List(t"lira/lira"), Unset, Unset)) )

      . assert(_ == (t"↯/f.33.24.3", t"↯/f.33.24.3", t"↯/f.33.24.3"))

      test(m"the modules of a build file with errors are refused"):
        project(t"tel 1.0\n\nproject lira\n  module lira\n    sauce src\n"): root =>
          refused(Answering.modules(root))

      . assert(_ == t"↯/f.33.24.4")

      test(m"a launch which names no module is refused"):
        project(source): root => refused(Answering.launch(root, List(t" "), Unset, Unset))

      . assert(_ == t"↯/f.33.24.5")

      test(m"a launch nobody knows is refused, to follow and to cancel"):
        (refused(Answering.launched(t"launch-0")), refused(Answering.cancel(t"launch-0")))

      . assert(_ == (t"↯/f.33.24.2", t"↯/f.33.24.2"))

      test(m"a launch answers at once, and is over when its module is found not to exist"):
        project(source): root =>
          val launch: Api.Launch = Answering.launch(root, List(t"lira/nonesuch"), Unset, Unset)
          wait(100)(!Answering.launched(launch.id).running)
          val ended: Api.Launch = Answering.launched(launch.id)

          ( launch.targets, ended.running, ended.outcome, ended.reason,
            ended.output.contains(t"lira/nonesuch"), Answering.cancel(launch.id) )

      . assert: answer =>
          val reason: Text = t"the build has no plan"
          answer == (List(t"lira/nonesuch"), false, t"failed", reason, true, false)

      test(m"a launch joins a build somebody at a terminal is having carried out"):
        project(source): root =>
          val terminal: Builds.Asking =
            Builds.ask(Building.root(root), List(t"lira/nonesuch"), Unset, Nil, false)

          val launch: Api.Launch = Answering.launch(root, List(t"lira/nonesuch"), Unset, Unset)
          val again: Api.Launch = Answering.launch(root, List(t"lira/nonesuch"), Unset, Unset)
          val cancelled: Boolean = Answering.cancel(launch.id)
          terminal.close(Builds.built, t"")
          val ended: Api.Launch = Answering.launched(launch.id)

          ( launch.joined, launch.running, again.id == launch.id, cancelled, terminal.halt(),
            ended.running, ended.outcome, ended.output )

      . assert(_ == (true, true, true, false, false, false, t"built", t""))

      test(m"a launch joins no build which is over, or is of something else"):
        project(source): root =>
          val over: Builds.Asking =
            Builds.ask(Building.root(root), List(t"lira/nonesuch"), Unset, Nil, false)

          over.close(Builds.built, t"")

          val others: List[Builds.Asking] =
            List
              ( Builds.ask(Building.root(root), List(t"lira/other"), Unset, Nil, false),
                Builds.ask(Building.root(root), List(t"lira/nonesuch"), t"nir", Nil, false),
                Builds.ask(Building.root(root), List(t"lira/nonesuch"), Unset, List(t"x"), false),
                Builds.ask(Building.root(root), List(t"lira/nonesuch"), Unset, Nil, true),
                Builds.ask(t"/elsewhere", List(t"lira/nonesuch"), Unset, Nil, false) )

          val launch: Api.Launch = Answering.launch(root, List(t"lira/nonesuch"), Unset, Unset)
          wait(100)(!Answering.launched(launch.id).running)
          others.each(_.close(Builds.built, t""))
          val ended: Api.Launch = Answering.launched(launch.id)
          (launch.joined, ended.outcome, ended.reason)

      . assert(_ == (false, t"failed", t"the build has no plan"))

      test(m"a build asked for at a terminal is known only while it is carried out"):
        val asking: Builds.Asking =
          Builds.ask(t"/denmark", List(t"plays/hamlet"), Unset, Nil, false)

        val during: Boolean =
          Builds.asked(t"/denmark", List(t"plays/hamlet"), Unset, Nil, false).present

        asking.close(Builds.abandoned, t"")
        asking.close(Builds.built, t"")

        ( during, Builds.asked(t"/denmark", List(t"plays/hamlet"), Unset, Nil, false).present,
          asking.outcome )

      . assert(_ == (true, false, t"abandoned"))

    suite(m"The server"):
      val client: Text = t"""{"name":"test","version":"0"}"""

      val versioned: Text =
        t"""{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":$client}"""

      val opened: Optional[Http.Response] = post(Unset, rpc(1, t"initialize", versioned))

      val session: Optional[Text] =
        opened.let(_.textHeaders.seek(_.key.lower == t"mcp-session-id").let(_.value)).or(Unset)

      test(m"a session is opened, with the server named"):
        (session.present, opened.let(Loopback.text(_)).let(_.contains(t""""fury"""")))

      . assert(_ == (true, true))

      test(m"every tool is listed"):
        val listing: Text =
          post(session, rpc(2, t"tools/list", t"{}")).let(Loopback.text(_)).or(t"")

        List
          ( t"builds", t"build", t"check", t"modules", t"launch", t"launched", t"cancel",
            t"daemon", t"jobs", t"job" )
        . filter { tool => !listing.contains(t""""name": "$tool"""") }

      . assert(_ == Nil)

      test(m"a tool is called with its optional parameters left out"):
        val watch: Builds.Watch = elsinore(t"/denmark/called")
        val answer: Text = call(session, 3, t"builds", t"""{"workspace":"/denmark/called"}""")
        (answer.contains(t"elsinore"), answer.contains(t"isError"), watch.running)

      . assert(_ == (true, false, true))

      test(m"a tool which cannot answer says why, after its code"):
        val answer: Text = call(session, 4, t"build", t"""{"id":"nonesuch"}""")
        (answer.contains(t"isError"), answer.contains(t"no build is known as nonesuch"))

      . assert(_ == (true, true))

      test(m"a launch is started and followed through the server"):
        project(source): root =>
          val arguments: Text = t"""{"workspace":"$root","targets":["lira/nonesuch"]}"""
          val launched: Text = call(session, 5, t"launch", arguments)
          wait(100)(!Headless.all.exists(_.running))
          val id: Text = Headless.all.seek(_.workspace == root).let(_.id).or(t"")
          val followed: Text = call(session, 6, t"launched", t"""{"id":"$id"}""")

          ( launched.contains(t"lira/nonesuch"), launched.contains(t"isError"),
            followed.contains(t"the build has no plan") )

      . assert(_ == (true, false, true))

      test(m"the documentation is a resource"):
        post(session, rpc(7, t"resources/read", t"""{"uri":"fury://docs"}"""))
        . let(Loopback.text(_)).let(_.contains(t"Agents, and the MCP server"))

      . assert(_ == true)

    suite(m"What the suite leaves behind"):
      test(m"no thread the suite started is still running when it ends"):
        Leftovers.threads()

      . assert(_ == Nil)
