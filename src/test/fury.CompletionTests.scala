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

import environments.emptyEnvironment
import interpreters.posixInterpreter
import proscenium.List
import pyrocosm.Filing
import sortingAlgorithms.timsort
import stdios.muteStdio
import workingDirectories.javaBaseWorkingDirectory

// Tests for what a command line is offered as it is completed: the options of `fury build`
// and of `fury editor`, the modules, universes and artifacts of a build file in a scratch
// directory, the words which name a schedule, the builds under way, and the arguments of a
// command with the cases each may be given. Each is asked as a shell asks, of a completion
// made here, for the last of some words; what bash would be told is what is checked, which is
// each word offered that begins as the last word does. The subcommands themselves are
// offered by being matched, in `dispatch`, which a test cannot be given the daemon for: what
// is checked of those is that none may be the name of a build file's command.
object CompletionTests extends Suite(m"Fury completion tests"):
  private val source: Text = List(
    t"tel 1.0",
    t"",
    t"command test",
    t"  argument --only *",
    t"  build plays/hamlet",
    t"",
    t"command link",
    t"  argument --speed quick",
    t"    option speed",
    t"  argument --only *",
    t"  build plays/hamlet",
    t"",
    t"project plays",
    t"  module hamlet",
    t"    source src/hamlet/*.scala",
    t"    option speed",
    t"      case quick",
    t"      case thorough",
    t"    artifact hamlet.jar jvm-app",
    t"      set main-class plays.Hamlet",
    t"  module yorick",
    t"    source src/yorick/*.scala",
    t"    universe jvm",
    t"    universe nir/linux",
    t"    artifact yorick exe/linux/arm64",
    t"").join(t"\n")

  // A project in a scratch directory, with a build file: `block` is given its root.
  private def project[result](source: Text = source)(block: Text => result): result =
    Filing.temporary: scratch =>
      val root: Text = scratch.encode
      java.nio.file.Files.writeString(java.nio.file.Path.of(root.s, "build.tel"), source.s)
      block(root)

  // A completion of the last of some words, as bash asks for one.
  private def completion(words: List[Text]): Completion =
    val focus: Int = words.count(_ => true) - 1
    val arguments: List[Argument] = Cli.arguments(words, focus, Unset)

    Completion
      ( arguments, arguments, summon[Environment], summon[WorkingDirectory], Shell.Bash, focus,
        Unset, summon[Stdio], t"", Prim, Login(t"tester", Unset) )

  // What bash is told for the last of some words, which are those after a subcommand, when
  // `suggest` has offered what it would for them.
  private def offered(words: List[Text])(suggest: List[Argument] => Cli ?=> Unit): List[Text] =
    val completion: Completion = this.completion(words)
    suggest(completion.arguments)(using completion)
    completion.serialize.order(_.s)

  private def built(root: Text, words: Text*): List[Text] =
    offered(List(words*)): arguments => Building.asked(arguments, Buildfile.in(root).let(_.build))

  // What some words after `fury build` ask for, where there is no build file.
  private def asked(words: Text*): Building.Asked =
    given Completion = completion(List(words*))
    Building.asked(summon[Completion].arguments, Unset)

  private def commanded(root: Text, name: Text, words: Text*): List[Text] =
    Commanding.declared(root).seek(_.name == name).lay(List(t"no such command")): command =>
      offered(List(words*)): arguments => Commanding.suggest(command, arguments, root)

  private def scheduled(words: Text*): List[Text] =
    offered(List(words*)): arguments => Scheduling.suggest(arguments)

  private def edited(words: Text*): List[Text] =
    offered(List(words*)): arguments => Editing.once

  // The builds under way which are admitted, as they are offered for a word.
  private def named(admit: Halting.Halt => Boolean): List[Text] =
    offered(List(t"")): arguments => arguments.head.let(Halting.suggest(_)(admit))

  def run(): Unit =
    Leftovers.begin()

    suite(m"The subcommands"):
      test(m"none of Fury's own may be the name of a command of a build file"):
        fury.ui.own.map(_.name).filter(!Commanding.reserved.has(_))

      . assert(_ == Nil)

      test(m"a command of a build file is not offered under a name of Fury's own"):
        project(source.sub(t"command link", t"command engine")): root =>
          Commanding.declared(root).map(_.name)

      . assert(_ == List(t"test"))

    suite(m"Reading `fury build`"):
      test(m"the universe a command line asks for is read with or without an equals sign"):
        ( asked(t"plays/hamlet", t"--universe=sjsir"),
          asked(t"--universe", t"nir", t"plays/hamlet"), asked(t"plays/hamlet") )

      . assert:
          _ == ( Building.Asked(List(t"plays/hamlet"), t"sjsir", Nil),
                 Building.Asked(List(t"plays/hamlet"), t"nir", Nil),
                 Building.Asked(List(t"plays/hamlet"), Unset, Nil) )

      test(m"each artifact a command line asks for is read, with or without an equals sign"):
        asked(t"--artifact", t"fast.js", t"plays/hamlet", t"--artifact=full.js")

      . assert(_ == Building.Asked(List(t"plays/hamlet"), Unset, List(t"fast.js", t"full.js")))

      test(m"a module is no artifact, though it follows one, nor an artifact a module"):
        asked(t"plays/hamlet", t"--artifact", t"plays/hamlet", t"plays/yorick")

      . assert:
          _ == Building.Asked(List(t"plays/hamlet", t"plays/yorick"), Unset, List(t"plays/hamlet"))

      test(m"a build is forced by either name of the option, and put in the background by its own"):
        List
          ( asked(t"plays/hamlet"), asked(t"--force", t"plays/hamlet"),
            asked(t"plays/hamlet", t"-f", t"--background"),
            asked(t"--background", t"--universe", t"sjsir", t"plays/hamlet") )
        . map { asked => (asked.operands, asked.fresh, asked.background, asked.universe.or(t"")) }

      . assert:
          _ == List
                ( (List(t"plays/hamlet"), false, false, t""),
                  (List(t"plays/hamlet"), true, false, t""),
                  (List(t"plays/hamlet"), true, true, t""),
                  (List(t"plays/hamlet"), false, true, t"sjsir") )

      test(m"a terse report is asked for by either name of the option, and is no module"):
        val each: List[Building.Asked] =
          List
            ( asked(t"plays/hamlet"), asked(t"--terse", t"plays/hamlet"),
              asked(t"plays/hamlet", t"-t") )

        each.map: asked => (asked.operands, asked.terse, asked.strays)

      . assert: read =>
          val module: List[Text] = List(t"plays/hamlet")
          read == List((module, false, Nil), (module, true, Nil), (module, true, Nil))

      test(m"an option which is none of its own is no module, and is what it refuses"):
        val asked: Building.Asked = this.asked(t"--no-cache", t"plays/hamlet", t"-x", t"--no-cache")
        (asked.operands, asked.fresh, asked.strays)

      . assert(_ == (List(t"plays/hamlet"), false, List(t"--no-cache", t"-x")))

      test(m"an option of a service of the daemon's is taken, with its value"):
        given Completion = completion(List(t"--work-port", t"8094", t"plays/hamlet"))
        val arguments: List[Argument] = summon[Completion].arguments
        val asked: Building.Asked = Building.asked(arguments, Unset, Fury.serviceSettings)
        (asked.operands, asked.strays)

      . assert(_ == (List(t"plays/hamlet"), Nil))

    suite(m"Completing `fury build`"):
      test(m"the modules of the build file are offered for the first word"):
        project()(built(_, t""))

      . assert(_ == List(t"plays/hamlet", t"plays/yorick"))

      test(m"a module which is named already is not offered for another word"):
        project(): root =>
          (built(root, t"plays/hamlet", t""), built(root, t"plays/hamlet", t"plays/h"))

      . assert(_ == (List(t"plays/yorick"), Nil))

      test(m"a module is offered for the word which names it"):
        project()(built(_, t"plays/hamlet"))

      . assert(_ == List(t"plays/hamlet"))

      test(m"every option is offered for a word which begins as one does"):
        project(): root => (built(root, t"-"), built(root, t"plays/hamlet", t"--"))

      . assert:
          _ == ( List
                  ( t"--artifact", t"--background", t"--force", t"--terse", t"--universe", t"-f",
                    t"-t" ),
                 List(t"--artifact", t"--background", t"--force", t"--terse", t"--universe") )

      test(m"an option which is given is not offered again, unless it may be repeated"):
        project(): root =>
          ( built(root, t"-f", t"--"), built(root, t"--background", t"--universe", t"nir", t"--"),
            built(root, t"--artifact", t"hamlet.jar", t"--a") )

      . assert:
          _ == ( List(t"--artifact", t"--background", t"--terse", t"--universe"),
                 List(t"--artifact", t"--force", t"--terse"), List(t"--artifact") )

      test(m"a module is offered after an option which takes no value"):
        project(): root => (built(root, t"--force", t""), built(root, t"--background", t"plays/y"))

      . assert(_ == (List(t"plays/hamlet", t"plays/yorick"), List(t"plays/yorick")))

      test(m"the universes Fury knows, and those the build file names, are offered for one"):
        project(): root =>
          (built(root, t"--universe", t""), built(root, t"plays/hamlet", t"--universe", t"n"))

      . assert:
          _ == ( List(t"jvm", t"native", t"nir", t"nir/linux", t"sjsir"),
                 List(t"native", t"nir", t"nir/linux") )

      test(m"a universe is offered after the `=` of its option, with what is before it"):
        project(): root =>
          (built(root, t"--universe="), built(root, t"plays/hamlet", t"--universe=s"))

      . assert:
          _ == ( List
                  ( t"--universe=jvm", t"--universe=native", t"--universe=nir",
                    t"--universe=nir/linux", t"--universe=sjsir" ),
                 List(t"--universe=sjsir") )

      test(m"a module is offered again after the value of an option"):
        project()(built(_, t"--universe", t"sjsir", t""))

      . assert(_ == List(t"plays/hamlet", t"plays/yorick"))

      test(m"the artifacts of every module are offered where none is named"):
        project(): root => (built(root, t"--artifact", t""), built(root, t"--artifact="))

      . assert:
          _ == ( List(t"hamlet.jar", t"yorick"),
                 List(t"--artifact=hamlet.jar", t"--artifact=yorick") )

      test(m"the artifacts of the modules which are named are offered, and no others"):
        project(): root =>
          ( built(root, t"plays/yorick", t"--artifact", t""),
            built(root, t"-f", t"plays/hamlet", t"--artifact=") )

      . assert(_ == (List(t"yorick"), List(t"--artifact=hamlet.jar")))

      test(m"only the options are offered where there is no build file"):
        Filing.temporary: scratch =>
          (built(scratch.encode, t""), built(scratch.encode, t"--universe", t"s"))

      . assert:
          _ == ( List
                  ( t"--artifact", t"--background", t"--force", t"--terse", t"--universe", t"-f",
                    t"-t" ),
                 List(t"sjsir") )

    suite(m"Completing `fury editor`"):
      test(m"its option is offered, until it is given"):
        (edited(t""), edited(t"--once", t"-"))

      . assert(_ == (List(t"--once"), Nil))

    suite(m"Completing `fury schedule`"):
      test(m"the ways steps are counted are offered for the first word"):
        (scheduled(t""), scheduled(t"un"))

      . assert(_ == (List(t"fixed", t"learned", t"unbounded"), List(t"unbounded")))

      test(m"the orders are offered after `unbounded`, and after the count of `fixed`"):
        ( scheduled(t"unbounded", t""), scheduled(t"fixed", t"3", t""),
          scheduled(t"fixed", t"3", t"c") )

      . assert:
          _ == ( List(t"critical", t"largest", t"planned"),
                 List(t"critical", t"largest", t"planned"), List(t"critical") )

      test(m"nothing is offered for a count, after `learned`, or after an order"):
        ( scheduled(t"fixed", t""), scheduled(t"learned", t""),
          scheduled(t"unbounded", t"largest", t""), scheduled(t"fixed", t"3", t"critical", t"") )

      . assert(_ == (Nil, Nil, Nil, Nil))

      test(m"each word which is offered is one a schedule is named by"):
        val sizes: List[Boolean] = List(t"fixed 2", t"unbounded", t"learned").map: size =>
          Scheduling.parse(size.cut(t" ")).present && scheduled(t"").has(size.cut(t" ").head)

        val orders: List[Boolean] = scheduled(t"unbounded", t"").map: order =>
          Scheduling.parse(List(t"unbounded", order)).present

        sizes + orders

      . assert(_ == List(true, true, true, true, true, true))

    suite(m"Completing `fury engine`"):
      test(m"the builds under way are offered by their names, each with what it is"):
        val first = Halting.open(t"the build of plays/hamlet", t"/elsinore")
        val second = Halting.open(t"the editor", t"/elsinore")
        val completion: Completion = this.completion(List(t""))
        completion.arguments.head.let(Halting.suggest(_)(_ => true)(using completion))

        val found: List[(Text, Optional[Text | Teletype])] = completion.cursorSuggestions.map:
          suggestion => (suggestion.core, suggestion.description)

        first.close()
        second.close()

        ( found.has((first.name, t"the build of plays/hamlet")),
          found.has((second.name, t"the editor")) )

      . assert(_ == (true, true))

      test(m"only the builds which are admitted are offered, and none which is over"):
        val first = Halting.open(t"the build of plays/hamlet", t"/elsinore")
        val second = Halting.open(t"the editor", t"/elsinore")
        val third = Halting.open(t"the build of plays/yorick", t"/elsinore")
        Halting.pause(second.name)
        third.close()
        val paused: List[Text] = named(_.paused())
        val running: List[Text] = named(!_.paused())
        first.close()
        second.close()

        ( paused.has(second.name), paused.has(first.name), running.has(first.name),
          running.has(second.name), (paused + running).has(third.name) )

      . assert(_ == (true, false, true, false, false))

    suite(m"Completing a command of the build file"):
      test(m"its arguments are offered, but for those it has been given"):
        project(): root =>
          ( commanded(root, t"link", t""), commanded(root, t"link", t"--only", t"Hamlet", t""),
            commanded(root, t"link", t"--speed=quick", t"--") )

      . assert(_ == (List(t"--only", t"--speed"), List(t"--speed"), List(t"--only")))

      test(m"an argument is offered for the word which names it"):
        project()(commanded(_, t"test", t"--only"))

      . assert(_ == List(t"--only"))

      test(m"the cases of the option an argument names are offered for its value"):
        project(): root =>
          (commanded(root, t"link", t"--speed", t""), commanded(root, t"link", t"--speed", t"t"))

      . assert(_ == (List(t"quick", t"thorough"), List(t"thorough")))

      test(m"a case is offered after the `=` of its argument, with what is before it"):
        project(): root =>
          (commanded(root, t"link", t"--speed="), commanded(root, t"link", t"--speed=th"))

      . assert(_ == (List(t"--speed=quick", t"--speed=thorough"), List(t"--speed=thorough")))

      test(m"nothing is offered for the value of an argument which names no option"):
        project(): root =>
          ( commanded(root, t"test", t"--only", t""), commanded(root, t"test", t"--only="),
            commanded(root, t"link", t"--only", t"") )

      . assert(_ == (Nil, Nil, Nil))

      test(m"an argument is offered again after another's value"):
        project()(commanded(_, t"link", t"--speed", t"thorough", t""))

      . assert(_ == List(t"--only"))

    suite(m"`fury init`"):
      def resource(template: Text, path: Text): Optional[Text] =
        pyrocosm.Resources.text(t"templates/$template/$path")

      // What is in a directory once a template has been asked for there, beside what the
      // command said of itself.
      def initialized(template: Text, force: Boolean, before: List[Text] = Nil)
      :   (Boolean, List[Text]) =

        Filing.temporary: scratch =>
          val root: Text = scratch.encode
          before.each { path => Disk.replace(t"$root/$path", t"kept") }
          val outcome = Initializing.run(root, template, force)
          (outcome == Exit.Ok, Disk.beneath(root).map(_.skip(root.length + 1)).order(_.s))

      test(m"every template has a build file, and a source, and each file is in the jar"):
        Initializing.templates.map: template =>
          val files = Initializing.files(template.name)

          ( files.has(t"build.tel"), files.exists(_.ends(t".scala")),
            files.all(resource(template.name, _).present) )

      . assert(_ == Initializing.templates.map { _ => (true, true, true) })

      test(m"the templates are those the repository has"):
        Initializing.templates.map(_.name)

      . assert(_ == List(t"jar", t"js", t"native", t"android"))

      test(m"the build file of every template is one with nothing wrong with it"):
        Initializing.templates.bind: template =>
          resource(template.name, t"build.tel").lay(List(t"absent")): source =>
            Buildfile.examine(source, t"build.tel").findings.map(_.message)

      . assert(_ == Nil)

      test(m"a template is written into an empty directory as it is in the repository"):
        Filing.temporary: scratch =>
          val root: Text = scratch.encode
          val outcome = Initializing.run(root, t"jar", false)

          ( outcome == Exit.Ok, Disk.beneath(root).map(_.skip(root.length + 1)).order(_.s),
            Disk.text(t"$root/build.tel") == resource(t"jar", t"build.tel"),
            Disk.text(t"$root/src/app/hello.Main.scala")
              == resource(t"jar", t"src/app/hello.Main.scala") )

      . assert(_ == (true, List(t"build.tel", t"src/app/hello.Main.scala"), true, true))

      test(m"what begins with a dot does not make a directory one which is not empty"):
        initialized(t"js", false, List(t".git/config", t".gitignore"))

      . assert:
          _ == ( true,
                 List(t".git/config", t".gitignore", t"build.tel", t"src/app/hello.Main.scala") )

      test(m"nothing is written beside another file, unless it is forced"):
        ( initialized(t"jar", false, List(t"notes.txt")),
          initialized(t"jar", true, List(t"notes.txt")) )

      . assert:
          _ == ( (false, List(t"notes.txt")),
                 (true, List(t"build.tel", t"notes.txt", t"src/app/hello.Main.scala")) )

      test(m"no file is written over, though it is forced, and then none is written"):
        Filing.temporary: scratch =>
          val root: Text = scratch.encode
          Disk.replace(t"$root/src/app/hello.Main.scala", t"kept")
          val outcome = Initializing.run(root, t"jar", true)

          ( outcome == Exit.Ok, Disk.exists(t"$root/build.tel"),
            Disk.text(t"$root/src/app/hello.Main.scala") )

      . assert(_ == (false, false, t"kept"))

      test(m"a template which there is none of is refused, and nothing is written"):
        initialized(t"cobol", true)

      . assert(_ == (false, Nil))

      test(m"`init` is a subcommand of Fury's own, which no build file's command may be"):
        (fury.ui.own.map(_.name).has(t"init"), Commanding.reserved.has(t"init"))

      . assert(_ == (true, true))

    suite(m"What the suite leaves behind"):
      test(m"no thread the suite started is still running when it ends"):
        Leftovers.threads()

      . assert(_ == Nil)
