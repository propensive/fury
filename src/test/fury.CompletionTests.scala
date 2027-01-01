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
      import Initializing.Said.{Operand, Option}
      val own: Template.Bundle = Template.Bundle.Own

      def files(root: Text): List[Text] = Disk.beneath(root).map(_.skip(root.length + 1)).order(_.s)

      // The bundle among the suite's resources, written out as a directory which `--from`
      // may name: `block` is given the directory it is in, in which it is `bundle`.
      def bundled[result](block: Text => result): result =
        Filing.temporary: scratch =>
          val root: Text = scratch.encode
          val index: Text = pyrocosm.Resources.text(t"bundle/index").or(t"")

          index.cut(t"\n").filter(_ != t"").each: path =>
            pyrocosm.Resources.data(t"bundle/$path").let(Disk.replace(t"$root/bundle/$path", _))

          block(root)

      // The template `sample` of that bundle, with its `template.tel` as `edit` leaves it.
      def edited(edit: Text => Text): Optional[Int] =
        bundled: root =>
          val file: Text = t"$root/bundle/sample/template.tel"
          Disk.replace(file, edit(Disk.text(file).or(t"")))
          variant(Template.Bundle.Folder(t"$root/bundle").template(t"sample"))

      def replaced(from: Text, to: Text): Optional[Int] =
        edited { text => text.sub(from, to) }

      def variant(result: Template | Template.Refusal): Optional[Int] = result match
        case refusal: Template.Refusal => refusal.variant
        case _                         => Unset

      // What the words after `fury init --from bundle` ask, as the variant which refuses
      // them, or 0 where they are a project and -1 where they are no command line.
      def sampled(words: Text*): Int =
        bundled: root =>
          Initializing.asked(root, List(t"--from", t"bundle", t"sample") + List(words*)) match
            case Initializing.Asked.Refused(refusal) => refusal.variant
            case Initializing.Asked.Misuse(_)        => -1
            case _                                   => 0

      // The files some words make of the sample, each with its text.
      def made(words: Text*): List[(Text, Text)] =
        bundled: root =>
          Initializing.asked(root, List(t"--from", t"bundle", t"sample") + List(words*)) match
            case Initializing.Asked.Project(_, files, _, _) => files.order(_(0).s)
            case _                                          => Nil

      def text(files: List[(Text, Text)], path: Text): Optional[Text] =
        files.seek(_(0) == path).let(_(1))

      // What is in a directory once some words have been given there, with whether they
      // made a project of it.
      def initialized(words: List[Text], before: List[Text] = Nil): (Boolean, List[Text]) =
        Filing.temporary: scratch =>
          val root: Text = scratch.encode
          before.each { path => Disk.replace(t"$root/$path", t"kept") }
          val outcome = Initializing.run(root, words)
          (outcome == Exit.Ok, files(root))

      // The value of each variable of a template which has a default.
      def defaults(template: Template): Map[Text, Text] = Map.build: values =>
        template.variables.each { variable => variable.default.let(values(variable.name) = _) }

      // Everything wrong with a template, at every point of its store: a point which cannot
      // be derived, or has work outstanding; and, of Fury's own, one without a build file
      // which has nothing wrong with it, or without a source.
      def unsound(bundle: Template.Bundle, name: Text, project: Boolean): List[Text] =
        bundle.template(name) match
          case refusal: Template.Refusal =>
            List(t"$name: ${refusal.message}")

          case template: Template =>
            if template.points.nil then List(t"$name: no points") else template.points.bind: point =>
              val where: Text = point.to[List].map { (axis, value) => t"$axis=$value" }.order(_.s).join(t",")
              val values: Map[Text, Text] = Map.build: values =>
                template.variables.each { variable => values(variable.name) = variable.default.or(t"Ada") }

              template.derive(point, values) match
                case refusal: Template.Refusal =>
                  List(t"$name at $where: ${refusal.message}")

                case files: Template.Files =>
                  if !project then Nil else
                    val build: List[Text] = text(files.each, t"build.tel").lay(List(t"no build file")): source =>
                      val examined = Buildfile.examine(source, t"build.tel")
                      (examined.problems + examined.findings).map { _ => t"a build file with something wrong" }

                    val source: List[Text] =
                      if files.each.exists(_(0).ends(t".scala")) then Nil else List(t"no source")

                    (build + source).map { problem => t"$name at $where: $problem" }

      test(m"the templates are those the repository has"):
        own.names

      . assert:
          _ == List
                ( t"android-app", t"js-app", t"js-library", t"jvm-app", t"jvm-library",
                  t"native-app" )

      test(m"every template is one which can be used, and is read from the jar"):
        own.names.map { name => variant(own.template(name)) }

      . assert(_ == own.names.map { _ => Unset })

      test(m"at every point, every template is a build file with nothing wrong, and a source"):
        own.names.bind(unsound(own, _, true))

      . assert(_ == Nil)

      test(m"the points of the templates are every combination of what may be chosen"):
        own.names.map: name =>
          own.template(name) match
            case template: Template => template.points.count(_ => true)
            case _                  => 0

      . assert(_ == List(1, 2, 1, 1, 1, 1))

      test(m"every point of the sample can be derived, with no work outstanding"):
        bundled: root =>
          val bundle: Template.Bundle = Template.Bundle.Folder(t"$root/bundle")

          val points: Int = bundle.template(t"sample") match
            case template: Template => template.points.count(_ => true)
            case _                  => 0

          (points, unsound(bundle, t"sample", false))

      . assert(_ == (12, Nil))

      test(m"every template takes a name, which is `hello` where none is given"):
        own.names.map: name =>
          own.template(name) match
            case template: Template =>
              template.variables.map { variable => (variable.name, variable.default) }

            case _ =>
              Nil

      . assert(_ == own.names.map { _ => List((t"name", t"hello")) })

      test(m"a script is minimized where that is asked for, within its artifact"):
        def build(words: Text*): List[Text] =
          Initializing.asked(t"/nowhere", List(t"js-app") + List(words*)) match
            case Initializing.Asked.Project(_, files, _, _) =>
              text(files, t"build.tel").lay(Nil)(_.cut(t"\n")).filter(_.starts(t"    "))

            case _ =>
              Nil

        (build(), build(t"--minimized"))

      . assert:
          _ == ( List
                  ( t"    source src/app/*.scala", t"    universe sjsir",
                    t"    artifact hello.js js-app", t"      set main-class hello.Main" ),
                 List
                  ( t"    source src/app/*.scala", t"    universe sjsir",
                    t"    artifact hello.js js-app", t"      set main-class hello.Main",
                    t"      set optimizer closure" ) )

      test(m"a template is written into an empty directory, as its defaults make it"):
        Filing.temporary: scratch =>
          val root: Text = scratch.encode
          val outcome = Initializing.run(root, List(t"jvm-app"))

          ( outcome == Exit.Ok, files(root),
            Disk.text(t"$root/src/app/hello.Main.scala").lay(false)(_.starts(t"package hello\n")),
            Disk.text(t"$root/build.tel").lay(false)(_.contains(t"\nproject hello\n")) )

      . assert(_ == (true, List(t"build.tel", t"src/app/hello.Main.scala"), true, true))

      test(m"a name which is given is the project's, its package's, its source's and its jar's"):
        Filing.temporary: scratch =>
          val root: Text = scratch.encode
          val outcome = Initializing.run(root, List(t"jvm-app", t"--name", t"calc"))
          val build: Text = Disk.text(t"$root/build.tel").or(t"")

          ( outcome == Exit.Ok, files(root),
            Disk.text(t"$root/src/app/calc.Main.scala").lay(false)(_.starts(t"package calc\n")),
            build.contains(t"\nproject calc\n"), build.contains(t"artifact calc.jar jvm-app"),
            build.contains(t"set main-class calc.Main"), build.contains(t"{{"),
            Buildfile.examine(build, t"build.tel").findings.map(_.message) )

      . assert:
          _ == ( true, List(t"build.tel", t"src/app/calc.Main.scala"), true, true, true, true,
                 false, Nil )

      test(m"a library is a module with no artifact"):
        List(t"jvm-library", t"js-library").map: name =>
          Initializing.asked(t"/nowhere", List(name, t"--name=lib")) match
            case Initializing.Asked.Project(_, files, _, build) =>
              ( files.map(_(0)).order(_.s),
                text(files, t"build.tel").lay(true)(_.contains(t"artifact")), build )

            case _ =>
              (List[Text](), true, Unset)

      . assert:
          _ == List
                ( (List(t"build.tel", t"src/core/lib.Greeting.scala"), false, t"fury build lib/core"),
                  (List(t"build.tel", t"src/core/lib.Greeting.scala"), false, t"fury build lib/core") )

      test(m"what begins with a dot does not make a directory one which is not empty"):
        initialized(List(t"js-app"), List(t".git/config", t".gitignore"))

      . assert:
          _ == ( true,
                 List(t".git/config", t".gitignore", t"build.tel", t"src/app/hello.Main.scala") )

      test(m"nothing is written beside another file, unless it is forced"):
        ( initialized(List(t"jvm-app"), List(t"notes.txt")),
          initialized(List(t"jvm-app", t"--force"), List(t"notes.txt")),
          initialized(List(t"-f", t"jvm-app"), List(t"notes.txt")) )

      . assert:
          _ == ( (false, List(t"notes.txt")),
                 (true, List(t"build.tel", t"notes.txt", t"src/app/hello.Main.scala")),
                 (true, List(t"build.tel", t"notes.txt", t"src/app/hello.Main.scala")) )

      test(m"no file is written over, though it is forced, and then none is written"):
        Filing.temporary: scratch =>
          val root: Text = scratch.encode
          Disk.replace(t"$root/src/app/hello.Main.scala", t"kept")
          val outcome = Initializing.run(root, List(t"jvm-app", t"--force"))

          ( outcome == Exit.Ok, Disk.exists(t"$root/build.tel"),
            Disk.text(t"$root/src/app/hello.Main.scala") )

      . assert(_ == (false, false, t"kept"))

      test(m"a template which there is none of is refused, and nothing is written"):
        ( initialized(List(t"cobol", t"--force")),
          Initializing.asked(t"/nowhere", List(t"jar")) match
            case Initializing.Asked.Refused(refusal) =>
              (refusal.variant, refusal.message.contains(t"jvm-app"), refusal.bolt.text)

            case _ =>
              (0, false, t"") )

      . assert(_ == ((false, Nil), (1, true, t"↯/f.33.25.1")))

      test(m"the words are options, each with its value where it takes one, and operands"):
        val valued: List[Text] = List(t"--name", t"--from")

        ( Initializing.said(List(t"jvm-app", t"--name", t"calc", t"--force"), valued),
          Initializing.said(List(t"--name=a=b", t"--name", t"--force", t"-f", t"-fx"), valued),
          Initializing.said(List(t"--minimized", t"on", t"--", t"--name", t""), valued) )

      . assert:
          _ == ( List(Operand(t"jvm-app"), Option(t"--name", t"calc"), Option(t"--force", Unset)),
                 List
                  ( Option(t"--name", t"a=b"), Option(t"--name", Unset), Option(t"--force", Unset),
                    Option(t"-f", Unset), Option(t"-f", t"x") ),
                 List(Option(t"--minimized", Unset), Operand(t"on"), Operand(t"--name")) )

      test(m"words which are no command line are refused as one, and not as a template"):
        def misused(words: Text*): Optional[List[Text]] =
          Initializing.asked(t"/nowhere", List(words*)) match
            case Initializing.Asked.Misuse(strays) => strays
            case _                                 => Unset

        ( misused(t"--fast"), misused(t"jvm-app", t"js-app"), misused(t"--from"),
          misused(t"jvm-app", t"--name", t"a", t"--name", t"b"), misused(t"jvm-app", t"--force=yes"),
          misused(t"--name", t"jvm-app"), misused(t"jvm-app"), misused() )

      . assert(_ == (List(t"--fast"), Nil, Nil, Nil, Nil, Nil, Unset, Unset))

      test(m"an option of the daemon's services is taken, with its value, and is nobody's"):
        Initializing.asked(t"/nowhere", List(t"--port", t"8080", t"jvm-app"), List(t"--port")) match
          case Initializing.Asked.Project(template, _, _, _) => template.name
          case _                                             => t""

      . assert(_ == t"jvm-app")

      test(m"the sample is read from a directory, as it is where nothing is chosen"):
        val files: List[(Text, Text)] = made(t"--owner", t"Ada Lovelace")

        ( files.map(_(0)), text(files, t"notes/readme.txt"),
          text(files, t"build.tel").lay(Nil)(_.cut(t"\n")).filter(_.contains(t"artifact")),
          text(files, t"src/app/hello.Main.txt").lay(false)(_.contains(t"Hello, Ada Lovelace!")) )

      . assert:
          _ == ( List(t"build.tel", t"notes/readme.txt", t"src/app/hello.Main.txt"),
                 t"This is hello, which Ada Lovelace owns.\n" +
                   t"It is kept in notes, and {{not-a-parameter}} is as it was written.\n" +
                   t"It is delivered as a jar.\n",
                 List(t"    artifact hello.jar jvm-app"), true )

      test(m"a value beneath another, and each switch, choose what the store has for them"):
        val files: List[(Text, Text)] =
          made(t"--package", t"xek/polyglot", t"--minimized", t"--verbose", t"--owner=Ada")

        ( files.map(_(0)), text(files, t"notes/readme.txt").lay(Nil)(_.cut(t"\n")),
          text(files, t"build.tel").lay(Nil)(_.cut(t"\n")).filter(_.starts(t"    ")) )

      . assert:
          _ == ( List(t"build.tel", t"notes.txt", t"notes/readme.txt", t"src/app/hello.Main.txt"),
                 List
                  ( t"This is hello, which Ada owns.",
                    t"It is kept in notes, and {{not-a-parameter}} is as it was written.",
                    t"It is delivered as an executable.", t"It is made small.",
                    t"It says a great deal.", t"" ),
                 List
                  ( t"    source src/app/*.scala", t"    artifact hello xek",
                    t"      set main-class hello.Main", t"      set runtime jdk" ) )

      test(m"a file which the store has only at some points is written only at those"):
        ( made(t"--owner=Ada").exists(_(0) == t"notes.txt"),
          made(t"--owner=Ada", t"--package=xek").exists(_(0) == t"notes.txt"),
          made(t"--owner=Ada", t"--minimized").exists(_(0) == t"notes.txt") )

      . assert(_ == (false, true, false))

      test(m"a description and a build hint of several words are each read whole"):
        bundled: root =>
          Initializing.asked(root, List(t"--from", t"bundle", t"sample", t"--owner=Ada", t"--name=calc")) match
            case Initializing.Asked.Project(template, _, _, build) =>
              ( template.description, build,
                template.choices.bind(_.values).seek(_(0) == t"xek/polyglot").let(_(1)),
                template.variables.map { variable => (variable.pattern, variable.default) } )

            case _ =>
              (t"", Unset, Unset, List[(Text, Optional[Text])]())

      . assert:
          _ == ( t"a project which the suite makes, to see that it is made",
                 t"fury build calc/app --artifact calc.jar",
                 t"an executable which fetches a whole JDK",
                 List
                  ( (t"[a-z][a-z0-9]*", t"hello"), (t"[A-Z][a-z]+( [A-Z][a-z]+)*", Unset),
                    (t".*", t"notes") ) )

      test(m"an option the template does not have is refused"):
        (sampled(t"--owner=Ada", t"--colour", t"red"), sampled(t"--owner=Ada", t"--quiet"))

      . assert(_ == (5, 5))

      test(m"a value a choice does not have is refused, and so is none, and one for a switch"):
        ( sampled(t"--owner=Ada", t"--package", t"zip"), sampled(t"--owner=Ada", t"--package"),
          sampled(t"--owner=Ada", t"--package=polyglot"), sampled(t"--owner=Ada", t"--minimized=on") )

      . assert(_ == (6, 6, 6, 6))

      test(m"a value is accepted only if the whole of it matches its variable's pattern"):
        ( sampled(t"--owner=Ada", t"--name", t"Calc"), sampled(t"--owner=Ada", t"--name", t"calc!"),
          sampled(t"--owner=Ada", t"--name="), sampled(t"--owner", t"ada"),
          sampled(t"--owner=Ada\nproject x"), sampled(t"--owner=Ada", t"--name", t"calc2") )

      . assert(_ == (7, 7, 7, 7, 7, 0))

      test(m"a variable which has no default must be given, and given a value"):
        (sampled(), sampled(t"--owner"), sampled(t"--minimized"), sampled(t"--owner", t"Ada"))

      . assert(_ == (8, 8, 8, 0))

      test(m"a path which a value would take out of the project is refused, whatever its pattern"):
        ( sampled(t"--owner=Ada", t"--where", t"../x"), sampled(t"--owner=Ada", t"--where=a/../b"),
          sampled(t"--owner=Ada", t"--where=/tmp/x"), sampled(t"--owner=Ada", t"--where=a//b"),
          sampled(t"--owner=Ada", t"--where=."), sampled(t"--owner=Ada", t"--where=.git/hooks"),
          sampled(t"--owner=Ada", t"--where="), sampled(t"--owner=Ada", t"--where=a\\b"),
          sampled(t"--owner=Ada", t"--where=src/app"), sampled(t"--owner=Ada", t"--where=a/b") )

      . assert(_ == (9, 9, 9, 9, 9, 9, 9, 9, 0, 0))

      test(m"nothing is written where a path is refused"):
        bundled: root =>
          Disk.ensure(t"$root/project")

          val outcome =
            Initializing.run(t"$root/project", List(t"--from", t"../bundle", t"sample", t"--owner=Ada", t"--where=../x"))

          (outcome == Exit.Ok, files(t"$root/project"), Disk.exists(t"$root/x"))

      . assert(_ == (false, Nil, false))

      test(m"a value is written as it is given, and nothing in it is substituted"):
        val files: List[(Text, Text)] = made(t"--owner=Ada", t"--where={{name}}", t"--name=calc")

        ( files.map(_(0)),
          text(files, t"{{name}}/readme.txt").lay(Nil)(_.cut(t"\n")).filter(_.contains(t"kept")) )

      . assert:
          _ == ( List(t"build.tel", t"src/app/calc.Main.txt", t"{{name}}/readme.txt"),
                 List(t"It is kept in {{name}}, and {{not-a-parameter}} is as it was written.") )

      test(m"braces which name no variable are text, and a text is gone over once"):
        val values: Map[Text, Text] = Map(t"a" -> t"{{b}}", t"b" -> t"x")

        val texts: List[Text] =
          List
            ( t"{{a}}{{b}}", t"{{c}}{{a}}", t"{{{{b}}}}", t"{{a", t"{{ a }}{{}}", t"a}}{{b",
              t"{{{b}}" )

        texts.map(Template.substitute(_, values))

      . assert:
          _ == List(t"{{b}}x", t"{{c}}{{b}}", t"{{x}}", t"{{a", t"{{ a }}{{}}", t"a}}{{b", t"{x")

      test(m"a pattern is RE2, and matches the whole of a value or does not match it"):
        ( Template.accepts(t"a|ab", t"ab"), Template.accepts(t"a", t"ab"), Template.accepts(t"b", t"ab"),
          Template.accepts(t".*", t""), Template.accepts(t"(a)\\1", t"aa"),
          Template.accepts(t"(?=a)a", t"a"), Template.accepts(t"[a-z", t"a") )

      . assert(_ == (true, false, false, true, Unset, Unset, Unset))

      test(m"`--from` names a directory from the one the command is run in"):
        bundled: root =>
          Disk.ensure(t"$root/project/inner")

          def found(directory: Text, from: Text): Boolean =
            Initializing.asked(directory, List(t"--from", from, t"sample", t"--owner=Ada")) match
              case Initializing.Asked.Project(_, _, _, _) => true
              case _                                      => false

          ( found(root, t"bundle"), found(t"$root/project/inner", t"../../bundle"),
            found(t"/nowhere", t"$root/bundle"), found(t"$root/project", t"bundle") )

      . assert(_ == (true, true, true, false))

      test(m"a project is written from a bundle which `--from` names"):
        bundled: root =>
          Disk.ensure(t"$root/project")

          val outcome =
            Initializing.run(t"$root/project", List(t"sample", t"--from=../bundle", t"--owner", t"Ada", t"--package", t"xek"))

          (outcome == Exit.Ok, files(t"$root/project"))

      . assert:
          _ == ( true,
                 List(t"build.tel", t"notes.txt", t"notes/readme.txt", t"src/app/hello.Main.txt") )

      test(m"a directory which has no templates is refused as a bundle"):
        Filing.temporary: scratch =>
          def refused(words: Text*): Int = Initializing.asked(scratch.encode, List(words*)) match
            case Initializing.Asked.Refused(refusal) => refusal.variant
            case _                                   => 0

          ( refused(t"--from", t".", t"sample"), refused(t"--from", t"absent", t"sample"),
            Initializing.run(scratch.encode, List(t"--from", t".")) == Exit.Ok )

      . assert(_ == (10, 10, false))

      test(m"the templates are listed, each with what may be said of it"):
        bundled: root =>
          val (lines, refusals) = Initializing.listing(Template.Bundle.Folder(t"$root/bundle"))
          (lines, refusals.map(_.variant))

      . assert:
          _ == ( List
                  ( t"  sample: a project which the suite makes, to see that it is made",
                    t"    --package <value>: how the program is delivered: jar (the default), xek, " +
                      t"xek/polyglot",
                    t"    --minimized: it is made small",
                    t"    --verbose: it says a great deal",
                    t"    --name <value>: the name of the project, and of its package, which matches " +
                      t"`[a-z][a-z0-9]*`; by default, hello",
                    t"    --owner <value>: who owns it, which matches `[A-Z][a-z]+( [A-Z][a-z]+)*`; " +
                      t"it must be given",
                    t"    --where <value>: the directory its notes are kept in, which matches `.*`; " +
                      t"by default, notes",
                    t"  stale: a template whose store was left with work to do",
                    t"    --flavour <value>: how it tastes: plain (the default), sweet" ),
                 Nil )

      test(m"Fury's own templates are listed, and listing them makes nothing"):
        val (lines, refusals) = Initializing.listing(own)

        ( lines.filter(!_.starts(t"    ")).count(_ => true), refusals,
          lines.has(t"    --minimized: the script is made as small as Google's Closure compiler makes it"),
          initialized(Nil) )

      . assert(_ == (6, Nil, true, (true, Nil)))

      test(m"a point at which the store has work outstanding is refused"):
        bundled: root =>
          def refused(words: Text*): Int =
            Initializing.asked(root, List(t"--from", t"bundle", t"stale") + List(words*)) match
              case Initializing.Asked.Refused(refusal) => refusal.variant
              case _                                   => 0

          (refused(), refused(t"--flavour", t"sweet"))

      . assert(_ == (0, 21))

      test(m"an axis of the store which nothing declares makes a template unusable"):
        replaced(t"  switch verbose\n    description  it says a great deal\n", t"")

      . assert(_ == 13)

      test(m"a choice or a switch which the store has no axis for makes it unusable"):
        ( replaced(t"  switch verbose\n", t"  switch loud\n"),
          replaced(t"  switch minimized\n", t"  choice colour\n    description  x\n    value red\n  switch minimized\n") )

      . assert(_ == (13, 14))

      test(m"a choice whose values are not its axis's makes it unusable"):
        ( replaced(t"    value xek/polyglot\n      description  an executable which fetches a whole JDK\n", t""),
          replaced(t"    value xek\n", t"    value zip\n"),
          replaced(t"    value xek\n", t"    value xek\n    value tar\n"),
          replaced(t"    value xek\n", t"    value xek\n    value jar\n") )

      . assert(_ == (15, 15, 15, 15))

      test(m"a switch whose axis is not `off` and `on` makes it unusable"):
        edited: text =>
          val rest: Text = text.skip(text.s.indexOf("  switch minimized\n"))
          t"tel 1.0\n\ntemplate sample\n  description  x\n  switch package\n    description  y\n$rest"

      . assert(_ == 16)

      test(m"a parameter's name which may not be one makes it unusable"):
        ( replaced(t"  variable where\n", t"  variable force\n"),
          replaced(t"  variable where\n", t"  variable from\n"),
          replaced(t"  variable where\n", t"  variable Where\n"),
          replaced(t"  variable where\n", t"  variable 2nd\n"),
          replaced(t"  variable where\n", t"  variable the_place\n") )

      . assert(_ == (17, 17, 17, 17, 17))

      test(m"two parameters of one name make it unusable"):
        ( replaced(t"  variable where\n", t"  variable name\n"),
          replaced(t"  variable where\n", t"  variable minimized\n") )

      . assert(_ == (18, 18))

      test(m"a pattern which is not RE2 makes it unusable"):
        ( replaced(t"    pattern  .*\n", t"    pattern  (a)\\1\n"),
          replaced(t"    pattern  .*\n", t"    pattern  (?!x)notes\n"),
          replaced(t"    pattern  .*\n", t"    pattern  [a-z\n") )

      . assert(_ == (19, 19, 19))

      test(m"a default which its pattern does not accept makes it unusable"):
        ( replaced(t"    default  hello\n", t"    default  Hello\n"),
          replaced(t"    default  hello\n", t"    default  hello world\n") )

      . assert(_ == (20, 20))

      test(m"a template which is not named as its directory is makes it unusable"):
        replaced(t"template sample\n", t"template example\n")

      . assert(_ == 22)

      test(m"a `template.tel` which cannot be read, or is not one, makes it unusable"):
        ( edited { _ => t"tel 1.0\n\ntemplate sample\n" },
          edited { _ => t"tel 1.0\n\nproject sample\n" },
          replaced(t"    pattern  .*\n", t""),
          replaced(t"  switch verbose\n", t"  toggle verbose\n"),
          edited { _ => t"" } )

      . assert(_ == (11, 11, 11, 11, 11))

      test(m"a store which cannot be read makes it unusable"):
        bundled: root =>
          Disk.replace(t"$root/bundle/sample/.jiku/config.tel", t"format 9\n")
          val unread = variant(Template.Bundle.Folder(t"$root/bundle").template(t"sample"))
          Disk.wipe(t"$root/bundle/stale/.jiku")
          (unread, variant(Template.Bundle.Folder(t"$root/bundle").template(t"stale")))

      . assert(_ == (12, 12))

      test(m"a refusal's code is the variant of ↯/f.33.25 it is, with what was found beneath it"):
        ( Template.Refusal(Template.Refusal.pattern, t"").bolt.text,
          Template.Refusal(Template.Refusal.store, t"", FuryBolts(FuryBolts.core, 12, 1)).bolt.text )

      . assert(_ == (t"↯/f.33.25.19", t"↯/f.33.25.12/f.33.12.1"))

      test(m"the templates are offered for the first word, and for no other"):
        ( offered(List(t"")) { arguments => Initializing.suggest(arguments, t"/nowhere") },
          offered(List(t"jvm")) { arguments => Initializing.suggest(arguments, t"/nowhere") },
          offered(List(t"jvm-app", t"")) { arguments => Initializing.suggest(arguments, t"/nowhere") } )

      . assert:
          _ == ( List
                  ( t"android-app", t"js-app", t"js-library", t"jvm-app", t"jvm-library",
                    t"native-app" ),
                 List(t"jvm-app", t"jvm-library"), List(t"--name") )

      test(m"a template's options are offered after it, but for those it has been given"):
        bundled: root =>
          def after(words: Text*): List[Text] =
            offered(List(t"--from", t"bundle", t"sample") + List(words*)): arguments =>
              Initializing.suggest(arguments, root)

          ( after(t""), after(t"--m"), after(t"--minimized", t"--owner", t"Ada", t""),
            after(t"--package=xek", t"--") )

      . assert:
          _ == ( List(t"--minimized", t"--name", t"--owner", t"--package", t"--verbose", t"--where"),
                 List(t"--minimized"), List(t"--name", t"--package", t"--verbose", t"--where"),
                 List(t"--minimized", t"--name", t"--owner", t"--verbose", t"--where") )

      test(m"a choice's values are offered after it, and after its `=`"):
        bundled: root =>
          def after(words: Text*): List[Text] =
            offered(List(t"--from", t"bundle", t"sample") + List(words*)): arguments =>
              Initializing.suggest(arguments, root)

          ( after(t"--package", t""), after(t"--package", t"x"), after(t"--package="),
            after(t"--name", t""), after(t"--package", t"xek", t"") )

      . assert:
          _ == ( List(t"jar", t"xek", t"xek/polyglot"), List(t"xek", t"xek/polyglot"),
                 List(t"--package=jar", t"--package=xek", t"--package=xek/polyglot"), Nil,
                 List(t"--minimized", t"--name", t"--owner", t"--verbose", t"--where") )

      test(m"`init` is a subcommand of Fury's own, which no build file's command may be"):
        (fury.ui.own.map(_.name).has(t"init"), Commanding.reserved.has(t"init"))

      . assert(_ == (true, true))

    suite(m"What the suite leaves behind"):
      test(m"no thread the suite started is still running when it ends"):
        Leftovers.threads()

      . assert(_ == Nil)
