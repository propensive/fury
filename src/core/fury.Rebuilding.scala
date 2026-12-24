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

import sortingAlgorithms.timsort

import java.nio.file as jnf
import java.util.concurrent as juc
import java.util.concurrent.atomic as juca


// A build which is kept up: carried out, and then carried out again whenever a file it is made
// from is not as it was, until whoever asked for it says stop (Ctrl+C). It is what a command
// with a `watch` line is (`Commanding`), and what `fury editor` is (`Editing`).
//
// Which files those are is asked each time, since the build file is one of them, and what it
// says may change which the others are. A file is as it was if it is as large and as old; so
// what decides is the files themselves, looked at afresh, and never what was heard of them.
// They are looked at when the directories they are in are heard to have changed (Soundness's
// `surveillance`, once what it hears has been quiet for a moment), and every couple of seconds
// besides, for whatever is not heard: a directory which could not be listened to, or one which
// did not exist when the listening began.
//
// The files are looked at before a build begins, and it is against that that they are next
// compared: one which changes while the build runs is seen as soon as it ends, and the build
// is carried out again. A build which is running is not stopped for a change.
//
// The daemon knows each build it is keeping up, and what each last gave the compiler of each
// step. Where two of them, of one build file, compile the same module for the same universe
// and tell its compiler different things, they are two steps and not one, so neither is
// referred to the other (`Underway`) and the module is compiled twice whenever it changes.
// That is said, once for each such module, since it is seldom what was meant: a command which
// watches, and an editor, are usually meant to see the same thing.
object Rebuilding:
  // How long what is heard of the directories must be quiet for before the files are looked at.
  private val quiet: Double = 0.1

  // How often the files are looked at though nothing was heard, in quarters of a second.
  private val idle: Int = 8

  // A file as it was when it was looked at.
  case class Seen(size: Long, modified: Long)

  // What a build is made from: its files, and the directories which are listened to for them,
  // each of which exists.
  case class Inputs(files: List[Text], directories: List[Text])

  def seen(files: List[Text]): Map[Text, Seen] = Map.build: seen =>
    files.each: file =>
      try
        val path: jnf.Path = jnf.Paths.get(file.s).nn

        if jnf.Files.isRegularFile(path)
        then seen(file) = Seen(jnf.Files.size(path), jnf.Files.getLastModifiedTime(path).nn.toMillis)

      catch case _: Exception => ()

  // The files which are not as they were: each which is new, or is gone, or is otherwise.
  def changed(before: Map[Text, Seen], after: Map[Text, Seen]): List[Text] =
    val altered: List[Text] =
      after.to[List].filter { (file, seen) => before.at(file).lay(true)(_ != seen) }.map(_(0))

    val gone: List[Text] = before.to[List].map(_(0)).filter(!after.defines(_))
    (altered + gone).order(_.s)

  // The directories to listen to for some files, and for the globs which name them: each
  // directory a file is in, and each a glob names files of, whether or not it has any yet.
  def inputs(root: Text, files: List[Text], globs: List[Text]): Inputs =
    def parent(file: Text): Text =
      val last: Int = file.s.lastIndexOf('/')
      if last <= 0 then t"/" else file.keep(last)

    def base(glob: Text): Text =
      val star: Int = glob.s.indexOf('*')
      val fixed: Text = if star < 0 then glob else glob.keep(star)
      parent(t"$root/$fixed")

    val directories: List[Text] = List.build: directories =>
      val seen: Set[Text] = Set.build: seen =>
        (root :: files.map(parent(_)) + globs.map(base(_))).each: directory =>
          if !seen.has(directory) then
            seen.add(directory)

            val exists: Boolean =
              try jnf.Files.isDirectory(jnf.Paths.get(directory.s).nn) catch case _: Exception => false

            if exists then directories.add(directory)

    val once: List[Text] = List.build: once =>
      val seen: Set[Text] = Set.build: seen =>
        files.each: file =>
          if !seen.has(file) then
            seen.add(file)
            once.add(file)

    Inputs(once, directories)

  // Every file the steps of a plan are compiled from, and the globs which name them.
  def sources
    ( build: Model.Build, modules: List[Text], universe: Text, choices: Recipe.Choices, root: Text )
  :   (List[Text], List[Text]) =

    Plan.of(build, modules, universe) match
      case plan: Plan.Planned =>
        val recipes: Map[Plan.Step, Recipe] = Recipe(build, plan.universe, choices)

        val globs: List[Text] = plan.steps.linearized.bind: step =>
          recipes.at(step).lay(List[Text]()): recipe =>
            recipe.sources + recipe.java + recipe.rust + recipe.resources

        (globs.bind(Construction.files(root, _)), globs)

      case _ =>
        (List[Text](), List[Text]())

  // What a build which is kept up last gave the compiler of a step: the step's key, and the
  // options, which are what its build chose of how it is compiled.
  case class Told(key: Text, options: List[Text])

  // What a build says of itself as it runs, for whatever keeps it up: what the compiler of
  // each step was given, by the step and the universe it was compiled for, and whether the
  // build was abandoned by whoever was watching it.
  final class Account:
    val told: juc.ConcurrentHashMap[Text, Told] = juc.ConcurrentHashMap()
    val abandoned: juca.AtomicBoolean = juca.AtomicBoolean(false)

    def note(step: Text, universe: Text, key: Text, options: List[Text]): Unit =
      told.put(t"$step for $universe", Told(key, options))

  // A build which is being kept up: what it is called, the root of its build file, and what
  // it last gave each compiler.
  private case class Standing(label: Text, root: Text, told: Map[Text, Told])

  private val standing: juc.ConcurrentHashMap[Text, Standing] = juc.ConcurrentHashMap()
  private val serial: juca.AtomicLong = juca.AtomicLong(0L)

  // Where two builds of one build file compile a step differently: the step, and what each
  // gives its compiler which the other does not.
  case class Difference(step: Text, other: Text, mine: List[Text], theirs: List[Text])

  def differences(label: Text, told: Map[Text, Told], others: List[(Text, Map[Text, Told])])
  :   List[Difference] =

    val found: List[Difference] = List.build: found =>
      others.each: (other, theirs) =>
        told.to[List].each: (step, mine) =>
          theirs.at(step).let: yours =>
            val added: List[Text] = mine.options.filter(!yours.options.has(_))
            val lacked: List[Text] = yours.options.filter(!mine.options.has(_))
            if !added.nil || !lacked.nil then found.add(Difference(step, other, added, lacked))

    found.order(_.step.s)

  private def told(record: Account): Map[Text, Told] = Map.build: told =>
    record.told.forEach { (step, said) => told(step.nn) = said.nn }

  // Says each difference which was not said before between this build and the others which
  // are kept up of the same build file.
  private def compare(id: Text, label: Text, root: Text, record: Account, said: juc.ConcurrentHashMap[Text, Text])
    ( using Stdio )
  :   Unit =

    val mine: Map[Text, Told] = told(record)
    standing.put(id, Standing(label, root, mine))

    val others: List[(Text, Map[Text, Told])] = List.build: others =>
      standing.forEach: (other, kept) =>
        if other.nn != id && kept.nn.root == root then others.add((kept.nn.label, kept.nn.told))

    differences(label, mine, others).each: difference =>
      val name: Text = t"${difference.step} ${difference.other}"
      val form: Text = t"${difference.mine.join(t" ")} / ${difference.theirs.join(t" ")}"

      if said.put(name, form) != form then
        Out.println(t"fury: $label and ${difference.other} compile ${difference.step} differently, so each compiles it for itself:")

        if !difference.mine.nil
        then Out.println(t"        $label alone gives its compiler ${difference.mine.join(t" ")}")

        if !difference.theirs.nil
        then Out.println(t"        ${difference.other} alone gives its compiler ${difference.theirs.join(t" ")}")

  private def relative(root: Text, file: Text): Text =
    if file.starts(t"$root/") then file.skip(root.length + 1) else file

  private def named(root: Text, files: List[Text]): Text =
    val names: List[Text] = files.map(relative(root, _))
    val count: Int = names.count { _ => true }

    names match
      case first :: second :: third :: _ :: _ => t"$first, $second, $third and ${count - 3} more"
      case _                                  => names.join(t", ")

  // Waits until a file is not as `before` has it, and says which are not; or until the user
  // says stop, which is `Unset`.
  private def await(before: Map[Text, Seen], inputs: () => Inputs, halt: Halting.Halt)
    ( using Resident, Stdio, Monitor, Watcher )
  :   Optional[List[Text]] =

    // The files are looked at straight away, for what changed while the build ran.
    val stirred: juca.AtomicBoolean = juca.AtomicBoolean(true)
    val found: juca.AtomicReference[List[Text]] = juca.AtomicReference(Nil)
    val ticks: juca.AtomicInteger = juca.AtomicInteger(0)

    def altered(): Boolean =
      val due: Boolean = ticks.incrementAndGet()%idle == 0

      if !stirred.getAndSet(false) && !due then false else
        val now: List[Text] = changed(before, seen(inputs().files))
        found.set(now)
        !now.nil

    // The files are looked at four times a second, until one has changed or the invocation
    // is stopped: by Ctrl+C, as a signal or as the key a terminal sends, or by `fury cancel`.
    def attend(): Unit =
      var waiting: Boolean = true

      while waiting do
        Halting.keys(halt)

        if halt.stopped || altered() then waiting = false
        else try Thread.sleep(250L) catch case _: InterruptedException => waiting = false

    val directories: List[Path on Linux] =
      inputs().directories.bind { directory => safely(directory.as[Path on Linux]).lay(List[Path on Linux]())(List(_)) }

    // What is heard of the directories only says when to look. Where nothing can be listened
    // to, the files are looked at as often as they are when nothing is heard.
    val listened: Optional[Unit] =
      safely:
        val watch = Watch(directories)

        try
          val listen: Runnable = scala.caps.unsafe.unsafeAssumePure: () =>
            try watch.batches(quiet*Second).each { _ => stirred.set(true) }
            catch case _: Exception => ()

          val thread: Thread = Thread(listen, "fury-watch")
          thread.setDaemon(true)
          thread.start()
          attend()

        finally watch.unregister()

    if listened.absent then attend()
    if halt.stopped || found.get.nn.nil then Unset else found.get.nn

  // Carries `once` out, and again whenever a file of `inputs` changes, until the user says
  // stop. `once` is told whether it is the first time, and is given a record to keep of what
  // it does. The outcome is that of the last time.
  def keep[outcome](label: Text, root: Text, halt: Halting.Halt)(inputs: () => Inputs)
    ( once: (Boolean, Account) => outcome )
    ( using Resident, Stdio, Monitor, Watcher )
  :   outcome =

    val id: Text = t"${serial.incrementAndGet()}"
    val said: juc.ConcurrentHashMap[Text, Text] = juc.ConcurrentHashMap()

    def round(first: Boolean): (outcome, Boolean) =
      val record: Account = Account()
      val result: outcome = once(first, record)
      compare(id, label, root, record, said)
      (result, record.abandoned.get || halt.stopped)

    def recur(before: Map[Text, Seen], last: outcome, abandoned: Boolean): outcome =
      if abandoned then last else
        val count: Int = inputs().files.count { _ => true }
        val files: Text = if count == 1 then t"1 file" else t"$count files"
        Out.println(t"fury: $label is built again when any of $files changes; Ctrl+C stops")

        await(before, inputs, halt).lay(last): files =>
          Out.println(t"")
          Out.println(t"fury: ${named(root, files)} changed")
          val next: Map[Text, Seen] = seen(inputs().files)
          val (result, abandoned) = round(false)
          recur(next, result, abandoned)

    try
      val before: Map[Text, Seen] = seen(inputs().files)
      val (result, abandoned) = round(true)
      recur(before, result, abandoned)

    finally standing.remove(id)
