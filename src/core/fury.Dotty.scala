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

import logging.silentLogging
import probates.cancelProbate
import systems.javaBaseSystem

// The Scala compiler, which Anthology drives (`Scalac`). Fury is itself made of the libraries
// it may be asked to build, and a compiler which shared Fury's classloader would find Fury's
// copy of a macro, or of what a compiler plugin needs, before the one a step had just
// compiled. Anthology's compiler is in a classloader of its own (`Scalac.Loading.Own`, which is
// the choice when none is made): the compiler and the Scala library Fury was built with,
// defined afresh over the JDK alone, so that a step's macros and plugins are had from the
// classpath it is given (fury.md §6: a classloader for each release of a tool).
//
// What a step is compiled against is on disk, though, and so the jars of that distribution are
// found here: each by a class it holds, since a launcher may name a jar by its digest.
object Dotty:
  private def jar(witness: Text): Optional[Text] =
    try
      val loader: ClassLoader = Dotty.getClass.getClassLoader.nn
      val source = Class.forName(witness.s, false, loader).nn.getProtectionDomain.nn.getCodeSource

      Optional(source).let: source =>
        java.nio.file.Path.of(source.getLocation.nn.toURI).nn.toString.tt

    catch case _: Exception => Unset

  def jars(witnesses: List[Text]): List[Text] =
    List.build: jars =>
      val seen: Set[Text] = Set.build: seen =>
        witnesses.each: witness =>
          jar(witness).let: jar =>
            if !seen.has(jar) then
              seen.add(jar)
              jars.add(jar)

  // The standard library, which every step is compiled against.
  val library: List[Text] = List(t"scala.Predef", t"scala.quoted.Expr", t"scala.Universal")

  // The compiler and what it needs, which is what answers the coordinate of the compiler.
  val compiler: List[Text] =
    List
      ( t"dotty.tools.dotc.Main", t"dotty.tools.dotc.interfaces.Diagnostic",
        t"dotty.tools.tasty.TastyFormat", t"org.objectweb.asm.ClassWriter",
        t"org.objectweb.asm.tree.ClassNode", t"org.objectweb.asm.tree.analysis.Analyzer",
        t"org.objectweb.asm.commons.Remapper", t"org.objectweb.asm.util.Printer",
        t"xsbti.AnalysisCallback", t"xsbti.Logger" )

  val staging: List[Text] = t"scala.quoted.staging.Compiler" :: compiler
  val inspector: List[Text] = t"scala.tasty.inspector.TastyInspector" :: compiler

  // What a coordinate of the compiler's own repository is answered by.
  val distribution: Map[Text, List[Text]] =
    Map
      ( t"scala3-compiler"        -> compiler,
        t"tasty-core"             -> List(t"dotty.tools.tasty.TastyFormat"),
        t"scala3-interfaces"      -> List(t"dotty.tools.dotc.interfaces.Diagnostic"),
        t"scala3-staging"         -> staging,
        t"scala3-tasty-inspector" -> inspector )

  def version: Text = Scalac.version

  // How a compiler's run ended. One which was `cancelled` was stopped (`Halting.Stop`), and
  // its result says nothing: it may have made part of what it was asked for, or all of it.
  case class Run
    ( result:    Compiler.Result,
      notices:   List[Compiler.Notice],
      millis:    Long,
      cancelled: Boolean = false )

  // The stack of the thread a compiler runs on, where a build file does not say (`set stack`).
  val stack: Memory = 64.mib

  // One run of the Java compiler, which is that of the JDK Fury runs on: `sources`, each the
  // text of the file it is named for, compiled against `classpath` into `directory`. It says
  // of a notice where in a file it is, and not which file, so the file is known only where
  // there is one.
  def javac
    ( classpath: List[Text],
      sources:   Map[Text, Text],
      directory: Path on Linux,
      stack:     Memory )
    ( using Monitor )
  :   Run =

    val started: Long = java.lang.System.currentTimeMillis
    def elapsed: Long = java.lang.System.currentTimeMillis - started
    def refused: Run = Run(Compiler.Result.Failure, Nil, elapsed)

    val only: Optional[Text] = sources.keys.to[List] match
      case file :: Nil => file
      case _           => Unset

    def located(notice: Compiler.Notice): Compiler.Notice =
      only.let { path => notice.copy(file = path) }.or(notice)

    // As for the Scala compiler, below: the thread it runs on has the stack it is to have.
    given Threading = threads.stackThreads(stack)

    safely:
      supervise:
        val process = Javac(Nil)(LocalClasspath(classpath.map(entry(_))*))(sources, directory)
        val result = process.complete()
        Run(result, process.notices.map(located(_)), elapsed)

    . or(refused)

  // A launcher's jar need not be named as one, so an entry is what it is on disk.
  private def entry(path: Text): Classpath.Entry.Directory | Classpath.Entry.Jar =
    if java.nio.file.Files.isDirectory(java.nio.file.Path.of(path.s)) || path.ends(t"/")
    then Classpath.Entry.Directory(path)
    else Classpath.Entry.Jar(path)

  // A step's Scala and Java sources, compiled as the step needs. The Scala compiler is shown
  // the Java sources, so that it knows what they define, and makes nothing of them; the Java
  // compiler then has what the Scala compiler made beside what the step is compiled against.
  // `shown` is every source, and `mixed` whether any of them is Scala.
  def both
    ( options:   List[Text],
      classpath: List[Text],
      shown:     Map[Text, Text],
      javas:     Map[Text, Text],
      mixed:     Boolean,
      directory: Path on Linux,
      classes:   Text,
      stack:     Memory,
      javaStack: Memory )
    ( progress: Compiler.Progress -> Unit, stop: Halting.Stop = Halting.Stop() )
    ( using Monitor )
  :   Run =

    def scala(): Run = compile(options, classpath, shown, directory, stack)(progress, stop)

    // The Java compiler is not one which can be stopped: it is not started where the step
    // has been, and where it has started it ends in its own time.
    def java(): Run =
      if stop.stopped then Run(Compiler.Result.Failure, Nil, 0L, true) else
        val run: Run = javac(classes :: classpath, javas, directory, javaStack)
        run.copy(cancelled = stop.stopped)

    if javas.nil then scala() else if !mixed then java() else
      val first: Run = scala()

      if first.result != Compiler.Result.Success || first.cancelled then first else
        val second: Run = java()

        Run
          ( second.result, first.notices + second.notices, first.millis + second.millis,
            second.cancelled )

  // One run of the compiler: `sources`, each the text of the file it is named for, compiled
  // against `classpath` into `directory`, with `progress` told how far it has got whenever
  // that changes. It returns when the run has ended.
  //
  // `stop` stops it: the compiler asks, each time it has got further and often between, whether
  // it is still wanted, and is told that it is not (`Compiler.Process.abort`). It then ends
  // where it is, which is promptly; and since it may have written some classes of the step
  // and not others, a run which was stopped is `cancelled` whatever it says its result was.
  def compile
    ( options:   List[Text],
      classpath: List[Text],
      sources:   Map[Text, Text],
      directory: Path on Linux,
      stack:     Memory )
    ( progress: Compiler.Progress -> Unit, stop: Halting.Stop = Halting.Stop() )
    ( using Monitor )
  :   Run =

    val started: Long = java.lang.System.currentTimeMillis
    def elapsed: Long = java.lang.System.currentTimeMillis - started
    val scalac = Scalac[3.9](List(Scalac.Option[3.9](options*)))

    // A compiler which cannot be had, or will not take its options, has not compiled.
    def refused: Run = Run(Compiler.Result.Failure, Nil, elapsed)

    // Anthology's driver names the file of a diagnostic by the last part of the name its source
    // was given, so each is given its path again, where one source alone ends in that name.
    def name(path: Text): Text = path.s.substring(path.s.lastIndexOf('/') + 1).nn.tt
    val names: List[Text] = sources.keys.to[List].map(name(_))

    val paths: Map[Text, Text] = Map.build: paths =>
      sources.keys.each: path =>
        if names.count(_ == name(path)) == 1 then paths(name(path)) = path

    def located(notice: Compiler.Notice): Compiler.Notice =
      paths.at(notice.file).let { path => notice.copy(file = path) }.or(notice)

    // The compiler recurses as deeply as the code it is given is nested, which for some sources
    // is deeper than an ordinary thread's stack; and a compiler whose stack is exhausted ends
    // without saying that it has, so the run would never be seen to end. Its thread, which
    // Anthology starts under the monitor it is given, is therefore one with a deep stack: that
    // which the build file gives the tool, or `Dotty.stack`.
    given Threading = threads.stackThreads(stack)

    if stop.stopped then Run(Compiler.Result.Failure, Nil, 0L, true) else safely:
      supervise:
        val process = scalac(LocalClasspath(classpath.map(entry(_))*))(sources, directory)
        val abort: Runnable = scala.caps.unsafe.unsafeAssumePure { () => process.abort() }
        stop.arm(abort)

        // Each change in how far the compiler has got is passed on as it comes. The feed ends
        // when the run does.
        val watcher: Task[Unit] =
          scala.caps.unsafe.unsafeAssumePure:
            async:
              process.updates.records.each:
                case Compiler.Process.Update.Progressed(update) => progress(update)
                case _                                          => ()

        val result = process.complete()
        safely(watcher.await())
        Run(result, process.notices.map(located(_)), elapsed, stop.stopped)

    . or(refused.copy(cancelled = stop.stopped))
