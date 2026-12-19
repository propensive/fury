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

import scala.language.adhocExtensions

import java.lang.reflect as jlr
import java.net as jn

import dotty.tools.dotc.interfaces as dtdi

import soundness.*

// The Scala compiler, loaded apart from Fury (fury.md §6: a classloader for each release of a
// tool). Fury is itself made of the libraries it may be asked to build, and a compiler which
// shared Fury's classloader would find Fury's copy of a macro, or of what a compiler plugin
// needs, before the one a step had just compiled. So the compiler's own distribution, and
// nothing else, is loaded by a classloader whose parent has only the JDK and the few Java
// interfaces a compiler is driven through, which Fury and the compiler must agree on.
//
// The distribution is the one Fury was built with: each of its jars is found by a class it
// holds, since a launcher may name a jar by its digest.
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

  // What a coordinate of the compiler's own repository is answered by.
  val distribution: Map[Text, List[Text]] =
    Map
      ( t"scala3-compiler"   -> compiler,
        t"tasty-core"        -> List(t"dotty.tools.tasty.TastyFormat"),
        t"scala3-interfaces" -> List(t"dotty.tools.dotc.interfaces.Diagnostic"),
        t"scala3-staging"    -> staging )

  def version: Text = Scalac.version

  // The parent of the compiler's classloader: the JDK's classes, and the interfaces a compiler
  // is driven through, which are Fury's own, so that a reporter Fury makes is one the compiler
  // can call.
  private class Shared(own: ClassLoader) extends ClassLoader(ClassLoader.getPlatformClassLoader):
    override def loadClass(name: String | Null, resolve: Boolean): Class[?] | Null =
      if name.nn.startsWith("dotty.tools.dotc.interfaces.") then own.loadClass(name)
      else super.loadClass(name, resolve)

  private lazy val loader: ClassLoader =
    val urls = java.util.ArrayList[jn.URL]()

    jars(library + staging).each: jar =>
      urls.add(java.nio.file.Path.of(jar.s).nn.toUri.nn.toURL.nn)
      ()

    val shared = Shared(Dotty.getClass.getClassLoader.nn)
    new jn.URLClassLoader(urls.toArray(new scala.Array[jn.URL | Null](0)), shared)

  private def module(name: Text): AnyRef =
    loader.loadClass(name.s).nn.getField("MODULE$").nn.get(null).nn

  private def method(owner: AnyRef, name: Text): Optional[jlr.Method] =
    val methods = owner.getClass.getMethods.nn
    var found: Optional[jlr.Method] = Unset
    var index: Int = 0

    // Terminated by the array's length.
    while index < methods.length do
      val candidate = methods(index).nn
      if found.absent && candidate.getName.nn == name.s then found = candidate
      index += 1

    found

  // What Proscala says of a diagnostic beyond the interface it is reported through: the
  // message with its markup (`-Zsemantic-diagnostics`), and its code (`-Zbolt-codes`). Each is
  // had by reflection, from a compiler which may not have it.
  private def markup(diagnostic: dtdi.Diagnostic): Optional[Text] =
    try
      val message: AnyRef = diagnostic.getClass.getMethod("msg").nn.invoke(diagnostic).nn
      val raw: String = message.getClass.getMethod("message").nn.invoke(message).nn.toString
      if raw.indexOf('') >= 0 then raw.tt else Unset
    catch case _: Exception => Unset

  private def code(diagnostic: dtdi.Diagnostic): Optional[fulminate.Bolt] =
    try
      val codes: AnyRef = module(t"dotty.tools.dotc.reporting.BoltCodes$$")
      val message: AnyRef = diagnostic.getClass.getMethod("msg").nn.invoke(diagnostic).nn

      method(codes, t"applies").let: applies =>
        if applies.invoke(codes, Int.box(diagnostic.level), message) != java.lang.Boolean.TRUE
        then Unset
        else method(codes, t"code").let: code =>
          val bolt = safely(fulminate.Bolt.parse(code.invoke(codes, message).nn.toString.tt))
          bolt.let { bolt => if bolt.coded then bolt else Unset }

    catch case _: Exception => Unset

  private def notice(diagnostic: dtdi.Diagnostic): Compiler.Notice =
    val importance: Compiler.Importance = diagnostic.level match
      case dtdi.Diagnostic.ERROR   => Compiler.Importance.Error
      case dtdi.Diagnostic.WARNING => Compiler.Importance.Warning
      case _                       => Compiler.Importance.Info

    val message: Text = diagnostic.message.nn.tt
    val position: dtdi.SourcePosition | Null = diagnostic.position.nn.orElse(null)

    if position == null
    then Compiler.Notice(importance, t"", message, Unset, markup(diagnostic), code(diagnostic))
    else
      val span: Span =
        Span.area
          ( position.startLine.z, position.startColumn.z, position.endLine.z,
            position.endColumn.z )

      val file: Text = position.source.nn.path.nn.tt
      Compiler.Notice(importance, file, message, span, markup(diagnostic), code(diagnostic))

  // The notices of one run, newest first. A run reports from one thread at a time.
  private class Collector() extends dtdi.SimpleReporter:
    // [field-purity] a run's notices, written by its compiler and read when it has ended
    @scala.caps.unsafe.untrackedCaptures
    private var reported: List[Compiler.Notice] = Nil

    def report(diagnostic: dtdi.Diagnostic | Null): Unit =
      if diagnostic != null then reported = notice(diagnostic) :: reported

    def notices: List[Compiler.Notice] = reported.reverse

  case class Run(result: Compiler.Result, notices: List[Compiler.Notice], millis: Long)

  // One run of the compiler, with the arguments it would be given on a command line.
  def compile(arguments: List[Text]): Run =
    val started: Long = java.lang.System.currentTimeMillis
    val collector = Collector()
    val strings = java.util.ArrayList[String]()

    arguments.each: argument =>
      strings.add(argument.s)
      ()

    val array =
      Universal.cast[scala.Array[String]](strings.toArray(new scala.Array[String | Null](0)).nn)

    val result: Compiler.Result =
      try
        val main: AnyRef = module(t"dotty.tools.dotc.Main$$")

        val process: jlr.Method =
          main.getClass.getMethod
            ( "process",
              array.getClass,
              classOf[dtdi.SimpleReporter],
              classOf[dtdi.CompilerCallback] )
          . nn

        process.invoke(main, array, collector, null) match
          case result: dtdi.ReporterResult =>
            if result.hasErrors then Compiler.Result.Failure else Compiler.Result.Success

          case _ =>
            Compiler.Result.Failure

      catch
        case error: jlr.InvocationTargetException =>
          Compiler.Result.Crash(StackTrace(Optional(error.getCause).or(error)))

        case error: Exception =>
          Compiler.Result.Crash(StackTrace(error))

    Run(result, collector.notices, java.lang.System.currentTimeMillis - started)
