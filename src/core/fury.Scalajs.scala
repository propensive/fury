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

import org.scalajs.linker.interface.StandardConfig

import filesystemBackends.javaBaseFilesystem
import probates.cancelProbate
import systems.javaBaseSystem
import workingDirectories.javaBaseWorkingDirectory

// Scala.js, which is the `sjsir` universe: a step is compiled by the same compiler, told to
// write Scala.js IR beside its classes (`-scalajs`), against the Scala.js builds of the
// libraries every step has; and an artifact of the type `js-app` is that IR linked, with what
// it reaches of those libraries, into one file of JavaScript.
//
// The compiler is the one Fury was built with, and the linker the one Anthology has
// (`sjsEdges`), so the libraries are those of the compiler's release and of the linker's.
// They are fetched by their addresses and kept, as a file a build file names by its address
// is.
object Scalajs:
  val universe: Text = t"sjsir"

  // What turns the compiler's Scala.js backend on, which a step of the universe always has.
  val option: Text = t"-scalajs"

  // The constituent of a toolchain which is Scala.js itself, and so is not left out.
  val component: Text = t"scala-js"

  // The type of an artifact which is linked JavaScript, and the settings it may have.
  val application: Text = t"js-app"
  val main: Text = t"main-class"
  val optimizer: Text = t"optimizer"
  val optimizers: Set[Text] = Set(t"none", t"fast", t"closure")

  // The release of Scala.js, which is that of the linker Fury has. The compiler says which IR
  // it writes, but not of a release: a fork's compiler may be built from Scala.js as it was
  // between two.
  lazy val version: Optional[Text] =
    try org.scalajs.ir.ScalaJSVersions.current.nn.tt catch case _: LinkageError => Unset

  // Where the libraries are: those which are Scala's in the compiler's release, and Scala.js's
  // own library of Java where Scala.js is published, which for the fork that writes
  // WebAssembly is under its own name.
  def library: List[Text] = version.lay(List[Text]()): version =>
    val scala: Text = Dotty.version
    val release: Text = scala.s.substring(scala.s.lastIndexOf("-pro-") + 5).nn.tt
    val proscala: Text = t"https://github.com/propensive/proscala/releases/download/$release"
    val group: Text = if version.contains(t"-wasm") then t"io/github/scala-wasm" else t"org/scala-js"
    val central: Text = t"https://repo1.maven.org/maven2/$group/scalajs-javalib/$version"

    List
      ( t"$proscala/scala3-library_sjs1_3-$scala.jar",
        t"$proscala/proscala-library_sjs1_3-$scala.jar",
        t"$proscala/scalajs-library_2.13-$scala.jar",
        t"$proscala/scalajs-scalalib_2.13-$scala.jar",
        t"$central/scalajs-javalib-$version.jar" )

  // The hash of each library of the releases Fury is built with. A library of another release
  // has none here, and is used as it is fetched.
  val hashes: Map[Text, Text] =
    val scala: Text = t"3.11.0-993525155de81015-pro-1.8.1"
    val proscala: Text = t"https://github.com/propensive/proscala/releases/download/1.8.1"
    val central: Text = t"https://repo1.maven.org/maven2/io/github/scala-wasm/scalajs-javalib"

    Map
      ( t"$proscala/scala3-library_sjs1_3-$scala.jar" ->
          t"b17dafe4b9f2b5cfffeb1326d49e8bc0d92370804120b44801ae3811bace55cc",
        t"$proscala/proscala-library_sjs1_3-$scala.jar" ->
          t"9c5d8e058f488dd30b67f3f66e1e2ba2d2dfa880fb861935e4eee59074851515",
        t"$proscala/scalajs-library_2.13-$scala.jar" ->
          t"9f18041cf1f96f266d87cf8ba218d5d04388f9a411321792044bf097108ce34e",
        t"$proscala/scalajs-scalalib_2.13-$scala.jar" ->
          t"f29adc3030ba9cacebd9afb45713f6aab284b2c519603d9826d8210dec2884d6",
        t"$central/1.22.0-wasm.4/scalajs-javalib-1.22.0-wasm.4.jar" ->
          t"5f5a48ada01e41b1dee21631a185350b0fc8bf262dc1b14c80a5d0012c684046" )

  // What is wrong with the libraries as they are kept, if anything: one which is not there,
  // or which is not what it was when Fury was built.
  def faults(store: Text): List[Text] =
    if version.absent then List(t"this Fury has no Scala.js linker") else library.bind: address =>
      Fetching.kept(store, address).lay(List(t"it needs $address, which could not be fetched")): _ =>
        val actual: Text = Fetching.hash(store, address).or(t"")

        hashes.at(address).lay(List[Text]()): hash =>
          if hash == actual then Nil
          else List(t"$address has the hash $actual, and not $hash which Fury expects of it")

  enum Linked:
    case Done(file: Text, bytes: Long, millis: Long, said: List[Text])
    case Failed(said: List[Text], millis: Long)

  // What the linker says which a reader wants: its warnings and its errors.
  private final class Hearing extends Loggable:
    type Self = Link.Event
    val said: java.util.concurrent.ConcurrentLinkedQueue[Text] =
      java.util.concurrent.ConcurrentLinkedQueue()

    def log(level: Log.Level, timestamp: Long, event: => Link.Event): Unit =
      if level == Log.Level.Warn || level == Log.Level.Fail then event match
        case Link.Event.Message(message) => said.add(message)
        case _                           => ()

  private def entry(path: Text): Classpath.Entry.Directory | Classpath.Entry.Jar =
    if java.nio.file.Files.isDirectory(java.nio.file.Path.of(path.s)) || path.ends(t"/")
    then Classpath.Entry.Directory(path)
    else Classpath.Entry.Jar(path)

  // One link: the IR in `classes`, and what it reaches of `classpath`, as a script which runs
  // the `main` of `entry` when it is loaded, if there is one; written to `file`. The linker
  // names what it writes itself, so it writes into `scratch`, and its file is moved.
  //
  // `none` links without the optimizer, `fast` with it, and `closure` with it and then through
  // Google's Closure compiler, with the checks a program in production does without.
  def link
    ( classes:   Text,
      classpath: List[Text],
      entry:     Optional[Text],
      optimizer: Text,
      scratch:   Text,
      file:      Text )
    ( using Monitor )
  :   Linked =

    val started: Long = java.lang.System.currentTimeMillis
    def elapsed: Long = java.lang.System.currentTimeMillis - started
    val hearing: Hearing = Hearing()
    def said: List[Text] = hearing.said.to[List]

    val applies: Artifact -> Boolean = _ => true
    def setting(edit: StandardConfig -> StandardConfig): Toolchain.Setting =
      Toolchain.Setting[StandardConfig](applies)(edit)

    val settings: List[Toolchain.Setting] =
      List(setting(_.withSourceMap(false))) +
        ( if optimizer == t"none" then List(setting(_.withOptimizer(false)))
          else if optimizer != t"closure" then List(setting(_.withOptimizer(true)))
          else
            List
              ( setting(_.withOptimizer(true)),
                setting(_.withClosureCompiler(true)),
                setting(_.withSemantics(_.optimized)) ) )

    def path(text: Text): Optional[Path on Local] = safely(text.as[Path on Local])

    val result: Optional[Linked] =
      safely:
        given (Link.Event is Loggable) = hearing

        val main: List[EntryPoint] =
          entry.lay(List[EntryPoint]()) { name => List(EntryPoint(Fqcn(name))) }

        val linked: Path on Local =
          Toolchain(sjsEdges()).produce
            ( Deliverable.Emission
                ( classes.as[Path on Local], LocalClasspath(classpath.map(Scalajs.entry(_))*) ),
              Toolchain.Universe.Sjsir,
              anthology.Js(anthology.Js.Module.Script),
              scratch.as[Path on Local],
              settings,
              main )

        val made = java.nio.file.Path.of(linked.encode.s).nn
        val target = java.nio.file.Path.of(file.s).nn
        java.nio.file.Files.createDirectories(target.getParent)
        java.nio.file.Files.move(made, target, java.nio.file.StandardCopyOption.REPLACE_EXISTING)
        Linked.Done(file, java.nio.file.Files.size(target), elapsed, said)

    result.or(Linked.Failed(said, elapsed))
