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

// A universe other than the JVM, as the compiler is told of it: the options which make the
// compiler write for it, the builds of the standard libraries a step is compiled against and
// linked with, and the compiler plugin which writes for it, if a plugin does.
//
// The compiler is the one Fury was built with, and so is each linker, so the libraries are
// those of the compiler's release and of the linker's. They are fetched by their addresses and
// kept, as a file a build file names by its address is, and each is held to the hash it had
// when Fury was built; a library of another release has none, and is used as it is fetched.
trait Backend:
  def universe: Text

  // The constituent of a toolchain which is the platform itself, and so is not left out.
  def component: Text

  // The release of the platform, which is that of the linker Fury has.
  def version: Optional[Text]

  def flags: List[Text] = Nil
  def library: List[Text]
  def plugin: Optional[Text] = Unset
  def hashes: Map[Text, Text]

  def addresses: List[Text] = library + plugin.lay(List[Text]())(List(_))

  // What the compiler is told for the platform, once what it needs is kept.
  def options(store: Text): List[Text] =
    flags + plugin.let(Fetching.kept(store, _)).lay(List[Text]()) { jar => List(t"-Xplugin:$jar") }

  def libraries(store: Text): List[Text] =
    library.bind(Fetching.kept(store, _).lay(List[Text]())(List(_)))

  // What is wrong with the libraries as they are kept, if anything: one which is not there,
  // or which is not what it was when Fury was built.
  def faults(store: Text): List[Text] =
    if version.absent then List(t"this Fury has no linker for $universe") else addresses.bind: address =>
      Fetching.kept(store, address).lay(List(t"it needs $address, which could not be fetched")): _ =>
        val actual: Text = Fetching.hash(store, address).or(t"")

        hashes.at(address).lay(List[Text]()): hash =>
          if hash == actual then Nil
          else List(t"$address has the hash $actual, and not $hash which Fury expects of it")

object Backend:
  // The compiler's own release, and where its files are.
  def scala: Text = Dotty.version
  def proscala: Text =
    val release: Text = scala.s.substring(scala.s.lastIndexOf("-pro-") + 5).nn.tt
    t"https://github.com/propensive/proscala/releases/download/$release"

  val central: Text = t"https://repo1.maven.org/maven2"

  def of(universe: Text): Optional[Backend] =
    val scalajs: Optional[Backend] = Scalajs
    val native: Optional[Backend] = Scalanative
    if universe == Scalajs.universe then scalajs else if universe == Scalanative.universe then native else Unset

// Scala Native, which is the `nir` universe: a step is compiled by the same compiler with
// Scala Native's plugin, which writes NIR beside the classes, against the Scala Native builds
// of the libraries; and an executable is that NIR linked, through LLVM, for one platform.
object Scalanative extends Backend:
  val universe: Text = t"nir"
  val component: Text = t"scala-native"

  lazy val version: Optional[Text] =
    try scala.scalanative.nir.Versions.current.nn.tt catch case _: LinkageError => Unset

  // The libraries are named for the series of releases whose NIR is one format: `0.5`.
  private def series(version: Text): Text =
    val string: String = version.s
    val second: Int = string.indexOf('.', string.indexOf('.') + 1)
    if second < 0 then version else string.substring(0, second).nn.tt

  override def plugin: Optional[Text] =
    version.let(_ => t"${Backend.proscala}/nscplugin_3-${Backend.scala}.jar")

  def library: List[Text] = version.lay(List[Text]()): version =>
    val suffix: Text = t"_native${series(version)}_3"
    val native: Text = t"${Backend.central}/org/scala-native"

    List
      ( t"${Backend.proscala}/proscala-library$suffix-${Backend.scala}.jar",
        t"${Backend.proscala}/scalalib$suffix-${Backend.scala}.jar" ) +
      List(t"javalib", t"auxlib", t"clib", t"posixlib", t"nativelib").map: name =>
        t"$native/$name$suffix/$version/$name$suffix-$version.jar"

  val hashes: Map[Text, Text] = Map()
