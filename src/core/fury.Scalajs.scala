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

// Scala.js, which is the `sjsir` universe: a step is compiled by the same compiler, told to
// write Scala.js IR beside its classes (`-scalajs`), against the Scala.js builds of the
// libraries every step has; and an artifact is that IR linked, with what it reaches of those
// libraries, into JavaScript or WebAssembly (`Linking`).
object Scalajs extends Backend:
  val universe: Text = t"sjsir"
  val component: Text = t"scala-js"

  // What turns the compiler's Scala.js backend on, which a step of the universe always has.
  val option: Text = t"-scalajs"
  override def flags: List[Text] = List(option)

  // The release of Scala.js, which is that of the linker Fury has. The compiler says which IR
  // it writes, but not of a release: a fork's compiler may be built from Scala.js as it was
  // between two.
  lazy val version: Optional[Text] =
    try org.scalajs.ir.ScalaJSVersions.current.nn.tt catch case _: LinkageError => Unset

  // Where the libraries are: those which are Scala's in the compiler's release, and Scala.js's
  // library of Java where Scala.js is published, which for the fork that writes
  // WebAssembly is under its own name.
  def library: List[Text] = version.lay(List[Text]()): version =>
    val scala: Text = Backend.scala
    val proscala: Text = Backend.proscala
    val group: Text = if version.contains(t"-wasm") then t"io/github/scala-wasm" else t"org/scala-js"
    val central: Text = t"${Backend.central}/$group/scalajs-javalib/$version"

    List
      ( t"$proscala/scala3-library_sjs1_3-$scala.jar",
        t"$proscala/proscala-library_sjs1_3-$scala.jar",
        t"$proscala/scalajs-library_2.13-$scala.jar",
        t"$proscala/scalajs-scalalib_2.13-$scala.jar",
        t"$central/scalajs-javalib-$version.jar" )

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
