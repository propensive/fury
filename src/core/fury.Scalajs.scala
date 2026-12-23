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
    val scala: Text = t"3.11.0-bbeed1c590c14743-pro-1.9.0"
    val proscala: Text = t"https://github.com/propensive/proscala/releases/download/1.9.0"
    val central: Text = t"https://repo1.maven.org/maven2/io/github/scala-wasm/scalajs-javalib"

    Map
      ( t"$proscala/scala3-library_sjs1_3-$scala.jar" ->
          t"538fa95ae27037ca291d296483b1a140e66db490a82d5277d3fa9d3e84bd5861",
        t"$proscala/proscala-library_sjs1_3-$scala.jar" ->
          t"46a72e6a96694a04398550ebf0d68026f91ac0914554bb0f31bfa63baa2d2c80",
        t"$proscala/scalajs-library_2.13-$scala.jar" ->
          t"d1d2706d70de0fd51a526e58b8f2a223be493327dd92936c00d72080b57a240a",
        t"$proscala/scalajs-scalalib_2.13-$scala.jar" ->
          t"abdb7c5feebd3b6b784e3f4c09efb6a56b7f508581e8602171c3feee9ee10ba9",
        t"$central/1.22.0-wasm.4/scalajs-javalib-1.22.0-wasm.4.jar" ->
          t"5f5a48ada01e41b1dee21631a185350b0fc8bf262dc1b14c80a5d0012c684046" )
