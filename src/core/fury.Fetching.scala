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

import charsets.utf8Charset
import errorDiagnostics.emptyDiagnostics
import filesystemBackends.javaBaseFilesystem
import parsing.trackPositions
import systems.javaBaseSystem
import textSanitizers.skipSanitizer
import pyrocosm.Filing

// What a build takes from beyond itself by its address: a file, which is fetched once and
// kept, and is known afterwards by the hash of what was fetched. This stands in for the
// resolution of a coordinate through an index, which Fury does not yet do: an address says
// nothing of where a file is from or what it needs, so each file a module needs is named.
//
// A file is kept beneath a directory named for the hash of its address, under its own name,
// and the hash of its content is beside it. The hash is SHA-256, in hexadecimal, as
// `shasum -a 256` prints it.
object Fetching:
  def remote(reference: Text): Boolean = reference.starts(t"https://")

  private def hex(bytes: scala.Array[Byte]): Text = java.util.HexFormat.of().nn.formatHex(bytes).nn.tt

  private def sha256(bytes: scala.Array[Byte]): Text =
    hex(java.security.MessageDigest.getInstance("SHA-256").nn.digest(bytes).nn)

  def store(using Environment): Text =
    unsafely(Xdg.cacheHome[Path on Linux] / t"fury" / t"fetch").encode

  private def name(address: Text): Text = address.s.substring(address.s.lastIndexOf('/') + 1).nn.tt

  private def place(store: Text, address: Text): java.nio.file.Path =
    java.nio.file.Path.of(store.s, sha256(address.s.getBytes("UTF-8").nn).s, name(address).s).nn

  private def beside(file: java.nio.file.Path): java.nio.file.Path =
    file.resolveSibling(file.getFileName.toString + ".sha256").nn

  // Where a file is kept, if it has been fetched.
  def kept(store: Text, address: Text): Optional[Text] =
    val file = place(store, address)

    if java.nio.file.Files.isRegularFile(file) && java.nio.file.Files.isRegularFile(beside(file))
    then file.toString.tt
    else Unset

  // The hash of what was fetched from an address.
  def hash(store: Text, address: Text): Optional[Text] =
    val file = beside(place(store, address))

    try
      if !java.nio.file.Files.isRegularFile(file) then Unset
      else java.nio.file.Files.readString(file).nn.trim.nn.tt
    catch case _: Exception => Unset

  // The file at an address, fetched unless it is kept already: where it is, or nothing if it
  // could not be had. It is written beside where it is kept and moved there whole.
  def fetch(store: Text, address: Text): Optional[Text] =
    kept(store, address).or:
      val file = place(store, address)

      try
        java.nio.file.Files.createDirectories(file.getParent)
        val partial = file.resolveSibling(file.getFileName.toString + ".part").nn

        val client =
          java.net.http.HttpClient.newBuilder().nn
          . followRedirects(java.net.http.HttpClient.Redirect.NORMAL).nn
          . build().nn

        val request = java.net.http.HttpRequest.newBuilder(java.net.URI.create(address.s)).nn.build()

        val response =
          client.send(request, java.net.http.HttpResponse.BodyHandlers.ofFile(partial)).nn

        if response.statusCode != 200 then
          java.nio.file.Files.deleteIfExists(partial)
          Unset
        else
          val digest: Text = sha256(java.nio.file.Files.readAllBytes(partial).nn)
          java.nio.file.Files.writeString(beside(file), digest.s)

          java.nio.file.Files.move
            ( partial, file, java.nio.file.StandardCopyOption.REPLACE_EXISTING )

          file.toString.tt

      catch case _: Exception => Unset

// `fury edit hash`: fetch each file the build file names by its address, and write the hash of
// each beside its address where none is written. A hash which is written and is not that of
// what was fetched is said, and is left as it is: only whoever wrote it knows which is wrong.
object Hashes:
  type Outcome = Exit | NoBuildFile.type | CheckFailed.type | EditFailed.type

  // One dependency which names an address: the `index`th `keyword` of a module, or of the
  // `universe`th universe of it, counting each from nought.
  case class Named
    ( project:  Int,
      module:   Int,
      universe: Optional[Int],
      keyword:  Text,
      index:    Int,
      address:  Text,
      hash:     Optional[Text] ):

    def pointer: Tel.Pointer =
      val module: Tel.Pointer =
        Tel.Pointer.Empty / (t"project", project) / (t"module", this.module)

      universe.lay(module)(module / (t"universe", _)) / (keyword, index)

  // Every dependency of the build which names an address, in the order they are in.
  def named(build: Model.Build): List[Named] =
    List.build: named =>
      build.project.indexed.each: (project, projectIndex) =>
        project.module.indexed.each: (module, moduleIndex) =>
          def all(keyword: Text, written: List[Model.Dependency], universe: Optional[Int]): Unit =
            written.indexed.each: (dependency, index) =>
              if Fetching.remote(dependency.module) then
                named.add:
                  Named
                    ( projectIndex.n0, moduleIndex.n0, universe, keyword, index.n0,
                      dependency.module, dependency.hash )

          all(t"include", module.include, Unset)
          all(t"require", module.require, Unset)

          module.universe.indexed.each: (universe, index) =>
            all(t"include", universe.include, index.n0)
            all(t"require", universe.require, index.n0)

  // The build file's text with a hash beneath each of some dependencies.
  def rewritten(source: Text, hashes: List[(Named, Text)]): Optional[Text] =
    val insertions: List[Tel.Mutation.Op] =
      hashes.reverse.map: (named, hash) =>
        val compound = Tel.Compound(t"hash", Array(Tel.Atom.Inline(hash, 1)), Unset, Array.empty)
        Tel.Mutation.Op.Insert(named.pointer, compound)

    val parsed: Optional[Tel] =
      recover:
        case error: Tel.Error => Unset

      . protect(source.load[Tel].root)

    // The document puts an empty line after a line it has given its first child, which is
    // one more than was there: the line after each hash is taken away again.
    def tidied(text: Text): Text =
      val written: Set[Text] = hashes.map { (_, hash) => t"hash $hash" }.to[Set]
      var after: Boolean = false

      val lines: List[Text] = text.cut(t"\n").filter: line =>
        val spare: Boolean = after && line.trim == t""
        after = written.has(line.trim)
        !spare

      lines.join(t"\n")

    parsed.let: document =>
      safely(Tel.Mutation(document, insertions)).let(_.show).let(tidied(_))

  def run(directory: Text)(using Stdio, Environment): Outcome =
    Buildfile.in(directory).lay[Outcome](Check.missing(directory)): reading =>
      reading.build.lay[Outcome](CheckFailed): build =>
        val file: Text = reading.file.encode
        val store: Text = Fetching.store
        val found: List[Named] = named(build)

        def refuse(reason: Text): Outcome =
          Out.println(t"fury: $file was not rewritten: $reason")
          EditFailed

        // Each address is fetched once, however many dependencies name it.
        val hashes: Map[Text, Text] = Map.build: hashes =>
          found.each: named =>
            if !hashes.defines(named.address) then
              if Fetching.kept(store, named.address).absent then
                Out.println(t"fury: fetching ${named.address}")

              Fetching.fetch(store, named.address).let: kept =>
                Fetching.hash(store, named.address).let { hash => hashes(named.address) = hash }

        val unfetched: List[Text] =
          found.map(_.address).filter(!hashes.defines(_)).to[Set].to[List]

        val wrong: List[Named] = found.filter: named =>
          named.hash.lay(false) { hash => hashes.at(named.address).lay(false)(_ != hash) }

        val bare: List[(Named, Text)] = found.bind: named =>
          if named.hash.present then Nil
          else hashes.at(named.address).lay(List[(Named, Text)]()) { hash => List((named, hash)) }

        unfetched.each { address => Out.println(t"fury: $address could not be fetched") }

        wrong.each: named =>
          val actual: Text = hashes.at(named.address).or(t"")
          Out.println(t"fury: ${named.address} has the hash $actual, and not the one written")

        val written: Outcome =
          if bare.nil then
            Out.println(t"fury: $file has a hash for each of the ${found.count(_ => true)} addresses it names")
            Exit.Ok
          else
            safely(reading.file.read[Text]).lay(refuse(t"it could not be read")): source =>
              rewritten(source, bare).lay(refuse(t"the hashes could not be written")): text =>
                val (hashed, problems) = Buildfile.parse(text, file)

                hashed.lay(refuse(t"what it became was not a build")): hashed =>
                  if !problems.nil then refuse(t"what it became had problems") else
                    Filing.replace(reading.file, text)
                    Out.println(t"fury: $file: ${bare.count(_ => true)} hashes written")
                    Exit.Ok

        if unfetched.nil && wrong.nil then written else EditFailed
