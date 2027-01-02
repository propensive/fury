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

import java.util.concurrent.atomic as juca

import soundness.*

import codepages.utf8Codepage
import errorDiagnostics.emptyDiagnostics
import parsing.trackPositions
import proscenium.List
import sortingAlgorithms.timsort
import pyrocosm.Resources
import strategies.throwUnsafely

// Tests for what `fury check` decides from files alone (fury.md §15, step 1): that every schema
// the tool ships reconstructs and passes stratiform's validity battery, that the repository's
// specimens validate against them, that the schema of a build file can still read what was
// written against each schema published before it, that the model and that schema have the same
// fields, that a build file is read to the model or to its problems (`Buildfile`), and that
// the lint finds what the registry does not have and what a build file names without declaring,
// each at its line, and nothing else. The repository's `.tel` files are read from the
// `specimens/` resources the build copies them into, through the thread-context classloader as
// `Schemas` reads its own, so the suite does not depend on its working directory — stratiform is
// the validator here because the `tel` command's own `validate` predates the schema headers these
// files carry. The bolt codes of a representative few of Fury's errors, findings and diagnostics
// are checked as they are written.
object Tests extends Suite(m"Fury tests"):
  // `supervise`, on threads which are ended before it returns, and so are not a test's to
  // account for: a test is to be pure.
  private def supervised[result](block: Monitor ?=> result)(using Probate.Shared, Codepoint)
  :   result =

    import threads.platformThreads
    scala.caps.unsafe.unsafeDiscardUses(supervise(block))

  private def declared(arg: Model.Argument): (Text, Optional[Text]) = (arg.name, arg.default)

  private def decoded(tel: Tel): Model.Build = Model.decode(tel)

  private def specimen(name: Text): Text =
    Resources.text(t"specimens/$name").or(abort(SchemaError(SchemaError.Reason.Absent(name))))

  private def codes(problems: List[pyrocosm.Block.Diagnostic]): Text =
    problems.map(_.code.let(_.text).or(t"")).join(t" ")

  private def places(problems: List[pyrocosm.Block.Diagnostic]): Text =
    problems.map(_.location.let(_.text).or(t"")).join(t" ")

  private def message(diagnostic: pyrocosm.Block.Diagnostic): Text =
    diagnostic.message.map:
      case pyrocosm.Block.Paragraph(content) => pyrocosm.Inline.plain(content)
      case _                                 => t""

    . join

  // The build schema with a `licence` in each project: one a later Fury might read.
  private def richer: Tel =
    revised
      ( t"  field id Identifier\n",
        t"  field id Identifier\n  field licence String optional\n" )

  // The build schema with one passage of its text replaced: a schema some other Fury might read.
  private def revised(passage: Text, replacement: Text): Tel =
    val source: Text = Schemas.source(t"build.schema.tel").or(t"")
    if !source.contains(passage) then abort(SchemaError(SchemaError.Reason.Absent(passage)))
    source.sub(passage, replacement).read[Tel]

  // Where the schema derived from the model's types and the written one differ in what a
  // document may say: each record's keywords and their order, which of them repeat, and which
  // hold a record of their own. What a scalar must look like, which fields are required and
  // which are flags are the written schema's alone to say, and are not compared.
  private def differences(derived: Tels, written: Tels): List[Text] =
    var seen: List[(Text, Text)] = Nil

    def struct(schema: Tels, fieldType: Tels.Type): Optional[(Text, Tels.Struct)] =
      fieldType match
        case struct: Tels.Struct =>
          (t"", struct)

        case Tels.Reference(name) =>
          schema.records.to[List].seek(_.name == name).let: record =>
            (name, Tels.Struct(record.members, record.validators))

        case _ =>
          Unset

    def fields(struct: Tels.Struct): List[Tels.Field] =
      struct.members.to[List].sweep { case field: Tels.Field => field }

    def compare(path: Text, left: Tels.Struct, right: Tels.Struct): List[Text] =
      val model = fields(left)
      val schema = fields(right)
      val modelKeywords: Text = model.map(_.keyword).join(t" ")
      val schemaKeywords: Text = schema.map(_.keyword).join(t" ")

      if modelKeywords != schemaKeywords
      then List(t"$path: the model has $modelKeywords, the schema $schemaKeywords")
      else model.zip(schema).bind: (model, schema) =>
        val here = t"$path/${model.keyword}"

        val repeats: List[Text] =
          if (model.repeatable == Tels.Polarity.Loose) == (schema.repeatable == Tels.Polarity.Loose)
          then Nil
          else List(t"$here: repeatable in one alone")

        val modelStruct = struct(derived, model.fieldType)
        val schemaStruct = struct(written, schema.fieldType)

        val alone: List[Text] = List(t"$here: a record in one alone")

        val nested: List[Text] =
          modelStruct.lay(if schemaStruct.absent then Nil else alone):
            (left, modelStruct) =>
              schemaStruct.lay(alone): (right, schemaStruct) =>
                if left != t"" && seen.exists(_ == (left, right)) then Nil else
                  seen = (left, right) :: seen
                  compare(here, modelStruct, schemaStruct)

        repeats + nested

    compare(t"", derived.document, written.document)

  // A build with dependencies its modules have anyway: `scene` includes `words`, which `verse`
  // passes on, and requires it too; and `act` includes `verse` for JavaScript, which `scene`
  // passes on. `act` keeps `words`, which it has otherwise only through a requirement.
  private def plays: Text =
    t"""tel 1.0 ${Schemas.signature}

# The plays, and what each is made of
project plays
  # Every play is written in words
  module words
    source src/words
    universe jvm
    universe sjsir

  module verse
    include words  # verse is made of words
    universe jvm
    universe sjsir

  module scene
    # A scene is spoken in verse
    include verse
    include words   # which verse has already

    require words
    universe jvm
    universe sjsir

  # An act is last
  module act
    require scene
    include words
    universe jvm
    universe sjsir
      # as it is played
      include verse
      include scene
"""

  private def reduced: Text =
    t"""tel 1.0 ${Schemas.signature}

# The plays, and what each is made of
project plays
  # Every play is written in words
  module words
    source src/words
    universe jvm
    universe sjsir

  module verse
    include words  # verse is made of words
    universe jvm
    universe sjsir

  module scene
    # A scene is spoken in verse
    include verse

    universe jvm
    universe sjsir

  # An act is last
  module act
    require scene
    include words
    universe jvm
    universe sjsir
      # as it is played
      include scene
"""

  private def document(name: Text): Tel =
    Resources.text(t"specimens/$name").or(abort(SchemaError(SchemaError.Reason.Absent(name))))
    . read[Tel]

  private val milestone: Text = List(
    t"tel 1.0",
    t"",
    t"command image",
    t"  build lira/lira",
    t"",
    t"toolchain tools",
    t"  tool scalac",
    t"    version 3.9",
    t"    set encoding UTF-8",
    t"  tool javac",
    t"",
    t"project lira",
    t"  use tools",
    t"",
    t"  module lira",
    t"    source src/core/*.scala",
    t"").join(t"\n")

  private val feedback: Text = List(
    t"tel 1.0",
    t"",
    t"command jar",
    t"  build lira/lira",
    t"  extract lira/lira jar dist/lira.jar",
    t"",
    t"project lira",
    t"  module lira",
    t"    source src/core/*.scala",
    t"    source dist/*.jar",
    t"").join(t"\n")

  // A build which uses what the lint looks at, and in which it finds nothing: three universes,
  // a distributed compiler, a toolchain which extends another, a constituent the build builds, a
  // generator, artifacts, an option, and commands which build, select and run.
  // A crate of the build's own, with a crate from beyond it which another name is known by.
  private val rusty: Text = List(
    t"tel 1.0",
    t"",
    t"toolchain rust",
    t"  tool rustc rust-lang.org/rust nightly-2026-11-22",
    t"    set edition 2024",
    t"    set opt-level z",
    t"    set lto",
    t"",
    t"project plays",
    t"  use rust",
    t"",
    t"  module prompter",
    t"    source src/prompter/*.rs",
    t"    include cue-sheet",
    t"    universe native/windows",
    t"      include call-boy",
    t"    artifact prompter exe/linux/arm64",
    t"    artifact prompter.exe exe/windows/amd64/gnu",
    t"",
    t"  module cue-sheet",
    t"    include https://static.crates.io/crates/cue-sheet/cue-sheet-1.0.0.crate",
    t"    tool rustc",
    t"      set edition 2021",
    t"      set crate-name cues",
    t"      set alias sheet",
    t"      set feature std",
    t"      set cfg has_total_cmp",
    t"      set link-search lib",
    t"",
    t"  module call-boy",
    t"    source src/call-boy/lib.rs",
    t"",
    t"  module hamlet",
    t"    source src/hamlet/*.scala" ).join(t"\n")

  private val broad: Text = List(
    t"tel 1.0",
    t"",
    t"command link",
    t"  build example/app",
    t"    artifact fast.js",
    t"    set speed quick",
    t"",
    t"command test",
    t"  argument --only *",
    t"  run example/test $$only",
    t"",
    t"toolchain tools",
    t"  tool scalac example.com/compiler 1.7",
    t"    version 3.11",
    t"    set explicit-nulls",
    t"    set experimental",
    t"    set max-inlines 32",
    t"    set language experimental.modularity",
    t"    edge sjsir",
    t"      component scala-js 1.22",
    t"",
    t"  tool entities example.com/entities",
    t"  tool docker",
    t"",
    t"toolchain strict",
    t"  extend tools",
    t"  tool scalac",
    t"    unset experimental",
    t"    edge jvm",
    t"      component style",
    t"        module example/plugin",
    t"",
    t"project example",
    t"  use strict",
    t"  host openjdk.org/jdk 25",
    t"",
    t"  module core",
    t"    source src/core/*.scala",
    t"    generate entities",
    t"    presume command git",
    t"    universe jvm",
    t"    universe sjsir nir",
    t"",
    t"  module app",
    t"    source src/app/*.scala",
    t"    include core",
    t"    artifact fast.js js-app",
    t"      set main-class example.Main",
    t"    artifact linux/amd64/app exe/linux/amd64",
    t"    option speed",
    t"      case quick",
    t"      case thorough",
    t"        tool scalac",
    t"          unset explicit-nulls",
    t"",
    t"  module plugin",
    t"    source src/plugin/*.scala",
    t"    use tools",
    t"",
    t"  module image",
    t"    assemble app",
    t"      path app.js",
    t"    artifact image.tar wasi-oci",
    t"",
    t"  module test",
    t"    source src/test/*.scala",
    t"    include core",
    t"    tool scalac",
    t"      set cc-new",
    t"").join(t"\n")

  // `broad` with one passage replaced, which must be there to replace.
  private def changed(passage: Text, replacement: Text): Text =
    if !broad.contains(passage) then abort(SchemaError(SchemaError.Reason.Absent(passage)))
    broad.sub(passage, replacement)

  // What the lint finds in a build file, as each finding's code and place.
  private def found(source: Text): List[(Text, Text)] =
    Buildfile.examine(source, t"build.tel").findings.map: finding =>
      (finding.code.let(_.text).or(t""), finding.location.let(_.text).or(t""))

  private def tones(source: Text): List[pyrocosm.Tone] =
    Buildfile.examine(source, t"build.tel").findings.map(_.tone)

  // Toolchains which extend one another, and are used together: two which take a flag away
  // from, and add one to, the toolchain both extend, and two which give one setting
  // different values.
  private val flat: Text = List(
    t"tel 1.0",
    t"",
    t"toolchain base",
    t"  tool scalac",
    t"    set experimental",
    t"    set explicit-nulls",
    t"    set max-inlines 32",
    t"",
    t"toolchain lax",
    t"  extend base",
    t"  tool scalac",
    t"    unset explicit-nulls",
    t"",
    t"toolchain checked",
    t"  extend base",
    t"  tool scalac",
    t"    set cc-new",
    t"    set language experimental.captureChecking",
    t"",
    t"toolchain deep",
    t"  extend base",
    t"  tool scalac",
    t"    set max-inlines 64",
    t"",
    t"toolchain shallow",
    t"  extend base",
    t"  tool scalac",
    t"    set max-inlines 16",
    t"",
    t"project plays",
    t"  use lax checked",
    t"",
    t"  module hamlet",
    t"    source src/hamlet/*.scala",
    t"",
    t"  module macbeth",
    t"    use deep checked",
    t"    source src/macbeth/*.scala",
    t"").join(t"\n")

  // `flat` with one passage replaced, which must be there to replace.
  private def flattened(passage: Text, replacement: Text): Text =
    if !flat.contains(passage) then abort(SchemaError(SchemaError.Reason.Absent(passage)))
    flat.sub(passage, replacement)

  // Modules which are for different universes: one which names none, one which names two and
  // has more for the JVM, and one which is for the JVM alone.
  private val platforms: Text = List(
    t"tel 1.0",
    t"",
    t"project plays",
    t"  module hamlet",
    t"    source src/hamlet/*.scala",
    t"",
    t"  module macbeth",
    t"    source src/macbeth/*.scala",
    t"    include hamlet",
    t"    universe jvm",
    t"      source src/macbeth-jvm/*.scala",
    t"      include othello",
    t"    universe sjsir",
    t"",
    t"  module othello",
    t"    source src/othello/*.scala",
    t"    universe jvm",
    t"").join(t"\n")

  // A toolchain reference may not be capitalized.
  private val misapplied: Text = List(
    t"tel 1.0",
    t"",
    t"project lira",
    t"  use Tools",
    t"",
    t"  module lira",
    t"    source src/core/*.scala",
    t"").join(t"\n")

  def run(): Unit =
    Leftovers.begin()

    suite(m"Shipped schemas"):
      val names: List[Text] =
        List(t"build", t"tool", t"guarantees", t"local", t"lock", t"registry", t"template")

      names.each: name =>
        test(m"$name.schema.tel reconstructs and passes the validity battery"):
          Schemas.load(t"$name.schema.tel")

        . assert(_ => true)

    suite(m"Specimens against their schemas"):
      test(m"build.tel validates against build.schema.tel"):
        Buildfile.invalidities(document(t"build.tel"), Schemas.build)

      . assert(_.nil)

      test(m"local.tel validates against local.schema.tel"):
        Buildfile.invalidities(document(t"local.tel"), Schemas.load(t"local.schema.tel"))

      . assert(_.nil)

      test(m"scalac.tool.tel validates against tool.schema.tel"):
        Buildfile.invalidities(document(t"scalac.tool.tel"), Schemas.load(t"tool.schema.tel"))

      . assert(_.nil)

    suite(m"The build schema's lineage"):
      test(m"the specimen build file names the schema fury reads"):
        specimen(t"build.tel").cut(t"\n").head

      . assert(_ == t"tel 1.0 ${Schemas.signature}")

      test(m"at least one schema has been published"):
        Schemas.published.count(_ => true)

      . assert(_ >= 1)

      test(m"the schema fury reads can read what was written against each published one"):
        Schemas.lineage.map: document =>
          val published = Tels.Validation.validate(document.as[Tels])
          Tels.Subtyping.check(published, Schemas.build).let(_.communicate.text).or(t"")

        . filter(_ != t"")

      . assert(_ == Nil)

      test(m"the model has the schema's fields, in its order"):
        differences(Tels.tels[Model.Build](t"build"), Schemas.build)

      . assert(_ == Nil)

    suite(m"Reading a build file"):
      test(m"the specimen is read, with no problems"):
        val (build, problems) = Buildfile.parse(specimen(t"build.tel"), t"build.tel")
        (build.let(_.project.map(_.id).join(t" ")), codes(problems))

      . assert(_ == (t"example", t""))

      test(m"a file whose first line names no schema is read as the schema fury reads"):
        val (build, problems) = Buildfile.parse(milestone, t"build.tel")
        (build.let(_.toolchain.map(_.name).join(t" ")), codes(problems))

      . assert(_ == (t"tools", t""))

      test(m"a file which is not TEL has one problem, where the parser found it"):
        val source = t"tel 1.0\n\nproject lira\n   module lira\n"
        val (build, problems) = Buildfile.parse(source, t"build.tel")
        (build.present, places(problems))

      . assert(_ == (false, t"build.tel:4:1"))

      test(m"every violation of the schema is a problem, at its place"):
        val source = t"tel 1.0\n\nproject lira\n  use Tools\n\n  module lira\n    sauce src\n"
        val (build, problems) = Buildfile.parse(source, t"build.tel")
        (build.present, places(problems), codes(problems))

      . assert:
          _ == ( false,
                 t"build.tel:4:7 build.tel:7:11",
                 t"↯/s.118.1/t.3.10/f.33.13.8 ↯/s.118.1/t.3.6" )

      test(m"a file written against a schema fury does not ship is refused"):
        val source = t"tel 1.0 ώẅẃЊμḁẍDβĮδ3ΎƏƒŀӁῡϏTӛ8ӛẍḠvęЖί1ȑuΪ\n\nproject lira\n"
        val (build, problems) = Buildfile.parse(source, t"build.tel")
        (build.present, places(problems), codes(problems))

      . assert(_ == (false, t"build.tel:1", t"↯/f.33.14.2"))

      test(m"a file written against a schema which extends fury's is read without the extension"):
        val body = t"project lira\n  licence MIT\n  module core\n"
        val source = t"tel 1.0 ${Schemas.signature(richer)}\n\n$body"
        val (build, problems) = Buildfile.parse(source, t"build.tel", Schemas.build, List(richer))
        (build.let(_.project.bind(_.module).map(_.name).join(t" ")), codes(problems))

      . assert(_ == (t"core", t""))

      test(m"what such a file says is still held to the schema it names"):
        val source = t"tel 1.0 ${Schemas.signature(richer)}\n\nproject lira\n  license MIT\n"
        Buildfile.parse(source, t"build.tel", Schemas.build, List(richer))(1).count(_ => true)

      . assert(_ == 1)

      test(m"a file written against a schema fury cannot read is refused, with the reason"):
        val looser = revised(t"  field origin String\n", t"  field origin String optional\n")
        val source = t"tel 1.0 ${Schemas.signature(looser)}\n\nproject lira\n"
        val (build, problems) = Buildfile.parse(source, t"build.tel", Schemas.build, List(looser))
        (build.present, codes(problems), problems.map(message).join)

      . assert:
          _ == ( false,
                 t"↯/f.33.14.3",
                 t"the build file is not usable: it is written against a schema this fury " +
                   t"cannot read: repository does not require the member origin" )

    suite(m"The model"):
      test(m"the specimen build file decodes to its ten modules"):
        decoded(document(t"build.tel")).project.map(_.module.count(_ => true))

      . assert(_ == List(10))

      test(m"a module's own tool block is a delta, with what it adds and what it takes away"):
        val build = decoded(document(t"build.tel"))
        val module = build.project.bind(_.module).seek(_.name == t"fork-test")

        module.lay(List[Model.Tool]())(_.tool).map: tool =>
          (tool.name, tool.unset.map(_.key), tool.set.map(_.key))

      . assert(_ == List((t"scalac", List(t"experimental"), List(t"encoding"))))

      test(m"a requirement is selected as an inclusion is, or is not selected"):
        val build = decoded(document(t"build.tel"))
        val core = build.project.bind(_.module).seek(_.name == t"core")

        core.lay(List[Model.Dependency]())(_.require).map: require =>
          (require.module, require.selector.or(t"none"))

      . assert:
          _ == List
                 ( (t"soundness.dev/compiler-api", t"3.9") )

      test(m"a host has each thing of it which the code uses"):
        decoded(document(t"build.tel")).project.bind(_.host).map: host =>
          (host.name, host.release.or(t""), host.interface.map(_.name))

      . assert(_ == List((t"openjdk.org/jdk", t"19", List(t"java.rmi"))))

      test(m"a dependency a module has anyway is found, and no other"):
        val (build, problems) = Buildfile.parse(plays, t"build.tel")

        build.lay(List[Text]()): build =>
          Reduction.excesses(build).map: excess =>
            val universe: Text = excess.universe.lay(t"")(_ => t" (universe)")
            t"${excess.owner.module}: ${excess.keyword} ${excess.reference}$universe"

      . assert:
          _ == List
                 ( t"scene: include words", t"scene: require words",
                   t"act: include verse (universe)" )

      test(m"a reduced build file keeps its comments, blank lines and remarks"):
        val (build, problems) = Buildfile.parse(plays, t"build.tel")

        build.let { build => Reduction.rewritten(plays, Reduction.excesses(build)) }.or(t"")

      . assert(_ == reduced)

      test(m"a reduced build compiles each module against what it did, and has no more to lose"):
        val before = Buildfile.parse(plays, t"build.tel")(0)
        val after = Buildfile.parse(reduced, t"build.tel")(0)

        before.lay(false): before =>
          after.lay(false): after =>
            Reduction.equivalent(before, after) && Reduction.excesses(after).nil

      . assert(_ == true)

      test(m"a build which has lost a dependency it needed is not equivalent"):
        val before = Buildfile.parse(plays, t"build.tel")(0)
        val after = Buildfile.parse(plays.sub(t"    require scene\n", t""), t"build.tel")(0)

        before.lay(true): before =>
          after.lay(true) { after => Reduction.equivalent(before, after) }

      . assert(_ == false)

      test(m"a constituent built by the build names its module, and has its own settings"):
        val build = decoded(document(t"build.tel"))

        build.toolchain.filter(_.name == t"forked").bind(_.tool).bind(_.edge).bind(_.component).map:
          component => (component.name, component.module.or(t""), component.set.map(_.value))

      . assert(_ == List((t"style", t"example/style", List(t"100"))))

      test(m"an artifact's path and its type are read positionally"):
        val build = decoded(document(t"build.tel"))
        val app = build.project.bind(_.module).seek(_.name == t"app")

        app.lay(List[(Text, Text)]()): module =>
          module.artifact.map: artifact =>
            (artifact.path, artifact.`type`)

      . assert:
          _ == List[(Text, Text)](
            (t"linux/amd64/example", t"exe/linux/amd64"),
            (t"linux/arm64/example", t"exe/linux/arm64"),
            (t"windows/amd64/example.exe", t"exe/windows/amd64"),
            (t"darwin/arm64/example", t"exe/darwin/arm64"))

      test(m"a declared argument is read with its default"):
        val build = decoded(document(t"build.tel"))
        val command = build.command.seek(_.name == t"test")
        command.lay(List[(Text, Optional[Text])]())(_.argument.map(declared))

      . assert(_ == List[(Text, Optional[Text])]((t"--only", t"*")))

    suite(m"Scheduling"):
      def task(name: Text, bytes: Long, chain: Double): Scheduling.Task =
        Scheduling.Task(name, 1, bytes, 0, chain)

      val ready: List[Scheduling.Task] =
        List(task(t"plays/hamlet", 300L, 5.0), task(t"plays/lear", 900L, 2.0), task(t"plays/macbeth", 100L, 9.0))

      test(m"a schedule is read from the words which name it, and says them again"):
        List
          ( List(t"fixed", t"3"), List(t"fixed", t"6", t"critical"), List(t"unbounded", t"largest"),
            List(t"learned"), List(t"fixed", t"0"), List(t"fixed", t"three"), List(t"learned", t"critical") )
        . map(Scheduling.parse(_).let(_.name).or(t"refused"))

      . assert:
          _ == List
                ( t"fixed 3", t"fixed 6 critical", t"unbounded largest", t"learned", t"refused",
                  t"refused", t"refused" )

      test(m"a fixed schedule starts a step while it has room, here or on a link"):
        val policy = Scheduling.Policy.Fixed(2, Scheduling.Order.Planned)
        def chosen(local: Int, spare: Int): Text =
          Scheduling.decide(policy, ready, Scheduling.State(local, spare, local)).let(_.step).or(t"none")

        (chosen(0, 0), chosen(1, 0), chosen(2, 0), chosen(2, 1))

      . assert(_ == (t"plays/hamlet", t"plays/hamlet", t"none", t"plays/hamlet"))

      test(m"each order takes the step it is named for"):
        def chosen(order: Scheduling.Order): Text =
          Scheduling.decide(Scheduling.Policy.Fixed(4, order), ready, Scheduling.State(0, 0, 0))
          . let(_.step).or(t"none")

        (chosen(Scheduling.Order.Planned), chosen(Scheduling.Order.Critical), chosen(Scheduling.Order.Largest))

      . assert(_ == (t"plays/hamlet", t"plays/macbeth", t"plays/lear"))

      test(m"a machine nothing is known of is assumed to do less for each step it adds"):
        val model = Scheduling.Model(8)
        val gains: List[Boolean] = List(1, 2, 3, 4, 5, 6, 7).map: count =>
          model.throughput(count + 1.0) > model.throughput(count.toDouble)

        (gains.exists(!_), model.rate(1) <= 1.0, model.rate(8) < model.rate(2))

      . assert(_ == (false, true, true))

      test(m"what is learned of a step is how long it takes alone"):
        val model = Scheduling.Model(8)
        val before = model.known(t"jvm plays/hamlet")
        model.learn(List(Scheduling.Observation(t"jvm plays/hamlet", 4000L, List((1, 10.0)))))
        val rate = model.rate(1)
        (before, model.known(t"jvm plays/hamlet"), ((model.work(t"jvm plays/hamlet", 4000L)/rate)*10).toInt)

      . assert(_ == (false, true, 100))

      test(m"a step which takes longer among others teaches the rate for that many"):
        val model = Scheduling.Model(8)
        val alone = List(Scheduling.Observation(t"jvm plays/hamlet", 4000L, List((1, 20.0))),
                         Scheduling.Observation(t"jvm plays/lear", 4000L, List((1, 20.0))))
        model.learn(alone)
        val before = model.rate(4)

        // Each now takes four times as long with four being compiled, far worse than assumed,
        // while a third step, compiled alone, takes as long as it did.
        val among = List(Scheduling.Observation(t"jvm plays/hamlet", 4000L, List((4, 80.0))),
                         Scheduling.Observation(t"jvm plays/lear", 4000L, List((1, 20.0))))

        model.learn(among)
        model.learn(among)
        model.learn(among)
        (model.rate(4) < before, model.rate(4) < 0.45)

      . assert(_ == (true, true))

      test(m"the learned schedule starts the step most waits on, and stops adding when it gains nothing"):
        val model = Scheduling.Model(8)

        // A machine which has been seen to do no more with three steps than with two.
        model.read(t"rate\t1\t1.0\t100\nrate\t2\t0.8\t100\nrate\t3\t0.5\t100\nrate\t4\t0.3\t100\n")

        def chosen(active: Int, pressure: Double = 0.0): Text =
          Scheduling.decide(model, ready, Scheduling.State(active, 0, active, active, 0.0, pressure))
          . let(_.step).or(t"none")

        (chosen(0), chosen(1), chosen(2), chosen(3), chosen(1, 0.9), chosen(0, 0.9))

      . assert(_ == (t"plays/macbeth", t"plays/macbeth", t"none", t"none", t"none", t"plays/macbeth"))

      test(m"another program's load counts against the steps which may be compiled"):
        val model = Scheduling.Model(8)
        model.read(t"rate\t1\t1.0\t100\nrate\t2\t0.8\t100\nrate\t3\t0.5\t100\nrate\t4\t0.3\t100\n")

        def chosen(outside: Double): Text =
          Scheduling.decide(model, ready, Scheduling.State(1, 0, 1, 1, outside, 0.0)).let(_.step).or(t"none")

        (chosen(0.0), chosen(3.0))

      . assert(_ == (t"plays/macbeth", t"none"))

      test(m"a rate which was not learned is taken from those beside it which were"):
        val model = Scheduling.Model(8)
        model.read(t"rate\t2\t0.8\t100\nrate\t4\t0.4\t100\n")
        val between = model.rate(3)
        val beyond = model.rate(6)
        (((between*100).toInt - 60).abs <= 1, beyond < 0.4, beyond > 0.0)

      . assert(_ == (true, true, true))

      test(m"what other programs usually do beside a build is not counted against it"):
        val model = Scheduling.Model(8)
        val unknown = model.beyond(4, 3.0)
        model.accustom(4, 2.0)
        (unknown, model.beyond(4, 2.0), model.beyond(4, 5.0))

      . assert(_ == (0.0, 0.0, 3.0))

      test(m"a dip in what was learned does not hold a build below its best"):
        val model = Scheduling.Model(8)
        model.read(t"rate\t1\t1.0\t900\nrate\t2\t1.2\t900\nrate\t3\t0.8\t900\nrate\t4\t0.7\t900\nrate\t5\t0.7\t900\nrate\t6\t0.5\t900\nrate\t7\t0.4\t900\nrate\t8\t0.3\t900")
        val states = List(2, 4, 5).map: active =>
          Scheduling.roomy(model, Scheduling.State(active, 0, active, active, 0.0, 0.0))

        (Scheduling.best(model), states)

      . assert(_ == (5, List(true, true, false)))

      def play(name: Text, needs: List[Text]): Scheduling.Pending =
        Scheduling.Pending(name, 10.0, 10.0, needs, false)

      val chain = List(play(t"hamlet", Nil), play(t"lear", List(t"hamlet")), play(t"macbeth", List(t"lear")))
      val broad = List.range(0, 40).map { index => play(t"sonnet$index", Nil) }

      test(m"a forecast of a chain is the sum of its steps, however many may be compiled"):
        val model = Scheduling.Model(8)
        val alone = Scheduling.forecast(model, chain, 1, 0.0)
        val four = Scheduling.forecast(model, chain, 4, 0.0)
        (java.lang.Math.round(alone*model.rate(1)), alone == four)

      . assert(_ == (30L, true))

      test(m"a forecast of a broad build is shorter with more steps at once"):
        val model = Scheduling.Model(8)
        val alone = Scheduling.forecast(model, broad, 1, 0.0)
        val three = Scheduling.forecast(model, broad, 3, 0.0)
        (java.lang.Math.round(alone*model.rate(1)), three < alone/1.5)

      . assert(_ == (400L, true))

      test(m"steps beside a chain are compiled no more at once than ends the build soonest"):
        val model = Scheduling.Model(8)
        val long = Scheduling.Pending(t"hamlet", 100.0, 100.0, Nil, false)
        val beside = List.range(0, 4).map { index => Scheduling.Pending(t"sonnet$index", 5.0, 5.0, Nil, false) }
        (Scheduling.aim(model, chain, 0.0), Scheduling.aim(model, long :: beside, 0.0) <= 2, Scheduling.aim(model, broad, 0.0) > 2)

      . assert(_ == (1, true, true))

      test(m"a build is given no more steps than it is forecast to gain by"):
        val model = Scheduling.Model(8)
        model.read(t"seen\t2\t900\nseen\t3\t900")
        val narrow = Scheduling.State(1, 0, 1, 1, 0.0, 0.0, 1)
        val wide = Scheduling.State(2, 0, 2, 2, 0.0, 0.0, 5)
        (Scheduling.roomy(model, narrow), Scheduling.roomy(model, wide))

      . assert(_ == (false, true))

      test(m"a build which began after another starts nothing while that one has a step waiting"):
        val hamlet = task(t"hamlet", 4000L, 10.0)
        val behind = Scheduling.State(0, 0, 0, 1, 0.0, 0.0, 0, 2)
        val alone = Scheduling.State(0, 0, 0, 1, 0.0, 0.0, 0, 0)
        val fixed = Scheduling.Policy.Fixed(4, Scheduling.Order.Planned)
        (Scheduling.decide(fixed, List(hamlet), behind).absent, Scheduling.decide(fixed, List(hamlet), alone).present)

      . assert(_ == (true, true))

      test(m"the builds before one are those which began first, and only what they have waiting"):
        val first = Halting.open(t"hamlet", t"/elsinore")
        val second = Halting.open(t"lear", t"/dover")
        val third = Halting.open(t"macbeth", t"/dunsinane")
        first.wanting() = 3
        second.wanting() = 2
        second.compiling() = 4
        third.compiling() = 1
        val before = (Halting.elder(first), Halting.elder(second), Halting.elder(third))
        val later = (Halting.younger(first), Halting.younger(second), Halting.younger(third))
        first.close()
        val after = Halting.elder(third)
        second.close()
        third.close()
        (before, later, after)

      . assert(_ == ((0, 3, 5), (5, 1, 0), 2))

      test(m"builds under way each have a name of their own, and one never opened has none"):
        val builds = List.range(0, 30).map { index => Halting.open(t"sonnet $index", t"/stratford") }
        val names = builds.map(_.name)
        val distinct = names.to[Set].size
        val animals = names.map { name => name.cut(t"-").stdlib.last }.to[Set].size
        val found = Halting.named(builds.head.or(Halting.Halt()).name).let(_.label)
        builds.each(_.close())
        (distinct, animals, found, Halting.Halt(t"lear", t"/dover").name)

      . assert(_ == (30, 30, t"sonnet 0", t""))

      // Whether Fury holds a name, of those Pyrocosm has issued.
      def holds(name: Text): Boolean =
        pyrocosm.Names.shared.held.exists { entry => entry.name == name && entry.tool == t"fury" }

      test(m"a build's name is Pyrocosm's to issue, and is given back when the build is over"):
        val build = Halting.open(t"hamlet", t"/elsinore")
        val during = holds(build.name)
        build.close()
        (during, holds(build.name))

      . assert(_ == (true, false))

      test(m"a build which is over keeps its name while it is listed, and then gives it back"):
        val build = Halting.open(t"hamlet", t"/elsinore")
        def watch(name: Text) = Builds.open(t"hamlet", t"/elsinore", Dag[Text](), Map(), name)
        watch(build.name).close(t"built")
        build.close()
        val listed = holds(build.name)
        List.range(0, 50).each { index => watch(t"").close(t"built") }
        (listed, holds(build.name))

      . assert(_ == (true, false))

      test(m"one build is paused and resumed, or all of them, and resuming one leaves the rest"):
        val first = Halting.open(t"hamlet", t"/elsinore")
        val second = Halting.open(t"lear", t"/dover")
        Halting.pause(first.name)
        val one = (first.held, second.held, Halting.pause(t"unicorn").absent)
        val any = Halting.resume()
        Scheduling.paused() = true
        val all = (first.held, second.held)
        Halting.resume(second.name)
        val rest = (first.held, second.held, Scheduling.paused())
        val again = Halting.resume()
        val none = (first.held, second.held, Halting.resume())
        first.close()
        second.close()
        (one, any, all, rest, again, none)

      . assert(_ == ((true, false, true), true, (true, true), (true, false, false), true, (false, false, false)))

      test(m"a build which is boosted comes before every other, the last boosted first"):
        val first = Halting.open(t"hamlet", t"/elsinore")
        val second = Halting.open(t"lear", t"/dover")
        val third = Halting.open(t"macbeth", t"/dunsinane")
        first.wanting() = 1
        second.wanting() = 1
        third.wanting() = 1
        val before = (Halting.elder(first), Halting.elder(third))
        Halting.boost(third.name)
        val boosted = (Halting.elder(first), Halting.elder(third), third.boosted)
        Halting.boost(second.name)
        val order = Halting.ranked.map(_.label).filter { label => List(t"hamlet", t"lear", t"macbeth").has(label) }
        val nobody = Halting.boost(t"unicorn").absent
        first.close()
        second.close()
        third.close()
        (before, boosted, order, nobody)

      . assert(_ == ((0, 2), (1, 0, true), List(t"lear", t"macbeth", t"hamlet"), true))

      test(m"a fixed number of steps is for every build of the daemon together"):
        val hamlet = task(t"hamlet", 4000L, 10.0)
        val fixed = Scheduling.Policy.Fixed(4, Scheduling.Order.Planned)
        val others = Scheduling.State(1, 0, 1, 4, 0.0, 0.0)
        val room = Scheduling.State(1, 0, 1, 3, 0.0, 0.0)
        (Scheduling.decide(fixed, List(hamlet), others).absent, Scheduling.decide(fixed, List(hamlet), room).present)

      . assert(_ == (true, true))

      test(m"what every build under way has left is forecast together"):
        val first = Halting.open(t"hamlet", t"/elsinore")
        val second = Halting.open(t"lear", t"/dover")
        first.pending() = List(Scheduling.Pending(t"a:hamlet", 10.0, 10.0, Nil, false))
        second.pending() = List(Scheduling.Pending(t"b:lear", 10.0, 10.0, Nil, false))
        val both = Halting.pending.count { pending => pending.step == t"a:hamlet" || pending.step == t"b:lear" }
        second.close()
        val one = Halting.pending.count { pending => pending.step == t"a:hamlet" || pending.step == t"b:lear" }
        first.close()
        (both, one)

      . assert(_ == (2, 1))

      test(m"a step's link is never absent while it is put elsewhere, and is left where it says the same"):
        val directory = java.nio.file.Files.createTempDirectory("fury-point").nn
        val one = java.nio.file.Files.createDirectory(directory.resolve("hamlet")).nn
        val other = java.nio.file.Files.createDirectory(directory.resolve("lear")).nn
        val link = directory.resolve("classes").nn
        Caching.point(link.toString.tt, one.toString.tt)
        val missing = Atomic(0)
        val going = Atomic(true)

        val watcher: Runnable = () =>
          while going() do
            if !java.nio.file.Files.exists(link, java.nio.file.LinkOption.NOFOLLOW_LINKS) then missing.since(_ + 1)

        val thread = Thread(watcher, "fury-test-watcher")
        thread.start()

        try
          List.range(0, 2000).each: index =>
            Caching.point(link.toString.tt, (if index%2 == 0 then other else one).toString.tt)

        finally
          going() = false
          thread.join()

        // A link which says the same already is not touched.
        val before = java.nio.file.Files.getLastModifiedTime(link, java.nio.file.LinkOption.NOFOLLOW_LINKS)
        Caching.point(link.toString.tt, one.toString.tt)
        val untouched = java.nio.file.Files.getLastModifiedTime(link, java.nio.file.LinkOption.NOFOLLOW_LINKS) == before
        val left = if untouched then java.nio.file.Files.list(directory).nn.count else -1L
        (missing(), java.nio.file.Files.readSymbolicLink(link) == one, left)

      . assert(_ == (0, true, 3L))

      test(m"a model is read as it was written"):
        val model = Scheduling.Model(8)
        model.learn(List(Scheduling.Observation(t"jvm plays/hamlet", 4000L, List((1, 10.0), (2, 4.0)))))
        val other = Scheduling.Model(8)
        other.read(model.written)
        (other.known(t"jvm plays/hamlet"), other.work(t"jvm plays/hamlet", 1L) == model.work(t"jvm plays/hamlet", 1L))

      . assert(_ == (true, true))

    suite(m"The lint"):
      test(m"a small build validates and lints clean"):
        val tel = milestone.read[Tel]
        val violations = Buildfile.invalidities(tel, Schemas.build)
        (violations.nil, Lint(decoded(tel)).map(_.message))

      . assert(_ == (true, Nil))

      test(m"a build of many universes, toolchains and artifacts lints clean"):
        found(broad)

      . assert(_ == Nil)

      test(m"the specimen build file invents a flag and two settings, and nothing else is found"):
        found(specimen(t"build.tel")).map(_(0))

      . assert(_ == List(t"↯/f.35.6.6", t"↯/f.35.6.4", t"↯/f.35.6.6"))

      test(m"a finding is a diagnostic at its line, from the keyword to the end of its atoms"):
        val source = changed(t"      set cc-new", t"      set cc-newer")
        val examined = Buildfile.examine(source, t"build.tel")

        examined.findings.map: finding =>
          val notes = finding.excerpt.bind:
            case code: pyrocosm.Block.Code => code.notes.map { note => (note.start, note.end) }
            case _                         => Nil

          (finding.tone, finding.location.let(_.text).or(t""), message(finding), notes)

      . assert:
          _ == List:
            ( pyrocosm.Tone.Failure,
              t"build.tel:69:7",
              t"project example: module test: tool scalac: set cc-newer: scalac has no such flag",
              List((6, 18)) )

      test(m"a flag, a setting or an edge which a built-in tool does not have is an error"):
        val flag = found(changed(t"      set cc-new", t"      set hasty"))
        val setting = found(changed(t"    set max-inlines 32", t"    set inlines 32"))
        val edge = found(changed(t"    edge sjsir", t"    edge llvm"))
        (flag, setting, edge)

      . assert:
          _ == ( List((t"↯/f.35.6.4", t"build.tel:69:7")),
                 List((t"↯/f.35.6.6", t"build.tel:17:5")),
                 List((t"↯/f.35.6.8", t"build.tel:19:5")) )

      test(m"a tool which is neither built in nor given by a module is an error"):
        found(changed(t"  tool entities example.com/entities", t"  tool entities"))

      . assert(_ == List((t"↯/f.35.6.1", t"build.tel:22:3")))

      test(m"an unset of a flag which is not set is a warning, and where none is extended too"):
        val unset = changed(t"    unset experimental", t"    unset cc-new")
        // Lines of one keyword are together, so the `unset` goes after the `set` lines.
        val settings = t"    set max-inlines 32\n    set language experimental.modularity"
        val flagged = t"    set experimental\n$settings"
        val root = changed(flagged, t"$settings\n    unset experimental")
        (tones(unset), found(unset), found(root).map(_(0)))

      . assert:
          _ == ( List(pyrocosm.Tone.Warning),
                 List((t"↯/f.35.6.10", t"build.tel:28:5")),
                 List(t"↯/f.35.6.9", t"↯/f.35.6.10") )

      test(m"a setting with no value, and a flag with one, are errors"):
        val bare = found(changed(t"    set max-inlines 32", t"    set max-inlines"))
        val valued = found(changed(t"      set cc-new", t"      set cc-new always"))
        (bare, valued)

      . assert:
          _ == ( List((t"↯/f.35.6.12", t"build.tel:17:5")),
                 List((t"↯/f.35.6.13", t"build.tel:69:7")) )

      test(m"a size which is not a number and a unit within bounds is an error"):
        def stack(size: Text): Text =
          changed(t"    set max-inlines 32", t"    set max-inlines 32\n    set stack $size")

        List(t"64M", t"1G", t"64K", t"lots", t"64", t"64m", t"1.5G", t"8K", t"8G").map: size =>
          found(stack(size)).map(_(0))

      . assert:
          _ == List[List[Text]]
                ( Nil, Nil, Nil, List(t"↯/f.35.6.14"), List(t"↯/f.35.6.14"), List(t"↯/f.35.6.14"),
                  List(t"↯/f.35.6.14"), List(t"↯/f.35.6.14"), List(t"↯/f.35.6.14") )

      test(m"a constituent built from a module the build does not have is an error"):
        found(changed(t"        module example/plugin", t"        module example/plugins"))

      . assert(_ == List((t"↯/f.35.6.11", t"build.tel:31:9")))

      test(m"a toolchain which is not declared cannot be used"):
        val project = found(changed(t"  use strict", t"  use lax"))
        val module = found(changed(t"    use tools", t"    use tool"))
        (project.map(_(0)), module)

      . assert:
          _ == ( List(t"↯/f.35.7.2", t"↯/f.35.8.18", t"↯/f.35.6.10"),
                 List((t"↯/f.35.8.14", t"build.tel:58:5")) )

      test(m"toolchains which change different things of one they extend lint clean"):
        found(flat)

      . assert(_ == Nil)

      test(m"a toolchain which extends one which is not declared, or itself, is an error"):
        val absent = found(flattened(t"toolchain lax\n  extend base", t"toolchain lax\n  extend bass"))
        val circle = flattened(t"toolchain base\n", t"toolchain base\n  extend lax\n")
        (absent.filter(_(0) == t"↯/f.35.5.2"), found(circle).filter(_(0) == t"↯/f.35.5.3"))

      . assert:
          _ == ( List((t"↯/f.35.5.2", t"build.tel:10:3")),
                 List((t"↯/f.35.5.3", t"build.tel:4:3"), (t"↯/f.35.5.3", t"build.tel:11:3")) )

      test(m"toolchains which differ may be extended together only by one which decides"):
        val both = t"toolchain both\n  extend deep shallow\n"
        val undecided = flattened(t"project plays", t"${both}\nproject plays")
        val decided = t"$both  tool scalac\n    set max-inlines 48\n"
        (found(undecided), found(flattened(t"project plays", t"$decided\nproject plays")))

      . assert(_ == (List((t"↯/f.35.5.4", t"build.tel:31:3")), Nil))

      test(m"toolchains which differ may be used together only by a module which decides"):
        val project = found(flattened(t"  use lax checked", t"  use deep shallow"))
        val module = found(flattened(t"    use deep checked", t"    use deep shallow"))
        val own = t"    use deep shallow\n    source src/macbeth/*.scala"
        val decided = found(flattened(t"    use deep checked\n    source src/macbeth/*.scala",
            t"$own\n    tool scalac\n      set max-inlines 48"))
        (project, module, decided)

      . assert:
          _ == ( List((t"↯/f.35.7.3", t"build.tel:31:3")),
                 List((t"↯/f.35.8.23", t"build.tel:37:5")),
                 Nil )

      test(m"a conflict is said once, where it arises, and names both toolchains"):
        val both = t"toolchain both\n  extend deep shallow\n\nproject plays\n  use both checked"
        val source = flattened(t"project plays\n  use lax checked", both)
        Buildfile.examine(source, t"build.tel").findings.map(message(_))

      . assert:
          _ == List:
            t"toolchain both: tool scalac: setting max-inlines is 64 in deep and 16 in " +
              t"shallow, and nothing here says which it is to be"

      test(m"what a host provides is not required, and a host is written once, by a domain and a name"):
        val required = t"    include core\n    require java.base\n    tool scalac"
        val twice = t"  host openjdk.org/jdk 25\n  host openjdk.org/jdk 21\n"

        ( found(changed(t"    include core\n    tool scalac", required)).map(_(0)),
          found(changed(t"  host openjdk.org/jdk 25\n", twice)).map(_(0)),
          found(changed(t"  host openjdk.org/jdk 25\n", t"  host openjdk.org 25\n")).map(_(0)) )

      . assert:
          _ == (List(t"↯/f.35.8.24"), List(t"↯/f.35.8.29"), List(t"↯/f.35.8.30"))

      test(m"a file had by its address wants a hash, and only such a file has one"):
        val address = t"https://example.com/library/1.0/library-1.0.jar"
        val hash = t"95c63c1a55b22dd6453890a419cc1a640f790bbf7d8ae82db1e30aefefb08888"
        val bare = platforms.sub(t"    include hamlet\n", t"    include hamlet\n    include $address\n")
        val hashed = bare.sub(t"$address\n", t"$address\n      hash $hash\n")
        val misplaced = platforms.sub(t"    include hamlet\n", t"    include hamlet\n      hash $hash\n")
        val malformed = hashed.sub(hash, t"95c63c1a")
        val refused: Text = codes(Buildfile.parse(malformed, t"build.tel")(1))
        (found(bare), tones(bare), found(hashed), found(misplaced), refused.contains(t"f.33.13.14"))

      . assert:
          _ == ( List((t"↯/f.35.8.27", t"build.tel:10:5")), List(pyrocosm.Tone.Warning), Nil,
                 List((t"↯/f.35.8.28", t"build.tel:9:5")), true )

      test(m"a hash is written beneath each address which has none"):
        val address = t"https://example.com/library/1.0/library-1.0.jar"
        val hash = t"95c63c1a55b22dd6453890a419cc1a640f790bbf7d8ae82db1e30aefefb08888"
        val source = platforms.sub(t"    include hamlet\n", t"    include $address\n    include hamlet\n")
        val named = Hashes.named(decoded(source.read[Tel]))

        ( named.map(_.address), named.map(_.hash.or(t"none")),
          Hashes.rewritten(source, named.map((_, hash))).or(t"") ==
            source.sub(t"$address\n", t"$address\n      hash $hash\n") )

      . assert(_ == (List(t"https://example.com/library/1.0/library-1.0.jar"), List(t"none"), true))

      test(m"a hash written beneath the last line of a module keeps the blank line after it"):
        val address = t"https://example.com/library/1.0/library-1.0.jar"
        val hash = t"95c63c1a55b22dd6453890a419cc1a640f790bbf7d8ae82db1e30aefefb08888"
        val last = t"    source src/hamlet/*.scala\n"
        val source = platforms.sub(last, t"$last    include $address\n")
        val named = Hashes.named(decoded(source.read[Tel]))

        ( source.contains(t"$address\n\n"),
          Hashes.rewritten(source, named.map((_, hash))).or(t"") ==
            source.sub(t"$address\n", t"$address\n      hash $hash\n") )

      . assert(_ == (true, true))

      test(m"a module may not need, in a universe, a module which is not for that universe"):
        val source = platforms.sub(t"    include hamlet\n", t"    include hamlet\n    include othello\n")
        (found(platforms), found(source))

      . assert(_ == (Nil, List((t"↯/f.35.8.25", t"build.tel:14:5"))))

      test(m"a universe, an application type or a presumption kind the registry lacks is an error"):
        val universe = found(changed(t"    universe sjsir nir", t"    universe sjsir llvm"))
        val family = found(changed(t"artifact fast.js js-app", t"artifact fast.js js-bundle"))
        val bare = found(changed(t"exe/linux/amd64", t"exe"))
        val platform = found(changed(t"exe/linux/amd64", t"exe/linux/x86"))
        val client = found(changed(t"exe/linux/amd64", t"xek/linux/riscv64"))
        val kind = found(changed(t"    presume command git", t"    presume mood good"))
        (universe, family, bare, platform, client, kind)

      . assert:
          _ == ( List((t"↯/f.35.8.1", t"build.tel:42:5")),
                 List((t"↯/f.35.8.16", t"build.tel:47:5")),
                 List((t"↯/f.35.8.16", t"build.tel:49:5")),
                 List((t"↯/f.35.8.16", t"build.tel:49:5")),
                 List((t"↯/f.35.8.16", t"build.tel:49:5")),
                 List((t"↯/f.35.8.19", t"build.tel:40:5")) )

      test(m"a generator must be a tool of a toolchain its module uses"):
        found(changed(t"    generate entities", t"    generate tables"))

      . assert(_ == List((t"↯/f.35.8.18", t"build.tel:39:5")))

      test(m"what a command builds, runs or selects must be declared"):
        val module = found(changed(t"  build example/app", t"  build example/apps"))
        val selected = t"  build example/app\n    artifact fast.js"
        val artifact = found(changed(selected, t"  build example/app\n    artifact quick.js"))
        val unselected = found(changed(selected, t"  build example/app"))
        val argument = found(changed(t"  run example/test $$only", t"  run example/test $$some"))
        val selection = found(changed(t"    set speed quick", t"    set speed slow"))
        (module, artifact, unselected, argument, selection)

      . assert:
          _ == ( List((t"↯/f.35.4.11", t"build.tel:4:3")),
                 List((t"↯/f.35.4.8", t"build.tel:5:5")),
                 List((t"↯/f.35.4.9", t"build.tel:4:3")),
                 List((t"↯/f.35.4.10", t"build.tel:10:3")),
                 List((t"↯/f.35.4.7", t"build.tel:6:5")) )

      test(m"a module, an artifact or a universe may be declared once"):
        val module = found(changed(t"  module image", t"  module app"))
        val artifact = found(changed(t"artifact linux/amd64/app", t"artifact fast.js"))
        val astray = found(changed(t"artifact linux/amd64/app", t"artifact ../app"))
        val universe = found(changed(t"    universe sjsir nir", t"    universe sjsir jvm"))
        val twice = found(changed(t"    universe sjsir nir", t"    universe nir nir"))
        (module.map(_(0)), artifact.map(_(0)), astray.map(_(0)), universe, twice)

      . assert:
          _ == ( List(t"↯/f.35.8.13"),
                 List(t"↯/f.35.8.17"),
                 List(t"↯/f.35.8.26"),
                 List((t"↯/f.35.8.20", t"build.tel:42:5")),
                 List((t"↯/f.35.8.20", t"build.tel:42:5")) )

      test(m"a module which assembles one the build does not have is an error"):
        found(changed(t"    assemble app", t"    assemble apps"))

      . assert(_ == List((t"↯/f.35.8.15", t"build.tel:61:5")))

      test(m"an extraction into a source glob is a feedback loop"):
        Lint(decoded(feedback.read[Tel])).filter(_.error).map(_.message)

      . assert:
          _ == List:
            t"command jar: extract to dist/lira.jar matches source dist/*.jar (a feedback loop)"

      test(m"a feedback loop's finding has its code"):
        Lint(decoded(feedback.read[Tel])).filter(_.error).map(_.code.text)

      . assert(_ == List(t"↯/f.35.9"))

    suite(m"The plan"):
      test(m"a module's steps are what it includes and what its toolchain is built from"):
        Plan(decoded(broad.read[Tel]), t"example/app") match
          case plan: Plan.Planned => plan.steps.linearized.map(_.reference)
          case fault: Plan.Fault  => List(fault.message)

      . assert(_ == List(t"example/plugin", t"example/core", t"example/app"))

      test(m"a plan for several modules has what they need between them, each once"):
        Plan.of(decoded(broad.read[Tel]), List(t"example/app", t"example/test")) match
          case plan: Plan.Planned => (plan.label, plan.steps.linearized.map(_.reference).to[Set])
          case fault: Plan.Fault  => (fault.message, Set[Text]())

      . assert:
          _ == ( t"example/app, example/test",
                 Set(t"example/app", t"example/core", t"example/plugin", t"example/test") )

      test(m"each step points at each step it needs"):
        Plan(decoded(broad.read[Tel]), t"example/image") match
          case fault: Plan.Fault  => Nil
          case plan: Plan.Planned =>
            plan.steps.edges.to[List].map { (step, needed) => t"${step.module} ${needed.module}" }
            . order(_.s)

      . assert:
          _ == List
                 ( t"app core", t"app plugin", t"core plugin", t"image app", t"image plugin" )

      test(m"a module which is not in the build has no plan"):
        Plan(decoded(broad.read[Tel]), t"example/apps") match
          case fault: Plan.Fault => (fault.bolt.text, fault.message)
          case plan              => (t"", t"")

      . assert(_ == (t"↯/f.33.15", t"there is no module example/apps in this build"))

      test(m"a step which needs a module the build does not have has no plan"):
        val included = t"    include core\n    artifact fast.js"
        val source = changed(included, t"    include kernel\n    artifact fast.js")

        Plan(decoded(source.read[Tel]), t"example/app") match
          case fault: Plan.Fault => (fault.bolt.text, fault.message)
          case plan              => (t"", t"")

      . assert:
          _ == ( t"↯/f.33.16",
                 t"example/app needs example/kernel, which is not a module of this build" )

      test(m"modules which need each other have no plan, and the circle is given"):
        val source = changed(t"    generate entities", t"    include test")

        Plan(decoded(source.read[Tel]), t"example/test") match
          case fault: Plan.Fault => (fault.bolt.text, fault.message)
          case plan              => (t"", t"")

      . assert:
          _ == ( t"↯/f.33.17",
                 t"these modules need each other: example/test → example/core → example/test" )

      test(m"the plan is drawn as a DAG without the needs which others imply, its target marked"):
        Plan(decoded(broad.read[Tel]), t"example/app") match
          case fault: Plan.Fault  => (List[Text](), 0, false)
          case plan: Plan.Planned =>
            val graph = Building.graph(plan)
            val marked = graph.vertices.filter(_.tone.present).map(_.id)
            (marked, graph.edges.count(_ => true), safely(graph.dag).present)

      . assert(_ == (List(t"example/app"), 2, true))

      def planned(module: Text, universe: Text): List[Text] =
        Plan(decoded(platforms.read[Tel]), t"plays/$module", universe) match
          case plan: Plan.Planned => plan.steps.linearized.map(_.module)
          case fault: Plan.Fault  => List(fault.bolt.text)

      test(m"a module's steps are those of the universe the build is for"):
        (planned(t"macbeth", t"jvm").to[Set], planned(t"macbeth", t"sjsir"))

      . assert(_ == (Set(t"hamlet", t"othello", t"macbeth"), List(t"hamlet", t"macbeth")))

      test(m"a block which names several universes is what each of them would say"):
        val source = platforms.sub(t"    universe sjsir\n", t"    universe sjsir nir\n      include othello\n")
        val build = decoded(source.read[Tel])
        val macbeth = build.project.bind(_.module).filter(_.name == t"macbeth")

        ( macbeth.map(_.builds(t"nir")),
          macbeth.map(_.within(t"nir").lay(List[Text]())(_.include.map(_.module))),
          macbeth.map(_.within(t"sjsir").lay(List[Text]())(_.include.map(_.module))),
          found(source).map(_(0)) )

      . assert:
          _ == ( List(true), List(List(t"othello")), List(List(t"othello")),
                 List(t"↯/f.35.8.25", t"↯/f.35.8.25") )

      test(m"a module which names no universe is planned for any, and one which names some is not"):
        (planned(t"hamlet", t"nir"), planned(t"othello", t"sjsir"), planned(t"macbeth", t"nir"))

      . assert(_ == (List(t"hamlet"), List(t"↯/f.33.21"), List(t"↯/f.33.21")))

    suite(m"Scala.js"):
      test(m"each library of Scala.js this Fury is built with has its hash"):
        (Scalajs.library.count { _ => true }, Scalajs.library.filter(!Scalajs.hashes.defines(_)))

      . assert(_ == (5, Nil))

      test(m"each library of Scala Native, and its plugin, has its hash"):
        ( Scalanative.addresses.count { _ => true },
          Scalanative.addresses.filter(!Scalanative.hashes.defines(_)) )

      . assert(_ == (9, Nil))

      test(m"a module which names one universe, and not the JVM, is built for it"):
        val source: Text =
          platforms.sub(t"othello/*.scala\n    universe jvm", t"othello/*.scala\n    universe sjsir")

        val build = decoded(source.read[Tel])

        ( Building.universe(build, t"plays/hamlet"), Building.universe(build, t"plays/macbeth"),
          Building.universe(build, t"plays/othello") )

      . assert(_ == (t"jvm", t"jvm", t"sjsir"))

      def recipe(module: Text): Optional[Recipe] =
        Recipe(decoded(broad.read[Tel])).at(Plan.Step(t"example", module))

      test(m"a step's options are those of all its toolchain extends, then its own"):
        recipe(t"test").lay(List[Text]())(_.options)

      . assert:
          _ == List
                 ( t"-Yexplicit-nulls", t"-Ycc-new", t"-Xmax-inlines", t"32",
                   t"-language:experimental.modularity" )

      test(m"a flag a toolchain unsets is set for a step which uses the one it extends"):
        recipe(t"plugin").lay(List[Text]())(_.options)

      . assert:
          _ == List
                 ( t"-Yexplicit-nulls", t"-experimental", t"-Xmax-inlines", t"32",
                   t"-language:experimental.modularity" )

      test(m"an unset of a setting takes its values away, or the one which is named"):
        def options(unset: Text): List[Text] =
          val source = changed(t"      set cc-new", t"      set cc-new\n      unset $unset")

          Recipe(decoded(source.read[Tel])).at(Plan.Step(t"example", t"test"))
          . lay(List[Text]())(_.options)

        (options(t"max-inlines"), options(t"language experimental.modularity"))

      . assert:
          _ == ( List(t"-Yexplicit-nulls", t"-Ycc-new", t"-language:experimental.modularity"),
                 List(t"-Yexplicit-nulls", t"-Ycc-new", t"-Xmax-inlines", t"32") )

      test(m"a step which uses several toolchains has what each adds and lacks what each takes"):
        def options(module: Text): List[Text] =
          Recipe(decoded(flat.read[Tel])).at(Plan.Step(t"plays", module))
          . lay(List[Text]())(_.options)

        (options(t"hamlet"), options(t"macbeth"))

      . assert:
          _ == ( List
                  ( t"-experimental", t"-Ycc-new", t"-Xmax-inlines", t"32",
                    t"-language:experimental.captureChecking" ),
                 List
                  ( t"-experimental", t"-Yexplicit-nulls", t"-Ycc-new", t"-Xmax-inlines", t"64",
                    t"-language:experimental.captureChecking" ) )

      // A build whose compiler is `proscala`, with what is said of it written beneath.
      def soundly(said: List[Text], module: List[Text] = Nil): Text =
        ( List(t"tel 1.0", t"", t"toolchain tools", t"  tool proscala") + said +
            List(t"", t"project plays", t"  use tools", t"", t"  module hamlet",
                 t"    source src/hamlet/*.scala") + module )
        . join(t"\n") + t"\n"

      def sound(said: List[Text], module: List[Text] = Nil): List[Text] =
        Recipe(decoded(soundly(said, module).read[Tel])).at(Plan.Step(t"plays", t"hamlet"))
        . lay(List[Text]())(_.options)

      test(m"proscala has what Soundness is written for, with nothing said of it"):
        val options = sound(Nil)

        val wanted: List[Text] =
          List
            ( t"-Zdeterministic", t"-Zdeclared-cases", t"-Yno-predef", t"-Ycc-new",
              t"-Yexplicit-nulls", t"-language:experimental.separationChecking" )

        ( options.filter(_.starts(t"-Zb")), options.count(_.starts(t"-Z")),
          options.count(_.starts(t"-language:")), wanted.filter(!options.has(_)),
          List(t"-Zliterate-literals", t"-Zbare-patterns", t"-Yimports:").filter: option =>
            options.exists(_.starts(option)) )

      . assert:
          _ == ( List(t"-Zbare-any", t"-Zbare-equality"), 21, 11, Nil, Nil )

      test(m"scalac with nothing said of it has no options, as before"):
        Recipe(decoded(soundly(Nil).sub(t"tool proscala", t"tool scalac").read[Tel]))
        . at(Plan.Step(t"plays", t"hamlet")).lay(List[Text]())(_.options)

      . assert(_ == Nil)

      test(m"an unset takes a default of proscala away, and a set stands over one"):
        val fewer =
          sound
            ( List
                ( t"    set max-inlines 64", t"    unset gatherable-varargs",
                  t"    unset language experimental.separationChecking" ) )

        val whole = sound(Nil)

        ( whole.filter(!fewer.has(_)), fewer.filter(!whole.has(_)),
          sound(Nil, List(t"    tool proscala", t"      unset no-predef")).has(t"-Yno-predef") )

      . assert:
          _ == ( List
                  ( t"-Zgatherable-varargs", t"32",
                    t"-language:experimental.separationChecking" ),
                 List(t"64"),
                 false )

      test(m"an unset of a default of proscala is no warning, where none is extended too"):
        ( found(soundly(List(t"    unset no-predef", t"    unset max-inlines"))),
          found(soundly(List(t"    unset literate-literals"))).map(_(0)),
          found(soundly(List(t"    unset no-predef"), List(t"    tool proscala",
              t"      unset no-predef"))).map(_(0)) )

      . assert(_ == (Nil, List(t"↯/f.35.6.9"), List(t"↯/f.35.6.10")))

      test(m"the Scala compiler declared by both its names is an error"):
        val one = soundly(List(t"  tool scalac", t"    set experimental"))
        val module = soundly(Nil, List(t"    tool scalac", t"      set experimental"))

        val used =
          soundly(Nil).sub(t"\nproject plays\n  use tools", t"toolchain old\n  tool scalac\n" +
            t"    set experimental\n\nproject plays\n  use tools old")

        (found(one).map(_(0)), found(module).map(_(0)), found(used).map(_(0)))

      . assert:
          _ == (List(t"↯/f.35.6.15"), List(t"↯/f.35.6.15"), List(t"↯/f.35.6.15"))

      test(m"a key is of its parts, in their order, and of nothing else"):
        val parts: List[Text] = List(t"compiler 3.9", t"source a.scala 01", t"step x/core interface 02")

        ( Caching.key(parts) == Caching.key(parts),
          Caching.key(parts) == Caching.key(parts.reverse),
          Caching.key(parts) == Caching.key(parts + List(t"option -Ycc-new")) )

      . assert(_ == (true, false, false))

      test(m"an entry is found once it is moved to its key, and not before"):
        import pyrocosm.Filing
        import environments.javaBaseEnvironment
        val key: Text = Caching.key(List(t"test ${java.util.UUID.randomUUID.toString.tt}"))

        Caching.pending().lay((false, false, false, t"")): pending =>
          unsafely(Filing.replace(t"$pending/classes/a.class".as[Path on Linux], t"first"))
          val before: Boolean = Caching.lookup(key).present
          val made = Caching.Entry(key, pending, t"i", Caching.content(t"$pending/classes"), false, 1, 0, 5L)
          val kept = Caching.commit(pending, made, t"x/core", t"jvm", false)
          val found = Caching.lookup(key)

          // The same key again, made by another: the first stands, and the second is gone.
          val second: Boolean = Caching.pending().lay(false): again =>
            unsafely(Filing.replace(t"$again/classes/a.class".as[Path on Linux], t"second"))
            val other = Caching.commit(again, made.copy(directory = again), t"x/core", t"jvm", false)
            val gone: Boolean = !unsafely(Filing.exists(again.as[Path on Linux]))
            other.directory == kept.directory && gone

          val text: Text =
            unsafely(Filing.text(t"${kept.classes}/a.class".as[Path on Linux])).or(t"")

          Caching.settled()
          Caching.forget(key)
          (before, found.lay(false)(_.content == made.content), second, text)

      . assert(_ == (false, true, true, t"first"))

      test(m"an entry is filed as LIRA once it is made, and is unpacked from its file again"):
        import pyrocosm.Filing
        import environments.javaBaseEnvironment
        val key: Text = Caching.key(List(t"test ${java.util.UUID.randomUUID.toString.tt}"))

        Caching.pending().lay((false, false, false, false, t"")): pending =>
          unsafely(Filing.replace(t"$pending/classes/play/hamlet.txt".as[Path on Linux], t"to be"))
          val made = Caching.Entry(key, pending, t"i", Caching.content(t"$pending/classes"), false, 1, 0, 5L)
          val kept = Caching.commit(pending, made, t"elsinore/core", t"jvm", false)
          val unfiled: Boolean = Caching.lookup(key).lay(false)(_.unfiled) || Caching.filed(key)
          val settled: Boolean = Caching.settled()
          val filed: Boolean = Caching.filed(key)

          // What was unpacked is gone, as if it had been made on another machine.
          Caching.discard(kept.directory)
          val found = Caching.lookup(key)

          val text: Text =
            found.let { entry => unsafely(Filing.text(t"${entry.classes}/play/hamlet.txt".as[Path on Linux])) }
            . or(t"")

          Caching.forget(key)
          (unfiled, settled, filed, found.lay(false)(!_.unfiled), text)

      . assert(_ == (true, true, true, true, t"to be"))

      test(m"a module's LIRA file has a section for each universe, with its own registries"):
        import pyrocosm.Filing
        import environments.javaBaseEnvironment

        Caching.pending().lay((false, t"", t"", t"")): pending =>
          def write(universe: Text, path: Text, text: Text): Unit =
            unsafely(Filing.replace(t"$pending/$universe/$path".as[Path on Linux], text))

          write(t"jvm", t"play/hamlet.txt", t"to be")
          write(t"sjsir", t"play/hamlet.txt", t"to be")
          write(t"jvm", t"META-INF/services/elsinore.Guard", t"elsinore.Bernardo")
          write(t"sjsir", t"META-INF/services/elsinore.Guard", t"elsinore.Francisco")

          val parts: List[Liras.Part] =
            List(t"jvm", t"sjsir").map { universe => Liras.Part(universe, t"$pending/$universe", Liras.Atoms.Filed(unsafely(_root_.lira.Atomization.of(_root_.lira.TastyDiscipline.id, Nil)))) }

          val result = Liras.assemble(t"elsinore/core", parts, t"3", false) match
            case Liras.Made.File(data, _) =>
              java.nio.file.Files.write(java.nio.file.Paths.get(t"$pending/elsinore.lira".s), Array.unsafeJvm(data))
              val unpacked: Boolean = Liras.unpack(t"$pending/elsinore.lira", t"sjsir", t"$pending/out")
              def read(path: Text): Text = unsafely(Filing.text(t"$pending/out/$path".as[Path on Linux])).or(t"")
              (unpacked, read(t"play/hamlet.txt"), read(t"META-INF/services/elsinore.Guard"), t"")

            case Liras.Made.Refused(reason) =>
              (false, t"", t"", reason)

          Caching.discard(pending)
          result

      . assert(_ == (true, t"to be", t"elsinore.Francisco", t""))

      test(m"a LIRA file is refused where its sections do not have one interface"):
        import pyrocosm.Filing
        import environments.javaBaseEnvironment

        Caching.pending().lay(t""): pending =>
          unsafely(Filing.replace(t"$pending/jvm/play/hamlet.txt".as[Path on Linux], t"to be"))
          unsafely(Filing.replace(t"$pending/sjsir/play/hamlet.txt".as[Path on Linux], t"not to be"))

          val parts: List[Liras.Part] =
            List(t"jvm", t"sjsir").map { universe => Liras.Part(universe, t"$pending/$universe", Liras.Atoms.Opaque) }

          val result: Text = Liras.assemble(t"elsinore/core", parts, t"3", false) match
            case Liras.Made.File(_, _)      => t"made"
            case Liras.Made.Refused(reason) => if reason.contains(t"play/hamlet.txt") then t"refused" else reason

          Caching.discard(pending)
          result

      . assert(_ == t"refused")

      test(m"a universe for a platform is covered by each less specific one"):
        ( Universes.lineage(t"nir/linux/arm64"),
          Universes.covers(t"nir/linux", t"nir/linux/arm64"),
          Universes.covers(t"nir/linux", t"nir/linuxish"),
          Universes.covers(t"nir/linux/arm64", t"nir/linux"),
          Universes.settled(t"nir/linux/arm64", Set(t"nir", t"nir/linux", t"nir/darwin")),
          Universes.settled(t"nir/linux/arm64", Set(t"jvm")),
          List(t"nir", t"nir/linux", t"nir/linux/arm64/musl", t"nir/plan9", t"elf/linux")
          . map(Universes.known(_)) )

      . assert:
          _ == ( List(t"nir", t"nir/linux", t"nir/linux/arm64"), true, false, false,
                 t"nir/linux", t"nir", List(true, true, true, false, false) )

      test(m"what a module says for a platform is added to what it says for every one"):
        val blocks: Text =
          t"    include core\n    universe jvm\n    universe nir\n"+
            t"      source src/native/*.scala\n      host freedesktop.org/pkg-config\n"+
            t"        interface openssl 3\n    universe nir/linux\n"+
            t"      source src/linux/*.scala\n      host freedesktop.org/pkg-config\n"+
            t"        interface libsystemd 250\n    tool scalac"

        val build = decoded(changed(t"    include core\n    tool scalac", blocks).read[Tel])

        def said(universe: Text): List[Text] =
          build.project.bind: project =>
            project.module.filter(_.name == t"test").map: module =>
              val sources: Text = module.within(universe).lay(t"")(_.source.map(_.glob).join(t","))

              val libraries: Text =
                Hosts.linked(module.hosts(project, universe)).map(_.name).join(t",")

              t"${if module.builds(universe) then t"true" else t"false"} $sources $libraries"

        (said(t"nir"), said(t"nir/linux/arm64"), said(t"nir/darwin/arm64"), said(t"sjsir"))

      . assert:
          _ == ( List(t"true src/native/*.scala openssl"),
                 List(t"true src/native/*.scala,src/linux/*.scala libsystemd"),
                 List(t"true src/native/*.scala openssl"),
                 List(t"false  ") )

      test(m"an executable is made from the universe for its platform"):
        ( Linking.universe(t"exe/linux/arm64/musl"), Linking.universe(t"jvm-app"),
          Linking.universe(t"js-app") )

      . assert(_ == (t"nir/linux/arm64/musl", t"jvm", t"sjsir"))

      test(m"an executable of xek's is made from the JVM's universe, of a client xek has"):
        ( Linking.universe(t"xek/windows/amd64"), Linking.universe(t"xek"),
          Linking.clients(t"xek/darwin/arm64").map(_.starts(t"client macos-arm64 ")),
          Linking.clients(t"xek/linux/riscv64"), Linking.clients(t"xek").count { _ => true },
          Linking.clients(t"jvm-app") )

      . assert(_ == (t"jvm", t"jvm", List(true), Nil, 5, Nil))

      test(m"a module's hosts are its own over its project's, and those its universe can run on"):
        val hosts: Text =
          t"    include core\n    host openjdk.org/jdk 21\n      interface java.desktop\n"+
            t"    host freedesktop.org/pkg-config\n      interface openssl 3\n    tool scalac"

        val build = decoded(changed(t"    include core\n    tool scalac", hosts).read[Tel])

        def named(universe: Text): List[Text] =
          build.project.bind: project =>
            project.module.filter(_.name == t"test").bind(_.hosts(project, universe)).map: host =>
              t"${host.written} ${host.interface.map(_.name).join(t",")}"

        (named(t"jvm"), named(t"nir"), named(t"sjsir"))

      . assert:
          _ == ( List(t"openjdk.org/jdk 21 java.desktop", t"freedesktop.org/pkg-config openssl"),
                 List(t"freedesktop.org/pkg-config openssl"),
                 Nil )

      test(m"a tool runs on the stack its toolchain sets, and its edge's stands over that"):
        def source(edge: Text): Text =
          t"tel 1.0\n\ntoolchain deep\n  tool scalac\n    set stack 256M\n$edge"+
            t"  tool javac\n    set stack 1G\n\ntoolchain plain\n  tool scalac\n\n"+
            t"project plays\n  use deep\n  module hamlet\n    source src/hamlet/*.scala\n"+
            t"  module lear\n    use plain\n    source src/lear/*.scala\n"

        def stacks(source: Text, module: Text): List[Optional[Long]] =
          Recipe(decoded(source.read[Tel])).at(Plan.Step(t"plays", module))
          . lay(List[Optional[Long]]()): recipe =>
              List(recipe.stack.let(_.long), recipe.javaStack.let(_.long))

        val megabyte: Long = 1024L*1024
        val edge = t"    edge jvm\n      set stack 512M\n"

        ( stacks(source(t""), t"hamlet") == List[Optional[Long]](256*megabyte, 1024*megabyte),
          stacks(source(edge), t"hamlet") == List[Optional[Long]](512*megabyte, 1024*megabyte),
          stacks(source(t""), t"lear") == List[Optional[Long]](Unset, Unset) )

      . assert(_ == (true, true, true))

      test(m"a band of gauges grows at once, and loses a row each half second at most"):
        val band = Band(500L)
        def rows(now: Long): List[Text] = band.shown(now).map(_.step.module)
        val hamlet = band.begin(Plan.Step(t"plays", t"hamlet"))
        val lear = band.begin(Plan.Step(t"plays", t"lear"))
        val macbeth = band.begin(Plan.Step(t"plays", t"macbeth"))
        val started = rows(1000L)
        band.end(lear, 1000L)
        band.end(hamlet, 1100L)
        band.end(macbeth, 1200L)

        ( started, rows(1499L), rows(1500L), rows(1999L), rows(2000L), rows(2400L), rows(2500L) )

      . assert:
          _ == ( List(t"hamlet", t"lear", t"macbeth"), List(t"hamlet", t"lear", t"macbeth"),
                 List(t"hamlet", t"macbeth"), List(t"hamlet", t"macbeth"), List(t"macbeth"),
                 List(t"macbeth"), List[Text]() )

      test(m"a step which starts takes the row of one which has ended, where it is"):
        val band = Band(500L)
        def rows(now: Long): List[Text] = band.shown(now).map(_.step.module)
        val hamlet = band.begin(Plan.Step(t"plays", t"hamlet"))
        val lear = band.begin(Plan.Step(t"plays", t"lear"))
        band.end(hamlet, 1000L)
        band.begin(Plan.Step(t"plays", t"othello"))
        band.begin(Plan.Step(t"plays", t"macbeth"))
        (rows(1100L), rows(5000L), band.shown(5000L).map(_.over))

      . assert:
          _ == ( List(t"othello", t"lear", t"macbeth"), List(t"othello", t"lear", t"macbeth"),
                 List(false, false, false) )

      test(m"a module's Java sources are compiled, and are no obstacle to it"):
        val source: Text =
          t"tel 1.0\n\nproject plays\n  module hamlet\n    source src/hamlet/*.scala\n"+
            t"    source src/hamlet/**/*.java\n"

        Recipe(decoded(source.read[Tel])).at(Plan.Step(t"plays", t"hamlet"))
        . lay(List(t"absent")) { recipe => recipe.sources + recipe.java + recipe.obstacles }

      . assert(_ == List(t"src/hamlet/*.scala", t"src/hamlet/**/*.java"))

      test(m"a module which is included may be had for another universe as well"):
        val source: Text =
          t"tel 1.0\n\nproject plays\n  module hamlet\n    source src/hamlet/*.scala\n"+
            t"    universe jvm sjsir\n  module macbeth\n    source src/macbeth/*.scala\n"+
            t"  module lear\n    source src/lear/*.scala\n    include hamlet\n      cross sjsir\n"+
            t"    include macbeth\n      cross nir\n"

        val build = decoded(source.read[Tel])

        val crossings: List[Text] =
          Recipe(build).at(Plan.Step(t"plays", t"lear")).lay(List(t"absent")): recipe =>
            recipe.crossings.map { crossing => t"${crossing.step.reference} ${crossing.universe}" }

        (crossings, Lint(build).filter(_.error).map(_.message).count { _ => true })

      . assert(_ == (List(t"plays/hamlet sjsir", t"plays/macbeth nir"), 0))

      test(m"what is had for another universe must be built for it"):
        val source: Text =
          t"tel 1.0\n\nproject plays\n  module hamlet\n    source src/hamlet/*.scala\n"+
            t"    universe jvm\n  module lear\n    source src/lear/*.scala\n"+
            t"    include hamlet\n      cross sjsir\n"

        Lint(decoded(source.read[Tel])).filter(_.error).map(_.message)

      . assert(_ == List(t"project plays: module lear: include hamlet: cross sjsir: hamlet is not built for sjsir"))

      test(m"a step has what its module says, and what the universe it is built for adds"):
        def recipe(universe: Text): List[Text] =
          Recipe(decoded(platforms.read[Tel]), universe).at(Plan.Step(t"plays", t"macbeth"))
          . lay(List(t"absent")) { recipe => recipe.sources + recipe.includes.map(_.module) }

        (recipe(t"jvm"), recipe(t"sjsir"))

      . assert:
          _ == ( List(t"src/macbeth/*.scala", t"src/macbeth-jvm/*.scala", t"hamlet", t"othello"),
                 List(t"src/macbeth/*.scala", t"hamlet") )

      test(m"a constituent which is a module of the build is a plugin of the step"):
        recipe(t"app").lay(List[Text]()): recipe =>
          recipe.plugins.map(_.reference) + recipe.includes.map(_.reference) + recipe.sources

      . assert(_ == List(t"example/plugin", t"example/core", t"src/app/*.scala"))

      test(m"a step which uses a toolchain has no plugins of one which extends it"):
        recipe(t"plugin").lay(List[Text](t"absent"))(_.plugins.map(_.reference))

      . assert(_ == Nil)

      test(m"a file is required as the resource of a module which is required"):
        val source =
          changed
            ( t"  module test\n    source src/test/*.scala",
              t"  module fixtures\n    source req/test/**\n      form resource\n\n"+
                t"  module test\n    source src/test/*.scala\n    require fixtures" )

        val recipes = Recipe(decoded(source.read[Tel]))

        val fixtures: List[Text] =
          recipes.at(Plan.Step(t"example", t"fixtures")).lay(List(t"absent")): recipe =>
            recipe.resources + recipe.sources

        val test: List[Text] =
          recipes.at(Plan.Step(t"example", t"test")).lay(List(t"absent")): recipe =>
            recipe.requires.map(_.reference) + recipe.includes.map(_.reference) + recipe.resources

        (fixtures, test)

      . assert(_ == (List(t"req/test/**"), List(t"example/fixtures", t"example/core")))

      test(m"a step whose sources are generated cannot yet be built, and says why"):
        recipe(t"core").lay(List[Text]())(_.obstacles)

      . assert(_ == List(t"its sources are generated by entities, which nothing runs yet"))

    suite(m"Commands"):
      val tested: Optional[Model.Command] =
        decoded(broad.read[Tel]).command.seek(_.name == t"test")

      def read(words: List[Text]): (List[(Text, Text)], List[Text]) =
        tested.lay((List[(Text, Text)](), List(t"absent"))): command =>
          val (values, faults) = Commanding.read(command, words)
          (values.to[List], faults)

      test(m"an argument is given after its name, or with it after an equals sign"):
        (read(List(t"--only", t"Foo")), read(List(t"--only=Foo")), read(List(t"--only=a=b")))

      . assert:
          _ == ( (List((t"only", t"Foo")), Nil),
                 (List((t"only", t"Foo")), Nil),
                 (List((t"only", t"a=b")), Nil) )

      test(m"an argument which is not given has its default"):
        read(Nil)

      . assert(_ == (List((t"only", t"*")), Nil))

      test(m"an undeclared argument, an operand and a name with no value are each refused"):
        ( read(List(t"--all"))(1), read(List(t"Foo"))(1), read(List(t"--only"))(1),
          read(List(t"--only", t"--only=x"))(1) )

      . assert:
          _ == ( List(t"--all is not an argument of command test"),
                 List(t"Foo: command test takes no operands"),
                 List(t"--only needs a value, as --only <value> or --only=<value>"),
                 List(t"--only needs a value, as --only <value> or --only=<value>") )

      test(m"a command is described by what it builds and runs"):
        decoded(broad.read[Tel]).command.map { command => Commanding.description(command) }

      . assert(_ == List(t"build example/app", t"run example/test"))

      test(m"a command may not have the name of one of fury's own"):
        List(t"check", t"build").map: name =>
          val source = changed(t"command test", t"command $name")
          (tones(source), found(source).map(_(0)))

      . assert(_ == List.fill(2)((List(pyrocosm.Tone.Failure), List(t"↯/f.35.4.12"))))

      test(m"an argument's name is written as it is given, with its dashes"):
        val source = changed(t"  argument --only *", t"  argument only *")
        Buildfile.examine(source, t"build.tel").problems.map(_.code.let(_.text).or(t""))

      . assert(_ == List(t"↯/s.118.1/t.3.10/f.33.13.13"))

    suite(m"Watching a build"):
      // Elsinore needs Hamlet and Ophelia, each of which needs Yorick.
      def elsinore(): Builds.Watch =
        val needs: Map[Text, Set[Text]] =
          Map
            ( t"elsinore" -> Set(t"hamlet", t"ophelia"), t"hamlet" -> Set(t"yorick"),
              t"ophelia" -> Set(t"yorick"), t"yorick" -> Set[Text]() )

        val steps: Dag[Text] =
          unsafely(Dag(Set(t"elsinore", t"hamlet", t"ophelia", t"yorick")) { step => needs.at(step).or(Set()) })

        Builds.open
          ( t"elsinore", t"/denmark", steps,
            Map(t"elsinore" -> 1.0, t"hamlet" -> 4.0, t"ophelia" -> 2.0, t"yorick" -> 1.0) )

      test(m"what a build says of a step it left out of its watch is not kept"):
        val watch = elsinore()
        val before: Long = watch.revision
        watch.end(t"polonius", Builds.Standing.Done)
        watch.advance(t"laertes", 0.5)
        (watch.revision == before, watch.ended, watch.completion(t"polonius"))

      . assert(_ == (true, 0, 0.0))

      test(m"a build is kept, the newest first, and says how far each step has got"):
        val watch = elsinore()
        val before: Long = watch.revision
        watch.end(t"yorick", Builds.Standing.Done)
        watch.advance(t"hamlet", 0.5)

        ( Builds.all.head.let(_.id) == watch.id, watch.revision > before, watch.completion(t"yorick"),
          watch.completion(t"hamlet"), watch.standing(Builds.Standing.Compiling), watch.ended,
          (watch.fraction*8.0 + 0.5).toInt, watch.running )

      . assert(_ == (true, true, 1.0, 0.5, List(t"hamlet"), 1, 3, true))

      test(m"a build ends once, and a step which failed is not done"):
        val watch = elsinore()
        watch.end(t"yorick", Builds.Standing.Failed)
        watch.end(t"hamlet", Builds.Standing.Skipped)
        watch.close(Builds.failed)
        watch.close(Builds.built)

        ( watch.outcome, watch.running, watch.completion(t"yorick"),
          watch.standing(Builds.Standing.Failed), watch.standing(Builds.Standing.Skipped) )

      . assert(_ == (Builds.failed, false, 0.0, List(t"yorick"), List(t"hamlet")))

      test(m"the chart has a band for each rank, and only the band which moved is sent"):
        val watch = elsinore()
        val charted = new Watching.Charted(watch)
        val first: Text = charted.figure.svg
        watch.advance(t"hamlet", 0.5)
        charted.refresh()

        val sent: Text = charted.figure.revision().lay(t"nothing"):
          case pyrocosm.Figure.Revision.Replace(part, _) => t"replace $part"
          case pyrocosm.Figure.Revision.Redraw(_)        => t"redraw"

        ( first.contains(t"""id="rank-0""""), first.contains(t"""id="rank-2""""),
          first.contains(t"""id="rank-3""""), sent, charted.figure.svg != first )

      . assert(_ == (true, true, false, t"replace rank-1", true))

      test(m"a step being compiled is in the theme's colour for a series, as its custom property"):
        val watch = elsinore()
        val charted = new Watching.Charted(watch)
        val first: Text = charted.figure.svg
        watch.advance(t"hamlet", 0.5)
        charted.refresh()
        val property: Text = t"var(--pyro-chart-series-1"
        (first.contains(property), charted.figure.svg.contains(property))

      . assert(_ == (false, true))

      test(m"the dashboard's own words are in its reader's language, and in English otherwise"):
        def empty(wanted: List[Text]): Sequence[pyrocosm.Block] =
          new Watching(pyrocosm.Tongue.locale(wanted)).builds()

        given Locale[pyrocosm.Tongue.Chrome] = pyrocosm.Tongue.locale(List(t"de"))

        def one(text: Text): Sequence[pyrocosm.Block] = Sequence(pyrocosm.Block.paragraph(text))

        ( empty(List(t"fr-CA")) == one(t"Aucune construction pour l'instant."),
          empty(List(t"cy")) == one(t"No builds yet."),
          new Watching().builds() == one(t"No builds yet."),
          Phrases.progress(3, 12)(), Phrases.took(Phrases.stepCount(1)(), t"4s")() )

      . assert(_ == (true, true, true, t"3 von 12 Schritten", t"1 Schritt in 4s"))

      test(m"a chart which has not moved sends nothing"):
        val watch = elsinore()
        val charted = new Watching.Charted(watch)
        charted.refresh()
        charted.figure.revision().absent

      . assert(_ == true)

    suite(m"Handing a step to another machine"):
      // The jar is Pyrocosm's to make and to lay out (`Blobs`), which has the tests of what
      // it refuses; this is that Fury's use of it gives back what it was given.
      test(m"files as one are the same bytes in any order, and come apart as they were"):
        import environments.javaBaseEnvironment
        val first = pyrocosm.Blobs.pack(List((t"b/two.txt", t"two".sysData), (t"one.txt", t"one".sysData)))
        val second = pyrocosm.Blobs.pack(List((t"one.txt", t"one".sysData), (t"b/two.txt", t"two".sysData)))

        Caching.pending().lay((false, false, t"", false)): pending =>
          val classes: Path on Linux = t"$pending/classes".as[Path on Linux]
          val sound: Boolean = pyrocosm.Blobs.unpack(first, classes)
          val text: Text = Disk.text(t"$pending/classes/b/two.txt").or(t"")
          val again: Data = pyrocosm.Blobs.bundle(classes)
          Caching.discard(pending)

          ( pyrocosm.Blobs.digest(first) == pyrocosm.Blobs.digest(second), sound, text,
            pyrocosm.Blobs.digest(again) == pyrocosm.Blobs.digest(first) )

      . assert(_ == (true, true, t"two", true))

      test(m"a step is compiled over a link, kept by the worker, and its errors come back"):
        import environments.javaBaseEnvironment
        import probates.cancelProbate
        import threads.platformThreads
        import pyrocosm.{Machine, Peer}

        def write(file: Text, text: Text): Unit =
          val path = java.nio.file.Paths.get(file.s).nn
          java.nio.file.Files.createDirectories(path.getParent)
          java.nio.file.Files.write(path, text.s.getBytes("UTF-8"))

        // A port which is free now, which the system chose: one which is written here is one
        // which a listener an earlier run left behind may still hold.
        val port: Int =
          val socket: java.net.ServerSocket = java.net.ServerSocket(0)
          try socket.getLocalPort finally socket.close()

        supervised:
          val identity: Peer.Identity = Peer.identity
          val token: Text = Peer.token.or(t"")
          val serving = async(Farm.service.serve(port, _ => Unset))

          // The listener is stopped and each link ended however the test ends, so that
          // neither is left to whatever runs next in the same JVM.
          try
            val machine = Machine(t"loopback", List(t"127.0.0.1"), port, identity.fingerprint, token, Nil)
            val linked = Atomic(false)

            // The listener may not yet be taking calls, on a machine which is slow to start
            // it, and a call which is refused is not made again by itself: it is made until
            // one becomes a link.
            def dial(tries: Int): Unit =
              Farm.call(machine)

              if tries > 0 && !linked() then
                snooze(0.2*Second)
                dial(tries - 1)

            val calling = async(dial(150))

            def seated(tries: Int): Optional[Farm.Line] =
              Farm.seat(false).lay
                ( if tries == 0 then Unset else
                    snooze(0.1*Second)
                    seated(tries - 1) ): line =>
                linked() = true
                line

            val unique: Text = java.util.UUID.randomUUID.toString.tt.keep(8)
            val root: Text = Caching.pending().or(t"/tmp/fury-handoff-$unique")
            write(t"$root/src/hamlet.scala", t"package elsinore$unique\n\nobject Hamlet:\n  def line: String = \"To be\"\n")
            write(t"$root/src/yorick.scala", t"package elsinore$unique\n\nobject Yorick:\n  def line: Int = \"alas\"\n")
            write(t"$root/res/skull.txt", t"poor Yorick")

            def job(file: Text, pending: Text): Farm.Job =
              Farm.Job
                ( Caching.key(List(t"handoff $unique $file")), t"elsinore/core", t"jvm", root, Nil, Nil,
                  Dotty.jars(Dotty.library), List(t"$root/src/$file"), Nil,
                  List((t"$root/res/skull.txt", t"skull.txt")), Dotty.stack, Dotty.stack, pending )

            def once(file: Text): (Optional[Farm.Result], Boolean, Text) =
              seated(300).lay((Unset, false, t"")): line =>
                Caching.pending().lay((Unset, false, t"")): pending =>
                  val result = Farm.compile(line, job(file, pending))(_ => ())
                  val made = java.nio.file.Files.exists(java.nio.file.Paths.get(t"$pending/classes/elsinore$unique/Hamlet.class".s))
                  val resource = java.nio.file.Files.exists(java.nio.file.Paths.get(t"$pending/classes/skull.txt".s))
                  Caching.discard(pending)
                  (result, made && resource, t"")

            val (good, made, _) = once(t"hamlet.scala")
            val kept: Optional[Caching.Entry] = Caching.lookup(job(t"hamlet.scala", t"").key)
            val (again, remade, _) = once(t"hamlet.scala")
            val (bad, _, _) = once(t"yorick.scala")

            // A link which is lost gives the step back, to be compiled where it was asked for.
            val lost: Boolean = seated(300).lay(false): line =>
              line.close()

              Caching.pending().lay(false): pending =>
                val result = Farm.compile(line, job(t"hamlet.scala", pending))(_ => ())
                Caching.discard(pending)
                result.absent
            kept.let { entry => Caching.discard(entry.directory) }
            Caching.discard(root)

            ( good.lay(false)(_.run.result == Compiler.Result.Success), made,
              good.lay(false) { result => kept.lay(false)(_.content == result.content) },
              again.lay(false)(_.run.result == Compiler.Result.Success) && remade,
              bad.lay(false)(_.run.result == Compiler.Result.Failure), lost,
              bad.lay(List[Text]())(_.run.notices.map(_.file.ends(t"/src/yorick.scala")).map(_.toString.tt)) )

          finally
            Farm.service.stop()
            Farm.hangup()
            safely(serving.await())

      . assert(_ == (true, true, true, true, true, true, List(t"true")))

    suite(m"Crates"):
      def crate(module: Text, universe: Text): Optional[Recipe] =
        Recipe(decoded(rusty.read[Tel]), universe).at(Plan.Step(t"plays", module))

      test(m"a compiler and a linker are found by the environment of whoever asked for the build"):
        pyrocosm.Filing.temporary: scratch =>
          val root: Text = scratch.encode
          val toolchain: Text = t"$root/rustup/toolchains/1.80.0-${Rust.host}/bin"

          List(t"$toolchain/rustc", t"$root/bin/zig").each: file =>
            val path: java.nio.file.Path = java.nio.file.Path.of(file.s).nn
            java.nio.file.Files.createDirectories(path.getParent)
            java.nio.file.Files.writeString(path, "#!/bin/sh\n")
            path.toFile.nn.setExecutable(true)

          val theirs: Environment = name =>
            if name == t"PATH" then t"$root/bin"
            else if name == t"RUSTUP_HOME" then t"$root/rustup"
            else Unset

          val nobodys: Environment = name => if name == t"RUSTUP_HOME" then t"$root/none" else Unset

          ( Rust.compiler(t"1.80.0")(using theirs).let(_.sub(root, t"")),
            Rust.zig(using theirs).let(_.sub(root, t"")),
            Rust.compiler(t"1.80.0")(using nobodys).present )

      . assert(_ == (t"/rustup/toolchains/1.80.0-${Rust.host}/bin/rustc", t"/bin/zig", false))

      test(m"a module with Rust for a source, or the archive of a crate, is a crate"):
        decoded(rusty.read[Tel]).project.bind(_.module).map { module => (module.name, Rust.made(module)) }

      . assert:
          _ == List((t"prompter", true), (t"cue-sheet", true), (t"call-boy", true), (t"hamlet", false))

      test(m"a crate is built for platforms, and an executable of it names one"):
        val build = decoded(rusty.read[Tel])

        ( Building.universe(build, t"plays/prompter"), Building.universe(build, t"plays/hamlet"),
          Rust.realm(t"exe/windows/amd64/gnu"), Rust.realm(t"exe") )

      . assert(_ == (t"native", t"jvm", t"native/windows/amd64/gnu", Unset))

      test(m"what is built for a platform's own universe is never built for another's"):
        ( Universes.settled(t"native/linux/arm64", Set(t"native/linux")),
          Universes.settled(t"native/linux/arm64", Set()) )

      . assert(_ == (t"native/linux/arm64", t"native/linux/arm64"))

      test(m"a crate's compiler is told what its toolchain says and then what it says itself"):
        crate(t"cue-sheet", t"native/linux/arm64").lay(List[Text]())(_.rustc)

      . assert:
          _ == List
                ( t"-Clto", t"--edition=2021", t"-Copt-level=z", t"--crate-name=cues", t"--alias=sheet",
                  t"--cfg=feature=std", t"--cfg", t"has_total_cmp", t"--link-search=lib" )

      test(m"the release of Rust a crate is compiled with is its tool's"):
        crate(t"prompter", t"native/linux/arm64").let(_.release)

      . assert(_ == t"nightly-2026-11-22")

      test(m"a library is compiled to what a linker optimizes, and an executable is optimized"):
        val options = crate(t"cue-sheet", t"native/linux/arm64").lay(List[Text]())(_.rustc)
        (Rust.told(options, false), Rust.told(options, true).filter(_.starts(t"-Cl")))

      . assert:
          _ ==
            ( List
                ( t"-Clinker-plugin-lto", t"--edition=2021", t"-Copt-level=z", t"--cfg", t"feature=\"std\"",
                  t"--cfg", t"has_total_cmp" ),
              List(t"-Clto") )

      test(m"a crate is known by its name, with each `-` a `_`, or by those it is given"):
        val options = crate(t"cue-sheet", t"native/linux/arm64").lay(List[Text]())(_.rustc)

        ( Rust.names(t"cue-sheet", options), Rust.names(t"call-boy", Nil), Rust.searches(options),
          Rust.root(options) )

      . assert(_ == (List(t"cues", t"sheet"), List(t"call_boy"), List(t"lib"), Unset))

      test(m"a crate includes for a platform what it says for one which covers it"):
        ( crate(t"prompter", t"native/windows/amd64/gnu").lay(List[Text]())(_.includes.map(_.module)),
          crate(t"prompter", t"native/linux/arm64").lay(List[Text]())(_.includes.map(_.module)) )

      . assert(_ == (List(t"cue-sheet", t"call-boy"), List(t"cue-sheet")))

      test(m"the compiler is given each crate by its names, and told one crate from another"):
        val job =
          Rust.Job
            ( compiler = t"rustc", crate = t"prompter", binary = true, root = t"/plays/src/prompter/main.rs",
              options = List(t"-Clto", t"--edition=2024", t"--alias=cue"), triple = t"aarch64-unknown-linux-gnu",
              externs = List((t"cues", t"/kept/libcues.rlib"), (t"sheet", t"/kept/libcues.rlib")),
              dependencies = List(t"/kept"), searches = List(t"/crate/lib"), directory = t"/out",
              linker = t"/scripts/zig-cc.sh", dlltool = Unset, foreign = false, base = t"/plays",
              identity = t"plays/prompter" )

        Rust.command(job)

      . assert:
          _ == List
                ( t"rustc", t"--crate-name", t"prompter", t"--crate-type", t"bin",
                  t"/plays/src/prompter/main.rs", t"--target", t"aarch64-unknown-linux-gnu", t"--out-dir",
                  t"/out", t"--color=never", t"--remap-path-prefix=/plays=.", t"-Cmetadata=plays/prompter",
                  t"-Clto", t"--edition=2024", t"-L", t"dependency=/kept", t"-L", t"native=/crate/lib",
                  t"--extern", t"cues=/kept/libcues.rlib", t"--extern", t"sheet=/kept/libcues.rlib",
                  t"-Clinker=/scripts/zig-cc.sh" )

      test(m"Zig links for the platforms it has a name for"):
        ( Rust.target(t"aarch64-apple-darwin"), Rust.target(t"x86_64-pc-windows-gnu"),
          Rust.target(t"x86_64-pc-windows-msvc") )

      . assert(_ == (t"aarch64-macos", t"x86_64-windows-gnu", Unset))

    suite(m"A step which is compiled once"):
      def ran(result: Compiler.Result, millis: Long): Dotty.Run = Dotty.Run(result, Nil, millis)

      test(m"the first to claim a key leads, and the next follows and is given what the first made"):
        val key = t"underway-shared"

        (Underway.claim(key, t"hamlet"), Underway.claim(key, t"ophelia")) match
          case (lead: Underway.Lead, follow: Underway.Follow) =>
            val waiting: Boolean = follow.outcome.absent
            lead.land(ran(Compiler.Result.Success, 12L), Unset, t"/elsinore")

            ( waiting, follow.by, follow.settled, follow.await().let(_.run.millis).or(0L),
              follow.await().let(_.root).or(t"") )

          case _ =>
            (false, t"", true, 0L, t"")

      . assert(_ == (true, t"hamlet", false, 12L, t"/elsinore"))

      test(m"a follower waits for its leader, on a thread of its own"):
        val key = t"underway-awaited"
        val got = Atomic(0L)

        (Underway.claim(key, t"hamlet"), Underway.claim(key, t"ophelia")) match
          case (lead: Underway.Lead, follow: Underway.Follow) =>
            val wait: Runnable = () => got() = follow.await().let(_.run.millis).or(-1L)
            val thread = Thread(wait, "fury-test-follower")
            thread.start()
            Thread.sleep(50)
            val before: Long = got()
            lead.land(ran(Compiler.Result.Success, 33L), Unset, t"/")
            thread.join(5000)
            (before, got())

          case _ =>
            (-1L, -1L)

      . assert(_ == (0L, 33L))

      test(m"a key which has landed is led by the next to claim it"):
        val key = t"underway-again"

        def leads(): Boolean = Underway.claim(key, t"hamlet") match
          case lead: Underway.Lead =>
            lead.land(ran(Compiler.Result.Success, 1L), Unset, t"/")
            true

          case _ =>
            false

        (leads(), leads())

      . assert(_ == (true, true))

      test(m"a follower whose leader gave up has nothing, and the key is free"):
        val key = t"underway-abandoned"

        (Underway.claim(key, t"hamlet"), Underway.claim(key, t"ophelia")) match
          case (lead: Underway.Lead, follow: Underway.Follow) =>
            lead.abandon()
            lead.land(ran(Compiler.Result.Success, 5L), Unset, t"/")

            val free: Boolean = Underway.claim(key, t"laertes") match
              case next: Underway.Lead =>
                next.abandon()
                true

              case _ =>
                false

            (follow.await().absent, free)

          case _ =>
            (false, false)

      . assert(_ == (true, true))

      test(m"a step which failed is remembered, until it is compiled again"):
        val key = t"underway-failed"

        val first: Text = Underway.claim(key, t"hamlet") match
          case lead: Underway.Lead =>
            lead.land(ran(Compiler.Result.Failure, 7L), Unset, t"/")
            t"led"

          case _ =>
            t"followed"

        val second: (Boolean, Long) = Underway.claim(key, t"ophelia") match
          case follow: Underway.Follow =>
            (follow.settled, follow.await().let(_.run.millis).or(0L))

          case lead: Underway.Lead =>
            lead.abandon()
            (false, 0L)

        val third: Text = Underway.claim(key, t"laertes", again = true) match
          case lead: Underway.Lead =>
            lead.land(ran(Compiler.Result.Success, 9L), Unset, t"/")
            t"led"

          case _ =>
            t"followed"

        val fourth: Text = Underway.claim(key, t"horatio") match
          case lead: Underway.Lead =>
            lead.abandon()
            t"led"

          case _ =>
            t"followed"

        (first, second, third, fourth)

      . assert(_ == (t"led", (true, 7L), t"led", t"led"))

      test(m"a follower is told how far its leader's compiler has got"):
        val key = t"underway-progress"
        val heard = Atomic.Ref[Text](t"")

        (Underway.claim(key, t"hamlet"), Underway.claim(key, t"ophelia")) match
          case (lead: Underway.Lead, follow: Underway.Follow) =>
            follow.heed { (progress: Compiler.Progress) => heard() = progress.stage }
            lead.advance(Compiler.Progress(0.5, t"typer"))
            lead.abandon()
            heard()

          case _ =>
            t"unclaimed"

      . assert(_ == t"typer")

    suite(m"A build which is stopped"):
      import probates.cancelProbate
      import threads.platformThreads

      def ran(result: Compiler.Result, millis: Long): Dotty.Run = Dotty.Run(result, Nil, millis)

      test(m"a compilation is stopped once, by whatever says how after it is asked or before"):
        val stop = Halting.Stop()
        val count = Atomic(0)
        val early: Runnable = () => count.since(_ + 1)
        val late: Runnable = () => count.since(_ + 10)
        stop.arm(early)
        val before: (Boolean, Int) = (stop.stopped, count())
        stop.stop()
        stop.stop()
        val between: (Boolean, Int) = (stop.stopped, count())
        stop.arm(late)
        (before, between, count())

      . assert(_ == ((false, 0), (true, 1), 11))

      test(m"a compiler which its leader leaves is stopped, where nothing follows it"):
        Underway.claim(t"halting-alone", t"hamlet") match
          case lead: Underway.Lead =>
            val before: Boolean = lead.stop.stopped
            val stopping: Boolean = lead.leave()
            lead.leave()
            lead.abandon()
            (before, stopping, lead.stop.stopped)

          case _ =>
            (true, false, false)

      . assert(_ == (false, true, true))

      test(m"a compiler which another build follows goes on, until that one leaves it too"):
        val key = t"halting-followed"

        (Underway.claim(key, t"hamlet"), Underway.claim(key, t"ophelia")) match
          case (lead: Underway.Lead, follow: Underway.Follow) =>
            val led: Boolean = lead.leave()
            val followed: Boolean = follow.leave()
            follow.leave()
            val left: Boolean = lead.stop.stopped
            lead.abandon()
            (led, followed, left, follow.await().absent)

          case _ =>
            (true, false, false, false)

      . assert(_ == (false, true, true, true))

      test(m"a follower which leaves does not stop what its leader still wants"):
        val key = t"halting-kept"

        (Underway.claim(key, t"hamlet"), Underway.claim(key, t"ophelia")) match
          case (lead: Underway.Lead, follow: Underway.Follow) =>
            follow.leave()
            val stopped: Boolean = lead.stop.stopped
            lead.land(ran(Compiler.Result.Success, 4L), Unset, t"/")
            (stopped, follow.await().let(_.run.millis).or(0L))

          case _ =>
            (true, 0L)

      . assert(_ == (false, 4L))

      test(m"a step whose compiler was stopped is not remembered to have failed"):
        val key = t"halting-forgotten"

        def leads(): Boolean = Underway.claim(key, t"hamlet") match
          case lead: Underway.Lead =>
            lead.leave()
            lead.abandon()
            true

          case _ =>
            false

        (leads(), leads())

      . assert(_ == (true, true))

      test(m"every build under way is stopped at once, and one which is over is not"):
        val first = Halting.open(t"the build of plays/hamlet", t"/elsinore")
        val second = Halting.open(t"the editor", t"/elsinore", background = true)
        val third = Halting.open(t"command dev", t"/elsinore")
        third.close()
        val unopened = Halting.Halt(t"the build of plays/lear", t"/")

        val stopped: List[(Text, Boolean)] =
          Halting.cancel().filter(_.directory == t"/elsinore").map { halt => (halt.label, halt.background) }

        val again: List[Text] = Halting.cancel().filter(_.directory == t"/elsinore").map(_.label)
        first.close()
        second.close()
        (stopped, first.stopped, second.stopped, third.stopped, unopened.stopped, again)

      . assert:
          _ == ( List((t"the build of plays/hamlet", false), (t"the editor", true)), true, true, false,
                 false, Nil )

      // Whether the compiler ends early is Anthology's to see to, and its driver's (Soundness
      // 0.85.0's does not yet record that it was told to); what is tested is what Fury holds
      // to whether it does or not, which is that nothing a stopped compiler made is kept.
      test(m"a run of the Scala compiler which was stopped is cancelled, whatever it says of itself"):
        val directory = java.nio.file.Files.createTempDirectory("fury-halted").nn
        val stop = Halting.Stop()

        val sources: Map[Text, Text] =
          Map(t"${directory.toString.tt}/jester.scala" -> t"object Jester:\n  def jest(x: Int): Int = x + 1\n")

        val progress: Compiler.Progress -> Unit = (progress: Compiler.Progress) => stop.stop()

        val run: Dotty.Run =
          unsafely:
            supervised:
              directory.toString.tt.as[Path on Linux].pipe: target =>
                Dotty.compile(Nil, Dotty.jars(Dotty.library), sources, target, Dotty.stack)(progress, stop)

        (run.cancelled, stop.stopped)

      . assert(_ == (true, true))

      test(m"a compiler which was stopped before it began does not begin"):
        val directory = java.nio.file.Files.createTempDirectory("fury-halted").nn
        val stop = Halting.Stop()
        stop.stop()
        val sources: Map[Text, Text] = Map(t"${directory.toString.tt}/jester.scala" -> t"object Jester")
        val nothing: Compiler.Progress -> Unit = (progress: Compiler.Progress) => ()

        val run: Dotty.Run =
          unsafely:
            supervised:
              directory.toString.tt.as[Path on Linux].pipe: target =>
                Dotty.compile(Nil, Dotty.jars(Dotty.library), sources, target, Dotty.stack)(nothing, stop)

        (run.cancelled, java.nio.file.Files.exists(directory.resolve("Jester.class")))

      . assert(_ == (true, false))

    suite(m"Options, and what an editor is shown"):
      // Hamlet needs Yorick, and has a mood; the ghost is for JavaScript alone.
      def elsinore(said: List[Text]): Text =
        ( List(t"tel 1.0", t"", t"command dev", t"  argument --mood antic", t"    option mood",
               t"  watch *", t"  build plays/hamlet", t"    set mood sane", t"") + said +
            List
              ( t"", t"project plays", t"  module yorick", t"    source src/yorick/*.scala",
                t"", t"  module hamlet", t"    source src/hamlet/*.scala", t"    include yorick",
                t"    option mood", t"      case antic", t"      case sane",
                t"        source src/sanity/*.scala", t"        tool scalac",
                t"          set explicit-nulls", t"", t"  module ghost",
                t"    source src/ghost/*.scala", t"    universe sjsir", t"" ) )
        . join(t"\n")

      def build(said: List[Text]): Model.Build = decoded(elsinore(said).read[Tel])
      val hamlet: Plan.Step = Plan.Step(t"plays", t"hamlet")

      def recipe(build: Model.Build, choices: Recipe.Choices): (List[Text], List[Text]) =
        Recipe(build, Plan.jvm, choices).at(hamlet).lay((List[Text](), List[Text]())): recipe =>
          (recipe.options, recipe.sources)

      test(m"an option of which no case is chosen has its first, and one of which one is, that one"):
        val plain = build(Nil)

        ( recipe(plain, Recipe.Choices()),
          recipe(plain, Recipe.Choices(everywhere = Map(t"mood" -> t"sane"))),
          recipe(plain, Recipe.Choices(modules = Map(t"plays/hamlet" -> Map(t"mood" -> t"sane")))),
          recipe(plain, Recipe.Choices(modules = Map(t"plays/yorick" -> Map(t"mood" -> t"sane")))),
          recipe(plain, Recipe.Choices(everywhere = Map(t"mood" -> t"melancholy"))) )

      . assert:
          _ == ( (Nil, List(t"src/hamlet/*.scala")),
                 (List(t"-Yexplicit-nulls"), List(t"src/hamlet/*.scala", t"src/sanity/*.scala")),
                 (List(t"-Yexplicit-nulls"), List(t"src/hamlet/*.scala", t"src/sanity/*.scala")),
                 (Nil, List(t"src/hamlet/*.scala")),
                 (Nil, List(t"src/hamlet/*.scala")) )

      test(m"a command chooses the case its line says, and over that the one it is given"):
        val plain = build(Nil)

        plain.command.seek(_.name == t"dev").lay(List[Text]()): command =>
          List(Nil, List(t"--mood=antic")).map: words =>
            val (values, _) = Commanding.read(command, words)
            Commanding.scope(plain, command, values).choices.chosen(hamlet, t"mood").or(t"none")

      . assert(_ == List(t"antic", t"antic"))

      test(m"a case which an argument chooses is one its option has"):
        val plain = build(Nil)

        plain.command.seek(_.name == t"dev").lay(List[Text]()): command =>
          Commanding.unchosen(plain, command, Commanding.read(command, List(t"--mood=mad"))(0))

      . assert(_ == List(t"--mood mad: option mood of plays/hamlet has no case mad"))

      test(m"with no editor block, an editor is shown each module for the universe it is built for alone"):
        Editing.slices(build(Nil)).map { slice => (slice.universe, slice.modules) }

      . assert:
          _ == List
                ( (t"jvm", List(t"plays/yorick", t"plays/hamlet")),
                  (t"sjsir", List(t"plays/ghost")) )

      test(m"an editor is shown a module for the first universe it prefers which the module is built for"):
        def shown(said: List[Text]): List[(Text, List[Text])] =
          Editing.slices(build(t"editor" :: said)).map { slice => (slice.universe, slice.modules) }

        List
          ( shown(List(t"  universe sjsir jvm")), shown(List(t"  universe jvm")),
            shown(List(t"  module plays/hamlet")) )

      . assert:
          _ == List
                ( List((t"sjsir", List(t"plays/yorick", t"plays/hamlet", t"plays/ghost"))),
                  List((t"jvm", List(t"plays/yorick", t"plays/hamlet")), (t"sjsir", List(t"plays/ghost"))),
                  List((t"jvm", List(t"plays/hamlet"))) )

      test(m"an editor chooses a case for every module which has its option"):
        val chosen = build(List(t"editor", t"  set mood sane"))
        (recipe(chosen, Editing.choices(chosen))(0), Editing.choices(build(Nil)).nil)

      . assert(_ == (List(t"-Yexplicit-nulls"), true))

      test(m"the specimen's editor prefers two universes and chooses a case"):
        decoded(document(t"build.tel")).editor.lay((List[Text](), List[Text](), List[(Text, Text)]())): editor =>
          (editor.preferred, editor.module, editor.set.map { selection => (selection.option, selection.`case`) })

      . assert(_ == (List(t"jvm", t"sjsir"), Nil, List((t"optimization", t"debug"))))

      test(m"what an editor names is in the build, and is named once"):
        def codes(said: List[Text]): List[Text] = found(elsinore(t"editor" :: said)).map(_(0))

        List
          ( codes(List(t"  module plays/lear")),
            codes(List(t"  module plays/hamlet", t"  module plays/hamlet")),
            codes(List(t"  universe jvm llvm")),
            codes(List(t"  universe jvm jvm")),
            codes(List(t"  set humour black")),
            codes(List(t"  set mood mad")),
            codes(List(t"  set mood sane", t"  set mood antic")),
            codes(List(t"  universe sjsir jvm", t"  module plays/hamlet", t"  set mood sane")) )

      . assert:
          _ == List
                ( List(t"↯/f.35.10.1"), List(t"↯/f.35.10.2"), List(t"↯/f.35.10.3"),
                  List(t"↯/f.35.10.4"), List(t"↯/f.35.10.5"), List(t"↯/f.35.10.6"),
                  List(t"↯/f.35.10.7"), Nil )

      test(m"a command may not be called editor, which is fury's own"):
        found(elsinore(Nil).sub(t"command dev", t"command editor")).map(_(0))

      . assert(_ == List(t"↯/f.35.4.12"))

    suite(m"A build which is kept up"):
      def scratch(): Text = java.nio.file.Files.createTempDirectory("fury-kept").nn.toString.tt

      def write(file: Text, text: Text): Unit =
        val path = java.nio.file.Paths.get(file.s).nn
        java.nio.file.Files.createDirectories(path.getParent)
        java.nio.file.Files.write(path, text.s.getBytes("UTF-8"))

      test(m"a file which is new, is gone or is otherwise has changed, and no other"):
        val root = scratch()
        val files = List(t"a", t"b", t"c", t"d").map { name => t"$root/$name.scala" }
        List(t"a", t"b", t"c").each { name => write(t"$root/$name.scala", name) }
        val before = Rebuilding.seen(files)
        write(t"$root/b.scala", t"bb")
        java.nio.file.Files.delete(java.nio.file.Paths.get(t"$root/c.scala".s))
        write(t"$root/d.scala", t"d")
        val after = Rebuilding.seen(files)

        ( Rebuilding.changed(before, before), Rebuilding.changed(before, after).map(_.skip(root.length + 1)) )

      . assert(_ == (Nil, List(t"b.scala", t"c.scala", t"d.scala")))

      test(m"the directories listened to are those of the files and of the globs, which exist"):
        val root = scratch()
        write(t"$root/src/core/a.scala", t"a")
        java.nio.file.Files.createDirectories(java.nio.file.Paths.get(t"$root/src/test".s))

        val inputs =
          Rebuilding.inputs
            ( root, List(t"$root/src/core/a.scala", t"$root/src/core/a.scala"),
              List(t"src/core/*.scala", t"src/test/**", t"doc/*.md", t"*.tel") )

        ( inputs.files.map(_.skip(root.length + 1)),
          inputs.directories.map { directory => if directory == root then t"." else directory.skip(root.length + 1) } )

      . assert(_ == (List(t"src/core/a.scala"), List(t".", t"src/core", t"src/test")))

      test(m"a plan is made from the sources of each of its steps, as its options are chosen"):
        val root = scratch()

        List(t"yorick/Skull", t"hamlet/Prince", t"sanity/Reason", t"ghost/Father").each: name =>
          write(t"$root/src/$name.scala", name)

        val build =
          decoded:
            List
              ( t"tel 1.0", t"", t"project plays", t"  module yorick",
                t"    source src/yorick/*.scala", t"  module hamlet", t"    source src/hamlet/*.scala",
                t"    include yorick", t"    option mood", t"      case antic", t"      case sane",
                t"        source src/sanity/*.scala", t"  module ghost",
                t"    source src/ghost/*.scala", t"" )
            . join(t"\n").read[Tel]

        List(Recipe.Choices(), Recipe.Choices(everywhere = Map(t"mood" -> t"sane"))).map: choices =>
          Rebuilding.sources(build, List(t"plays/hamlet"), Plan.jvm, choices, root)(0)
          . map(_.skip(root.length + 1)).order(_.s)

      . assert:
          _ == List
                ( List(t"src/hamlet/Prince.scala", t"src/yorick/Skull.scala"),
                  List(t"src/hamlet/Prince.scala", t"src/sanity/Reason.scala", t"src/yorick/Skull.scala") )

      test(m"two builds which give the compiler of one step different things are found, and no others"):
        def told(options: List[Text]): Rebuilding.Told = Rebuilding.Told(t"key", options)

        val mine: Map[Text, Rebuilding.Told] =
          Map
            ( t"plays/hamlet for jvm" -> told(List(t"-deprecation", t"-Wunused:all")),
              t"plays/yorick for jvm" -> told(List(t"-deprecation")),
              t"plays/lear for jvm"   -> told(List(t"-feature")) )

        val theirs: Map[Text, Rebuilding.Told] =
          Map
            ( t"plays/hamlet for jvm"   -> told(List(t"-Yexplicit-nulls", t"-deprecation")),
              t"plays/yorick for jvm"   -> told(List(t"-deprecation")),
              t"plays/hamlet for sjsir" -> told(List(t"-scalajs")) )

        Rebuilding.differences(t"the editor", mine, List((t"command dev", theirs))).map: difference =>
          (difference.step, difference.other, difference.mine, difference.theirs)

      . assert:
          _ == List
                ( ( t"plays/hamlet for jvm", t"command dev", List(t"-Wunused:all"),
                    List(t"-Yexplicit-nulls") ) )

    suite(m"A source's configuration"):
      def write(file: Text, text: Text): Unit =
        val path = java.nio.file.Paths.get(file.s).nn
        java.nio.file.Files.createDirectories(path.getParent)
        java.nio.file.Files.write(path, text.s.getBytes("UTF-8"))

      // Hamlet needs Yorick, and has a mood; the ghost is for JavaScript alone.
      def plays(said: List[Text]): Text =
        val modules: List[Text] =
          List
            ( t"", t"project plays", t"  module yorick", t"    source src/yorick/*.scala", t"",
              t"  module hamlet", t"    source src/hamlet/*.scala", t"    include yorick",
              t"    tool scalac", t"      set deprecation", t"    option mood",
              t"      case antic", t"      case sane", t"        source src/sanity/*.scala",
              t"        tool scalac", t"          set explicit-nulls", t"", t"  module ghost",
              t"    source src/ghost/*.scala", t"    universe sjsir", t"" )

        (List(t"tel 1.0", t"") + said + modules).join(t"\n")

      // A project in a scratch directory, with a cache of its own beside it, so that what
      // is built of it is nobody else's: `block` is given its root and that environment.
      def project[result](said: List[Text])(block: (Text, Environment) => result): result =
        pyrocosm.Filing.temporary: scratch =>
          val root: Text = t"${scratch.encode}/elsinore"
          val cache: Text = t"${scratch.encode}/cache"
          val real: Environment = environments.javaBaseEnvironment

          val apart: Environment = name =>
            if name == t"XDG_CACHE_HOME" then cache else real.variable(name)

          write(t"$root/build.tel", plays(said))

          write
            ( t"$root/src/yorick/yorick.scala",
              t"package elsinore\n\nobject Yorick:\n  def jest: Int = 1\n" )

          write
            ( t"$root/src/hamlet/hamlet.scala",
              t"package elsinore\n\nobject Hamlet:\n  def line: Int = Yorick.jest + 1\n" )

          write(t"$root/src/ghost/ghost.scala", t"package elsinore\n\nobject Ghost\n")
          block(root, apart)

      test(m"a glob names a file by its name alone, as it would be found"):
        def named(glob: Text, file: Text): Boolean = Configuring.names(t"/elsinore", glob, file)

        List
          ( named(t"src/hamlet/*.scala", t"/elsinore/src/hamlet/hamlet.scala"),
            named(t"src/hamlet/*.scala", t"/elsinore/src/hamlet/act1/scene.scala"),
            named(t"src/hamlet/*.scala", t"/elsinore/src/hamlet/hamlet.java"),
            named(t"src/hamlet/**", t"/elsinore/src/hamlet/act1/scene.scala"),
            named(t"src/hamlet/**", t"/elsinore/src/hamletta/scene.scala"),
            named(t"src/**/*.scala", t"/elsinore/src/hamlet/act1/scene.scala"),
            named(t"src/**/*.scala", t"/elsinore/src/hamlet/act1/scene.java"),
            named(t"src/skull.scala", t"/elsinore/src/skull.scala"),
            named(t"src/skull.scala", t"/elsinore/src/skulls.scala") )

      . assert(_ == List(true, false, false, true, false, true, false, true, false))

      test(m"a source is of the module whose sources name it, for the universe it is shown for"):
        project(Nil): (root, _) =>
          val file: Text = t"$root/build.tel"

          def found(source: Text): Optional[(Text, Text, Text)] =
            Configuring.module(t"$root/$source")

          ( found(t"src/hamlet/hamlet.scala") == (file, t"plays/hamlet", t"jvm"),
            found(t"src/hamlet/unwritten.scala") == (file, t"plays/hamlet", t"jvm"),
            found(t"src/ghost/ghost.scala") == (file, t"plays/ghost", t"sjsir"),
            found(t"src/sanity/reason.scala").absent )

      . assert(_ == (true, true, true, true))

      test(m"a source of no module, and one of no build, has no configuration"):
        project(Nil): (root, environment) =>
          given Environment = environment

          val nowhere: Optional[Configuring.Configuration] =
            pyrocosm.Filing.temporary: scratch =>
              write(t"${scratch.encode}/src/hamlet/hamlet.scala", t"object Hamlet\n")
              Configuring.of(t"${scratch.encode}/src/hamlet/hamlet.scala")

          ( Configuring.of(t"$root/src/claudius/claudius.scala").absent,
            Configuring.of(t"$root/build.tel").absent, nowhere.absent )

      . assert(_ == (true, true, true))

      test(m"the cases the editor's block chooses are in what a source is compiled with"):
        def told(said: List[Text]): (Boolean, Boolean, Boolean, List[Text]) =
          project(said): (root, environment) =>
            given Environment = environment

            val none: (Boolean, Boolean, Boolean, List[Text]) =
              (false, false, false, List[Text]())

            Configuring.of(t"$root/src/hamlet/hamlet.scala").lay(none): configuration =>
              // Every source of a module has the module's stamp.
              val other: Optional[Text] =
                Configuring.of(t"$root/src/sanity/reason.scala").let(_.stamp)

              ( configuration.options.has(t"-deprecation"),
                configuration.options.has(t"-Yexplicit-nulls"), other == configuration.stamp,
                configuration.sources.map(_.skip(root.length)) )

        (told(Nil), told(List(t"editor", t"  set mood sane")))

      . assert:
          _ == ( (true, false, false, List(t"/src/hamlet/hamlet.scala")),
                 (true, true, true, List(t"/src/hamlet/hamlet.scala")) )

      test(m"a module is ready once what it needs is built, and is told what its build was"):
        import probates.cancelProbate
        import stdios.muteStdio
        import threads.platformThreads

        project(Nil): (root, environment) =>
          given Environment = environment
          val hamlet: Text = t"$root/src/hamlet/hamlet.scala"

          def asked(): Optional[Configuring.Configuration] = Configuring.of(hamlet)
          val before: Optional[Configuring.Configuration] = asked()

          val alone: Boolean =
            Configuring.of(t"$root/src/yorick/yorick.scala").lay(false)(_.ready)

          // Yorick's step, as Hamlet is compiled against it before it is built: the link to
          // what will be made of it, which is not there.
          val place: Int =
            before.lay(-1)(_.classpath.stdlib.indexWhere(_.ends(t"/plays/yorick/classes")))

          def yorick(told: Optional[Configuring.Configuration]): Optional[Text] =
            told.let: told =>
              if place < 0 then Unset else told.classpath.stdlib(place)

          val unmade: Boolean = yorick(before).lay(false)(!Disk.exists(_))

          val built: Boolean = supervised:
            val asking: Builds.Asking =
              Builds.ask(Building.root(root), List(t"plays/hamlet"), Unset, Nil, false)

            Building.unattended(root, 80, asking) == Exit.Ok

          // The build's sampler ends within a second of the build, and is waited for, so
          // that it is not a thread the suite is found to have left.
          Caching.settled(60000L)
          Leftovers.threads(5000L)
          val after: Optional[Configuring.Configuration] = asked()

          // What the build gave the compiler, which it wrote beside what the step made: its
          // options, then where to write, then what to compile against. The macros' manifest
          // is what a configuration leaves out.
          val written: List[Text] =
            before.let { told => Disk.text(t"${Disk.parent(told.output)}/options") }.or(t"")
            . cut(t"\n").filter(_ != t"")

          val options: List[Text] =
            List.from(written.stdlib.takeWhile(_ != t"-d"))
            . filter(!_.starts(t"-Xmacro-settings:build.manifest="))

          val against: List[Text] =
            List.from(written.stdlib.dropWhile(_ != t"-classpath").drop(1)).bind(_.cut(t":"))

          // After, it is what the build made, and no link.
          ( before.lay(true)(_.ready), before.lay(Nil)(_.needs), before.lay(false)(_.unbuilt),
            after.lay(true)(_.unbuilt), after.lay(Nil)(Counselling.targets(_)),
            alone, built, after.lay(false)(_.ready),
            after.lay(false)(_.options == options),
            after.lay(false)(_.classpath == against) && !against.nil,
            unmade,
            yorick(after).lay(false) { made => Disk.aim(made).absent && Disk.exists(made) },
            after.lay(false) { told => Disk.exists(told.output) },
            before.let(_.output) != after.let(_.output),
            before.let(_.stamp) != after.let(_.stamp) )

      . assert: result =>
          result == ( false, List(t"plays/yorick"), true, false, List(t"plays/hamlet"), true, true,
                      true, true, true, true, true, true, true, true )

      // The service, with a build which is only said to be begun: how many were, whether
      // the last is still being carried out, and what it is said that a build would read.
      class Quiet(release: Text) extends Counselling.Counsellor(release):
        val begun: juca.AtomicInteger = juca.AtomicInteger(0)
        val carrying: juca.AtomicBoolean = juca.AtomicBoolean(true)
        val reading: juca.AtomicReference[Text] = juca.AtomicReference(t"as it was")
        val built: juca.AtomicReference[Text] = juca.AtomicReference(t"")
        val stopped: juca.AtomicInteger = juca.AtomicInteger(0)

        override protected def scanning: Long = 0L
        override protected def state(path: Text): Text = reading.get().nn
        override protected def whole(path: Text): Text = reading.get().nn

        override protected def begin(found: Configuring.Configuration, modules: List[Text])
        :   Counselling.Begun =

          begun.incrementAndGet()
          built.set(modules.join(t" "))
          carrying.set(true)

          new Counselling.Begun:
            def token: Text = t"fury/launch-${begun.get()}"
            def title: Text = t"Building for ${found.module}"
            def running: Boolean = carrying.get()
            def permille: Optional[Int] = 250
            def stage: Text = t"plays/yorick"

            def stop(): Unit =
              stopped.incrementAndGet()
              carrying.set(false)

      test(m"asked by a front, the service says a source's configuration and then answers"):
        import probates.cancelProbate

        project(Nil): (root, _) =>
          val (near, far) = pyrocosm.Liaison.pair()
          val service: Counselling.Counsellor = Quiet(t"1.2.3")

          // What the service says next, which is not that its link is alive, nor how far a
          // build has got.
          def next(): Optional[pyrocosm.Counsel] = far.receive() match
            case pyrocosm.Liaison.Parcel(pyrocosm.Counsel.Beat(_), _, _)     => next()
            case pyrocosm.Liaison.Parcel(_: pyrocosm.Counsel.Activity, _, _) => next()
            case pyrocosm.Liaison.Parcel(message, _, _)                      => message
            case _                                                           => Unset

          def ask(id: Text, source: Text): Unit =
            far.post
              ( pyrocosm.Counsel.Ask
                  ( id, pyrocosm.Counsels.configuration, t"otter", t"$root/$source", 1, Unset,
                    100, Unset ) )

            . unit

          val heard: List[Optional[pyrocosm.Counsel]] = supervised:
            val conversing = async(service.converse(near))
            val registered: Optional[pyrocosm.Counsel] = next()
            ask(t"otter/1", t"src/hamlet/hamlet.scala")
            val said: Optional[pyrocosm.Counsel] = next()
            val answered: Optional[pyrocosm.Counsel] = next()
            ask(t"otter/2", t"src/claudius/claudius.scala")
            val refused: Optional[pyrocosm.Counsel] = next()
            far.close()
            safely(conversing.await(5.0*Second))
            List(registered, said, answered, refused)

          // The thread which watches for a change ends within a second of the link.
          Leftovers.threads(5000L)

          heard.map:
            case pyrocosm.Counsel.Register(tool, _, _, interests) =>
              t"register $tool ${interests.map(_.method).join(t",")}"

            case said: pyrocosm.Counsel.Configured =>
              val ready: Text = if said.ready then t"ready" else t"wanting"
              t"configured ${said.session} ${said.module} ${said.universe} $ready"

            case pyrocosm.Counsel.Answer(id, _, _, _, _) =>
              t"answer $id"

            case pyrocosm.Counsel.Failed(id, reason, _) =>
              t"failed $id $reason"

            case _ =>
              t"-"

      . assert: result =>
          val expected: List[Text] =
            List
              ( t"register fury configuration,textDocument/didSave",
                t"configured otter plays/hamlet jvm wanting",
                t"answer otter/1", t"failed otter/2 unknown" )

          result == expected

      test(m"a build file which cannot be read is published with what is wrong, and alerted"):
        import probates.cancelProbate

        project(List(t"nonsense of no keyword", t"")): (root, _) =>
          val (near, far) = pyrocosm.Liaison.pair()
          val service: Counselling.Counsellor = Quiet(t"1.2.3")

          def next(): Optional[pyrocosm.Liaison.Parcel] = far.receive() match
            case pyrocosm.Liaison.Parcel(pyrocosm.Counsel.Beat(_), _, _) => next()
            case parcel: pyrocosm.Liaison.Parcel                         => parcel
            case _                                                       => Unset

          def ask(id: Text, session: Text): Unit =
            far.post
              ( pyrocosm.Counsel.Ask
                  ( id, pyrocosm.Counsels.configuration, session, t"$root/src/hamlet/hamlet.scala",
                    1, Unset, 100, Unset ) )

            . unit

          // The first which asks is told, and answered with nothing; asked again by the same
          // editor, nothing more is said of the file; and another editor is told as the
          // first was.
          val heard: List[Optional[pyrocosm.Liaison.Parcel]] = supervised:
            val conversing = async(service.converse(near))
            next()
            ask(t"otter/1", t"otter")
            val first: List[Optional[pyrocosm.Liaison.Parcel]] = List(next(), next(), next())
            ask(t"otter/2", t"otter")
            val second: Optional[pyrocosm.Liaison.Parcel] = next()
            ask(t"stoat/1", t"stoat")
            val third: Optional[pyrocosm.Liaison.Parcel] = next()
            far.close()
            safely(conversing.await(5.0*Second))
            first + List(second, third)

          Leftovers.threads(5000L)

          heard.map: parcel =>
            parcel.let(_.message) match
              case pyrocosm.Counsel.Publish(session, path, _, version, digest, _) =>
                val findings: Int =
                  parcel.let(_.payload).let(pyrocosm.Counsels.findings(_)).lay(0): slice =>
                    slice.findings.count(_.gravity == pyrocosm.Gravity.Error)

                val whole: Boolean = session.absent && version.absent && digest.present
                val wrong: Text = (findings > 0).toString.tt
                t"publish ${path.skip(root.length)} ${whole.toString.tt} $wrong"

              case pyrocosm.Counsel.Notice(importance, message, show) =>
                val said: Boolean = message.starts(t"Fury cannot build from $root/build.tel")
                t"notice $importance ${show.toString.tt} ${said.toString.tt}"

              case pyrocosm.Counsel.Failed(id, reason, _) =>
                t"failed $id $reason"

              case _ =>
                t"-"

      . assert: result =>
          val expected: List[Text] =
            List
              ( t"publish /build.tel true true", t"notice error true true",
                t"failed otter/1 unknown", t"failed otter/2 unknown",
                t"publish /build.tel true true" )

          result == expected

      test(m"what is wrong with a build file is said as where it is and what it is"):
        val problem: pyrocosm.Block.Diagnostic =
          pyrocosm.Block.Diagnostic
            ( pyrocosm.Tone.Failure, pyrocosm.Block.Location(t"/elsinore/build.tel", 114, 5),
              List(pyrocosm.Block.Paragraph(pyrocosm.Inline.text(t"scalac has no such flag"))) )

        val found: pyrocosm.Finding = Counselling.finding(problem)

        ( found.gravity, found.message, found.line, found.column,
          Counselling.alert(t"/elsinore/build.tel", List(found, found)),
          Counselling.alert(t"/elsinore/build.tel", Nil).absent )

      . assert: result =>
          val alert: Text =
            t"Fury cannot build from /elsinore/build.tel:114: scalac has no such flag (and 1 more)"

          result == (pyrocosm.Gravity.Error, t"scalac has no such flag", 114, 5, alert, true)

      test(m"a module which is not ready is built once, and again when what it needs is written"):
        import probates.cancelProbate

        project(Nil): (root, _) =>
          val (near, far) = pyrocosm.Liaison.pair()
          val service: Quiet = Quiet(t"1.2.3")

          // What the service says next which is neither that its link is alive, nor a
          // configuration, nor an answer: that configurations are to be asked for again.
          def refreshed(): Boolean = far.receive() match
            case pyrocosm.Liaison.Parcel(_: pyrocosm.Counsel.Refresh, _, _) => true
            case pyrocosm.Liaison.Parcel(_, _, _)                           => refreshed()
            case _                                                          => false

          // Hamlet is asked about, and the service has answered by the time this returns.
          def ask(id: Text): Int =
            far.post
              ( pyrocosm.Counsel.Ask
                  ( id, pyrocosm.Counsels.configuration, t"otter",
                    t"$root/src/hamlet/hamlet.scala", 1, Unset, 100, Unset ) )

            def answered(): Unit = far.receive() match
              case pyrocosm.Liaison.Parcel(_: pyrocosm.Counsel.Answer, _, _) => ()
              case pyrocosm.Liaison.Parcel(_, _, _)                          => answered()
              case _                                                         => ()

            answered()
            Thread.sleep(100)
            service.begun.get()

          val seen: List[Int | Boolean | Text] = supervised:
            val conversing = async(service.converse(near))
            val first: Int = ask(t"otter/1")
            val needed: Text = service.built.get().nn
            val during: Int = ask(t"otter/2")
            service.carrying.set(false)
            val ended: Boolean = refreshed()
            val failed: Int = ask(t"otter/3")
            service.reading.set(t"as it is now")
            val written: Boolean = refreshed()
            val again: Int = ask(t"otter/4")
            far.close()
            safely(conversing.await(5.0*Second))
            List(first, needed, during, ended, failed, written, again)

          Leftovers.threads(5000L)
          seen

      . assert(_ == List(1, t"plays/yorick", 1, true, 1, true, 2))

      test(m"a build which is begun is said to the front as it is carried out, and when it is over"):
        import probates.cancelProbate

        project(Nil): (root, _) =>
          val (near, far) = pyrocosm.Liaison.pair()
          val service: Quiet = Quiet(t"1.2.3")

          // What the service says next of work which is under way.
          def said(): Optional[pyrocosm.Counsel.Activity] = far.receive() match
            case pyrocosm.Liaison.Parcel(activity: pyrocosm.Counsel.Activity, _, _) => activity
            case pyrocosm.Liaison.Parcel(_, _, _)                                   => said()
            case _                                                                  => Unset

          val heard: List[Optional[pyrocosm.Counsel.Activity]] = supervised:
            val conversing = async(service.converse(near))

            far.post
              ( pyrocosm.Counsel.Ask
                  ( t"otter/1", pyrocosm.Counsels.configuration, t"otter",
                    t"$root/src/hamlet/hamlet.scala", 1, Unset, 100, Unset ) )

            val begun: Optional[pyrocosm.Counsel.Activity] = said()
            service.carrying.set(false)
            val over: Optional[pyrocosm.Counsel.Activity] = said()
            far.close()
            safely(conversing.await(5.0*Second))
            List(begun, over)

          Leftovers.threads(5000L)

          heard.map: activity =>
            activity.lay(t"-"): activity =>
              val standing: Text = if activity.done then t"over" else t"under way"
              val far: Int = activity.permille.or(-1)
              t"${activity.token}: ${activity.title}, $far, ${activity.stage}, $standing"

      . assert: said =>
          said == List
                   ( t"fury/launch-1: Building for plays/hamlet, 250, plays/yorick, under way",
                     t"fury/launch-1: Building for plays/hamlet, 1000, , over" )

      test(m"what a compiler said is kept as one word, and read again for a build elsewhere"):
        val notices: List[Compiler.Notice] =
          List
            ( Compiler.Notice
                ( Compiler.Importance.Error, t"/denmark/src/hamlet/hamlet.scala",
                  t"value nothing is not a member of Int",
                  Span.line(Ordinal.zerary(5), Ordinal.zerary(19), 19), t"**nothing**" ),
              Compiler.Notice
                ( Compiler.Importance.Warning, t"/elsewhere/ghost.scala", t"two\nlines", Unset ) )

        val word: Text = Caching.noted(notices, t"/denmark")

        val read: Optional[List[Text]] = Caching.notices(word, t"/norway").let: notices =>
          notices.map: notice =>
            val line: Int = notice.span.let(_.startLine).let(_.n1).or(0)
            t"${notice.file}|${notice.message}|$line|${notice.markup.or(t"")}"

        val found: Optional[pyrocosm.Finding] = notices match
          case notice :: _ => Counselling.finding(notice)
          case _           => Unset

        ( word.contains(t" ") || word.contains(t"\n"), read,
          Caching.notices(Caching.noted(Nil, t"/denmark"), t"/norway"),
          Caching.notices(t"not a word", t"/norway").absent,
          found.let(_.gravity), found.let(_.line), found.let(_.column), found.let(_.endLine),
          found.let(_.endColumn) )

      . assert: result =>
          val read: Optional[List[Text]] =
            List
              ( t"/norway/src/hamlet/hamlet.scala|value nothing is not a member of Int|6|**nothing**",
                t"/elsewhere/ghost.scala|two\nlines|0|" )

          val nothing: Optional[List[Compiler.Notice]] = Nil

          val gravity: Optional[pyrocosm.Gravity] = pyrocosm.Gravity.Error
          def place(ordinal: Int): Optional[Int] = ordinal

          result == (false, read, nothing, true, gravity, place(6), place(20), place(6), place(39))

      test(m"a build tells its watch what a compiler said, and says it again of a step it kept"):
        import probates.cancelProbate
        import stdios.muteStdio
        import threads.platformThreads

        project(Nil): (root, environment) =>
          given Environment = environment
          val yorick: Text = t"$root/src/yorick/yorick.scala"

          // A match which is not of every case is compiled, and something is said of it.
          write
            ( yorick,
              t"""package elsinore

object Yorick:
  def jest(skull: Option[Int]): Int = skull match
    case Some(wit) => wit
""" )

          def built()(using Monitor): Optional[Builds.Heard] =
            val asking: Builds.Asking =
              Builds.ask(Building.root(root), List(t"plays/yorick"), Unset, Nil, false)

            Building.unattended(root, 80, asking)

            asking.watches match
              case watch :: _ => watch.heard(t"plays/yorick")
              case _          => Unset

          val heard: (Optional[Builds.Heard], Optional[Builds.Heard]) = supervised:
            val first: Optional[Builds.Heard] = built()
            (first, built())

          Caching.settled(60000L)
          Leftovers.threads(5000L)
          val digest: Optional[Text] = Disk.data(yorick).let(pyrocosm.Digests.of(_))
          val sources: Optional[List[(Text, Text)]] = digest.let { digest => List((yorick, digest)) }

          // What was said, and of which file: the compiler's count of what it said is of none.
          def said(heard: Optional[Builds.Heard]): List[Text] =
            heard.lay(Nil)(_.notices.map { notice => t"${notice.file}: ${notice.message}" })

          ( heard(0).let(_.sources) == sources, !said(heard(0)).nil,
            heard(0).lay(false)(_.notices.exists(_.file == yorick)),
            heard(1).let(_.sources) == sources, said(heard(1)) == said(heard(0)) )

      . assert(_ == (true, true, true, true, true))

      test(m"a source which is saved has its module built once, and again when it is saved anew"):
        import probates.cancelProbate

        project(Nil): (root, _) =>
          val (near, far) = pyrocosm.Liaison.pair()
          val service: Quiet = Quiet(t"1.2.3")

          def until(condition: => Boolean, attempts: Int = 100): Unit =
            if attempts > 0 && !condition then
              Thread.sleep(50)
              until(condition, attempts - 1)

          // Yorick needs nothing, so is ready whatever has been built.
          def save(): Unit =
            far.post(pyrocosm.Counsel.Saved(t"otter", t"$root/src/yorick/yorick.scala", 1, t"-"))
            . unit

          val seen: List[Int | Text] = supervised:
            val conversing = async(service.converse(near))
            far.receive()
            save()
            until(service.begun.get() == 1)
            val first: Int = service.begun.get()
            val module: Text = service.built.get().nn
            save()
            Thread.sleep(500)
            val same: Int = service.begun.get() + service.stopped.get()
            service.reading.set(t"as it is now")
            save()
            until(service.begun.get() == 2)
            val anew: Int = service.begun.get()
            val stopped: Int = service.stopped.get()
            service.carrying.set(false)
            save()
            Thread.sleep(500)
            val over: Int = service.begun.get()
            far.close()
            safely(conversing.await(5.0*Second))
            List(first, module, same, anew, stopped, over)

          Leftovers.threads(5000L)
          seen

      . assert(_ == List(1, t"plays/yorick", 1, 2, 1, 2))

      test(m"what a compiler said of a source is published when it is open, and when it is opened"):
        import probates.cancelProbate

        project(Nil): (root, _) =>
          val (near, far) = pyrocosm.Liaison.pair()
          val service: Quiet = Quiet(t"1.2.3")
          val yorick: Text = t"$root/src/yorick/yorick.scala"
          val hamlet: Text = t"$root/src/hamlet/hamlet.scala"

          def watch(): Builds.Watch =
            val steps: Dag[Text] = unsafely(Dag(Set(t"plays/yorick")) { step => Set[Text]() })
            Builds.open(t"plays/yorick", root, steps, Map(t"plays/yorick" -> 1.0))

          def notice(file: Text): Compiler.Notice =
            Compiler.Notice
              ( Compiler.Importance.Warning, file, t"alas",
                Span.line(Ordinal.zerary(2), Ordinal.zerary(4), 4) )

          def open(file: Text): Unit =
            far.post
              ( pyrocosm.Counsel.Opened(t"otter", file, t"scala", 1, Unset),
                pyrocosm.Counsels.payload(t"package elsinore\n") )

            . unit

          // What is published next: of which source, of which text, and how many findings.
          def published(): Text = far.receive() match
            case pyrocosm.Liaison.Parcel(said: pyrocosm.Counsel.Publish, payload, _) =>
              val count: Int =
                payload.let(pyrocosm.Counsels.findings(_)).lay(-1)(_.findings.count { _ => true })

              val session: Text = said.session.or(t"every session")
              val file: Text = said.path.skip(root.length + 1)
              t"$file ${said.grade} ${said.digest.or(t"-")} $count, $session"

            case pyrocosm.Liaison.Parcel(_, _, _) =>
              published()

            case _ =>
              t"-"

          val seen: List[Text] = supervised:
            val conversing = async(service.converse(near))
            far.receive()
            open(yorick)
            val first: Builds.Watch = watch()

            first.hear
              ( t"plays/yorick",
                Builds.Heard
                  ( List((yorick, t"alpha"), (hamlet, t"beta")),
                    List(notice(yorick), notice(hamlet), notice(hamlet)) ) )

            first.close(Builds.built)
            val open1: Text = published()
            open(hamlet)
            val later: Text = published()
            val second: Builds.Watch = watch()

            second.hear
              ( t"plays/yorick",
                Builds.Heard(List((yorick, t"gamma"), (hamlet, t"delta")), List(notice(hamlet))) )

            second.close(Builds.built)
            val none: Text = published()
            val one: Text = published()
            far.close()
            safely(conversing.await(5.0*Second))
            List(open1, later, none, one)

          Leftovers.threads(5000L)
          seen

      . assert: seen =>
          seen == List
                   ( t"src/yorick/yorick.scala Full alpha 1, every session",
                     t"src/hamlet/hamlet.scala Full beta 2, every session",
                     t"src/yorick/yorick.scala Full gamma 0, every session",
                     t"src/hamlet/hamlet.scala Full delta 1, every session" )

    suite(m"Bolt codes"):
      test(m"an absent schema is the first variant of the schema error"):
        SchemaError(SchemaError.Reason.Absent(t"none.schema.tel")).bolt.text

      . assert(_ == t"↯/f.33.12.1")

      test(m"a malformed schema carries the code of its TEL error"):
        val error = Tel.Error(Tel.Error.Reason.OddIndentation)
        SchemaError(SchemaError.Reason.Malformed(t"bad.schema.tel", error)).bolt.text

      . assert(_ == t"↯/f.33.12/s.118.1/t.1.7")

      test(m"a rejected value's diagnostic carries the code of Fury's validator"):
        val tel = misapplied.read[Tel]

        Buildfile.invalidities(tel, Schemas.build).map: (_, error) =>
          val diagnostic = Buildfile.diagnostic(error)

          (diagnostic.code.let(_.text).or(t""), message(diagnostic))

      . assert:
          _ == List:
            ( t"↯/s.118.1/t.3.10/f.33.13.8",
              t"the TEL document is invalid because a scalar value or struct failed a named " +
                t"validator: a toolchain is referred to by its name, which is in kebab-case" )

    suite(m"Exit statuses"):
      test(m"every status of Fury's own is in 32–99, and no two are the same"):
        pyrocosm.Harness.statuses(List(NoPlan, EditFailed))

      . assert(_ == Nil)

      test(m"Fury's own statuses are numbered from 32, in the order they are declared"):
        List(NoPlan, EditFailed).map(_.code)

      . assert(_ == List(32, 33))

    suite(m"Where Fury keeps what it makes"):
      test(m"what can be made again is beneath the cache directory the environment names"):
        given Environment = name => if name == t"XDG_CACHE_HOME" then t"/elsinore/cache" else Unset

        val cached: List[Text] = List(Caching.store, Caching.worked, Fetching.store)
        cached + List(Construction.store, Construction.scripts)

      . assert:
          _ == List
                ( t"/elsinore/cache/fury/store", t"/elsinore/cache/fury/classes",
                  t"/elsinore/cache/fury/fetch", t"/elsinore/cache/fury/build",
                  t"/elsinore/cache/fury/scripts" )

      test(m"what cannot be made again is beneath Fury's state directory, by its names"):
        import environments.javaBaseEnvironment
        import systems.javaBaseSystem

        val state: Text = Xdg.stateHome[Path on Linux].encode

        List(Telemetry.kept(t"schedule"), Telemetry.kept(t"model", t"yorick.tsv")).map: file =>
          file.sub(state, t"<state>")

      . assert(_ == List(t"<state>/fury/schedule", t"<state>/fury/model/yorick.tsv"))

    suite(m"Ports"):
      test(m"the port work is taken on is Pyrocosm's for it, and a setting its service declares"):
        ( Farm.service.port, Handoff.port, Farm.service.portKeyword,
          Farm.service.declared.map(_.name), Fury.serviceSettings.map(_.name) )

      . assert:
          _ == ( pyrocosm.Ports.furyWork, pyrocosm.Ports.furyWork, t"workPort",
                 List(t"workPort", t"capability"),
                 List(t"workPort", t"capability", t"mcpPort") )

      test(m"the port the MCP server is served on is a setting its service declares"):
        (McpServer.service.portKeyword, McpServer.service.declared.map(_.name))

      . assert(_ == (t"mcpPort", List(t"mcpPort")))

      test(m"a daemon takes the work of other machines only where `listen` asks it to"):
        (Farm.service.always, Farm.service.keyword)

      . assert(_ == (false, t"listen"))

    suite(m"What the suite leaves behind"):
      test(m"a thread of Fury's which is still running is named"):
        val going = Atomic(true)
        val idle: Runnable = () => while going() do Thread.sleep(10)
        val thread = Thread(idle, "fury-test-lingerer")
        thread.start()

        try Leftovers.threads(0L)
        finally
          going() = false
          thread.join()

      . assert(_ == List(t"fury-test-lingerer"))

      test(m"no thread the suite started is still running when it ends"):
        Leftovers.threads()

      . assert(_ == Nil)

// What a suite started and did not end: a thread of Fury's which was not running when the
// suite began and is running after it, which a long-lived JVM (that of whatever runs the
// suites of many projects, one after another) would keep for as long as it lived. A thread
// is Fury's by its name, which for a task is where in Fury's sources it was started, or what
// was called from there: nothing else can be said to be the suite's in a JVM which is doing
// other work at the same time. Soundness does not list a JVM's threads, so the JVM is asked.
object Leftovers:
  private def fury(): List[(Long, Text)] = List.build: found =>
    Thread.getAllStackTraces.nn.keySet.nn.forEach: thread =>
      val name: Text = thread.nn.getName.nn.tt
      if thread.nn.isAlive && name.lower.contains(t"fury") then found.add((thread.nn.threadId, name))

  private lazy val before: List[Long] = fury().map(_(0))

  // Called as each suite begins: the first call is what is remembered.
  def begin(): Unit = if before.nil then ()

  // The names of the threads which are left, once every file the cache owes has been
  // written, and each thread which is ending has had `millis` to end in.
  def threads(millis: Long = 20000L): List[Text] =
    Caching.settled(60000L)
    val limit: Long = java.lang.System.currentTimeMillis + millis
    def left(): List[Text] = fury().filter { (id, _) => !before.has(id) }.map(_(1))

    while !left().nil && java.lang.System.currentTimeMillis < limit do Thread.sleep(50)
    left()
