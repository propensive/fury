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

import codepages.utf8Codepage
import errorDiagnostics.emptyDiagnostics
import parsing.trackPositions
import proscenium.List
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
    type Texts = scala.List[Text]
    var seen: scala.collection.immutable.Set[(Text, Text)] = scala.collection.immutable.Set()

    def struct(schema: Tels, fieldType: Tels.Type): Option[(Text, Tels.Struct)] = fieldType match
      case struct: Tels.Struct =>
        Some((t"", struct))

      case Tels.Reference(name) =>
        schema.records.to[List].stdlib.find(_.name == name).map: record =>
          (name, Tels.Struct(record.members, record.validators))

      case _ =>
        None

    def fields(struct: Tels.Struct): scala.List[Tels.Field] =
      struct.members.to[List].stdlib.collect { case field: Tels.Field => field }

    def compare(path: Text, left: Tels.Struct, right: Tels.Struct): Texts =
      val model = fields(left)
      val schema = fields(right)
      val modelKeywords: Text = model.map(_.keyword.s).mkString(" ").tt
      val schemaKeywords: Text = schema.map(_.keyword.s).mkString(" ").tt

      if modelKeywords != schemaKeywords
      then scala.List(t"$path: the model has $modelKeywords, the schema $schemaKeywords")
      else model.zip(schema).flatMap: (model, schema) =>
        val here = t"$path/${model.keyword}"

        val repeats: Texts =
          if (model.repeatable == Tels.Polarity.Loose) == (schema.repeatable == Tels.Polarity.Loose)
          then scala.Nil
          else scala.List(t"$here: repeatable in one alone")

        val nested: Texts =
          (struct(derived, model.fieldType), struct(written, schema.fieldType)) match
            case (Some((left, modelStruct)), Some((right, schemaStruct))) =>
              if left != t"" && seen.contains((left, right)) then scala.Nil else
                seen = seen + ((left, right))
                compare(here, modelStruct, schemaStruct)

            case (None, None) => scala.Nil
            case _            => scala.List(t"$here: a record in one alone")

        repeats ++ nested

    List.from(compare(t"", derived.document, written.document))

  private def document(name: Text): Tel =
    Resources.text(t"specimens/$name").or(abort(SchemaError(SchemaError.Reason.Absent(name))))
    . read[Tel]

  private val milestone: Text = List(
    t"tel 1.0",
    t"",
    t"command build",
    t"  build lira/lira",
    t"",
    t"toolchain tools",
    t"  tool scalac",
    t"    version 3.9",
    t"    set encoding UTF-8",
    t"  tool javac",
    t"",
    t"project lira",
    t"  apply tools",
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
  // a distributed compiler, child toolchains which are deltas, a constituent the build builds, a
  // generator, artifacts, an option, and commands which build, select and run.
  private val broad: Text = List(
    t"tel 1.0",
    t"",
    t"command link",
    t"  build example/app",
    t"    artifact fast",
    t"    set speed quick",
    t"",
    t"command test",
    t"  arg only *",
    t"  run example/test $$only",
    t"",
    t"toolchain tools",
    t"  tool scalac example.com/compiler 1.7",
    t"    version 3.11",
    t"    flag explicit-nulls",
    t"    flag experimental",
    t"    set max-inlines 32",
    t"    set language experimental.modularity",
    t"    edge sjsir",
    t"      component scala-js 1.22",
    t"",
    t"  tool entities example.com/entities",
    t"  tool docker",
    t"",
    t"  toolchain strict",
    t"    tool scalac",
    t"      unflag experimental",
    t"      edge jvm",
    t"        component style",
    t"          module example/plugin",
    t"",
    t"project example",
    t"  apply tools/strict",
    t"  host adoptium.net jdk-25",
    t"",
    t"  module core",
    t"    source src/core/*.scala",
    t"    generate entities",
    t"    presume command git",
    t"    universe sjsir",
    t"    universe nir",
    t"",
    t"  module app",
    t"    source src/app/*.scala",
    t"    include core",
    t"    artifact fast js-app",
    t"      set main-class example.Main",
    t"    artifact linux native-exe/x86_64-linux-gnu",
    t"    option speed",
    t"      case quick",
    t"      case thorough",
    t"        tool scalac",
    t"          unflag explicit-nulls",
    t"",
    t"  module plugin",
    t"    source src/plugin/*.scala",
    t"    apply tools",
    t"",
    t"  module image",
    t"    assemble app",
    t"      path app.js",
    t"    artifact image wasi-oci image.tar",
    t"",
    t"  module test",
    t"    source src/test/*.scala",
    t"    include core",
    t"    tool scalac",
    t"      flag cc-new",
    t"").join(t"\n")

  // `broad` with one passage replaced, which must be there to replace.
  private def changed(passage: Text, replacement: Text): Text =
    if !broad.contains(passage) then abort(SchemaError(SchemaError.Reason.Absent(passage)))
    broad.sub(passage, replacement)

  // What the lint finds in a build file, as each finding's code and place.
  private def found(source: Text): scala.List[(Text, Text)] =
    Buildfile.examine(source, t"build.tel").findings.stdlib.map: finding =>
      (finding.code.let(_.text).or(t""), finding.location.let(_.text).or(t""))

  private def tones(source: Text): scala.List[pyrocosm.Tone] =
    Buildfile.examine(source, t"build.tel").findings.stdlib.map(_.tone)

  // A toolchain reference may not be capitalized.
  private val misapplied: Text = List(
    t"tel 1.0",
    t"",
    t"project lira",
    t"  apply Tools",
    t"",
    t"  module lira",
    t"    source src/core/*.scala",
    t"").join(t"\n")

  def run(): Unit =
    suite(m"Shipped schemas"):
      List(t"build", t"tool", t"guarantees", t"local", t"lock", t"registry").each: name =>
        test(m"$name.schema.tel reconstructs and passes the validity battery"):
          Schemas.load(t"$name.schema.tel")

        . assert(_ => true)

    suite(m"Specimens against their schemas"):
      test(m"build.tel validates against build.schema.tel"):
        Buildfile.invalidities(document(t"build.tel"), Schemas.build)

      . assert(_.isEmpty)

      test(m"local.tel validates against local.schema.tel"):
        Buildfile.invalidities(document(t"local.tel"), Schemas.load(t"local.schema.tel"))

      . assert(_.isEmpty)

      test(m"scalac.tool.tel validates against tool.schema.tel"):
        Buildfile.invalidities(document(t"scalac.tool.tel"), Schemas.load(t"tool.schema.tel"))

      . assert(_.isEmpty)

    suite(m"The build schema's lineage"):
      test(m"the specimen build file names the schema fury reads"):
        specimen(t"build.tel").cut(t"\n").stdlib.head

      . assert(_ == t"tel 1.0 ${Schemas.signature}")

      test(m"at least one schema has been published"):
        Schemas.published.stdlib.length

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
        val source = t"tel 1.0\n\nproject lira\n  apply Tools\n\n  module lira\n    sauce src\n"
        val (build, problems) = Buildfile.parse(source, t"build.tel")
        (build.present, places(problems), codes(problems))

      . assert:
          _ == ( false,
                 t"build.tel:4:9 build.tel:7:11",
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
        Buildfile.parse(source, t"build.tel", Schemas.build, List(richer))(1).stdlib.length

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
        decoded(document(t"build.tel")).project.stdlib.map(_.module.stdlib.length)

      . assert(_ == scala.List(10))

      test(m"a module's own tool block is a delta, with what it adds and what it takes away"):
        val build = decoded(document(t"build.tel"))
        val module = build.project.stdlib.flatMap(_.module.stdlib).find(_.name == t"fork-test")

        module.map(_.tool.stdlib).getOrElse(scala.Nil).map: tool =>
          (tool.name, tool.unflag.stdlib, tool.set.stdlib.map { setting => setting.key })

      . assert(_ == scala.List((t"scalac", scala.List(t"experimental"), scala.List(t"encoding"))))

      test(m"a dependency may be provided, and is otherwise not"):
        val build = decoded(document(t"build.tel"))
        val core = build.project.stdlib.flatMap(_.module.stdlib).find(_.name == t"core")

        core.map(_.include.stdlib).getOrElse(scala.Nil).filter(_.provided).map(_.module)

      . assert(_ == scala.List(t"soundness.dev/compiler-api"))

      test(m"a constituent built by the build names its module, and has its own settings"):
        val build = decoded(document(t"build.tel"))

        for
          toolchain <- build.toolchain.stdlib
          child     <- toolchain.toolchain.stdlib
          tool      <- child.tool.stdlib
          edge      <- tool.edge.stdlib
          component <- edge.component.stdlib
        yield (component.name, component.module.or(t""), component.set.stdlib.map(_.value))

      . assert(_ == scala.List((t"style", t"example/style", scala.List(t"100"))))

      test(m"artifact names, types and filenames are read positionally"):
        val build = decoded(document(t"build.tel"))
        val app = build.project.stdlib.flatMap(_.module.stdlib).find(_.name == t"app")

        app.map: module =>
          module.artifact.stdlib.map: artifact =>
            (artifact.name, artifact.`type`, artifact.filename)

      . assert:
          _ == Some(scala.List(
            (t"linux-x86", t"native-exe/x86_64-linux-gnu", t"example"),
            (t"linux-arm", t"native-exe/aarch64-linux-gnu", t"example"),
            (t"windows-x86", t"native-exe/x86_64-windows-msvc", t"example.exe"),
            (t"macos-arm", t"native-exe/aarch64-apple-darwin", t"example")))

      test(m"a declared argument is read with its default"):
        val build = decoded(document(t"build.tel"))
        val command = build.command.stdlib.find(_.name == t"test")
        command.map(_.arg.stdlib.map(declared))

      . assert(_ == Some(scala.List((t"only", t"*"))))

    suite(m"The lint"):
      test(m"a small build validates and lints clean"):
        val tel = milestone.read[Tel]
        val violations = Buildfile.invalidities(tel, Schemas.build)
        (violations.isEmpty, Lint(decoded(tel)).stdlib.map(_.message))

      . assert(_ == (true, scala.Nil))

      test(m"a build of many universes, toolchains and artifacts lints clean"):
        found(broad)

      . assert(_ == scala.Nil)

      test(m"the specimen build file invents a flag and two settings, and nothing else is found"):
        found(specimen(t"build.tel")).map(_(0))

      . assert(_ == scala.List(t"↯/f.35.6.6", t"↯/f.35.6.4", t"↯/f.35.6.6"))

      test(m"a finding is a diagnostic at its line, from the keyword to the end of its atoms"):
        val source = changed(t"      flag cc-new", t"      flag cc-newer")
        val examined = Buildfile.examine(source, t"build.tel")

        examined.findings.stdlib.map: finding =>
          val notes = finding.excerpt.stdlib.collect:
            case code: pyrocosm.Block.Code => code.notes.stdlib.map { note => (note.start, note.end) }

          (finding.tone, finding.location.let(_.text).or(t""), message(finding), notes.flatten)

      . assert:
          _ == scala.List:
            ( pyrocosm.Tone.Failure,
              t"build.tel:68:7",
              t"project example: module test: tool scalac: flag cc-newer: scalac has no such flag",
              scala.List((6, 19)) )

      test(m"a flag, a setting or an edge which a built-in tool does not have is an error"):
        val flag = found(changed(t"      flag cc-new", t"      flag hasty"))
        val setting = found(changed(t"    set max-inlines 32", t"    set inlines 32"))
        val edge = found(changed(t"    edge sjsir", t"    edge llvm"))
        (flag, setting, edge)

      . assert:
          _ == ( scala.List((t"↯/f.35.6.4", t"build.tel:68:7")),
                 scala.List((t"↯/f.35.6.6", t"build.tel:17:5")),
                 scala.List((t"↯/f.35.6.8", t"build.tel:19:5")) )

      test(m"a tool which is neither built in nor given by a module is an error"):
        found(changed(t"  tool entities example.com/entities", t"  tool entities"))

      . assert(_ == scala.List((t"↯/f.35.6.1", t"build.tel:22:3")))

      test(m"an unflag of a flag which is not set is a warning, and in a root toolchain too"):
        val unset = changed(t"      unflag experimental", t"      unflag cc-new")
        val root = changed(t"    flag experimental", t"    unflag experimental")
        (tones(unset), found(unset), found(root).map(_(0)))

      . assert:
          _ == ( scala.List(pyrocosm.Tone.Warning),
                 scala.List((t"↯/f.35.6.10", t"build.tel:27:7")),
                 scala.List(t"↯/f.35.6.9", t"↯/f.35.6.10") )

      test(m"a constituent built from a module the build does not have is an error"):
        found(changed(t"          module example/plugin", t"          module example/plugins"))

      . assert(_ == scala.List((t"↯/f.35.6.11", t"build.tel:30:11")))

      test(m"a toolchain which is not declared cannot be applied"):
        val project = found(changed(t"  apply tools/strict", t"  apply tools/lax"))
        val module = found(changed(t"    apply tools", t"    apply tool"))
        (project.take(1), module)

      . assert:
          _ == ( scala.List((t"↯/f.35.7.2", t"build.tel:33:3")),
                 scala.List((t"↯/f.35.8.14", t"build.tel:57:5")) )

      test(m"a universe, an application type or a presumption kind the registry lacks is an error"):
        val universe = found(changed(t"    universe nir", t"    universe llvm"))
        val family = found(changed(t"artifact fast js-app", t"artifact fast js-bundle"))
        val bare = found(changed(t"native-exe/x86_64-linux-gnu", t"native-exe"))
        val kind = found(changed(t"    presume command git", t"    presume mood good"))
        (universe, family, bare, kind)

      . assert:
          _ == ( scala.List((t"↯/f.35.8.1", t"build.tel:41:5")),
                 scala.List((t"↯/f.35.8.16", t"build.tel:46:5")),
                 scala.List((t"↯/f.35.8.16", t"build.tel:48:5")),
                 scala.List((t"↯/f.35.8.19", t"build.tel:39:5")) )

      test(m"a generator must be a tool of the toolchain its module applies"):
        found(changed(t"    generate entities", t"    generate tables"))

      . assert(_ == scala.List((t"↯/f.35.8.18", t"build.tel:38:5")))

      test(m"what a command builds, runs or selects must be declared"):
        val module = found(changed(t"  build example/app", t"  build example/apps"))
        val selected = t"  build example/app\n    artifact fast"
        val artifact = found(changed(selected, t"  build example/app\n    artifact quick"))
        val unselected = found(changed(selected, t"  build example/app"))
        val argument = found(changed(t"  run example/test $$only", t"  run example/test $$some"))
        val selection = found(changed(t"    set speed quick", t"    set speed slow"))
        (module, artifact, unselected, argument, selection)

      . assert:
          _ == ( scala.List((t"↯/f.35.4.11", t"build.tel:4:3")),
                 scala.List((t"↯/f.35.4.8", t"build.tel:5:5")),
                 scala.List((t"↯/f.35.4.9", t"build.tel:4:3")),
                 scala.List((t"↯/f.35.4.10", t"build.tel:10:3")),
                 scala.List((t"↯/f.35.4.7", t"build.tel:6:5")) )

      test(m"a module, an artifact or a universe may be declared once"):
        val module = found(changed(t"  module image", t"  module app"))
        val artifact = found(changed(t"artifact linux", t"artifact fast"))
        val universe = found(changed(t"    universe nir", t"    universe sjsir"))
        (module.map(_(0)), artifact.map(_(0)), universe.map(_(0)))

      . assert:
          _ == ( scala.List(t"↯/f.35.8.13"),
                 scala.List(t"↯/f.35.8.17"),
                 scala.List(t"↯/f.35.8.20") )

      test(m"a module which assembles one the build does not have is an error"):
        found(changed(t"    assemble app", t"    assemble apps"))

      . assert(_ == scala.List((t"↯/f.35.8.15", t"build.tel:60:5")))

      test(m"an extraction into a source glob is a feedback loop"):
        Lint(decoded(feedback.read[Tel])).stdlib.filter(_.error).map(_.message)

      . assert:
          _ == scala.List:
            t"command jar: extract to dist/lira.jar matches source dist/*.jar (a feedback loop)"

      test(m"a feedback loop's finding has its code"):
        Lint(decoded(feedback.read[Tel])).stdlib.filter(_.error).map(_.code.text)

      . assert(_ == scala.List(t"↯/f.35.9"))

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
          _ == scala.List:
            ( t"↯/s.118.1/t.3.10/f.33.13.8",
              t"the TEL document is invalid because a scalar value or struct failed a named " +
                t"validator: a toolchain reference is a /-separated path of kebab-case names" )
