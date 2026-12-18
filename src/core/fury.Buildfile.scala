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

import scala.collection.immutable as sci

import soundness.*

import charsets.utf8Charset
import errorDiagnostics.emptyDiagnostics
import filesystemBackends.javaBaseFilesystem
import parsing.trackPositions
import pyrocosm.{Block, Inline, Memo, Tone}
import textSanitizers.skipSanitizer

// A project's build file, `build.tel`: found, read, checked and decoded to the model, and kept
// in the daemon's memory until the file changes.
//
// Reading has four steps, and a file is reported whole at each: every problem a step finds
// becomes a diagnostic, and the steps after it are not taken.
//
//  1. The file is parsed as TEL.
//  2. Its schema is settled. The first line of a build file may name the schema it was written
//     against, by signature (`tel 1.0 <signature>`, TEL §8.1); one which names none is taken to
//     be written against the schema this Fury reads. A signature is looked for among the
//     schemas Fury ships — the one it reads, and each earlier one it was published with
//     (`Schemas.lineage`) — and the schema found must be compatible with the one Fury reads, by
//     TEL's subtype relation (§8.2, §24.3): what a file written against it may say, this Fury
//     can read. So an older build file goes on being read by a newer Fury, and a file written
//     for a schema this Fury does not know, or cannot read, is refused with the reason.
//  3. It is validated against the schema it was written against, with Fury's validators,
//     accruing every violation rather than stopping at the first.
//  4. It is decoded to `Model.Build`, by stratiform's derivation, which reads what the model
//     has a field for: whatever a compatible schema allows beyond that is left out.
//
// Nothing is resolved and nothing is built.
object Buildfile:
  final val name: Text = t"build.tel"

  // What is wrong with a build file other than what TEL itself finds in it: ↯/f.33.14, with a
  // variant for each. A file which cannot be read is the first; the rest are of its schema.
  object Error:
    object Reason:
      given communicable: Reason is Communicable =
        case Unreadable =>
          m"it could not be read"

        case Unknown(signature) =>
          m"it is written against a schema this fury does not know, $signature"

        case Incompatible(failure) =>
          m"it is written against a schema this fury cannot read: $failure"

        case Unresolved(detail) =>
          m"the schema its first line names could not be resolved: $detail"

    enum Reason(val number: Int):
      case Unreadable                                        extends Reason(1)
      case Unknown(signature: Text)                          extends Reason(2)
      case Incompatible(failure: Tels.Subtyping.Failure)     extends Reason(3)
      case Unresolved(detail: Text)                          extends Reason(4)

  case class Error(reason: Error.Reason)(using Diagnostics)
  extends fulminate.Error(m"the build file is not usable: $reason"):
    override def bolt: fulminate.Bolt = FuryBolts(FuryBolts.core, 14, reason.number)

  // A build file as it was last read: the build it declares, when it has no problems, and the
  // problems otherwise, each a diagnostic ready to be shown.
  //
  // The findings are the lint's (`Lint`), of a build which was read: each is an error or a
  // warning, and the build they are about is there whichever they are.
  case class Reading
    ( file:     Path on Linux,
      build:    Optional[Model.Build],
      problems: List[Block.Diagnostic],
      findings: List[Block.Diagnostic] = Nil ):

    def valid: Boolean = problems.nil

  // The accrual accumulator: each violation with its focus, newest first. An `Error`, because a
  // contingency accrual must be a `Hazard`; the position-tracked parse (`trackPositions`) is
  // what lets `Tel.Type.assign` give each focus a span.
  private case class Accrued(items: sci.List[(Optional[Tel.Focus], Tel.Error)] = sci.Nil)
    ( using Diagnostics )
  extends fulminate.Error(m"${items.length} TEL errors"):
    def add(focus: Optional[Tel.Focus], error: Tel.Error): Accrued =
      Accrued((focus, error) :: items)

  // The build file at or above `directory`, found by walking up as `.git` is found, so that a
  // command works from anywhere inside a project.
  def locate(directory: Text): Optional[Path on Linux] =
    safely:
      def recur(dir: Path on Linux): Optional[Path on Linux] =
        val candidate = dir / Name[Linux](name)
        if candidate.existent() then candidate else dir.parent.let(recur(_))

      recur(directory.as[Path on Linux])

  // Every build file the daemon has read, each kept until its file changes (Pyrocosm's `Memo`:
  // one `stat` a call, and a read only when the modification time or the size differs).
  private val readings: Memo[Reading] = Memo(read(_))

  // The build file at `path`, as it is now; `Unset` when there is no such file.
  def apply(path: Path on Linux): Optional[Reading] = readings(path)

  // The build file at or above `directory`, as it is now.
  def in(directory: Text): Optional[Reading] = locate(directory).let(apply(_))

  private def read(file: Path on Linux): Reading =
    val path: Text = file.encode

    val problem: Block.Diagnostic = plain(Error(Error.Reason.Unreadable), path)
    val unreadable: Reading = Reading(file, Unset, List(problem))

    safely(file.read[Text]).lay(unreadable): source =>
      val examined = examine(source, path)
      Reading(file, examined.build, examined.problems, examined.findings)

  // A build file's text as the build it declares, or its problems; `path` is the name it is
  // given in a diagnostic.
  def parse(source: Text, path: Text): (Optional[Model.Build], List[Block.Diagnostic]) =
    parse(source, path, Schemas.build, Schemas.lineage)

  // The same, for a Fury which reads `schema` and ships the schema documents of `lineage`. A
  // shipped schema which cannot be had is a problem of every build file.
  def parse
    ( source:  Text,
      path:    Text,
      schema:  => Tels raises SchemaError,
      lineage: => List[Tel] raises SchemaError )
  :   (Optional[Model.Build], List[Block.Diagnostic]) =

    val examined = examine(source, path, schema, lineage)
    (examined.build, examined.problems)

  // A build file's text, examined: the build, or its problems; and, of a build, the lint's
  // findings.
  case class Examined
    ( build:    Optional[Model.Build],
      problems: List[Block.Diagnostic],
      findings: List[Block.Diagnostic] = Nil )

  def examine(source: Text, path: Text): Examined =
    examine(source, path, Schemas.build, Schemas.lineage)

  def examine
    ( source:  Text,
      path:    Text,
      schema:  => Tels raises SchemaError,
      lineage: => List[Tel] raises SchemaError )
  :   Examined =

    def failed(problems: List[Block.Diagnostic]): Examined = Examined(Unset, problems)

    var unparsed: Optional[Tel.Error] = Unset

    val parsed: Optional[turbulence.Document[Tel]] =
      recover:
        case error: Tel.Error =>
          unparsed = error
          Unset

      . protect(source.load[Tel])

    val unparsable: List[Block.Diagnostic] = unparsed.lay(Nil): error =>
      List(diagnostic(error, path, source, error.span))

    parsed.lay(failed(unparsable)):
      document =>
        val tel: Tel = document.root

        recover:
          case error: SchemaError => failed(List(plain(error, path)))
          case error: Error       => failed(List(headed(error, path, source)))

        . protect:
            val written: Tels = compatible(document.metadata.pragma, schema, lineage)

            invalidities(tel, written) match
              case sci.Nil =>
                // Decoding after validation finds nothing unless the model and the schema have
                // drifted apart, which the suite is there to prevent; were it to, what it finds
                // is reported as a violation is.
                var build: Optional[Model.Build] = Unset

                violations { build = Model.decode(tel) } match
                  case sci.Nil =>
                    val found = build.lay(List[Block.Diagnostic]())(findings(_, tel, path, source))
                    Examined(build, List[Block.Diagnostic](), found)

                  case errors =>
                    failed(diagnostics(errors, tel, path, source))

              case errors =>
                failed(diagnostics(errors, tel, path, source))

  // The schema a build file was written against: the one its first line names, which must be
  // one of `lineage` and one whose documents `schema` can read; or `schema` itself, when the
  // line names none.
  def compatible(pragma: Optional[Tel.Pragma], schema: Tels, lineage: List[Tel])
  :   Tels raises Error =

    pragma.lay(schema): pragma =>
      if pragma.signature.absent && pragma.reference.absent && pragma.layers.nil then schema else
        val identifier: Text = pragma.signature.or(pragma.reference.let(_.text)).or(t"")

        val written: Tels =
          mitigate:
            case error: Tel.Error =>
              Error(Error.Reason.Unresolved(error.message.text))

            case error: Bintel.Error =>
              Error(Error.Reason.Unresolved(error.message.text))

            case error: Tels.Resolution.Error => error.reason match
              case Tels.Resolution.Error.Reason.Unresolved(_, _) =>
                Error(Error.Reason.Unknown(identifier))

              case _ =>
                Error(Error.Reason.Unresolved(error.message.text))

          . protect(SchemaResolver.resolve(pragma, library = lineage).schema)

        Tels.Subtyping.check(written, schema).let: failure =>
          abort(Error(Error.Reason.Incompatible(failure)))

        written

  // Every violation of `schema` by `document`, under Fury's validators.
  def invalidities(document: Tel, schema: Tels): sci.List[(Optional[Tel.Focus], Tel.Error)] =
    violations(Tel.Type.assign(document, schema, Validators.registry))

  // Every `Tel.Error` raised by `action`, oldest first, each with the focus it was raised at:
  // the accrual boundary collects them where fail-fast would stop at the first.
  def violations(action: (Tactic[Tel.Error], Foci[Tel.Focus]) ?=> Any)
  :   sci.List[(Optional[Tel.Focus], Tel.Error)] =

    val accrued: Accrued =
      validate[Tel.Focus](Accrued()):
        case error: Tel.Error => accrual.add(prior, error)

      . protect:
          venture(action)
          ()

    accrued.items.reverse

  // A focus arrives with a keyword path and, once located against the position-tracked document,
  // the span of the compound it names; the path is given too, since a validator's rejection says
  // nothing else about which field it was.
  private def diagnostics
    ( errors: sci.List[(Optional[Tel.Focus], Tel.Error)], document: Tel, path: Text, source: Text )
  :   List[Block.Diagnostic] =

    List.from:
      errors.map: (focus, error) =>
        val located: Optional[Tel.Focus] = focus.let(_.withSpan(document))
        val span: Span = located.lay(error.span)(_.span)

        val detail: List[Block] = located.lay(Nil): (focus: Tel.Focus) =>
          val pointer: Text = focus.pointer.components.stdlib.map(_.s).mkString("/").tt
          List(Block.paragraph(t"at $pointer"))

        diagnostic(error, path, source, span).copy(detail = detail)

  // The lint's findings as diagnostics, in the order of the lines they are about: each has its
  // code and what it says, and the lines of the build file around the line it is about,
  // highlighted as TEL, with that line marked from its keyword to the end of what follows it.
  def findings(build: Model.Build, document: Tel, path: Text, source: Text)
  :   List[Block.Diagnostic] =

    val found: sci.List[Lint.Finding] = Lint(build).stdlib

    if found.isEmpty then Nil else
      val lines: List[Block.Line] = pyrocosm.TelSyntax.lines(source)

      val located: sci.List[(Int, Block.Diagnostic)] = found.map: finding =>
        val span: Span = place(document, finding.place)

        val (tone, style) =
          if finding.error then (Tone.Failure, Block.Note.Style.Erroneous)
          else (Tone.Warning, Block.Note.Style.Caution)

        val notes: List[Block.Note] = Block.Note.of(span, style).let(List(_)).or(Nil)

        val excerpt: List[Block] =
          if notes.nil then Nil else List(Block.Code.excerpt(pyrocosm.Language.Tel, lines, notes))

        val diagnostic =
          Block.Diagnostic
            ( tone,
              Block.Location.of(path, span),
              List(Block.paragraph(finding.message)),
              excerpt,
              code = finding.code )

        (span.startLine.lay(0)(_.n0), diagnostic)

      List.from(located.sortBy(_(0)).map(_(1)))

  // Where in the document a keyword path leads: the line it names, from its keyword to the end
  // of the atoms which follow the keyword on that line. A path the document has no line for —
  // one which ends at an atom written on its parent's line — is its parent's.
  private def place(document: Tel, components: sci.List[Text]): Span =
    if components.isEmpty then Span.empty else
      val pointer: Telp = Telp(List.from(components))

      document.locateKey(pointer).lay(place(document, components.init)): key =>
        val start: Int = key.column
        val keyword: Int = start + key.length.or(0)

        val end: Int = document.locate(pointer).lay(keyword): value =>
          if value.line != key.line then keyword
          else (value.column + value.length.or(0)).max(keyword)

        Span.line((key.line - 1).max(0).z, (start - 1).max(0).z, end - start)

  // A TEL error's diagnostic, coded as the error is. A value one of Fury's validators rejected
  // is TEL's error ↯/t.3.10, whose message begins with the label of Fury's own code (see
  // `Validators`): it moves from the message to the code, which carries it, as
  // `↯/s.118.1/t.3.10/f.33.13.8`.
  def diagnostic
    ( error:  Tel.Error,
      path:   Optional[Text] = Unset,
      source: Optional[Text] = Unset,
      span:   Optional[Span] = Unset )
  :   Block.Diagnostic =

    error.reason match
      case Tel.Error.Reason.ValidatorRejected(message) =>
        val (rejection, length) = fulminate.Bolt.prefix(message)
        val rest: Text = message.s.substring(length).nn.tt
        val reason = Tel.Error.Reason.ValidatorRejected(rest)
        val diagnostic = Block.Diagnostic.of(Tel.Error(reason, error.span), path, source, span)
        diagnostic.copy(code = error.bolt.carrying(rejection))

      case _ =>
        Block.Diagnostic.of(error, path, source, span)

  // An error of Fury's own about the file as a whole.
  private def plain(error: fulminate.Error, path: Text): Block.Diagnostic =
    Block.Diagnostic
      ( Tone.Failure,
        Block.Location(path),
        List(Block.Paragraph(Inline.message(error.message))),
        code = error.bolt )

  // An error about the schema the file's first line names, which is where it points.
  private def headed(error: Error, path: Text, source: Text): Block.Diagnostic =
    val span: Span = Span.lines(Prim, 1)
    val note: Optional[Block.Note] = Block.Note.of(span, Block.Note.Style.Erroneous)
    val notes: List[Block.Note] = note.let(List(_)).or(Nil)
    val lines = pyrocosm.TelSyntax.lines(source)
    val excerpt: List[Block] = List(Block.Code.excerpt(pyrocosm.Language.Tel, lines, notes))
    plain(error, path).copy(location = Block.Location(path, 1), excerpt = excerpt)
