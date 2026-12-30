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

import errorDiagnostics.emptyDiagnostics
import pyrocosm.standardRendering.given
import pyrocosm.{Block, TerminalRenderer, Tone}
import sortingAlgorithms.timsort

// What the daemon tells its MCP server (`McpServer`): each tool's answer, as an `Api` type,
// from the builds it has watched (`Builds`), the build files it has read (`Buildfile`) and
// the builds it has launched itself (`Headless`). A question which cannot be answered is an
// `Api.Error`, which says why.
object Answering:
  // How many builds are listed where no limit is given.
  val limit: Int = 20

  private def instant(millis: Long): Text = java.time.Instant.ofEpochMilli(millis).nn.toString.tt

  private def unanswerable(reason: Api.Error.Reason): Nothing =
    unsafely(abort(Api.Error(reason)))

  // The directory of the build file at or above `workspace`, which is what a build is of; or
  // `workspace` itself, where there is none.
  private def root(workspace: Text): Text =
    Buildfile.locate(workspace).let(_.parent).let(_.encode).or(workspace)

  private def build(watch: Builds.Watch): Api.Build =
    Api.Build
      ( watch.id, if watch.name == t"" then Unset else watch.name, watch.label, watch.root,
        instant(watch.started), watch.elapsed, watch.running,
        if watch.running then Unset else watch.outcome, watch.count, watch.ended, watch.fraction )

  private def standing(standing: Builds.Standing): Text = standing match
    case Builds.Standing.Waiting   => t"waiting"
    case Builds.Standing.Compiling => t"compiling"
    case Builds.Standing.Done      => t"done"
    case Builds.Standing.Failed    => t"failed"
    case Builds.Standing.Skipped   => t"skipped"

  // The builds which are kept, those being carried out first, and the newest first of each;
  // of the build file at or above `workspace` alone, where one is given.
  def builds(workspace: Optional[Text], limit: Optional[Int]): List[Api.Build] =
    val place: Optional[Text] = workspace.let(root(_))
    val all: List[Builds.Watch] = Builds.all.filter: watch => place.lay(true)(_ == watch.root)
    val ordered: List[Builds.Watch] = all.filter(_.running) + all.filter(!_.running)

    val most: Int = limit.or(this.limit)

    ordered.indexed.filter { (_, ordinal) => ordinal.n0 < most }.map: (watch, _) => build(watch)

  // A build is asked for by its id, or by what it is called: the newest so called, where an
  // invocation has built more than once.
  def build(id: Text): Api.BuildDetail =
    val all: List[Builds.Watch] = Builds.all
    val found: Optional[Builds.Watch] = all.seek(_.id == id).or(all.seek(_.name == id))

    found.lay(unanswerable(Api.Error.Reason.UnknownBuild(id))): watch =>
      val steps: List[Api.Step] =
        watch.steps.nodes.to[List].order(_.s).map: step =>
          Api.Step
            ( step, standing(watch.standing(step)), watch.completion(step),
              watch.steps.successors(step).to[List].order(_.s) )

      Api.BuildDetail(build(watch), steps)

  private def reading(workspace: Text): Buildfile.Reading =
    Buildfile.in(workspace).or(unanswerable(Api.Error.Reason.NoBuildFile(workspace)))

  private def diagnostic(diagnostic: Block.Diagnostic): Api.Diagnostic =
    Api.Diagnostic
      ( if diagnostic.tone == Tone.Failure then t"error" else t"warning",
        diagnostic.code.let(_.label),
        diagnostic.location.let(_.path),
        diagnostic.location.let(_.line),
        diagnostic.location.let(_.column),
        TerminalRenderer().plain(List(diagnostic), Headless.width) )

  // What `fury check` finds: what is wrong with the build file, where it cannot be read, and
  // otherwise what the lint finds in it.
  def check(workspace: Text): Api.Checked =
    val read: Buildfile.Reading = reading(workspace)
    val all: List[Block.Diagnostic] = read.problems + read.findings
    val errors: Int = all.count(_.tone == Tone.Failure)

    Api.Checked
      ( read.file.encode, read.build.present && errors == 0, errors, all.count(_ => true) - errors,
        all.map(diagnostic(_)) )

  // The modules and the commands a build file declares.
  def modules(workspace: Text): Api.Declared =
    val read: Buildfile.Reading = reading(workspace)
    val file: Text = read.file.encode

    read.build.lay(unanswerable(Api.Error.Reason.Invalid(file))): build =>
      val modules: List[Api.Module] =
        build.project.bind: project =>
          project.module.map: module =>
            Api.Module
              ( t"${project.id}/${module.name}",
                module.description.or(project.description),
                module.include.map(_.module),
                module.universe.bind(_.name),
                module.artifact.map { product => Api.Artifact(product.path, product.`type`) } )

      val commands: List[Api.Command] =
        Commanding.declared(workspace).map: command =>
          Api.Command(command.name, Commanding.description(command), command.argument.map(_.name))

      Api.Declared(file, modules, commands)

  private def launch(launch: Headless.Launch): Api.Launch =
    Api.Launch
      ( launch.id, launch.workspace, launch.targets, launch.universe, instant(launch.started),
        launch.elapsed, launch.running, launch.joined,
        if launch.running then Unset else launch.outcome,
        if launch.reason == t"" then Unset else launch.reason, launch.output,
        launch.asking.watches.map(build(_)) )

  // Starts a build of `targets`, and answers at once with the launch, which `launched`
  // follows; a build of the same modules which is already being carried out is the answer
  // where there is one.
  def launch
    ( workspace: Text, targets: List[Text], universe: Optional[Text], fresh: Optional[Boolean] )
  :   Api.Launch =

    val named: List[Text] = targets.map(_.trim).filter(_ != t"")
    reading(workspace)
    if named.nil then unanswerable(Api.Error.Reason.NoTargets)
    launch(Headless.launch(workspace, named, universe, fresh.or(false)))

  def launched(id: Text): Api.Launch =
    Headless.find(id).lay(unanswerable(Api.Error.Reason.UnknownLaunch(id)))(launch(_))

  def cancel(id: Text): Boolean =
    if Headless.find(id).absent then unanswerable(Api.Error.Reason.UnknownLaunch(id))
    Headless.cancel(id)
