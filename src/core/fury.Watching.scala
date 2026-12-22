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

import fontMetrics.averageFontMetric
import pyrocosm.{Action, Activity, Block, Event, Hints, Inline, Interface, Panel, Tone, Tool, hints}
import pyrocosm.WebService

// The web front-end, which the daemon serves at `fury serve`: the builds it has carried out,
// the newest first, and a chart of the one which is chosen. The chart is an annulus of the
// build's steps: a band for each rank of them, those which need nothing at the centre, each
// step a sector of its band as wide as it has sources, and filled as far as its compiler has
// got. It is drawn once, and from then on only the bands in which something moved are sent,
// over the socket every Pyrocosm front-end keeps with its page.
object Watching:
  // A step in the chart: its name, how much of its band is its, and how much of it is done.
  case class Node(name: Text, weight: Double, done: Double) derives Discernible

  given Node is Weighted = _.weight
  given Node is Progressive = _.done

  // A step with no sources has nothing to compile, and is a sliver beside those which have.
  private val least: Double = 0.2

  given style: Chart.Standard =
    Chart.Standard(width = 600.0, height = 600.0, hole = 0.12, sectorGap = 1.0, bandGap = 1.5)

  type Drawn = Chart[Dag[Node], Annulus, Annulus.Fit[Node], Annulus.Style]

  // A build's steps as the chart has them, with how far each has got.
  def graph(watch: Builds.Watch): Dag[Node] =
    def node(step: Text): Node =
      Node(step, watch.weights.at(step).or(0.0).max(least), watch.completion(step))

    // The steps are a graph without a cycle already, so these are too.
    unsafely:
      Dag(watch.steps.nodes.map(node(_))) { step => watch.steps.successors(step.name).map(node(_)) }

  private def show(svg: Svg): Text = svg.in[Xml].show

  // A chart of a build, and the figure it is shown as. It is revised from the watch whenever
  // the watch has changed: a band in which a step has moved is replaced, and the whole is
  // drawn again only if the page has not got the band.
  final class Charted(watch: Builds.Watch):
    @scala.caps.unsafe.untrackedCaptures
    private var chart: Drawn = graph(watch).chart(Annulus())

    @scala.caps.unsafe.untrackedCaptures
    private var revision: Long = watch.revision

    val figure: pyrocosm.Figure =
      pyrocosm.Figure(Inline.text(t"The steps of ${watch.label}, and how far each has got"), show(chart.in[Svg]))

    def refresh(): Unit = synchronized:
      val latest: Long = watch.revision

      if latest != revision then
        revision = latest
        val known: List[Text] = chart.drawing.parts.to[List].map { (pair: (Svg.Id, Svg.Figure)) => pair(0).text }
        val (next, revisions) = chart.revise(graph(watch))
        chart = next
        lazy val whole: Text = show(next.in[Svg])

        val fresh: Boolean = revisions.exists:
          case Chart.Revision.Replace(id, _) => !known.has(id.text)
          case _                             => false

        if fresh then figure.redraw(whole) else revisions.each:
          case Chart.Revision.Redraw(svg)         => figure.redraw(show(svg))
          case Chart.Revision.Replace(id, part)   => figure.replace(id.text, part.in[Xml].show, whole)

  private def seconds(millis: Long): Text =
    if millis < 60000L then t"${millis/1000}.${(millis%1000)/100}s"
    else t"${millis/60000}m ${(millis%60000)/1000}s"

  // When a build started: how long ago, within the hour, and otherwise the hour it was.
  private def when(started: Long): Text =
    val minutes: Long = (java.lang.System.currentTimeMillis - started)/60000L

    if minutes < 1L then t"just now"
    else if minutes == 1L then t"1 minute ago"
    else if minutes < 60L then t"$minutes minutes ago"
    else
      val time = java.time.Instant.ofEpochMilli(started).nn.atZone(java.time.ZoneId.systemDefault).nn
      val minute: Int = time.getMinute
      t"${time.getHour}:${if minute < 10 then t"0" else t""}$minute"

  val web: Tool.Web =
    WebService(): () =>
      val watching = new Watching()

      // A page is first drawn from what the session has when it opens, so it is brought
      // up to date before then, and is not blank until its first tick.
      watching.refresh()
      WebService.Session(watching.interface, watching.handle, () => watching.refresh())

final class Watching():
  import Watching.*

  private val actions: java.util.concurrent.ConcurrentHashMap[Text, Action] =
    java.util.concurrent.ConcurrentHashMap()

  private val charts: java.util.concurrent.ConcurrentHashMap[Text, Charted] =
    java.util.concurrent.ConcurrentHashMap()

  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var selected: Optional[Text] = Unset

  // Whether the build to show is whichever is newest, which it is until one is chosen.
  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var following: Boolean = true

  @scala.caps.unsafe.untrackedCaptures
  private var lastBuilds: List[Block] = Nil

  @scala.caps.unsafe.untrackedCaptures
  private var lastContent: List[Block] = Nil

  @scala.caps.unsafe.untrackedCaptures
  private var lastDetail: List[Block] = Nil

  @scala.caps.unsafe.untrackedCaptures
  private var lastActivities: List[Activity] = Nil

  val builds: pyrocosm.Live[Sequence[Block]] =
    pyrocosm.Live(Sequence(Block.paragraph(t"No builds yet.")))

  val content: pyrocosm.Live[Sequence[Block]] =
    pyrocosm.Live(Sequence(Block.paragraph(t"Start a build with `fury build`.")))

  val detail: pyrocosm.Live[Sequence[Block]] = pyrocosm.Live(Sequence())

  private def action(build: Text): Action =
    actions.computeIfAbsent(build, build => Action(t"build-${build.nn}")).nn

  private def charted(watch: Builds.Watch): Charted =
    charts.computeIfAbsent(watch.id, _ => new Charted(watch)).nn

  // The build an action chooses, if it is one of a build's.
  private def chosen(action: Action): Optional[Text] =
    Builds.all.map(_.id).seek { build => actions.get(build) == action }

  // A press is of a build in the list, which chooses it. Choosing the newest follows the
  // builds again, so that the next to start is shown as it starts.
  def handle(event: Event): Unit = event match
    case Event.Pressed(action) =>
      chosen(action).let: build =>
        selected = build
        following = Builds.all.head.let(_.id == build).or(false)
        refresh()

    case _ =>
      ()

  private def standing(watch: Builds.Watch): Inline = watch.outcome match
    case Builds.built     => Inline.glyph(Tone.Success, pyrocosm.Glyph.Check)
    case Builds.failed    => Inline.glyph(Tone.Failure, pyrocosm.Glyph.Cross)
    case Builds.abandoned => Inline.glyph(Tone.Warning, pyrocosm.Glyph.Warning)
    case _                => Inline.glyph(Tone.Accent, pyrocosm.Glyph.Running)

  private def item(watch: Builds.Watch): Block.Item =
    val name: Inline =
      if selected == watch.id then Inline.Toned(Tone.Accent, List(Inline.Strong(Inline.text(watch.label))))
      else Inline.Textual(watch.label)

    val steps: Text = if watch.count == 1 then t"1 step" else t"${watch.count} steps"
    val state: Text = if watch.running then t"${watch.ended} of $steps" else t"$steps in ${seconds(watch.elapsed)}"
    val note: List[Inline] = Inline.text(t"${when(watch.started)} · $state")
    Block.Item(List(Block.Paragraph(List(standing(watch), Inline.Textual(t" "), name))), action(watch.id), note = note)

  // A build in flight is a card in the masthead, which opens it.
  private def activity(watch: Builds.Watch): Activity =
    Activity
      ( watch.id,
        Inline.text(watch.label),
        pyrocosm.Status.Fraction(watch.fraction),
        Inline.Destination.Internal(action(watch.id)),
        Inline.text(t"${watch.ended} of ${watch.count} steps") )

  private def named(heading: Text, tone: Tone, steps: List[Text]): List[Block] =
    if steps.nil then Nil else
      List
        ( Block.Heading(3, Inline.text(heading)),
          Block.Listing(false, steps.map { step => Block.Item(List(Block.Paragraph(List(Inline.Toned(tone, Inline.text(step)))))) }) )

  // The chart of a build. Its blocks are the same for as long as the build is the one
  // shown, so that the panel is drawn once: what moves in the chart goes by its figure.
  private def report(watch: Builds.Watch): List[Block] =
    val charted: Charted = this.charted(watch)
    charted.refresh()
    List(Block.Heading(2, Inline.text(watch.label)), Block.Figure(charted.figure))

  // How the build stands, and the steps which are worth naming. A build which is running
  // has no time here, which would change it several times a second: the masthead has its
  // gauge.
  private def account(watch: Builds.Watch): List[Block] =
    val outcome: Inline = watch.outcome match
      case Builds.built     => Inline.Toned(Tone.Success, Inline.text(t"built"))
      case Builds.failed    => Inline.Toned(Tone.Failure, Inline.text(t"failed"))
      case Builds.abandoned => Inline.Toned(Tone.Warning, Inline.text(t"abandoned"))
      case _                => Inline.Toned(Tone.Accent, Inline.text(t"building"))

    val time: Text = if watch.running then t"" else t", in ${seconds(watch.elapsed)}"
    val summary: List[Inline] = List(outcome, Inline.Textual(t"  ${watch.ended} of ${watch.count} steps$time"))

    List(Block.Paragraph(summary)) +
      named(t"Compiling", Tone.Accent, watch.standing(Builds.Standing.Compiling)) +
      named(t"Failed", Tone.Failure, watch.standing(Builds.Standing.Failed)) +
      named(t"Not attempted", Tone.Warning, watch.standing(Builds.Standing.Skipped))

  // What has changed is shown again. It is called a few times a second for as long as a
  // page is open, and whenever a build is chosen.
  def refresh(): Unit = synchronized:
    val all: List[Builds.Watch] = Builds.all
    if following || selected.absent then all.head.let { watch => selected = watch.id }

    val listing: List[Block] =
      if all.nil then List(Block.paragraph(t"No builds yet."))
      else List(Block.Listing(false, all.map(item)))

    if listing != lastBuilds then
      lastBuilds = listing
      builds() = listing.to[Sequence]

    val activities: List[Activity] = all.filter(_.running).map(activity)

    if activities != lastActivities then
      lastActivities = activities
      interface.activities() = activities.to[Sequence]

    selected.let { build => all.seek(_.id == build) }.let: watch =>
      val blocks: List[Block] = report(watch)

      if blocks != lastContent then
        lastContent = blocks
        content() = blocks.to[Sequence]

      val said: List[Block] = account(watch)

      if said != lastDetail then
        lastDetail = said
        detail() = said.to[Sequence]

  val interface: Interface =
    Interface
      ( Inline.text(t"fury"),
        List
          ( Panel
              ( Panel.Id(t"builds"),
                Panel.Role.Navigation,
                Inline.text(t"Builds"),
                builds,
                Panel.Priority.Important ),
            Panel
              ( Panel.Id(t"build"),
                Panel.Role.Primary,
                Unset,
                content,
                Panel.Priority.Essential ),
            Panel
              ( Panel.Id(t"steps"),
                Panel.Role.Detail,
                Inline.text(t"Steps"),
                detail,
                Panel.Priority.Important ) ) )
