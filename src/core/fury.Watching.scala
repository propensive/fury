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
  // A step in the chart: its name, and how much of its band is its. How far it has got is
  // no part of it: it is the same step throughout, so that the chart is laid out once.
  case class Node(name: Text, weight: Double) derives Discernible

  given Node is Weighted = _.weight

  // A step with no sources has nothing to compile, and is a sliver beside those which have.
  private val least: Double = 0.2

  // The grout between the chart's bands and between a band's sectors, in pixels; and how
  // much of the chart's radius its hole is.
  private val grout: Double = 0.5
  private val hollow: Double = 0.12

  // The chart is gold at its top left and passes through orange to crimson at its bottom
  // right, whichever band a sector is in. Its grout is white, whatever page it is on: what
  // is behind the sectors is not a sheet of the palette's ground but a white ring which they
  // cover, but for the grout. A sector for which `active` holds, which are numbered in the
  // order they are drawn in, is filled in the blue of a gauge in a terminal instead: it is a
  // step which is being compiled.
  private val gauge: Color in Srgb = Srgb(0.149, 0.545, 0.824)

  def styled(active: Int -> Boolean): Chart.Standard =
    new Chart.Standard
      ( width = 600.0, height = 600.0, hole = hollow, sectorGap = grout, bandGap = grout ):

      override def shade(x: Double, y: Double, base: Color in Srgb): Color in Srgb =
        // How far a point is along the diagonal, from nought at the rim's top left to one
        // at its bottom right.
        val along: Double = (0.5 + (x - y)/(2.0*java.lang.Math.sqrt(2.0))).max(0.0).min(1.0)
        def blend(gold: Double, crimson: Double): Double = gold + (crimson - gold)*along
        Srgb(blend(1.0, 0.76), blend(0.80, 0.05), blend(0.12, 0.20))

      override def sector(ops: List[Stroke], color: Color in Srgb, rank: Int, index: Int)
      :   List[Svg.Figure] =

        super.sector(ops, if active(index) then gauge else color, rank, index)

      // The ring is drawn as one stroke about the middle of the bands, a little narrower than
      // they are together, so that none of it shows within the hole or beyond the rim.
      override def backdrop(width: Double, height: Double, color: Color in Srgb)
      :   List[Svg.Figure] =

        val radius: Double = ((width.min(height) - inset*2.0)/2.0).max(1.0)
        val hole: Double = radius*hollow
        val middle: Float = ((radius + hole)/2.0).toFloat

        val white: Css.Style =
          Css.Style.of
            ( List
                ( t"fill" -> t"none", t"stroke" -> t"#ffffff",
                  t"stroke-width" -> t"${Text(radius - hole - 1.0)}px" ) )

        val centre = Point((width/2.0).toFloat, (height/2.0).toFloat)
        List(Svg.Ellipse(centre, middle, middle, Angle(0.0), style = white))

  type Drawn = Chart[Dag[Node], Annulus, Annulus.Fit[Node], Annulus.Style]

  // A build's steps as the chart has them, without the needs which others imply: a step is
  // placed by what it needs, and is in the same band with or without them. Every band is as
  // thick as every other: a band is as thick as its steps weigh together, so each step weighs
  // its share of its band, which is its share of the band's turn too.
  def graph(watch: Builds.Watch): Dag[Node] =
    val steps: Dag[Text] = watch.steps.reduction
    val ranks: Map[Text, Int] = steps.layered.rank
    def weight(step: Text): Double = watch.weights.at(step).or(0.0).max(least)
    val totals: java.util.HashMap[Int, java.lang.Double] = java.util.HashMap()

    steps.nodes.each: step =>
      val rank: Int = ranks.at(step).or(0)
      val before: java.lang.Double | Null = totals.get(rank)
      val sum: Double = (if before == null then 0.0 else before.doubleValue) + weight(step)
      totals.put(rank, java.lang.Double.valueOf(sum))

    def node(step: Text): Node =
      val total: java.lang.Double | Null = totals.get(ranks.at(step).or(0))
      Node(step, if total == null then 1.0 else weight(step)/total.doubleValue)

    // The steps are a graph without a cycle already, so these are too.
    unsafely:
      Dag(steps.nodes.map(node(_))) { step => steps.successors(step.name).map(node(_)) }

  private def show(svg: Svg): Text = svg.in[Xml].show

  // How often a chart is drawn again, at most: no more often than `fastest`, and for no
  // more than one part in `share` of the time, since a large graph takes long to draw.
  private val fastest: Long = 100L
  private val share: Long = 5L

  // A chart of a build, and the figure it is shown as. The steps are laid out once, when the
  // chart is made, and how far each has got is read from the watch whenever it is drawn.
  // It is drawn again when the watch has changed, and each band whose drawing is not what
  // was last sent is sent: the page replaces that band, and the rest stay as they are.
  final class Charted(watch: Builds.Watch):
    private given Node is Progressive = node => watch.completion(node.name)

    // The steps in the order their sectors are drawn in, which is how a style knows them.
    private val order: java.util.ArrayList[Text] = java.util.ArrayList()

    private given style: Chart.Standard = styled: index =>
      index < order.size && watch.standing(order.get(index).nn) == Builds.Standing.Compiling

    private val chart: Drawn = graph(watch).chart(Annulus())
    chart.fit.bands.each { band => band.sectors.each { sector => order.add(sector.node.name) } }

    private val sent: java.util.HashMap[Text, Text] = java.util.HashMap()

    @scala.caps.unsafe.untrackedCaptures
    private var revision: Long = watch.revision

    @scala.caps.unsafe.untrackedCaptures
    private var drawn: Long = 0L

    @scala.caps.unsafe.untrackedCaptures
    private var cost: Long = 0L

    val figure: pyrocosm.Figure =
      val drawing: Chart.Drawing = chart.drawing
      drawing.parts.to[List].each { (pair: (Svg.Id, Svg.Figure)) => sent.put(pair(0).text, pair(1).in[Xml].show) }
      pyrocosm.Figure(Inline.text(t"The steps of ${watch.label}, and how far each has got"), show(drawing.in[Svg]))

    def refresh(): Unit = synchronized:
      val latest: Long = watch.revision
      val began: Long = java.lang.System.currentTimeMillis
      val due: Boolean = !watch.running || began - drawn >= fastest.max(cost*share)

      if latest != revision && due then
        revision = latest
        val drawing: Chart.Drawing = chart.drawing
        lazy val whole: Text = show(drawing.in[Svg])

        drawing.parts.to[List].each: (pair: (Svg.Id, Svg.Figure)) =>
          val part: Text = pair(0).text
          val markup: Text = pair(1).in[Xml].show

          if sent.get(part) != markup then
            sent.put(part, markup)
            figure.replace(part, markup, whole)

        drawn = java.lang.System.currentTimeMillis
        cost = drawn - began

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

  // Beyond its own pages the front-end answers `/mcp`, as the MCP server: a hub older than
  // the server's own service finds a tool's server here.
  private val fallback: Http.Request -> Optional[Http.Response] =
    request => McpServer.service.answer(request)

  val web: Tool.Web =
    WebService(0, 0.1*Second, fallback): () =>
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

  // Whether a build is paused: it, or every build of the daemon.
  private def paused(watch: Builds.Watch): Boolean =
    watch.running && (Scheduling.paused.get || Halting.named(watch.name).lay(false)(_.paused.get))

  private def standing(watch: Builds.Watch): Inline = watch.outcome match
    case Builds.built     => Inline.glyph(Tone.Success, pyrocosm.Glyph.Check)
    case Builds.failed    => Inline.glyph(Tone.Failure, pyrocosm.Glyph.Cross)
    case Builds.abandoned => Inline.glyph(Tone.Warning, pyrocosm.Glyph.Warning)
    case _                => Inline.glyph(Tone.Accent, pyrocosm.Glyph.Running)

  private def item(watch: Builds.Watch): Block.Item =
    // A build is known by the animal its invocation is called, which comes first.
    val title: Text = if watch.name == t"" then watch.label else t"${watch.name} · ${watch.label}"

    val name: Inline =
      if selected == watch.id then Inline.Toned(Tone.Accent, List(Inline.Strong(Inline.text(title))))
      else Inline.Textual(title)

    val steps: Text = if watch.count == 1 then t"1 step" else t"${watch.count} steps"
    val held: Text = if paused(watch) then t", paused" else t""
    val state: Text = if watch.running then t"${watch.ended} of $steps$held" else t"$steps in ${seconds(watch.elapsed)}"
    val note: List[Inline] = Inline.text(t"${when(watch.started)} · $state")
    Block.Item(List(Block.Paragraph(List(standing(watch), Inline.Textual(t" "), name))), action(watch.id), note = note)

  // A build in flight is a card in the masthead, which opens it.
  private def activity(watch: Builds.Watch): Activity =
    Activity
      ( watch.id,
        Inline.text(watch.label),
        pyrocosm.Status.Fraction(watch.fraction),
        Inline.Destination.Internal(action(watch.id)),
        Inline.text(t"${watch.ended} of ${watch.count} steps${if paused(watch) then t", paused" else t""}") )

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
      case _                =>
        if paused(watch) then Inline.Toned(Tone.Warning, Inline.text(t"paused"))
        else Inline.Toned(Tone.Accent, Inline.text(t"building"))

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
