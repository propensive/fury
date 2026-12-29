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
import pyrocosm.{Actions, Activity, Audience, Block, Charting, Event, Inline, Interface, Panel}
import pyrocosm.{Timing, Tone, Tongue, Tool, WebService}

// The web front-end, which the daemon serves at `fury serve`: the builds it has carried out,
// the newest first, and a chart of the one which is chosen. The chart is an annulus of the
// build's steps: a band for each rank of them, those which need nothing at the centre, each
// step a sector of its band as wide as it has sources, and filled as far as its compiler has
// got. It is drawn once, and from then on only the bands in which something moved are sent,
// over the socket every Pyrocosm front-end keeps with its page, which is what a chart of
// Pyrocosm's does when it is shown again (`Charting.Plot`).
//
// What the page says around a build is in its reader's language (`Phrases`), as the chrome
// about it is, which is Pyrocosm's: each session is opened for an `Audience`, whose locale
// is the configured `language`, or the one the reader's browser asks for.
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
  // cover, but for the grout. Those colours are Fury's own, and are the same on every page.
  //
  // A sector for which `active` holds, which are numbered in the order they are drawn in, is
  // a step which is being compiled, and is filled in the first of the colours the page's
  // theme gives a chart's series instead: the page is sent it as the theme's custom property
  // (`Charting.themed`), so it is that colour in light and in dark.
  private val palette: ChartPalette = Charting.palette()
  private val gauge: Color in Srgb = palette.series.to[List].head.or(palette.foreground)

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

  // How often a chart is drawn again, at most: no more often than `fastest`, and for no
  // more than one part in `share` of the time, since a large graph takes long to draw.
  private val fastest: Long = 100L
  private val share: Long = 5L

  // A chart of a build, and the figure it is shown as. The steps are laid out once, when the
  // chart is made, and how far each has got is read from the watch whenever it is drawn.
  // It is drawn again when the watch has changed, and shown again (`Charting.Plot`), which
  // sends each band whose drawing is not what was last sent: the page replaces that band, and
  // the rest stay as they are.
  final class Charted(watch: Builds.Watch, locale: Locale[Tongue.Chrome] = Tongue.english):
    private given Locale[Tongue.Chrome] = locale
    private given Node is Progressive = node => watch.completion(node.name)
    private given ChartPalette = palette

    // The steps in the order their sectors are drawn in, which is how a style knows them.
    private val order: java.util.ArrayList[Text] = java.util.ArrayList()

    private given style: Chart.Standard = styled: index =>
      index < order.size && watch.standing(order.get(index).nn) == Builds.Standing.Compiling

    private val chart: Drawn = graph(watch).chart(Annulus())
    chart.fit.bands.each { band => band.sectors.each { sector => order.add(sector.node.name) } }

    @scala.caps.unsafe.untrackedCaptures
    private var revision: Long = watch.revision

    @scala.caps.unsafe.untrackedCaptures
    private var drawn: Long = 0L

    @scala.caps.unsafe.untrackedCaptures
    private var cost: Long = 0L

    private val plot: Charting.Plot =
      val alt: List[Inline] = Inline.text(Phrases.chart(watch.label)())
      Charting.Plot(alt, chart.drawing)

    val figure: pyrocosm.Figure = plot.figure

    def refresh(): Unit = synchronized:
      val latest: Long = watch.revision
      val began: Long = java.lang.System.currentTimeMillis
      val due: Boolean = !watch.running || began - drawn >= fastest.max(cost*share)

      if latest != revision && due then
        revision = latest
        plot.show(chart.drawing)
        drawn = java.lang.System.currentTimeMillis
        cost = drawn - began

  // Beyond its own pages the front-end answers `/mcp`, as the MCP server: a hub older than
  // the server's own service finds a tool's server here.
  private val fallback: Http.Request -> Optional[Http.Response] =
    request => McpServer.service.answer(request)

  val web: Tool.Web =
    WebService.attending(0, 0.1*Second, fallback): (audience: Audience) =>
      val watching = new Watching(audience.locale())

      // A page is first drawn from what the session has when it opens, so it is brought
      // up to date before then, and is not blank until its first tick.
      watching.refresh()
      WebService.Session(watching.interface, watching.handle, () => watching.refresh())

final class Watching(locale: Locale[Tongue.Chrome] = Tongue.english):
  import Watching.*

  private given Locale[Tongue.Chrome] = locale

  // The action which chooses each build, by the build's id: the same for as long as the
  // build is listed, and the build is known again by it when it is pressed.
  private val actions: Actions.Keyed[Text] = Actions.Keyed: (build: Text) => t"build-$build"

  private val charts: java.util.concurrent.ConcurrentHashMap[Text, Charted] =
    java.util.concurrent.ConcurrentHashMap()

  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var selected: Optional[Text] = Unset

  // Whether the build to show is whichever is newest, which it is until one is chosen.
  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var following: Boolean = true

  val builds: pyrocosm.Live[Sequence[Block]] =
    pyrocosm.Live(Sequence(Block.paragraph(Phrases.noBuilds())))

  val content: pyrocosm.Live[Sequence[Block]] =
    pyrocosm.Live(Sequence(Block.paragraph(Phrases.startWith(t"fury build")())))

  val detail: pyrocosm.Live[Sequence[Block]] = pyrocosm.Live(Sequence())

  private def charted(watch: Builds.Watch): Charted =
    charts.computeIfAbsent(watch.id, _ => new Charted(watch, locale)).nn

  // When a build started, as every tool says it (`Timing.ago`), in the reader's language;
  // and how long one took, as every tool says a duration (`Timing.show`).
  private def when(started: Long): Text = Timing.ago(Instant.of[Unix](started), locale)

  private def held(watch: Builds.Watch): Text =
    if paused(watch) then t", ${Phrases.paused()}" else t""

  // A press is of a build in the list, which chooses it. Choosing the newest follows the
  // builds again, so that the next to start is shown as it starts.
  def handle(event: Event): Unit = event match
    case Event.Pressed(action) =>
      actions.key(action).let: build =>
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

    val state: Text =
      if watch.running then t"${Phrases.progress(watch.ended, watch.count)()}${held(watch)}"
      else Phrases.took(Phrases.stepCount(watch.count)(), Timing.show(watch.elapsed))()

    val note: List[Inline] = Inline.text(t"${when(watch.started)} · $state")
    val content: List[Inline] = List(standing(watch), Inline.Textual(t" "), Inline.Textual(title))

    Block.Item
      ( List(Block.Paragraph(content)), actions(watch.id), note = note,
        selected = selected == watch.id )

  // A build in flight is a card in the masthead, which opens it.
  private def activity(watch: Builds.Watch): Activity =
    Activity
      ( watch.id,
        Inline.text(watch.label),
        pyrocosm.Status.Fraction(watch.fraction),
        Inline.Destination.Internal(actions(watch.id)),
        Inline.text(t"${Phrases.progress(watch.ended, watch.count)()}${held(watch)}") )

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
      case Builds.built     => Inline.Toned(Tone.Success, Inline.text(Phrases.built()))
      case Builds.failed    => Inline.Toned(Tone.Failure, Inline.text(Phrases.failed()))
      case Builds.abandoned => Inline.Toned(Tone.Warning, Inline.text(Phrases.abandoned()))
      case _                =>
        if paused(watch) then Inline.Toned(Tone.Warning, Inline.text(Phrases.paused()))
        else Inline.Toned(Tone.Accent, Inline.text(Phrases.building()))

    val progress: Text = Phrases.progress(watch.ended, watch.count)()

    val said: Text =
      if watch.running then progress else Phrases.took(progress, Timing.show(watch.elapsed))()

    val summary: List[Inline] = List(outcome, Inline.Textual(t"  $said"))

    List(Block.Paragraph(summary)) +
      named(Phrases.compiling(), Tone.Accent, watch.standing(Builds.Standing.Compiling)) +
      named(Phrases.failures(), Tone.Failure, watch.standing(Builds.Standing.Failed)) +
      named(Phrases.notAttempted(), Tone.Warning, watch.standing(Builds.Standing.Skipped))

  // What has changed is shown again: each panel is given what it now holds, and sends it
  // only if that is not what it held (`settle`). It is called a few times a second for as
  // long as a page is open, and whenever a build is chosen. An action of a build which is
  // no longer kept is forgotten.
  def refresh(): Unit = synchronized:
    val all: List[Builds.Watch] = Builds.all
    if following || selected.absent then all.head.let { watch => selected = watch.id }
    actions.retain: (build: Text) => all.exists(_.id == build)

    val listing: List[Block] =
      if all.nil then List(Block.paragraph(Phrases.noBuilds()))
      else List(Block.Listing(false, all.map(item)))

    builds.settle(listing.to[Sequence])
    interface.activities.settle(all.filter(_.running).map(activity).to[Sequence])

    selected.let { build => all.seek(_.id == build) }.let: watch =>
      content.settle(report(watch).to[Sequence])
      detail.settle(account(watch).to[Sequence])

  val interface: Interface =
    Interface
      ( Inline.text(t"fury"),
        List
          ( Panel
              ( Panel.Id(t"builds"),
                Panel.Role.Navigation,
                Inline.text(Phrases.builds()),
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
                Inline.text(Phrases.steps()),
                detail,
                Panel.Priority.Important ) ) )
