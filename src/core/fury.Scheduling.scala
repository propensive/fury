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

import java.util as ju
import java.util.concurrent as juc
import java.util.concurrent.atomic as juca

import soundness.*

// What decides when a step is compiled. A build offers the scheduler every step which is
// ready, which is each whose needs are all met and which has something to compile: one
// event may make several ready together, and each is a decision of its own. The scheduler
// answers with the step to start now, or with none, which defers them all until something
// changes: a step ends, or a moment passes.
//
// `learned` is the policy which uses what builds have measured (`Model`): how long each step
// takes, and how much slower each step is compiled for every other being compiled beside it.
// It starts the step which most of the build waits on, by the time that takes, and starts
// another only while that makes the machine do more work in all; and since it can only know
// that of a number of steps it has tried, it tries one more than it knows of.
//
// A policy is how it decides. `Fixed` compiles no more than a number of steps on this
// machine at once, and gives any more to whatever links have room, as every build did before
// there were policies; `unbounded` is a `Fixed` with no limit. The order steps are taken in is
// the plan's, or by how much of the build waits on each (`critical`: the heaviest chain of
// steps which follows it), or by how large each is (`largest`).
object Scheduling:
  enum Order:
    case Planned, Critical, Largest

  enum Policy:
    case Fixed(limit: Int, order: Order)
    case Learned

    def width: Int = this match
      case Fixed(limit, _) => limit
      case Learned         => Int.MaxValue

    def name: Text = this match
      case Learned =>
        t"learned"

      case Fixed(width, order) =>
        val size: Text = if width == Int.MaxValue then t"unbounded" else t"fixed $width"

        order match
          case Order.Planned  => size
          case Order.Critical => t"$size critical"
          case Order.Largest  => t"$size largest"

  val standard: Policy = Policy.Fixed(4, Order.Planned)

  // A policy from the words which name it: `fixed 4`, `fixed 3 critical`, `unbounded largest`.
  def parse(words: List[Text]): Optional[Policy] =
    def order(words: List[Text]): Optional[Order] = words match
      case Nil                   => Order.Planned
      case t"planned" :: Nil     => Order.Planned
      case t"critical" :: Nil    => Order.Critical
      case t"largest" :: Nil     => Order.Largest
      case _                     => Unset

    words match
      case t"learned" :: Nil =>
        Policy.Learned

      case t"unbounded" :: rest =>
        order(rest).let(Policy.Fixed(Int.MaxValue, _))

      case t"fixed" :: count :: rest =>
        val width: Int = try count.s.toInt catch case _: Exception => 0
        if width < 1 then Unset else order(rest).let(Policy.Fixed(width, _))

      case _ =>
        Unset

  // The words a policy is named by, offered as a command line is completed: how many steps
  // are compiled at once, and after that the order they are taken in, which `learned` has
  // none of. Nothing is offered for the count which follows `fixed`.
  def suggest(arguments: List[Argument])(using Cli): Unit =
    def word(name: Text, description: Text): Suggestion =
      Suggestion(name, description, operand = true)

    val sizes: List[Suggestion] =
      List
        ( word(t"fixed", t"compile no more than a number of steps at once, as `fixed 4`"),
          word(t"unbounded", t"compile every step as soon as it can be"),
          word(t"learned", t"compile as many at once as this machine has been seen to gain by") )

    val orders: List[Suggestion] =
      List
        ( word(t"planned", t"start the step which is earliest in the build's plan"),
          word(t"critical", t"start the step which the longest chain of steps waits for"),
          word(t"largest", t"start the step with the most source of its own") )

    arguments match
      case size :: rest =>
        summon[Cli].suggest(size, sizes, t"", t"")

        val order: Optional[Argument] = (size(), rest) match
          case (t"fixed", _ :: order :: _) => order
          case (t"unbounded", order :: _)  => order
          case _                           => Unset

        order.let(summon[Cli].suggest(_, orders, t"", t""))

      case _ =>
        ()

  // Whether some words say nothing, which asks what the policy is, or name a policy.
  def asked(words: List[Text]): Boolean =
    val said: List[Text] = words.filter(_ != t"")
    said.nil || parse(said).present

  // Where the policy this machine's builds use is kept, between daemons.
  private def file: java.nio.file.Path =
    java.nio.file.Paths.get(java.lang.System.getProperty("user.home").nn, ".local", "state", "fury", "schedule").nn

  private def kept(): Policy =
    try
      val line: String = String(java.nio.file.Files.readAllBytes(file), "UTF-8").trim.nn
      val words: List[Text] = line.tt.cut(t" ").filter(_ != t"")
      parse(words).or(standard)
    catch case _: Exception => standard

  private val chosen: juca.AtomicReference[Policy] = juca.AtomicReference(kept())

  def policy: Policy = chosen.get.nn

  def choose(policy: Policy): Unit =
    chosen.set(policy)

    try
      java.nio.file.Files.createDirectories(file.getParent)
      java.nio.file.Files.write(file, (policy.name.s+"\n").getBytes("UTF-8"))
    catch case _: Exception => ()

  // What is known of a step before it is compiled: how many sources it has and how large
  // they are together, how many steps need it, and the weight of the heaviest chain of steps
  // from it to a step nothing needs, itself included. `work` is the seconds it is expected
  // to take alone, where that is known.
  case class Task(step: Text, files: Int, bytes: Long, dependents: Int, chain: Double, work: Double = 0.0)

  // What is happening as a decision is made: how many steps this machine is compiling, how
  // many more the links would take, and how many this build is waiting on wherever they are.
  // `active` is how many steps the daemon is compiling for every build, `outside` how many
  // cores other programs are keeping busy, and `pressure` how full the heap was when it was
  // last collected, from 0 to 1. `aim` is how many steps at once the rest of the build is
  // forecast to end soonest with, where that was worked out. `elder` is how many steps the
  // builds which began before this one have ready and have not started.
  case class State
    ( local:    Int,
      spare:    Int,
      running:  Int,
      active:   Int    = 0,
      outside:  Double = 0.0,
      pressure: Double = 0.0,
      aim:      Int    = 0,
      elder:    Int    = 0 )

  // Whether the daemon is paused: nothing new is compiled or linked, here or for another
  // machine, until it is resumed. What is being compiled goes on to its end. It is not kept
  // when the daemon stops: one which starts is not paused.
  val paused: juca.AtomicBoolean = juca.AtomicBoolean(false)

  // How many steps the daemon is compiling, for whichever build.
  val active: juca.AtomicInteger = juca.AtomicInteger(0)

  // A step as it was compiled: how large it was, and how many seconds it spent with each
  // number of steps being compiled at once, itself among them.
  case class Observation(step: Text, bytes: Long, spans: List[(Int, Double)])

  // What this machine's builds have taught: the work of each step they have compiled, in the
  // seconds it would take alone; the rate at which a step is compiled when a number are, as
  // a fraction of that; and how much work there is in a byte of source, for a step which has
  // not been compiled here before. It is kept in a file, and is one for the daemon.
  final class Model(cores: Int):
    private val rates: juc.ConcurrentHashMap[Text, java.lang.Double] = juc.ConcurrentHashMap()
    private val seen: juc.ConcurrentHashMap[Text, java.lang.Double] = juc.ConcurrentHashMap()
    private val works: juc.ConcurrentHashMap[Text, java.lang.Double] = juc.ConcurrentHashMap()
    private val counts: juc.ConcurrentHashMap[Text, java.lang.Integer] = juc.ConcurrentHashMap()
    private val usual: juc.ConcurrentHashMap[Text, java.lang.Double] = juc.ConcurrentHashMap()
    private val perByte: juca.AtomicReference[java.lang.Double] = juca.AtomicReference(java.lang.Double.valueOf(0.00012))

    private def at(table: juc.ConcurrentHashMap[Text, java.lang.Double], key: Text): Optional[Double] =
      val found: java.lang.Double | Null = table.get(key)
      if found == null then Unset else found.doubleValue

    // What is assumed of a machine nothing has been measured on: its steps together do the
    // work of about a third as many as it has cores, and approach that as more are compiled.
    def prior(count: Int): Double =
      val most: Double = 0.3*cores
      val scale: Double = most/1.2
      (most*(1.0 - java.lang.Math.exp(-count/scale))/count).min(1.0)

    // The rate for a number of steps: as it was learned; or, for a number between two which
    // were, between theirs; or, beyond every number which was, what is assumed, in the
    // proportion the last which was learned bears to what was assumed of it.
    def rate(count: Int): Double =
      if count <= 0 then 1.0 else at(rates, count.toString.tt).or:
        var below: Int = count - 1
        while below > 0 && !rates.containsKey(below.toString.tt) do below -= 1
        var above: Int = count + 1
        while above <= reach && !rates.containsKey(above.toString.tt) do above += 1

        val lower: Optional[Double] = if below > 0 then at(rates, below.toString.tt) else Unset
        val upper: Optional[Double] = if above <= reach then at(rates, above.toString.tt) else Unset

        lower.lay(upper.lay(prior(count)) { upper => prior(count)*upper/prior(above) }): lower =>
          upper.lay(prior(count)*lower/prior(below)): upper =>
            lower + (upper - lower)*(count - below)/(above - below)

    // The most steps a rate is looked for.
    private val reach: Int = 64

    // The rate where the count is not whole, as it is not when another program's load is
    // counted as so many steps.
    def rate(count: Double): Double =
      val below: Int = count.toInt.max(1)
      val part: Double = (count - below).max(0.0)
      rate(below)*(1.0 - part) + rate(below + 1)*part

    def throughput(count: Double): Double = count*rate(count)

    // How many cores other programs usually keep busy while a number of steps are compiled:
    // some of what they do is done because steps are being compiled, as whatever watches
    // files does, and that is in the rates already. Only what is beyond the usual is another
    // program's own work. It is learned slowly, from every second of every build.
    def accustomed(count: Int): Optional[Double] = at(usual, count.toString.tt)

    def accustom(count: Int, cores: Double): Unit =
      val key: Text = count.toString.tt
      val held: Double = at(usual, key).or(cores)
      usual.put(key, java.lang.Double.valueOf(held + 0.02*(cores - held)))

    def beyond(count: Int, cores: Double): Double = (cores - accustomed(count).or(cores)).max(0.0)
    def exposure(count: Int): Double = at(seen, count.toString.tt).or(0.0)
    def known(step: Text): Boolean = works.containsKey(step)
    def byte: Double = perByte.get.nn.doubleValue

    // The work of a step: as it was measured, or as its size suggests.
    def work(step: Text, bytes: Long): Double =
      if bytes <= 0L then 0.0 else at(works, step).or(0.3 + byte*bytes)

    // What a build measured is learned from. The steps whose work was known already say how
    // fast this build went, over all, against what was expected; and each of them which
    // spent most of its time among one number of steps says what the rate for that number
    // is, once that is allowed for. A rate is moved a part of the way to what was seen, and
    // only by the evidence of ten seconds or more. Then each step's work is moved towards
    // what this build says it was, at the rates as they now are.
    def learn(observations: List[Observation]): Unit = synchronized:
      def expected(spans: List[(Int, Double)]): Double =
        var sum: Double = 0.0
        spans.each { (count, seconds) => sum += rate(count)*seconds }
        sum

      var prior: Double = 0.0
      var found: Double = 0.0

      observations.each: observation =>
        if known(observation.step) then
          prior += work(observation.step, observation.bytes)
          found += expected(observation.spans)

      val pace: Double = if found < 5.0 || prior <= 0.0 then 1.0 else (prior/found).max(0.5).min(2.0)
      val implied: juc.ConcurrentHashMap[Text, java.lang.Double] = juc.ConcurrentHashMap()
      val weight: juc.ConcurrentHashMap[Text, java.lang.Double] = juc.ConcurrentHashMap()

      observations.each: observation =>
        var whole: Double = 0.0
        var most: Double = 0.0
        var chief: Int = 0

        observation.spans.each: (count, seconds) =>
          whole += seconds
          seen.put(count.toString.tt, java.lang.Double.valueOf(exposure(count) + seconds))

          if seconds > most then
            most = seconds
            chief = count

        if known(observation.step) && whole >= 1.0 && most >= 0.6*whole then
          var others: Double = 0.0
          observation.spans.each { (count, seconds) => if count != chief then others += rate(count)*seconds }
          val said: Double = (work(observation.step, observation.bytes)/pace - others)/most
          val key: Text = chief.toString.tt
          implied.put(key, java.lang.Double.valueOf(at(implied, key).or(0.0) + said*most))
          weight.put(key, java.lang.Double.valueOf(at(weight, key).or(0.0) + most))

      weight.keySet.nn.forEach: key =>
        val seconds: Double = at(weight, key.nn).or(0.0)

        if seconds >= 10.0 then
          val count: Int = try key.nn.s.toInt catch case _: Exception => 1
          val said: Double = at(implied, key.nn).or(0.0)/seconds
          val moved: Double = rate(count) + 0.3*(said - rate(count))
          rates.put(key.nn, java.lang.Double.valueOf(moved.max(0.02).min(2.0)))

      var bytes: Double = 0.0
      var total: Double = 0.0

      observations.each: observation =>
        val said: Double = expected(observation.spans)

        if said > 0.0 then
          val times: Int = Optional(counts.get(observation.step)).lay(0)(_.intValue)
          val held: Double = work(observation.step, observation.bytes)
          val part: Double = if times == 0 then 1.0 else (1.0/(times + 1)).max(0.25)
          works.put(observation.step, java.lang.Double.valueOf(held + part*(said - held)))
          counts.put(observation.step, java.lang.Integer.valueOf(times + 1))
          bytes += observation.bytes.toDouble
          total += said

      if bytes > 100000.0 && total > 5.0 then
        perByte.set(java.lang.Double.valueOf(byte + 0.3*(total/bytes - byte)))

      // Work is in the seconds a step takes alone, so the rate of a step alone is 1: when
      // what was learned says otherwise, every rate and every step's work are scaled alike,
      // which changes nothing they say of each other.
      at(rates, t"1").let: alone =>
        if alone > 0.0 && alone != 1.0 then
          rates.replaceAll { (_, rate) => java.lang.Double.valueOf(rate.nn.doubleValue/alone) }
          works.replaceAll { (_, work) => java.lang.Double.valueOf(work.nn.doubleValue/alone) }
          perByte.set(java.lang.Double.valueOf(byte/alone))

    def written: Text =
      val lines: juc.ConcurrentLinkedQueue[Text] = juc.ConcurrentLinkedQueue()
      lines.add(s"byte\t$byte".tt)
      usual.forEach { (key, value) => lines.add(s"usual\t${key.nn}\t${value.nn.doubleValue}".tt) }
      rates.forEach { (key, value) => lines.add(s"rate\t${key.nn}\t${value.nn.doubleValue}\t${exposure(key.nn.s.toInt)}".tt) }
      seen.forEach { (key, value) => if !rates.containsKey(key.nn) then lines.add(s"seen\t${key.nn}\t${value.nn.doubleValue}".tt) }

      works.forEach: (key, value) =>
        val times: Int = Optional(counts.get(key.nn)).lay(1)(_.intValue)
        lines.add(s"work\t${key.nn}\t${value.nn.doubleValue}\t$times".tt)

      List.build[Text] { list => lines.forEach { line => list.add(line.nn) } }.join(t"", t"\n", t"\n")

    def read(text: Text): Unit =
      text.cut(t"\n").each: line =>
        try
          line.cut(t"\t") match
            case t"byte" :: value :: _ =>
              perByte.set(java.lang.Double.valueOf(value.s.toDouble))

            case t"rate" :: count :: value :: time :: _ =>
              rates.put(count, java.lang.Double.valueOf(value.s.toDouble))
              seen.put(count, java.lang.Double.valueOf(time.s.toDouble))

            case t"usual" :: count :: value :: _ =>
              usual.put(count, java.lang.Double.valueOf(value.s.toDouble))

            case t"seen" :: count :: time :: _ =>
              seen.put(count, java.lang.Double.valueOf(time.s.toDouble))

            case t"work" :: step :: value :: times :: _ =>
              works.put(step, java.lang.Double.valueOf(value.s.toDouble))
              counts.put(step, java.lang.Integer.valueOf(times.s.toInt))

            case _ =>
              ()
        catch case _: Exception => ()

  object Model:
    private def file: java.nio.file.Path =
      java.nio.file.Paths.get
        ( java.lang.System.getProperty("user.home").nn, ".local", "state", "fury", "model",
          Telemetry.machine.s+".tsv" )
      . nn

    // The model of this machine, as it was last kept.
    lazy val here: Model =
      val model: Model = Model(java.lang.Runtime.getRuntime.nn.availableProcessors)
      try model.read(String(java.nio.file.Files.readAllBytes(file), "UTF-8").tt) catch case _: Exception => ()
      model

    def keep(): Unit =
      if Telemetry.recording then try
        java.nio.file.Files.createDirectories(file.getParent)
        java.nio.file.Files.write(file, here.written.s.getBytes("UTF-8"))
      catch case _: Exception => ()

  // How much more work the machine must do, with one more step, for that step to be worth
  // starting; how little it must have seen of a number of steps to try it regardless; and
  // how full a heap is too full to start another in.
  val margin: Double = 0.03
  val untried: Double = 30.0
  val full: Double = 0.85

  // What another program's busy core costs, in steps: a compiler keeps about one and a half
  // cores busy, with its collector and its JIT compiler.
  val appetite: Double = 1.5

  // Of the steps which are ready, the one to start now, or none.
  // A build which began after another starts nothing while that one has a step waiting.
  def decide(policy: Policy, ready: List[Task], state: State): Optional[Task] = policy match
    case _ if state.elder > 0 =>
      Unset

    case Policy.Learned =>
      decide(Model.here, ready, state)

    case Policy.Fixed(width, order) =>
      if ready.nil || (state.local.max(state.active) >= width && state.spare == 0) then Unset else
        var best: Optional[Task] = Unset

        ready.each: task =>
          val better: Boolean = best.lay(true): best =>
            order match
              case Order.Planned  => false
              case Order.Critical => task.chain > best.chain
              case Order.Largest  => task.bytes > best.bytes

          if better then best = task

        best

  // Whether a machine does more with some number of steps beyond those it has. One more may
  // seem to gain nothing where several more do: what was learned of each number is rough,
  // since different steps were compiled beside each, and a dip between two numbers would
  // otherwise hold a build below the one it does best at.
  def ahead(model: Model, busy: Double): Boolean =
    val most: Int = Telemetry.cores*2
    val now: Double = model.throughput(busy)*(1.0 + margin)
    var more: Double = 1.0
    var gain: Boolean = false

    while !gain && busy + more <= most do
      gain = model.throughput(busy + more) > now
      more += 1.0

    gain

  // A step a build has yet to finish, as a forecast needs it: the work it has left, in the
  // seconds it would take alone, the weight of the heaviest chain from it, the steps it
  // waits for which are not finished either, and whether it is being compiled already.
  case class Pending(step: Text, work: Double, chain: Double, needs: List[Text], begun: Boolean)

  // How long the rest of a build would take with at most a number of steps compiled at
  // once, by what was learned of this machine: the build is played forward, the step with
  // the heaviest chain started whenever there is room, and every step compiled at the rate
  // learned for as many as are being compiled with it. `beside` is how many steps' worth
  // other programs are doing.
  def forecast(model: Model, pending: List[Pending], width: Int, beside: Double): Double =
    val left: ju.HashMap[Text, java.lang.Double] = ju.HashMap()
    val blockers: ju.HashMap[Text, java.lang.Integer] = ju.HashMap()
    val waiters: ju.HashMap[Text, ju.ArrayList[Pending]] = ju.HashMap()
    val running: ju.ArrayList[Pending] = ju.ArrayList()

    val ready: ju.PriorityQueue[Pending] =
      ju.PriorityQueue[Pending](16, new ju.Comparator[Pending]:
        def compare(one: Pending | Null, other: Pending | Null): Int =
          java.lang.Double.compare(other.nn.chain, one.nn.chain))

    pending.each: task =>
      left.put(task.step, java.lang.Double.valueOf(task.work.max(0.0)))

    pending.each: task =>
      var count: Int = 0

      task.needs.each: need =>
        if left.containsKey(need) then
          count += 1
          var list: ju.ArrayList[Pending] | Null = waiters.get(need)

          if list == null then
            val made: ju.ArrayList[Pending] = ju.ArrayList()
            waiters.put(need, made)
            list = made

          list.nn.add(task)

      blockers.put(task.step, java.lang.Integer.valueOf(count))
      if task.begun then running.add(task) else if count == 0 then ready.add(task)

    def release(task: Pending): Unit =
      val list: ju.ArrayList[Pending] | Null = waiters.get(task.step)

      if list != null then
        var index: Int = 0

        while index < list.size do
          val waiter: Pending = list.get(index).nn
          val count: Int = blockers.get(waiter.step).nn.intValue - 1
          blockers.put(waiter.step, java.lang.Integer.valueOf(count))
          if count == 0 then ready.add(waiter)
          index += 1

    var time: Double = 0.0
    var more: Boolean = true

    while more do
      // A step with no work to do takes no room, and is over as it starts.
      while !ready.isEmpty && (running.size < width || left.get(ready.peek.nn.step).nn.doubleValue <= 0.0) do
        val task: Pending = ready.poll.nn
        if left.get(task.step).nn.doubleValue <= 0.0 then release(task) else running.add(task)

      if running.isEmpty then more = false else
        val rate: Double = model.rate(running.size + beside).max(0.01)
        var least: Double = java.lang.Double.MAX_VALUE
        var index: Int = 0

        while index < running.size do
          least = least.min(left.get(running.get(index).nn.step).nn.doubleValue)
          index += 1

        time += least/rate
        index = running.size - 1

        while index >= 0 do
          val task: Pending = running.get(index).nn
          val rest: Double = left.get(task.step).nn.doubleValue - least

          if rest <= 0.000001 then
            running.remove(index)
            left.put(task.step, java.lang.Double.valueOf(0.0))
            release(task)
          else left.put(task.step, java.lang.Double.valueOf(rest))

          index -= 1

    time

  // How much longer than the shortest forecast one may be, and be taken for as short.
  val nicety: Double = 0.005

  // How many steps a build should have compiling at once to end soonest: the least number
  // whose forecast is as short as any. More steps at once do more work in all, and make each
  // step slower; which matters more depends on the shape of what is left, so that a chain is
  // compiled a step at a time and a broad build as many at once as the machine gains by.
  def aim(model: Model, pending: List[Pending], beside: Double): Int =
    val most: Int = Telemetry.cores*2
    val spans: ju.ArrayList[java.lang.Double] = ju.ArrayList()
    spans.add(java.lang.Double.valueOf(0.0))
    var least: Double = java.lang.Double.MAX_VALUE
    var count: Int = 1

    while count <= most do
      val span: Double = forecast(model, pending, count, beside)
      spans.add(java.lang.Double.valueOf(span))
      least = least.min(span)
      count += 1

    count = 1
    while count < most && spans.get(count).nn.doubleValue > least*(1.0 + nicety) do count += 1
    count

  // Whether this machine would do better with one more step than it is compiling: by what
  // the build has left, where that is known, and otherwise by what the machine does in all.
  def roomy(model: Model, state: State): Boolean =
    val beside: Double = state.outside/appetite
    val busy: Double = state.active + beside

    val gain: Boolean =
      if state.aim > 0 then state.active < state.aim
      else ahead(model, busy.max(0.01))

    val trial: Boolean =
      state.outside < 0.5 && state.active < Telemetry.cores && model.exposure(state.active + 1) < untried

    state.active <= 0 || (state.pressure <= full && (gain || trial))

  // How many steps a machine would compile at once, when no other program is busy.
  def best(model: Model): Int =
    val most: Int = Telemetry.cores*2
    var peak: Double = 0.0
    var count: Int = 1

    while count <= most do
      peak = peak.max(model.throughput(count.toDouble))
      count += 1

    count = 1
    while count < most && model.throughput(count.toDouble)*(1.0 + margin) < peak do count += 1
    count

  // The step most waits on is started if this machine has room for it, or a link has.
  def decide(model: Model, ready: List[Task], state: State): Optional[Task] =
    var best: Optional[Task] = Unset
    ready.each { task => if best.lay(true)(task.chain > _.chain) then best = task }
    if roomy(model, state) || state.spare > 0 then best else Unset
