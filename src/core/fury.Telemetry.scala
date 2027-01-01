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

import java.lang.management as jlm

import soundness.*

import probates.cancelProbate

// What a build measures of itself, for the scheduler to learn from: each step as it is known
// before it is compiled, when each started and ended and how, and the state of the machine
// once a second and at each of those moments. It is appended to a file for this machine,
// beside nothing the cache keeps, so that clearing the cache forgets none of it.
//
// A record is a line of fields with tabs between them, and its first field says what it is:
//
//   build   id, label, universe, policy, cores, the heap's limit, whether it was forced, time
//   task    id, step, files, bytes, dependents, chain
//   edge    id, step, a step it needs
//   start   id, step, then a sample
//   end     id, step, where, how it ended, the compiler's time, then a sample
//   sample  id, then a sample
//   done    id, the build's time in milliseconds
//
// A sample is: milliseconds since the build began; steps compiling here; steps this build
// waits on; the system's CPU use and this process's, each from 0 to 1; the load average; the
// heap used and committed; the collectors' count and milliseconds, the bytes every thread
// has allocated, this process's CPU time in nanoseconds and the JIT compiler's time, each
// since the daemon started; and the machine's free memory.
//
// What is asked of the JVM's own management beans here is what neither Soundness nor
// Pyrocosm's `Platform` has a way to ask: the CPU's use by the system and by this process,
// the collectors' counts and times, the JIT compiler's time, what every thread has allocated,
// the machine's free memory and how full each pool of the heap was when last collected.
object Telemetry:
  // A file which Fury keeps for this machine and cannot make again, by its names beneath
  // Fury's state directory, which is Pyrocosm's to place (`Fury.statePath`):
  // `$XDG_STATE_HOME/fury`, which is `~/.local/state/fury` where that is not set. The
  // daemon's own environment is asked, and no invocation's: what is kept there is the
  // daemon's, whichever command started it, and is read before any command is run.
  def kept(names: Text*): Text =
    import environments.javaBaseEnvironment
    unsafely(Fury.statePath(names*).assume).encode

  val machine: Text = pyrocosm.Platform.hostname

  def file: Text = kept(t"telemetry", t"$machine.log")

  private val system: com.sun.management.OperatingSystemMXBean =
    jlm.ManagementFactory.getOperatingSystemMXBean.asInstanceOf[com.sun.management.OperatingSystemMXBean]

  private val threads: com.sun.management.ThreadMXBean =
    jlm.ManagementFactory.getThreadMXBean.asInstanceOf[com.sun.management.ThreadMXBean]

  private val serial: Atomic[Long] = Atomic(0L)

  // Whether anything is written, or learned: not while Fury's own tests run.
  private val muted: Atomic[Boolean] = Atomic(false)
  def mute(): Unit = muted() = true
  def recording: Boolean = !muted()

  // Something which happened beside any one build, as a line of its own file.
  private val events: Mutex = Mutex()

  def event(line: Text): Unit = events:
    if recording
    then Disk.append(kept(t"telemetry", t"$machine.events.log"), t"${now().long}\t$line\n")

  // A number as a record has always had it, which is as the JVM writes it.
  private def real(value: Double): Text = value.toString.tt

  def cores: Int = pyrocosm.Platform.cores
  def limit: Long = pyrocosm.Platform.heapLimit.long

  // The collectors' count and time, over all of them.
  private def collections(): (Long, Long) =
    var count: Long = 0L
    var millis: Long = 0L

    jlm.ManagementFactory.getGarbageCollectorMXBeans.nn.forEach: bean =>
      count += bean.nn.getCollectionCount.max(0L)
      millis += bean.nn.getCollectionTime.max(0L)

    (count, millis)

  private def jit(): Long =
    try jlm.ManagementFactory.getCompilationMXBean.nn.getTotalCompilationTime catch case _: Exception => 0L

  private def allocated(): Long =
    try threads.getTotalThreadAllocatedBytes catch case _: Throwable => 0L

  // `file` is where the records are added, or nothing for a session which writes nowhere.
  // What is recorded is held until the next sample is taken, which is once a second, and is
  // then added to the file in one step, as it is when the session is closed.
  final class Recording(val id: Text, locals: Atomic[Int], file: Optional[Text]):
    private val began: Long = now().long
    private val waited: Atomic[Int] = Atomic(0)
    private val open: Atomic[Boolean] = Atomic(true)
    private val mutex: Mutex = Mutex()
    private val held: Atomic.Ref[List[Text]] = Atomic.Ref(Nil)

    // What is remembered for the model: how many steps were being compiled at each moment
    // something was recorded, each step's size, and when each began and ended here.
    private val moments: Atomic.Ref[List[(Long, Int)]] = Atomic.Ref(Nil)
    private val sizes: TrieMap[Text, Long] = TrieMap()
    private val begun: TrieMap[Text, Long] = TrieMap()
    private val ended: TrieMap[Text, Long] = TrieMap()
    private val others: Atomic.Ref[Double] = Atomic.Ref(0.0)

    // The system's CPU use and this process's, each from 0 to 1 of every core, as they were
    // over the last second: the system's is asked for once a second and in one place, since
    // what is asked is the use since it was last asked.
    private val whole: Atomic.Ref[Double] = Atomic.Ref(0.0)
    private val own: Atomic.Ref[Double] = Atomic.Ref(0.0)

    // How many cores other programs keep busy beyond what is usual, smoothed over a few seconds.
    def outside: Double = others()

    // How full the heap was when it was last collected, which is how much of it is in use
    // and not merely not yet collected.
    def pressure: Double =
      var used: Long = 0L

      jlm.ManagementFactory.getMemoryPoolMXBeans.nn.forEach: pool =>
        if pool.nn.getType == jlm.MemoryType.HEAP then
          val usage: jlm.MemoryUsage | Null = pool.nn.getCollectionUsage
          if usage != null then used += usage.getUsed.max(0L)

      used.toDouble/limit.max(1L)

    private def sample(): Text =
      val heap: pyrocosm.Platform.Heap = pyrocosm.Platform.heap
      val (count, millis) = collections()

      val moment: Long = now().long - began
      moments.since((moment, locals()) :: _)
      val average: Double = pyrocosm.Platform.loadAverage.or(-1.0)
      val load: Text = t"${real(whole())}\t${real(own())}\t${real(average)}"

      val memory: Text =
        t"${heap.used.long}\t${heap.allocated.long}\t$count\t$millis\t${allocated()}"

      val process: Text = t"${system.getProcessCpuTime}\t${jit()}\t${system.getFreeMemorySize}"
      val others: Text = t"${real(outside)}\t${real(pressure)}"
      t"$moment\t${locals()}\t${waited()}\t$load\t$memory\t$process\t$others"

    private def write(line: Text): Unit = mutex:
      if open() then held.since(line :: _)

    // What is held is added to the file, in the order it was recorded.
    private def flush(): Unit = mutex:
      val lines: List[Text] = held.swap(Nil).reverse
      if !lines.nil then file.let(Disk.append(_, lines.join(t"", t"\n", t"\n")))

    // The record a session begins with.
    def head(line: Text): Unit = write(line)

    def task(task: Scheduling.Task, needs: List[Text]): Unit =
      sizes(task.step) = task.bytes
      val size: Text = t"${task.files}\t${task.bytes}"
      write(t"task\t$id\t${task.step}\t$size\t${task.dependents}\t${real(task.chain)}")
      needs.each { need => write(t"edge\t$id\t${task.step}\t$need") }

    def start(step: Text): Unit =
      waited.since(_ + 1)
      begun(step) = now().long - began
      write(t"start\t$id\t$step\t${sample()}")

    def end(step: Text, where: Text, outcome: Text, millis: Long): Unit =
      waited.since(_ - 1)
      if where == t"here" && outcome == t"compiled" then ended(step) = now().long - began
      write(t"end\t$id\t$step\t$where\t$outcome\t$millis\t${sample()}")

    def tick(): Unit =
      val mine: Double = system.getProcessCpuLoad
      val all: Double = system.getCpuLoad

      // Where the system will not say, nothing is known of other programs, and none is assumed.
      if all >= 0.0 && all <= 1.0 then
        whole() = all
        own() = mine
        val idle: Double = (all - mine).max(0.0)*cores
        val compiling: Int = locals()
        if recording then Scheduling.Model.here.accustom(compiling, idle)

        // What other programs are doing beyond what they usually do beside so many steps.
        val extra: Double = Scheduling.Model.here.beyond(compiling, idle)
        others() = outside + 0.3*(extra - outside)

      write(t"sample\t$id\t${sample()}")
      flush()

    // Each step which was compiled here, with the seconds it spent among each number of steps.
    def observations(prefix: Text): List[Scheduling.Observation] =
      val times: List[(Long, Int)] = moments().reverse

      List.build[Scheduling.Observation]: observations =>
        ended.foreach: (step, finish) =>
          val start: Long = begun.getOrElse(step, -1L)

          if start >= 0L then
            var spans: List[(Int, Double)] = Nil
            var last: Long = start
            var count: Int = 1

            def span(until: Long): Unit =
              if until > last then
                val among: Int = count.max(1)
                val seconds: Double = (until - last)/1000.0

                spans =
                  if !spans.exists(_(0) == among) then (among, seconds) :: spans
                  else spans.map: (steps, held) =>
                    if steps == among then (steps, held + seconds) else (steps, held)

                last = until

            times.each: (time, compiling) =>
              if time <= start then count = compiling
              else if time < finish then
                span(time)
                count = compiling

            span(finish)

            val bytes: Long = sizes.getOrElse(step, 0L)
            observations.add(Scheduling.Observation(t"$prefix$step", bytes, spans.reverse))

    def close(): Unit =
      write(t"done\t$id\t${now().long - began}")
      flush()
      open() = false

    def running: Boolean = open()

  // A session for one build, which samples the machine once a second until it is closed. One
  // which cannot write where it would writes nowhere, and the build is none the worse.
  def open(label: Text, universe: Text, policy: Text, fresh: Boolean, locals: Atomic[Int])
  :   Recording =

    val id: Text = t"${now().long}-${serial.since(_ + 1L)}"
    val session: Recording = Recording(id, locals, if recording then file else Unset)
    val forced: Text = if fresh then t"true" else t"false"
    session.head(t"build\t$id\t$label\t$universe\t$policy\t$cores\t$limit\t$forced\t${now().long}")

    // The sampler is under no supervisor: a build does not wait for it to end, and it ends
    // by itself within a second of the session's being closed.
    given Monitor =
      scala.caps.unsafe.unsafeAssumePure:
        scala.caps.unsafe.unsafeDiscardUses(unsupervised.orphanMonitor)

    val sampler: Task[Unit] =
      scala.caps.unsafe.unsafeAssumePure:
        async:
          while session.running do
            snooze(1.0*Second)
            if session.running then session.tick()

    session
