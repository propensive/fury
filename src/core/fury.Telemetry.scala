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
import java.util.concurrent as juc
import java.util.concurrent.atomic as juca

import soundness.*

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
object Telemetry:
  // A file which Fury keeps for this machine and cannot make again, by its names beneath
  // Fury's state directory, which is Pyrocosm's to place (`Fury.statePath`):
  // `$XDG_STATE_HOME/fury`, which is `~/.local/state/fury` where that is not set. The
  // daemon's own environment is asked, and no invocation's: what is kept there is the
  // daemon's, whichever command started it, and is read before any command is run.
  def kept(names: Text*): java.nio.file.Path =
    import environments.javaBaseEnvironment
    java.nio.file.Paths.get(unsafely(Fury.statePath(names*).assume).encode.s).nn

  val machine: Text =
    try java.net.InetAddress.getLocalHost.nn.getHostName.nn.tt catch case _: Exception => t"localhost"

  def file: java.nio.file.Path = kept(t"telemetry", t"$machine.log")

  private val system: com.sun.management.OperatingSystemMXBean =
    jlm.ManagementFactory.getOperatingSystemMXBean.asInstanceOf[com.sun.management.OperatingSystemMXBean]

  private val threads: com.sun.management.ThreadMXBean =
    jlm.ManagementFactory.getThreadMXBean.asInstanceOf[com.sun.management.ThreadMXBean]

  private val serial: juca.AtomicLong = juca.AtomicLong(0L)

  // Whether anything is written, or learned: not while Fury's own tests run.
  private val muted: juca.AtomicBoolean = juca.AtomicBoolean(false)
  def mute(): Unit = muted.set(true)
  def recording: Boolean = !muted.get

  // Something which happened beside any one build, as a line of its own file.
  def event(line: Text): Unit = synchronized:
    if recording then try
      val events: java.nio.file.Path = file.resolveSibling(machine.s+".events.log").nn
      java.nio.file.Files.createDirectories(events.getParent)
      val text: String = s"${java.lang.System.currentTimeMillis}\t${line.s}\n"

      java.nio.file.Files.write
        ( events, text.getBytes("UTF-8"), java.nio.file.StandardOpenOption.CREATE,
          java.nio.file.StandardOpenOption.APPEND )
    catch case _: Exception => ()

  def cores: Int = java.lang.Runtime.getRuntime.nn.availableProcessors
  def limit: Long = java.lang.Runtime.getRuntime.nn.maxMemory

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

  final class Recording(val id: Text, locals: juca.AtomicInteger, writer: java.io.Writer):
    private val began: Long = java.lang.System.currentTimeMillis
    private val waited: juca.AtomicInteger = juca.AtomicInteger(0)
    private val open: juca.AtomicBoolean = juca.AtomicBoolean(true)

    // What is remembered for the model: how many steps were being compiled at each moment
    // something was recorded, each step's size, and when each began and ended here.
    private val moments: juc.ConcurrentLinkedQueue[(Long, Int)] = juc.ConcurrentLinkedQueue()
    private val sizes: juc.ConcurrentHashMap[Text, java.lang.Long] = juc.ConcurrentHashMap()
    private val begun: juc.ConcurrentHashMap[Text, java.lang.Long] = juc.ConcurrentHashMap()
    private val ended: juc.ConcurrentHashMap[Text, java.lang.Long] = juc.ConcurrentHashMap()
    private val others: juca.AtomicReference[java.lang.Double] = juca.AtomicReference(java.lang.Double.valueOf(0.0))

    // The system's CPU use and this process's, each from 0 to 1 of every core, as they were
    // over the last second: the system's is asked for once a second and in one place, since
    // what is asked is the use since it was last asked.
    private val whole: juca.AtomicReference[java.lang.Double] = juca.AtomicReference(java.lang.Double.valueOf(0.0))
    private val own: juca.AtomicReference[java.lang.Double] = juca.AtomicReference(java.lang.Double.valueOf(0.0))

    // How many cores other programs keep busy beyond what is usual, smoothed over a few seconds.
    def outside: Double = others.get.nn.doubleValue

    // How full the heap was when it was last collected, which is how much of it is in use
    // and not merely not yet collected.
    def pressure: Double =
      var used: Long = 0L

      jlm.ManagementFactory.getMemoryPoolMXBeans.nn.forEach: pool =>
        if pool.nn.getType == jlm.MemoryType.HEAP then
          val usage: jlm.MemoryUsage | Null = pool.nn.getCollectionUsage
          if usage != null then used += usage.getUsed.max(0L)

      used.toDouble/limit.max(1L)

    private def sample(): String =
      val heap: jlm.MemoryUsage = jlm.ManagementFactory.getMemoryMXBean.nn.getHeapMemoryUsage.nn
      val (count, millis) = collections()

      val now: Long = java.lang.System.currentTimeMillis - began
      moments.add((now, locals.get))
      val load: String = s"${whole.get}\t${own.get}\t${system.getSystemLoadAverage}"
      val memory: String = s"${heap.getUsed}\t${heap.getCommitted}\t$count\t$millis\t${allocated()}"
      val process: String = s"${system.getProcessCpuTime}\t${jit()}\t${system.getFreeMemorySize}"
      s"$now\t${locals.get}\t${waited.get}\t$load\t$memory\t$process\t$outside\t$pressure"

    private def write(line: String): Unit = synchronized:
      if open.get then
        try
          writer.write(line)
          writer.write("\n")
        catch case _: Exception => ()

    def task(task: Scheduling.Task, needs: List[Text]): Unit =
      sizes.put(task.step, java.lang.Long.valueOf(task.bytes))
      write(s"task\t$id\t${task.step}\t${task.files}\t${task.bytes}\t${task.dependents}\t${task.chain}")
      needs.each { need => write(s"edge\t$id\t${task.step}\t$need") }

    def start(step: Text): Unit =
      waited.incrementAndGet()
      begun.put(step, java.lang.Long.valueOf(java.lang.System.currentTimeMillis - began))
      write(s"start\t$id\t$step\t${sample()}")

    def end(step: Text, where: Text, outcome: Text, millis: Long): Unit =
      waited.decrementAndGet()

      if where == t"here" && outcome == t"compiled" then
        ended.put(step, java.lang.Long.valueOf(java.lang.System.currentTimeMillis - began))
      write(s"end\t$id\t$step\t$where\t$outcome\t$millis\t${sample()}")

    def tick(): Unit =
      val mine: Double = system.getProcessCpuLoad
      val all: Double = system.getCpuLoad

      // Where the system will not say, nothing is known of other programs, and none is assumed.
      if all >= 0.0 && all <= 1.0 then
        whole.set(java.lang.Double.valueOf(all))
        own.set(java.lang.Double.valueOf(mine))
        val idle: Double = (all - mine).max(0.0)*cores
        val compiling: Int = locals.get
        if recording then Scheduling.Model.here.accustom(compiling, idle)

        // What other programs are doing beyond what they usually do beside so many steps.
        val extra: Double = Scheduling.Model.here.beyond(compiling, idle)
        others.set(java.lang.Double.valueOf(outside + 0.3*(extra - outside)))

      write(s"sample\t$id\t${sample()}")

    // Each step which was compiled here, with the seconds it spent among each number of steps.
    def observations(prefix: Text): List[Scheduling.Observation] =
      val times: List[(Long, Int)] = List.build { list => moments.forEach { moment => list.add(moment.nn) } }

      List.build[Scheduling.Observation]: observations =>
        ended.forEach: (step, finish) =>
          val start: Long = Optional(begun.get(step.nn)).lay(-1L)(_.longValue)

          if start >= 0L then
            val spans: juc.ConcurrentHashMap[java.lang.Integer, java.lang.Double] = juc.ConcurrentHashMap()
            var last: Long = start
            var count: Int = 1

            def span(until: Long): Unit =
              if until > last then
                val key: java.lang.Integer = java.lang.Integer.valueOf(count.max(1)).nn
                val held: Double = Optional(spans.get(key)).lay(0.0)(_.doubleValue)
                spans.put(key, java.lang.Double.valueOf(held + (until - last)/1000.0))
                last = until

            times.each: (time, compiling) =>
              if time <= start then count = compiling
              else if time < finish.nn.longValue then
                span(time)
                count = compiling

            span(finish.nn.longValue)

            val listed: List[(Int, Double)] =
              List.build { list => spans.forEach { (key, value) => list.add((key.nn.intValue, value.nn.doubleValue)) } }

            val bytes: Long = Optional(sizes.get(step.nn)).lay(0L)(_.longValue)
            observations.add(Scheduling.Observation(t"$prefix${step.nn}", bytes, listed))

    def close(): Unit =
      write(s"done\t$id\t${java.lang.System.currentTimeMillis - began}")

      synchronized:
        open.set(false)
        try writer.close() catch case _: Exception => ()

    def running: Boolean = open.get

  // A session for one build, which samples the machine once a second until it is closed. One
  // which cannot write where it would writes nowhere, and the build is none the worse.
  def open(label: Text, universe: Text, policy: Text, fresh: Boolean, locals: juca.AtomicInteger): Recording =
    val id: Text = t"${java.lang.System.currentTimeMillis}-${serial.incrementAndGet()}"

    val writer: java.io.Writer =
      if !recording then java.io.StringWriter() else try
        java.nio.file.Files.createDirectories(file.getParent)

        java.io.BufferedWriter
          ( java.io.OutputStreamWriter(java.io.FileOutputStream(file.toFile, true), "UTF-8"), 1 << 16 )
      catch case _: Exception => java.io.StringWriter()

    val session: Recording = Recording(id, locals, writer)
    val heading: String = s"build\t$id\t$label\t$universe\t$policy\t$cores\t$limit\t$fresh"

    try
      writer.write(s"$heading\t${java.lang.System.currentTimeMillis}\n")
    catch case _: Exception => ()

    val sampler: Runnable = () =>
      while session.running do
        try
          Thread.sleep(1000)
          session.tick()
        catch case _: Exception => ()

    val thread: Thread = Thread(sampler, "fury-telemetry")
    thread.setDaemon(true)
    thread.start()
    session
