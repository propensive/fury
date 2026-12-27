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

import sortingAlgorithms.timsort

import java.util.concurrent as juc
import java.util.concurrent.atomic as juca

// The builds this daemon has carried out and is carrying out, for whatever watches them: the
// web front-end shows each as a chart of its steps. A build tells its `Watch` how far each
// step's compiler has got and how each step ended, and nothing of what is watching; what
// watches reads the watch as often as it likes, and knows by its `revision` whether anything
// has changed since. The watches are in the daemon's memory alone, the newest first, and only
// the latest of them are kept.
object Builds:
  // How a step stands: not yet started, being compiled, done (compiled now, or before),
  // failed, or never attempted since a step it needs was not built.
  enum Standing:
    case Waiting, Compiling, Done, Failed, Skipped

  // How a build ended: the texts a watch's `outcome` has, which is empty while it runs.
  val built: Text = t"built"
  val failed: Text = t"failed"
  val abandoned: Text = t"abandoned"

  private val kept: Int = 50

  final class Watch
    ( val id:      Text,
      val label:   Text,
      val root:    Text,
      val started: Long,
      val steps:   Dag[Text],
      val weights: Map[Text, Double] ):

    private val standings: juc.ConcurrentHashMap[Text, Standing] = juc.ConcurrentHashMap()
    private val fractions: juc.ConcurrentHashMap[Text, java.lang.Double] = juc.ConcurrentHashMap()
    private val revisions: juca.AtomicLong = juca.AtomicLong(0L)
    private val outcomes: juca.AtomicReference[Text] = juca.AtomicReference(t"")
    private val endings: juca.AtomicLong = juca.AtomicLong(0L)
    private val finished: juca.AtomicInteger = juca.AtomicInteger(0)

    val count: Int = steps.nodes.size

    // The steps which are watched: a build may have others, which it left out as no work of
    // its own, and what it says of those is not kept.
    private val watched: java.util.HashSet[Text] = java.util.HashSet()
    steps.nodes.each(watched.add(_))

    // A step's compiler has got as far as `complete`, of one.
    def advance(step: Text, complete: Double): Unit =
      if watched.contains(step) then
        standings.put(step, Standing.Compiling)
        fractions.put(step, java.lang.Double.valueOf(complete.max(0.0).min(1.0)))
        revisions.incrementAndGet()

    // A step has ended, as `standing`.
    def end(step: Text, standing: Standing): Unit =
      if watched.contains(step) then
        standings.put(step, standing)
        if standing == Standing.Done then fractions.put(step, java.lang.Double.valueOf(1.0))
        finished.incrementAndGet()
        revisions.incrementAndGet()

    // The build is over, as `outcome`. It is over only once.
    def close(outcome: Text): Unit =
      if outcomes.compareAndSet(t"", outcome) then
        endings.set(java.lang.System.currentTimeMillis)
        revisions.incrementAndGet()

    def revision: Long = revisions.get
    def outcome: Text = outcomes.get.nn
    def running: Boolean = outcome == t""
    def ended: Int = finished.get

    // How long the build has taken, or took, in milliseconds.
    def elapsed: Long =
      val end: Long = endings.get
      (if end == 0L then java.lang.System.currentTimeMillis else end) - started

    def standing(step: Text): Standing = standings.getOrDefault(step, Standing.Waiting).nn

    def completion(step: Text): Double =
      val fraction: java.lang.Double | Null = fractions.get(step)
      if fraction == null then 0.0 else fraction.doubleValue

    // The steps which stand as `standing`, in the order of their names.
    def standing(standing: Standing): List[Text] =
      steps.nodes.to[List].filter(this.standing(_) == standing).order(_.s)

    // How much of the whole is done, each step counting for its weight.
    def fraction: Double =
      val all: List[Text] = steps.nodes.to[List]
      val total: Double = all.fold(0.0) { (sum, step) => sum + weights.at(step).or(0.0) }
      val done: Double = all.fold(0.0) { (sum, step) => sum + weights.at(step).or(0.0)*completion(step) }
      if total <= 0.0 then (if count == 0 then 1.0 else ended.toDouble/count) else done/total

  private val watches: juc.ConcurrentLinkedDeque[Watch] = juc.ConcurrentLinkedDeque()
  private val serial: juca.AtomicLong = juca.AtomicLong(0L)

  // A build which is starting, of the build file in `root`: its steps, each named by its
  // reference and pointing at those it needs, and the weight of each, which is how much of the
  // chart is its.
  def open(label: Text, root: Text, steps: Dag[Text], weights: Map[Text, Double]): Watch =
    val number: Long = serial.incrementAndGet()

    val watch =
      new Watch(t"$number", label, root, java.lang.System.currentTimeMillis, steps, weights)

    watches.addFirst(watch)
    while watches.size > kept do watches.pollLast()
    watch

  // What a build is given when nobody at a terminal asked for it (`Construction.unattended`):
  // whoever did ask sets `halt` to abandon it, as leaving its board would, and is told here of
  // each watch it opens, since one asking may be for several universes, each a build.
  final class Unattended():
    val halt: juca.AtomicBoolean = juca.AtomicBoolean(false)
    private val opened: juc.ConcurrentLinkedQueue[Watch] = juc.ConcurrentLinkedQueue()

    def note(watch: Watch): Unit = opened.add(watch)

    // The watches opened so far, the first first.
    def watches: List[Watch] = List.build: all => opened.forEach { watch => all.add(watch.nn) }

  // Every build which is kept, the newest first.
  def all: List[Watch] =
    List.build: all =>
      watches.forEach { watch => all.add(watch.nn) }
