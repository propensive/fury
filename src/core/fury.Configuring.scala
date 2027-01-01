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

import pyrocosm.Digests

// What a source file is compiled with (doc/lsp.md §3): the build file which encloses it, the
// module whose sources it is among, the universe an editor is shown that module for, and
// what that module's compiler is given, as the `editor` block of the build file chooses it.
// It is what a language server is told of a document, and all it is told of the build.
//
// Nothing is built to say it. What the module is compiled against is what the steps it
// needs last made, which is where a build leaves it (`Construction.Provision`, with nothing
// placed): so it is said at once, and says whether all of it is there to be read (`ready`).
// A step's output is said as the entry of the cache a build last pointed its link at, so
// that a step which is built anew changes what is said, and its `stamp`.
// It is asked each time a document is opened, so what is the same for as long as the build
// file is, is worked out once for each build file and module.
//
// **Not yet.** What a module's macros may know of how it is built
// (`-Xmacro-settings:build.manifest=…`) is left out: the file is named by the step's key,
// which is of what the steps before it made. What is kept of a build file is made again when
// the build file is, and not when something else a build is read from changes, as the
// environment does. A source in two modules is of the first an editor is shown.
object Configuring:
  // `compiler` is the tool the build file names for the module, and `release` the compiler
  // Fury in fact compiles with, whichever the build file asks for (`Construction`).
  // `classpath` has what the module is compiled against, and not what it makes, which is
  // `output`. `stamp` is a digest of everything else but `output`, and is the same for every
  // source of the module: what the module last made is nothing its sources are typed
  // against, so a module which is compiled again, as it is at each save, is not thereby
  // another to whoever types it. `needs` has the modules it is compiled against directly,
  // and `unbuilt` is whether something one of them makes, or one they need in turn, is not
  // there: what a build of them would make, and a build of the module is not wanted for.
  case class Configuration
    ( build:     Text,
      module:    Text,
      universe:  Text,
      compiler:  Text,
      release:   Text,
      options:   List[Text],
      classpath: List[Text],
      sources:   List[Text],
      output:    Text,
      ready:     Boolean,
      stamp:     Text,
      needs:     List[Text] = Nil,
      unbuilt:   Boolean    = false )

  // A module an editor may be shown a source of: its step, the universe it is shown for,
  // and the globs which name its Scala sources, for that universe and the block's choices.
  private case class Shown(step: Plan.Step, universe: Text, globs: List[Text])

  // What does not change of a module's configuration while its build file does not: the
  // tool which compiles it, every option its compiler is given, the jars its plugins are,
  // what it is compiled against and where what it makes is kept, each step's as the link to
  // what was last made of it, beneath `home`; the globs which name the sources of the steps
  // it `needs`, which are not its own, and the steps it is compiled against itself
  // (`direct`); and whether everything it takes from beyond the build is had, without
  // which something is on no classpath.
  private case class Settled
    ( compiler:  Text,
      options:   List[Text],
      jars:      List[Text],
      classpath: List[Text],
      output:    Text,
      home:      Text,
      needs:     List[Text],
      direct:    List[Text],
      whole:     Boolean )

  // What is kept of one build file, as it was last read.
  private class Index
    ( val reading: Buildfile.Reading,
      val build:   Model.Build,
      val root:    Text,
      val choices: Recipe.Choices,
      val shown:   List[Shown] ):

    val settled: TrieMap[Text, Settled] = TrieMap()

  private val indexes: TrieMap[Text, Index] = TrieMap()

  // Whether a glob names a file, beneath `root`: as `Construction.files` would find it, but
  // by its name alone, so that a file which was made a moment ago is named too.
  def names(root: Text, glob: Text, file: Text): Boolean =
    val whole: Text = t"$root/$glob"

    if whole.ends(t"/**") then file.starts(whole.skip(2, Rtl))
    else if whole.contains(t"/**/*") then whole.cut(t"/**/*") match
      case directory :: ending :: Nil if !ending.contains(t"/") =>
        file.starts(t"$directory/") && file.ends(ending)

      case _ =>
        false
    else whole.cut(t"/*") match
      case directory :: ending :: Nil if !ending.contains(t"/") =>
        Disk.parent(file) == directory && file.ends(ending)

      case _ =>
        file == whole

  // The modules an editor is shown, each for the universe it is shown for; and then every
  // other module of the build, for the universe it would be built for alone: a source of a
  // module the block leaves out is a document all the same.
  private def index(reading: Buildfile.Reading, build: Model.Build): Index =
    val root: Text = reading.file.parent.let(_.encode).or(t"/")
    val choices: Recipe.Choices = Editing.choices(build)

    val slices: List[Editing.Slice] = Editing.slices(build)

    val unshown: List[Text] =
      build.project.bind: project =>
        project.module.filter(!Rust.made(_)).map(_.name).map(Plan.Step(project.id, _).reference)

    val others: List[Editing.Slice] =
      unshown.filter { name => !slices.exists(_.modules.has(name)) }.map: name =>
        Editing.Slice(Building.universe(build, name), List(name))

    val recipes: Map[Text, Map[Plan.Step, Recipe]] = Map.build: recipes =>
      (slices + others).each: slice =>
        if !recipes.defines(slice.universe)
        then recipes(slice.universe) = Recipe(build, slice.universe, choices)

    val shown: List[Shown] =
      (slices + others).bind: slice =>
        slice.modules.bind: name =>
          Plan.local(name, t"").lay(List[Shown]()): step =>
            recipes.at(slice.universe).let(_.at(step)).lay(List[Shown]()): recipe =>
              if recipe.sources.nil then Nil else List(Shown(step, slice.universe, recipe.sources))

    Index(reading, build, root, choices, shown)

  // What is kept of the build file which encloses `path`, made again if the file has been
  // read again since.
  private def indexed(path: Text): Optional[Index] =
    Buildfile.in(Disk.parent(path)).let: reading =>
      reading.build.let: build =>
        val file: Text = reading.file.encode

        indexes.get(file).filter(_.reading eq reading).getOrElse:
          val made: Index = index(reading, build)
          indexes(file) = made
          made

  // The build file, the module and the universe of a source file, if it is one of a build's.
  def module(path: Text): Optional[(Text, Text, Text)] =
    indexed(path).let: index =>
      index.shown.seek { shown => shown.globs.exists(names(index.root, _, path)) }.let: shown =>
        (index.reading.file.encode, shown.step.reference, shown.universe)

  private def settle(index: Index, shown: Shown)(using Environment): Optional[Settled] =
    Plan.of(index.build, List(shown.step.reference), shown.universe) match
      case plan: Plan.Planned =>
        val provision: Construction.Provision =
          Construction.Provision(index.build, plan, index.root, index.choices)

        provision.recipes.at(shown.step).let: recipe =>
          val compiler: Text =
            recipe.said.map(_.tool.name).seek(Builtins.compilers.has(_)).or(t"scalac")

          val jars: List[Text] = recipe.plugins.map(provision.packed(_))

          val options: List[Text] =
            provision.stated(recipe) + jars.map { jar => t"-Xplugin:$jar" } + provision.rooted

          // What a step of the plan takes from beyond the build, and the module itself is
          // supplied with, is all there; and so is the platform it is hosted on.
          val whole: Boolean =
            provision.hosting(shown.step).nil && provision.order.all: step =>
              provision.recipes.at(step).lay(true): needed =>
                val own: List[Model.Dependency] =
                  if step == shown.step then needed.supplied else Nil

                (needed.external + own).all(provision.beyond(_).present)

          val needs: List[Text] =
            provision.order.filter(_ != shown.step).bind: step =>
              provision.recipes.at(step).lay(List[Text]())(_.sources)

          val direct: List[Text] =
            import sortingAlgorithms.timsort
            plan.steps.successors(shown.step).to[List].map(_.reference).order(_.s)

          val settled: Settled =
            Settled
              ( compiler, options, jars, provision.classpath(recipe),
                t"${provision.kept(shown.step)}/classes", provision.home, needs, direct, whole )

          // What is not yet fetched would not be missed later: it is settled again until
          // nothing is wanting.
          if whole then index.settled(shown.step.reference) = settled
          settled

      case _ =>
        Unset

  // What is kept of the build file which encloses `path`, the module which has it as a
  // source, and what is settled of that module.
  private def located(path: Text)(using Environment): Optional[(Index, Shown, Settled)] =
    indexed(path).let: index =>
      index.shown.seek { shown => shown.globs.exists(names(index.root, _, path)) }.let: shown =>
        val kept: Optional[Settled] =
          index.settled.get(shown.step.reference).getOrElse(Unset)

        kept.or(settle(index, shown)).let((index, shown, _))

  // The configuration of the source file at `path`, which is absolute; or nothing, if no
  // build file encloses it, the build file cannot be read, or no module has it as a source.
  // It is `ready` when everything the module is compiled against is there to be read: each
  // step it needs has been built, each plugin packed, and what is from beyond the build
  // fetched.
  def of(path: Text)(using Environment): Optional[Configuration] =
    located(path).let: (index, shown, settled) =>
      val name: Text = shown.step.reference

      // What a step last made is said as where it is, and not as the link to it: what
      // is made anew is then somewhere else, and whoever is told can see that it is. A
      // step which was never made is said as its link, which is not there.
      def made(entry: Text): Text =
        if entry.starts(t"${settled.home}/") then Disk.aim(entry).or(entry) else entry

      val classpath: List[Text] = settled.classpath.map(made(_))
      val output: Text = made(settled.output)
      val sources: List[Text] = shown.globs.bind(Construction.files(index.root, _))
      val build: Text = index.reading.file.encode
      val ready: Boolean = settled.whole && (classpath + settled.jars).all(Disk.exists(_))

      // What a step of the build makes is beneath `home`, and is there once it is built.
      val unbuilt: Boolean =
        settled.classpath.filter(_.starts(t"${settled.home}/")).exists(!Disk.exists(_))

      // Of the module and not of the source which was asked about: every source of a
      // module has one stamp.
      val stamp: Text =
        Digests.of
          ( build, name, shown.universe, settled.compiler, Dotty.version,
            settled.options.join(t"\n"), classpath.join(t"\n"), sources.join(t"\n"),
            if ready then t"ready" else t"wanting" )

      Configuration
        ( build, name, shown.universe, settled.compiler, Dotty.version, settled.options,
          classpath, sources, output, ready, stamp, settled.direct, unbuilt )

  // What a build of the module of the source at `path` would read of the steps it needs,
  // which are not its own: a digest of the build file and of each of their sources, as each
  // was last written. While it is the same, a build which could not make what the module is
  // compiled against would fail to again.
  def state(path: Text)(using Environment): Optional[Text] = read(path, false)

  // And what a build of the module itself would read: its own sources too.
  def whole(path: Text)(using Environment): Optional[Text] = read(path, true)

  private def read(path: Text, own: Boolean)(using Environment): Optional[Text] =
    located(path).let: (index, shown, settled) =>
      def written(file: Text): Text = t"$file ${Disk.modified(file).or(0L)}"
      val globs: List[Text] = if own then settled.needs + shown.globs else settled.needs
      val sources: List[Text] = globs.bind(Construction.files(index.root, _))

      Digests.of(written(index.reading.file.encode), sources.map(written(_)).join(t"\n"))
