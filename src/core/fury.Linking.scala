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

import org.scalajs.linker.interface.StandardConfig
import scala.scalanative.build.NativeConfig

import filesystemBackends.javaBaseFilesystem
import probates.cancelProbate
import systems.javaBaseSystem
import workingDirectories.javaBaseWorkingDirectory

// An artifact, made from what a step compiled: each type of artifact is a format which one of
// Anthology's toolchains reaches from the universe the step was compiled for, and the tools on
// the way are those of the releases Fury was built with.
//
//  - `js-app`, from `sjsir`: one script, which runs the `main` of `main-class` when it is
//    loaded, if one is named. `optimizer` is `fast` where nothing is said, which is the
//    linker's own; `none` is without it; and `closure` is with it and then through Google's
//    Closure compiler, without the checks a program in production does without.
//  - `wasi-component`, from `sjsir`: a WebAssembly component of the `world` it names, of the
//    WIT the module has as a source of the form `wit`. It needs `wasm-tools` and `wit-bindgen`.
//  - `wasi-oci`, from a component the module assembles: that component as an OCI artifact.
//  - `exe/<platform>`, from `nir`: an executable which runs the `main` of `main-class`, for the
//    platform of the machine which links it, and no other: nothing here links across platforms.
//    It needs `clang`, which is told where each library is which the step, or a step it
//    includes, has as an interface of the machine it runs on.
//  - `jvm-app`, from `jvm`: a jar of the step and all it runs with, which runs `main-class`.
//  - `xek/<platform>`, from `jvm`: that jar as an executable of xek's for one platform,
//    which is its client for that platform and then the jar. The client is the one xek has
//    published, fetched once and checked against the digest this release of xek has of it, so
//    an executable for any platform is made on any machine. It is started by a Java of at
//    least `java-min` (21), and of `java` (25) where the client is to fetch one, which is a
//    JRE unless `runtime` is `jdk`. `app-id` and `build-id` are what an upgrade is checked by.
//  - `xek`, from `jvm`: the same for every platform xek has a client for, in one file
//    which each platform's shell can run, and which unpacks the client for where it is run.
//  - `android-app`, from `jvm`: the same classes as an Android package, dexed and signed, whose
//    activity is `main-class`, and whose manifest is its settings: `package`, `label`,
//    `min-api`, `target-api`, `version-code`, `version-name`, and each `permission`.
object Linking:
  val script: Text = t"js-app"
  val component: Text = t"wasi-component"
  val image: Text = t"wasi-oci"
  val executable: Text = t"exe"
  val jar: Text = t"jvm-app"
  val apk: Text = t"android-app"
  val packaged: Text = t"xek"

  // A LIRA file of all a module made, with a section for every universe it is built for. It
  // is made from them all, and so from no one of them (`universe`): the build is of each, and
  // the file is assembled when they are all done (`Building`).
  val lira: Text = t"lira"

  val main: Text = t"main-class"
  val optimizer: Text = t"optimizer"
  val world: Text = t"world"

  def family(kind: Text): Text = kind.cut(t"/").head

  // The universe an artifact of a type is made from, where anything makes it: for an
  // executable, the one for its platform.
  def universe(kind: Text): Optional[Text] =
    val family: Text = this.family(kind)

    if family == script || family == component || family == image then Scalajs.universe
    else if family == executable then
      if kind.contains(t"/") then t"${Scalanative.universe}/${kind.skip(family.length + 1)}"
      else Scalanative.universe
    else if family == jar || family == apk || family == packaged then Plan.jvm
    else Unset

  // The universe an artifact of a module is made from: an executable of a crate is made from
  // what Rust's compiler makes for its platform, and not from Scala Native's.
  def universe(kind: Text, module: Model.Module): Optional[Text] =
    if family(kind) == executable && Rust.made(module) then Rust.realm(kind) else universe(kind)

  // The clients an executable of xek's is made of, each as the digest xek has of it: what
  // an executable is kept by, besides the jar.
  def clients(kind: Text): List[Text] =
    val family: Text = this.family(kind)

    val labels: List[Text] =
      if family != packaged then Nil
      else if !kind.contains(t"/") then xek.Client.labels
      else Builtins.clients.at(kind.skip(family.length + 1)).lay(List[Text]())(List(_))

    labels.map { label => t"client $label ${xek.Client.hashes.at(label).or(t"")}" }

  // The platform of the machine Fury runs on, as an executable's type names one, from what
  // Pyrocosm makes of the JVM's word for it (`Platform.host`), as `Rust.host` is. A system or
  // a processor which is none Fury knows is `unknown`, which nothing is linked for.
  def host: Text =
    val platform: pyrocosm.Platform = pyrocosm.Platform.host

    val system: Text = platform.os.lay(t"unknown"):
      case pyrocosm.Platform.Os.Macos   => t"darwin"
      case pyrocosm.Platform.Os.Windows => t"windows"
      case pyrocosm.Platform.Os.Linux   => t"linux"

    val processor: Text = platform.arch.lay(t"unknown"):
      case pyrocosm.Platform.Arch.Arm64 => t"arm64"
      case pyrocosm.Platform.Arch.X64   => t"amd64"

    t"$system/$processor"

  enum Linked:
    case Done(file: Text, bytes: Long, millis: Long, said: List[Text])
    case Failed(said: List[Text], millis: Long)

  // What is to be linked: the classes of the step and what they run with, the settings of the
  // artifact, and where it is to be. A component has the directory of its WIT, an image the
  // component it is made of and that component's WIT and world, and an Android package the
  // platform it is dexed against and the keystore it is signed by.
  case class Job
    ( kind:      Text,
      classes:   Text,
      classpath: List[Text],
      settings:  List[Model.Setting],
      scratch:   Text,
      file:      Text,
      wit:       Optional[Text] = Unset,
      made:      Optional[Text] = Unset,
      world:     Optional[Text] = Unset,
      platform:  Optional[Text] = Unset,
      keystore:  Optional[Text] = Unset,
      libraries: List[Text]     = Nil,
      lacking:   List[Text]     = Nil ):

    def setting(key: Text): Optional[Text] = settings.seek(_.key == key).let(_.value)
    def each(key: Text): List[Text] = settings.filter(_.key == key).map(_.value)

  // What the linker says which a reader wants: its warnings and its errors.
  private final class Hearing extends Loggable:
    type Self = Link.Event
    val said: java.util.concurrent.ConcurrentLinkedQueue[Text] =
      java.util.concurrent.ConcurrentLinkedQueue()

    def log(level: Log.Level, timestamp: Long, event: => Link.Event): Unit =
      if level == Log.Level.Warn || level == Log.Level.Fail then event match
        case Link.Event.Message(message) => said.add(message)
        case _                           => ()

  private def entry(path: Text): Classpath.Entry.Directory | Classpath.Entry.Jar =
    if java.nio.file.Files.isDirectory(java.nio.file.Path.of(path.s)) || path.ends(t"/")
    then Classpath.Entry.Directory(path)
    else Classpath.Entry.Jar(path)

  private val any: Artifact -> Boolean = _ => true

  private def script(edit: StandardConfig -> StandardConfig): Toolchain.Setting =
    Toolchain.Setting[StandardConfig](any)(edit)

  private def optimized(job: Job): List[Toolchain.Setting] =
    val chosen: Text = job.setting(optimizer).or(t"fast")

    List(script(_.withSourceMap(false))) +
      ( if chosen == t"none" then List(script(_.withOptimizer(false)))
        else if chosen != t"closure" then List(script(_.withOptimizer(true)))
        else
          List
            ( script(_.withOptimizer(true)),
              script(_.withClosureCompiler(true)),
              script(_.withSemantics(_.optimized)) ) )

  // One link. A tool names what it writes itself, so it writes into the job's scratch
  // directory, and what it made is moved to where the artifact is to be.
  def link(job: Job)(using Monitor, Environment): Linked =
    val started: Long = java.lang.System.currentTimeMillis
    def elapsed: Long = java.lang.System.currentTimeMillis - started
    val hearing: Hearing = Hearing()
    def said: List[Text] = hearing.said.to[List]
    val family: Text = this.family(job.kind)
    val parameter: Text = job.kind.skip(family.length + 1)
    def refused(reason: Text): Linked = Linked.Failed(List(reason), elapsed)

    def number(key: Text, otherwise: Int): Int =
      job.setting(key).let { value => safely(value.s.toInt) }.or(otherwise)

    try
      unsafely:
        given (Link.Event is Loggable) = hearing

        val emission: Deliverable =
          Deliverable.Emission
            ( job.classes.as[Path on Local], LocalClasspath(job.classpath.map(entry(_))*) )

        val entries: List[EntryPoint] =
          job.setting(main).lay(List[EntryPoint]()) { name => List(EntryPoint(Fqcn(name))) }

        val scratch: Path on Local = job.scratch.as[Path on Local]

        def moved(linked: Path on Local): Linked =
          val made = java.nio.file.Path.of(linked.encode.s).nn
          val target = java.nio.file.Path.of(job.file.s).nn
          java.nio.file.Files.createDirectories(target.getParent)
          java.nio.file.Files.move(made, target, java.nio.file.StandardCopyOption.REPLACE_EXISTING)
          Linked.Done(job.file, java.nio.file.Files.size(target), elapsed, said)

        def described: Optional[Wasi.World] =
          job.wit.let { wit => job.world.let { world => Wasi.World(wit.as[Path on Local], world) } }

        if family == script then
          moved:
            Toolchain(sjsEdges()).produce
              ( emission, Toolchain.Universe.Sjsir, anthology.Js(anthology.Js.Module.Script),
                scratch, optimized(job), entries )

        else if family == component then
          described.lay(refused(t"a component names its world, with set world, and has a wit source")):
            world =>
              given Wasi.World = world
              given WasiToolchain = WasiToolchain()

              moved:
                Toolchain(sjsEdges(), List(sjsEdges.wasi())).produce
                  ( emission, Toolchain.Universe.Sjsir, Wasi(Wasi.Version.Wasip2), scratch,
                    List(script(_.withCheckIR(true))) + optimized(job), Nil )

        else if family == image then
          val made: Optional[Linked] =
            job.made.let: component =>
              described.let: world =>
                given Wasi.World = world

                moved:
                  Toolchain(ociEdges()).produce
                    ( Deliverable.Product(component.as[Path on Local]),
                      Wasi(Wasi.Version.Wasip2), OciImage, scratch, Nil, Nil )

          made.or(refused(t"an image is of a component which the module assembles"))

        else if family == executable then
          if parameter != host
          then refused(t"this machine links for $host alone, and nothing here links across platforms")
          else if entries.nil then refused(t"an executable names what it runs, with set main-class")
          else if !job.lacking.nil then refused(job.lacking.join(t"; "))
          else Toolchain.Triple.host.lay(refused(t"nothing links for this machine")): triple =>
            val embedded: Toolchain.Setting =
              Toolchain.Setting[NativeConfig](any)(_.withEmbedResources(true))

            // Where the libraries are which the machine is to have, each a directory the
            // linker is to look in besides its own
            val told: List[Text] = job.libraries.map { directory => t"-L$directory" }

            val options: List[Toolchain.Setting] =
              if told.nil then Nil else
                val words: scala.Seq[String] = told.map(_.s).stdlib
                List(Toolchain.Setting[NativeConfig](any)(_.withLinkingOptions(words)))

            moved:
              Toolchain(nativeEdges()).produce
                ( emission, Toolchain.Universe.Nir, Artifact.Binary(triple), scratch,
                  List(embedded) + options, entries )

        else if family == jar then
          moved:
            Toolchain(jarEdges()).produce
              ( emission, Toolchain.Universe.Classfile, Artifact.Jar, scratch, Nil, entries )

        else if family == packaged then
          val single: Boolean = job.kind.contains(t"/")
          val label: Optional[Text] = Builtins.clients.at(parameter)

          if entries.nil then refused(t"an executable names what it runs, with set main-class")
          else if single && label.absent then refused(t"xek has no client for $parameter")
          else
            val delivery: xek.Packaging.Delivery =
              if single then xek.Packaging.Delivery.Native else xek.Packaging.Delivery.EmbedAll

            val minimum: Int = number(t"java-min", 21)
            val preferred: Int = number(t"java", minimum.max(25))

            val settings: List[Toolchain.Setting] =
              List
                ( xek.executableOptions.name(t"executable"),
                  xek.executableOptions.client.standard,
                  xek.executableOptions.java(minimum, preferred),
                  xek.executableOptions.buildId(number(t"build-id", 0).toLong) ) +
              label.lay(List[Toolchain.Setting]()) { label => List(xek.executableOptions.target(label)) }
              + (if job.setting(t"runtime") == t"jdk" then List(xek.executableOptions.bundle.jdk) else Nil)
              + job.setting(t"app-id").lay(List[Toolchain.Setting]()): id =>
                  List(xek.executableOptions.appId(id))

            if preferred < minimum then refused(t"the Java it prefers, $preferred, is before the least it runs on, $minimum")
            else
              moved:
                Toolchain(jarEdges(), xek.executableEdges()).produce
                  ( emission, Toolchain.Universe.Classfile, xek.Executable(delivery), scratch,
                    settings, entries )

        else if family == apk then
          if entries.nil then refused(t"an Android package names its activity, with set main-class")
          else job.setting(t"package").lay(refused(t"an Android package names itself, with set package")):
            name =>
              val settings: List[Toolchain.Setting] =
                List
                  ( apkOptions.minApi(number(t"min-api", 26)),
                    dexOptions.mode.release,
                    apkOptions.targetApi(number(t"target-api", 36)),
                    apkOptions.packageName(name),
                    apkOptions.label(job.setting(t"label").or(name)),
                    apkOptions.version
                      ( number(t"version-code", 1), job.setting(t"version-name").or(t"1.0") ) ) +
                  job.each(t"permission").map(apkOptions.permission(_)) +
                  job.platform.lay(List[Toolchain.Setting]()): jar =>
                    List(dexOptions.platform(jar.as[Path on Local]))
                  + job.keystore.lay(List[Toolchain.Setting]()): store =>
                    List(apkOptions.keystore(store, t"android", t"androiddebugkey", t"android"))

              moved:
                Toolchain(dexEdges(), apkEdges()).produce
                  ( emission, Toolchain.Universe.Classfile, Apk, scratch, settings, entries )

        else refused(t"nothing links ${job.kind} yet")

    catch
      case error: Link.Error =>
        val reason: Text = error.reason match
          case Link.Error.Reason.Failed(trace) => t"${trace.className}: ${trace.message.text}"
          case _                               => error.message.text

        Linked.Failed(said + List(reason), elapsed)

      case error: Error =>
        Linked.Failed(said + List(error.message.text), elapsed)

      case error: Exception =>
        Linked.Failed(said + List(error.toString.tt), elapsed)

  // A keystore to sign an Android package with for debugging, as Android's own tools make
  // one: made once, in Fury's cache, by the `keytool` of the JDK Fury runs on.
  // Where a library of the machine is, which is named as its `pkg-config` file is (`openssl`,
  // of `openssl.pc`): the directory which holds the first such file, or the first whose
  // version is the release asked for or within it, as `3.6.2` is within `3`. The files are looked for where `PKG_CONFIG_PATH` says, in each of Homebrew's
  // packages, and in the directories a system keeps them in. Nothing is run to find it.
  def library(name: Text, release: Optional[Text])(using Environment): Optional[Text] =
    import java.nio.file as jnf

    def children(directory: Text): List[Text] = List.build: found =>
      val path = jnf.Path.of(directory.s).nn

      if jnf.Files.isDirectory(path) then
        try
          val stream = jnf.Files.newDirectoryStream(path).nn

          try
            val entries = stream.iterator.nn
            val names = java.util.TreeSet[String]()
            while entries.hasNext do names.add(entries.next.nn.toString)
            val ordered = names.iterator.nn
            while ordered.hasNext do found.add(ordered.next.nn.tt)
          finally stream.close()
        catch case _: Exception => ()

    val named: List[Text] =
      summon[Environment].variable(t"PKG_CONFIG_PATH").lay(List[Text]()): paths =>
        paths.cut(java.io.File.pathSeparator.nn.tt).filter(_ != t"")

    val packaged: List[Text] =
      List(t"/opt/homebrew/opt", t"/usr/local/opt", t"/home/linuxbrew/.linuxbrew/opt")
      . bind(children(_)).map { directory => t"$directory/lib/pkgconfig" }

    val system: List[Text] =
      List(t"/usr/local/lib/pkgconfig", t"/usr/lib/pkgconfig", t"/usr/lib64/pkgconfig") +
        children(t"/usr/lib").filter(_.s.endsWith("-linux-gnu"))
        . map { directory => t"$directory/pkgconfig" }

    def version(file: jnf.Path): Optional[Text] =
      try
        val lines = jnf.Files.readAllLines(file).nn.iterator.nn
        var found: Optional[Text] = Unset

        while found.absent && lines.hasNext do
          val line: String = lines.next.nn
          if line.startsWith("Version:") then found = line.substring(8).nn.trim.nn.tt

        found
      catch case _: Exception => Unset

    def within(found: Text): Boolean = release.lay(true): release =>
      found == release || found.s.startsWith(release.s + ".")

    (named + packaged + system).seek: directory =>
      val file = jnf.Path.of(directory.s, name.s + ".pc").nn
      jnf.Files.isRegularFile(file) && version(file).lay(false)(within(_))

    . let: directory =>
      Optional(jnf.Path.of(directory.s).nn.getParent).let(_.toString.tt)

  def keystore(directory: Text): Optional[Text] =
    val file = java.nio.file.Path.of(directory.s, "debug.keystore").nn

    if java.nio.file.Files.isRegularFile(file) then file.toString.tt else
      try
        java.nio.file.Files.createDirectories(file.getParent)
        val keytool = java.nio.file.Path.of(java.lang.System.getProperty("java.home").nn, "bin", "keytool").nn

        val process =
          ProcessBuilder
            ( keytool.toString, "-genkeypair", "-keystore", file.toString, "-storetype", "PKCS12",
              "-storepass", "android", "-keypass", "android", "-alias", "androiddebugkey",
              "-keyalg", "RSA", "-keysize", "2048", "-validity", "10000",
              "-dname", "CN=Android Debug,O=Android,C=US" )
          . redirectErrorStream(true).nn
          . start().nn

        process.getInputStream.nn.readAllBytes
        if process.waitFor() == 0 && java.nio.file.Files.isRegularFile(file) then file.toString.tt else Unset
      catch case _: Exception => Unset
