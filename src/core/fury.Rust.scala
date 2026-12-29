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

import java.nio.file as jnf
import java.util.zip as juz

// Rust, as Fury builds it: `rustc` is run once for each crate, which is a module, and Cargo
// is not run at all. A crate is compiled for one platform, so its universe is `native` with
// the platform it is for (`native/linux/arm64`), and what it makes is an `rlib`, or an
// executable where its root is a `main.rs`.
//
// A crate from beyond the build is the archive crates.io has of it, which a module includes by
// its address as a jar is included, and which is unpacked and compiled as that module. What
// Cargo would be told in a crate's `Cargo.toml` is what the module's `tool rustc` says: its
// edition, its features, and the names other crates know it by. A build script is not run:
// what one would tell the compiler is written as a `cfg` or a `link-search` instead.
//
// The compiler is one rustup has installed, for the release the tool names; and an executable
// is linked by Zig, which links for any platform from any machine. Both are found on the
// machine, and a step which needs one that is not there says so.
object Rust:
  val universe: Text = t"native"
  val tool: Text = t"rustc"

  def source(glob: Text): Boolean = glob.ends(t".rs")
  def archive(address: Text): Boolean = Fetching.remote(address) && address.ends(t".crate")

  // Whether a module is a crate: it has Rust for a source, or an archive of a crate.
  def made(module: Model.Module): Boolean =
    (module.source + module.universe.bind(_.source)).exists { written => source(written.glob) } ||
      (module.include + module.universe.bind(_.include)).exists { include => archive(include.module) }

  // The universe an executable of a crate is made from, which is that of its platform.
  def realm(kind: Text): Optional[Text] =
    if kind.contains(t"/") then t"$universe/${kind.skip(kind.cut(t"/").head.length + 1)}" else Unset

  // What a module's `tool rustc` says which is not an option of the compiler's, as it is
  // among the options a recipe has: each a name and `=`, before its value.
  private val named: Text = t"--crate-name="
  private val alias: Text = t"--alias="
  private val rooted: Text = t"--root="
  private val search: Text = t"--link-search="
  private val feature: Text = t"--cfg=feature="
  private val lto: Text = t"-Clto"

  private def said(options: List[Text], prefix: Text): List[Text] =
    options.filter(_.starts(prefix)).map(_.skip(prefix.length))

  // The last word on a setting which has one value.
  private def settled(options: List[Text], prefix: Text): Optional[Text] =
    var value: Optional[Text] = Unset
    said(options, prefix).each { next => value = next }
    value

  // The name a crate is compiled as: the one it is given, or its module's with each `-` a `_`.
  def name(module: Text, options: List[Text]): Text =
    settled(options, named).or(module.s.replace('-', '_').nn.tt)

  // Every name a crate which includes this one may know it by.
  def names(module: Text, options: List[Text]): List[Text] =
    name(module, options) :: said(options, alias)

  def root(options: List[Text]): Optional[Text] = settled(options, rooted)
  def searches(options: List[Text]): List[Text] = said(options, search)

  // The options as the compiler is given them, for a library or for an executable. A library
  // which is to be optimized when it is linked is compiled to what the linker optimizes.
  def told(options: List[Text], binary: Boolean): List[Text] = options.bind: option =>
    if option.starts(feature) then List(t"--cfg", t"feature=\"${option.skip(feature.length)}\"")
    else if option == lto then List(if binary then lto else t"-Clinker-plugin-lto")
    else if option.starts(named) || option.starts(alias) || option.starts(rooted) || option.starts(search)
    then Nil
    else List(option)

  private def property(name: String): String = Optional(java.lang.System.getProperty(name)).or("")

  // The machine Fury is on, as Rust names it, from what Pyrocosm makes of the JVM's word for
  // it (`Platform.host`). One which is unknown has a name no toolchain has.
  lazy val host: Text =
    val platform: pyrocosm.Platform = pyrocosm.Platform.host

    val machine: Text = platform.arch.lay(t"unknown"):
      case pyrocosm.Platform.Arch.Arm64 => t"aarch64"
      case pyrocosm.Platform.Arch.X64   => t"x86_64"

    platform.os.lay(t"$machine-unknown-unknown"):
      case pyrocosm.Platform.Os.Macos   => t"$machine-apple-darwin"
      case pyrocosm.Platform.Os.Windows => t"$machine-pc-windows-msvc"
      case pyrocosm.Platform.Os.Linux   => t"$machine-unknown-linux-gnu"

  private def executable(path: jnf.Path): Optional[Text] =
    if jnf.Files.isExecutable(path) && !jnf.Files.isDirectory(path) then path.toString.tt else Unset

  private def home: String = property("user.home")

  // A command of the machine's: on its path, or where its installer usually puts it. The path
  // is that of whoever asked for the build, which the `Environment` is: the daemon's own is
  // that of whichever shell happened to start it, and may name another toolchain, or none.
  private def command(name: String)(using environment: Environment): Optional[Text] =
    val path: Text = environment.variable(t"PATH").or(t"")

    val places: List[Text] =
      path.cut(java.io.File.pathSeparator.nn.tt) +
        List(t"$home/.cargo/bin", t"/opt/homebrew/bin", t"/usr/local/bin", t"/usr/bin")

    var found: Optional[Text] = Unset

    places.each: place =>
      if found.absent && place != t"" then found = executable(jnf.Path.of(place.s, name).nn)

    found

  // The compiler of a release, which is one of rustup's toolchains; or, where no release is
  // named, whichever compiler the machine has. Where rustup keeps its toolchains is the
  // `RUSTUP_HOME` of whoever asked for the build, as the path is theirs.
  def compiler(release: Optional[Text])(using environment: Environment): Optional[Text] =
    release.lay(command("rustc")): release =>
      val rustup: Text = environment.variable(t"RUSTUP_HOME").or(t"$home/.rustup")
      executable(jnf.Path.of(rustup.s, "toolchains", s"${release.s}-${host.s}", "bin", "rustc").nn)

  def zig(using Environment): Optional[Text] = command("zig")

  // Whether a compiler has the standard library for a platform.
  def targets(compiler: Text, triple: Text): Boolean =
    val sysroot: jnf.Path = jnf.Path.of(compiler.s).nn.getParent.nn.getParent.nn
    jnf.Files.isDirectory(sysroot.resolve(s"lib/rustlib/${triple.s}/lib"))

  // `stop` kills the program, and whatever it started.
  private def run
    ( command: List[Text], directory: Optional[Text], stop: Optional[Halting.Stop] = Unset )
  :   (Int, Text) =

    try
      val builder = ProcessBuilder(command.map(_.s).to[java.util.List]).redirectErrorStream(true).nn
      directory.let { directory => builder.directory(java.io.File(directory.s)) }
      val process = builder.start().nn

      stop.let: stop =>
        val kill: Runnable = () =>
          process.descendants.nn.forEach { child => if child != null then child.destroyForcibly() }
          process.destroyForcibly()

        stop.arm(kill)

      val output: String = String(process.getInputStream.nn.readAllBytes, "UTF-8")
      (process.waitFor(), output.tt)
    catch case error: Exception => (-1, Optional(error.getMessage).or("it could not be run").tt)

  private val versions: java.util.concurrent.ConcurrentHashMap[Text, Text] =
    java.util.concurrent.ConcurrentHashMap()

  // What a compiler says it is, which is every part of its release that changes what it makes.
  def version(compiler: Text): Text =
    versions.computeIfAbsent(compiler, _ => run(List(compiler, t"-vV"), Unset)(1)).nn

  // What links an executable says it is, which Zig is asked once, wherever it is found.
  def linker(using Environment): Text = zig.lay(t"none"): zig =>
    versions.computeIfAbsent(zig, _ => run(List(zig, t"version"), Unset)(1).s.trim.nn.tt).nn

  // The platform as Zig names it, where Zig links for it.
  def target(triple: Text): Optional[Text] = triple.s match
    case "aarch64-apple-darwin"       => t"aarch64-macos"
    case "x86_64-apple-darwin"        => t"x86_64-macos"
    case "x86_64-unknown-linux-gnu"   => t"x86_64-linux-gnu"
    case "aarch64-unknown-linux-gnu"  => t"aarch64-linux-gnu"
    case "riscv64-unknown-linux-gnu"  => t"riscv64-linux-gnu"
    case "x86_64-unknown-linux-musl"  => t"x86_64-linux-musl"
    case "aarch64-unknown-linux-musl" => t"aarch64-linux-musl"
    case "x86_64-pc-windows-gnu"      => t"x86_64-windows-gnu"
    case _                            => Unset

  def windows(triple: Text): Boolean = triple.contains(t"-windows-")

  private def script(file: jnf.Path, text: String): Optional[Text] =
    try
      jnf.Files.createDirectories(file.getParent)
      val pending: jnf.Path = file.resolveSibling(s"${file.getFileName}.${ProcessHandle.current.nn.pid}.${Thread.currentThread.nn.threadId}").nn
      jnf.Files.writeString(pending, text)
      pending.toFile.nn.setExecutable(true)
      jnf.Files.move(pending, file, jnf.StandardCopyOption.REPLACE_EXISTING, jnf.StandardCopyOption.ATOMIC_MOVE)
      file.toString.tt
    catch case _: Exception => Unset

  // The linker `rustc` is given: Zig's, for the platform, without those of the arguments
  // `rustc` has for the linker of a GNU toolchain which Zig has no need of or another name for.
  // What Zig says is kept back unless it fails: it compiles the libraries of a platform the
  // first time it links for one, and warns of their code, which is not the crate's.
  def linking(directory: Text, zig: Text, triple: Text): Optional[Text] = target(triple).let: target =>
    val text: String =
      s"""|#!/bin/sh
          |n=$$#
          |while [ $$n -gt 0 ]; do
          |  a="$$1"; shift; n=$$((n-1))
          |  case "$$a" in
          |    -lgcc|-liconv|-lmsvcrt|-lmingwex|-lmingw32) ;;
          |    -Wl,--fix-cortex-a53-843419|-Wl,--dynamicbase|-Wl,--large-address-aware) ;;
          |    -Wl,--disable-auto-image-base|-Wl,-exported_symbols_list*) ;;
          |    -lgcc_s) set -- "$$@" -lunwind ;;
          |    -lgcc_eh) set -- "$$@" -lc++ ;;
          |    -l:libpthread.a) set -- "$$@" -lpthread ;;
          |    *) set -- "$$@" "$$a" ;;
          |  esac
          |done
          |said=$$("${zig.s}" cc -target ${target.s} "$$@" 2>&1)
          |status=$$?
          |if [ $$status -ne 0 ]; then echo "$$said" >&2; fi
          |exit $$status
          |""".stripMargin

    script(jnf.Path.of(directory.s, s"zig-cc-${target.s}.sh").nn, text)

  // The tool which makes an import library of a DLL's names, which `rustc` wants for Windows.
  def dlltool(directory: Text, zig: Text): Optional[Text] =
    script(jnf.Path.of(directory.s, "zig-dlltool.sh").nn, s"#!/bin/sh\nexec \"${zig.s}\" dlltool \"$$@\"\n")

  private def text(block: scala.Array[Byte], from: Int, length: Int): String =
    var end: Int = from
    while end < from + length && block(end) != 0 do end += 1
    String(block, from, end - from, "UTF-8")

  // A crate's archive, unpacked: the directory in it which is the crate. An archive is
  // unpacked once, beside itself, and is whole where it is at all.
  def unpacked(archive: Text): Optional[Text] =
    val file: jnf.Path = jnf.Path.of(archive.s).nn
    val target: jnf.Path = file.resolveSibling(s"${file.getFileName}.unpacked").nn

    def crate(): Optional[Text] =
      val entries = jnf.Files.list(target).nn
      try
        val first = entries.filter(jnf.Files.isDirectory(_)).nn.findFirst.nn
        if first.isPresent then first.get.nn.toString.tt else Unset
      finally entries.close()

    if jnf.Files.isDirectory(target) then crate() else
      try
        val pending: jnf.Path = file.resolveSibling(s"${file.getFileName}.${ProcessHandle.current.nn.pid}.${Thread.currentThread.nn.threadId}").nn
        jnf.Files.createDirectories(pending)
        val in = juz.GZIPInputStream(java.io.BufferedInputStream(jnf.Files.newInputStream(file)))

        try
          val block: scala.Array[Byte] = new scala.Array[Byte](512)
          var long: Optional[String] = Unset
          var more: Boolean = true

          while more do
            if in.readNBytes(block, 0, 512) < 512 || block.forall(_ == 0) then more = false else
              val size: Long = java.lang.Long.parseLong(text(block, 124, 12).trim.nn match { case "" => "0"; case digits => digits }, 8)
              val kind: Char = block(156).toChar
              val prefix: String = text(block, 345, 155)
              val short: String = text(block, 0, 100)
              val name: String = long.or(if prefix == "" then short else s"$prefix/$short")
              val padded: Long = (size + 511)/512*512

              if kind == 'L' then
                val bytes = in.readNBytes(padded.toInt).nn
                long = text(bytes, 0, size.toInt)
              else if kind == 'x' || kind == 'g' then
                val records: String = String(in.readNBytes(padded.toInt).nn, 0, size.toInt, "UTF-8")

                if kind == 'x' then records.tt.cut(t"\n").each: record =>
                  val entry: String = record.s.substring(record.s.indexOf(' ') + 1).nn
                  if entry.startsWith("path=") then long = entry.substring(5).nn
              else
                long = Unset
                val out: jnf.Path = pending.resolve(name).nn.normalize.nn

                if !out.startsWith(pending) then in.skipNBytes(padded)
                else if kind == '5' then
                  jnf.Files.createDirectories(out)
                  in.skipNBytes(padded)
                else if kind == '0' || kind == 0.toChar then
                  jnf.Files.createDirectories(out.getParent)
                  val stream = jnf.Files.newOutputStream(out).nn

                  try
                    var left: Long = size
                    val buffer: scala.Array[Byte] = new scala.Array[Byte](65536)

                    while left > 0 do
                      val count: Int = in.read(buffer, 0, (if left < 65536L then left.toInt else 65536))
                      if count < 0 then left = 0 else
                        stream.write(buffer, 0, count)
                        left -= count
                  finally stream.close()

                  in.skipNBytes(padded - size)
                else in.skipNBytes(padded)
        finally in.close()

        try jnf.Files.move(pending, target, jnf.StandardCopyOption.ATOMIC_MOVE)
        catch case _: java.io.IOException => ()

        if jnf.Files.isDirectory(target) then crate() else Unset
      catch case _: Exception => Unset

  // One run of the compiler: a crate, by its root, compiled for a platform into a directory,
  // against the crates it names (`externs`, each by a name and the library it is) and all
  // those need (`dependencies`, the directories they are in). Its `identity` is what tells it
  // from another crate of its name, as two releases of one crate are, where one program has both.
  case class Job
    ( compiler:     Text,
      crate:        Text,
      binary:       Boolean,
      root:         Text,
      options:      List[Text],
      triple:       Text,
      externs:      List[(Text, Text)],
      dependencies: List[Text],
      searches:     List[Text],
      directory:    Text,
      linker:       Optional[Text],
      dlltool:      Optional[Text],
      foreign:      Boolean,
      base:         Text,
      identity:     Text )

  def command(job: Job): List[Text] =
    List
      ( job.compiler, t"--crate-name", job.crate, t"--crate-type", if job.binary then t"bin" else t"rlib",
        job.root, t"--target", job.triple, t"--out-dir", job.directory, t"--color=never",
        t"--remap-path-prefix=${job.base}=.", t"-Cmetadata=${job.identity}" ) +
      told(job.options, job.binary) +
      (if job.foreign then List(t"--cap-lints", t"allow") else Nil) +
      job.dependencies.bind { directory => List(t"-L", t"dependency=$directory") } +
      job.searches.bind { directory => List(t"-L", t"native=$directory") } +
      job.externs.bind { (name, library) => List(t"--extern", t"$name=$library") } +
      (if job.binary then job.linker.lay(List[Text]()) { linker => List(t"-Clinker=$linker") } else Nil) +
      job.dlltool.lay(List[Text]()) { dlltool => List(t"-Cdlltool=$dlltool") }

  def library(directory: Text, crate: Text): Text = t"$directory/lib$crate.rlib"

  def program(crate: Text, triple: Text): Text = if windows(triple) then t"$crate.exe" else crate

  def runnable(file: Text): Unit =
    try jnf.Path.of(file.s).nn.toFile.nn.setExecutable(true) catch case _: Exception => ()

  // What the compiler said, as one notice: an error where it failed, and a warning where it
  // did not and still had something to say.
  def compile(job: Job, stop: Halting.Stop = Halting.Stop()): Dotty.Run =
    val began: Long = java.lang.System.currentTimeMillis
    val (status, output) = run(command(job), job.base, stop)
    val millis: Long = java.lang.System.currentTimeMillis - began
    val said: Text = output.s.trim.nn.tt

    def notice(importance: Compiler.Importance): List[Compiler.Notice] =
      if said == t"" then Nil else List(Compiler.Notice(importance, job.root, said, Unset))

    // A compiler which was killed has not said what was wrong with the crate.
    if stop.stopped then Dotty.Run(Compiler.Result.Failure, Nil, millis, true)
    else if status == 0 then Dotty.Run(Compiler.Result.Success, notice(Compiler.Importance.Warning), millis)
    else
      val reason: Text = if said == t"" then t"rustc ended with status $status" else said
      Dotty.Run
        ( Compiler.Result.Failure, List(Compiler.Notice(Compiler.Importance.Error, job.root, reason, Unset)),
          millis )
