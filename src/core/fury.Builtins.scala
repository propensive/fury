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

// What Fury knows of the world before it has resolved anything (fury.md §7): the universes, the
// application types, the presumption kinds, and the built-in tools with their edges, flags and
// settings. It is written here, from LIRA's `catalog.md`, until `registry.tel` is read in its
// place; `fury check` holds a build file to it.
//
// A flag or a setting has a classification (builds.md §3.1, the hashability law): one which
// `affects output` enters a step's identity, and one which affects nothing does not. A name the
// registry does not have cannot be classified, and so cannot be hashed, which is why a build
// file may not use one.
//
// TEL identifiers are lowercase kebab, so a compiler's option is named without its prefix:
// `-Zbare-equality` is the flag `bare-equality`, written `set bare-equality`, and
// `-Xmax-inlines 32` is `set max-inlines 32`. `option` is what the tool is given for each.
object Builtins:
  enum Effect:
    case Output, Nothing

  // `repeats` is a setting which takes every value it is given, as `-language:` does, where
  // another takes the last.
  case class Flag(option: Text, effect: Effect = Effect.Output)
  //
  // A setting with no `option` is not the tool's own: it is of how Fury runs the tool. One
  // which is a `size` has a number and a unit for its value, as `Builtins.size` reads it.
  case class Setting
    ( option:  Optional[Text],
      effect:  Effect  = Effect.Output,
      repeats: Boolean = false,
      size:    Boolean = false )

  case class Edge
    ( components: Set[Text]          = Set(),
      settings:   Map[Text, Setting] = Map() )

  // What a tool has before anything is said of it is its `defaults`: flags which are set and
  // settings which have values, each of which an `unset` takes away as it would one a toolchain
  // had set.
  case class Tool
    ( edges:    Map[Text, Edge],
      flags:    Map[Text, Flag]        = Map(),
      settings: Map[Text, Setting]     = Map(),
      defaults: List[Model.Assignment] = Nil ):

    def defaulted(key: Text): Boolean = defaults.exists(_.key == key)

    // The flags which are set where nothing has been said.
    def standing: Set[Text] = defaults.filter(_.value.absent).map(_.key).to[Set]

  // The universes of the base schema. Those `catalog.md` reserves for a schema layer (`js`,
  // `klib`, `wasmc`, `wasm-object`, `native/<triple>`) are not here until a layer brings them.
  val universes: Set[Text] = Set(t"jvm", t"sjsir", t"nir", t"native")

  // The application types, each with whether it is a family which takes a parameter
  // (`exe/<platform>`), may take one (`oci-image`), or takes none.
  enum Parameter:
    case None, Optional, Required

  val deliverables: Map[Text, Parameter] =
    Map
      ( t"jvm-app"        -> Parameter.None,
        t"android-app"    -> Parameter.None,
        t"xek"            -> Parameter.Optional,
        t"native-image"   -> Parameter.Required,
        t"exe"            -> Parameter.Required,
        t"js-app"         -> Parameter.None,
        t"wasm-browser"   -> Parameter.None,
        t"wasi-component" -> Parameter.None,
        t"wasi-module"    -> Parameter.None,
        t"wasi-oci"       -> Parameter.None,
        t"oci-image"      -> Parameter.Optional,
        t"oci-index"      -> Parameter.None,
        t"lira-tool"      -> Parameter.None,
        t"lira"           -> Parameter.None )

  // The families whose parameter is a platform an executable is linked for.
  val native: Set[Text] = Set(t"exe", t"native-image")

  // The platforms xek has a client for, each with the name xek has for it. An executable
  // of xek's is a client and a jar, and the client is published, so one for any of these is
  // made on any machine.
  val clients: Map[Text, Text] =
    Map
      ( t"linux/amd64"   -> t"linux-x64",
        t"linux/arm64"   -> t"linux-arm64",
        t"darwin/amd64"  -> t"macos-x64",
        t"darwin/arm64"  -> t"macos-arm64",
        t"windows/amd64" -> t"windows-x64" )

  // The platforms, each with the triple a linker is given for it. A platform is an operating
  // system and a processor, by the names OCI images and Go have for them, and then the C
  // library or ABI where it is not the one the system usually has: glibc on Linux, and
  // Microsoft's on Windows. Nothing else is in the name; a processor's feature level or the
  // earliest release of a system is a setting of the artifact.
  val platforms: Map[Text, Text] =
    Map
      ( t"linux/amd64"        -> t"x86_64-unknown-linux-gnu",
        t"linux/arm64"        -> t"aarch64-unknown-linux-gnu",
        t"linux/riscv64"      -> t"riscv64-unknown-linux-gnu",
        t"linux/amd64/musl"   -> t"x86_64-unknown-linux-musl",
        t"linux/arm64/musl"   -> t"aarch64-unknown-linux-musl",
        t"darwin/amd64"       -> t"x86_64-apple-darwin",
        t"darwin/arm64"       -> t"aarch64-apple-darwin",
        t"windows/amd64"      -> t"x86_64-pc-windows-msvc",
        t"windows/arm64"      -> t"aarch64-pc-windows-msvc",
        t"windows/amd64/gnu"  -> t"x86_64-pc-windows-gnu" )

  // The presumption kinds which have, or are to have, a discipline (builds.md §12).
  val kinds: Set[Text] = Set(t"envvar", t"command", t"file", t"dataset")

  private def output(option: Text): Flag = Flag(option)

  // The stack of the thread a tool runs on, `set stack 64M`: how deeply the tool may recurse
  // before it fails, which is no part of what it makes when it does not. A tool is given at
  // least this much where the machine allows it.
  val stack: Text = t"stack"
  private val running: Setting = Setting(Unset, Effect.Nothing, size = true)

  // A size: a whole number of `K`, `M` or `G`, which are 1024 bytes, 1024 of those and 1024
  // of those again, from 64K to 4G.
  def size(text: Text): Optional[Memory] =
    val string: String = text.s

    if !string.matches("[0-9]{1,7}[KMG]") then Unset else
      val last: Int = string.length - 1
      val count: Long = java.lang.Long.parseLong(string.substring(0, last).nn)

      val unit: Long = string.charAt(last) match
        case 'K' => 1L
        case 'M' => 1024L
        case _   => 1024L*1024

      val kib: Long = count*unit
      if kib < 64 || kib > 4L*1024*1024 then Unset else Memory(kib*1024)
  private def diagnostic(option: Text): Flag = Flag(option, Effect.Nothing)

  // The Scala compiler: Scala's own options, then those of Proscala, the fork whose `-Z` options
  // each turn on one of its behaviours.
  private val scalac: Tool =
    Tool
      ( edges =
          Map
            ( t"jvm"   -> Edge(settings = Map(t"release" -> Setting(t"-release"))),
              t"sjsir" -> Edge(Set(t"scala-js"), Map(t"module" -> Setting(t"-scalajs"))),
              t"nir"   -> Edge(Set(t"scala-native")) ),
        flags =
          Map
            ( t"experimental"         -> output(t"-experimental"),
              t"new-syntax"           -> output(t"-new-syntax"),
              t"preview"              -> output(t"-preview"),
              t"no-flexible-types"    -> output(t"-Yno-flexible-types"),
              t"explicit-nulls"       -> output(t"-Yexplicit-nulls"),
              t"check-all-patmat"     -> output(t"-Ycheck-all-patmat"),
              t"cc-new"               -> output(t"-Ycc-new"),
              t"no-predef"            -> output(t"-Yno-predef"),
              t"verbose"              -> diagnostic(t"-verbose"),
              t"feature"              -> diagnostic(t"-feature"),
              t"deprecation"          -> diagnostic(t"-deprecation"),
              t"implausible-patterns" -> diagnostic(t"-Wimplausible-patterns"),
              t"alias-captures"       -> output(t"-Zalias-captures"),
              t"bare-any"             -> output(t"-Zbare-any"),
              t"bare-equality"        -> output(t"-Zbare-equality"),
              t"bare-patterns"        -> output(t"-Zbare-patterns"),
              t"check-inlined-closures" -> output(t"-Zcheck-inlined-closures"),
              t"check-sam-closures"   -> output(t"-Zcheck-sam-closures"),
              t"declared-cases"       -> output(t"-Zdeclared-cases"),
              t"deterministic"        -> output(t"-Zdeterministic"),
              t"diagnostic-givens"    -> output(t"-Zdiagnostic-givens"),
              t"distinct-unions"      -> output(t"-Zdistinct-unions"),
              t"explanation-givens"   -> output(t"-Zexplanation-givens"),
              t"frozen-pure"          -> output(t"-Zfrozen-pure"),
              t"gatherable-patterns"  -> output(t"-Zgatherable-patterns"),
              t"gatherable-varargs"   -> output(t"-Zgatherable-varargs"),
              t"given-prefixes"       -> output(t"-Zgiven-prefixes"),
              t"inline-source-maps"   -> output(t"-Zinline-source-maps"),
              t"isolated-macros"      -> output(t"-Zisolated-macros"),
              t"literate-literals"    -> output(t"-Zliterate-literals"),
              t"opaque-mutability"    -> output(t"-Zopaque-mutability"),
              t"pure-iarrays"         -> output(t"-Zpure-iarrays"),
              t"refined-type-tests"   -> output(t"-Zrefined-type-tests"),
              t"retains-bounds"       -> output(t"-Zretains-bounds"),
              t"retains-skolems"      -> output(t"-Zretains-skolems"),
              t"scrutinee-binders"    -> output(t"-Zscrutinee-binders"),
              t"spreadable-varargs"   -> output(t"-Zspreadable-varargs"),
              t"unboxed-pure-types"   -> output(t"-Zunboxed-pure-types"),
              t"union-captures"       -> output(t"-Zunion-captures") ),
        settings =
          Map
            ( t"encoding"    -> Setting(t"-encoding"),
              t"max-inlines" -> Setting(t"-Xmax-inlines"),
              t"language"    -> Setting(t"-language:", repeats = true),
              t"imports"     -> Setting(t"-Yimports:"),
              t"skip"        -> Setting(t"-Yskip:", repeats = true),
              t"unused"      -> Setting(t"-Wunused:", Effect.Nothing, repeats = true),
              stack          -> running ) )

  // Proscala by its own name: the same compiler, with the same edges, flags and settings, on
  // which everything Soundness is written for is already set. So a module compiled by `proscala`
  // needs nothing said of its compiler to be Soundness code as it is meant to be written: the
  // `-Z` behaviours Soundness is built with, the strictness it holds itself to, no `Predef`,
  // and capture checking with separation checking. Each is taken away with `unset`.
  //
  // Seven `-Z` flags are not here. `literate-literals` is not to be. `bare-patterns`,
  // `check-inlined-closures`, `check-sam-closures`, `isolated-macros` and `refined-type-tests`
  // are not yet what Soundness itself is built with, and each is to be added when it is, since
  // a default which is taken away breaks more than one which is added.
  private val proscala: Tool =
    def flag(name: Text): Model.Assignment = Model.Assignment(name)
    def setting(key: Text, value: Text): Model.Assignment = Model.Assignment(key, value)

    val behaviours: List[Text] =
      List
        ( t"alias-captures", t"bare-any", t"bare-equality", t"declared-cases",
          t"deterministic", t"diagnostic-givens", t"distinct-unions", t"explanation-givens",
          t"frozen-pure", t"gatherable-patterns", t"gatherable-varargs", t"given-prefixes",
          t"inline-source-maps", t"opaque-mutability", t"pure-iarrays", t"retains-bounds",
          t"retains-skolems", t"scrutinee-binders", t"spreadable-varargs",
          t"unboxed-pure-types", t"union-captures" )

    val strictness: List[Text] =
      List
        ( t"experimental", t"new-syntax", t"preview", t"no-flexible-types", t"explicit-nulls",
          t"check-all-patmat", t"feature", t"deprecation", t"implausible-patterns",
          t"no-predef", t"cc-new" )

    val features: List[Text] =
      List
        ( t"experimental.modularity", t"experimental.dependent",
          t"experimental.genericNumberLiterals", t"experimental.erasedDefinitions",
          t"implicitConversions", t"experimental.saferExceptions", t"experimental.subCases",
          t"experimental.multiSpreads", t"experimental.inlineTraits",
          t"experimental.captureChecking", t"experimental.separationChecking" )

    scalac.copy
      ( defaults =
          (behaviours + strictness).map(flag(_)) +
            List(setting(t"max-inlines", t"32"), setting(t"unused", t"imports")) +
            features.map(setting(t"language", _)) )

  private val javac: Tool =
    Tool
      ( edges    = Map(t"jvm" -> Edge(settings = Map(t"release" -> Setting(t"--release")))),
        flags    = Map(t"verbose" -> diagnostic(t"-verbose")),
        settings = Map(t"encoding" -> Setting(t"-encoding"), stack -> running) )

  // Rust's compiler, which is run once for a crate. What Cargo would be told of a crate is
  // among its settings: the name it is compiled as and those others know it by, its features,
  // where its root is, and where the libraries it is linked with are (`Rust`). An option of
  // the compiler's which ends in `=` takes its value in the same argument.
  val rustc: Tool =
    Tool
      ( edges    = Map(t"native" -> Edge()),
        flags    = Map(t"lto" -> Flag(t"-Clto")),
        settings =
          Map
            ( t"edition"       -> Setting(t"--edition="),
              t"opt-level"     -> Setting(t"-Copt-level="),
              t"panic"         -> Setting(t"-Cpanic="),
              t"codegen-units" -> Setting(t"-Ccodegen-units="),
              t"strip"         -> Setting(t"-Cstrip="),
              t"crate-name"    -> Setting(t"--crate-name="),
              t"root"          -> Setting(t"--root="),
              t"alias"         -> Setting(t"--alias=", repeats = true),
              t"feature"       -> Setting(t"--cfg=feature=", repeats = true),
              t"cfg"           -> Setting(t"--cfg", repeats = true),
              t"link"          -> Setting(t"-l", repeats = true),
              t"link-search"   -> Setting(t"--link-search=", repeats = true),
              t"codegen"       -> Setting(t"-C", repeats = true),
              t"unstable"      -> Setting(t"-Z", repeats = true) ) )

  // The built-in tools whose descriptors Fury has: what a build file says of one of them is
  // held to its descriptor.
  val tools: Map[Text, Tool] =
    Map(t"scalac" -> scalac, t"proscala" -> proscala, t"javac" -> javac, t"rustc" -> rustc)

  // The names the Scala compiler is declared by. They are one tool, with the same edges, so a
  // module has it by one of them, and what it has before anything is said depends on which.
  val compilers: Set[Text] = Set(t"scalac", t"proscala")

  // What a tool has been told before any declaration of it is heard: its defaults, as a
  // declaration which sets them.
  def preset(name: Text): List[Model.Tool] =
    tools.at(name).lay(List[Model.Tool]()): tool =>
      if tool.defaults.nil then Nil else List(Model.Tool(name, set = tool.defaults))

  // Every built-in tool, by name. One which has no descriptor here is usable, and what is said
  // of it is not checked, as it is not for a tool which is a LIRA release, whose descriptor is
  // its release's to give. A tool which is neither built in nor a release does not exist.
  val names: Set[Text] =
    tools.keys.to[Set] +
      Set
        ( t"kotlinc", t"tsc", t"rustc", t"sjs-linker", t"wasm-ld", t"jar", t"d8", t"native-image",
          t"xek", t"docker", t"oci", t"clang" )
