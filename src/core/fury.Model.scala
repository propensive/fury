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

// The typed model of a build.tel: the ADT a build file is held as once it has been read. Each
// case class is a record of build.schema.tel, with a field for each of the record's, named as its
// keyword is and in the schema's order, so that stratiform derives the decoder: the leading
// fields take the atoms written on the keyword's own line, and the rest are read by keyword from
// the lines beneath. A repeatable field is a `List`, an optional one an `Optional`, and a flag a
// `Boolean` (through `Model.flag`). `Tests` holds the two together: the schema derived from these
// types and the one written in build.schema.tel must each read what the other does.
//
// Nothing here resolves anything: forms, tools and coordinates stay texts until `fury resolve`,
// and what a scalar may look like is the schema's validators' business (`Validators`), which
// have passed before a document is decoded (`Buildfile`).
object Model:
  // A flag (TEL §20) is its keyword's presence alone, which a Scala `Boolean` is not: the
  // derivation's own decoder reads an explicit `true` or `false`. This one reads presence, and
  // the field's default says what absence means.
  given flag: Tactic[Tel.Error] => (Boolean is Tel.Decodable) =
    Tel.Decodable(() => Morphology.Bool, Tel.Nature.Flag): tel => !tel.keyword.nil

  def decode(tel: Tel): Build raises Tel.Error tracks Tel.Focus = tel.as[Build]

  // The model is told to an agent as JSON (`Api.Contents`), and the schema which is published
  // of that says only that a build is an object. Its fields are the keywords of a build file,
  // which the build schema describes, and a JSON schema of them all is forty kilobytes which
  // every client would be sent whenever it lists the tools; nor has it an end, since a case
  // of an option may have options of its own.
  given schematic: Build is Schematic over JsonSchema = () => JsonSchema.Object()

  case class Build
    ( registry:   List[Registry]   = Nil,
      command:    List[Command]    = Nil,
      editor:     Optional[Editor] = Unset,
      toolchain:  List[Toolchain]  = Nil,
      repository: List[Repository] = Nil,
      project:    List[Project]    = Nil,
      topology:   List[Topology]   = Nil )

  case class Registry(coordinate: Text, selector: Optional[Text] = Unset)

  case class Command
    ( name:     Text,
      argument: List[Argument]  = Nil,
      build:    List[BuildStep] = Nil,
      run:      List[RunStep]   = Nil,
      watch:    List[Watch]     = Nil,
      extract:  List[Extract]   = Nil )

  // An argument is named as it is given on the command line, `--only`; `key` is the name alone,
  // by which a `run` line refers to its value, as `$only`.
  case class Argument(name: Text, default: Optional[Text] = Unset, option: Optional[Text] = Unset):
    def key: Text = if name.starts(t"--") then name.skip(2) else name

  case class Selection(option: Text, `case`: Text)
  case class BuildStep(module: Text, artifact: List[Text] = Nil, set: List[Selection] = Nil)
  case class RunStep(module: Text, argument: List[Text] = Nil, set: List[Selection] = Nil)
  case class Watch(pattern: Text)
  case class Extract(module: Text, entry: Text, path: Text)

  // Universes by name, as an editor's `universe` line has them: the one preferred first.
  case class Realms(universe: List[Text] = Nil)

  // What an editor is shown of the build (`Editing`): the modules, the universes they are
  // compiled for, in the order they are preferred, and the cases of their options.
  case class Editor
    ( universe: Optional[Realms] = Unset,
      module:   List[Text]       = Nil,
      set:      List[Selection]  = Nil ):

    def preferred: List[Text] = universe.lay(List[Text]())(_.universe)

  // Toolchains by name, as an `extend` or a `use` line has them.
  case class Toolchains(toolchain: List[Text] = Nil)

  case class Toolchain
    ( name:   Text,
      extend: Optional[Toolchains] = Unset,
      tool:   List[Tool]           = Nil ):

    def extended: List[Text] = extend.lay(List[Text]())(_.toolchain)

  case class Tool
    ( name:     Text,
      module:   Optional[Text]   = Unset,
      selector: Optional[Text]   = Unset,
      version:  Optional[Text]   = Unset,
      set:      List[Assignment] = Nil,
      edge:     List[Edge]       = Nil,
      unset:    List[Assignment] = Nil )

  case class Setting(key: Text, value: Text)

  // What a tool is told with `set` or `unset`: a flag is a name with no value, and a setting
  // a key with one. An `unset` of a setting with no value is of every value it has.
  case class Assignment(key: Text, value: Optional[Text] = Unset)
  case class Edge(name: Text, component: List[Component] = Nil, set: List[Setting] = Nil)

  case class Component
    ( name:     Text,
      selector: Optional[Text] = Unset,
      module:   Optional[Text] = Unset,
      set:      List[Setting]  = Nil )

  case class Repository
    ( name:   Text,
      origin: Text,
      scope:  Optional[Text] = Unset,
      track:  Optional[Text] = Unset )

  case class Project
    ( id:          Text,
      name:        Optional[Text]       = Unset,
      description: Optional[Text]       = Unset,
      use:         Optional[Toolchains] = Unset,
      host:        List[Host]           = Nil,
      module:      List[Module]         = Nil ):

    def used: List[Text] = use.lay(List[Text]())(_.toolchain)

  case class Module
    ( name:        Text,
      use:         Optional[Toolchains] = Unset,
      source:      List[Source]         = Nil,
      require:     List[Dependency]     = Nil,
      presume:     List[Presumption]    = Nil,
      guarantee:   List[Presumption]    = Nil,
      include:     List[Dependency]     = Nil,
      assemble:    Optional[Assembly]   = Unset,
      artifact:    List[Product]        = Nil,
      generate:    List[Text]           = Nil,
      integration: List[Axis]           = Nil,
      option:      List[Axis]           = Nil,
      universe:    List[Universe]       = Nil,
      host:        List[Host]           = Nil,
      description: Optional[Text]       = Unset,
      tool:        List[Tool]           = Nil ):

    // A module which names no universe is for whichever it is asked for, which is the JVM
    // where none is; one which names any is for those it names, and no other. What it says
    // itself is so in each of them, and what a universe says is so in that one alone.
    // A block may name several universes, and each is named by one block at most. The module
    // is built for a universe which a block of it is for: that one, or one less specific.
    def builds(name: Text): Boolean =
      universe.nil || universe.exists(_.name.exists(Universes.covers(_, name)))

    // The hosts the module's code runs on when it is built for a universe: those of that
    // universe's block, then the module's own, then its project's, the first of each name
    // standing whole over a later one; and of those, the ones which host that universe.
    def hosts(project: Project, universe: Text): List[Host] =
      val written: List[Host] =
        within(universe).lay(List[Host]())(_.host) + host + project.host

      List.build: kept =>
        val seen: Set[Text] = Set.build: seen =>
          written.each: host =>
            if !seen.has(host.name) then
              seen.add(host.name)
              if Hosts.serves(host, universe) then kept.add(host)

    // What the module says for a universe alone: what each block says which is for that
    // universe or a less specific one, the least specific first, as one block. The hosts are
    // the other way about, since the first of a name stands over a later one.
    def within(name: Text): Optional[Universe] =
      val blocks: List[Universe] =
        Universes.lineage(name).bind { covering => universe.filter(_.name.has(covering)) }

      blocks match
        case Nil         => Unset
        case only :: Nil => only

        case _ =>
          Universe
            ( name        = List(name),
              ephemeral   = blocks.exists(_.ephemeral),
              source      = blocks.bind(_.source),
              omit        = blocks.bind(_.omit),
              include     = blocks.bind(_.include),
              exclude     = blocks.bind(_.exclude),
              require     = blocks.bind(_.require),
              obviate     = blocks.bind(_.obviate),
              presume     = blocks.bind(_.presume),
              host        = blocks.reverse.bind(_.host),
              tool        = blocks.bind(_.tool),
              integration = blocks.bind(_.integration),
              option      = blocks.bind(_.option) )

    // The universes the module's blocks are for, as they are written.
    def named: List[Text] = universe.bind(_.name)

    // The toolchains the module is built with: its own, or else its project's.
    def used(project: Project): List[Text] = use.or(project.use).lay(List[Text]())(_.toolchain)

  case class Source(glob: Text, form: Optional[Text] = Unset)

  // What a module is compiled against, as `include` or as `require` names it.
  // An address in place of a module is of one file from beyond the build, and `hash` is of
  // what is there.
  // A module which is included may be had for another universe as well (`cross sjsir`):
  // whatever includes it is then compiled while what that module makes there, and all it
  // is compiled against there, is to hand, for a macro which compiles for that universe.
  case class Dependency
    ( module:   Text,
      selector: Optional[Text] = Unset,
      hash:     Optional[Text] = Unset,
      cross:    List[Text]     = Nil )

  // Something the code runs on, and each thing of it the code uses. A host is told from
  // another by its name, which is `<domain>/<name>` of its steward, so that of two lines of
  // one name, one stands for both, whatever release each is of.
  case class Interface(name: Text, release: Optional[Text] = Unset)

  case class Host
    ( name: Text, release: Optional[Text] = Unset, interface: List[Interface] = Nil ):

    // The host as it is written, for a message.
    def written: Text = release.lay(name) { release => t"$name $release" }
  case class Assembly(module: Text, path: Optional[Text] = Unset)

  case class Presumption
    ( kind:      Text,
      name:      Text,
      predicate: Optional[Text]    = Unset,
      schema:    Optional[Dependency] = Unset )

  // An artifact is named by the path it is written to, beneath wherever it is put.
  case class Product
    ( path:     Text,
      `type`:   Text,
      platform: List[Text]     = Nil,
      set:      List[Setting]  = Nil )

  // An axis groups its cases; whether it is an integration or an option is said by the keyword
  // that declares it.
  case class Axis(name: Text, ephemeral: Boolean = false, `case`: List[Case] = Nil)

  // A universe's block and an axis's case share one grammar of deltas, which the schema must
  // write out twice, and so the model does.
  case class Case
    ( name:        Text,
      ephemeral:   Boolean            = false,
      source:      List[Source]       = Nil,
      omit:        List[Text]         = Nil,
      include:     List[Dependency]   = Nil,
      exclude:     List[Text]         = Nil,
      require:     List[Dependency]   = Nil,
      obviate:     List[Text]         = Nil,
      presume:     List[Presumption]  = Nil,
      host:        List[Host]         = Nil,
      tool:        List[Tool]         = Nil,
      integration: List[Axis]         = Nil,
      option:      List[Axis]         = Nil )

  case class Universe
    ( name:        List[Text],
      ephemeral:   Boolean            = false,
      source:      List[Source]       = Nil,
      omit:        List[Text]         = Nil,
      include:     List[Dependency]   = Nil,
      exclude:     List[Text]         = Nil,
      require:     List[Dependency]   = Nil,
      obviate:     List[Text]         = Nil,
      presume:     List[Presumption]  = Nil,
      host:        List[Host]         = Nil,
      tool:        List[Tool]         = Nil,
      integration: List[Axis]         = Nil,
      option:      List[Axis]         = Nil )

  case class Topology
    ( name:        Text,
      service:     List[Service]     = Nil,
      guarantee:   List[Presumption] = Nil,
      environment: List[Environment] = Nil )

  case class Service
    ( name:     Text,
      deploy:  Optional[Text] = Unset,
      address: Optional[Text] = Unset,
      require: List[Text]     = Nil,
      serve:   List[Text]     = Nil )

  case class Override(address: Text, service: Text)

  case class Environment
    ( id:          Text,
      name:        Optional[Text]    = Unset,
      description: Optional[Text]    = Unset,
      address:     List[Override]    = Nil,
      guarantee:   List[Presumption] = Nil,
      service:     List[Service]     = Nil )
