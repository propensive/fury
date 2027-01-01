# Agents, and the MCP server

Fury's daemon is a [Model Context Protocol](https://modelcontextprotocol.io/) server, through
which an agent asks what has been built and is being built, what a [build file] declares,
what each [module] of it comes to and what is wrong with it, and has a build carried out. It answers in JSON, and every answer is
of what the daemon itself knows: the builds are those the [page which shows
builds](swarm.md#watching-a-build) charts.

## Connecting

There is nothing to configure. Every Fury daemon serves its tools from its start, and the
machine's Pyrocosm hub serves them at one address with those of every other Pyrocosm tool
whose daemon is running, each under its tool's name: Fury's `builds` is `fury_builds`, and
Fume's `runs` is `fume_runs`.

```sh
claude mcp add --transport http pyrocosm http://localhost:8090/mcp
```

Any client which speaks MCP's streamable HTTP transport connects the same way. The address is
the hub's, which is `http://localhost:8090` unless that port was taken when the hub started.

Things to know:

- The daemon starts with the first `fury` command, and the hub with the first daemon. A
  client which connects before then finds nothing there, and one which listed the tools
  before Fury's daemon started lists them again to see Fury's.
- A daemon serves its own tools on a port of its own as well, which `mcp-port` in
  `~/.config/fury/config.tel` chooses, or `--mcp-port` on the command which starts it, and at
  `/fury/mcp` on the hub while `fury serve` is serving. Their names there have no `fury_` before
  them.
- `fury quit` stops the server with the daemon.

## Tools

A parameter with a `?` after it may be left out. A `workspace` is a directory, absolute, and
names the build file at or above it, as the directory a `fury` command is run in does.

```tabular
column  Tool
column  Parameters
column  Answers with
row  `builds`    `workspace?`, `limit?`                         the builds the daemon has carried out and is carrying out, those in flight first; those of one build file, where `workspace` is given; twenty, where `limit` is not
row  `build`     `id`                                           one build: each [step] with how it stands, how far its compiler has got, and the steps it needs
row  `check`     `workspace`                                    what `fury check` finds in the build file: each error and warning with its code, its place, and the lines it is about
row  `modules`   `workspace`                                    the [modules][module] and [commands][command] the build file declares, in brief
row  `model`     `workspace`, `modules?`                        the whole build file as it is written, every keyword of it; or with the modules `modules` alone
row  `resolved`  `workspace`, `module`, `universe?`, `choices?`  one module as it is built: its sources, what it is compiled against, and what its tools are given, with who said so
row  `plan`      `workspace`, `targets`, `universe?`            the [steps][step] a build of the modules `targets` would take, each after those it needs, without building
row  `vocabulary`                                               the names a build file may use: the universes, the platforms, the artifact types, and each tool's flags and settings; and the templates of `fury init`, each with the options it takes
row  `schema`                                                   the schema of a build file, in TEL
row  `launch`    `workspace`, `targets`, `universe?`, `fresh?`  starts a build of the modules `targets`, each as `project/module`, and answers at once with the launch
row  `launched`  `id`                                           a launch: whether it is running, how it ended, all it has printed, and the builds it started
row  `cancel`    `id`                                           abandons a launch, or calls off a job; `true` if it was running
row  `daemon`                                                   the daemon: its version, its pid, its machine, and the services it runs, each with its port
row  `jobs`                                                     the jobs the daemon is carrying out and has lately carried out, the newest first
row  `job`       `id`                                           the job of an id, as `jobs` lists it; none, where there is no such job
```

Every build is a job for as long as it is carried out, whoever asked for it: a launch's has
the launch's id, and a build asked for at a terminal has an id of its own, which `jobs` lists
and `cancel` calls off as leaving its board would. The last three tools, and what they answer
with, are the same in every Pyrocosm tool's server.

A tool which cannot answer fails with a message which says why, after its code:
`↯/f.33.24.1 no build is known as 12; builds lists those which are kept`.

```tabular
column  Code
column  What happened
row  `↯/f.33.24.1`  no build has that id
row  `↯/f.33.24.2`  no launch has that id
row  `↯/f.33.24.3`  there is no build file at or above the workspace
row  `↯/f.33.24.4`  the build file has errors, which `check` lists
row  `↯/f.33.24.5`  no module was named to build
row  `↯/f.33.24.6`  the build file has no such module
```

There is one resource, `fury://docs`, which is this page.

## Reading the build

Five tools answer what a build file says, and none of them builds anything or reads anything
but the build file. They are for an agent which is to change a build file, and must first
know what is there, and what a change would come to.

`model` answers with the build file whole. Every keyword is a field of its own name, and a
keyword which may be written more than once is a list, in the order of the file; what is
written on a keyword's own line is in fields of its own, as a source's `glob` and its `form`.
So where something is in the answer is where it is in the file: the second module of the
first project is `build.project[0].module[1]`. Nothing is worked out. A [toolchain] is as it
is declared, and a module says which it uses and no more.

```json
{ "workspace": "/home/will/plays", "modules": ["plays/hamlet"] }
```

`modules` keeps the modules it names, each as `project/module`, and leaves the others out,
with any project which then has none; the toolchains, the commands and everything else which
is no module are answered as they are. A module is then where it is among those which were
kept, and not where it is in the file.

`resolved` answers what one module comes to for one [universe], once everything which has a
say has had it:

```json
{ "workspace": "/home/will/plays", "module": "plays/hamlet", "choices": ["ending=happy"] }
```

```tabular
column  Field
column  What it is
row  `sources`, `java`, `rust`, `resources`  what is compiled and what is copied, each a glob as the build file writes it
row  `includes`, `requires`, `plugins`       the modules of the build it needs, each as `project/module`
row  `external`, `supplied`                  what it includes and requires from beyond the build, each an address with its hash
row  `toolchains`                            the toolchains it is built with and all they extend, each after those it extends
row  `options`                               each option it has, with every case and the one which stands
row  `tools`                                 each tool something is said of: the flags and settings which stand, and the options the tool is given for them
row  `said`                                  everything said of its tools, in the order it is heard, each with its `origin`
row  `built`                                 whether the module is built for that universe at all
```

An `origin` is `default` for what a tool has before anything is said of it, as
[`proscala`](toolchains.md) has; `toolchain <name>`; `module` for the module's own `tool`
block; `universe` for the block of the universe it is built for; or `option <name> <case>`.
A later one has the last word over an earlier. So an agent which is asked why a module is
compiled with a flag, or to take one away, reads `said` for who set it, and changes that
line or writes an `unset` after it.

`universe` is the universe the module is resolved for, which is the JVM where none is given.
`choices` chooses cases of options, each as `option=case`, for every module which has the
option; of any other option the first case stands, as it does in a build.

`plan` answers the [steps][step] a build would take, each after the steps it needs, as
`launch` would have them built. A build which cannot be planned is still an answer: its
`planned` is false, and its `fault` and `code` say why, as a module which does not exist, is
not for the universe, or needs itself.

`vocabulary` and `schema` answer what may be written. The schema is the build file's own, in
TEL: every keyword, where it may be written, and what follows it. The vocabulary is the
names the schema cannot give, which `fury check` holds a build file to: the universes, the
platforms, the artifact types, and for each tool its flags and settings, the option each
stands for, and which of them are set by default.

Things to know:

- A build file with errors has no model: `model`, `resolved` and `plan` are refused with
  `↯/f.33.24.4`, and `check` says what is wrong.
- A source is a glob, as it is written. The files it matches are not listed.
- `model` answers with everything unless modules are named, and a build file of hundreds of
  modules, each including files from beyond the build, is megabytes. The tool `modules` is
  the summary, and `model` is then asked for the few which matter.
- What `model` answers with is described by `schema`, and the schema it publishes for a
  client says only that a build is an object.

## Having a build carried out

`launch` does not wait for the build. It answers at once with a launch, whose `id` names it;
`launched` is then asked, as often as is wanted, until its `running` is false.

A build an agent starts is a build like any other to those beside it: it has a name,
`fury engine` lists it, and it may be [paused](commands.md#pausing-builds) or put
[before the others](commands.md#which-build-comes-first) by that name. The name is the
build's `name` in what `builds` and `build` answer with, and `build` takes it in place of the id.

```json
{ "workspace": "/home/will/plays", "targets": ["plays/hamlet"] }
```

A launch has an `outcome` once it is over: `built`, `failed`, or `abandoned` where it was
cancelled. Its `output` is what `fury build` would have printed: each step as it ends, every
compiler diagnostic, and the artifacts which were made. Where a launch failed before anything
was built, its `reason` says why: the build file has errors, say, or names no such module.

`universe` builds for that [universe], where the JVM is otherwise built for, and `fresh`
compiles every step and uses nothing which is [kept][cache], as `--universe` and `--no-cache`
do for `fury build`.

A launch starts a build for each universe which is built, and lists them as its `builds`;
`build` shows any one of them step by step. The same builds are listed by `builds`, with those
which were asked for at a terminal.

Things to know:

- A launched build is the daemon's own. It has no terminal, and its environment is the
  daemon's, which is that of the `fury` command which started the daemon.
- Two launches of the same modules of the same build file, for the same universe, are one
  build while the first is being carried out: the second is answered with the first.
- A launch of what somebody at a terminal is already having built, with `fury build`, joins
  their build and starts none: its `joined` is true, and it is followed as any launch is, by
  its `running`, its `outcome` and its `builds`. What that build prints is on their terminal,
  so the launch's `output` is empty, and `cancel` answers `false`, since the build is theirs
  to abandon. A `fury build` at a terminal does not join a launch in its turn: it is carried
  out as well.
- A launch which is cancelled finishes the steps being compiled, and starts no more.
- The builds and the launches are the latest fifty of each, until the daemon stops, and their
  ids start again with the daemon.
- A [command] of the build file cannot be launched yet: only modules can.

## What is answered

An instant is ISO 8601 text in UTC, and a duration is in milliseconds.

```tabular
column  Field
column  Its values
row  a build's or a launch's `outcome`  `built`, `failed` or `abandoned`; absent while it is running
row  a step's `standing`                `waiting`, `compiling`, `done`, `failed`, or `skipped` since a step it needs was not built
row  a diagnostic's `severity`          `error` or `warning`
```

Each tool publishes the schema of what it answers with, which a client reads when it lists
the tools.
