# Fury

__Fury__ is the [LIRA](https://github.com/propensive/lira) build tool: it reads a build file,
plans a static DAG of steps and runs them through tools, memoized in the content-addressed
store, on this machine or across a swarm of them. It is deliberately language-agnostic:
everything that knows what a `.scala` file is lives in
[Fever](https://github.com/propensive/fever), which Fury reaches only through the `lira.tool`
contract. Its design and roadmap are
[`doc/fury.md`](../doc/fury.md).

Fury runs as an [Ethereal](https://soundness.dev/ethereal/) daemon and is a
[Pyrocosm](https://github.com/propensive/pyrocosm) tool, so the subcommands and configuration
files every Pyrocosm tool shares are fury's too.

Fury is being built one step at a time. So far it can check a build file, and one instance can
reach another on a different machine; it cannot yet build.

## Usage

```sh
fury check                    # read build.tel, and report its errors and what it names but does not declare
fury build gossamer/core      # build a module, and each module it needs; --force, or -f, uses nothing
                              # which is kept, and --background returns at once and shows nothing
fury cancel                   # stop every build which is under way, as Ctrl+C stops the one it is typed at
fury edit reduce              # delete each dependency of the build file which a module has anyway
fury edit hash                # fetch each file the build names by its address, and write its hash
fury test --only Foo          # run a `command` of build.tel by its name, with its arguments
fury editor                   # build what the `editor` block shows an editor, and again as files change
fury swarm log                # what this instance has been doing; --follow keeps showing it until
                              # Ctrl+C, and --log-level fine or warn shows more or less
fury swarm                    # the connections this daemon keeps, and the callers keeping one to it
fury swarm invite             # invite another machine to connect to this one, in one word
fury swarm join <invitation>  # accept an invitation, and stay connected to the machine it is from
fury swarm ping linux-box hi  # say `ping` to a machine and wait for its `pong`
fury swarm connect linux-box  # keep a connection to a declared machine open
fury swarm disconnect linux-box   # stop keeping it
fury swarm listen             # accept other instances, in the background; --port, or -p, says where
fury swarm disconnect         # stop accepting them, and hang up on those connected
fury swarm peers              # the machines this one has admitted by invitation
fury swarm revoke linux-box   # refuse one of them from now on
fury swarm identity           # this machine's fingerprint and addresses, to declare it by hand
fury install                  # install tab-completions and the manpage
fury about                    # fury's version, and the daemon serving it
fury --version                # the version alone
fury quit                     # stop the daemon
```

## Installing

```sh
curl -fsSL https://propensive.dev/fury | sh
```

## Connecting two machines

One instance of Fury can talk to another. For now all they say is `ping` and `pong`, which is
enough to show the link working: `fury swarm log` on each machine shows the message arrive and
its answer return.

On the machine that is to accept connections, make an invitation:

```
linux-box$ fury swarm invite
ЊḀȕlinux-boxḁḍ192Į168Į1Į20…
```

It is one word, to be copied to the other machine, and it holds everything that machine needs:
the addresses this one may be reached at, the port, the fingerprint of the certificate it will
present, and a token which admits one machine, once, within the hour (`--expires 30m`, `2h`,
`1d` to choose). `invite` starts the daemon listening, if it was not.

On the other machine, accept it:

```
laptop$ fury swarm join ЊḀȕlinux-boxḁḍ192Į168Į1Į20…
found linux-box nearby, at linux-box.local, 192.168.1.20
joined linux-box, at linux-box.local, 192.168.1.20
connected to linux-box; `fury swarm disconnect linux-box` closes the connection
```

`join` connects, exchanges the invitation's token for one of the laptop's own, declares
`linux-box` in `~/.config/pyrocosm/machines.tel` (so fume knows it too), and keeps a connection
to it. A second `join` with the same invitation is refused. `fury swarm peers` on `linux-box`
lists the machines it has admitted, and `fury swarm revoke` refuses one from then on.

A machine may have several addresses — on a local network and beyond it — and a connection is
made to the nearest which answers: private addresses and `.local` names first, then other
names, then public addresses, each tried a quarter of a second after the one before, so that
one which does not answer costs no more than that. A laptop which comes home moves back to the
local network the next time it connects.

While an invitation is open, the inviting machine also advertises itself on the local network
(DNS-SD over mDNS, as `_fury._tcp`), and `join` looks for it there for a few seconds before
connecting: a machine found nearby is tried first, by its `.local` name and the addresses it
answers from, ahead of those the invitation lists. Nothing changes if it is not found. `fury
log` on the inviter shows `advertising this machine on the local network`, and on the joiner
`found linux-box nearby`.

Machines can still be declared by hand. `fury swarm listen` makes the daemon listen, and a
`swarm` line in `~/.config/fury/config.tel` has it listen whenever it runs:

```
tel 1.0

swarm
swarm-port 8093         # optional; 8093 is the default
```

A `listen` line is another thing: it has the daemon take the work of other machines
([A swarm](#a-swarm)).

`fury swarm identity` there prints the machine's fingerprint, its addresses and where its token
is kept. On the machine that is to connect, copy the token into a file and declare the other
machine, with a `host` line for each address:

```
machine linux-box
  host      192.168.1.20
  host      build.example.org
  identity  sha256:3f9a…
  token     ~/.config/pyrocosm/tokens/linux-box
```

Then, with `fury swarm log --follow` running on both:

```
$ fury swarm ping linux-box hello
pong from linux-box (fury 0.3.0) in 8ms
```

The caller's log shows the connection, `→ ping … to linux-box` and `← pong … from linux-box`;
the listener's shows `← ping … from <caller>` and `→ pong … to <caller>`:

```
19:22:04.046  INFO  → ping 49ddb6ca ‘hello’ to linux-box
19:22:04.056  INFO  ← pong 49ddb6ca from linux-box
```

Each line has the time of day on that machine, the level the event was logged at (`FINE`,
`INFO`, `WARN` or `FAIL`) and what happened. `fury swarm log` shows `INFO` and above;
`--log-level` (or `log-level` in `config.tel`) chooses another level, and `fine` shows
everything. The log is the daemon's, kept in memory (its newest thousand events), and is lost
when it stops.

### Staying connected

`fury swarm ping` on its own makes a connection, uses it once and closes it. `fury swarm
connect linux-box` asks the daemon to keep one open instead, in the background, as `join`
does; a `connect linux-box` line in `~/.config/fury/config.tel` has it do so whenever it runs.
Pings to that machine then go over the open connection.

A connection that is kept is checked: each end sends the other a `beat` every second, and an
end which hears nothing for three seconds takes the connection for lost, says so in its log as
a warning, and closes it. The end which made the connection then makes it again, after a pause
of a second which doubles with each failure in a row, to half a minute at most.

```
07:22:01.671  INFO  keeping the connection with linux-box open, with a beat each second
07:22:19.402  WARN  lost the connection with linux-box: nothing heard for 3004ms
07:22:19.403  INFO  trying linux-box again in 1s
```

When a connection becomes a lasting one, each end tells the other what it is — its name,
operating system, architecture and cores — and each beat carries the sender's load. `fury
swarm` lists the connections the daemon is keeping, the callers keeping one to it, and what is
known of each:

```
linux-box  connected; Linux amd64, 16 cores; load 0.42; last heard from at 15:31:10.545

connected to this daemon:
  laptop  Mac OS X aarch64, 12 cores; load 2.95; last heard from at 15:31:10.545
```

`fury swarm disconnect linux-box` lets a connection go. The beats themselves are logged at
`FINE`. A machine named by a `connect` line must be declared in the user's own configuration
(or the shared `machines.tel`), since the daemon has no project of its own.

### The protocol

What two instances say to each other is the Fury protocol, and its schema is
[`wire.schema.tel`](../wire.schema.tel): one TEL schema, in which the messages — `ping`, `pong`,
`beat` and `advert`, so far — are the cases of a single coproduct. Each message is sent as a BinTEL
document under that schema.

Neither end assumes what the other can read. When a connection is made, each end first sends
its *acceptance* (BinTEL §8.4): the forms of the protocol it can read. From then on each message
is written to the acceptance the other end sent, and a message the other end does not accept is
not sent, with a warning in the log. Two instances which can agree nothing say so, and hang up:

```
15:24:40.085  INFO  exchanged acceptances with linux-box: each can read what the other sends
```

Today an acceptance names one form, the protocol as that build knows it, so two instances agree
when their messages are the same, and a build which changes the messages must also go on
accepting the form it had before, if it is to talk to builds which have not changed.

### The transport

The connection is TLS to the listener's self-signed certificate, which the caller pins by the
fingerprint it declares (the SSH known-hosts model), and the caller proves itself with a token:
the one it was granted when it joined, or the listener's own; documents travel in a
length-prefixed framing. This is
[Pyrocosm](https://github.com/propensive/pyrocosm)'s transport, which fume uses too. Things to
know:

- The listener accepts connections on every network interface.
- A `token` that does not name an existing file is taken to be the token itself, so a mistyped
  path fails as a wrong token.
- A machine has one daemon per user, so a machine pinging itself shows both ends in one log.

## The build file

A project's build is declared in `build.tel`, a [TEL](https://github.com/propensive/tel) document
at the project's root; [`build.tel`](../build.tel) here is a specimen. Any command which needs the
build finds the file at or above the working directory, reads it, and holds what it declares in
the daemon's memory until the file changes. `fury check` does that and no more:

```
$ fury check
build.tel:8:7: error ↯/s.118.1/t.3.10/f.33.13.8
the TEL document is invalid because a scalar value or struct failed a named validator: a toolchain
is referred to by its name, which is in kebab-case

 7│ project lira
 8│   use Tools
 9│

at project/0/use
```

Every problem in the file is reported, each with its place, and the command exits with status 1;
a directory with no `build.tel` at or above it is status 3.

A file which is valid against the schema is then held to what the schema cannot say. `fury check`
knows the universes, the application types, the presumption kinds and the built-in tools, with
the flags, settings and edges of `scalac` and `javac` (`fury.Builtins`, until `registry.tel` is
read instead), and reports whatever a build file uses which is not among them; and it reports
what the file names without declaring: a toolchain which is used or extended, the module a command builds
or runs, the artifact or option it selects, a module which is assembled, and the tool a
`generate` line names. Each finding is shown as a problem is, with its lines:

```
$ fury check
build.tel:296:5: error ↯/f.35.8.18
project abscission: module engine: generate compiler-options: bare has no tool compiler-options

 295│     # The options this build compiles with, as a source: what it recompiles must match
 296│     generate compiler-options
 297│     tool scalac
```

Whether a dependency resolves is not looked at, and nor is whether this Fury could build what the
file declares: `check` says that a build file means something, not that it can yet be built.

### The plan of a build

`fury build <project>/<module>` plans the build of one module, shows the plan, and carries it
out. Tab-completion offers the modules of the `build.tel` at or above the working
directory, the options of `build`, and the universes and artifacts those are given. The plan is a DAG of steps, one for each module of the build the named module needs:
those it includes, the one it assembles, and those its toolchain's constituents are built from,
as a compiler plugin the build builds is. It is drawn in lanes, each step beneath those it needs,
without the edges which others imply:

```
$ fury build abacist/core
38 steps to build abacist/core, each beneath those it needs:

●                 beneficence/plugin
│
│ ●               proscenium/universal
│ │
│ │ ●             beneficence/core
╰─┼─╯
  ●               proscenium/core
╭─┤
● │               prepositional/core
```

A module which is not in the build, a step which needs one which is not, and modules which need
each other are each reported, with status 32. Dependencies from beyond the build are not steps.

### Building

The plan is then carried out: each step's Scala sources are compiled against the output of the
steps it includes, a step as soon as those it needs are done, and up to four at once. Each step
is reported as it ends, with what its compiler said of it, in the plan's order:

```
fury: building abacist/core with Scala 3.11.0-73957e0a02a6938a-pro-1.12.0
  ✓ beneficence/plugin: 5 files in 2s
  ✓ proscenium/universal: 1 file in 900ms
  ✓ proscenium/core: 26 files in 6s
▌ △ lib/proscenium/src/core/proscenium.Hashtable.scala:35:25: warning ↯/p.1.198
▌ unused import
  …
fury: built abacist/core: 38 steps in 27s, into ~/.cache/fury/build/6663590d…
```

A step is compiled against two kinds of thing. What it includes (`include`) is part of it:
whatever includes the step is compiled against that too. What it requires is for its compiler
alone, as the library of a macro it calls is, or a file that macro reads. It is always a module
which is required, with `require`: a file a macro reads is a `form resource` source of a module
of its own, with nothing to compile, and the step requires that module. What is required is on
the step's classpath, and reaches neither what the step makes nor a step which includes it.

A module which is included may be had for another universe as well, with `cross`. A macro may
compile what it is given for another universe than its caller's, as one which turns a quote
into JavaScript does, and it then needs what its caller's dependencies are in that universe:

```
module pwa
  source src/pwa/*.scala
  include core
    cross sjsir
```

Each such module is built for that universe first, in a build of its own, and must be one
which is built for it. The step is in the cache by every byte of what they made there, since
what a macro links from them is of what they do, and it is compiled on this machine and not
handed to another of a swarm.

Every step's compiler is told how the step is built, for a macro which asks: the setting
`-Xmacro-settings:build.manifest=<file>` names a file of lines, each a key, a tab and a value.
The file's name is the step's key, so it is another file whenever anything in it changes.

| key | value |
|---|---|
| `module` | the step, as `<project>/<module>` |
| `universe` | the universe it is built for |
| `option` | an option its compiler is given, once for each |
| `classpath` | a universe, a tab, and an entry of the classpath the step's crossed includes have there |
| `plugin` | a universe, a tab, and the compiler plugin a step is compiled with there, where it has one |
| `cache` | a directory a macro may keep what it makes in, between builds |

```
module datasets
  source lib/cataclysm/req/core/**
    form resource

module core
  source lib/cataclysm/src/core/*.scala
  require datasets
  require jacinta/core
```

On a terminal the build runs behind a board, which fills the screen: the same report, growing
as each step ends, above a bar which fills as the steps are done and says how many are. Above
that bar is one for each step being compiled, which fills as its compiler goes and names the
phase it is at: it is there from when the compiler starts until it ends, so the report has
the rows these bars leave it. When the build ends the board closes and the whole report is printed,
to scroll back to. Escape or Ctrl+C stops the build, as `fury cancel` stops every build the
daemon is running: no further step is started, the compiler of each step being compiled is
stopped unless another build wants what it is making, nothing of a stopped step is kept, and
the status is 130. Where the input or the output is not a terminal there is no board, and each
step is printed as it ends. `fury build --background` starts a build and returns at once,
showing nothing: it goes on in the daemon until it ends or is cancelled.

What a command was asked for is on standard output: the line which says what was built and
where, with a line for each artifact made; what `fury check` says a build file declares, and
how many problems it has; and what `fury engine`, `fury schedule`, `fury cache`, `fury
telemetry` and `fury edit` report. Everything else is on standard error: the plan, each step
as it ends, what a compiler says, what is wrong with a build file, and every failure, each
after `fury:` and its code. Nothing is printed with escape sequences where the output is not a
terminal, or where `NO_COLOR` is set. Where the output is not a terminal, where an agent ran
the command, or with `--terse`, each thing a compiler or `fury check` has to say is one line,
`src/Foo.scala:12:5: error: ↯/p.1.7 what is wrong`; and in a GitHub Actions workflow each has
an annotation beside it.

A step which fails is shown with its errors, each with the lines of its source highlighted; the
steps which need it are not attempted, and the status is 1. The options a step is compiled with
are those of the toolchains it uses and of all they extend, then of its own `tool` blocks: each
flag and setting as the compiler's option, and each constituent which is a module of the build as
a compiler plugin.

A module is built for the universes it names with `universe` lines, and for no other: what it
says itself is so in each of them, and what a `universe` block says is so in that one alone, so
that no universe is the default the others are written against. A module which names none is
built for whichever is asked for, which is the JVM unless `--universe` says another:

```
module core
  source src/core/*.scala          # for every universe below
  universe jvm
    source src/core-jvm/*.scala    # for the JVM alone
  universe sjsir nir               # each of the two, with nothing of its own
```

A `universe` line may name several universes, and is then what would be written for each of
them. A universe is named by one line of a module, and no more.

A universe may be for one platform, which is written after it as an executable's type writes
one: `nir/linux` is NIR for Linux, and `nir/linux/arm64` NIR for Linux on that processor.
What a block says is so for each universe more specific than its own as well:

```
module core
  source src/core/*.scala
  universe nir
    host freedesktop.org/pkg-config
      interface openssl 3
  universe nir/linux               # added to what `universe nir` says
    source src/linux/*.scala
    host freedesktop.org/pkg-config
      interface libsystemd 250
```

A build for `nir/linux/arm64` has what the blocks of `nir` and `nir/linux` say, and one for
`nir/darwin/arm64` only what the first does; a build for `nir` alone has what is so for every
platform. A host in a more specific block stands whole over the same host in a less specific
one. A module is built for a universe which one of its blocks is for, so one whose only block
is `universe nir/linux` is not built for `nir/darwin`. This is the one place a platform is
said to differ, for every universe: `jvm/linux` is the JVM where a binding is to a library
only Linux has, and a compiler whose output is for one platform from the start would have a
universe which is never without one.

An artifact for a platform is made from the universe for that platform, so `exe/linux/arm64`
is made from `nir/linux/arm64`, and `fury build` plans one build for each platform its
artifacts are for. Where no module which is built says anything for a platform, those are
all the same build, and it is planned and built once, as `nir`. A step of which nothing
differs for a platform (neither it, nor anything it is compiled against) is likewise built
once, and is the same step in the build for each.

`fury build` takes one module or several, and plans them together. A build is for one
universe, or for one for each platform its artifacts are for. `fury build <module> --universe sjsir` (or `--universe=sjsir`) says
which; where nothing does it is the JVM, unless the module names universes of which the JVM is
not one, and names one alone, when it is that one. So a module which is for Scala.js only is
built for it by `fury build <module>`. A command of the build file is built for the universe
its modules would each be built for, where that is the same for them all.

### Other universes, and artifacts

In the `sjsir` universe a step is compiled by the same compiler, with `-scalajs`, so that it
writes Scala.js IR beside its classes; in `nir`, with Scala Native's compiler plugin, so that it
writes NIR. Either is compiled against the builds of the standard libraries for that universe,
which are fetched once and kept, as a file named by its address is: those which are Scala's from
the compiler's release, and the rest from Maven Central, each held to the hash Fury was built
with where it has one. The classes are still written, since a macro or a compiler plugin is run
from them.

An artifact is made from what its module compiled in one universe, by the tool of the release
Fury was built with, which Anthology drives:

| type | from | what it is |
|---|---|---|
| `js-app` | `sjsir` | one script of JavaScript |
| `wasi-component` | `sjsir` | a WebAssembly component of a WIT world |
| `wasi-oci` | `sjsir` | a component, as an OCI artifact |
| `exe/<platform>` | `nir` | an executable for one platform |
| `jvm-app` | `jvm` | a jar which runs, of the module and all it runs with |
| `android-app` | `jvm` | an Android package, dexed and signed |
| `xek` | `jvm` | an executable of [xek](https://github.com/propensive/xek)'s for every platform, in one file |
| `xek/<platform>` | `jvm` | an executable of xek's for one platform |
| `lira` | every universe the module names | a [LIRA](https://github.com/propensive/lira) file of all the module made |

```
module app
  source src/app/*.scala
  universe sjsir
  artifact app.js js-app
    set main-class plays.Main
  artifact app.min.js js-app
    set main-class plays.Main
    set optimizer closure
```

`main-class` names the object whose `main` runs: for a script it may be left out, when nothing
runs as it is loaded; an executable needs one; and for an Android package it is the activity
which is launched. The other settings are a type's own:

- `js-app` and `wasi-component`: `optimizer` is `fast` where nothing is said, which is the
  linker's own optimizer; `none` is without it; and `closure`, for a script, is with it and then
  through Google's Closure compiler, without the checks a program in production does without.
  No source map is written.
- `wasi-component`: `world` names the world of the WIT which the module has as a source of the
  form `wit` (`source wit/** wit`). `wasm-tools` and the scala-wasm fork of `wit-bindgen` are
  needed on the path.
- `lira` has no settings. The module is built for every universe it names, or for the one
  the build is for where it names none, and the file has a section for each: what the module
  made there, each file stored once however many sections have it, with the atoms of the
  module's interface. LIRA holds that a module has one interface, so the file is not made
  where the sections' atoms differ, or where no atoms can be made of a section, and what
  differs is said. A resource is part of that interface, and is the same in every section,
  but for the registries of services and of givens (`META-INF/services`, `META-INF/givens`),
  which may differ. Only the module is in the file, and nothing it includes.
- `wasi-oci` has no settings. Its module assembles the module whose component it is
  (`assemble app`, with `path main.wasm`), and that component is made first.
- `exe/<platform>` is linked through LLVM, so `clang` is needed, and only for the platform of
  the machine which links it: one for another platform is reported as not made, since nothing
  here links across platforms. Resources on the classpath are embedded in it. It is
  linked with each library which the module, or a module it includes, has as an interface of
  the machine (below); one the machine has none of is the reason the executable is not made.
- `android-app`: `package`, `label`, `min-api` (26), `target-api` (36), `version-code` (1),
  `version-name` (1.0) and each `permission` are what an Android manifest would say. The module
  is compiled against Android itself where Android is its host (`host android.com/platform 34`):
  the classes are those of that release in the Android SDK which `ANDROID_HOME` names
  (`platforms/android-34/android.jar`), and a module whose host it is where there are none is
  not built. The package is signed with a debug key, which Fury makes once and keeps in its
  cache.
- `xek` and `xek/<platform>` are the module's jar behind xek's client, which starts
  the program as a daemon on a JVM and is how each later invocation reaches it in milliseconds,
  so the program is one which Ethereal runs (`cli:`). An executable is for `linux/amd64`,
  `linux/arm64`, `darwin/amd64`, `darwin/arm64` or `windows/amd64`, and unlike `exe/<platform>`
  each is made on any machine, since the client is not linked but fetched, once, from xek's
  release, and refused unless it is the one whose digest Fury was built with. With no platform
  it is a script every platform's shell runs, holding all five. `java-min` (21) is the earliest Java
  the program runs on, and `java` (25) the one which is fetched where the machine has none,
  which is a JRE unless `runtime` is `jdk`; `app-id` and `build-id` identify and order what
  the program may upgrade itself to. Keys to verify an upgrade by are not yet settings.

```
module example
  source src/example/*.scala
  include ethereal/core
  artifact hello xek
    set main-class ethereal.run
  artifact windows/hello.exe xek/windows/amd64
    set main-class ethereal.run
    set java-min 21
```

`fury build <module>` makes every artifact of the module which is made from the universe the
build is for, and `--artifact <path>` (which may be given more than once) only those it names;
a `build` step of a command makes those its `artifact` lines name, or all of them. Each is
written beneath the step's output, under `artifacts`, and where it is is said when it is made.
An artifact which cannot be made is reported with the reason, and the status is 1.

A module which names universes may not need, in one of them, a module which names universes and
not that one; `fury check` reports it.

What the code needs of where it runs is not a dependency, and is not written as one. A
`host` line names something the code runs on, as `<domain>/<name>` of its steward with the release of it which is meant, and each
`interface` beneath it is one thing of that host which the code uses:

```
host openjdk.org/jdk 22
  interface jdk.incubator.vector
host freedesktop.org/pkg-config
  interface openssl 3
```

A project or a module may have several hosts, one line for each name; a module's line
stands whole over its project's of the same domain, and a line in a `universe` block over
both. What an interface is depends on its host, and Fury knows these:

| Host | What it is | An interface of it |
| --- | --- | --- |
| `openjdk.org/jdk <release>` | a Java platform | a module of it; `java.base` is never written |
| `android.com/platform <API level>` | Android | — the module is compiled against the platform |
| `freedesktop.org/pkg-config` | the libraries of the machine | a library, as its `pkg-config` file names it, and the release of it which is meant |
| `opengroup.org/posix` | the commands of the machine | a command; nothing checks them yet |

The last two names are provisional. A host is one of a build only where what is built can run
on it: a Java platform or Android hosts what is built for the JVM, and the machine's libraries
what is built for the JVM or by Scala Native, so a host written for a project is no host of
its modules' Scala.js builds. A host Fury does not know is read, and nothing is done about it.

A library is found by its `pkg-config` file: the first `openssl.pc` whose version is within
the release (as `3.6.2` is within `3`), of those `PKG_CONFIG_PATH` names, those of Homebrew's
packages, and the system's own. Nothing is run to find it, and no path is written in the
build file. An executable is linked with the libraries of every module it includes, so the
interface is written where the library is bound, and not where it is linked.

`fury check` refuses a `require` of what a host provides (`require java.base`), a host
written twice in one place, and a host which is not named by a domain and a name.

Toolchains are a flat set, each with a name. One may `extend` others, and is then a delta over
them: it has what they have, and what it says itself stands over what they say. A project or a
module says which it is built with by `use`, which takes one name or several; a module's `use`
replaces its project's.

```
toolchain base
  tool scalac
    set explicit-nulls
    set max-inlines 32

toolchain checked
  extend base
  tool scalac
    set cc-new

toolchain bare
  extend base
  tool scalac
    unset explicit-nulls

project plays
  use checked

  module hamlet
    use bare checked
```

A tool has one setting which is not its own, but of how Fury runs it: `set stack <size>` is the
stack of the thread it runs on, which decides how deeply nested the code it is given may be.
A size is a whole number and `K`, `M` or `G`, from `64K` to `4G`; a compiler has `64M` where
nothing is said. It is a request, which the machine may round, and it is no part of a step's
identity, since it changes whether a tool finishes and not what it makes.

```
toolchain deep
  extend base
  tool scalac
    set stack 256M
```

Where two toolchains which are extended or used together say different things of one flag,
setting or constituent, and neither extends the other, nothing decides between them, and `fury
check` refuses the file until something does: the toolchain which extends them both, or the
module which uses them, in a `tool` block of its own. A toolchain's word always stands over that
of one it extends, so `bare` above is no conflict with `checked`, which has `explicit-nulls`
from `base` alone.

This is a first build, and a plain one:

- Every universe is built, from Scala and Java sources; a `form resource` source is copied.
  Where a module has both, the Scala compiler is shown the Java sources and compiles its own,
  and the Java compiler of the JDK Fury runs on then compiles the Java against what was made.
- Every step of a build is built for its universe, a compiler plugin among them, though a
  plugin runs on the JVM whatever it is used to compile. A plugin is given to the compiler as
  one jar, of what its step made and all that needs.
- A script is the only form of JavaScript which is linked, and a component the only form of
  WebAssembly; an executable is linked for the machine's own platform alone.
- The compiler is the one Fury was built with, whatever version the build file names. Anthology
  drives it (`Scalac`), inside Fury, in a classloader of its own, so that a macro or a compiler
  plugin a step compiles is the one a later step uses. Fever is to do this work, and does not
  yet.
- No coordinate from beyond the build is resolved, though a file may be named by its address.
  A `scala-lang.org` coordinate is answered by the
  compiler's own distribution; a step which includes any other coordinate, or names a
  generator, is reported as not built, with the reason.
- A constituent of a toolchain which is from beyond the build, as a released compiler plugin
  is, is left out, and named at the start.
- What a step made is kept, and a step whose like was made before is not compiled again
  (below). In the user's cache, under `fury/build`, by the project's path, each step has a
  `classes` which is a link to what is kept, the `options` its compiler was last given, and
  its `artifacts`. What is made for a universe other than the JVM is in a directory of that
  universe's name.

### A swarm

A Fury daemon is a node of the Pyrocosm swarm, and one machine joins another's with `fury swarm
invite` on the one and `fury swarm join` on the other. Machines which are linked compile for
each other: a build gives some of its steps to the Fury of another machine, and nothing it
shows says which. There is nothing to configure, and no way yet to say that a build is to be
compiled here alone.

A step is handed over as the cache is asked for it, by its key. A machine which has that key
already answers with what it has. One which has not is sent what the step is made from, each
thing by its digest, so that nothing it has had before is sent again: the classpath, the
compiler's plugins, and the step's sources and resources. It compiles the step, keeps it as it
keeps its own, and sends back the classes, what its cache recorded of them, and what its
compiler said; and while it compiles, it says how far it has got. So a machine in a swarm is a
cache for the others as well as a compiler.

A step comes back to be compiled where it was asked for if the other machine will not take
it (it is busy, or its compiler is another release), if nothing is heard of it for twenty
seconds, or if the link is lost. Steps are given to this machine and to each linked machine
in turn, four to a machine at most; how they are shared out is not yet clever.

- A daemon takes the work of other machines only where it is asked to: where
  `~/.config/fury/config.tel` says `listen`, from when the daemon starts, or for as long as
  `fury listen` runs. A machine which was not asked neither compiles for another nor has
  another compile for it. It listens on port 8094 (`work-port` in the configuration, or
  `--work-port` on the command), and admits whoever its machine's swarm admits. What is
  written for the port must be a port, a whole number from 0 to 65535: where it is not, the
  daemon does not listen, and every command says so until it is put right. A machine which
  compiles a step runs that step's macros and compiler plugins: joining a swarm is trusting
  its machines with that.
- A link is made by the machine which joined, to the machine which invited it, and work then
  goes both ways along it. Two machines which are both linked to a third, and not to each
  other, do not compile for each other.
- The two machines' Furies must be the same build, and a step is only taken by a machine with
  the same compiler.

### Watching a build

`fury serve` serves a web front-end from the daemon, at `/fury/` on the machine's Pyrocosm
hub, which is `http://localhost:8090/fury/` unless the hub is elsewhere; `fury serve stop`
stops it, and a `serve` line in `~/.config/fury/config.tel` serves it whenever the daemon runs.

Each build the daemon carries out is listed as it starts, the newest first, and the newest is
shown until another is chosen. A build is shown as an annulus of its steps: a band for each
rank of them, with the steps which need nothing at the centre and the module which was asked
for at the rim, so that every step is outside all it needs. A step is a sector of its band, as
wide as it has sources beside the others of its rank, and is filled clockwise as far as its
compiler has got; one which was compiled before is full from the start. Beside the chart are
the steps being compiled, those which failed, and those which were not attempted since a step
they need was not built, and a build which is running has a gauge at the head of the page.

The steps are laid out once, when a page first shows the build, so that a step keeps its
place. From then on the chart is drawn again as the steps move, up to ten times a second, and
only a band whose drawing has changed is sent to the page, over the socket every Pyrocosm
front-end keeps open. A large build is drawn less often, so that drawing it takes no more than
a fifth of the time.
The builds are the daemon's memory of them and no more: the latest fifty, until it stops.
What a compiler said of a step is not shown here yet, and nor is an artifact being linked.

### Agents

The daemon is an [MCP](https://modelcontextprotocol.io/) server, built on Soundness's
synesthesia, which every Fury daemon serves from its start. The machine's Pyrocosm hub serves
its tools at one address with those of every other Pyrocosm tool, each under its tool's name:

```sh
claude mcp add --transport http pyrocosm http://localhost:8090/mcp
```

`fury_builds` and `fury_build` say what the daemon has built and is building, step by step;
`fury_check` and `fury_modules` say what is wrong with a build file and what it declares;
`fury_launch` starts a build and answers at once, `fury_launched` follows it and has all it
printed, and `fury_cancel` abandons it. [The guide](/doc/guide/agents.md) has the rest, and is
the server's `fury://docs` resource.

## What is kept

Each step's output is kept as a LIRA file, in a directory of its own under `fury/store` in the
user's cache, named by its **key**: a digest of everything its compiler was given. That is the compiler's
version and its options, the universe, each source and resource by its path and what is in
it, each file from beyond the build, each compiler plugin, and each step it is compiled
against. A step whose key is there already is not compiled, in any workspace of the machine,
since no path of the machine is in a key.

A step it is compiled against is in the key by its **interface**, and not by its bytes: the
atoms which LIRA's `tasty/2` discipline makes of its TASTy, which are its signatures and the
bodies of its inline definitions. So a change to how a step does what it does gives that step
a new key and the same interface, and nothing compiled against it is compiled again. Three
kinds of step are in a key by their whole **content** instead, every byte they made:

- a step which has a macro, and each step that one is itself compiled against, since a macro
  runs, in the compiler of whoever calls it, code which no interface shows;
- a step whose TASTy the discipline cannot yet read;
- a step which has Java sources.

An artifact is kept the same way, by the content of every step it is made of and what it is
told, and is copied from where it is kept to where it is written.

The file of an entry is `step.lira`: one section, of what the step made and the atoms of its
interface, which are those its key was worked out from and are not made twice. A compiler
reads directories and not LIRA files, so what a step made is also kept unpacked, under
`fury/classes`, by the same key; that is what a classpath names. The file is written from
there by a thread of the lowest priority, after the step has ended and those compiled against
it have begun, so that no step waits for a file. An entry which has its file and is not
unpacked, as one made on another machine is, is unpacked when it is first needed; so
`fury/classes` may be deleted at any time.

An entry is added whole, or not at all. It is made in a directory which nothing reads, and
moved to its key in one step, which the filesystem does atomically, once it is complete; a
build which fails or is killed leaves nothing under a key. Where two builds make the same
thing, the first stands. An entry is never changed afterwards.

- `fury cache` says how many entries are kept, of how many bytes as files and unpacked, how
  long the files took to make beside how long their steps took to compile, and how many have
  no atoms.
- `fury cache clear` deletes them all. Nothing else ever does: the store only grows.
- `fury build --force`, or `-f`, uses nothing which is kept, and what it makes stands in its place.

A step which is not compiled again is listed as it was compiled before, with how many things
its compiler had to say of it then; what they were is not kept, and is seen by compiling it
again.

### Commands

A `command` of the build file is a subcommand of `fury`, offered with the rest when a command
line is completed:

```tel
command test
  argument --only *
  run example/test $only
```

is run as `fury test`, and its argument is given as `--only Foo` or `--only=Foo`. An argument is
declared as it is given, with its dashes, and may have a default; a `run` line has its value by
its name alone, as `$only`. A word which is not a declared argument is an error, and so is an
operand: a command takes nothing it does not say it takes, and one which is given anything else
says how it is written and ends with status 2, as any subcommand given an option it does not
take does.

The modules a command builds, and those it runs, are built together, as one plan. That is as far
as a command is yet carried out: nothing runs a module, extracts from the store or watches a
file, and a step's choice of option changes nothing. Each of these is said, and a
command with a `run` or an `extract` ends with status 15.

A command may not have the name of one of Fury's own subcommands: `command build` or `command
check` is an error, which `fury check` reports.

### Editing the build file

`fury edit` holds the commands which rewrite `build.tel`. None of them writes the file out anew:
each makes its changes to the document as it was read, by the operations the TEL specification
gives for that (§22.2), so every comment, blank line and remark of what is left stays where it
was. The result is read again before it is written, and the file is left alone unless it is
still a build which says what it did.

What is from beyond the build may be named by its address, until a coordinate is resolved
through an index:

```
module xz
  include https://repo1.maven.org/maven2/org/tukaani/xz/1.10/xz-1.10.jar
    hash 95c63c1a55b22dd6453890a419cc1a640f790bbf7d8ae82db1e30aefefb08888
```

An address is of one file, which is fetched once and kept beneath `~/.cache/fury/fetch`. Fury
knows nothing of where the file is from or what it needs in turn, so each file needed is named,
and a module which holds one may include the modules which hold those it needs. The `hash` is
the SHA-256 of the file, as `shasum -a 256` prints it: a step which needs a file whose hash is
another is not built. An address with no hash is a warning of `fury check`, and `fury edit hash`
fetches each file the build names, and writes the hash of each which has none. A hash which is
written and is wrong is said, and is left as it is.

`fury edit reduce` rewrites the build as its transitive reduction. A module is compiled against
what it includes and requires, and whatever those include in turn, so an `include` says nothing
when another of the module's inclusions already passes the same module on, and a `require` says
nothing when any other of its inclusions or requirements does. Those lines are deleted, and no
others: an inclusion which is reached only through a requirement stays, because a requirement is
not passed on to the modules which include this one. A dependency written for the whole module is
deleted only if it is spare in every universe the module is built for, and one written in a
`universe` block if it is spare there. A dependency from beyond the build is never deleted.

```
$ fury edit reduce
fury: build.tel: 1719 dependencies deleted from 512 modules
```

Two details of the text are not kept, because the TEL presentation model does not record them.
The spaces before a remark become two (§18.1), so remarks which were aligned in a column no
longer are. And a blank line between a comment and the line after it is lost: the reference
parser puts the comment and that line in one block, which has nowhere to count the blank line.

### The schema, and how it changes

What a build file may say is [`build.schema.tel`](../build.schema.tel), a TELS schema, and the
model Fury holds a build in (`fury.Model`) is derived from the same fields. A build file may name
the schema it was written against on its first line, by that schema's signature:

```
tel 1.0 Њðñӝẃ5ìF3WγӯBẌқ4fſçÇῚÆþÆḀᾱῺκanῘdε
```

A file which names none is read as the schema the running Fury reads. One which names a schema
is read if that schema is one Fury ships — the current one, or one an earlier release was
published with, kept in [`schemas/build`](../schemas/build) — and is *compatible* with the
current one, by TEL's subtype relation: everything a file written against it may say, the current
schema can read. The file is then validated against the schema it names. A file naming a schema
Fury does not ship, or cannot read, is refused, with the reason.

So the schema may change, and what a change does to existing build files is decided by the suite
rather than by review:

- a published schema, `schemas/build/<n>.tel`, is never edited or removed;
- a change to `build.schema.tel` must leave every published schema compatible with it (the test
  "the schema fury reads can read what was written against each published one"), which adding an
  optional field does and removing a field, or requiring a new one, does not;
- `fury.Model` must have the fields of `build.schema.tel`, in its order (the test "the model has
  the schema's fields, in its order");
- when a release is to ship a changed schema, the schema is copied to `schemas/build/<n+1>.tel`,
  and the specimen's first line is given its signature (the test "the specimen build file names
  the schema fury reads" prints it).

## The schemas

The TEL schemas a build is written against are at the root of this repository, and ship inside
fury: `build.schema.tel`, `tool.schema.tel`, `guarantees.schema.tel`, `local.schema.tel`,
`lock.schema.tel` and `registry.schema.tel`, with `scalac.tool.tel`, the descriptor of the
built-in Scala tool. `build.tel` and `local.tel` are specimens: the tests validate and decode
them, and `build.tel` deliberately exercises more than fury can yet build: `fury check` finds in
it the flag and the two settings it invents.

## Building

The libraries fury builds against (Soundness, Pyrocosm and lira) are pinned in
[`etc/refs`](../etc/refs), and the tools it runs in [`etc/tools`](../etc/tools).

```sh
make sync-deps   # install the pinned releases into ~/.ivy2/local
make tools       # install fume and flare
make test        # run the suite with fume  (make test-plain uses plain java)
make fury        # build the native executable for this machine
make install     # copy it to ~/.local/bin
make check       # check the sources with flare
```

A release is cut by a signed tag on a commit CI has passed; the tag is the only place the
version is declared:

```sh
git tag -s X.Y.Z && git push --tags
```
