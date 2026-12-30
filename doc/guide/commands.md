# Commands

Everything Fury does is a subcommand of `fury`. This page covers the ones which work on a
[build file]: building, the commands a build file declares, and the ones which rewrite it.
The [reference](reference.md#subcommands) lists every subcommand.

## `fury build`

```sh
fury build plays/hamlet
```

`build` takes one module or several, plans them together, and builds them. Its options:

```tabular
column  Option
column  What it does
row  `--universe <name>`  builds for that universe, where the JVM is otherwise built for
row  `--artifact <path>`  makes only the artifact at that path; may be repeated
row  `--force`, `-f`      compiles every step, using nothing which is kept, and keeps what it makes in its place
row  `--background`       starts the build and returns at once, showing nothing of it
row  `--terse`, `-t`      reports each thing a compiler says as one plain line, with no board and no diagram of the plan
```

A report is terse without `--terse` where the output is not a terminal, or where an agent
ran the command; and in a GitHub Actions workflow each line has an annotation beside it,
which GitHub shows against its line of the source. `fury check` and `fury editor` take
`--terse` too.

An option's value may follow it after a space or an `=`, so `--universe sjsir` and
`--universe=sjsir` are the same. An option which is none of these is refused, as it is by
every subcommand: nothing is built, how the command is written is said on standard error,
and the status is 2.

```tabular
column  Status
column  What happened
row  0  everything was built
row  1  the build file has errors, a step failed, or an artifact was not made
row  2  the command line was not understood
row  3  there is no `build.tel` at or above the directory
row  15  the plan is for a universe which nothing builds yet
row  32  no plan could be made: a module is not in the build, or modules need each other
row  130  the build was stopped
```

### Stopping a build

Ctrl+C stops a build, as Escape does on its board, and as `fury cancel` does from another
shell:

```sh
fury cancel
```

```
fury: cancelled the build of plays/hamlet
```

`fury cancel` stops every build the daemon is running, whatever started it: a build in
another terminal, one [in the background](#a-build-in-the-background), a command which
[watches](#running-a-command-again-as-files-change), and [`fury editor`](#fury-editor).
With none it says that no build is under way.

A build which is stopped starts no further step and no link, and stops the compiler of
each step being compiled. Those steps are listed as cancelled, and the status is 130:

```
  - plays/yorick: cancelled

fury: the build of plays/hamlet was cancelled: 0 of 2 steps were built, in 4s
```

Nothing of a step which was stopped is kept. Its compiler writes to a directory which
nothing reads, and that is deleted: the step is not in the [cache](cache.md), is not
remembered as one which failed, and is compiled afresh by the next build which wants it.
A step which was built before the build was stopped is kept as any other is.

A compiler is stopped only if no build wants what it is making. Where another build
[waits for the same step](#two-builds-at-once), the build which is stopped leaves at
once, and the compiler goes on for the other.

A Scala compiler stops when it next says how far it has got, which is between one phase
of one source and the next, and `rustc` is killed. A build waits two seconds for its
compilers to stop and then ends regardless; a compiler which has not stopped by then
goes on in the daemon, and what it makes is thrown away. That is so of `javac`, which
cannot be stopped once it has started, and of a link, which is finished. It is also so
of every Scala compiler while Fury is built on Soundness 0.85.0, whose compiler driver
does not pass the request on. A step which is being compiled on
[another machine](swarm.md) is not stopped there.

### When each step is compiled

A [step] is compiled once every step it needs has been, and once the build's schedule has
room for it. `fury schedule` says what the schedule is:

```sh
fury schedule
```

```
fury: builds are scheduled as `fixed 4`
```

and changes it for every build which starts afterwards, on this machine, until it is changed
again:

```sh
fury schedule fixed 3 critical
```

```tabular
column  Schedule
column  What it does
row  `fixed <count>`  compiles no more than that many steps on this machine at once, for all its builds together
row  `unbounded`      compiles every step as soon as it can be
row  `learned`        compiles as many at once as this machine has been seen to gain by
```

Either may be followed by the order steps are taken in when more are ready than can start:

```tabular
column  Order
column  Which step is started first
row  `planned`   the earliest in the build's plan, which is what is assumed
row  `critical`  the one with the most source in the longest chain of steps which wait for it
row  `largest`   the one with the most source of its own
```

`learned` takes no order: it starts the step with the longest chain of work waiting on it,
by how long each step of the chain took when it was last compiled, or by its size if it
never was. It starts another only while that would end the build sooner: more steps at once do more
work in all, and make each step slower, and which matters more depends on the shape of what
is left. So as a build goes on Fury forecasts the rest of it, playing it forward at the rates
it has learned with each number of steps at once, and keeps to the least number whose
forecast is as short as any. A build which is mostly one chain is compiled a step or two at
a time, and a broad one as many at once as the machine gains by.
What it knows of that it has from the builds this machine has run, under any schedule: how
long each step takes alone, and how much slower each is for every other compiled beside it.
A number of steps it has hardly seen it tries, which is how it finds where more stops
helping. Another program's load counts as so many steps, but only what is beyond the load other
programs usually have while this machine builds, since some of that the build itself
causes. Nothing more is started while the daemon's heap is nearly full. What it has learned is kept in
`~/.local/state/fury/model`, one file for each machine, and may be deleted. It is beneath
`XDG_STATE_HOME` where that is set, as everything Fury keeps of this machine is.

A step with nothing to compile, or which was compiled before, takes no room and is never
kept waiting. Steps given to another machine of a [swarm](swarm.md) are counted against
that machine's room, and not this one's.

Each build records what it measures of itself: every step's size and what it needs, when it
started and ended, and the load, memory and collector of the machine once a second.
`fury telemetry` says where:

```sh
fury telemetry
```

```
fury: builds on this machine record themselves in ~/.local/state/fury/telemetry/elsinore.log
```

The record is not part of the [cache], and `fury cache clear` leaves it.

### Pausing builds

`fury engine pause` has every build of the daemon start nothing more, which leaves the
machine quiet for something which needs it so, such as a benchmark:

```sh
fury engine pause
```

A step which is being compiled is not interrupted, so the command waits until each has
ended, behind a single gauge of how far they have got together, and then says:

```
fury: builds are paused, and nothing is being compiled
```

What follows it has the machine to itself. Leaving the gauge, with Escape or Ctrl+C, ends
the wait and not the pause. A build which is paused says so on its board and on the page
[`fury serve`](swarm.md) serves, and waits; one which is started while builds are paused
waits from the start. Nothing is linked either, and a machine of a [swarm](swarm.md) which
is paused compiles nothing for the others, who compile it themselves.

```sh
fury engine resume
```

```
fury: builds are resumed
```

One build is paused by its [name](#which-build-comes-first), and the others go on. The
command waits for that build's steps alone:

```sh
fury engine pause brave-otter
```

```
fury: brave-otter, the build of plays/lear, is paused, and nothing is being compiled for it
```

`fury engine resume brave-otter` resumes that build, and `fury engine resume` with no name every
build, however it was paused. Where every build was paused and one is resumed, the others
stay paused, each for itself, and a build which starts afterwards is not.

A pause lasts until it is resumed, or the daemon stops: a daemon which starts is not paused.

### Which build comes first

Every build has a name, an adjective and an animal, which it says as it starts, and the page
`fury serve` serves has it before each build in its list. Pyrocosm issues the name, so
nothing else on the machine is called the same while the build is listed: no other build,
and no session of Flame or run of Fume or Flare:

```
fury: building plays/hamlet with Scala 3.11.0, as calm-zebra
```

`fury engine` alone says whether builds are paused, and lists those under way in the order
they come in:

```sh
fury engine
```

```
fury: builds are not paused; 6 steps are being compiled
  calm-zebra: the build of plays/hamlet; 4 compiling, 3 waiting
  brave-otter: the build of plays/lear; 2 compiling
```

The builds of a daemon have the machine between them: together they compile as many steps
at once as one build would, by the [schedule](#when-each-step-is-compiled), and a step of
one build is started whenever there is room for it. What room there is goes first to the
build which began first, so that it is over as soon as it can be, and the others have the
room it does not use; no room is kept empty for its sake. A build which has steps waiting
behind another's says so on its board:

```
214 of 351 steps done, behind another build
```

`fury engine boost` puts a build before every other, by its name:

```sh
fury engine boost brave-otter
```

```
fury: brave-otter, the build of plays/lear, now comes before every other build
```

### A build in the background

`--background` starts a build and returns to the shell at once, with nothing printed and
the status 0:

```sh
fury build --background plays/hamlet
```

The build goes on in the daemon, and keeps what it makes as any build does. A build file
which is missing or has errors is still reported before the shell is returned to, with
its status. Nothing else of the build is shown in the terminal: [`fury serve`](swarm.md)
shows it as it runs, and the same build without `--background` waits for whatever of it
is still being compiled and reports the rest as compiled before, or as having failed.
`fury cancel` stops it:

```
fury: cancelled the build of plays/hamlet, which was in the background
```

`--background` is an option of `fury build` alone: neither a command of the build file
nor `fury editor` has it.

## Commands of the build file

A build file may declare a [command], which becomes a subcommand of `fury` and is offered
with the rest when a command line is completed:

```tel fuel
path build.tel
highlight  command compile  run as `fury compile`
##
tel 1.0

command compile
  build plays/hamlet
  build plays/macbeth
    artifact macbeth.jar

project plays
  module hamlet
    source src/hamlet/*.scala

  module macbeth
    source src/macbeth/*.scala
    include hamlet
    artifact macbeth.jar jvm-app
      set main-class plays.Macbeth
    artifact macbeth xek
      set main-class plays.Macbeth
```

`fury compile` builds both modules as one plan. A `build` line with `artifact` lines makes
those artifacts of its module alone; one with none makes them all.

### Arguments

A command takes only the arguments it declares. An argument is declared as it is given,
with its dashes, and may have a default after it; a `run` line has its value by its name:

```tel fuel
highlight  argument --only *  an argument, and its default
highlight  $only  its value
##
command test
  argument --only *
  run plays/test $only
```

That is run as `fury test --only Hamlet` or `fury test --only=Hamlet`. A word which is not
a declared argument is an error.

### Choosing the cases of options

A module may vary along an `option`, which has a `case` for each way it may be compiled. A
case may give the module's compiler options of its own (`tool`), add sources (`source`) and
take sources away (`omit`). The first case of an option is the one a module is compiled
with, unless another is chosen. A `set` line beneath a `build` or a `run` chooses one for
that module, and an argument which names an `option` chooses the case it is given, over
whatever the line says:

```tel fuel
highlight  set speed thorough  the case this command compiles the module with
highlight  option speed  the argument's value is a case of this option
##
command audit
  build plays/hamlet
    set speed thorough

command link
  argument --speed quick
    option speed
  build plays/hamlet

project plays
  module hamlet
    source src/hamlet/*.scala
    option speed
      case quick
      case thorough
        tool scalac
          set explicit-nulls
```

`fury audit` compiles `plays/hamlet` with the case `thorough`. `fury link` compiles it with
`quick`, the argument's default, and `fury link --speed thorough` with `thorough`. A case
which the option does not have is an error. What a case includes, requires, excludes or
obviates is not yet acted on.

### Running a command again as files change

A command with a `watch` line is carried out, and then again whenever a file it watches
changes, until Ctrl+C or [`fury cancel`](#stopping-a-build), when it ends with status 130:

```tel fuel
highlight  watch *  every file the command is built from
##
command dev
  watch *
  build plays/hamlet
```

```
fury: command dev is built again when any of 4 files changes; Ctrl+C stops

fury: src/hamlet/plays.Hamlet.scala changed
```

`watch *` watches every source the command's modules are made from, and those of every
module they need, with the build file. Any other pattern is a glob from the root of the
build, and watches the files it matches: `watch doc/*.md`. The build file is read again
each time, so a change to it is a change to what is built. A file which is made or deleted
is a change, as one which is written is. A build which is under way when a file changes is
finished before the next begins: only stopping the command stops it.

### Two builds at once

A step is compiled once, however many builds want it. Where two builds running at the same
time, such as a command which watches and `fury editor`, need the same module compiled
from the same sources with the same options, the second waits for the first and is given
what it made and what its compiler said:

```
  ✓ plays/yorick: 1 file in 5s, as it was compiled for another build, of plays/hamlet
```

Two builds which give a module's compiler different options compile it apart. A build
which is kept up says so when another one is, since that is seldom meant:

```
fury: the editor and command audit compile plays/hamlet for jvm differently, so each compiles it for itself:
        command audit alone gives its compiler -Yexplicit-nulls
```

A step which fails is remembered while the daemon runs, so a build of the same sources
with the same options reports what the compiler said without compiling them again:

```
  ✗ plays/yorick: failed in 35s, as when it was last compiled
```

`fury build --force` compiles them regardless.

Which of several builds has the machine first is [another matter](#which-build-comes-first).

### What a command cannot do yet

The modules a command builds, and those it runs, are built together. That is as far as a
command is carried out today. A `run` line does not yet run its module, and `extract`
copies nothing out; each says so, and a command with a `run` or an `extract` ends with
status 15.

A command may not have the name of one of Fury's own subcommands: `command build` is an
error, which `fury check` reports.

## `fury editor`

A source file may be compiled in more than one way: for each [universe](universes.md) its
module is built for, and with each case of each option its module has. Someone reading
the file in an editor wants one of them, and the same one whatever else is being built.
The `editor` block of the build file says which:

```tel fuel
highlight  universe jvm sjsir  the universes an editor prefers, the first before the second
highlight  set optimization debug  the case of an option, for every module which has it
##
editor
  universe jvm sjsir
  module plays/hamlet
  module plays/macbeth
  set optimization debug
```

```tabular
column  Keyword
column  What it says
row  `universe`  universes, on one line: a module is compiled for the first of them it is built for
row  `module`    a module an editor is shown; with none, it is shown every module
row  `set`       an option and its case, chosen for every module which has the option
```

A module which is built for none of the universes the block prefers is compiled for the
one it would be built for alone, and so is every module where there is no `editor` block.
The block chooses from what the build file says, and adds nothing to it.

```sh
fury editor
```

`fury editor` compiles what an editor is shown, from the files as they are saved, and
again whenever one of them or the build file changes, until Ctrl+C or `fury cancel`, when
it ends with status 130.
Nothing is linked: an editor is shown what compilers say, and not what is made. `fury
editor --once` compiles it once and ends, with the statuses of `fury build`. A crate is
not compiled for an editor yet.

## Editing the build file

`fury edit` holds the commands which rewrite `build.tel`. Each changes the document as it
was read, so every comment and blank line of what is left stays where it was. The result is
read again before it is written, and the file is left alone unless it is still a build
which says what it did.

### `fury edit hash`

A file from beyond the build is [named by its address](build-file.md#a-file-from-beyond-the-build),
and held to its hash. `fury edit hash` fetches each file the build names and writes the
hash of each which has none:

```sh
fury edit hash
```

A hash which is written already, and is wrong, is reported and left as it is.

### `fury edit reduce`

A module is compiled against what it includes and requires, and whatever those include in
turn. So an `include` says nothing when another of the module's inclusions already passes
the same module on. `fury edit reduce` deletes every such line:

```sh
fury edit reduce
```

```
fury: build.tel: 1719 dependencies deleted from 512 modules
```

An inclusion which is reached only through a requirement stays, because a requirement is
not passed on. A dependency written for the whole module is deleted only if it is spare in
every universe the module is built for. A dependency from beyond the build is never
deleted.

Two details of the text are not kept. The spaces before a remark at the end of a line
become two, so remarks which were aligned in a column no longer are; and a blank line
between a comment and the line after it is lost.

## The daemon

```tabular
column  Command
column  What it does
row  `fury about`      Fury's version, and the daemon serving it
row  `fury log`        what the daemon has been doing; `--follow` keeps showing it
row  `fury quit`       stops the daemon
row  `fury install`    installs tab-completions and the manual page
```

`fury log` shows events at `INFO` and above. `--log-level fine` shows everything, and
`--log-level warn` only what went wrong. The log is kept in memory, its newest thousand
events, and is lost when the daemon stops.
