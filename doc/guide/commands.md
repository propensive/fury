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
row  `--no-cache`         compiles every step, using nothing which is kept, and keeps what it makes in its place
```

An option's value may follow it after a space or an `=`, so `--universe sjsir` and
`--universe=sjsir` are the same.

```tabular
column  Status
column  What happened
row  0  everything was built
row  1  the build file has errors
row  3  there is no `build.tel` at or above the directory
row  4  no plan could be made: a module is not in the build, or modules need each other
row  5  a step failed, or an artifact was not made
```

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

### What a command cannot do yet

The modules a command builds, and those it runs, are built together. That is as far as a
command is carried out today. A `run` line does not yet run its module, `watch` does not
watch, and `extract` copies nothing out; each says so, and a command with a `run` or an
`extract` ends with status 7.

A command may not have the name of one of Fury's own subcommands: `command build` is an
error, which `fury check` reports.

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
row  `fury about`    Fury's version, and the daemon serving it
row  `fury log`      what the daemon has been doing; `--follow` keeps showing it
row  `fury quit`     stops the daemon
row  `fury install`  installs tab-completions and the manual page
```

`fury log` shows events at `INFO` and above. `--log-level fine` shows everything, and
`--log-level warn` only what went wrong. The log is kept in memory, its newest thousand
events, and is lost when the daemon stops.
