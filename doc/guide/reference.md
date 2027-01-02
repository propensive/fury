# Reference

Every keyword of a [build file], every subcommand, and the files Fury reads and writes.
The schema itself is `build.schema.tel`, at the root of Fury's repository.

## Keywords

At the top of the file:

```tabular
column  Keyword
column  Values
column  What it declares
row  `toolchain`  a name                  a toolchain
row  `project`    a name                  a project
row  `command`    a name                  a command
```

In a `toolchain`:

```tabular
column  Keyword
column  Values
column  What it says
row  `extend`  toolchain names   the toolchains it is a delta over
row  `tool`    a name            a tool it configures: `scalac`, `proscala` or `javac`
```

In a `tool`:

```tabular
column  Keyword
column  Values
column  What it says
row  `set`    a flag, or a setting and its value  turns the flag on, or gives the setting its value
row  `unset`  a flag                              turns it off
row  `edge`   a universe                          what is so for the compilation for that universe
```

In an `edge`:

```tabular
column  Keyword
column  Values
column  What it says
row  `component`  a name, and perhaps a release  a compiler plugin; `module` beneath it names the module which builds it, and `set` lines its options
row  `set`        a setting and its value       an option for this universe alone
```

In a `project`:

```tabular
column  Keyword
column  Values
column  What it says
row  `description`  text              what the project is
row  `use`          toolchain names   the toolchains its modules are built with
row  `host`         a name, a release something its modules' code runs on
row  `module`       a name            a module
```

In a `module`:

```tabular
column  Keyword
column  Values
column  What it says
row  `description`  text                    what the module is
row  `use`          toolchain names         its toolchains, in place of its project's
row  `source`       a glob, perhaps a form  files it is made from; the form is `resource` or `wit`
row  `include`      a module or an address  a dependency which is part of it
row  `require`      a module                a dependency for its compiler alone
row  `artifact`     a path and a type       something made from it; `set` lines beneath are its settings
row  `assemble`     a module                the module whose artifact this one packages; `path` beneath names it
row  `universe`     universes               that it is built for them, and what is so in them alone
row  `host`         a name, a release       something its code runs on; `interface` lines beneath name what it uses
row  `tool`         a name                  options of its own, over its toolchains'
row  `option`       a name                  a way it varies; each `case` beneath may have `tool`, `source` and `omit` lines, and the first is had unless another is chosen
```

Beneath an `include`:

```tabular
column  Keyword
column  Values
column  What it says
row  `hash`   a SHA-256    the hash a file named by its address must have
row  `cross`  a universe   that the module is had for that universe as well
```

In a `universe` block: `source`, `include`, `require`, `host` and `tool`, each as in a
module.

In a `command`:

```tabular
column  Keyword
column  Values
column  What it says
row  `argument`  a name with its dashes, perhaps a default  an argument the command takes; `option` beneath names an option whose case it chooses
row  `build`     a module                                   a module it builds; `artifact` lines beneath choose which artifacts, and `set` lines the cases of its options
row  `run`       a module, and arguments                    a module it runs (not yet carried out)
row  `watch`     a glob, or `*`                             files whose changes run it again; `*` is every file it is built from
row  `extract`   a module, an entry, a path                 something it copies out (not yet carried out)
```

In the `editor` block:

```tabular
column  Keyword
column  Values
column  What it says
row  `universe`  universes            those an editor prefers, the first before the next
row  `module`    a module             a module an editor is shown; with none, every module
row  `set`       an option, a case    the case of that option, for every module which has it
```

The keywords Fury reads without yet acting on are listed in [the build
file](build-file.md#what-fury-reads-and-does-not-yet-act-on).

## Flags and settings of `scalac`

A flag is turned on with `set <flag>`, and a setting given a value with `set <setting>
<value>`.

```tabular
column  Flags
column  Compiler option
row  `experimental`, `new-syntax`, `preview`, `feature`, `deprecation`, `verbose`  the option of that name
row  `explicit-nulls`, `no-flexible-types`, `check-all-patmat`, `cc-new`, `no-predef`  `-Y` and the name
row  `implausible-patterns`  `-Wimplausible-patterns`
row  `alias-captures`, `bare-any`, `bare-equality`, `bare-patterns`, `check-inlined-closures`, `check-sam-closures`, `declared-cases`, `deterministic`, `diagnostic-givens`, `distinct-unions`, `explanation-givens`, `frozen-pure`, `gatherable-patterns`, `gatherable-varargs`, `given-prefixes`, `inline-source-maps`, `isolated-macros`, `literate-literals`, `opaque-mutability`, `pure-iarrays`, `refined-type-tests`, `retains-bounds`, `retains-skolems`, `scrutinee-binders`, `spreadable-varargs`, `unboxed-pure-types`, `union-captures`  `-Z` and the name
```

```tabular
column  Setting
column  What its value is
row  `release`      the Java release the classes are for; set in `edge jvm`
row  `encoding`     the encoding of the sources
row  `max-inlines`  how deeply inline calls may nest
row  `language`     a language feature to turn on; may be set more than once
row  `imports`      what every source imports at its start
row  `unused`       which unused things are warned of
row  `skip`         a compiler phase to leave out
row  `stack`        the stack of the thread the compiler runs on, as `256M`
```

`proscala` is the same compiler, with the same flags and settings, and with [those Soundness
is written for](toolchains.md#proscala-the-compiler-as-soundness-is-written-for) set before
anything is said.

`javac` has the flag `verbose`, the setting `encoding`, and `release` in its `edge jvm`.
`rustc` has settings of its own, which [Rust](rust.md#settings-of-rustc) lists.

## Subcommands

```tabular
column  Subcommand
column  What it does
row  `fury init [<template>]`       writes a new project into the directory, from a template, with the options the template takes after its name; alone, lists the templates and their options; `--force` writes beside other files; `--from <directory>` takes the template from a directory of them
row  `fury check`                   reads the build file, and reports what is wrong with it
row  `fury build <module>…`         builds modules, and all they need; `--background` leaves it running and returns
row  `fury cancel`                  stops every build which is under way
row  `fury schedule [<schedule>]`   says how builds decide when each step is compiled, or changes it
row  `fury telemetry`               says where builds record what they measure of themselves
row  `fury engine`                  says whether builds are paused, and lists those under way
row  `fury engine pause [<build>]`  has builds, or one build, start no more steps, and waits for those being compiled
row  `fury engine resume [<build>]` lets every build, or one build, start steps again
row  `fury engine boost <build>`    puts a build, by its name, before every other
row  `fury <command>`               runs a command the build file declares
row  `fury editor`                  builds what an editor is shown, and again as its files change; `--once` builds it once
row  `fury edit hash`               writes the hash of each file named by its address
row  `fury edit reduce`             deletes each dependency a module has anyway
row  `fury cache`                   says what is kept, and how large it is
row  `fury cache clear`             deletes everything which is kept
row  `fury serve`                   serves a page which shows builds as they run
row  `fury hub …`                   links machines: see [several machines](swarm.md)
row  `fury hub stop`                stops the machine's hub, which every Pyrocosm tool shares; the next command of any starts one
row  `fury hub restart`             replaces the hub with one of this Fury's build
row  `fury hub log`                 what the hub has been doing
row  `fury log`                     what the daemon has been doing
row  `fury about`                   Fury's version, and the daemon serving it
row  `fury install`                 installs tab-completions and the manual page
row  `fury upgrade`                 upgrades Fury to its newest release
row  `fury quit`                    stops the daemon
```

## Tab-completion

Once `fury install` has been run, the shell completes a `fury` command line, and says what
each thing it offers is:

```tabular
column  After
column  What is offered
row  `fury`                               every subcommand, and each command the build file declares
row  `fury init`                          the templates
row  `fury init <template>`               the options the template takes, but for those given already
row  `fury init <template> --<choice>`    the values of the choice
row  `fury build`                         the modules of the build file, but for those named already
row  `fury build --universe`              the universes Fury knows of, and those the build file names
row  `fury build --artifact`              the artifacts of the modules named, or of every module if none is
row  `fury schedule`                      `fixed`, `unbounded` and `learned`; and after the first two, the orders
row  `fury engine pause`                  the builds under way which are not paused
row  `fury engine resume`                 the builds under way which are paused
row  `fury engine boost`                  the builds under way which have not been put first
row  `fury <command>`                     the command's arguments, but for those given already
row  `fury <command> <argument>`          the cases of the option the argument names, if it names one
```

A word which begins with a `-` is completed to an option of the subcommand before it, and an
option which is given is not offered again, unless it may be repeated. A value is completed
after its option's `=` as it is after a space.

## Exit statuses

```tabular
column  Status
column  Meaning
row  0  the command did what was asked
row  1  the build file has errors, a step failed, or an artifact was not made
row  2  the command line was not understood
row  3  there is no `build.tel` at or above the directory
row  15  a command names a `run` or an `extract`, or a universe, which nothing carries out yet
row  32  no plan could be made
row  33  the build file could not be rewritten, by `fury edit`
row  34  the directory was not made a project, by `fury init`
row  130  the build was stopped, by Ctrl+C or `fury cancel`
```

Statuses 32 and above are Fury's own. The others are those of every Pyrocosm tool, which
also has 8 to 14 and 16 to 18 for its standard subcommands, a configuration which is not
valid, and a command which failed unexpectedly.

What a command was asked for is on standard output: the line which says what was built, and
one for each artifact made; what `fury check` says a build file declares, and how many
problems it has; and what `fury engine`, `fury schedule`, `fury cache`, `fury telemetry` and
`fury edit` report. The plan, each step as it ends, what a compiler says, what is wrong with
a build file, and every failure, after `fury:` and its code, are on standard error. Nothing is
printed with escape sequences where the output is not a terminal, or where `NO_COLOR` is set.

A report is terse where the output is not a terminal, where an agent ran the command, or
where `--terse` asks: each thing a compiler or `fury check` has to say is one line,
`src/Foo.scala:12:5: error: ↯/p.1.7 what is wrong`, with no lines of the source, and a build
has no board and no diagram of its plan. In a GitHub Actions workflow each such line has an
annotation before it, on standard output, which GitHub shows against the line of the file.

## The build manifest

Every step's compiler is told how the step is built, for a macro which asks. The option
`-Xmacro-settings:build.manifest=<file>` names a file of lines, each a key, a tab and a
value. The file is named for the step's [key], so it is another file whenever anything in
it changes.

```tabular
column  Key
column  Value
row  `module`     the step, as `<project>/<module>`
row  `universe`   the universe it is built for
row  `option`     an option its compiler is given; one line for each
row  `classpath`  a universe, a tab, and one entry of the classpath the step's [crossed](universes.md#a-dependency-in-another-universe-as-well) includes have there
row  `plugin`     a universe, a tab, and the compiler plugin a step is compiled with there, where it has one (Scala Native's)
row  `cache`      a directory a macro may keep what it makes in, between builds
```

A step compiled on another machine of a swarm is not given one yet.

## Files

```tabular
column  File
column  What it is
row  `build.tel`                     the build file, at the project's root
row  `~/.config/fury/config.tel`     the daemon's configuration
row  `~/.cache/fury/build`           what each project's steps made, and its artifacts
row  `~/.cache/fury/store`           the cache, as LIRA files
row  `~/.cache/fury/classes`         the cache, unpacked for the compiler
row  `~/.cache/fury/fetch`           files from beyond the build
row  `~/.local/state/fury/schedule`  how builds are scheduled, as `fury schedule` last said
row  `~/.local/state/fury/model`     what the `learned` schedule has learned, a file for each machine
row  `~/.local/state/fury/telemetry` what builds measure of themselves, a file for each machine
```

The cache directory is `~/.cache` unless `XDG_CACHE_HOME` says another, and the state
directory `~/.local/state` unless `XDG_STATE_HOME` does, as the daemon's environment has
them when it starts.
