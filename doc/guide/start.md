# Getting started

Fury builds a project from a [build file], `build.tel`, which says what the project's
[modules][module] are and what each is made from. This page installs Fury, writes a first
build file and builds it. The pages after it cover the [build file](build-file.md) in full,
[toolchains](toolchains.md), [universes](universes.md), [artifacts](artifacts.md),
[commands](commands.md), [Rust](rust.md), the [cache](cache.md), [building on several
machines](swarm.md) and [agents](agents.md); the [reference](reference.md) lists every keyword
and subcommand.

## Installing

Fury is installed by a script, which puts the `fury` command in `~/.local/bin`:

```sh
curl -fsSL https://propensive.dev/fury | sh
```

Fury needs Java 25 or later to run, and fetches one if the machine has none. `fury about`
says which version is installed, and `fury install` adds tab-completion for your shell and
a manual page.

Fury runs as a daemon: the first command starts it, and each later command reaches it in a
few milliseconds. `fury quit` stops it.

## A project from a template

`fury init` writes a small project which builds as it stands: a build file, and a source
which says hello. Run it in a new directory, with the name of a template:

```sh
mkdir hello && cd hello
fury init jvm-app
```

```
fury: a new project, a program which runs on the JVM, as a jar, in ~/hello:
  build.tel
  src/app/hello.Main.scala
fury: build it with `fury build hello/app`
```

```tabular
column  Template
column  What it makes
column  What the machine needs
row  `jvm-app`      a program which runs on the JVM, as a jar
row  `jvm-library`  a library for the JVM, which other modules build upon
row  `js-app`       a JavaScript program, as one script, compiled by Scala.js
row  `js-library`   a library for JavaScript, compiled by Scala.js
row  `native-app`   a native executable, compiled by Scala Native   `clang`
row  `android-app`  an Android application, as a package            the Android SDK, at `ANDROID_HOME`
```

`fury init` alone lists them, each with the options it takes, which are written after its
name. Every template takes `--name`, which is the name of the project, of its package and of
what it makes, and is `hello` where it is not given; `js-app` takes `--minimized` too, for a
script which Google's Closure compiler has made smaller.

```sh
fury init js-app --name calc --minimized
```

An option is one of three kinds, and `fury init` says which values each takes:

```tabular
column  Option
column  What it is
row  `--<choice> <value>`    one of the values the template has for it; the first where it is not given
row  `--<switch>`            something which is so where it is written
row  `--<variable> <value>`  text, which must match the pattern the template has for it
```

The files are written into the directory the command is run in, which must have nothing in
it but files and directories whose names begin with a `.`, as `.git` does. `--force` writes
them beside whatever else is there. A file which is there already is never written over: the
command then says which, writes nothing, and ends with status 34.

`fury init --from <directory> <template>` takes the template from a directory of templates
of your own, in place of Fury's. A template is a `template.tel`, which says what it takes,
and a [Jiku](https://github.com/propensive/jiku) store, which holds its files at every
combination of what may be chosen; nothing in one is a program. The
[design](../fury.md#12c-fury-init-a-project-from-a-template) says how one is written.

The rest of this page builds a project up by hand, which is the way to learn what a
template's two files say.

## A first build file

A build file is a [TEL] document called `build.tel`, at the root of the project. Each line
is a keyword followed by its values, and whatever belongs to a line is indented beneath it,
by two spaces. This one declares a project `plays` with one module:

```tel fuel
path build.tel
highlight  project plays  a project, and its name
highlight  module hamlet  a module of it, known as `plays/hamlet`
highlight  source src/hamlet/*.scala  the files the module is compiled from
##
tel 1.0

project plays
  module hamlet
    source src/hamlet/*.scala
```

The module needs a source to compile:

```scala fuel
path src/hamlet/plays.Hamlet.scala
##
package plays

object Hamlet:
  def line: String = "To be, or not to be"
```

## Checking it

`fury check` reads the build file and reports everything wrong with it, without building
anything:

```sh
fury check
```

A file with nothing wrong is summarized, and the command exits with status 0:

```
build.tel: valid
  project plays
    module hamlet: 1 source globs; includes
```

A mistake is shown where it is, with the lines around it:

```
build.tel:4:7: error ↯/s.118.1/t.3.10/f.33.13.8
the TEL document is invalid because a scalar value or struct failed a named validator: a toolchain
is referred to by its name, which is in kebab-case

 3│ project plays
 4│   use Tools
 5│
```

Every problem is reported at once, and the status is 1. Any command which needs the build
file finds it at or above the directory it is run in, so Fury may be run from anywhere in
the project; where there is no `build.tel` to find, the status is 3.

## Building it

A module is built by its name, which is its project's name, a `/`, and its own:

```sh
fury build plays/hamlet
```

[Tab-completion](reference.md#tab-completion) offers the modules of the build file, and the
options of `build`.

### The plan

Fury first works out a [plan]: one [step] for each module the build needs, which is the
module that was asked for and every module it depends on. The plan is drawn with each step
beneath those it needs:

```
1 step to build plays/hamlet, each beneath those it needs:

● plays/hamlet
```

A larger build has a lane for each chain of steps:

```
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

A module the build file does not have, a step which needs one it does not have, and
modules which need each other are reported here, with status 32.

### The steps

The plan is then carried out. A step is compiled as soon as the steps it needs are done,
several at a time, and each is reported as it ends with whatever its compiler said:

```
fury: building plays/hamlet with Scala 3.11.0-1290e9d4f654750c-pro-1.13.2
  ✓ plays/hamlet: 1 file in 1s

fury: built plays/hamlet: 1 step in 2s, into ~/.cache/fury/build/deca0c0f…
```

The first line names the compiler, which is the one Fury was built with.

On a terminal the build is shown on a board which fills the screen: the same report, above
a bar for each step being compiled, which says how far its compiler has got, and one for
the build as a whole. When the build ends the board closes and the whole report is printed.
Escape or Ctrl+C [stops a build](commands.md#stopping-a-build): no further step is started,
the compilers of those being compiled are stopped, and the status is 130.

A step which fails is shown with its errors, each with its source lines; the steps which
need it are not attempted, and the status is 1.

### Building it again

Run the same command again, and nothing is compiled:

```
  ✓ plays/hamlet: 1 file, as compiled before

fury: built plays/hamlet: 1 step (1 as compiled before) in 0ms, into ~/.cache/fury/build/deca0c0f…
```

Fury keeps what each step made in a [cache], and compiles a step again only when something
it is made from has changed. [What is kept](cache.md) explains what counts as a change.

## Where the output is

Nothing is written into the project. What a build makes is in your cache directory, under
`fury/build`, in a directory named for the project's path. In it each step has a directory,
`<project>/<module>`, which holds:

```tabular
column  Name
column  What it is
row  `classes`    what the step's compiler made, as a link to where the cache keeps it
row  `options`    the options the compiler was last given, one to a line
row  `artifacts`  each artifact made from the step
row  `link`       what a linker left while making an artifact
```

What is built for a universe other than the JVM is one directory further down, named for
the universe, as `plays/hamlet/sjsir`.

## A second module

Most projects have several modules, which depend on each other. Step through this build
file as it grows:

```tel fuel
path build.tel
frame
  label One module
  code
      tel 1.0

      project plays
        module hamlet
          source src/hamlet/*.scala
frame
  label A second, which is compiled against the first
  highlight  include hamlet  `hamlet` is part of `macbeth`
  code
      tel 1.0

      project plays
        module hamlet
          source src/hamlet/*.scala

        module macbeth
          source src/macbeth/*.scala
          include hamlet
frame
  label Something made from it
  highlight  artifact macbeth.jar jvm-app  a jar which runs
  code
      tel 1.0

      project plays
        module hamlet
          source src/hamlet/*.scala

        module macbeth
          source src/macbeth/*.scala
          include hamlet
          artifact macbeth.jar jvm-app
            set main-class plays.Macbeth
##
```

The new module has a source of its own, which uses the first module's:

```scala fuel
path src/macbeth/plays.Macbeth.scala
##
package plays

object Macbeth:
  def main(args: Array[String]): Unit = println(Hamlet.line)
```

`fury build plays/macbeth` now plans two steps, builds `plays/hamlet` first, and then makes
the jar, saying where it is:

```
  ✓ plays/hamlet: 1 file, as compiled before
  ✓ plays/macbeth: 1 file in 1s
  ✓ plays/macbeth macbeth.jar: 9136 KiB in 200ms, at ~/.cache/fury/build/deca0c0f…/plays/macbeth/artifacts/macbeth.jar

fury: built plays/macbeth: 2 steps (1 as compiled before) and 1 artifact in 1s, into ~/.cache/fury/build/deca0c0f…
```

The jar holds the module, everything it includes and the Scala library, so it runs alone:

```sh
java -jar ~/.cache/fury/build/deca0c0f…/plays/macbeth/artifacts/macbeth.jar
```

## What to read next

- [The build file](build-file.md): sources, dependencies and files from beyond the build.
- [Toolchains](toolchains.md): the compiler's options and plugins.
- [Universes](universes.md): building for Scala.js, Scala Native and one platform.
- [Rust](rust.md): crates of your own and from crates.io, for any platform.
- [Artifacts](artifacts.md): scripts, executables, jars and LIRA files.
