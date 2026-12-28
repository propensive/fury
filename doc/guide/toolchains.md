# Toolchains

A [toolchain] says how a module's tools are to work: which flags a compiler is given, which
settings, and which plugins. Toolchains are declared at the top of a [build file], each
with a name, and a [project] or [module] says which it is built with.

## Declaring and using one

```tel fuel
path build.tel
highlight  toolchain strict  a toolchain, and its name
highlight  tool scalac  the tool it configures
highlight  use strict  the project's modules are built with it
##
tel 1.0

toolchain strict
  tool scalac
    set explicit-nulls
    set max-inlines 64

project plays
  use strict

  module hamlet
    source src/hamlet/*.scala
```

Beneath a `tool`, `set` turns a flag on or gives a setting its value, and `unset` turns a
flag off. A flag is named as the compiler names its option, without the leading dashes and
letter: `explicit-nulls` is `-Yexplicit-nulls`, and `max-inlines` is `-Xmax-inlines`. The
[reference](reference.md#flags-and-settings-of-scalac) lists them all, and `fury check`
reports one Fury does not know.

Fury has two tools built in: `scalac`, the Scala compiler, and `javac`, the Java compiler
of the JDK Fury runs on.

## Extending a toolchain

A toolchain may `extend` others. It then has everything they have, and what it says itself
stands over what they say:

```tel fuel
path build.tel
highlight  extend base  everything `base` says, and then this
highlight  unset explicit-nulls  over what `base` set
##
tel 1.0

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
    source src/hamlet/*.scala

  module macbeth
    use bare checked
    source src/macbeth/*.scala
```

`use` takes one name or several, and a module's `use` replaces its project's. So `hamlet`
is compiled with `-Yexplicit-nulls -Xmax-inlines 32 -Ycc-new`, and `macbeth` with the last
two alone.

### When toolchains disagree

Toolchains are a flat set: there is no order among those used together. Where two which are
used or extended together say different things of one flag or setting, and neither extends
the other, nothing decides between them, and `fury check` refuses the file until something
does. What decides is whatever brings them together, in a `tool` block of its own: the
toolchain which extends both, or the module which uses both.

```tel fuel
highlight  set max-inlines 64  decides between `deep` and `shallow`
##
toolchain deep
  tool scalac
    set max-inlines 128

toolchain shallow
  tool scalac
    set max-inlines 16

toolchain both
  extend deep shallow
  tool scalac
    set max-inlines 64
```

A toolchain's own word always stands over that of one it extends, so `bare` above is no
conflict with `checked`: `explicit-nulls` comes to `checked` from `base` alone.

## A module's own options

A module may have `tool` blocks of its own, which stand over its toolchains. This is the
place for an option one module needs:

```tel
module macbeth
  use checked
  source src/macbeth/*.scala
  tool scalac
    unset cc-new
    set language experimental.modularity
```

A [universe] block may have them too, for an option which is so in one universe alone.

## Compiler plugins

A compiler plugin is a `component` of the universe's *edge* in the tool, which is the
compilation for that universe. A plugin which is a module of the build is named by
`module`, and is built before any step which uses it:

```tel fuel
path build.tel
highlight  edge jvm  the compilation for the JVM
highlight  module plugins/checker  a plugin the build builds
##
tel 1.0

toolchain linted
  tool scalac
    edge jvm
      component checker
        module plugins/checker

project plugins
  module checker
    source src/checker/*.scala
    source res/checker/** resource
    require scala-lang.org/scala3-compiler 3.11

project plays
  use linted

  module hamlet
    source src/hamlet/*.scala
```

The plugin is given to the compiler as one jar, of what its module made and all that
module needs. A component with no `module` is one from beyond the build, as a released
plugin is; nothing resolves those yet, so it is left out, and named when the build starts:

```
fury: not applied, being from beyond the build: flare
```

An edge may also `set` what is so for that universe alone:

```tel
toolchain web
  tool scalac
    edge sjsir
      set skip specializeTuples
```

## The stack a tool runs on

One setting is not the tool's own, but of how Fury runs it. `set stack <size>` is the stack
of the thread the tool runs on, which decides how deeply nested the code it is given may be:

```tel
toolchain deep
  tool scalac
    set stack 256M
```

A size is a whole number and `K`, `M` or `G`, from `64K` to `4G`, and a compiler has `64M`
where nothing is said. The stack is no part of a step's [key], since it changes whether a
tool finishes and not what it makes.

## What the compiler is

The compiler is the one Fury was built with, whatever version a build file names, and the
build's first line says which:

```
fury: building plays/hamlet with Scala 3.11.0-73957e0a02a6938a-pro-1.12.0
```

It runs inside Fury's daemon, so a macro or a plugin one step compiles is the one a later
step uses, and nothing is started for each step.
