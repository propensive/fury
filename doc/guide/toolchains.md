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

Fury has these tools built in: `scalac`, the Scala compiler; `proscala`, the same compiler
[as Soundness is written for](#proscala-the-compiler-as-soundness-is-written-for); and
`javac`, the Java compiler of the JDK Fury runs on.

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

## `proscala`: the compiler as Soundness is written for

The compiler Fury runs is [Proscala](https://github.com/propensive/proscala), whichever name
it is declared by. As `scalac` it has no option until one is set. As `proscala` it begins
with every option [Soundness](https://soundness.dev/) code is written for, so a toolchain
for such code is two lines:

```tel fuel
path build.tel
highlight  tool proscala  the compiler, with everything below already set
##
tel 1.0

toolchain tools
  tool proscala

project plays
  use tools

  module hamlet
    source src/hamlet/*.scala
```

These are set, and each is taken away with `unset`, as one a toolchain had set would be:

```tabular
column  What
column  Which
row  Proscala's behaviours, each `-Z` and the name  `alias-captures`, `bare-any`, `bare-equality`, `declared-cases`, `deterministic`, `diagnostic-givens`, `distinct-unions`, `explanation-givens`, `frozen-pure`, `gatherable-patterns`, `gatherable-varargs`, `given-prefixes`, `inline-source-maps`, `opaque-mutability`, `pure-iarrays`, `retains-bounds`, `retains-skolems`, `scrutinee-binders`, `spreadable-varargs`, `unboxed-pure-types`, `union-captures`
row  Flags of Scala's own  `experimental`, `new-syntax`, `preview`, `no-flexible-types`, `explicit-nulls`, `check-all-patmat`, `feature`, `deprecation`, `implausible-patterns`, `no-predef`
row  Capture checking, with separation checking  `cc-new`, and the `language` features `experimental.captureChecking` and `experimental.separationChecking`
row  Other `language` features  `experimental.modularity`, `experimental.dependent`, `experimental.genericNumberLiterals`, `experimental.erasedDefinitions`, `implicitConversions`, `experimental.saferExceptions`, `experimental.subCases`, `experimental.multiSpreads`, `experimental.inlineTraits`
row  Settings  `max-inlines 32`, `unused imports`
```

```tel
toolchain unchecked
  tool proscala
    unset cc-new
    unset language experimental.captureChecking
    unset language experimental.separationChecking
    set max-inlines 64
```

- `no-predef` takes Scala's `Predef` away, so `println` and the like are not there. A source
  which says `import soundness.*` has Soundness's in their place. What the `scala` package
  has is still in scope; `set imports java.lang,proscenium` takes that away too, for a module
  which includes Proscenium.
- Six of Proscala's behaviours are left off: `literate-literals`, and five which Soundness
  itself is not yet built with, `bare-patterns`, `check-inlined-closures`,
  `check-sam-closures`, `isolated-macros` and `refined-type-tests`. Each is turned on with
  `set`.
- The defaults are those of the Fury which is run, and a later Fury may set more: a
  behaviour Proscala gains, or one of the five above. `fury check` is unchanged by that,
  and a module may then need an `unset` to compile as it did.
- A module has the compiler by one name. `fury check` refuses a toolchain, a project or a
  module which comes to have both `tool scalac` and `tool proscala`.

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
fury: building plays/hamlet with Scala 3.11.0-1290e9d4f654750c-pro-1.13.2
```

It runs inside Fury's daemon, so a macro or a plugin one step compiles is the one a later
step uses, and nothing is started for each step.
