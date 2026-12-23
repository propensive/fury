# Universes

A [universe] is the form of what a compiler makes. Fury builds for four:

```tabular
column  Universe
column  What is made
column  With
row  `jvm`    classes for the Java virtual machine              the Scala compiler alone
row  `sjsir`  Scala.js IR, to be linked into JavaScript or WebAssembly  the compiler's Scala.js backend
row  `nir`    Scala Native's IR, to be linked into an executable  Scala Native's compiler plugin
row  `native`  a library or an executable of one platform       `rustc`; see [Rust](rust.md)
```

One [module] may be built for several, and each is a separate [step]. The libraries a
universe needs, which are builds of the standard libraries for it, are fetched once and
kept.

## Saying which a module is for

A module which says nothing of universes is built for whichever is asked for. One which
names universes, with `universe` lines, is built for those and no other:

```tel fuel
path build.tel
highlight  universe jvm  for the JVM alone, with a source of its own
highlight  universe sjsir nir  for each of these two, with nothing of its own
##
tel 1.0

project plays
  module hamlet
    source src/hamlet/*.scala
    universe jvm
      source src/hamlet-jvm/*.scala
    universe sjsir nir
```

What the module says itself is so in every universe it names. What a `universe` block says
is so in that one alone: a block may hold a `source`, an `include`, a `require`, a `host`
and a `tool`, each meaning what it does for a module. No universe is a default which the
others are written against.

A `universe` line may name several universes, and is then what would be written for each. A
universe is named by one line of a module, and no more.

`fury check` reports a module which needs, in some universe, a module which is not built
for it.

## Choosing one to build

`fury build` builds for the JVM unless told otherwise:

```sh fuel
alternative The JVM
  code
      fury build plays/hamlet
alternative Scala.js
  code
      fury build plays/hamlet --universe sjsir
alternative Scala Native
  code
      fury build plays/hamlet --universe nir
##
```

There is one exception. A module which names universes, of which the JVM is not one, and
names only one, is built for that one, so a module written for Scala.js alone is built for
it by `fury build` with nothing more said.

A build is for one universe, and every step of it is built for that universe. The classes
for the JVM are still written in the others, because a macro or a compiler plugin is run
from them.

## Platforms

A universe may be narrowed to one [platform], written after it: `nir/linux` is NIR for
Linux, and `nir/linux/arm64` is NIR for Linux on that processor. What a block says is so
for every universe more specific than its own:

```tel fuel
highlight  universe nir/linux  added to what `universe nir` says
##
module sockets
  source src/sockets/*.scala
  universe nir
    host freedesktop.org/pkg-config
      interface openssl 3
  universe nir/linux
    source src/sockets-linux/*.scala
    host freedesktop.org/pkg-config
      interface libsystemd 250
```

A build for `nir/linux/arm64` has what the blocks of `nir` and `nir/linux` say; one for
`nir/darwin/arm64` has only what the first says; and one for `nir` alone has what is so on
every platform. A module is built for a universe which one of its blocks covers, so a
module whose only block is `universe nir/linux` is not built for `nir/darwin`.

Where nothing which is built says anything for a platform, the builds for every platform
are the same build, and it is made once, as `nir`. A single step of which nothing differs
is likewise built once and shared.

The platforms are named as OCI images name them, an operating system and a processor, with
the C library where it is not the usual one:

```tabular
column  Operating system
column  Platforms
row  Linux    `linux/amd64`, `linux/arm64`, `linux/riscv64`, `linux/amd64/musl`, `linux/arm64/musl`
row  macOS    `darwin/amd64`, `darwin/arm64`
row  Windows  `windows/amd64`, `windows/arm64`, `windows/amd64/gnu`
```

## A dependency in another universe as well

A macro may compile what it is given for another universe than its caller's. One which
turns a quoted expression into JavaScript, while its caller is compiled for the JVM, needs
what the caller's dependencies are for Scala.js. A module asks for that with `cross`,
beneath an `include`:

```tel fuel
path build.tel
highlight  cross sjsir  `core` is had for Scala.js as well as for the JVM
##
tel 1.0

project plays
  module core
    source src/core/*.scala
    universe jvm sjsir

  module stage
    source src/stage/*.scala
    include core
      cross sjsir
```

Each module which is crossed is built for that universe first, in a build of its own:

```
fury: for sjsir, which 1 of the modules are had for as well:
```

The module must be one which is built for the universe, which `fury check` verifies. The
step which includes it is given the classpath its crossed modules have there, in its
[build manifest](reference.md#the-build-manifest), where a macro finds it.

## Hosts and interfaces

What code needs of where it runs is not a dependency, and is not written as one. A `host`
line names something the code runs on, as the domain of whoever looks after it, a `/` and
its name, with the release which is meant. Each `interface` beneath it is one thing of that
[host] the code uses:

```tel
module vectors
  source src/vectors/*.scala
  host openjdk.org/jdk 22
    interface jdk.incubator.vector

module tls
  source src/tls/*.scala
  universe nir
    host freedesktop.org/pkg-config
      interface openssl 3
```

A project or a module may have several hosts, one line for each. A module's line stands
whole over its project's line of the same name, and a line in a `universe` block over both.

```tabular
column  Host
column  What it is
column  An interface of it
row  `openjdk.org/jdk <release>`         a Java platform             a module of it; `java.base` is never written
row  `android.com/platform <API level>`  Android                     none: the module is compiled against the platform
row  `freedesktop.org/pkg-config`        the machine's libraries     a library, as its `pkg-config` file names it, and its release
row  `opengroup.org/posix`               the machine's commands      a command; nothing checks these yet
```

The last two names are provisional. A host applies only where what is built can run on it:
a Java platform or Android for the JVM, the machine's libraries for the JVM and Scala
Native. A host Fury does not know is read, and nothing is done with it.

A library is found by its `pkg-config` file: the first `openssl.pc` whose version is
within the release, as `3.6.2` is within `3`, among those `PKG_CONFIG_PATH` names,
Homebrew's, and the system's own. No path is written in the build file. An executable is
linked with the libraries of every module it includes, so an interface is written where the
library is bound, and not where it is linked.
