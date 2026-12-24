# The build file

A project's build is declared in one file, `build.tel`, at the project's root. This page
covers its form, and how a [module] says what it is made from. Compiler options are in
[toolchains](toolchains.md), building for other [universes][universe] in
[universes](universes.md), and what is made from a module in [artifacts](artifacts.md).

## The form of the file

The file is a [TEL] document. A line is a keyword and then its values, separated by spaces,
and a line which belongs to another is indented two spaces further than it:

```tel fuel
path build.tel
highlight  description  a keyword
highlight  Plays, as values  its value, which runs to the end of the line
##
tel 1.0

# A comment is a line which begins with `#`
project plays
  description  Plays, as values
  module hamlet
    source src/hamlet/*.scala   # a remark may follow a line, after two spaces or more
```

A value which holds spaces, as a description does, follows its keyword after two spaces. A
blank line means nothing, and lines may be in any order within the line they belong to,
except that lines of one keyword stay together: every `module` of a project, then, and
every `include` of a module.

### The first line

The first line says the document is TEL, and may name the version of the build schema the
file was written against, by its [signature]:

```tel
tel 1.0 Њðñӝẃ5ìF3WγӯBẌқ4fſçÇῚÆþÆḀᾱῺκanῘdε
```

A file which names no signature is read against the schema the running Fury has. One which
names a signature is read against that schema, so long as Fury still ships it and can read
everything written against it; otherwise the file is refused, with the reason. Naming the
signature is how a build file keeps meaning what it meant when it was written, as Fury
changes.

## Projects and modules

A [project] groups modules, and a module is what is built. Both are named in kebab-case, a
module is referred to as `<project>/<module>`, and within its own project by its name
alone:

```tel fuel
path build.tel
highlight  include hamlet  a module of the same project
highlight  include plays/hamlet  a module of another
##
tel 1.0

project plays
  description  The tragedies

  module hamlet
    source src/hamlet/*.scala

  module macbeth
    description  The Scottish play
    source src/macbeth/*.scala
    include hamlet

project sonnets
  module core
    source src/sonnets/*.scala
    include plays/hamlet
```

```tabular
column  Keyword
column  Of
column  What it says
row  `description`  a project or module  what it is, in a sentence
row  `use`          a project or module  the [toolchain](toolchains.md) it is built with
row  `host`         a project or module  something the code runs on (see [hosts](universes.md#hosts-and-interfaces))
row  `module`       a project            one of its modules
```

What a project says with `use` or `host` is so for each of its modules, unless the module
says its own.

## Sources

A `source` line names the files a module is made from, by a glob relative to the project's
root. `*` matches within one directory and `**` matches any depth:

```tel fuel
highlight  src/core/*.scala  every Scala file in one directory
highlight  src/core/**/*.java  every Java file beneath it
##
module core
  source src/core/*.scala
  source src/core/**/*.java
```

Scala and Java sources are compiled. Where a module has both, the Scala compiler is shown
the Java sources and compiles its own, and the Java compiler then compiles the Java against
what was made.

A source may have a *form* which says it is something other than code to compile, written
after the glob or beneath it:

```tabular
column  Form
column  What becomes of the files
row  none        compiled, by the compiler for the file's extension
row  `resource`  copied into what the module makes, at their paths beneath the directory the glob names
row  `wit`       the WIT of a WebAssembly component, for a `wasi-component` [artifact](artifacts.md)
```

```tel
module core
  source src/core/*.scala
  source res/core/** resource
```

## What a module is compiled against

A module has two kinds of dependency, and the difference is whether it is passed on.

An [include] is part of the module. Whatever includes the module is compiled against what
the module includes, too, so a chain of inclusions need only be written link by link.

A [require] is for the module's compiler alone: the library a macro is implemented with, or
a file that macro reads. It is on the module's classpath, and reaches neither what the
module makes nor a module which includes it.

```tel fuel
path build.tel
highlight  include hamlet  passed on to whatever includes `macbeth`
highlight  require datasets  for `macbeth`'s compiler alone
##
tel 1.0

project plays
  module hamlet
    source src/hamlet/*.scala

  module datasets
    source data/**
      form resource

  module macbeth
    source src/macbeth/*.scala
    include hamlet
    require datasets
```

It is always a module which is required. A file a macro reads is a `resource` source of a
module of its own, with nothing to compile, as `datasets` is here.

`fury edit reduce` deletes every dependency a module would have anyway, through another:
see [editing the build file](commands.md#editing-the-build-file).

### A file from beyond the build

A dependency which is not a module of the build may be named by its address, which is the
URL of one file:

```tel fuel
highlight  hash  the SHA-256 of the file
##
module xz
  include https://repo1.maven.org/maven2/org/tukaani/xz/1.10/xz-1.10.jar
    hash 95c63c1a55b22dd6453890a419cc1a640f790bbf7d8ae82db1e30aefefb08888
```

The file is fetched once and kept in your cache, under `fury/fetch`. Its `hash` is the
SHA-256 of the file, as `shasum -a 256` prints it, and a step which needs a file whose hash
is another is not built. `fury check` warns of an address with no hash, and `fury edit hash`
fetches each such file and writes its hash for you.

Fury knows nothing of what a file needs in turn, so each file needed is named. A module
which holds one file may include the modules which hold those it needs, which gives a
library and its dependencies the shape of any other modules:

```tel
project external
  module stax2-api
    include https://repo1.maven.org/maven2/org/codehaus/woodstox/stax2-api/4.2.2/stax2-api-4.2.2.jar
      hash a61c48d553efad78bc01fffc4ac528bebbae64cbaec170b2a5e39cf61eb51abe

  module aalto-xml
    include https://repo1.maven.org/maven2/com/fasterxml/aalto-xml/1.3.3/aalto-xml-1.3.3.jar
      hash 28829eebb36863b058108fa1b9b8b5cfb94c1871346e4a4f73e69e1fe0a5f0f6
    include stax2-api
```

The Scala compiler and its libraries are the exception: a coordinate of `scala-lang.org`
is answered by the compiler Fury runs, so a module which drives the compiler requires it by
name:

```tel
module engine
  source src/engine/*.scala
  require scala-lang.org/scala3-compiler 3.11
```

No other coordinate is resolved yet. A step which names one is reported as not built, with
the reason.

## What Fury reads and does not yet act on

The schema of a build file is wider than what Fury builds today. These are read, and
checked by `fury check`, and nothing more is done with them yet:

```tabular
column  Keyword
column  What it is to mean
row  `generate`                 a module whose sources a tool writes; such a module is reported as not built
row  `integration`              an axis along which a module varies with what it is integrated with, and its cases
row  `presume`, `guarantee`     what a module takes for granted of where it runs, and promises of what it makes
row  `exclude`, `obviate`       taking away, in one universe or case, what was included or required
row  `repository`, `registry`   where coordinates from beyond the build are to be resolved
row  `topology`                 services and the environments they are deployed in
```

A case of an [option](commands.md#choosing-the-cases-of-options) is acted on in part: the
options it gives a compiler, the sources it adds and those it omits are; what it includes,
requires, excludes, obviates, presumes or hosts is not.

## Checking a build file

`fury check` holds the file to its schema, and then to what a schema cannot say. It reports:

- a keyword or a value the schema does not allow, at its place in the file;
- a [universe], an artifact type, a flag or a setting which Fury does not know;
- a name which is used and never declared: a toolchain, a module a command builds, an
  artifact a command selects;
- a module, artifact or universe declared twice;
- toolchains which disagree, with nothing to decide between them;
- a module which needs, in some universe, a module which is not built for that universe.

Each finding is shown with its lines, and has a code, such as `↯/f.35.8.18`, which is the
same whenever the same thing is wrong. A warning leaves the status at 0; an error makes
it 1.

`check` says that a build file means something. It does not fetch a file or compile
anything, so it does not say that the build will succeed.
