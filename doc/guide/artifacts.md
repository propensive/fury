# Artifacts

An [artifact] is a file made from a [module] once it is built: a script, an executable, a
jar. A module declares one with an `artifact` line, which gives the path it is written to
and its type:

```tel fuel
path build.tel
highlight  app.js  where it is written, beneath the step's `artifacts` directory
highlight  js-app  what it is
highlight  set main-class plays.Main  a setting of the type
##
tel 1.0

project plays
  module app
    source src/app/*.scala
    universe sjsir
    artifact app.js js-app
      set main-class plays.Main
```

`fury build plays/app` builds the module and then makes each of its artifacts which is made
from the universe the build is for, saying where each is:

```
  ✓ plays/app app.js: 412 KiB in 1.8s, at ~/.cache/fury/build/6663590d…/plays/app/sjsir/artifacts/app.js
```

A path is relative, and may have directories. It is how an artifact is named, so a module
has one artifact at each path.

## The types

```tabular
column  Type
column  Made from
column  What it is
row  `jvm-app`          `jvm`    a jar which runs, of the module and all it runs with
row  `xek`              `jvm`    an executable for every platform, in one file
row  `xek/<platform>`   `jvm`    an executable for one platform
row  `android-app`      `jvm`    an Android package, dexed and signed
row  `js-app`           `sjsir`  one script of JavaScript
row  `wasi-component`   `sjsir`  a WebAssembly component of a WIT world
row  `wasi-oci`         `sjsir`  a component, as an OCI artifact
row  `exe/<platform>`   `nir`, or `native` for a crate  a native executable for one platform
row  `lira`             every universe the module names  a LIRA file of all the module made
```

`fury check` reports a type Fury does not know, and a platform a type cannot take.

Here is one module with each of the common kinds:

```tel fuel
alternative A jar
  code
      module app
        source src/app/*.scala
        artifact app.jar jvm-app
          set main-class plays.Main
alternative A script
  code
      module app
        source src/app/*.scala
        universe sjsir
        artifact app.js js-app
          set main-class plays.Main
        artifact app.min.js js-app
          set main-class plays.Main
          set optimizer closure
alternative A native executable
  code
      module app
        source src/app/*.scala
        universe nir
        artifact macos/app exe/darwin/arm64
          set main-class plays.Main
        artifact linux/app exe/linux/amd64
          set main-class plays.Main
alternative A LIRA file
  code
      module core
        source src/core/*.scala
        universe jvm sjsir nir
        artifact core.lira lira
##
```

## Settings

`main-class` names the object whose `main` runs. A script may leave it out, when nothing
runs as the script is loaded; an executable needs one; and for an Android package it is the
activity which is launched. The other settings belong to a type.

### `js-app` and `wasi-component`

`optimizer` is `fast` where nothing is said, which is the linker's own optimizer. `none` is
without it. `closure`, for a script, is with it and then through Google's Closure compiler.
No source map is written.

A `wasi-component` also has `world`, which names the world of the WIT the module has as a
source of the form `wit`:

```tel
module component
  source src/component/*.scala
  source wit/** wit
  universe sjsir
  artifact main.wasm wasi-component
    set world greeter
```

Making a component needs `wasm-tools` and the scala-wasm fork of `wit-bindgen` on the path.

### `wasi-oci`

It has no settings. Its module names the module whose component it packages with
`assemble`, and that component is made first:

```tel
module image
  assemble component
    path main.wasm
  universe sjsir
  artifact image.tar wasi-oci
```

### `exe/<platform>`

An executable is linked through LLVM, so `clang` is needed, and it can be made only for the
[platform] of the machine which links it. One for another platform is reported as not made:

```
  ✗ plays/app linux/app: not made, in 0.0s
      this machine links for darwin/arm64 alone, and nothing here links across platforms
```

Resources on the classpath are embedded in the executable. It is linked with each library
which the module, or a module it includes, names as an [interface of the
machine](universes.md#hosts-and-interfaces), and a library the machine does not have is the
reason given when the executable is not made.

An executable for a platform is made from the universe for that platform, so
`exe/linux/arm64` is made from `nir/linux/arm64`, and `fury build` plans a build for each
platform its artifacts are for.

### `xek` and `xek/<platform>`

These are the module's jar behind [xek](https://github.com/propensive/xek)'s client, which
starts the program as a daemon on a JVM and reaches it in milliseconds from then on. The
program must be one written to run that way.

Unlike `exe`, each is made on any machine, since the client is fetched and not linked. With
a platform it is for `linux/amd64`, `linux/arm64`, `darwin/amd64`, `darwin/arm64` or
`windows/amd64`; with none it is one script which every platform's shell runs.

```tabular
column  Setting
column  Default
column  What it says
row  `java-min`  21   the earliest Java the program runs on
row  `java`      25   the Java which is fetched where the machine has none
row  `runtime`   JRE  `jdk` fetches a full JDK
row  `app-id`         the application an upgrade must be for
row  `build-id`       the number upgrades are ordered by
```

```tel
module tool
  source src/tool/*.scala
  artifact plays xek
    set main-class plays.run
  artifact windows/plays.exe xek/windows/amd64
    set main-class plays.run
    set java-min 21
```

### `android-app`

`package`, `label`, `min-api` (26), `target-api` (36), `version-code` (1), `version-name`
(1.0) and each `permission` are what an Android manifest would say. The module is compiled
against Android where Android is its host:

```tel
module mobile
  source src/mobile/*.scala
  host android.com/platform 34
  artifact plays.apk android-app
    set main-class plays.MainActivity
    set package org.example.plays
    set label Plays
```

The classes are those of that release in the Android SDK which `ANDROID_HOME` names. The
package is signed with a debug key, which Fury makes once and keeps.

### `lira`

It has no settings. The module is built for every universe it names, or for the one the
build is for where it names none, and the file has a section for each: every file the
module made there, each stored once however many sections have it, with a description of
the module's [interface].

LIRA holds that a module has one interface whatever it is built for. So the file is not
made where the sections' interfaces differ, or where none can be worked out for a section,
and what differs is said:

```
  ✗ plays/core core.lira: not made, in 39ms
      the LIRA operation failed because the sections differ in API: sjsir differs at plays.Stage.enter()
```

A resource is part of the interface, and must be the same in every section, except the
registries under `META-INF/services` and `META-INF/givens`. Only the module is in the file,
and nothing it includes.

## Choosing which to make

`fury build <module>` makes every artifact of the module which is made from the universe
the build is for. `--artifact <path>` makes only the one it names, and may be given more
than once:

```sh
fury build plays/app --artifact app.min.js
```

An artifact is made from one universe, which the table above gives, and a build makes
those of the universe it is for. So a script is made by a build for `sjsir`: either
`--universe sjsir` says so, or the module names that universe alone and is built for it
without being told. An artifact for a platform, as `exe/linux/arm64` is, has the build for
that platform planned for it. An artifact which cannot be made is reported with its
reason, and the status is 5.

An artifact is kept in the [cache] as a step is, so one whose inputs have not changed is
copied into place and not linked again.
