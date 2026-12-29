# Rust

Fury builds Rust with `rustc`, and does not run Cargo. A [crate] is a [module], compiled by
one run of the compiler, and what Cargo would be told in a `Cargo.toml` is said in the
[build file] instead: which crates a crate depends on, its edition and its features. This
page covers a crate of your own, crates from crates.io, building for several platforms, and
what is not done yet.

## What the machine needs

Two things are found on the machine, and are not fetched:

```tabular
column  What
column  Used for
column  How it is found
row  a Rust toolchain  compiling each crate  one rustup has installed, for the release the build file names; or the `rustc` on the path, where it names none
row  Zig               linking an executable  the `zig` on the path
```

The path is that of the shell the build is asked for in, and rustup's toolchains are
beneath its `RUSTUP_HOME`, or `~/.rustup` where it has none: they are not those of whichever
shell started the daemon.

A [step] which needs one that is not there is not built, and says which:

```
  ✗ plays/prompter: not built
      it needs Rust nightly-2026-11-22, which rustup has not installed
```

Zig links for every [platform] from any machine, so an executable for Linux or Windows is
made on macOS as one for macOS is. The compiler needs the standard library of each
platform it compiles for, which `rustup target add <triple>` adds.

## A crate of your own

A module whose sources are Rust is a crate. Its root is the `main.rs` or `lib.rs` among
its sources which is nearest the project's root: a crate with a `main.rs` makes an
executable, and one with a `lib.rs` a library for other crates.

```tel fuel
path build.tel
highlight  tool rustc rust-lang.org/rust nightly-2026-11-22  the compiler, and the release of it
highlight  source src/prompter/*.rs  Rust, so the module is a crate
highlight  artifact prompter exe/linux/arm64  the executable, for one platform
##
tel 1.0

toolchain rust
  tool rustc rust-lang.org/rust nightly-2026-11-22
    set edition 2024
    set opt-level z
    set lto

project plays
  use rust

  module prompter
    source src/prompter/*.rs
    artifact prompter exe/linux/arm64
    artifact prompter.exe exe/windows/amd64/gnu
```

`fury build plays/prompter` builds the crate once for each platform an [artifact] of it
names, and says where each executable is. `--artifact prompter.exe` makes that one alone.

The release a `tool rustc` line names is a toolchain as rustup names it: `stable`,
`1.91.0`, or a nightly by its date. A crate is named, to the compiler and to the crates
which use it, by its module's name with each `-` a `_`: the module `call-boy` is the crate
`call_boy`.

## Platforms

A crate is compiled for one [platform], so its [universe] is `native` with the platform
after it: `native/linux/arm64`. An executable's type names the same platform,
`exe/linux/arm64`, and that is how a build knows which to build for; `fury build
--universe native/darwin/arm64` builds the crate for one without making anything of it.

What differs by platform is written in a `universe` block, as it is for Scala. A block for
`native/windows` is for every Windows platform:

```tel fuel
highlight  universe native/windows  for Windows alone
##
module prompter
  source src/prompter/*.rs
  include cue-sheet
  universe native/darwin native/linux
    include crates/libc
  universe native/windows
    include crates/windows-sys
  artifact prompter exe/linux/arm64
  artifact prompter.exe exe/windows/amd64/gnu
```

Nothing is shared between platforms: every crate an executable is made of is compiled
again for each. The platforms are those in [Universes](universes.md#platforms), of which
Zig links for these:

```tabular
column  Platform
column  Rust's name for it
row  `darwin/arm64`, `darwin/amd64`          `aarch64-apple-darwin`, `x86_64-apple-darwin`
row  `linux/arm64`, `linux/amd64`            `aarch64-unknown-linux-gnu`, `x86_64-unknown-linux-gnu`
row  `linux/riscv64`                         `riscv64-unknown-linux-gnu`
row  `linux/arm64/musl`, `linux/amd64/musl`  `aarch64-unknown-linux-musl`, `x86_64-unknown-linux-musl`
row  `windows/amd64/gnu`                     `x86_64-pc-windows-gnu`
```

## Crates from crates.io

A crate from beyond the build is the archive crates.io has of it. A module includes the
archive by its address, with the hash of what is there, as a jar is included; the module is
then that crate, compiled from the archive. It includes the crates its `Cargo.toml` says it
depends on, each a module of the same kind:

```tel fuel
path build.tel
highlight  include https://static.crates.io/crates/cue-sheet/cue-sheet-1.0.0.crate  the crate's archive
highlight  include call-sheet  a crate it depends on
highlight  set feature std  a feature it is built with
##
tel 1.0

toolchain rust
  tool rustc
    set edition 2024

project crates
  use rust

  module cue-sheet
    include https://static.crates.io/crates/cue-sheet/cue-sheet-1.0.0.crate
      hash 9330f8b2ff13f34540b44e946ef35111825727b38d33286ef986142615121801
    include call-sheet
    tool rustc
      set edition 2021
      set feature std

  module call-sheet
    include https://static.crates.io/crates/call-sheet/call-sheet-0.3.1.crate
      hash 0c9ea0ac24bc397ab3c98583a3c9ba74fa56b09a4449bbe172b9b1ddb016027a
```

`fury edit hash` writes the hash of each archive which has none. An archive is fetched once
and unpacked beside where it is kept; its root is its `src/lib.rs`, unless `set root` names
another file.

There is no resolution: the build file names each crate, at one release, and says what each
depends on. A `Cargo.lock` lists the same crates, and `cargo tree` and `cargo build -v` show
the features and options each is built with.

### What a `Cargo.toml` says, as settings

```tabular
column  In `Cargo.toml`
column  In the build file
row  `edition = "2021"`                       `set edition 2021`
row  a feature which is on                    `set feature <name>`, once for each
row  a dependency                             `include <module>`
row  a dependency for one platform            `include <module>` in a `universe` block
row  a dependency under another name, as `common = { package = "crypto-common" }`  `set alias common` on the crate which is renamed
row  two releases of one crate                a module for each, with `set crate-name` giving both the crate's name
row  `opt-level`, `panic`, `codegen-units`, `strip` of a profile  the setting of that name
row  `lto = true`                             `set lto`
```

An alias is said by the crate which has it, and not by the one which uses it, so a crate
is known by each of its names to everything which includes it.

### Build scripts

A crate's build script is not run. Most do one of two things, each of which is written as
a setting of the crate instead:

```tabular
column  What a build script prints
column  In the build file
row  `cargo:rustc-cfg=has_total_cmp`    `set cfg has_total_cmp`
row  `cargo:rustc-link-search=<path>`   `set link-search <path>`, relative to the crate
```

A `link-search` is passed to every crate which includes the one that sets it, so an
executable is linked with what is there. Where a crate links a library which is in such a
directory and Zig is to find it, `set link static=<name>` on the crate which declares the
library has it linked from the archive. A crate whose build script compiles C, or writes
Rust, is not built by Fury yet.

## What is kept

A crate is kept by every byte it is made from: its sources, its settings, its compiler, and
the crates it is compiled against. There is no [interface] for a crate as there is for
Scala, since what Rust makes of a crate holds whatever it took from another; so a change
to a crate compiles everything which uses it again. A crate which has not changed is not
compiled, on any later build or in any other project which names the same archive with the
same settings. [What is kept](cache.md) has the rest.

## What is not done yet

- The compiler and Zig are the machine's, and are not fetched and held to a hash as a jar is.
- The standard library is the one rustup has, and is not compiled with the crate
  (`-Zbuild-std`); an executable built for size is larger than Cargo makes it with that.
- Procedural macros, build scripts, tests, workspaces and `cdylib` crates.
- A crate is always compiled on this machine, and never on another of a [swarm].
- What `rustc` says is shown as it says it, and not as Fury shows a Scala diagnostic.

## Settings of `rustc`

```tabular
column  Setting or flag
column  What it is
row  `edition`        the edition of the crate
row  `opt-level`      how it is optimized: `0` to `3`, `s` or `z`
row  `lto`            a flag: the executable is optimized as a whole when it is linked
row  `panic`          `unwind` or `abort`
row  `codegen-units`  how many units the crate is compiled as
row  `strip`          what is taken out of an executable: `none`, `debuginfo` or `symbols`
row  `crate-name`     the crate's name, where it is not its module's
row  `alias`          another name the crate is known by; may be set more than once
row  `root`           the file the crate is compiled from, relative to the crate
row  `feature`        a feature which is on; may be set more than once
row  `cfg`            a configuration name which is set; may be set more than once
row  `link`           a library to link, as `rustc -l` takes it; may be set more than once
row  `link-search`    a directory of libraries, relative to the crate; may be set more than once
row  `codegen`        any other `-C` option, as `force-unwind-tables=no`; may be set more than once
row  `unstable`       a `-Z` option of a nightly compiler, as `location-detail=none`; may be set more than once
```
