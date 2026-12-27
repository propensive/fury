# What is kept

Fury compiles a [step] only when it has to. What each step made is kept in a [cache], and
a step whose like was made before is not compiled again: on a second build, in another
checkout of the project, or after a change which does not reach it.

## Keys and interfaces

What a step made is kept under its [key], which is a digest of everything its compiler was
given:

- the compiler's version and its options;
- the [universe];
- each source and resource, by its path in the project and what is in it;
- each file from beyond the build, and each compiler plugin;
- each step it is compiled against.

No path of the machine is in a key, so a step built in one checkout is found from another.

A step it is compiled against is in the key by its [interface], and not by its bytes. The
interface is the step's signatures and the bodies of its inline definitions, which is all a
compiler can see of it. So a change to *how* a step does what it does gives that step a new
key and the same interface, and nothing compiled against it is compiled again:

```tabular
column  You change, in a module
column  That module
column  Modules compiled against it
row  the body of a method                  compiled again  kept
row  a private member                      compiled again  kept
row  a signature, or an inline definition  compiled again  compiled again
row  a comment                             compiled again  kept
```

Three kinds of step are in a key by every byte they made, since their interface does not
say enough:

- a step which defines a macro, and each step that one is compiled against. A macro runs,
  in the compiler of whoever calls it, code which no interface shows;
- a step whose interface cannot be worked out;
- a step which has Java sources.

Much of a library built on macros is therefore compiled again when something low in it
changes, whatever the change.

A step which is not compiled again is listed as it was compiled before, with how many
things its compiler had to say of it then:

```
  ✓ plays/hamlet: 1 file, as compiled before; its compiler had 2 things to say of it
```

What they were is not kept. `--force`, or `-f`, compiles the step again to see them.

## Where it is

The cache is in your cache directory, under `fury`:

```tabular
column  Directory
column  What it holds
row  `fury/store`    each step as one LIRA file, `step.lira`, in a directory named by its key
row  `fury/classes`  the same steps unpacked, which is what a compiler is given
row  `fury/fetch`    each file from beyond the build
row  `fury/build`    for each project, links to what its steps made, and its artifacts
```

A step's file holds every file the step made and a description of its interface. It is
written in the background, after the step has ended and the steps which need it have
started, so no step waits for it. A step which has its file and is not unpacked is
unpacked when it is first needed, so `fury/classes` may be deleted at any time.

An entry is added whole, or not at all: it is made where nothing reads it, and moved to
its key in one step. A build which fails or is killed leaves nothing behind under a key,
and an entry is never changed once it is there.

## Looking at it, and clearing it

```sh
fury cache
```

```
fury: 122 entries, of 26 MiB, are kept in ~/.cache/fury/store
fury: unpacked, for the compiler, they are 83 MiB in ~/.cache/fury/classes
fury: their files took 7.6s to make, and their steps 117.8s to compile
fury: 23 of them have no atoms, as no discipline could make any
fury: `fury cache clear` deletes them
```

The last figure counts the steps whose interface could not be worked out.

`fury cache clear` deletes every entry. Nothing else ever does: the cache only grows.

## Artifacts

An [artifact] is kept in the same way, under a key made from every byte of every step it
is made of and what it is told. Linking depends on bytes and not on interfaces, so any
change to a step it is made of makes it again. One which is kept is copied to where the
build writes it, and is not linked.
