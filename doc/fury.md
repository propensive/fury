# Fury: the build tool, grown incrementally

Fury is the build tool that consumes and produces `.lira` files, designed in
[`builds.md`][builds] and audited there against the format. This document is its
**design record and roadmap**: the shape of the tool, the decisions taken (§13, kept so
they are never relitigated), and the ordered ladder of increments by which `fury` grows
from a tiny CLI into the tool `builds.md` describes, with the design item each increment
depends on and the assumption each tests.

Fury is deliberately **language-agnostic**. Everything that knows what a `.scala` file is
lives in [Fever][fever], the Scala compiler service, which Fury reaches only through the
tool contract of builds.md §14.3. Both are Pyrocosm-family tools — `pyrocosm.Tool.standard`
for the command line, an Ethereal daemon, the Configurator cascade for configuration, the
`Tool.Web` hook for a browser front-end — each in its own repository (`propensive/fury`,
`propensive/fever`), laid out and released as fume, flare and flame are, and building against
the libraries the lira repository publishes.
The three are **separate binaries sharing library code**: `lira` reads, verifies and serves
LIRA files ([`tool.md`][tool]); `fury` builds them; `fever` compiles Scala for `fury` and
for editors. This settles the relationship [`gaps.md`][gaps] §4 left open.

The first bootstrap target is the lira repository's own `lira` module: one module, `jvm`
universe, Soundness bundle dependencies. It is a stepping stone to Soundness's roadmap
item *tool-4* — `fury build` builds Soundness from a clean checkout, attestation-equal to
the Mill build — which is the milestone's criterion, not its first step.

## 1. Shape

Fury is designed to be fast and parallel. A core **engine** plans a build and executes it by
delegating every step to a **tool**, never doing a tool's work itself. It runs as a
**daemon**, one per user, resident in the background: builds never interact with one
another, but the daemon knows the load on the machine and schedules across every build it
is running. Work can be dispatched to another instance of Fury on another machine — because
that machine has an architecture the build needs, or to share the load — and the machines
that have accepted each other form a **swarm**, between which project sources are kept in
sync in the background so that a dispatched build does not pay the latency of transferring
them. A **web interface** lists builds, one entry per run, in the manner of a CI system.

Four facts make the rest of this document short:

- **The DAG is static.** A build file plus one invocation determines a DAG of steps
  before anything runs; no step's specification may change, or become conditional, as a
  consequence of an earlier step's outputs. The whole graph, and every step's identity,
  is therefore known at planning time — which is what makes *where* to run each step a
  planning decision (§3) rather than a runtime one.
- **A step is one edge invocation at one cell** — one tool edge (builds.md §14.2) run at
  one (module, universe, integration case, option case) — identified by its `inputs/1`
  digest (builds.md §3.1), computable before running. Two steps with the same identity
  are the same step, on any machine. Steps are the unit of memoization, of dispatch and of
  reporting.
- **Steps exchange only hashes.** Inputs and outputs are trees in the content-addressed
  store (builds.md §14.5); a worker that lacks a blob fetches it by hash. Nothing else
  crosses a process boundary.
- **The tool contract is BinTEL.** The invocation a tool receives and the outcome it returns
  are canonical BinTEL documents, so the same payload crosses a method call, a UNIX socket
  and the swarm channel; in-process versus out-of-process is a deployment choice per tool,
  not a contract difference.

## 2. Components

Fury's code is one package, `fury`, with these parts; the placement rule is that a part
which knows what a step, a store object, a peer or a run is belongs here, and a part which
knows a language belongs in a tool.

| Part | Responsibility |
| --- | --- |
| `cli` | `Tool.standard` dispatch: `init`, `build`, `check`, `resolve`, `lock`, `extract`, `workspace`, `watch`, `hub …`, `log`; completions |
| `model` | typed decoding of `build.tel`, the local settings of `config.tel` (§11), `build.lock`, `registry.tel`; the milestone's refuse/ignore lint (§9); the precedence layering (§11) |
| `plan` | invocation → static DAG of steps; hyperpath resolution and the covering-edge rule (builds.md §14.6); step identities; placement (§3) |
| `engine` | executes a DAG: memo lookup, workspace materialization and teardown, dispatch to workers, the shared scheduler, the run log (§5) |
| `tools` | the registry (§7) and the `lira.tool` host: verification, loadability, classloading of tool releases (§6) |
| `worker` | the worker abstraction: accepts a BinTEL invocation, returns a BinTEL outcome; implementations are the in-process plugin, a local tool daemon over a UNIX socket, and a swarm member |
| `swarm` | membership, keys, the Fury protocol, capability advertisement, source sync (§8) |
| `web` | the `Tool.Web` front-end: the run list, per-run DAG, swarm status (§10) |
| `launcher` | the `@main`, wrapped by burdock's `externalize`; Fury's own Ethereal daemon |

Shared with `lira`: the store, the derivative and memo tiers, hashing domains and manifest
types, as the published `lira` library; and the `lira.tool` contract as the published
`lira-tool` module (§6).

Reused from Soundness and Pyrocosm rather than written: `acyclicity` for the DAG,
`parasite` for structured concurrency, `surveillance` for file watching, `coaxial`,
`telekinesis` and `perihelion` for sockets, HTTP and WebSockets, `enigmatic` for ML-DSA
keys, `pyrocosm-cli` and `pyrocosm-web` for the command line and the front-end. No tool
in the family has a DAG scheduler, a peer protocol or a sync protocol; those are new.

## 3. Steps, workers and placement

The **worker** is the load-bearing interface. Everything the engine does with a step —
memoize it, run it here, send it to Fever, send it to another machine — is one operation:
hand a BinTEL invocation (step identity, edge and tool identity, input and context tree
hashes, output-affecting settings, presumptions, cell coordinates) to a worker, and receive
a BinTEL outcome (output tree hashes, used-sets, diagnostics, resource statistics) as a
stream of events. A worker that lacks an input blob fetches it by hash from the dispatcher;
the dispatcher fetches outputs it lacks afterwards. Memo hits on a worker are as good as
local hits.

**Placement** — where each step runs — is a first-class, iteratively improvable decision.
Because the DAG is static, the graph, its input sizes, the memo state, each worker's
have-set and each worker's advertised load are all known before anything runs, so the
planner can choose by cost: the transfer of inputs and outputs (blobs a worker already
holds cost nothing); **chaining** dependent steps on one worker so intermediate trees never
move; and **critical-path** steps run locally so that no transfer latency sits on the
longest path. The first implementation is greedy — local unless incapable or overloaded —
behind an interface that exposes the graph, the have-sets and the loads, so that better
policies replace it without touching the engine. Every completed step records how it
behaved under load, and the policy's objective is always the **minimum finish time** of
the build.

## 4. Spaces and memoization

builds.md §14.5's three spaces apply unchanged: the project root is authored content only
and read-only to tools; the store holds every output, intermediates included, as trees;
the workspace is a per-step ephemeral view, retained and named on failure. A step's
outputs cache under its identity in the store's memo tier, so an unchanged step is a hit
with no tool run — the only incrementality there is. **Compiles are cold**: tools hold no
private incremental state between steps, so the warm-equals-cold law is trivially met and
the `lira.tool` contract needs no retained-state hook. This is revisited only if compile
times demand it.

**All build products and by-products live in the centralised store** — outputs, memo
entries, run logs — and a local setting may redirect the store into the project directory
for a project that wants its outputs beside its sources. That setting is a machine fact
(§11), never `build.tel`.

## 5. The engine

1. **Plan**: a static `Dag[Step]`; steps depend on the steps producing their input and
   context trees and on tool-provider steps; dependency cells resolved from the store or
   the index are leaves. Codegen edges (§12) are ordinary steps whose output is a source
   form.
2. **Memo pass**: each step is annotated hit or miss by identity; hits are pruned with
   their outputs immediately available.
3. **One shared scheduler** across every build the daemon is running: identical steps in
   concurrent builds are deduplicated by identity, so "builds never interact" means no
   shared mutable state, not no shared results. Admission is governed by a
   **cost-weighted budget**: the daemon reads OS metrics (load average, memory, cores),
   each swarm member advertises its load, and the run log's per-step statistics feed a
   heuristic — developed iteratively, greedy at first — for when and where to start each
   step. Priority follows the longest remaining path. As built so far, the deduplication
   stands without the scheduler: a build claims a step's key before compiling it, and one
   which finds the key claimed waits for the claimant and is given what it made and what
   its compiler said (`Underway`). A failure is remembered by its key for as long as the
   daemon runs, since the cache keeps nothing of a step which did not compile. Linking is
   serialized by key. A step compiled for another machine is not yet deduplicated.
4. **Workers** (§3) run admitted steps; the engine materializes workspaces for local
   workers and sends only hashes to remote ones.
5. **Events**: every state change — planned, memo hit, admitted, dispatched to, started,
   diagnostic, done, failed, cancelled — is appended to the run's log; completion events
   carry the step's resource statistics (wall and CPU time, peak memory, load and
   concurrency at start, worker, bytes transferred). The CLI renderer, the web interface
   and the swarm status all read this log. A run's events are also the daemon's: `fury log`
   shows **the instance's event log**, every notable action the daemon takes — a listener
   opening, a peer connecting, each message sent and received, and, once there are builds,
   their events — and a run's own log is the part of it that belongs to that run. The
   instance's log is the daemon's newest thousand events, held in memory, each logged at a
   level, of which `fury log` shows `info` and above unless asked for more; a run's is kept
   in the store (§10).
6. **Failure**: a failed step skips its dependants; independent steps continue, so one
   build reports every failure it can. Fail-fast is an occasion-class flag. There are **no
   step timeouts** — a run is cancelled explicitly or not at all, and the interface shows
   elapsed time. As built, a build is cancelled by Ctrl+C (as a signal, or as the key a
   terminal in raw mode sends), by leaving its board, or by `fury cancel`, which stops
   every build the daemon runs (`Halting`). A cancelled build starts nothing further and
   leaves each step it is waiting on; a step's compiler is stopped when every build which
   wanted it has left (`Underway` counts them), so a cancelled leader does not take a
   follower's compilation with it. A stopped step keeps nothing, lands nothing and is not
   remembered as a failure. The build waits two seconds for its compilers and then ends
   with status 130 whether or not they have: `javac` cannot be stopped, a link is
   finished, a remote step is not yet cancelled over the protocol, and Anthology's driver
   in Soundness 0.85.0 does not record the compiler's `cancel()`, so a Scala compiler
   runs to its end there and its output is discarded. `fury build --background` runs a
   build in the daemon with no terminal, and is stopped the same way.
7. **`fury watch`** re-runs the command on source change: the daemon recomputes the DAG,
   cancels running steps whose identity changed, keeps the rest, and starts a new run.
   Cancellation reaches remote workers through the protocol. Watching starts only with an
   explicit `watch` invocation in a project root; a build alone never starts one. As
   built so far, watching belongs to a command with `watch` lines, and to `fury editor`
   (§12): the build is carried out again, from the build file as it then is, whenever a
   watched file changes, until Ctrl+C (`Rebuilding`). A build which is under way is
   finished first; a changed file cancels nothing yet, though the user may (item 6). Two
   builds which are kept up at once and compile one step differently say so, since each
   then compiles it for itself.

## 6. Tools and plugins

Tools reach Fury by one path, whether built in, LIRA-distributed, or Fever itself:

1. **Declaration** — `tool <name> [<module> [<selector>]]` in a toolchain; a distributed
   tool is resolved through the index like a dependency and pinned in `build.lock`.
2. **Verification** — install-grade on ingest, like any release. **Loadability is
   deployability** (builds.md §11): the tool's `requires lira.tool` snapshot must lie in the
   lineage of the contract Fury provides, or be spanned by the tool's used-set over it;
   decided from manifests before any code is loaded, and reported with both snapshots
   named when it fails. No further trust act is required: signature, lock and loadability
   suffice, under the directory trust `lira trust` already established.
3. **Planning without loading** — the descriptor is `tool.tel` in the release's tree, so
   edges, roles, forms and setting classifications are read manifest-side; the DAG and
   every step identity exist before any plugin runs.
4. **Loading** — the `lira-tool` jar is loaded in a **classloader per tool release** whose
   parent exposes only the JDK and the `lira.tool` contract classes. Because the contract
   is BinTEL, the invocation crosses the loader boundary as bytes: a plugin's Scala,
   Soundness and anthology versions are independent of Fury's.
5. **Invocation** — through the worker abstraction; a plugin available on a swarm member is
   a capability that member advertises by tool release identity.
6. **Identity** — the tool's coordinate and implementation identity enter every step's
   `inputs/1` digest and the cell's section-scoped Tool record; a development-release tool
   makes consuming releases unpublishable (the toolchain analogue of ↯/a.1.18, builds.md §11).
7. **Bootstrap** — a tool built in the same build adds tool-provider steps to the DAG; the
   self-hosting case resolves by stage0 from the prebuilt release (builds.md §11).

No universe is privileged. A module names the universes it is built for, `jvm` among them
where it is one; its body is what is so in all of them, and each `universe` block what is so
in that one alone. A block may name several (`universe sjsir nir`), and is then what would be
written for each; a universe is named by one block of a module. A module which names none is built for whichever universe a build is
for, which is `jvm` unless `fury build --universe` names another, so that a build file
whose author does not care about backends need not mention them.

Toolchains are a flat set, each with a name of its own, so that they may be declared in
any order and, in time, in more than one file. A toolchain may `extend` others, and is then
a delta over them: it has what they have, and what it says itself stands over what they
say. A project or a module names the toolchains it is built with by `use`, one or several,
which is to use a toolchain which extends them all and says nothing itself; a module's
`use` replaces its project's. Nothing is decided by the order toolchains are named in:
where two say different things of one flag, setting or constituent, and neither extends
the other, the toolchain which extends them both, or the module which uses them, must say
which it is to be, and the lint refuses the build file until it does.

The contract itself is the `lira-tool` module of the lira repository, built on anthology's
`Edge`, `Toolchain`, `Universe` and `Component` types rather than duplicating them —
accepting, for now, a dependency on a Scala-oriented library; anthology may later gain
polyglot flexibility, and where its types fall short of `tool.schema.tel` it is extended,
filed as Soundness issues. **Fever takes exactly this path**: it is a `lira-tool` release
per Scala version, and the registry maps the built-in name `scalac` to the Fever
coordinate family, so the plugin mechanism is built the first time Fury compiles anything.

Of the three trust tiers of builds.md §11, **raw local binaries are deferred**: the first
milestones know built-in and LIRA-distributed tools only. Sandboxing is likewise deferred;
the WIT twin of builds.md §14.3 needs no contract change because the payload is already
BinTEL.

## 7. The registry

The machine-readable registry universes.md §6 proposed as `universes.tel` is
**`registry.tel`** — the name reflects that universes are one of its sections — under a
`registry.schema.tel`, with [`catalog.md`][catalog] as its prose precursor. One document
holds: **forms** (source forms with their extensions; universes with their carriers and
disciplines; deliverables with their closed format and host contract; parameterized
families with the parameter's domain); **parameters** (`triple`, `platform`, and the
mapping between them for builds.md §15.2's backward flow); **kinds** (presumption kind →
discipline, many-to-one); **tools** (built-in tools, each descriptor a sibling
`<name>.tool.tel` under `tool.schema.tel`, referenced by name — `scalac.tool.tel` exists —
and distributed tool families with their selector-to-release rule); **hosts** (contract
families with default stewards and tag schemes); and **schemas** (the TEL schemas the tool
ships, with coordinates). Edge kinds are not stored: compiler, egress, join and packaging
derive from the node kinds at an edge's ends (builds.md §14.2).

Fury reads it from resources and decodes its whole tool registry from it; `lira` reads the
same file for its extension and kind tables. It is publishable as a `tels/2` module plus a
data release, the shipped copy being stage0. **Extension is by published registry layers
only**: a build names one by coordinate (`registry acme.dev/forms 1`), it is locked like a
dependency and merged additively, redefinition being a lint on ↯/a.1.7's precedent. No
registry entry may appear directly in `build.tel`.

The milestone below hardcodes the registry's content from `catalog.md`; `registry.tel`
replaces that as a later step.

## 8. The swarm and source sync

- **Identity and membership.** Each daemon has a dedicated **ML-DSA swarm keypair**
  (`enigmatic`), generated on first use, separate from any publishing key; a member is
  identified by its fingerprint. `fury hub connect <host>[:port]` presents the
  initiator's public key; the receiving daemon matches a pending `fury hub invite` token
  or its user runs `fury hub accept <fingerprint>`; thereafter both sides reconnect by
  key. Membership is **per user** and lives in Fury's own configuration (§11); nothing
  about a swarm appears in project files. Discovery is by explicit host, with a fixed
  default port, and on the local network by mDNS while an invitation is open (below).
- **Topology.** A **star around the initiator**, for now: the machine that ran `connect` is
  the hub and members talk only to it. Members are identified by fingerprint, never by
  hub-assigned ids, and dispatch messages are hub-agnostic, so a later move to a clique —
  gossiped membership, any-to-any dispatch — is additive. **The hub is also a worker**;
  the placement policy decides how much runs there, critical-path steps preferring it.
- **Capacity.** Each member advertises, on connect and on a heartbeat, its host triple, OS
  and cores, its current load, the universes and tool releases it can serve, its free store
  space, and a **concurrency budget** it is willing to offer — possibly zero while its user
  is busy. Placement matches steps to capabilities and budgets.
- **Protocol.** **One Fury protocol** for everything on the wire — advertisement, dispatch,
  events, cancellation, and blob transfer — over **TLS with self-signed certificates bound
  to the swarm key** (each certificate verified against the accepted fingerprint; no CA),
  with BinTEL bodies in a length-prefixed framing and TEL schemas for the messages. It does
  not reuse tool.md §7's store network API on the wire, though that API's hash-keyed,
  want/have model of blob exchange is the conceptual reference. Local channels — a tool
  daemon such as Fever, an LSP query — use UNIX domain sockets with the same framing.
- **Dispatch.** A step message carries what §3 lists; the worker fetches missing blobs from
  the dispatcher, runs the step in a local workspace, ingests outputs, and streams events
  back; the dispatcher then fetches what it lacks. A member that disappears mid-step has
  its steps rescheduled; a worker whose dispatcher disappears **finishes the step and keeps
  its outputs** as memo entries for collection on reconnect.
- **Source sync.** The daemon watches a project root (`surveillance`) once `fury watch` has
  been invoked there — the same watcher that drives re-runs (§5) — and on change, after a
  debounce, rehashes the affected files into the project's content-addressed tree and
  pushes new blobs to **capable members only**: those whose advertised capabilities can
  serve at least one of the project's steps. Sync is a prefetch, never a correctness
  requirement: a step whose tree is missing on a worker still fetches on demand.

**The interim transport.** The first rung of this section was built ahead of the ladder, so
that the link between machines could be seen working before there was anything to dispatch
over it, and it stands on what Pyrocosm already had (`pyrocosm-remote`, which fume's `--on`
uses) rather than on the identity above. As built:

- A machine has one self-signed EC certificate, shared by every Pyrocosm tool on it. The
  caller pins it by the SHA-256 fingerprint its `machine` block declares, and proves itself
  with a token. It is not mutual TLS, and there is no ML-DSA key.
- Machines join by invitation, in Pyrocosm so that fume shares it. `fury hub invite` prints
  one word holding the machine's addresses, port, fingerprint, and a token which admits one
  machine once before it expires (an hour by default); `fury hub join` presents it, and the
  listener exchanges it, in a `granted` step of Pyrocosm's handshake, for a token of the
  joiner's own, revocable with `fury hub revoke`. Joining is one-way: the joiner can reach
  the inviter. This is the `invite` of the identity paragraph above, without its keypair.
- Machines are declared in `config.tel` (§11) or the shared
  `~/.config/pyrocosm/machines.tel`, where `join` writes them; a machine listens when its
  configuration says `listen`, or from `fury hub listen` or `invite`, on port 8092 unless
  `listen-port` says otherwise.
- A machine may have several addresses (`host`, repeated). A connection is made to the
  nearest which answers — private addresses and `.local` names, then other names, then public
  addresses — each tried 250ms after the one before (RFC 8305), so that a laptop away from
  home loses a quarter-second to its home address, and one at home uses it. An invitation
  lists the inviter's IPv4 and IPv6 unique-local addresses and its hostname.
- While an invitation is open, the inviter advertises itself on the local network by DNS-SD
  over mDNS (`_fury._tcp`, Soundness's syndesis), with its certificate fingerprint in the TXT
  record. `join` looks for it for a few seconds, matching the fingerprint against the
  invitation's, and tries the `.local` name and addresses it finds ahead of those the
  invitation lists. Nothing changes if it is not found: discovery supplements the invitation
  and never fails a join. The advertisement ends when the invitation is used, expires, or the
  listener stops. One mDNS responder per daemon, opened only when it invites or joins.
- A connection is kept only where it is asked for — `fury hub connect <machine>`, `join`,
  or a `connect` line of the configuration — and otherwise an exchange is one short
  connection. A kept connection carries a `beat` from each end every second; an end which
  hears nothing for three seconds takes it for lost, and the end which made it makes it
  again, after a pause which doubles with each failure in a row, to half a minute at most.
  This is the heartbeat of the capacity paragraph above. There is no membership and no hub.
- The framing is Pyrocosm's `Channel`: a four-byte length, a tag byte, and a payload, which
  is Fury's own.
- The protocol has one schema, `wire.schema.tel` in the Fury repository, in which the
  messages are the cases of a single coproduct; each is sent as a framed BinTEL document
  under it. Pyrocosm's handshake, which compares a schema fingerprint and refuses any
  difference, is given a fixed one, and does not decide what two instances can say.
- That is decided by acceptance (BinTEL §8.4), as the protocol paragraph above intends:
  each end begins a connection by sending its acceptance, and writes every message to the
  one it was sent. A message the other end does not accept is not sent; two ends which can
  agree nothing say so and hang up.
- An acceptance names one form, the protocol as that build knows it. With a coproduct at
  the schema's root, any change to the messages — a new case, or a new optional field of
  one — changes the base, so a build which changes them must go on accepting the earlier
  form as a further alternative to talk to builds which have not. Retracting cases by layer
  (soundness#2164) narrows what an end accepts; it does not let a base be widened.
- The messages are `ping`, carrying a note, the `pong` that answers it (`fury hub ping`),
  `beat`, and `advert`. An `advert` is the first of the capacity paragraph's advertisement:
  each end of a kept connection says once what it is — hostname, operating system,
  architecture and cores — and every `beat` carries its load. Universes, tool releases, store
  space and a concurrency budget are not advertised yet.

The identity model above remains the target, for Fury and for fume together; the messages
and the journal carry over to it unchanged.

## 9. What the first milestone assumes

The scope that reaches the milestone without design work beyond what the steps below
name:

- one universe, `jvm`; the `scalac` and `javac` edges only; `scalac` through Fever, loaded
  in-process by the plugin path of §6;
- no `integration` or `option` axes (so no `scala` compiler-line axis, builds.md §7.3, and
  no `tasty/1` semantic-atomization dependency);
- `presume`/`guarantee` and the `topology` block are parsed and ignored with a warning
  (the presumption disciplines of builds.md §12 have no specifications yet — `gaps.md` §2);
- the registry is hardcoded from [`catalog.md`][catalog]; `registry.tel` comes later;
- the memoization key lives store-side (builds.md §14.5's "outputs cache under that key"),
  not yet in the manifest as `inputs/1`;
- one machine: the swarm, sync and web tracks begin after the spine (§13).

A consequence worth stating: `build.tel`'s worked `module core` does **not** build in this
scope. It exercises presumptions and the `scala` axis deliberately, as a specimen; the
milestone's build file is the `lira` module's own.

What v1 **refuses** (an error, because it would affect identity or cannot be implemented):
any universe other than `jvm`; any axis, and any `set` selecting a case; `assemble` and
`artifact`; tools other than `scalac`/`javac`, tools with a `module` or `edge` blocks;
toolchains which extend others; unknown `set` keys or `flag`s (a setting that cannot be classified cannot be
hashed — the hashability law, builds.md §3.1); an `include` no source satisfies; `run`,
`watch` and `generate` in an invoked command or module; an `extract` destination matched
by a source glob (builds.md §14.5's feedback-loop lint); a registry layer. What it
**ignores** with a warning: `presume`, `guarantee`, `topology`, `host`, `require`,
`repository`, `arg`, side-effect settings.

## 10. The web interface

Served by Fury's daemon through `Tool.Web` when configuration says `serve`, built on
`pyrocosm-web`, with the pyrocosm model so the terminal renderer can show the same board.
**Runs are the primary record, ordered by start time**: every run knows the tree hash of
its inputs, its command and selections, its start and end, per-step outcomes and where
each step ran. The list groups runs by tree hash by default — one entry per source tree
state, in the manner of CI per commit — and grouping is configurable, disambiguating by
project name or root path where needed; no fixed project identity is baked into the key.
`--force` starts an ordinary run that bypasses memo hits for the selected modules. Runs
are BinTEL event logs stored as objects in a `build/` tier of the store, LRU-evictable
under the store budget and never pinned; `fury log <run>` reads the same objects, where a
bare `fury log` shows the instance's own (§5). Pages: the run
list, a run's DAG with step states, diagnostics and retained workspace paths, and the
swarm's members, budgets, loads and in-flight steps, live over WebSocket.

**Agents ask the same daemon over MCP.** The daemon is a Model Context Protocol server
(`McpServer`, on synesthesia), served at `/mcp` by a service of its own, `mcp`, which runs
whenever the daemon does and takes a free port unless `mcp-port` names one; the web
front-end answers at the same path where it is running. An agent does not go to that port:
Pyrocosm's hub finds each tool's `mcp` service by its advert and answers for all of them
at one endpoint, `http://localhost:8090/mcp`, where Fury's tools are `fury_builds` and so
on, beside Fume's. The tools answer in JSON with what the daemon itself knows — `builds`
and `build` from the builds the web pages chart, `check` and `modules` from the build
file at or above a `workspace` — and `launch` has a build carried out by the daemon
itself, with no terminal: it answers at once, `launched` follows it and keeps what the
build printed, and `cancel` abandons it as leaving its board would. A launch of what is
already being built is referred to that build and starts none: to the earlier launch, or,
where somebody at a terminal asked for it, to a launch which joins theirs. Every tool which
reads a project names its `workspace`, since the endpoint is the machine's and not a project's.

**An agent reads the build as Fury does.** Five tools answer from the build file alone, so
that an agent can know what a change to it must be before making one: `model` is the decoded
`Model.Build`, whole, each keyword a field; `resolved` is one module's `Recipe` for a
universe, by the names a build file has for what is in it, with every `tool` block which had
a say and where it was said (`Recipe.Said`: a tool's default, a toolchain, the module, its
universe, the case of an option); `plan` is the `Plan` of a build which is not carried out;
`vocabulary` is `Builtins`; and `schema` is `build.schema.tel`. None of them changes
anything. The JSON schema published for `model` says only that a build is an object: the
whole of it is forty kilobytes which every client would be sent on connecting, and the build
schema already says it.

## 11. Configuration: two files, and a role for each setting

Fury has no configuration home of its own. What it is told beside the build file is in the
two files every Pyrocosm tool has, the user's and the project's, and **every setting must
be justified by the role of the file it is in**:

| File | Role | Justified contents |
| --- | --- | --- |
| `$XDG_CONFIG_HOME/fury/config.tel` (`~/.config/fury/config.tel`), the user's | how the **Fury program** behaves on this machine; who this **person** is and what this **machine** provides, for every project | daemon settings: `serve`, `port`, web options, logging; swarm membership and keys — facts about where Fury runs work, never about what a build produces; `signer` and key path; `store` path, tiers and budget; the machine's `given` and `guarantee`; the scheduler `budget` |
| `.pyrocosm/fury/config.tel`, the project's, found from the working directory as `.git` is | how Fury behaves for this project; this **checkout's** deviations from the shared build | the daemon settings a project may give; `repository` origin overrides; `pin`; default `set` selections; `downstream`; the store-redirect setting; checkout-specific `given`/`guarantee` |

An earlier draft gave the second role of each file a file of its own, a user-global
`~/.config/lira/local.tel` and a `local.tel` beside `build.tel`. They are withdrawn: they
were a third and a fourth place to look, in homes no other Pyrocosm tool has, and a user
would have had two places for what is theirs. A project which commits its
`.pyrocosm/fury/config.tel` writes no checkout's deviations in it.

The **precedence order** builds.md §9.1 left implied, lowest to highest: tool built-ins
(the registry) → the user's `config.tel` → `build.tel` → the project's `config.tel` →
command block → command line. Legality follows builds.md §7's classification:
identity-affecting facts only in `build.tel`; side-effect settings in any layer; selections
in the two configuration files and the occasion layers; the configuration files may refine
`environment local` with system or occasion content only. A value in a layer not permitted
to hold it is an error, never an override. The daemon's settings in the same two files sit
outside this order, since nothing in them affects a build's outcome: they are read through
Pyrocosm's cascade, as every tool's are, a flag before a property, a variable, the
project's file and the user's.

The local settings gain a `pin <coordinate> <origin>` record (path, commit or `.lira` file;
compiles to a build pin, so ↯/a.1.18 fences publication with no new rule), and the `store`
and `budget` records above. Nothing reads them yet. The `local.schema.tel` and the specimen
`local.tel` at the repository's root are of the earlier draft; what checks these records
within `config.tel` is settled when they are first read.

## 12. Build-file surface settled here

- **Every `artifact` line is named by its path**: `artifact <path> <app-type>`, where the
  path is the file the artifact is written as, relative and unique per module. Selection is
  by path only — `artifact linux/amd64/app` under `build` in a command — and a module with
  several artifacts and no selection is an error, not a build of all; there is no
  host-triple guessing, and an executable for each platform is an artifact of its own.
  Where an application type is of several files, the path names the one a user would run
  or load, and the others are named from it by the registry's rule for that type; none is
  written in the build file. An executable's type is `exe/<os>/<arch>`, by the names OCI
  images have for a platform (`exe/linux/amd64`, `exe/darwin/arm64`), and then the C library
  where it is not the system's usual one (`exe/linux/amd64/musl`); the registry has the
  triple a linker is given for each, and whatever else tells two executables apart is a
  `set` line of the artifact. `extract` takes the path as its entry beside the
  container-format names.
- **A file may be had by its address**, as a stopgap until `fury resolve`: `include
  https://…/library.jar`, with `hash` beneath it, the SHA-256 of the file. It is one file,
  fetched once and kept, and nothing is known of what it needs. A build refuses a file whose
  hash is not the one written; an address with no hash is a warning, and `fury edit hash`
  writes the hash of each.
- **`build.lock`** holds, for every (coordinate, selector) resolution touched across the
  declared space — dependencies, tools and their components, host contracts — a `Release`
  record with its inclusion proof and the STH it was proved against, written
  deterministically under `lock.schema.tel`. `fury build` **refuses a stale lock** — a
  selector with no entry, or an entry whose selector changed — unless `--update`; a newly
  added dependency is an error until `fury lock --update <coordinate>` samples the world
  for it. Unreferenced entries are pruned on write. `--lock <file>` selects an alternate
  lock, occasion-class. Pins overlay the lock without touching it.
- **Codegen** is declared: a module carries `generate <tool>` for each source-to-source
  step, so the chain is visible in the file, while the resolver — written to find the
  chain from source forms alone — verifies the declaration as a pin. Dropping the
  requirement later relaxes a lint. Generated sources are a step's output tree in the
  store, fed to the next step as an input tree; they never touch the project root, so the
  feedback-loop lint and the authored-only `source` record are unaffected. Same-form
  edges (annotation processing, source expanders) are excluded for now.
- **Command arguments are declared**: `arg <name> [<default>]` under a command, referenced
  as `$name` in `run` lines and side-effect `set` values, invoked as `fury test only=Foo`;
  undeclared arguments are errors, and there is no raw passthrough tail. Arguments are
  occasion-class and enter no identity unless declared `arg <name> option <axis>`, which
  makes them a selection with a CLI `set`'s standing.
- **Registry layers**: `registry <coordinate> <selector>` at the document level (§7).
- **The `editor` block** says what an editor is shown of the build: `universe` names the
  universes it prefers, in order; `module` lines the modules it is shown, which are all of
  them where there are none; and `set` lines the cases of options, each for every module
  which has the option. It is a selection of what the build file already says, as a
  command's is, and adds nothing. `fury editor` builds it from disk and keeps it up, and
  links nothing. It is the one configuration a language server is given for a source
  file, whatever else is being built (§13.17).
- **Options are acted on in part**: the standing case of an option is its first, or the
  one chosen by a `set` beneath a command's `build` or `run`, by an argument which names
  the option, or by the `editor` block. Its `tool`, `source` and `omit` lines take effect;
  what it includes, requires, excludes or obviates does not yet.

## 12a. Scripts: single-file builds

Independently of projects, Fury runs **scripts**: a single source file prefixed with a
lightweight TEL header that describes it, executable directly through an interpreter
directive:

```text
#!/usr/bin/env fury

language scala
  # configuration options, in Fury's own vocabulary

##

def main(using Runtime): Unit =
  Out.println("Hello world")
```

The shape is the `.lira` file's own (spec §5.2): a TEL head, a line consisting of exactly
`##`, then the body — here source text rather than a payload — so the split needs no
parsing of either half, and the interpreter directive is tolerated as the first line.

**The header** is a subset of the build file's options that still make sense for one
source file, in the same vocabulary, under its own `script.schema.tel`: `language` names
the source form (the only required field); beneath it the tool settings and flags a
module could carry, `include` for dependencies by coordinate and selector, `require` for
host contracts, and an optional `artifact` where the form has more than one runnable
deliverable. It compiles to a **synthetic build**: one project, one module whose single
source is the body, the default toolchain, and one `run` command — so a script is an
ordinary DAG of one or two steps and takes every path a project takes, with nothing
special-cased after the header is read. Anything not meaningful for one file (axes,
universes beyond the default, topologies, extraction) is absent from the schema rather
than ignored.

**Identity and caching.** Fury hashes the whole file first: a file it has seen maps
directly to a cached runnable in the store, and nothing is planned. A file it has not
seen is planned and its steps memoized as usual, so a header edit that leaves the
`inputs/1` identity unchanged is still a hit. The runnable entity — a deliverable in the
store — is cached under both keys, then executed from a workspace with the script's
arguments and the invoking environment. A cached runnable is never rebuilt unless the
file or its resolved world changes; `--force` applies as to any run.

**A capability of tools, not of Fury.** What a runnable entity is, and what the source
must provide to be one, differs per language: a Scala script defines
`def main(using Runtime): Unit`; another form may want a different signature or none.
Fury therefore knows nothing about entry points. The `lira.tool` contract gains an
**optional side-trait** (never an abstract member, per the contract's evolution rule)
through which a tool declares that it can turn a single source of a given form into a
runnable deliverable, names the convention the source must follow, and performs the
compilation on invocation; the descriptor records the capability so `tool.tel` advertises
it. Tools choose whether to provide it, most will not, and Fever is expected to be the
only implementation for some time (fever.md §6a). A script whose language no applied
tool supports as a script is an error naming the form.

**Invocation.** `fury <file>` where the file's head is a script header, exactly as
`lira <file>` presents a `.lira` file; the interpreter directive makes `./hello` do the
same. Arguments after the file go to the run, as declared arguments do for commands.
Scripts run through the daemon like everything else, so the second run of a script is a
cache lookup and an exec.

## 12b. A tool's defaults, and `proscala`

A built-in tool may have **defaults**: flags which are set, and settings which have values,
before any declaration of it is heard. They are heard as a declaration which sets them
would be, before every toolchain's and every module's, so `unset` takes one away by the rule
it already has, and what a step is compiled with is the same whether a default set an
option or the build file did. The two therefore have one identity, and one cache entry.

`proscala` is the one tool which has any. It is the Scala compiler by another name: the same
edges, flags and settings as `scalac`, which is Proscala whichever name it is declared by.
Its defaults are what Soundness code is written for, so that a module compiled by `proscala`
needs nothing more said: the `-Z` behaviours Soundness is built with, and `deterministic`;
the flags of Scala's own which Soundness sets; `no-predef`; capture checking with separation
checking; the `language` features, `max-inlines 32` and `unused imports`. Soundness and
safety are the aim, so what is strictest is on, and a module which cannot yet meet it says
so with an `unset`.

- **Not set:** `literate-literals`, by decision; and `bare-patterns`,
  `check-inlined-closures`, `check-sam-closures`, `isolated-macros` and
  `refined-type-tests`, which Soundness is not yet built with. Each of the five is to be
  added when it is. A default which is added may break a module, and one which is taken
  away may too, so neither is done lightly; adding is the direction the aim points.
- **Not set:** `imports`. `no-predef` alone leaves the `scala` package in scope, and
  `import soundness.*` in a source brings Soundness's names in over it. Naming Proscenium
  as the root import is right only for a module which includes it.
- **One name to a module.** The compiler's defaults are those of the name a module first has
  it by, and a toolchain, project or module which comes to have it by both is refused
  (↯/f.35.6.15), since nothing would say which it began with.
- **The defaults are the running Fury's.** A tool's selector is not yet acted on, so they
  cannot be those of the Proscala release a build file names. They are written in
  `fury.Builtins`, beside the flags.

## 12c. `fury init`: a project from a template

`fury init <template>` writes a new project into the directory it is run in. It does not
look above that directory for a build file, as every other command does: a project is
being made here.

**A template is named for what it makes**, as `<what it is for>-<what it is>`: `jvm-app`,
`jvm-library`, `js-app`, `js-library`, `native-app`, `android-app`. Two templates differ in
the source a project starts from. What differs only in the build file, or in how the result
is packaged, is a parameter of one template.

**A template is a `template.tel` and a Jiku store**, in a directory of its name:
`templates/<name>/template.tel` and `templates/<name>/.jiku`. The store
([Jiku](https://github.com/propensive/jiku)) holds the template's files as documents which
vary along independent axes, each kept as the lines which differ from its parent's. An axis
is one thing which may be chosen of the template, its root is what is chosen where nothing
is said, and a point is one combination; so the files of a combination are derived, and no
copy of them is kept for each. Fury only reads a store, with the `jiku-reader` library; a
template is written with the `jiku` tool, in a working tree (`files/`) which is not
committed.

```tel
tel 1.0

template jvm-app
  description  a program which runs on the JVM, as a jar
  choice package
    description  how the program is delivered
    value jar
      description  a jar which `java -jar` runs
    value xek
      description  an executable
  switch minimized
    description  it is made as small as it can be
  variable name
    description  the name of the project, and of its package
    pattern  [a-z][a-z0-9]*
    default  hello
  build  fury build {{name}}/app
```

(This one is an illustration of the format; what Fury's own templates take is listed by
`fury init`.) A keyword is followed by two spaces where the rest of its line is one text,
spaces and all. The schema is `template.schema.tel`.

- A `choice` is an axis of the store, of the same name, and its `value`s are exactly the
  values of that axis, each by the name the store has for it: one beneath another is
  `xek/polyglot`. It is the option `--<name> <value>`, and is the axis's root where it is not
  given.
- A `switch` is an axis which has exactly two values: `off`, its root, and `on`. It is the
  option `--<name>`, which chooses `on`. No two axes of a Jiku store may have a value of one
  name, so where a template has more than one switch, the values of each are
  `<name>-off` and `<name>-on`.
- A `variable` is free text, and no part of the store. It is the option
  `--<name> <value>`; one with no `default` must be given. Its `pattern` is an RE2 regular
  expression, and a value is accepted only where the whole of it matches.
- `build` is the command which builds what was written, which is said once it has been.

**Variables are substituted after the files are derived**, in each file, in its path, and
in `build`. `{{name}}` is replaced by the value of the variable `name`; `{{other}}` is text,
and is left as it is, wherever `other` is no variable of the template. The text is gone over
once: a value is written as it was given, and nothing in it is replaced in its turn. There
is nothing else: no condition, no loop and no code, since whatever varies by a condition is
an axis of the store. Once its variables have their values, every path must be one within
the project: relative, with a name for each of its parts, none of which is `.` or `..` or
begins with a `.`. That is held whatever a pattern accepts.

**A template is held to its store when it is read**, and is not used if they disagree: every
axis is declared by a `choice` or a `switch`, and each of those has an axis; a choice's
values are its axis's; a parameter's name matches `[a-z][a-z0-9-]*`, is no other's, and is
not `force` or `from`; a pattern is RE2, which has no backreference and does not look ahead;
and a default is accepted by its pattern. At the point which is chosen the store must have
no work outstanding, which is a stale passage, a conflict, or a change with no one place:
what Jiku derives there is not a file anybody wrote. The suite derives every point of every
one of Fury's templates, and holds the build file of each to `fury check`.

**A bundle is a directory of templates.** Fury's own is `templates` in the repository,
which the build copies into the jar: each `template.tel`, and of each store its
`config.tel` and what is under `data`, with an index of their paths, since a jar cannot be
asked what is beneath one. `fury init --from <directory> <template>` uses another bundle,
which is a directory from the one the command is run in.

**The directory must be empty**, but for what begins with a `.`, as `.git` does. `--force`
writes the files beside whatever else is there. Whatever is said, **no file is written
over**: where one of the template's files is there already, the command names it and writes
nothing. Everything is looked at before anything is written.

What refuses is ↯/f.33.25, with status 34, and its variant says why:

```tabular
column  Variant
column  What is refused
row  1   a template which the bundle does not have
row  2   a directory which is not empty, without `--force`
row  3   a file which is there already
row  4   a template with no files, or a file which could not be written
row  5   an option which the template does not have
row  6   a value which a choice does not have, or one given to a switch
row  7   a value which a variable's pattern does not accept
row  8   a variable which must be given, and has no value
row  9   a path which, with its variables' values, is not one within the project
row  10  a bundle which has no templates
row  11  a `template.tel` which cannot be read, or is not what its schema allows
row  12  a store which cannot be read
row  13  an axis of the store which no choice or switch declares
row  14  a choice or a switch which the store has no axis for
row  15  a choice whose values are not its axis's
row  16  a switch whose axis does not have `off` and `on`
row  17  a parameter's name which may not be one
row  18  two parameters of one name
row  19  a pattern which is not an RE2 regular expression
row  20  a default which its pattern does not accept
row  21  a point at which the store has work outstanding, or cannot be derived
row  22  a template which is not named as its directory is
```

Fury's templates are each plain Scala compiled by `scalac`, and each takes `--name`. Only
`js-app` has a parameter of the store, `--minimized`, which sets the optimizer to `closure`.
`jvm-app` has no `--package xek`, since an executable of xek's is made of a program written
to run as one, which a template of plain Scala is not. Those which need Soundness wait
for a build file to be able to name Soundness in a line, which it cannot until a coordinate
is resolved (§7).

**To come:** a bundle named as a package is (`propensive.dev/soundness-init`), which Fury
fetches; and `fury config init add <bundle>` and `remove`, for the bundles which are looked
in without being named. Both wait for a package to be fetched by its name (§7).

## 13. Decisions recorded

Kept here so they are not relitigated; the section that explains each is in brackets.

1. Fury and Fever are two tools, two daemons, two packages, each in its own repository
   (intro; fever.md).
2. Fury is language-agnostic; Scala lives in Fever (intro).
3. The DAG is static; edges, not the DAG, are dispatched; placement is a policy behind a
   stable interface, judged by finish time (§1, §3).
4. A step is one edge invocation per cell, identified by `inputs/1` (§1).
5. The tool contract is BinTEL (§1); the `lira-tool` module is built on anthology (§6).
6. Compiles are cold; no tool-private incremental state (§4).
7. All products and by-products live in the centralised store; a local setting may
   redirect it into the project (§4).
8. One daemon per user; load awareness from OS metrics and advertised load (§1, §5).
9. One shared scheduler with a cost-weighted budget; failed steps skip dependants and
   independent steps continue; no timeouts (§5).
10. `watch` is explicit; it re-runs and cancels invalidated steps; one watcher feeds sync (§5, §8).
    Built so far without cancelling for a changed file; a user may cancel any build (§5).
11. Plugins: one path for all tools; classloader per release; no trust act beyond
    signature, lock and loadability; local binaries deferred; Fever is an ordinary
    `lira-tool` release, one per Scala version (§6; fever.md).
12. `registry.tel`, one document with sibling `.tool.tel` descriptors, extended only by
    published layers (§7).
13. Swarm: dedicated ML-DSA keypair with explicit accept; TLS bound to it; star around the
    initiator (clique later, messages hub-agnostic); hub is a worker; advertised budgets;
    one Fury protocol; sync to capable members only; explicit host, and mDNS while an
    invitation is open;
    membership per user; orphaned steps finish and keep outputs (§8). Until that keypair
    exists, the transport and identity are Pyrocosm's, as fume's are (§8).
14. Runs by start time, grouped by tree hash, in a `build/` store tier (§10).
15. Configuration is in Pyrocosm's two files, each setting justified by the role of the
    file it is in, with the allocation of §11; the six-layer precedence order (§11).
16. Named artifacts; stale-lock error; declared codegen, no same-form edges; declared
    command arguments (§12).
17. The LSP route: the language server's interface is in Pyrocosm's hub, which Fury,
    Fever, Fuel and Fume each provide for. Fury builds from disk and is what compiles on
    save, with every phase; Fever holds the presentation compiler's model. Each runs its
    own compiler, and Fury gives Fever no more than the resolved configuration of a step,
    as the `editor` block selects it (§12). Diagnostics on save come first; unsaved
    buffers later. How independently Fury and Fever otherwise run is still kept flexible
    (fever.md §4–5).
18. Scripts: a single-file build is a TEL header, `##`, and a source body, compiled to a
    synthetic one-module build; runnables are cached by whole-file hash and by step
    identity; turning a source into a runnable is an optional capability a tool declares
    through a side-trait of the contract, which Fury never special-cases (§12a).
19. `fury log` shows the instance's event log; a run's log is the part of it kept in the
    store (§5, §10).
20. Two requests to compile the same thing are always one compilation: the second is
    referred to the first. A build which is kept up warns when another compiles a step
    differently (§5).
21. One MCP endpoint for the machine, at Pyrocosm's hub: Fury serves its own tools on an
    always-on `mcp` service which the hub aggregates under `fury_`; a build an agent
    starts is the daemon's own, followed by polling and not held open (§10).
22. A built-in tool may have defaults, which `unset` takes away; `proscala` is the Scala
    compiler with those Soundness is written for, capture and separation checking among
    them (§12b).
23. A template of `fury init` is a `template.tel` and a Jiku store: what is chosen is an
    axis of the store, and free text is a variable, substituted once, after the files are
    derived, and held to an RE2 pattern. No template runs code. The files are written into
    an empty directory, and never over a file (§12c).

## 14. Layout

Three repositories, each with the layout and the tag-driven release of fume, flare and flame:

```
propensive/lira      the format, the disciplines, the store and the lira CLI, published as the
                     one jar dev.propensive:lira; the plugin contract (package lira.tool) beside
                     it as lira-tool, which depends on it; the design documents of the format
propensive/fury      package fury: src/core (fury-core), src/launcher (fury's @main), src/test;
                     the schemas at its root (build, tool, guarantees, local, lock, registry),
                     scalac.tool.tel and the specimen build.tel and local.tel; this document, as
                     doc/fury.md
propensive/fever     package fever: src/core (fever-core; one module until a second Scala
                     version is needed), src/launcher (fever's @main); its design, as doc/fever.md
```

Fury and Fever pin a release of the lira repository in their `etc/refs`: Fury for `lira` and
`lira-tool`, Fever for `lira-tool`, which brings `lira` with it. A change Fury needs in the
format or the store is therefore made and published there first, as a release or a snapshot,
and then pinned here. A store library separate from the CLI is deferred, which costs
`fury-core` and every tool nothing but the CLI classes on its classpath.

`fury` and `fever` use `pyrocosm.Tool.standard`, so each pins Pyrocosm, and Soundness at the
version Pyrocosm was built against; `lira` stays as it is, not a Pyrocosm tool.

## 15. The ladder

Each step is a runnable `fury` with one more capability. *Reuses* names the existing
code; *Needs* the design item that must be settled first; *Tests* the assumption the step
can falsify. Sizes are rough new lines. The **spine** is sequential; the four **tracks**
after it proceed independently.

**0. Skeleton (~200).** The layout of §14: the `lira-tool` module, `fury` and `fever` on
`Tool.standard` with their own Ethereal daemons, `about`, `quit`, `install`; Makefile and
CI covering every module. Reuses `pyrocosm.Tool.standard` and the
CLI scaffolding of `lira.LiraTool.scala`. Needs nothing. Tests only the layout.

**1. `fury check` (~500).** Parse and validate `build.tel` against `build.schema.tel`
(loaded from resources), decode to a typed model, print it; apply the §9 refuse/ignore
lint. Reuses stratiform's schema validation and the hand-decoding style of
`Lira.Manifest.decode` (stratiform's typed record derivation cannot type this schema yet:
flat records only, no custom validators). Needs nothing. Tests whether hand-decoding is
tolerable at this schema's size.

**2. `fury wrap` (~250).** `fury wrap <module> <version> <jar> [--requires …]`: a Maven jar
becomes a versioned `.lira` release in the store and in a directory source; a script wraps
the `lira` module's dependency jars in POM order, so the closure is real. Reuses the
`lira atoms` zip expansion and `LiraAssembler`. Needs: builds.md §1 to record this adapter
as the concrete "stage0 from prebuilt". Tests, by spiking `lira atoms` over a bundle-sized
jar first: `tasty/1` at scale, and whether `classfile/1`'s membership keying resolves
supertypes across bundles.

**3. `fury resolve` (~350).** Resolve every `include` through pins, directory sources and
the store to a set of cells; run the buildpath validity rules (spec §13.3); print the
judgment and advisories. Reuses the format module's `Buildpath`. Needs: the precedence order and
the local settings of §11. Tests `Buildpath` on real releases and the four-homes model
against a user-global file.

**4. `fury lock` (~200).** Write and read `build.lock` deterministically under
`lock.schema.tel`; `build` refuses a stale lock without `--update` (§12). Needs
`lock.schema.tel`. Tests the lock's content and the staleness rule.

**5. The worker and Fever (~400).** Fury computes a one-step DAG for a `jvm` module and
hands a BinTEL invocation to `fever.tool`, loaded in-process by the plugin path of §6,
into a per-step workspace (builds.md §14.5); diagnostics printed; the workspace retained on
failure and named. This step establishes the `lira.tool` contract in code, its BinTEL
schemas, the worker abstraction, and Fever's first edge. Reuses anthology's compiler
drivers and the store's derivative tier for the classpath. Needs: the hardcoded registry
with the setting-to-flag table (TEL identifiers are lowercase kebab, so compiler flags such
as `-Ycc-new` are named settings, each classified `affects output`). Tests, by compiling
twice and comparing bytes: spec §17's byte determinism — anthology records that each run
pickles a fresh UUID into TASTy, so the honest wording may be *atom-deterministic*. Also
surfaces anthology gaps: no compiler-version accessor.

**6. `fury build` (~200).** Assemble step 5's output into a development release with
dependency records (↯/a.1.18 build pins for development-release dependencies), ingest it, print
its identities; `lira verify` passes. Needs: **section-scoped `Tool` records, the `Setting`
record and LIRA tool identity** applied to the spec (builds.md §6 item 3; `gaps.md` §1) and
to the format module's manifest type, which today also lacks the spec's `source` record. This is
where `gaps.md` §5's hand-derivation happens against real output. Tests ↯/a.1.8, ↯/a.1.27 and
↯/a.1.41 on a real module, and the Tool-record design itself.

**7. Memoization (~200).** The canonical input-identity document of builds.md §3.1 hashed
under a Fury domain; a `memo/` reference tier in the store, treated as a non-root by `gc`.
A second `fury build` is a hit with no compiler run; touching a source misses; reverting
hits. Needs: the `lira-inputs` document shape. Tests the hashability law in practice; the
compiler's jar hash, Fever's release identity and the JDK version are the inputs to close.

**8. `fury extract` (~100).** `extract <module> <entry> <path>` from the derivative tier and
by artifact name, with the feedback-loop lint. Needs the named-artifact schema change of
§12.

**9. Self-host (~80).** The lira repository's own `build.tel`, local settings (§11) and
committed `build.lock`; `make lira` optionally through `fury`; the specimen build and local
files move under `design/`. Tests the whole chain on a real project.

**Track A — engine.** Multi-module DAGs; the shared scheduler; the run log with resource
statistics; the cost-weighted budget, greedy first; retained workspaces and `fury
workspace`; `fury watch` with cancellation; `--force`.

**Track B — swarm** (after A's scheduler). Keys, invite and accept; capability
advertisement and heartbeat; the Fury protocol over TLS with BinTEL framing; the remote
worker with blob fetch; then watcher-driven sync to capable members; placement policies
beyond greedy. Its first rungs were taken early, before step 2: a listener, `fury hub ping`,
kept connections with a heartbeat, joining by invitation, and `fury log`, on the interim
transport of §8. The rest
still waits for the scheduler.

**Track C — web** (after A's run log). The run list, the run page with its DAG, live
updates; the swarm page.

**Track D — Fever LSP** (after step 5, independent of A–C). `fever lsp` on Exegesis over
`fever.compile`; the routing decision of fever.md §5; editor glue as in `tel`.

**Track E — scripts** (after step 7; independent of A–D). `script.schema.tel`; the head
and body split with the interpreter directive tolerated; the synthetic build; the
contract's script side-trait and its descriptor field; Fever's implementation for Scala
(fever.md §6a); the whole-file-hash fast path in the store; `fury <file>` and
`#!/usr/bin/env fury`. Tests: a hello-world script runs, its second run compiles nothing,
a header-only edit that changes no input is still a hit, and a script in an unsupported
language fails naming the form.

## 16. Soundness prerequisites

The changes the ladder needs in Soundness are filed as issues there, by the step that
needs them: [#2026](https://github.com/propensive/soundness/issues/2026) compiler version
accessor, [#2027](https://github.com/propensive/soundness/issues/2027) diagnostics dropped
by `ScalacEdges`, [#2029](https://github.com/propensive/soundness/issues/2029) TASTy UUIDs
versus spec §17, and [#2025](https://github.com/propensive/soundness/issues/2025) the
`Materializer` cache (step 5); [#2022](https://github.com/propensive/soundness/issues/2022)
the manifest `source` record and [#2023](https://github.com/propensive/soundness/issues/2023)
section-scoped `Tool` records (step 6); [#2024](https://github.com/propensive/soundness/issues/2024)
a hash domain for the input identity (step 7); optionally
[#2030](https://github.com/propensive/soundness/issues/2030) typed record derivation for
nested schemas (step 1). [#2028](https://github.com/propensive/soundness/issues/2028)
retained compiler sessions no longer gates anything, since compiles are cold.
[#2031](https://github.com/propensive/soundness/issues/2031) ties them to the Soundness
roadmap's tool-4.

Since the LIRA format moved into the lira repository (Soundness roadmap item dist-10: `reliquary`
became the `format` and `derive` modules, and the `lira` adapter components the discipline
modules), the reliquary issues — #2022, #2023, #2024, #2025 and #2075 below — are changes to
the lira repository rather than to Soundness.

Filed for this design (2026-09-25), by the step or track each gates:
[#2065](https://github.com/propensive/soundness/issues/2065) anthology's edge model
carrying `tool.schema.tel`'s information model and
[#2066](https://github.com/propensive/soundness/issues/2066) forms as data (step 5 and
the registry); [#2067](https://github.com/propensive/soundness/issues/2067) validator
rejections carrying their diagnostic and focus and
[#2068](https://github.com/propensive/soundness/issues/2068) E306 attribution (step 1's
reports); [#2069](https://github.com/propensive/soundness/issues/2069) accrual
accumulators without `Hazard`; [#2070](https://github.com/propensive/soundness/issues/2070)
classloaders with a chosen parent (step 5's plugin loading) and
[#2071](https://github.com/propensive/soundness/issues/2071) the capability leak on
resource reads; [#2072](https://github.com/propensive/soundness/issues/2072) TLS pinned to
a fingerprint, [#2073](https://github.com/propensive/soundness/issues/2073) certificates
bound to an ML-DSA key and [#2074](https://github.com/propensive/soundness/issues/2074)
BinTEL framing over `Duplex` (track B; all three now closed); [#2075](https://github.com/propensive/soundness/issues/2075)
the memo tier and `lira-inputs` document (step 7);
[#2076](https://github.com/propensive/soundness/issues/2076) debounced watch batches
(track B and `watch`; closed). In Pyrocosm: [#28](https://github.com/propensive/pyrocosm/issues/28)
additional schema-validated configuration documents (step 3),
[#29](https://github.com/propensive/pyrocosm/issues/29) schema-validated `config.tel`,
[#30](https://github.com/propensive/pyrocosm/issues/30) daemon-owned state for `Tool.Web`,
[#31](https://github.com/propensive/pyrocosm/issues/31) a graph block and
[#32](https://github.com/propensive/pyrocosm/issues/32) a server-driven live list (track C).

## 17. Beyond the milestone

Unordered; each is a design round of its own, mostly already sketched in `builds.md`:
tool-4 on Soundness (multi-module, parity with its Mill build); scripts (§12a, track E);
the `sjsir` and `nir` universes; the `scala` integration axis (builds.md §7.3, needing `tasty/1` semantic
atomization); `presume`/`guarantee` once `envvar/1` and `file/1` are specified (§12);
`registry.tel` replacing the hardcoded registry (§7); the `run` settings model and the
deployment round (builds.md §10); publishing; remote store sharing beyond the swarm; raw
local binaries; same-form codegen edges; the language server of §13.17; the multi-version Fever layout;
mDNS discovery beyond invitations; incremental compilation if ever needed.

## 18. Milestone acceptance

Per step: the sentence in bold, plus `fury` and `fever` compiling under the same strict
flags as `lira`, `make lira` still building, and every `.tel` file touched validating
against its schema — through the test suite, which reconstructs every shipped schema with
stratiform and validates each specimen against it (the `tel` command's own validator is
newer than the installed release). For the milestone as a whole:

1. the wrap script yields the `lira` module's dependency releases and `lira verify` passes
   on them;
2. `fury lock` writes `build.lock`; `fury build` ingests a development release of `lira`;
   `lira verify` on the extracted file reports install grade;
3. `lira atoms` on the release (declared) equals `lira atoms --realm jvm --classpath …` on
   the extracted jar (computed) — the ↯/a.1.41 re-atomization check, by hand until `lira
   verify` has a publish grade;
4. a second `fury build` is a memo hit; a touched source misses; a revert hits again;
5. the extracted jar runs `lira.main help`, and `lira id` resolves it back to the release;
6. two forced rebuilds agree on the payload hash, or spec §17 is amended per step 5;
7. Fever was loaded by the plugin path of §6 and nothing in `fury` names Scala;
8. `gaps.md` tier 1 is empty and `handover.md` has become a pointer.

[builds]: https://github.com/propensive/lira/blob/main/design/builds.md
[tool]: https://github.com/propensive/lira/blob/main/design/tool.md
[gaps]: https://github.com/propensive/lira/blob/main/design/gaps.md
[catalog]: https://github.com/propensive/lira/blob/main/design/catalog.md
[fever]: https://github.com/propensive/fever/blob/main/doc/fever.md
