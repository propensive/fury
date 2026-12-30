# Several machines, and watching a build

Machines which run Fury can be linked into a [swarm], and then compile [steps][step] for
each other. A build can also be watched in a browser as it runs.

## Linking two machines

On the machine which is to be joined, make an invitation:

```sh
fury hub invite
```

```
ЊḀȕlinux-boxḁḍ192Į168Į1Į20…
```

The invitation is one word. It holds everything the other machine needs: the addresses this
one may be reached at, its port, the fingerprint of the certificate it will present, and a
token which admits one machine, once, within the hour. `--expires` chooses another time, as
`30m`, `2h` or `1d`.

On the other machine, accept it:

```sh
fury hub join ЊḀȕlinux-boxḁḍ192Į168Į1Į20…
```

```
found linux-box nearby, at linux-box.local, 192.168.1.20
joined linux-box, at linux-box.local, 192.168.1.20
connected to linux-box; `fury hub disconnect linux-box` closes the connection
```

The two are now linked, and stay linked: the connection is made again whenever either
daemon starts or the network returns. A second `join` with the same invitation is refused.

```tabular
column  Command
column  What it does
row  `fury hub`                    the connections this machine keeps, and those kept to it
row  `fury hub peers`              the machines this one has admitted by invitation
row  `fury hub revoke <name>`      refuses one of them from now on
row  `fury hub disconnect <name>`  lets a connection go
row  `fury hub ping <name> <text>` says `ping` to a machine, and waits for its `pong`
row  `fury hub identity`           this machine's fingerprint and addresses
```

These are commands of the machine's hub, which every Pyrocosm tool on the machine shares, and
so they are the same whichever tool is asked. `fury hub stop` stops the hub, `fury hub restart`
replaces it with one of this Fury's build, and `fury hub log` shows what it has been doing;
what Fury's own daemon has been doing is `fury log`.

`fury hub` shows what is known of each machine:

```
linux-box  connected; Linux amd64, 16 cores; load 0.42; last heard from at 15:31:10.545

connected to this daemon:
  laptop  Mac OS X aarch64, 12 cores; load 2.95; last heard from at 15:31:10.545
```

## Building across a swarm

There is nothing to configure. A build on a linked machine gives some of its steps to the
others, and nothing it shows says which.

A step is offered by its [key], as the [cache] is asked for it. A machine which has that
key already answers with what it has, so every machine of a swarm is a cache for the
others. One which has not is sent what the step is made from, each thing by its digest so
that nothing it has had before is sent again; it compiles the step, keeps it, and sends
back what was made and what its compiler said.

A step comes back to be compiled where it was asked for if the other machine will not take
it, if nothing is heard of it for twenty seconds, or if the link is lost; and also if the
other machine says the step failed without saying why, since a compiler which fails says so.
Steps are shared between this machine and each linked one in turn, four to a machine at most.

Under the [`learned` schedule](commands.md#when-each-step-is-compiled) a step goes to
whichever machine would have it done soonest. Each machine tells the others, once a second,
how many steps it is compiling and how many it would; one which is full is not asked. For
the rest, Fury compares the time the step would take here, among the steps this machine is
compiling, with the time the other machine has been seen to take for a step of its size,
and the time to send it whatever the step is compiled against which it has not been sent
and did not make itself. So a step tends to follow the steps it needs to the machine which
made them, and a chain of steps tends to stay on one machine, while steps which need nothing
of each other spread out.

Things to know:

- A machine which compiles a step runs that step's macros and compiler plugins. Joining a
  swarm is trusting its machines with that.
- A link is made by the machine which joined, and work then goes both ways along it. Two
  machines which are each linked to a third, and not to each other, do not compile for
  each other.
- The machines' Furies must be the same build, and a step is only taken by a machine with
  the same compiler.
- A step which has a dependency [crossed into another
  universe](universes.md#a-dependency-in-another-universe-as-well) is always compiled where
  it was asked for.
- There is no way yet to say that a build is to be compiled on one machine alone.

## Watching a build

`fury serve` serves a page from the daemon which shows each build as it runs:

```sh
fury serve
```

The page is at `http://localhost:8090/fury/`. `fury serve stop` stops serving it, and a
`serve` line in `~/.config/fury/config.tel` serves it whenever the daemon runs.

Each build is listed as it starts, the newest first. A build is drawn as a ring of its
steps: a band for each rank of them, with the steps which need nothing at the centre and
the module which was asked for at the rim, so that every step is outside all it needs. A
step is a sector of its band, and fills clockwise as far as its compiler has got. One being
compiled is in the colour the page's theme gives the first series of a chart; one which was
compiled before is full from the start.

What the page says around a build is in its reader's language, one of the thirteen every
Pyrocosm front-end is written in: the `language` of the configuration, or else the one the
browser asks for. A build is called what it is called in a terminal.

Beside the chart are the steps being compiled, those which failed, and those which were
not attempted because a step they need was not built.

The builds shown are the latest fifty, until the daemon stops. A file which was already
fetched has no place in the chart, and nor has an artifact being linked.

## Configuring the daemon

The daemon reads `~/.config/fury/config.tel`, a [TEL] file:

```tel fuel
path ~/.config/fury/config.tel
##
tel 1.0

swarm                   # accept other machines onto the swarm whenever the daemon runs
swarm-port 8093         # where; 8093 is the default
listen                  # take the work of other machines' builds
work-port 8094          # where; 8094 is the default
connect linux-box       # keep a connection to a machine open
serve                   # serve the page which shows builds
mcp-port 8095           # where an agent's tools are served; a free port is the default
log-level fine          # what `fury log` shows
```
