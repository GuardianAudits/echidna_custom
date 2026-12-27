# Fuzzing with several Echidna processes

Several Echidna processes ("shards") can work on one suite, each with its own
handlers, and share what they find through a hub. A shard that reaches new
coverage sends the shortened sequence; the other shards use it as a start and
continue with their own handlers. Breaks are collected at the hub.

Without a `cluster` section in the config file none of this is active.

## Hub

```sh
head -c 32 /dev/urandom | base64 > token && chmod 600 token
echidna-hub --host 0.0.0.0 --port 7700 --data-dir hub \
  --token-file token --cert hub.pem --key hub.key
```

The data directory holds `hub.log` (everything the hub knows; a restarted hub
continues from it), `breaks/` (see below) and `status.json` (per shard: points,
sequences, breaks, share of foreign calls).

Without a certificate the hub only listens on loopback. `--insecure` lifts
that; the sequences then cross the network in the clear.

The certificate must name the address the shards use, as an IP or a DNS entry
in `subjectAltName`:

```sh
openssl req -x509 -newkey rsa:2048 -nodes -days 365 -subj "/CN=hub CA" -keyout ca.key -out ca.pem
openssl req -newkey rsa:2048 -nodes -subj "/CN=hub" -keyout hub.key -out hub.csr
printf 'subjectAltName=IP:10.0.0.5' > hub.ext
openssl x509 -req -days 365 -in hub.csr -CA ca.pem -CAkey ca.key -CAcreateserial -extfile hub.ext -out hub.pem
```

## Shards

Every shard has the same contracts, fork block, Echidna version, senders and
deployment, but its own `filterFunctions` and `shard` name:

```yaml
testMode: assertion
filterBlacklist: false
filterFunctions: ["Fuzz.deposit(uint256)", "Fuzz.borrow(uint256)"]
cluster:
  hub: wss://10.0.0.5:7700
  shard: a
  tokenFile: token
  caFile: ca.pem
```

The first shard to join sets the reference. The hub refuses one with another
version, build, chain, fork block, edge coverage setting or initial state, and
one that cannot hash its initial state. A suite on a fork needs `rpcBlock`. The
other keys, with their defaults, are in
`tests/solidity/basic/default.yaml`; an example is in `tests/solidity/cluster`.

The token comes from `tokenFile` or `ECHIDNA_CLUSTER_TOKEN`, never from the
config file or the command line.

## The engine

If `echidna --version` ends with `with evm2`, the shards fuzz in evm2, a fast EVM
written in Rust. Nothing has to be set for that: `engine: evm2` is the default of
such a build, and `engine: hevm` in a YAML file takes it back for that shard. A
build without evm2 runs hevm, and refuses a file that asks for `engine: evm2`.
The column `ENGINE` of `--cluster-status` says what each shard really runs.

evm2 only finds things. What a shard tells the others is established in hevm, so
shards with different engines can work together. In hevm run:

- the final proof of a shared sequence, from its first call on. Only points that
  its last call reaches there are sent. The search, and the calls before the
  target of the full sequence it is compared with, run in evm2
- the last call of an import on arrival, to see that it reaches its points
- every new break, from the start of its sequence. One that hevm does not see is
  not recorded, but its sequence is kept, see below
- known breaks after `--cluster-sync`
- the deployment, and calls that evm2 refuses, for example those with `ffi`

Shrinking also runs in hevm, on the fuzz worker that found the failure, and that
worker does nothing else until it is done. With evm2 this costs far more fuzzing
than before. The hub's minimized sequence does not need it, so set
`shrinkLimit: 1`.

Every `engineCheck`-th sequence of a worker (default 1000) runs in hevm as well. So do
the 2nd, 10th and 100th of the first worker, so that a mistake shows early. A
line `sequences checked in hevm, DIFFERENT` in a shard's log is a mistake in one of
the engines and worth a report.

### Failures that only one engine sees

hevm is right. A failure that only evm2 sees is not reported. One that only hevm
sees is reported like any other, but it is only found in the sequences that run in
hevm as well: every `engineCheck`-th one, and those where evm2 finds a failure that
hevm does not confirm. There all open tests are asked in hevm after each call; with
ten properties and the default `engineCheck` that costs less than 1% of the calls/s.

Both point at a mistake in one of the engines, so none is thrown away. The folder
`unconfirmed` in the corpus folder of the shard gets every sequence with such a
failure, and every one that a check in hevm found `DIFFERENT`. The log has a line
with the path of each new file, and the totals at its end say how many there are
and where. `--cluster-stop` brings the folder along with the corpus.

- `unconfirmed/N.txt`: the sequence, in the corpus format
- `unconfirmed/N.md`: which test or handler, what each engine says, the first
  call that ends differently and what differs there, the settings. The first
  line says which it is, for example `hevm does not confirm the failure of ...`,
  `hevm fails, evm2 does not: ... after call 3`, or that a break `fails in hevm for another
  reason`. If hevm stops with an error, the note names that call

A test that fails in evm2 before any call has only the note: there is nothing to
replay. The same sequence with the same cause is one file; a sequence that fails two
tests is there twice. A failure often stays after later calls: in one run of a
sequence only the first calls up to it are written, and the totals count the rest,
unless one of the engines gives another value or reason.
A sequence that hevm still runs when the time limit or a kill comes is not kept.
There is no limit: a handler that often fails in evm2 only can fill tens of
megabytes in a minute.

Echidna never loads this folder. To see a difference again, give the sequence a
corpus folder of its own and run both engines on it:

```sh
mkdir -p again/coverage && cp corpus/unconfirmed/N.txt again/coverage/
echidna test/Fuzz.sol --contract Fuzz --config compare.yaml --corpus-dir again
```

`compare.yaml` is the config file of the campaign with `engine: compare`,
`workers: 1` and `testLimit: 1`. The log then has `evm2: DIFFERENT:` with the
name of the call. Without a corpus folder the note and the sequence are printed
in the log instead.

evm2 keeps its state outside of the Haskell heap, so `-M` does not limit it. Leave
room for that between `rts=-M...` and `mem=...` in the pool file.

## Breaks

A handler often checks many invariants, but its Echidna test is over after the
first failure. So in a cluster every call that fails an assertion counts, also
later ones, and also in handlers of other shards. Echidna's own test results
do not change.

Breaks with the same handler and the same reason are one group, whatever the
numbers in the reason. The reason is the text of the last `Assert...Fail...`
event of the call, or its revert text. The number of breaks is the number of
groups. A break without any text has "unknown reason": such breaks may or may
not be the same, so they are listed, but not added to that number.

A shard reports a break once, with its full sequence and all events of the
failed call; after that it only counts. For every group the hub keeps the
number of reports and of hits, the shards, the first and the last time and the
shortest sequence, and it asks one shard for a minimized sequence.

- `breaks/*.json`: the report; `breaks/reproducers/*.txt`: its full sequence, in
  the corpus format
- `breaks/minimized/`: the same for minimized sequences

With `isolated: true` in the section (and only `shard` besides it) a shard has
no hub, but collects its breaks with the same code into the same files in
`stateDir`. Use it to compare separate runs with a cluster.

## Starting a cluster on many hosts

`echidna` can do all of the above itself, from a host (the "launcher") that
reaches the others with `ssh <name>` without a password:

```sh
echidna test/Fuzz.sol --contract Fuzz --cluster-configs echidna-batch- --cluster-pool pool.txt --cluster-dry-run
```

Every YAML file that starts with the prefix becomes a shard on a host of its
own, named after the rest of the file name. The files need no `cluster` keys;
those they have, except the connection, are kept. All other options go to every
shard. The pool file has a host per line, the preferred ones first:

```
host1 workers=6 mem=9G rts=-M8G arenas=2
host2 dir=/data/echidna-runs     # default: echidna-runs in the home directory
```

`arenas` sets `MALLOC_ARENA_MAX` for the shard. It saves memory in slow suites and
slows down fast ones, see [Memory](cores.md#memory).

A host is taken if it is x86-64 Linux, runs no fuzzer and no other cluster, has
a load below half of its cores, 5 GB of disk and enough free memory: `mem` if
that is a size, half of it if it is a percentage, and else half of the total. With too few hosts nothing is started. `--cluster-dry-run`
stops after this check. `--cluster-claim-cmd` names a command to reserve hosts
with, called as `COMMAND claim HOST` and `COMMAND release HOST`.

The suite is compiled once, on the launcher, and copied with this Echidna to
the hosts, where the copy is checked. The hub runs on the launcher, on loopback,
and every shard reaches it through an ssh tunnel. Token and RPC URLs travel over
standard input into files that only the user can read. RPC URLs in the YAML
files are copied with the suite.

- Only hosts whose key is in `known_hosts` are used, and that file is not
  changed. Connect once by hand to a new host.
- `--cluster-isolated` starts the same shards without a hub, for comparisons.
- `--cluster-status RUN` shows the state, `--cluster-stop RUN` stops the shards,
  collects what they wrote in `~/echidna-runs/RUN/results` and releases the
  hosts. The run goes on when the launcher's terminal is closed.
- `--cluster-mcp RUN` lets an agent read the run, see below.
- The launcher is no shard, unless it is in the pool and
  `--cluster-allow-launcher` is given.

## Reading a run with an agent

`echidna --cluster-mcp RUN` is an MCP server over standard input and output. It
opens no port; from another computer it is started through ssh:

```sh
claude mcp add fuzzing -- ssh HOST echidna --cluster-mcp latest
```

`latest` is the newest run at the time of each question. The tools are
`get_status`, `list_breaks` and `get_break`, which gives the failure, the events
of the failing call and the minimized sequence, or with `sequence: full` the
original one. They only read, and also work for isolated and stopped runs.

## Changing the suite of a running cluster

```sh
git -C suite pull   # on the launcher, in the checkout the run was started from
echidna --cluster-sync RUN [--ref COMMIT]
```

This is the only place to update; shards never fetch anything. Without `--ref`
it takes the checkout's current commit. It refuses a checkout with uncommitted
changes. Ignored files, such as installed dependencies, come from the checkout
as they are, also for an older commit.

Everything is prepared while the old shards go on: the commit is exported,
compiled and deployed once, the YAML files are checked, and the result is copied
to all hosts. If any of it fails nothing has changed. Then all shards stop,
saving their corpus, and start on the new build with it; the time without
fuzzing is printed. More YAML files take more free hosts, fewer release some.

The new build is a new generation with its own hub in `RUN/g2`, `RUN/g3`, ...;
the old one stays readable. Coverage does not carry over. The sequences that
were shared go back to the shard they came from, which has to prove them again
(`rechecked` and, for those that give nothing any more, `recheckedEmpty` in
`status.json`). `--cluster-sync RUN --ref OLD` goes back.

If the launcher dies in the middle, remove `RUN/syncing` and sync again.
`--cluster-pin` at the start protects a run from this command.

### Breaks after a sync

The full sequence of every group is replayed on the new build:

- `open`: the same assertion fails, or the sequence could not be checked
- `changed`: the last call fails for another reason, which has a group of its own
- `not reproduced`: the last call does not fail any more. **That is not the same
  as fixed.** The setup may have changed so that the calls do something else. The
  status says how the call ends and whether it still executes the statement with
  the check, as far as the text of the reason tells where that is.

No group is ever removed, and all of them count in the total. A group that was
gone and fails again is open, and shown first. `history.jsonl` in the directory
of the run has every state with commit and time.

```sh
echidna --cluster-note RUN --group 1f2e3d4c5b6a7988 --note "same as L-07"
```

puts a note next to a group. It changes nothing else.

## Coverage over time

Every shard, isolated or not, writes `points.jsonl` in its `stateDir`: when it
started, once a minute the points that are new since the last record (nothing if
there are none), and in a cluster a `find` for each call that new points were
attributed to, with the import the sequence started with, if any. The coverage
of a whole run is the union of the `points` records; the counters in the status
lines cannot be united.

## What to look at

The status line of a shard ends with its cluster state:

- `foreign`: calls to handlers of other shards, as a share of all calls. If it
  gets high, the shards are fuzzing the same things again.
- `import mismatches`: imports whose last call did not reach the promised
  coverage on this host. It stays 0 when all shards run the same setup.
- `minimizer`: a background thread finds out which call reached the new points
  first, asks the hub, and minimizes what is wanted, one sequence at a time and
  within `minimizerShare` of all calls (default 0.1). New finds and minimizations take turns,
  and the newest find goes first. `waiting` is its backlog.
- `imports used`, `paid off`: generated sequences with an import, and those in
  which an own handler found something new after it. An import is dropped after
  `importUses` uses (default 1).
- `drops`: sequences lost because that backlog was full (the oldest goes), and
  imports lost because the pool was.

A shard keeps fuzzing when the hub is away, and delivers its breaks when it is
back. Its state is kept in `stateDir` (default: `cluster` in the corpus
directory).

## Limits

- Imports are never kept in the corpus of the receiving shard.
- A sequence is only shared with a proof that the shortened version ends in the
  same result as the full one. The proof replays both, so `minimizerBudget` must
  be at least four times `seqLen`; longer sequences are given up.
- The hub gives a shard `--reservation-timeout` seconds (default 1800) to
  deliver a sequence it asked for; then another shard may do it.
- Waits between the calls of a sequence are kept. They count neither as own nor
  as foreign calls.
- Only numbers are ignored in a reason. `true!=false` and `false!=true` are two
  groups.
- Without a reason a shard tells breaks of one handler apart by what the call
  returned. Two plain `assert(...)` in one handler look the same to it.
- `echidna-hub` is not built on Windows.
