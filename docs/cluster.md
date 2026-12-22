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
version, fork block, edge coverage setting or initial state, and one that
cannot hash its initial state. The other keys, with their defaults, are in
`tests/solidity/basic/default.yaml`; an example is in `tests/solidity/cluster`.

The token comes from `tokenFile` or `ECHIDNA_CLUSTER_TOKEN`, never from the
config file or the command line.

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
  within `minimizerShare` of all calls. `waiting` is its backlog.
- `drops`: sequences lost because that backlog was full (the oldest goes), and
  imports that led to nothing in `trialUses` uses.

A shard keeps fuzzing when the hub is away, and delivers its breaks when it is
back. Its state is kept in `stateDir` (default: `cluster` in the corpus
directory).

## Limits

- Imports are never kept in the corpus of the receiving shard.
- A sequence is only shared with a proof that the shortened version ends in the
  same result as the full one. A build without the proving minimizer refuses
  to start unless `allowUnproven` is set on the shards and `--allow-unproven`
  on the hub.
- The hub gives a shard `--reservation-timeout` seconds (default 1800) to
  deliver a sequence it asked for; then another shard may do it.
- Waits between the calls of a sequence are kept. They count neither as own nor
  as foreign calls.
- Only numbers are ignored in a reason. `true!=false` and `false!=true` are two
  groups.
- Without a reason a shard tells breaks of one handler apart by what the call
  returned. Two plain `assert(...)` in one handler look the same to it.
- `echidna-hub` is not built on Windows.
