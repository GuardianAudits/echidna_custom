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
continues from it), `breaks/` (one file per break, with the full sequence) and
`status.json` (per shard: points, sequences, breaks, share of foreign calls).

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
directory). Breaks are grouped by handler and assertion reason, ignoring the
numbers in the reason; a break without a known reason stays on its own.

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
- `echidna-hub` is not built on Windows.
