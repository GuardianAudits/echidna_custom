# Kinds of fuzz workers

A fuzz worker of Echidna changes sequences of the corpus and runs the result. The
key `cores` gives some workers another way to choose their calls:

```yaml
engine: evm2
cores: [echidna, foundry]
workers: 8
```

Worker number w is of kind w modulo the length of the list, so here four are of
each kind, and `[echidna, echidna, foundry]` makes every third one a foundry
worker. Without the key, campaigns with `engine: evm2`, `coverage: true`, and `allEvents: false` default to `[echidna-deep, medusish-deep, foundry]` (pass `cores: []` for plain echidna workers). Every shard of a
cluster follows its own config.

## Echidna workers that begin deeper

```yaml
cores: [echidna, echidna-deep, foundry]
```

A sequence of an echidna worker has at most `seqLen` calls from `setUp`. What needs more
calls it cannot find. An `echidna-deep` worker is an echidna worker whose sequences can
begin at a state that a kept sequence left. All kinds of workers leave such states, whenever
one of their sequences goes into the corpus. The pool has 256 of them (`startsKept`), and the
one at which nobody began for the longest time leaves first.

- Half of the sequences begin after `setUp` and take what was found from there (`fromSetUp`,
  0 to 1). States wear out: an earlier call can have broken for good what a function needs.
  The next two points are about the other half.
- A sequence that takes calls from the corpus begins where these calls did when they were
  kept. Elsewhere they would mostly not reach again what they found. If that state has left
  the pool, the sequence begins at the nearest state on the way there and makes the calls in
  between first. If these are more than half of `seqLen`, it takes nothing from the corpus.
- The others, three in ten as with Medusa, take any state of the pool and begin there or at
  a state on the way to it, `setUp` included, all with the same chance.
- The report counts all of this under "Began at states".

- It chooses its calls by the rules, the corpus and the coverage of its kind. With
  `contractInteractions: true`, the default, some sequences and calls of other kinds come in
  too, and the others get some of its own, see [What they share](#what-they-share).
- A file in the corpus folder, and the sequence of a failure, has all calls from `setUp`
  on, up to five times `seqLen`. Like those of foundry workers its failures are run in hevm and
  shortened beside the workers.
- One new call in four gets a value that stands in the storage: some calls need a number
  that an earlier one worked out, and no event or returned value tells it. An unsigned
  argument that has room for the value gets it, right before the call runs. The worker
  picks from the newest 200 values that the calls of its sequence wrote (half from the
  newest 50, half from all 200), those before its start included, including exact values
  and sum/difference combinations into scalar or small fixed-size unsigned array arguments,
  see [Stored numbers](#stored-numbers). Calls from the corpus stay as they are, and so do parts of packed slots:
  only whole slots are remembered, and not those that a call in hevm wrote. The other kinds
  do without this, like the programs that they follow.
- An `echidna-deep` worker takes a known address for three of four address arguments. For
  an echidna worker `dictFreq` says how many, and a medusish one takes 19 of 20.
- It needs `engine: evm2` and `coverage: true`.
- In a cluster the end of each sequence that came from another shard is such a state too.
  An `echidna-deep` worker also makes sequences with these pieces as an echidna worker does,
  and those begin after `setUp`.
- A sequence is also kept when one of its calls takes a storage slot to an order of
  magnitude that it never had, see [New lowest and highest values](#new-lowest-and-highest-values).
- Without a `-deep` kind in the list no state is kept, and everything runs as before.

A `medusish-deep` worker is the same for the rules of Medusa: a medusish worker (see below)
whose sequences begin at such states, from the same pool. Its corpus is not pruned, because
it has only the calls after a start, and those cannot be judged from `setUp`.

### Stored numbers

Two more rules for the numbers that `-deep` workers remember are off by default. Nobody has
measured yet what they are worth. The other kinds never go by them.

```yaml
stored:
  inStructs: false
  byWriteKind: false
```

`inStructs: true` puts a number also into fields of structs, into arrays inside them, and into
arrays with a length of their own. Without it a handler whose arguments are all in a struct
never gets one. First one of the arguments is drawn, a number or a struct that has room, then
one of its fields, and so on. So a struct with many fields counts as much as one plain number
beside it. Arrays that are arguments themselves get a number only when no number and no struct
has room. A handler with a number that has room and without structs does the same with the key
as without it. Limits: 4 structs or arrays inside each other, 32 fields of a struct, 8 elements
of an array, 256 values of one argument.

`byWriteKind: true` looks at what a slot held before the call:

| Before → after | What it mostly is | In the 200 numbers | In the 512 slots below |
|---|---|---|---|
| 0 → X | a new entry: an element of a list, a new key, a first use | 40 places | comes in only later, when it is overwritten |
| X → Y | a number that is kept up to date | 160 places | comes in, with both values |
| X → 0 | something that is cleared | never | counts for a slot that is known |

What one sort does not use of its places the other gets. When a call takes a number, each one
that was overwritten counts for four new entries. So a suite that writes long notes with every
call no longer pushes out the few numbers that matter. This is for all states of the pool,
whatever kind of worker left them.

`ECHIDNA_STORED_STATS=1` in the environment adds two lines to the report at the end, for
measurements: how many writes were of each sort, where the numbers that calls took came from,
how many found no argument with room, and how many calls wrote after the last extremum that
counts. All workers are counted together, also while they replay the start corpus. Without
`byWriteKind` all numbers that are drawn count as overwritten, for they are in one list.

### New lowest and highest values

Coverage does not see a number that grows or falls slowly: an index that compounds, a pool that
is drained in parts. So with `contractInteractions: true`, the default, a call also counts as
new when it takes a storage slot to an order of magnitude (a number of bits, 0 for zero) below
the lowest or above the highest one that it had. The sequence goes into the corpus and its
state into the pool, if there is one, where the last four of this sort leave after the others.
Only calls in evm2 count that did not revert, after the first 50 sequences of a worker and not
while the start corpus is replayed. This holds for every kind of worker, for foundry workers only
beside `-deep` ones.

Each kind of worker has limits of its own, which all its workers share:

- 512 slots. The first ones that are written get the places, and keep them.
- 48 times for each slot.
- 384 times in all. Then the rule is off for that kind.

All of this starts again when a campaign with `-deep` workers has found no new failure and fewer
than 500 new instructions for 15 minutes, together with the pool of states. A campaign that goes
on finding code never gets there, so for it these limits are for the whole run.

## Foundry workers

The code of Foundry's invariant fuzzer chooses their calls, one by one, with a
corpus and a dictionary of its own (`foundry-core/`). Echidna does the rest as
for any worker: it runs the calls, checks the tests, confirms failures in hevm,
shrinks and saves. They need `engine: evm2` and `coverage: true`.

The two kinds find different things. Foundry's fuzzer learns values from storage,
return values, events and the sources, and begins part of its sequences at states
that earlier ones left. Echidna mutates whole sequences.

## Medusish workers

They choose, mutate and keep calls by the rules of Medusa, rewritten for Echidna, which
does the rest. They need `engine: evm2` and `allEvents: false`.

```yaml
cores: [echidna, medusish, foundry]
```

- 30 % of the sequences are all fresh calls. The others take calls from the corpus of the
  medusish workers: the start of one sequence, its end, or parts of two.
- Every call is chosen right before it runs. Values that a call returned are arguments for
  the next ones, until the sequence ends.
- A call is new when a contract takes a jump, or ends in a way, that it did not before.
  The sequence up to that call is kept. Every five minutes the corpus loses the sequences
  that the others make needless; their files stay.
- Functions `invariant_*` that return a `bool` are asked after every call. One that
  returns `false` or reverts has failed: the report has it as `invariant_x() as a property`,
  beside the test for the assertions of the function, with which the other kinds go on.
  A sequence ends where a test fails for the first time.
- One call of 1,000 is a view and one the fallback function.

What differs from Medusa on purpose: hevm confirms every failure, shortening runs beside
the worker, and functions `test*` and `table*` are not called without
`callTestFunctions`. All workers share the start corpus: each replays a part, and what it
keeps all can use. As in Medusa the numbers of the sources are always arguments, whatever
`sourceNumbers` says.
`switchesOff` takes single rules away, to measure what they are worth.

## What they share

Each kind has rules, a corpus and a judgement of what is new of its own. Foundry workers also
have a dictionary that gets nothing from the others.

With `contractInteractions: true`, the default, the kinds are not isolated beyond that:

- A call that changes storage and names a contract that is in use, for the first time for its
  kind, goes into the dictionaries of all workers but the foundry ones.
- A sequence that covers what no worker covered before also goes into the corpora of
  `echidna-deep` and `medusish-deep` workers, once its worker has made 500 sequences. So does
  the sequence of a new failure. The states after them get places of their own in the pool,
  and up to one in five sequences of `-deep` workers begins at one of these.
- Calls of foundry workers count for this only beside `-deep` ones. `foundryHooks` under
  `feedback:` changes that: `never` for none, `always` for all. But only calls that Haskell makes
  or repeats are looked at: with `foundryRuns: step` all of them, else those that are replayed
  there. Runs that stay in Rust, as most do with `foundryRuns: fast`, never count, with `always`
  neither. To measure what `always` is worth, use `foundryRuns: step`.

So the numbers of a kind in a mixed campaign do not say what it would find alone. To compare
kinds, give each a campaign of its own. `contractInteractions: false` ends this exchange, but
it also switches off other rules, such as the one for lowest and highest values, and `-deep`
workers still begin at states that other kinds left. Without `-deep` kinds a worker then
makes the same calls beside other kinds as alone. Single rules for feedback have switches under `feedback:`: `storageExtrema`,
`interactionNovelty`, `crossShareCoverage`, `swarmOnBreak`, `frontierStarts`, `epochRefresh`
(`legacy`, `keepWays`, `revive`, `partial`, `off`), `epochRefreshSeqs`, `corpusSelection`
(`hybrid`, `weighted`, `rank`, `uniform`), `repeatMutation`, `freshShareCap`, `foundryHooks`
(`default`, `never`, `always`), and `shareWeight` (`maxPlusOne`, `median`). Keys omitted
under `feedback:` inherit the version 5.0 defaults from `contractInteractions` and `fairCorpus`;
keys that are given go before these two. One line at the start of the log has all of them, and the
`mutConsts` that are in use: `explicit` from the config, `raised` from `[1, 1, 1, 1]` to
`[1, 1, 1, 75]` by `repeatMutation`, or `default`.

What all kinds share with every setting:

- The corpus on disk. All kinds load it at the start and write to the same folder.
  The foundry workers replay the start corpus together, each file once.
- New coverage, in the reports. A sequence of a foundry worker is written to a file if
  it covers what no worker but the medusish ones covered before. The other kinds each go
  by what is new to them.
- Tests. A failure belongs to the first worker that finds it. The log names the
  kind: `(foundry worker, new sequence)`.

Foundry workers give each other what gets into their own corpus only with
`foundrySharesFinds: true`.

### Failures

hevm has the last word about every failure, but it can be fifty times slower than
evm2, and a sequence that began at a saved state can have five times `seqLen` calls.
So all but echidna workers go on, and two threads beside them do this work:

1. evm2 finds a failure. The log says `Test ... fails in evm2, hevm checks the 280 calls`,
   and the sequence lies in the folder `waiting` of the corpus folder.
2. hevm runs it. If it fails there too, the test counts as failed, and the usual line
   `falsified!` comes. If not, it goes to `unconfirmed` (see docs/cluster.md), and
   the test stays open. Either way the file in `waiting` goes away.
3. The sequence is made shorter: first without the calls that revert, then without
   groups of calls, then without single ones, and at last with smaller arguments. The
   attempts, up to `shrinkLimit`, run in evm2. hevm runs the result, and only a
   result that fails there replaces the sequence before.

`hevm has to confirm: 2` in the status line says how many failures wait. When the
time or test limit is up, the workers stop fuzzing and help with both. First hevm runs all
failures that wait, two at a time and however long that takes. Then the workers make the
sequences shorter, each that of another failure, for `shrinkTimeout` seconds at most (120, and 0
or null is no limit). That time begins for all when the last worker has stopped fuzzing. One that
stops earlier helps for as long and then leaves, without an end for the others. After the deadline
each failed test keeps the last sequence that hevm confirmed, and the report says `Shortening
deadline reached: partially shortened (3/5)`: three of five were done. The JSON output has
`"shrinkTimedOut": true`, `"shortened": 3` and `"failedTotal": 5` then.

What still waits for hevm when the campaign is stopped by hand stays in `waiting`, and the next
start runs it again. The report says `Unconfirmed evm2 failures waiting for hevm: 2`, the JSON
output has `"pendingConfirmations": 2`, and the exit code is 1, as for a failed test.

Echidna workers shorten their own failures, for as long after the time limit. If that was not
enough, the log says `Shortening deadline reached (shrinkTimeout)`, and the test `shrinking 37/5000`.

`Unconfirmed engine disagreements: 7` in the report, and `unconfirmed` in the JSON output, count
how often hevm did not confirm what evm2 found, or a call or sequence ended differently. One
failure can count many times, because it is found again after every later call of a sequence.
The folder `unconfirmed` has the same sequence only once.

## What foundry workers call

The entry points of the suite, like echidna workers: the public functions of the
tested contract, or of all contracts with `allContracts`. A list with
`filterBlacklist: false` is taken as it is. Without one they leave out `setUp`, the
getters of forge-std, and functions `test*` and `table*`. Functions `invariant_*`
without arguments are not called but asked after each call. The first lines of the
log name what is left out and what is asked.

What an asked function writes is thrown away, as in `forge`. A check that remembers
its last value inside such a function, to compare the next one with it, can never fail
this way: it needs an echidna worker, which calls the function as a transaction, or the
value has to be written by a handler. The log names the functions that can write.

## Settings

| Key | Default | |
|---|---|---|
| `callTestFunctions` | `false` | `true` for a suite that has its handlers under names like `testDeposit` |
| `foundryCallsViews` | `null` | views are called only when there are no echidna workers. `false`: never, as in `forge` |
| `foundryCheckInterval` | `1` | every how many calls the invariants are asked. `0`: only at the end of a sequence |
| `foundryInvariantReverts` | `false` | `true`: an invariant that reverts has failed, as in `forge` |
| `foundryLiteralsFrom` | `[]` | more folders or files whose numbers, strings and constants become arguments, see below |
| `foundrySavedStates` | `0.5` | begin sequences at saved states. They can be five times `seqLen` long then. `true`: all foundry workers do it, as in `forge`. `false`: always after `setUp`. A number: only so many of the foundry workers do it. A share like `0.5`: that part of them, rounded up, whatever the number of workers |
| `foundryMaxFuzzDictionaryValues` | `null` | how many values each foundry worker remembers. `null`: the 9,830,400 of `forge`, which it calls `max_fuzz_dictionary_values`. `max`: no limit |
| `foundryMaxFuzzDictionaryAddresses` | `null` | how many addresses, in `forge` 15,728,640 |
| `foundryMaxFuzzDictionaryLiterals` | `null` | how many literals of the source, in `forge` 6,553,600 |
| `foundrySharesFinds` | `false` | the foundry workers work apart, as the workers of an invariant test in `forge`. `true`: each gets the sequences that the others keep. All of them get the whole start corpus either way |
| `foundryKeepsTimeOfReverts` | `true` | the time that a call sets with `vm.warp` or `vm.roll` stays when it reverts, as in `forge`. The next call waits so much longer, which hevm can confirm. The invariants are asked at the new time already, and a sequence that fails there ends with a wait. `false`: time goes back with the call |
| `foundryRuns` | `fast` | where the calls run, see below. `step`: one by one. `both`: both ways, compared |

To compare a foundry worker with `forge` itself, give both the same length of a
sequence and the same limits for waits, and use `cores: [foundry]`,
`foundryCallsViews: false`, `foundryInvariantReverts: true` and
`callTestFunctions: true`.

## Whole runs in Rust

Most sequences find nothing: no new coverage and no failure. A foundry worker plays
these in Rust from the first call to the last and Echidna gets only sums, because to
hand each call over takes longer than a cheap call runs. A sequence with anything to
look at is played again call by call, like the sequences of other workers, and only
that decides about tests, coverage, the corpus and breaks. So the results are those
of `foundryRuns: step`, which plays all of them call by call.

Everything is played call by call while there is a test that Rust cannot judge
(properties, optimization, integer overflow, selfdestruct, the tests of Foundry
mode), with `allEvents`, without coverage, and with
another engine than evm2. So is the start corpus. Otherwise each worker measures what
a call costs it on both ways and takes the cheaper one: when most sequences would come
back, or when the calls themselves take long, that can be the one without Rust.

If you doubt a result, run once with `foundryRuns: step`. `foundryRuns: both` plays
every sequence both ways and compares calls, gas, state, line hits and logical
coverage. A line with `DIFFERENT` in the log is a mistake in Echidna; please report
it. When a sequence ends differently as it is played again, the log says so with
every setting, and the sequence is kept in the folder `unconfirmed`.

## What each kind did

At the end there is a line for each kind, with its calls and the tests that it
failed first. With `cores` in the config the corpus folder also gets
`logical_coverage_by_core.json`: under the name of each kind what
`logical_coverage.json` has for all workers together, so calls, successes, reasons
of reverts and arguments of every function.

Then come the failed tests with the kinds that found each by themselves. A test is over
when the first worker found its failure, but the other kinds look on until they have met it
too. That costs no run in hevm, and nobody shortens these failures:

```
Found by: withdraw(uint256): foundry after 5210 calls of a worker, echidna after 80112 calls of a worker
Failures found by: only echidna 2, only foundry 1, several 14 (cross-sharing active)
```

`(cross-sharing active)` stands there when the kinds learned from each other, so "only foundry"
does not mean that foundry workers alone would have found it. That is so when `interactionNovelty`
is on for two kinds besides foundry or for foundry workers that `foundryHooks` lets take part, and
when `crossShareCoverage` or `swarmOnBreak` is on beside `-deep` workers.

With `-deep` workers the first line also says who left the state at which the
sequence of the failure began, as in `echidna-deep after 71185 calls of a worker, from a
state of foundry`. The line `Began at states:` counts for each kind how many sequences began
at states of each kind, and how many of these found new coverage.

The status line has the numbers of the cores while the run goes on:

```
foundry cores: 4/4 work, runs 1050 (970 from 260 saved states), calls 108243, sequences 1429 (1 favored)
```

`4/4 work` counts the workers whose core still chooses calls. `sequences` is the
corpus of the cores, which is not the number of files.

## Numbers and strings of the sources

Foundry workers use what stands in the files that `forge test --match-contract`
compiles for the tested contract, however the project was built: the folder `src`
of the active profile, the tested contract, files in the folder `test` with a
contract that has no tests (but none that ends with `.t.sol`), and what all of
these import from the two folders. Numbers of unrelated unit tests would only
make the useful ones rarer. The log names the count, the folders and how many
files were left out. A protocol that lies in neither folder needs
`foundryLiteralsFrom: ["contracts"]`.

Echidna workers get the same numbers and strings, each number with its three
neighbours on both sides. Slither gives them too, but many campaigns run without it.
So the key `sourceNumbers` is `null` by default: they are used when `cores` names
several kinds and Slither gave none. `true` uses them always, also without a `cores`
line, `false` never. Sums and products of numbers are worked out, like `10 ** 18` or
`1_000_000e18`, but not names: of `X * 2` only `2` counts, and the value of the
constant `X` where it is declared.

## Small steps

One number in ten that an echidna worker uses is changed first, by anything from 0 to
the number itself. A check that fails only just above a balance is hardly ever met that
way: the worker has the balance in its dictionary, but not the balance plus 9. With
`smallSteps: true`, the default, every second change is a small one, by 1 to 2^k for a
random k up to 32. `false` switches it off. It works without a `cores` line too.

## Which start for the sequences

`foundrySavedStates: true` is what `forge` does. The default is `0.5`, half of the
foundry workers, which is better for long runs, for clusters, and when a check stays
without a failure that you expect: the two starts find different things. On two suites (six workers, ten minutes, three seeds, failed checks
counted together) it was 57 without saved states, 62 with them in all workers and 63
with them in half of the workers. One check that needs a time far ahead fell only to
workers that begin after `setUp`, another only to workers that begin at saved states.

## The same campaign again

```yaml
deterministic: true
seed: 42
```

With several workers the same `seed` does not give the same campaign twice: what one worker finds
changes what the others do, and when that happens depends on the machine. `deterministic: true`
(default `false`) makes two runs with the same seed, config and contracts the same, to follow up a
find or to compare two settings. It is slower, and meant for that and not for long campaigns:

- One worker. So only the first kind in `cores` runs, `echidna-deep` if the key is not given; name
  another one with `cores: [medusish-deep]`.
- hevm confirms failures, and the worker shortens them, before it goes on. No threads run beside it.
- No rule goes by the clock. The pool of states is refreshed after `epochRefreshSeqs` sequences that
  found nothing, 2000 if the key is not given or `null`. That is far more often than the 15 minutes of
  other campaigns.
- Pruning is off. The corpus of a medusish worker is not pruned after a number of sequences instead,
  but never. So with the same seed a medusish worker does not do what it does in a normal campaign.

Echidna does not start when the config, the command line or the environment has something with which
two runs would differ:

| Refused | Why |
|---|---|
| `workers` other than 1, `symExec: true` | what workers find reaches the others at another time in each run |
| `foundry` in `cores` | the time that its runs take decides how the next ones are played |
| `timeout` | the campaign ends by the clock; use `testLimit` |
| a `cluster` | finds of other shards come over the network |
| `mcp` with `enabled: true` | somebody can change the campaign while it runs |
| `rpcUrl` without `rpcBlock` | the chain goes on between two runs |

In a deterministic campaign, `unexpectedErrorWindow` is ignored and `maxUnexpectedErrors` acts as a
total count so the stop does not depend on the speed of the machine (`0` still disables it).

Give a `seed`, or each run draws another one, and begin with the same corpus folder: a run also
replays what the one before it left there.

## Errors that nobody expected

After some errors a campaign can go on: a call that hevm fails to run counts as reverted, and a
failure that could not be made shorter keeps its sequence. Echidna counts them by their class. The log
has the first three of each and then the 10th, the 100th and so on, the status line says
`unexpected errors: 12`, and the report at the end `Unexpected errors: IOException (12)`.

When many come in a short time something is broken, and the results would be worth little. So the
campaign stops with a report and an error code:

| Key | Default | |
|---|---|---|
| `maxUnexpectedErrors` | `50` | so many within the window stop the campaign. `0`: none do |
| `unexpectedErrorWindow` | `60` | the window in seconds, from `1` to `86400`. It ends at the newest error, so errors that come now and then do not add up over the days |

A `MissedWake` error means a waiting shortening thread woke on its 30-second fallback timer and found
work that had not been announced; it is counted once per missed wakeup and points to a bug in Echidna.

The window does not depend on how fast the suite is. In a fast one a single handler with which hevm
always has an error can reach the limit, and so can the replay of an old corpus at the start. Look at
the log first, and then set a higher number or `0`.

## Memory

What the Rust library and hevm take from the C library is not part of the Haskell
heap, so `+RTS -M` does not limit it.

**Static Linux release binaries (musl):** the `evm2` Rust engine uses `mimalloc`
as its Rust allocator (with C override disabled, so GHC's RTS and C libraries
continue to use musl). This avoids musl `mallocng`'s cross-core `mmap`/`munmap`
TLB shootdowns and lock contention under multi-worker fuzzing. If memory is tight,
`mimalloc` purge behavior can be tuned with standard environment variables such
as `MIMALLOC_PURGE_DELAY` (milliseconds before returning unused segments to the
OS).

**Dynamic Linux builds (glibc):** glibc gives threads memory arenas of their own,
which it does not return aggressively. In a large suite with 8 workers and about
300 calls per second, setting `MALLOC_ARENA_MAX=2` halved RSS (1.1 GB to 0.5 GB)
at the same speed, at the cost of lock contention in very fast suites:

| `MALLOC_ARENA_MAX` | 1 | 2 | 4 | 8 | not set |
|---|---|---|---|---|---|
| calls per second | 32,000 | 52,000 | 63,000 | 73,000 | 80,000 |

So set `MALLOC_ARENA_MAX` only on glibc builds where memory is short and calls
are slow. For the shards of a cluster it is `arenas=2` in the pool file.
