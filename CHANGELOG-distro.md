# distro-echidna

Echidna that fuzzes one suite on many hosts. Each release is an Echidna version
plus the features below; `4.5.2.1` is the first distro build on Echidna 4.5.2.
Without a `cluster` section or a `--cluster-...` option it fuzzes like that
Echidna. Everything is described in [docs/cluster.md](docs/cluster.md).

## Unreleased

### Added

* `maxUnexpectedErrors` (default `50`) and `unexpectedErrorWindow` (default `60` seconds) in the config: so many errors that nobody expected within that time stop the campaign. `maxUnexpectedErrors: 0` never does. See [docs/cores.md](docs/cores.md)
* The status line has the number of errors that nobody expected, if there were any

### Changed

* A long campaign no longer stops after 100 unexpected errors in all, only when many come in a short time. With `deterministic: true` they never stop it
* The GHC flags `-fspecialize-aggressively` and `-fexpose-all-unfoldings` are global again, as before 5.0. Setting them only in single modules saved no build time in the measurements, and the list of modules had to be kept right by hand
* The test suite is built with `-threaded` and runs on two capabilities, as the programs do on theirs. One test still runs after another
* The release workflow has the input `full_matrix`, which builds all four platforms without a tag
* Every change of a test wakes the threads that wait for something to confirm or shorten. They no longer look again every 2 seconds. They still do after 30, and what such a look finds counts as an unexpected error, `MissedWake`

## 5.0

Released as Echidna 5.0, see [CHANGELOG.md](CHANGELOG.md).

### Added

* A fuzz worker that crashes starts again, with what it had counted so far. **It goes on with a new seed**, because the same choices could lead to the same crash: after a restart the same `seed` does not repeat the campaign. Each worker has a budget of restarts that fills again with time, so a long campaign does not use it up. The campaign stops with an error when half of the fuzz workers are dead, or all of one kind in `cores`. The status line and the JSON output have the number of restarts
* `echidna --evm2-selftest` shows that a panic of the evm2 engine is caught in this very program. The release workflow runs it on the program of every platform before the upload
* A workflow, `distro-ci.yml`, runs the Rust tests and compares the copied files with Foundry, for pull requests and before every release, with the Rust version of the release builds
* `stored: {inStructs: true}` lets `-deep` workers put the numbers that they remember from the storage also into fields of structs, into arrays inside them, and into arrays with a length of their own. It is off by default, until it has been measured. See [docs/cores.md](docs/cores.md)
* `stored: {byWriteKind: true}` tells numbers that were overwritten in place from new entries, such as elements of lists that only grow. New entries get a fifth of the 200 numbers that `-deep` workers remember, and no place among the 512 slots whose lowest and highest values count as new. Off by default too. `ECHIDNA_STORED_STATS=1` in the environment adds two lines about stored numbers to the report at the end
* `feedback:` in the config lets each rule that `contractInteractions` and `fairCorpus` switched on be set by itself (`storageExtrema`, `interactionNovelty`, `crossShareCoverage`, `swarmOnBreak`, `frontierStarts`, `epochRefresh`, `epochRefreshSeqs`, `corpusSelection`, `repeatMutation`, `freshShareCap`, `foundryHooks`, `shareWeight`), and prints a one-line summary at campaign start, with the `mutConsts` in use. All defaults match version 5.0; explicit `mutConsts` in a config file are no longer overwritten
* `deterministic: true` in the config makes a campaign that the same `seed` repeats: one worker, which confirms and shortens its failures itself, no rule that goes by the clock, and no pruning. Other numbers of workers, `foundry` workers, `symExec`, `timeout`, a cluster, MCP, and an `rpcUrl` without `rpcBlock` are refused with it, also from the command line. Off by default. See [docs/cores.md](docs/cores.md)
* Echidna and the evm2 library compare the version of the format in which they talk, once at the start and in `echidna --evm2-selftest`. A library of another version is refused with one message. The tests of both sides check the format against one file of words, `tests/solidity/basic/evm2-wire-golden.txt`
* Errors that nobody expected, and after which a campaign goes on, are counted by their class. The log has the first ones of each, and the report at the end a line `Unexpected errors: ...`. After 100 of them the campaign stops with a report and an error code. Calls that hevm cannot run do not count
* `shrinkTimeout` in the config (default `120` seconds, `0` or `null` for no limit) bounds shortening once the last worker has stopped fuzzing. Idle workers now help shorten remaining failures in parallel, each with an evm2 machine of its own; failures that wait for hevm are always confirmed first, without a limit. If the deadline is reached, each failed test keeps its last hevm-confirmed sequence and the report prints `Shortening deadline reached: partially shortened (N/M)`
* Echidna ends with exit code 1, and the report and the JSON output (`pendingConfirmations`) say so, when it is stopped before hevm could look at a failure of evm2. Before, such a campaign looked as if nothing had failed
* Final reports include `Unconfirmed engine disagreements: N` when `evm2` and `hevm` disagreed, the JSON output always has the field `unconfirmed` and, after the deadline, `shrinkTimedOut`, `shortened` and `failedTotal`, and `Failures found by:` notes `(cross-sharing active)` when cross-core sharing is enabled. See [docs/cores.md](docs/cores.md)

### Changed

* The corpus of each kind of worker is a balanced tree with the sums of the weights and an index of where its sequences began. Choosing an entry, and finding those that began at the same state, no longer takes longer in proportion to the size of the corpus. Each entry is chosen with the same probability as before, but by other draws, so **a `seed` gives another campaign than it did in earlier builds**
* What the engines disagree on, calls that hevm cannot run, and errors of the MCP event log are events of the campaign now. Before, they went straight to stderr, past the interactive UI and the MCP server
* Accounts that a call in `evm2` changed come in the order of their addresses. Before, it was that of a hash set, so the addresses and stored numbers that workers remember could differ between two runs with the same `seed`
* Storage writes from `evm2` are now emitted in deterministic ascending slot-key order, applied with a single map union per contract, and FFI requests reuse a per-worker pinned buffer. Note: deterministic slot ordering replaces `HashMap` iteration order for stored-number and storage-extrema feedback on multi-write calls
* The line `[EpochRefresh #N]`, when the pool of states is refreshed, is an event of the campaign like the other lines of the log, and no longer goes straight to stderr
* Stored-number pooling (`noteStoredPool`) uses fewer temporary sets and `bitBucket` uses leading-zero bit counts instead of `Integer` division
* Confirmation and shortening threads wait via STM `retry` instead of polling every 100 ms, and Foundry's shared replay queue (`Exchange.done`) compacts entries once all workers have read them while retaining start-corpus edges for restarted workers (replayed sequences imported after startup are not retained after all workers read them)
* Aggressive GHC specialization and unfolding flags (`-fspecialize-aggressively -fexpose-all-unfoldings`) are now scoped to the hot fuzzing modules rather than applied globally, lowering compiler memory usage without throughput loss

### Fixed

* The cheatcodes of forge-std's checks with a message, `assertApproxEqRel` and comparisons of `bytes`, with both engines. A failure of such a check was missed before, see CHANGELOG.md
* A campaign with `foundry` workers could end with a heap overflow when it was started again with a large corpus. Each of these workers kept every start file in memory until it had read the last one. A file is now freed as soon as it is read
* Calls that stand in several start files are kept in memory once. `echidna-deep` and `medusish-deep` workers save their sequences with the whole way from `setUp`, up to five times `seqLen` calls, so most calls of their corpus repeat
* Waits for an RPC are counted for each campaign and no longer for the whole process
* A panic in the evm2 engine outside of a call no longer ends the process. Every C function of the library catches it now, not only the one that runs calls, and `panic = "unwind"` stands explicitly in the release profile. Echidna is told apart whether a machine panicked and was replaced, is dead, or is used by two threads at once, and functions that gave no answer before say whether they worked
* States in the pool of the `-deep` workers never get a number twice. Before, the numbers began again at each refresh after 15 minutes without progress, and a sequence could go on from an unrelated state
* The 15 minutes until that refresh no longer depend on the clock of the system being set. The log line says now that the ways to where the sequences of the corpus began are cleared
* The driver of `foundry-core` builds again, with `Base::new`, so its tests run
* A call that hevm runs, such as a wait, no longer counts as one that wrote what the last call in evm2 did. At the start of a sequence a `-deep` worker could remember values of the sequence before
* Shrinking changes each element of an array by a chance of its own, as it did for the fields of a struct. Before, all elements became smaller at once, so a number that the failure needs kept the others large

## 4.5.2.3

* Default `maxTimeDelay` to 2147483648 (~68 years) when omitted from config, using a 75/25 short-plus-log-scale delay distribution so long-horizon compounding bugs are reachable while preserving short-horizon epoch timing and respecting explicit `maxTimeDelay` settings
* Default `cores` to `[echidna-deep, medusish-deep, foundry]` when `engine: evm2`, `coverage: true`, and `allEvents: false` (set `cores: []` for single-core echidna), and default `foundrySavedStates` to `0.5`
* Storage extremum feedback (per-slot log2 min/max buckets), in-place `RepeatCall` mutation (2-8x consecutive repeats), two-lane diverse frontier launchpad in `StartPool`, and 15-minute soft stagnation basin refresh (preserving corpus, coverage, and dictionaries)
* Active contract & interaction tracking (`activeContracts: true`, `contractInteractions: true`, `smallSteps: true`, `knownAddresses: true` by default), 200-entry stored-value pool with scalar and small fixed-array injection, and automatic `~/.foundry/bin/forge` discovery for source literals when `forge` is not on `PATH`
### Added

* `cores` in the config gives some fuzz workers another way to choose their calls. With `cores: [echidna, foundry]` every second one is a foundry worker: the code of Foundry's invariant fuzzer chooses its calls, and Echidna runs, checks, shrinks and saves them. It needs `engine: evm2`. See [docs/cores.md](docs/cores.md)
* `medusish` is one more kind for `cores`: these workers choose, mutate and keep calls by the rules of Medusa, with a corpus, a dictionary and a coverage of their own. `cores: [echidna, medusish, foundry]` runs all three in one program. See [docs/cores.md](docs/cores.md)
* With `cores` in the config the corpus folder also gets `logical_coverage_by_core.json`: what `logical_coverage.json` has for all workers together, for each kind of worker
* Foundry workers leave out the functions that `forge` does not call either: `setUp` and the getters of forge-std's `Test`. Functions `test*` and `table*` are left out too, unless `callTestFunctions` is true: the handlers of a suite are its entry points. Beside echidna workers they also leave out views. A list of functions with `filterBlacklist: false` wins: they call what it has and nothing else. `foundryCallsViews: false` leaves these out without echidna workers too, which is the list of `forge`. The log names them all, and the functions that are asked after the calls
* Foundry workers call the functions `invariant_*` without arguments after every call, as `forge` does, and report one that fails an assertion with the calls before it. They keep nothing of these calls, and the counters and the coverage leave them out. With `foundryInvariantReverts: true` any other revert of such a function is a failure too, as in Foundry, and the report says that the invariant reverted and with what; it never holds for other functions. In a test contract of Foundry (with `IS_TEST`) these are all functions `invariant*` and `statefulFuzz*`; elsewhere `invariantWithdrawAll` is a function like any other. `foundryCheckInterval` is Foundry's `check_interval`, also 1 when it is not given. What such a function writes is thrown away; the log names those that can write
* Foundry workers begin part of their sequences at states that earlier ones left, as `forge` does, so they reach states deeper than `seqLen` calls. What is kept, checked, shrunk or reported is always the whole sequence from the state after `setUp`: it can have five times `seqLen` calls. `foundrySavedStates: false` switches it off, and a number, or a share like `0.5`, lets only so many of the foundry workers do it
* Every foundry worker gets the whole start corpus. After that they work apart, as in `forge`; with `foundrySharesFinds: true` each gets the sequences that the others keep
* Foundry workers use as arguments the numbers, strings and constant expressions (`type(uint24).max`, `2 ** 32 - 1`, `uint8(7)`, addresses) of the source files that `forge` uses: those in the folder `src` of the active profile, those in the folder `test` without the tests that the tested contract does not import, and those beside the tested contract when it lies elsewhere. It makes no difference whether the project was built in full. `foundryLiteralsFrom` adds folders or files. Without a `foundry.toml` that `forge` can read they use all files but those in `lib`, `node_modules` and `script`. The log says how many there are and from which folders files were left out. The launcher of a cluster asks `forge` once for all shards, so it needs the environment of the build (`FOUNDRY_PROFILE`, `FOUNDRY_CONFIG`)
* Foundry workers give an argument that is an enum only values that the enum has, as `forge` does
* The cheatcodes `getBlockTimestamp()` and `getBlockNumber()`, with both engines. A compiler may read `block.timestamp` again where a saved copy stands, so a handler that sets the clock and puts it back needs them
* The time and block that a call sets with `vm.warp` or `vm.roll` stay when it reverts, as in `forge`, for the next call of a foundry worker and for the invariants asked before it. They become part of its waits, so a sequence can have waits longer than `maxTimeDelay` and `maxBlockDelay`. `foundryKeepsTimeOfReverts: false` switches it off
* Foundry workers go on while hevm confirms a failure that they found and while its sequence is made shorter: two threads beside them do that, the attempts to shorten run in evm2, and hevm runs the result. A sequence that hevm has not seen yet lies in the folder `waiting` of the corpus folder, and the next start runs it again. See docs/cores.md
* `arenas=N` for a host in the pool file sets `MALLOC_ARENA_MAX` of its shard: less memory in slow suites, but fewer calls per second in fast ones, see docs/cores.md
* The status line tells how many runs of foundry workers began at a saved state: `runs 1133 (900 from 160 saved states)`
* With several kinds of workers (`cores`), the log lines about a failed test, a better value and new coverage end with the kind of the worker and with what it ran, a new sequence or a file of the start corpus: `(foundry worker, replaying coverage/123.txt)`. `--cluster-status`, `get_break` and the log of the hub say the same about the first report of a break
* A sequence whose failure hevm does not confirm is no longer thrown away. It is kept in the folder `unconfirmed` of the corpus folder, with a note that names the test, what each engine says and the first call that ends differently. So is every sequence that `engineCheck` finds `DIFFERENT`, and a break that fails for another reason in hevm. The folder is never loaded. See "Failures that only one engine sees" in [docs/cluster.md](docs/cluster.md)
* `foundryMaxFuzzDictionaryValues`, `foundryMaxFuzzDictionaryAddresses` and `foundryMaxFuzzDictionaryLiterals`: how much each foundry worker remembers. The defaults are those of Foundry
* Foundry workers play most of their sequences in Rust from the first call to the last. Only one with new coverage or a possible failure, or that evm2 cannot run, is played again call by call, and that one decides. Suites with cheap calls run up to twice as many. The results are those of `foundryRuns: step`, which plays all sequences call by call; `foundryRuns: both` compares the two ways. The totals at the end of the log count which sequences were played again and why
* `echidna-deep` and `medusish-deep` in `cores` are echidna and medusish workers whose sequences can begin at states that kept sequences of all workers left, so they get further than `seqLen` calls from `setUp`. For example `cores: [echidna-deep, medusish-deep, foundry]`. `fromSetUp` is the share of their sequences that begin after `setUp` all the same, half by default. In a cluster the ends of sequences from other shards are such states too. See [docs/cores.md](docs/cores.md)
* With several kinds of workers (`cores`) and without Slither, echidna workers have the numbers and strings of the sources in their dictionary. `sourceNumbers: true` or `false` decides it for every campaign, see docs/cores.md
* `smallSteps: true` lets echidna workers also change numbers by a little, 1 to 2^32, to meet checks that fail just above a known value. See docs/cores.md
* With several kinds of workers (`cores`), the end of the log says for each failed test which kinds found it by themselves, and how many only one kind found

### Fixed

* A project whose build has the syntax trees of solc starts faster: the export of crytic-compile is decoded once and not three times
* Calls cost less outside the EVM, about a tenth on suites with small calls: hevm reads and writes arguments in whole words, and the texts for the logical coverage are made once per sequence
* hevm runs calls to the precompiled contracts 0x0a to 0x11 (blobs and BLS12-381), with the code that evm2 has for them, also with `engine: hevm`. Before, such a call ended the worker or counted as reverted, and no failure behind one could be confirmed. They cost as much as in evm2 now. A build without evm2 still cannot run them: there the call counts as reverted, as in the next line
* A call that hevm cannot run no longer ends the worker, of any kind and with both engines. It counts as reverted. The log tells it at the 1st, 10th, 100th... time and the status line has their number: `calls hevm cannot run`. A failure that hevm cannot confirm for that reason is kept in the folder `unconfirmed`. In the constructor and `setUp` it is an error as before
* A coverage report at the end that does not fit into the memory is left out with a message, and the program goes on. Before, it ended there. The corpus is saved before the reports
* The status line says how often a worker had to wait because no RPC answered: `waits because no RPC answered`. Such a call does not count as reverted, the worker asks until it has an answer, and each wait is in the log
* A worker that ended with an error is named at the end of the status line, with the error: `DEAD WORKERS: 3 (...)`. `--cluster-status` shows it beside the state of the shard
* A failure that only hevm sees is reported with evm2 too, when the sequence is one of those that run in hevm as well. Before, it was at most a line about the difference
* An error of hevm while it confirms a failure no longer ends the worker: the failure counts as not confirmed, the sequence is kept, and the worker goes on
* No part of an RPC address is shown in warnings and errors. Before, the warning about a retry had the host, and the user and key in front of it
* A property or optimization test that fails in evm2 before any call is confirmed in hevm too. Before, it was reported although hevm did not see it, or with the value of evm2
* With evm2, an inner call that stops in the middle of a block of code, for example because it runs out of gas, is marked and counted up to the instruction that fails, as with hevm. Before, the whole block was left out: lines that are only reached that way were missing from the coverage, `coverageHitCounts` was too low there, and a block that had run to its end earlier in the same call was lost with it. On a suite where a mock burns the gas of its caller, 11 of 100 calls had such a call inside
* Most of these stops are seen where they happen. For the others the call runs a second time, and the totals at the end of the log count them: `calls run twice`
* Clones made by ClonesWithImmutableArgs are one contract in the coverage for each implementation, with both engines. A clone has its data behind its code and so a code hash of its own: every new clone was a new contract with 7 new instructions, its call went to the corpus as new coverage, and a suite that makes clones got slower with every one
* A contract that is made with constructor arguments is one contract in the coverage with all of them, with both engines, also when the build does not know its source. Before, every new set of arguments was a new contract there with all its creation code: on a small suite that makes two contracts without a source in most calls, 3,000 calls were 784 contracts and 123 sequences in the corpus, now 6 and 5. It needs the metadata that solc (0.5.9 or newer) and Solar write behind the code, with the hash of the sources. With `bytecode_hash = "none"`, and in other languages, a contract that the build does not know still counts once for each set of arguments, because nothing tells the arguments from the code
* Code that only runs deeper than 64 calls is counted with evm2 too, and code that starts with `JUMPDEST` no longer counts its first block twice

## 4.5.2.2

### Fuzz in evm2

Shards run their calls in evm2, a fast EVM written in Rust, instead of hevm.
Nothing has to be set, `engine: hevm` in a config file switches back. See "The
engine" in [docs/cluster.md](docs/cluster.md).

* hevm still decides: it confirms every new break, and proves every shared sequence and the points it reaches
* `coverageHitCounts` works with evm2 too. A call frame that stops in the middle of a block of code, for example because an inner call ran out of gas, does not count that last block; the number of such frames is printed at the end
* Property and optimization tests are checked in evm2 too. Such a check leaves nothing behind, and a failure still counts only when hevm confirms it
* `vm.assume` and the `vm.assert*` checks of numbers, addresses, `bytes32` and `bool` run in evm2 as long as they hold. If one does not hold, hevm runs that call. The log names the cheatcodes that evm2 leaves to hevm
* The minimizer finds out in evm2 which call of a find reached what, and searches with evm2. Before, a shard with many finds never got to send any
* `gas/s` and `gas_used` are right with hevm too: the gas of an inner call was counted once for every level of calls around it. Old hevm figures are too high, on a suite with deep calls about three times. `engine: compare` also names functions whose gas differs
* `--cluster-status` shows the engine of each shard. Shards with different engines can share a hub
* Every 1000th sequence also runs in hevm, and a difference is printed (`engineCheck`)
* Set `shrinkLimit: 1`: shrinking still runs in hevm and holds up the worker
* With `--mcp true`, the line coverage is computed when somebody asks for it. Before, every find started it, which on a big suite took one core all the time. The first answer after a find is the one from before it

* All shards and the hub need this version. A shard that starts with the saved state of another build says so, and still tells the hub about breaks it had not sent. They were found on the other build, so replay them before you judge them

### Read a run with an agent

`--cluster-mcp RUN` is a read-only MCP server for all shards of a run: their
state, the breaks, and the calls that lead to a break. It opens no port and is
started through ssh, also for a run that is going on already.

### Fixed

* `--cluster-sync` no longer refuses a suite whose config files name handlers with struct arguments
* The coverage files at the end of a run no longer take many minutes on a big suite, where Echidna looked as if it hung: all formats 72 s, before 665 s. The files are the same. What takes longest, finding the lines that can run at all, is done once per run, also for the line coverage of the MCP server
* A long `setUp` no longer runs out of memory: with coverage on, every instruction kept 32 bytes until the call ended, which on a big suite was more than 9 GB. And the end of such a call no longer takes minutes in hevm, which searched a list of all touched accounts for each contract
* Echidna reads the sequences of an earlier corpus one by one when it replays them. Before, it held all of them decoded in memory, and a corpus of 14,000 sequences ended it before the first call

## 4.5.2.1

### Start a suite on many hosts with one command

`--cluster-configs PREFIX --cluster-pool FILE` starts one shard for every YAML
file with that prefix, each on a free host of its own.

* Compiles the suite once and copies the build and this Echidna to all hosts over ssh; the hosts need no compiler and no Echidna
* Takes only hosts that are idle and have enough memory and disk, and starts nothing if there are too few. `--cluster-dry-run` only shows the plan, `--cluster-claim-cmd` reserves hosts with your own command
* `--cluster-status` shows every shard, `--cluster-stop` stops them, collects their results and releases the hosts. The run goes on when the terminal is closed
* A missing shard is reported with the end of its log

### Shards share what they find

A shard that reaches new coverage sends the calls that lead there through a hub,
and the other shards continue from there with their own handlers.

* Each received sequence is mixed into a sequence of the shard's own corpus, whole and in order, used once and then dropped. It never enters the corpus by itself
* The hub only accepts shards with the same Echidna, build, chain, fork block and initial state
* A shard goes on fuzzing when the hub is away. One that cannot compute its initial state at the start, because the RPC does not answer, joins later
* `echidna-hub` runs a hub by hand, with TLS and a token, for shards that are not started by the launcher

### Only short sequences with a proof are shared

A new minimizer removes every call and wait the find does not need. It then
replays the full and the short sequence and shares the short one only if the
last call ends in the same result, data, logs and coverage.

* Runs in one background thread within `minimizerShare` of all calls (default 0.1)
* The newest finds go first, and a search ends after two minutes with the best sequence so far

### All breaks in one place

* Every failed assertion counts, also the later ones of a handler whose test is already over
* Breaks with the same handler and reason are one group, with its hits, shards, times, full sequence and a minimized one
* `--cluster-note` puts a note next to a group

### Change the suite while it runs

`--cluster-sync RUN` moves all shards to another commit of the suite. The new
build is prepared while the old one goes on, and nothing changes if it fails.

* Shards keep their corpus. Sequences shared before are proven again on the new build
* Known breaks are replayed and shown as open, changed or not reproduced. No group is dropped
* `--cluster-pin` protects a run from this

### Compare connected and separate shards

* `--cluster-isolated` starts the same shards without a hub and collects their breaks in the same way
* `points.jsonl` records when each shard reached which coverage, so the coverage of all shards together can be computed

### Suites on a fork

* An endpoint that refuses the key is left alone for an hour instead of 30 seconds
* An RPC fetch can be interrupted, and a time limit no longer counts as a failure of the endpoint
* RPC URLs in failover warnings no longer show the key
* Each contract of the fork is decoded once instead of for every sequence

### Memory and results

* The input of every keccak is no longer kept until the end of a call. A suite with a long `setUp` went from 8.6 GB to 2.6 GB with one worker
* The final report keeps the call count and the logical coverage of a campaign that ends while a break is being shrunk
* A call that emits `AssertionFailed` and then reverts is reported as a failed assertion again (from `main`)

### Other new options

`--reuse-build` reads an existing build instead of compiling, and
`--coverage-formats` overrides the config file.

### Platforms

Linux and macOS, each for x86-64 and ARM64. The archives contain `echidna` and
`echidna-hub`. The launcher and its hosts have to be x86-64 Linux; it has only
been used there.

### Known limits

* Sharing has not shown a clear gain in short runs. With 8 shards on one suite for 50 minutes, connected shards made 95% of the calls of separate ones and covered about 0.1% more instructions. Longer runs have not been compared
* `minimizerShare` counts calls, not time. A shard that makes only a few calls per second needs a long time before it can afford its first minimization, and shares late
