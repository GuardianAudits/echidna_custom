# CLAUDE.md

Guidance for Claude Code (claude.ai/code) and other agents that work in this repository.

## About this repository

Echidna 5.0, branch `distro-evm2`: a property-based fuzzer for Ethereum smart contracts that uses many
cores and, if wanted, many hosts. It has four parts:

- **Haskell Echidna** (`lib/`, `src/`): config, compilation, campaigns, corpus, shrinking, reports. It
  deploys with `hevm` and confirms failures there.
- **evm2 engine** (`evm2/`): a Rust static library that runs most calls, called over a C interface.
- **Foundry core** (`foundry-core/`): Foundry's invariant fuzzer, vendored at a pinned commit. It chooses
  the calls of `foundry` workers.
- **Cluster hub** (`echidna-hub`, `src/hub/`): shares proven sequences and breaks between shards.

User documentation: `docs/cores.md` (kinds of workers), `docs/cluster.md` (many hosts, the engine,
unconfirmed failures). Changes: `CHANGELOG.md` for releases, `CHANGELOG-distro.md` for the builds between.

This repository is public. Never put internal host names, private paths, client or audit names, or tokens
into code, docs, workflows or commit messages.

## Invariants of the architecture

Do not break these. If a task seems to need it, stop and ask.

1. **hevm is the judge.** A failure found in evm2 is reported only after hevm confirms it. What the engines
   disagree on is kept in the folder `unconfirmed/` of the corpus folder, never dropped. What evm2 cannot do
   exactly as hevm does, it refuses, and hevm runs that call. `engine: compare` runs every call in both and
   reports differences; `engineCheck` does so for a sample of the sequences.
2. **Cores are data.** `lib/Echidna/Types/Core.hs` has the kinds `Echidna`, `EchidnaDeep`, `Medusish`,
   `MedusishDeep` and `Foundry`, and `rulesOf` gives each a record of `Rules`. Add a behaviour as a field
   there, not as a test for the kind somewhere else. Rules taken from Medusa cite its file and lines at the
   commit named at the top of the module; keep the citations right.
3. **The hub is a pure state machine.** `step` in `lib/Echidna/Cluster/Hub/State.hs` takes an input and gives
   the new state and a list of effects, without IO. `Persist` effects are on disk before anything is sent.
   State that has to survive a restart changes only in `applyRecord`, so replaying the log rebuilds it.
4. **Vendored Foundry is pinned.** Files copied by `foundry-core/vendor.sh` change only through
   `foundry-core/patches/`, never by hand. `vendor.sh --check` has to pass, and every difference in behaviour
   from Foundry is listed in `foundry-core/UPSTREAM`.
5. **Heuristics earn their default.** A new rule for fuzzing or feedback becomes a default only with all of:
   (a) a config flag of its own, (b) unit tests, (c) an entry in the docs, (d) an A/B ablation that measures
   what it is worth. Until then it is off by default.

## Map

### Haskell: `lib/Echidna/`

| Module | What it does |
|---|---|
| `Config.hs`, `Types/Config.hs` | Parses the YAML config and sets defaults; `EConfig` and the shared `Env` |
| `Types/Core.hs` | Kinds of workers and their rules |
| `Types/Stored.hs` | Numbers remembered from the storage, and the lowest and highest values of slots, pure |
| `Types/SavedState.hs` | The pool of states at which `-deep` workers begin sequences |
| `Agent/Fuzzer.hs` | The loop of a fuzz worker: chooses the start, makes sequences |
| `Execution.hs` | Runs sequences, checks tests, updates coverage and corpus; corpus replay |
| `Feedback.hs` | What follows from a sequence: which kinds get it, states for the pool, refresh of the pool |
| `Exec.hs` | Runs one transaction, in hevm or through the chosen engine |
| `Evm2.hs` | Runs calls in evm2 and writes the changes back into the hevm `VM` |
| `Evm2/Words.hs`, `Evm2/Foreign.hs` | The 64-bit word format of the C interface; the foreign imports |
| `Evm2/Protocol.hs` | The version of that format and the codes of its answers |
| `Evm2/Precompiles.hs` | Gives hevm the precompiles that it lacks, from evm2 |
| `FoundryRuns.hs`, `FoundryBatch.hs` | Whole runs of `foundry` workers in Rust; what goes in and comes out |
| `HevmQueue.hs`, `Shorten.hs` | Failures that wait for hevm; the threads that confirm and shorten them |
| `Unconfirmed.hs` | Writes sequences on which the engines disagree, and where they part |
| `Errors.hs` | Counts errors that nobody expected, by class, and ends the campaign when there are too many |
| `UI.hs` | Starts the workers; interactive UI and status line |
| `MCP.hs` | MCP tools to inspect a running campaign |
| `Cluster/Hub/State.hs` | The decisions of the hub, pure |
| `Cluster/Hub/Server.hs` | The WebSocket server around them |
| `Cluster/Hub/Log.hs` | The append-only log of the hub |
| `Cluster/Launch.hs` | Starts a cluster on the hosts of a pool file |

Programs: `src/Main.hs` (`echidna`) and `src/hub/Main.hs` (`echidna-hub`).

### Rust engine: `evm2/src/`

| File | What it does |
|---|---|
| `lib.rs` | The machine: state in, one call, changes out |
| `ffi.rs` | C interface of the machine; `Reader` and `Writer` for words |
| `cheats.rs` | Cheatcodes, with the meaning that hevm gives them |
| `check.rs` | Asks tests after a call without leaving a trace in the state |
| `precompiles.rs` | Precompiles for hevm |
| `coverage.rs` | Coverage by blocks of straight code, and hit counts |
| `history.rs` | What is new by Medusa's rule |
| `cores.rs` | C interface of the Foundry core |
| `cores/runs.rs` | Whole runs of a `foundry` worker without a step to Haskell |
| `exchange.rs` | The start corpus and finds that `foundry` workers share |

### Vendored Foundry: `foundry-core/`

- `fuzz/`: Foundry's `foundry-evm-fuzz`, copied
- `shim/`: one crate in place of the other Foundry crates that `fuzz/` names
- `core/`: the interface and the loop that chooses calls; partly copied, partly rewritten beside Foundry
- `driver/`: the core with one machine and no Echidna, for tests and comparisons with `forge`
- `vendor.sh`, `patches/`, `UPSTREAM`: how the copy is made, our changes, commit and known differences

### Tests

- `src/test/Spec.hs` lists all groups, `src/test/Tests/` has them. They run inside `tests/solidity/`, so
  paths of contracts are relative to it.
- Rust tests stand beside the code, for example `evm2/src/cores/tests.rs`, `foundry-core/driver/src/tests.rs`.
- `.github/workflows/distro-ci.yml` runs the Rust tests and the vendor check, and `distro-release.yml` calls
  it before its builds. Neither runs the Haskell tests: run those yourself.

## Build and test

### Rust

Needs Rust 1.101.0, the version that `flake.nix` pins for release builds. CI reads it from there.

```bash
(cd evm2 && cargo test --locked)
(cd foundry-core && cargo test --locked)

# the library that Haskell links: evm2/target/release/libechidna_evm2.a
(cd evm2 && cargo rustc --release --lib --crate-type staticlib)
```

Prove that the copied files are Foundry's plus our patches. The checkout has to be at the commit that
`foundry-core/UPSTREAM` names:

```bash
./foundry-core/vendor.sh --check /path/to/foundry-at-upstream-commit
```

### Haskell

Work inside `nix develop`. It has the patched hevm (`nix/patches/`, applied in `flake.nix`), but no Rust.
`echidna.cabal` is generated and not in git. Never edit it: change `package.yaml` and run `hpack -f`.

```bash
hpack -f
cabal build
cabal test
cabal run echidna-testsuite -- -p Cluster      # one group of tests
cabal run echidna -- contract.sol --config config.yaml
```

Without the cabal flag `evm2` the program has only `engine: hevm`, and many tests that need evm2 pass without
checking anything. After any change to the engine or to workers, build the library as above and use the flag:

```bash
cabal test -f evm2 --extra-lib-dirs="$PWD/evm2/target/release"
```

Release programs: `nix build .#echidna-redistributable`, slow and with much memory. Profiling:

```bash
cabal --enable-profiling build
cabal --enable-profiling run echidna -- contract.sol +RTS -p -s
```

## Code style

### Haskell

GHC2021 with the extensions of `package.yaml`. `-Wall` is on. Lint with `hlint lib src`: CI does it only for `master`.

Imports stand in three groups with an empty line between them, each in alphabetical order:
system and third-party modules, then `EVM.*` from hevm, then `Echidna.*`.

```haskell
import Control.Monad (when)
import Data.Text (Text)

import EVM.Types (Addr)

import Echidna.ABI (genAbiCall)
import Echidna.Types.Campaign (CampaignConf)
```

Campaigns run for days: keep long-lived state strict, or its thunks fill the heap.

### Rust

- Edition 2024. `evm2/Cargo.toml` explicitly sets `panic = "unwind"` in `[profile.release]`: with `abort`,
  `catch_unwind` does nothing and one bad call ends the whole campaign.
- No panic may reach the edge of an `extern "C"` function, where it aborts the process. Every C entry point
  wraps its body in `ffi_guard`, `ffi_guard_with`, or `answer_of` (`evm2/src/ffi.rs`) and answers with a safe
  sentinel or error code that Haskell understands.
- The guards catch panics and nothing else. A stack overflow, an abort for lack of memory, and an abort inside
  a C dependency still end the process. Whether a panic unwinds also depends on the final link, which GHC
  makes: `echidna --evm2-selftest` shows it for a linked program, and the release workflow runs it on each one.
- A change to the words of the C interface needs the same change in `evm2/src/` and in `lib/Echidna/`, in one
  commit, and a higher number in `WIRE_VERSION` (`ffi.rs`), `wireVersion` (`Evm2/Protocol.hs`) and
  `tests/solidity/basic/evm2-wire-golden.txt`, whose words the tests of both sides check. Nothing checks the
  format at compile time; a library of another version is refused at the start.

The first word of an answer of `evm2_machine_call` and `evm2_core_call` says how it went:

| Code | Meaning |
|---|---|
| 0 | ok |
| 1 | an account of the live chain is missing: learn it and call again |
| 2 | a slot of the live chain is missing: the same |
| 3 | refused: evm2 cannot do this call as hevm does, so hevm runs it |
| 4 | evm2 panicked, and a new machine in the starting state took the place of the old one |
| 5 | the Foundry core failed, and a text says why |
| 6 | the machine is dead: it could not be replaced |
| 7 | two threads use one machine or core at once, a mistake of the caller |

Functions that only report a status answer 0 for ok and 1 for failed. In all functions of a machine or a core
0, 5, 6 and 7 mean the same, but some give 1 to 4 a meaning of their own, for example `evm2_core_runs`: read
the comment above the function.
