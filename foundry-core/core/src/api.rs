//! The contract of the Foundry core. Plain data only: no type of Foundry, of proptest or of the machine.
use alloy_primitives::{Address, B256, Bytes, I256, U256};

// ---- given once ----
#[derive(Clone, Debug)]
pub struct Start { pub state: State, pub build: Build, pub settings: Settings, pub seed: U256 }
/// Final state after setUp. Accounts sorted by address.
#[derive(Clone, Debug)]
pub struct State { pub accounts: Vec<Account> }
/// Storage sorted by key. Slots that were written and are zero belong to it: Foundry learns their keys.
#[derive(Clone, Debug)]
pub struct Account { pub address: Address, pub nonce: u64, pub balance: U256, pub code: Bytes, pub storage: Vec<(U256, U256)> }
#[derive(Clone, Debug)]
pub struct Build {
    pub targets: Vec<Target>,              // sorted by address
    pub senders: Vec<Address>,             // empty: senders come from the dictionary (Foundry's default)
    pub excluded_senders: Vec<Address>,    // the zero address is always excluded
    pub libraries: Vec<Address>,           // kept out of the dictionary
    pub literals: Literals,                // constants of the source; may be empty
    pub fixtures: Vec<Fixture>,            // may be empty
    pub enums: Vec<(String, usize)>,       // "Contract.Enum" or "Enum", and how many values it has; may be empty
}
#[derive(Clone, Debug)]
pub struct Target {
    pub address: Address,
    pub name: String,                      // "path/File.sol:Contract"
    pub abi_json: String,                  // as the compiler wrote it
    pub only: Vec<[u8; 4]>,                // empty: every state-changing function of the ABI
    pub never: Vec<[u8; 4]>,
    pub storage_layout_json: Option<String>, // None in version 1
}
/// Words per Solidity type name ("uint256", "address", "bytes4"), in source order.
#[derive(Clone, Debug)]
pub struct Literals { pub words: Vec<(String, Vec<B256>)>, pub strings: Vec<String>, pub bytes: Vec<Bytes> }
/// Foundry's `fixture_<name>`: the array, ABI-encoded, with its Solidity type name.
#[derive(Clone, Debug)]
pub struct Fixture { pub name: String, pub type_name: String, pub encoded: Bytes }

#[derive(Clone, Debug)]
pub struct Settings {
    pub worker: u32, pub workers: u32,
    pub depth: u32, pub min_depth: u32, pub random_depth: bool,
    pub dictionary_weight: u32, pub include_storage: bool, pub include_push_bytes: bool,
    pub max_addresses: usize, pub max_values: usize, pub max_literals: usize,
    pub corpus: bool,                      // false: Foundry without a corpus folder, fresh calls only
    pub corpus_min_mutations: usize, pub corpus_min_size: usize,
    pub random_sequence_weight: u32, pub payable_value_weight: u32,
    pub mutation_weights: [u32; 7],        // splice, repeat, interleave, prefix, suffix, abi, cmp
    pub compared_values: bool, pub saved_states: bool, pub inner_calls: bool,
    pub max_time_delay: Option<u32>, pub max_block_delay: Option<u32>, pub max_gas_price: Option<u64>,
    pub optimization: bool,
    pub foreign_calls: bool,               // take sequences with calls that the core could not make; Foundry: false
}
impl Settings { pub fn foundry(worker: u32, workers: u32) -> Settings { crate::settings::foundry(worker, workers) } }

// ---- per call ----
/// Foundry's BasicTxDetails: wait_seconds is its `warp`, wait_blocks its `roll`. None and Some(0) run alike but are kept apart.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Call { pub sender: Address, pub target: Address, pub calldata: Bytes, pub value: Option<U256>,
                  pub wait_seconds: Option<U256>, pub wait_blocks: Option<U256>, pub gas_price: Option<u64> }
/// How a run starts. `prefix` leads from the state after setUp to the start of the run; empty: from setUp.
/// A host that kept `saved_state` may restore it instead of running the prefix. Prefix calls are never told.
#[derive(Clone, Debug)]
pub struct RunStart { pub prefix: Vec<Call>, pub saved_state: Option<u32> }

/// What one call did. Vectors the core did not ask for (see Wants) stay empty.
#[derive(Clone, Debug)]
pub struct CallRecord {
    pub reverted: bool,
    pub rejected: bool,                    // ended in vm.assume: Foundry drops the call and asks again
    pub output: Bytes,
    pub logs: Vec<Log>,
    pub loaded: Vec<Loaded>,               // every account the call loaded, also read-only ones and those of reverted frames
    pub edges: Vec<Edge>,                  // Foundry's EdgeCovHit, any order
    pub compared: Vec<Compared>,           // Foundry's CmpOperands, in order of execution
    pub inner_calls: Vec<InnerCall>,       // Foundry's ObservedCall, in order of execution
    pub optimization_value: Option<I256>,
    /// The amount really paid, cut to the sender's balance; None: nothing. It takes the place of
    /// `Call::value` in the sequence, as in Foundry.
    pub sent_value: Option<U256>,
}
#[derive(Clone, Debug)]
pub struct Log { pub address: Address, pub topics: Vec<B256>, pub data: Bytes }
#[derive(Clone, Debug)]
pub struct Loaded { pub address: Address, pub exists: bool, pub code_hash: B256, pub new_code: Option<Bytes>, pub created: bool, pub slots: Vec<Slot> }
#[derive(Clone, Debug)]
pub struct Slot { pub key: U256, pub before: U256, pub after: U256 }   // before: value at the start of the call
#[derive(Clone, Debug)]
pub struct Edge { pub code_hash: B256, pub depth: Option<usize>, pub pc: usize, pub jump_dest: U256, pub count: u8 }
#[derive(Clone, Debug)]
pub struct Compared { pub op1: U256, pub op2: U256, pub pc: usize, pub address: Address, pub opcode: u8 }
#[derive(Clone, Debug)]
pub struct InnerCall { pub depth: u32, pub caller: Address, pub target: Address, pub calldata: Bytes, pub value: Option<U256> }

/// A run that is not kept: the call on the state before the call just told; no state, coverage or count stays.
/// Returns the compared values of that run, or None if it could not run.
pub trait Rerun { fn run_not_kept(&mut self, call: &Call) -> Option<Vec<Compared>>; }

#[derive(Clone, Debug)]
pub struct Wants { pub edges: bool, pub compared: bool, pub loaded: bool, pub inner_calls: bool }
#[derive(Clone, Debug)]
pub struct Told { pub new_coverage: bool, pub save_state: Option<u32>, pub drop_states: Vec<u32> }
/// A sequence that a worker ran, in the form in which another one takes it without running it. A clone
/// and the corpus entries made from it all hold the same calls: they are there once in the process.
#[derive(Clone, Debug, Default)]
pub struct Found {
    pub(crate) calls: crate::corpus::Calls, // from the state after setUp
    pub(crate) hints: crate::corpus::Hints, // what each call compared; of a run none, the first worker replays it
    pub edges: Vec<Edge>,                  // those that were new: of a run to the worker, of a file among the files
}
impl Found {
    /// A sequence of which nobody knows what its calls compared.
    pub fn new(calls: &[Call], edges: Vec<Edge>) -> Self {
        Self { calls: calls.iter().map(crate::call::to_foundry).collect(), hints: Default::default(), edges }
    }
    pub fn calls(&self) -> Vec<Call> { self.calls.iter().map(crate::call::from_foundry).collect() }
    /// Without what its calls compared, which can take megabytes. The calls are not copied.
    pub fn light(&self) -> Self { Self { calls: self.calls.clone(), hints: Default::default(), edges: self.edges.clone() } }
    pub fn is_light(&self) -> bool { self.hints.is_empty() }
}
#[derive(Clone, Debug)]
pub struct Stats { pub runs: u64, pub calls: u64, pub corpus: usize, pub favored: usize, pub edges: usize,
                   pub values: usize, pub addresses: usize, pub saved_states: usize }

pub struct Core { worker: crate::run::Worker }
impl Core {
    pub fn new(start: Start) -> Result<Core, String> { Ok(Core { worker: crate::run::Worker::new(start)? }) }
    pub fn wants(&self) -> Wants { self.worker.wants() }
    pub fn begin_run(&mut self) -> RunStart { self.worker.begin_run() }
    /// None: the run has reached its depth. Exactly one `tell` between two `next_call`.
    pub fn next_call(&mut self) -> Option<Call> { self.worker.next_call() }
    pub fn tell(&mut self, record: &CallRecord, again: &mut dyn Rerun) -> Told { self.worker.tell(record, again) }
    /// The host may end a run early (failed test). `completed = false`: cancelled, nothing is credited or kept.
    /// Returns the sequences this run added to the corpus (export), each from the state after setUp.
    pub fn end_run(&mut self, completed: bool) -> Vec<Vec<Call>> { self.worker.end_run(completed) }
    /// The sequence is replayed as one of the next runs and kept only if it brings new coverage.
    pub fn import(&mut self, sequence: Vec<Call>) { self.worker.import(sequence) }
    /// What the last run left in the corpus, once: the sequence that `end_run` gave, for other workers.
    pub fn last_find(&mut self) -> Option<Found> { self.worker.last_find() }

    // Foundry reads its corpus folder before the first run: each file is replayed once, for all workers.
    // Between two runs: `replay_call` for each call of a file, `end_replay`, then `add` in every worker.
    /// Whether the core could have made every call, or with `Settings::foreign_calls` at least one of them.
    /// Foundry leaves out other files.
    pub fn takes(&self, sequence: &[Call]) -> bool { self.worker.takes(sequence) }
    /// Tells what a call of a file did. Gives back whether no file before reached that. The worker itself
    /// learns it with `add`.
    pub fn replay_call(&mut self, call: &Call, record: &CallRecord, again: &mut dyn Rerun) -> bool { self.worker.replay_call(call, record, again) }
    /// `file` is all of it, also if not all of its calls ran.
    pub fn end_replay(&mut self, file: &[Call]) -> Found { self.worker.end_replay(file) }
    /// Takes a sequence that this or another worker ran. A file of the corpus folder has its number and is
    /// always kept, in the order of the numbers; the run of another worker only if it brings new coverage.
    pub fn add(&mut self, found: &Found, file: Option<usize>) -> bool { self.worker.add(found, file) }
    pub fn stats(&self) -> Stats { self.worker.stats() }
}
/// Foundry's corpus file: a JSON array of its BasicTxDetails. Both directions, so folders can be exchanged with forge.
pub fn to_foundry_json(sequence: &[Call]) -> String { crate::call::to_json(sequence) }
pub fn from_foundry_json(text: &str) -> Result<Vec<Call>, String> { crate::call::from_json(text) }
