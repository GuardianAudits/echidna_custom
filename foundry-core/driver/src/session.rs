//! A core and a machine that work together: the core says which call comes next, the machine runs
//! it, and the core is told what it did.

use foundry_core::{
    Call, CallRecord, Compared, Core, Edge, Loaded, Log, Rerun, RunStart, Settings, Slot, Start,
    Stats, Told, Wants,
};
use alloy_primitives::{Address, Bytes, U256, address, map::HashMap};
use echidna_evm2::{Account, Base, Block, Done, Machine, Patch, Tx, Unsupported, probe::{self, Saved}};
use evm2::{bytecode::Bytecode, evm::AccountInfo};
use foundry_shim::{
    edge::{EdgeCovConfig, EdgeCovHit, EdgeCovInspector, EdgeCovKind, EdgeCoverage},
    edgecov::CmpOperands,
};
use std::{collections::BTreeMap, sync::Arc};

/// Who calls the checks. crates/evm/core/src/constants.rs:31
const CALLER: Address = address!("0x1804c8AB1F12E6bbf3894d4083f33e07309d1f38");

/// The selector of `vm.assume(bool)`. The machine gives up a call whose assumption is false.
const ASSUME: [u8; 4] = [0x4c, 0x63, 0xe5, 0x62];

pub struct Session {
    core: Core,
    wants: Wants,
    machine: Machine,
    /// Copied for each call; the copy collects what the call did.
    collector: EdgeCovInspector,
    /// The block after setUp.
    first_block: Block,
    block: Block,
    gas: u64,
    unsupported: BTreeMap<String, u64>,
    /// The states that the core may start a run from, by its numbers.
    saved: BTreeMap<u32, (Saved, Block)>,
    /// Whether to keep them. Without them the calls that lead to a state run again.
    keep_states: bool,
    /// The last call was rejected.
    rejected: bool,
}

/// A call that was run and told to the core.
pub struct Step {
    pub call: Call,
    pub record: CallRecord,
    pub told: Told,
}

impl Session {
    /// `block` is the block after setUp, `gas` what each call gets.
    pub fn new(start: Start, chain_id: u64, block: Block, gas: u64) -> Result<Self, String> {
        check_settings(&start.settings)?;
        let mut base = Base { chain_id, ..Default::default() };
        for account in &start.state.accounts {
            let info = AccountInfo::default()
                .with_balance(account.balance)
                .with_nonce(account.nonce)
                .with_code(Bytecode::new_legacy(account.code.clone()));
            let storage = account.storage.iter().copied().collect::<HashMap<_, _>>();
            base.accounts
                .insert(account.address, Account { info: Some(info), storage, complete: true });
        }
        let core = Core::new(start)?;
        let wants = core.wants();
        Ok(Self {
            core,
            collector: collector(&wants),
            wants,
            machine: Machine::new(Arc::new(base)),
            first_block: block,
            block,
            gas,
            unsupported: BTreeMap::new(),
            saved: BTreeMap::new(),
            keep_states: true,
            rejected: false,
        })
    }

    pub fn begin_run(&mut self) -> RunStart {
        let start = self.core.begin_run();
        if let Some((state, block)) = start.saved_state.and_then(|number| self.saved.get(&number)) {
            self.machine.restore(state);
            self.block = *block;
            return start;
        }
        self.machine.reset(Patch::default());
        self.block = self.first_block;
        for call in &start.prefix {
            let block = after_wait(self.block, call);
            let tx = transaction(&mut self.machine, call, self.gas);
            let result = self.machine.call(block, tx, false);
            self.block = block_after(block, result.as_ref().ok());
        }
        start
    }

    /// Makes the next call of the run. `None`: the run has its calls.
    pub fn step(&mut self) -> Option<Step> {
        let call = self.core.next_call()?;
        let block = after_wait(self.block, &call);
        let tx = transaction(&mut self.machine, &call, self.gas);
        let sent = (!tx.value.is_zero()).then_some(tx.value);
        let (result, seen) = self.machine.call_probed(block, tx, false, &self.collector);
        let next_block = block_after(block, result.as_ref().ok());

        let mut record = self.record(result, seen);
        record.sent_value = sent;
        let mut again = Again { machine: &mut self.machine, block, gas: self.gas };
        let told = self.core.tell(&record, &mut again);
        if record.rejected {
            // Not even the time it waited stays.
            self.machine.discard();
        } else {
            self.machine.keep();
            self.block = next_block;
        }
        self.rejected = record.rejected;
        for number in &told.drop_states {
            self.saved.remove(number);
        }
        if let (Some(number), true) = (told.save_state, self.keep_states) {
            self.saved.insert(number, (self.machine.save(), self.block));
        }
        Some(Step { call, record, told })
    }

    /// Whether `step` ended the run because too many of its calls were rejected by `vm.assume`.
    /// Foundry stops the whole test then: crates/evm/evm/src/executors/invariant/mod.rs:1318-1331.
    /// The core says it by having no next call right after a rejected one.
    pub fn gave_up(&self) -> bool {
        self.rejected
    }

    /// Whether to keep the states that runs start from, as it does at first, or to run the calls
    /// that lead to them again. The calls of the campaign are the same.
    pub fn keep_states(&mut self, keep: bool) {
        self.keep_states = keep;
    }

    /// Asks a property of the present state. It holds if the call ends well and does not return
    /// false. Nothing of the call stays.
    pub fn holds(&mut self, target: Address, input: Bytes) -> bool {
        let (value, gas_price) = (U256::ZERO, U256::ZERO);
        let tx = Tx { sender: CALLER, target, input, value, gas: self.gas, gas_price };
        match self.machine.call(self.block, tx, true) {
            Ok(done) => {
                done.stop.is_success() && !(done.output.len() == 32 && done.output.iter().all(|b| *b == 0))
            }
            Err(Unsupported::Stopped(_)) => false,
            Err(Unsupported::Cheatcode(ASSUME)) => true,
            Err(why) => {
                self.count_unsupported(&why);
                true
            }
        }
    }

    pub fn end_run(&mut self, completed: bool) -> Vec<Vec<Call>> {
        self.core.end_run(completed)
    }

    pub fn import(&mut self, sequence: Vec<Call>) {
        self.core.import(sequence)
    }

    pub fn stats(&self) -> Stats {
        self.core.stats()
    }

    /// What the machine could not do, and how often. Such a call counts as reverted.
    pub fn unsupported(&self) -> &BTreeMap<String, u64> {
        &self.unsupported
    }

    fn count_unsupported(&mut self, why: &Unsupported) {
        *self.unsupported.entry(why.to_string()).or_default() += 1;
    }

    fn record(&mut self, result: Result<Done, Unsupported>, seen: EdgeCovInspector) -> CallRecord {
        let (edges, compared) = collected(seen);
        let mut record = CallRecord {
            reverted: true,
            rejected: false,
            output: Bytes::new(),
            logs: Vec::new(),
            loaded: Vec::new(),
            edges: if self.wants.edges { edges } else { Vec::new() },
            compared,
            inner_calls: Vec::new(),
            optimization_value: None,
            sent_value: None,
        };
        match result {
            Ok(done) => {
                record.reverted = !done.stop.is_success();
                record.output = done.output;
                record.logs = done.logs.into_iter().map(log).collect();
                record.loaded = done.loaded.into_iter().map(loaded).collect();
            }
            Err(Unsupported::Cheatcode(ASSUME)) => record.rejected = true,
            // Out of gas, an invalid instruction and the like.
            Err(Unsupported::Stopped(_)) => {}
            Err(why) => self.count_unsupported(&why),
        }
        record
    }
}

fn check_settings(settings: &Settings) -> Result<(), String> {
    if settings.optimization {
        // The value has to be read after the call, and the core wants it before the call is kept.
        return Err("a session cannot run optimization tests yet".into());
    }
    Ok(())
}

/// Runs a call once more on the state before the one that waits.
struct Again<'a> {
    machine: &'a mut Machine,
    /// The block of the call that waits.
    block: Block,
    gas: u64,
}

impl Rerun for Again<'_> {
    fn run_not_kept(&mut self, call: &Call) -> Option<Vec<Compared>> {
        let tx = transaction(self.machine, call, self.gas);
        let compared_only = EdgeCovInspector::with_cmp_log_only();
        let (result, seen) = self.machine.call_probed(self.block, tx, true, &compared_only);
        result.ok().map(|_| collected(seen).1)
    }
}

/// Foundry's collector, set as in crates/evm/evm/src/inspectors/stack.rs:848-862 and 889-904.
fn collector(wants: &Wants) -> EdgeCovInspector {
    let mut collector = if wants.edges {
        EdgeCovInspector::with_config(EdgeCovConfig::new(EdgeCovKind::CollisionFree, false))
    } else {
        EdgeCovInspector::with_cmp_log_only()
    };
    collector.enable_cmp_log(wants.compared);
    collector
}

fn collected(seen: EdgeCovInspector) -> (Vec<Edge>, Vec<Compared>) {
    let (edges, compared) = seen.into_parts();
    let EdgeCoverage::CollisionFree(edges) = edges else { unreachable!("see `collector`") };
    let edge = |hit: EdgeCovHit| Edge {
        code_hash: hit.edge.code_hash,
        depth: hit.edge.depth,
        pc: hit.edge.pc,
        jump_dest: hit.edge.jump_dest,
        count: hit.count,
    };
    let compare = |cmp: CmpOperands| Compared {
        op1: cmp.op1,
        op2: cmp.op2,
        pc: cmp.pc,
        address: cmp.address,
        opcode: cmp.opcode,
    };
    (edges.into_iter().map(edge).collect(), compared.into_iter().map(compare).collect())
}

/// crates/evm/evm/src/executors/campaign.rs:434-448
fn after_wait(mut block: Block, call: &Call) -> Block {
    block.timestamp += call.wait_seconds.unwrap_or_default();
    block.number += call.wait_blocks.unwrap_or_default();
    block
}

/// The wait of a call stays also when it reverted, what it did with `warp` and `roll` does not.
fn block_after(mut block: Block, done: Option<&Done>) -> Block {
    if let Some(done) = done
        && done.stop.is_success()
    {
        (block.number, block.timestamp) = (done.number, done.timestamp);
    }
    block
}

/// The sender cannot send more than it has: crates/evm/evm/src/executors/campaign.rs:230-233.
fn transaction(machine: &mut Machine, call: &Call, gas: u64) -> Tx {
    let wanted = call.value.unwrap_or_default();
    let value = if wanted.is_zero() {
        U256::ZERO
    } else {
        wanted.min(machine.balance(&call.sender).unwrap_or_default())
    };
    Tx {
        sender: call.sender,
        target: call.target,
        input: call.calldata.clone(),
        value,
        gas,
        gas_price: U256::from(call.gas_price.unwrap_or_default()),
    }
}

fn log(log: alloy_primitives::Log) -> Log {
    Log { address: log.address, topics: log.data.topics().to_vec(), data: log.data.data }
}

fn loaded(account: probe::Loaded) -> Loaded {
    let exists = account.info.is_some();
    let info = account.info.unwrap_or_default();
    let code = info.code.as_ref().map(|code| code.original_bytes()).unwrap_or_default();
    Loaded {
        address: account.address,
        exists,
        code_hash: info.code_hash,
        new_code: (account.created && !code.is_empty()).then_some(code),
        created: account.created,
        slots: account.slots.into_iter().map(|(key, before, after)| Slot { key, before, after }).collect(),
    }
}
