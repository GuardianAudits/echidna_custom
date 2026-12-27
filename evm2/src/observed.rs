//! What the Foundry core wants to know of a call, taken from what the machine and Foundry's own
//! collector saw of it.
use crate::{Done, probe};
use alloy_primitives::{Bytes, U256};
use foundry_core::{CallRecord, Compared, Edge, Loaded, Log, Slot, Wants};
use foundry_shim::{
    edge::{EdgeCovConfig, EdgeCovHit, EdgeCovKind, EdgeCoverage},
    edgecov::CmpOperands,
};

pub use foundry_shim::edge::EdgeCovInspector as Collector;

/// Foundry's collector, set as in crates/evm/evm/src/inspectors/stack.rs:848-862 and 889-904. Each
/// call gets a copy of it.
pub fn collector(wants: &Wants) -> Collector {
    let mut collector = if wants.edges {
        Collector::with_config(EdgeCovConfig::new(EdgeCovKind::CollisionFree, false))
    } else {
        Collector::with_cmp_log_only()
    };
    collector.enable_cmp_log(wants.compared);
    collector
}

/// A call of which nothing is known but how it ended.
pub fn plain(reverted: bool, output: Bytes) -> CallRecord {
    CallRecord {
        reverted,
        rejected: false,
        output,
        logs: Vec::new(),
        loaded: Vec::new(),
        edges: Vec::new(),
        compared: Vec::new(),
        inner_calls: Vec::new(),
        optimization_value: None,
        sent_value: None,
    }
}

/// A call that evm2 finished. `paid` is what the sender really gave.
pub fn record(done: &mut Done, seen: Collector, paid: U256) -> CallRecord {
    let (edges, compared) = collected(seen);
    CallRecord {
        logs: done.logs.iter().map(log).collect(),
        loaded: std::mem::take(&mut done.loaded).into_iter().map(loaded).collect(),
        edges,
        compared,
        sent_value: (!paid.is_zero()).then_some(paid),
        ..plain(!done.stop.is_success(), done.output.clone())
    }
}

/// The edges are empty if the collector was not to look at them.
pub fn collected(seen: Collector) -> (Vec<Edge>, Vec<Compared>) {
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

fn log(log: &alloy_primitives::Log) -> Log {
    Log { address: log.address, topics: log.data.topics().to_vec(), data: log.data.data.clone() }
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
