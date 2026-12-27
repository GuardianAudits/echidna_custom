//! A second count of every instruction, to check ours, for developers only:
//! without the feature `referee` nothing of this is built. `coverage.rs` hooks
//! two instructions and works out the rest; this one is called at every
//! instruction and adds one. Use it with `CHECK=1 cargo run --release
//! --features referee --example replay`.
//!
//! `LineCollector` and `HitMap` are the `LineCoverageCollector` and `HitMap` of
//! Foundry (crates/evm/coverage/src/inspector.rs and lib.rs at bf772ffb),
//! without what it notes about the inputs of calls. Its license:
//!
//! Copyright (c) 2021 Georgios Konstantopoulos
//!
//! Permission is hereby granted, free of charge, to any person obtaining a copy
//! of this software and associated documentation files (the "Software"), to deal
//! in the Software without restriction, including without limitation the rights
//! to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
//! copies of the Software, and to permit persons to whom the Software is
//! furnished to do so, subject to the following conditions:
//!
//! The above copyright notice and this permission notice shall be included in all
//! copies or substantial portions of the Software.
//!
//! THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
//! IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
//! FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
//! AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
//! LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
//! OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
//! SOFTWARE.
use crate::{Base, Block, Done, Machine, Patch, T, Tx, coverage::code_program};
use alloy_primitives::{B256, Bytes, hex, keccak256, map::HashMap};
use evm2::interpreter::Interpreter;
use std::{collections::BTreeMap, sync::Arc};

/// Counts the instructions of a call, for each code.
#[derive(Default)]
pub struct LineCollector {
    maps: HashMap<(bool, B256), HitMap>,
}

struct HitMap {
    bytecode: Bytes,
    /// By place in the code.
    pending: Vec<u32>,
    /// The places that have a count in `pending`.
    pcs: Vec<u32>,
}

impl LineCollector {
    pub fn step(&mut self, interp: &Interpreter<'_, '_, T>) {
        let code = (interp.message().kind.is_create(), interp.original_bytecode_hash());
        let map = self.maps.entry(code).or_insert_with(|| {
            let bytecode = interp.original_bytecode();
            HitMap { pending: vec![0; bytecode.len()], pcs: Vec::new(), bytecode }
        });
        // Behind the end is a STOP that is no instruction of the code.
        if let Some(hits) = map.pending.get_mut(interp.pc()) {
            if *hits == 0 {
                map.pcs.push(interp.pc() as u32);
            }
            *hits += 1;
        }
    }
}

/// A place in a contract: creation code or not, the key of the contract, the pc.
type Place = (bool, B256, u32);

/// Runs each call a second time, in a machine of its own that knows nothing of
/// the counts of the first one.
pub struct Referee {
    machine: Machine,
    /// For the units of the machine that is checked: its code and the key of it.
    units: Vec<(bool, B256)>,
    /// The key for each code that the collector has seen.
    keys: HashMap<(bool, B256), B256>,
    /// Calls and counts compared, instructions run, and what differed.
    pub calls: usize,
    pub places: usize,
    pub instructions: u64,
    pub differ: usize,
}

/// How many differences are printed.
const SHOWN: usize = 20;

impl Referee {
    pub fn new(base: Arc<Base>) -> Self {
        let mut machine = Machine::new(base);
        // Every frame is watched from its start. If that begins only when a
        // frame has little gas left, `Watcher::low` stops the loop before an
        // instruction runs, the crate comes back to it and calls the hook a
        // second time, and the collector counts it twice although it ran once.
        machine.watcher().all = true;
        machine.watcher().lines = Some(LineCollector::default());
        Self { machine, units: Vec::new(), keys: HashMap::default(), calls: 0, places: 0, instructions: 0, differ: 0 }
    }

    pub fn reset(&mut self, patch: Patch) {
        self.machine.reset(patch);
    }

    /// Runs the call that `machine` has just finished and compares its counts,
    /// which nobody may have taken since the call before.
    pub fn check(&mut self, machine: &mut Machine, done: &Done, block: Block, tx: Tx) {
        self.calls += 1;
        let name = format!("call {} (0x{} at {})", self.calls, hex::encode(&tx.input[..tx.input.len().min(4)]), tx.target);
        let ours = self.ours(machine);
        let end = self.machine.call(block, tx, false).map(|done| (done.stop, done.gas_left));
        if !end.as_ref().is_ok_and(|end| *end == (done.stop, done.gas_left)) {
            self.report(format!("{name} ends with {:?}, for the referee with {end:?}", (done.stop, done.gas_left)));
        }
        let theirs = self.theirs();
        self.places += theirs.len();
        self.instructions += theirs.values().sum::<u64>();
        let mut both: BTreeMap<Place, (u64, u64)> = theirs.into_iter().map(|(place, n)| (place, (0, n))).collect();
        ours.into_iter().for_each(|(place, n)| both.entry(place).or_default().0 = n);
        for ((creation, key, pc), (ours, theirs)) in both {
            if ours != theirs {
                let kind = if creation { "creation" } else { "runtime" };
                self.report(format!("{name}: {kind} code {key} at {pc}: we count {ours}, the referee {theirs}"));
            }
        }
    }

    fn report(&mut self, text: String) {
        self.differ += 1;
        if self.differ <= SHOWN {
            println!("DIFFERENT {text}");
        }
    }

    /// The counts as Echidna gets them, see `Seen::take_counts`.
    fn ours(&mut self, machine: &mut Machine) -> BTreeMap<Place, u64> {
        machine.new_blocks();
        for unit in &machine.seen().units[self.units.len()..] {
            self.units.push((unit.code.creation, keccak256(&unit.code.bytes)));
        }
        let mut words = machine.take_counts().into_iter().skip(1);
        let mut next = || words.next().expect("a whole list");
        let mut counts = BTreeMap::new();
        for _ in 0..next() {
            let (creation, key) = self.units[next() as usize];
            for _ in 0..next() {
                let (entries, _reverted, pcs) = (next(), next(), next());
                for _ in 0..pcs {
                    *counts.entry((creation, key, next() as u32)).or_default() += entries;
                }
            }
        }
        counts
    }

    /// The counts of the collector, which start again from nothing.
    fn theirs(&mut self) -> BTreeMap<Place, u64> {
        let mut counts = BTreeMap::new();
        for (&(creation, hash), map) in &mut self.machine.watcher().lines.as_mut().expect("set in new").maps {
            let key = *self.keys.entry((creation, hash)).or_insert_with(|| code_program(creation, &map.bytecode).map_or(hash, keccak256));
            for pc in map.pcs.drain(..) {
                *counts.entry((creation, key, pc)).or_default() += std::mem::take(&mut map.pending[pc as usize]) as u64;
            }
        }
        counts
    }
}
