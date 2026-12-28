//! The corpus: the runs that found new coverage, and the coverage seen so far.
//!
//! Foundry's `WorkerCorpus` (crates/evm/evm/src/executors/corpus.rs) without the folders, the
//! exchange between workers and the metrics that only get printed. Line numbers without a file
//! name are of that file.

use crate::{
    api::Edge,
    compared::{Comparisons, Stored},
};
use alloy_primitives::I256;
use foundry_evm_fuzz::{
    BasicTxDetails,
    sequence::{
        CmpHints, ComparisonHint, CorpusEntryView, SequenceGenerator, SequencePlan, WordPatch,
    },
};
use foundry_shim::{
    FuzzCorpusConfig,
    edge::{EdgeIndexMap, EdgeKey},
    edgecov::CmpOperands,
};
use proptest::test_runner::TestRunner;
use std::{cell::OnceCell, sync::Arc};

/// An entry is favored when more than this share of the runs made from it found something new.
/// Line 96.
const FAVORABILITY_THRESHOLD: f64 = 0.3;

/// Nothing changes the calls of an entry, so all workers that have it hold the same ones.
pub type Calls = Arc<[BasicTxDetails]>;

/// What the calls of an entry compared, one set for each call, or nothing at all: some kilobytes for
/// each call. The corpus keeps it as `Stored`.
pub type Hints = Arc<[CmpHints]>;

/// Lines 109-133.
struct Entry {
    /// How many runs were made from this entry.
    total_mutations: usize,
    /// How many of them found something new.
    new_finds_produced: usize,
    calls: Calls,
    hints: Vec<Stored>,
    is_favored: bool,
    /// The number of the file of the start corpus that it comes from.
    file: Option<usize>,
}

impl Entry {
    fn new(calls: Calls, hints: Vec<Stored>, file: Option<usize>) -> Self {
        Self { total_mutations: 0, new_finds_produced: 0, calls, hints, is_favored: false, file }
    }
}

/// What an entry remembers of the comparisons of a call.
pub fn hints(call: &BasicTxDetails, compared: &[CmpOperands], patches: Vec<WordPatch>) -> CmpHints {
    let pairs = compared.iter().map(|cmp| ComparisonHint { lhs: cmp.op1, rhs: cmp.op2 });
    CmpHints { operands: ComparisonHint::applicable(&call.call_details.calldata, pairs), patches }
}

/// A run as the corpus gets it: its calls, and what each of them compared.
#[derive(Clone, Default)]
pub struct Recorded {
    pub inputs: Vec<BasicTxDetails>,
    pub compared: Vec<Vec<CmpOperands>>,
    pub patches: Vec<Vec<WordPatch>>,
}

/// The best value of an optimization test, and the calls that led to it.
pub struct Best {
    pub value: I256,
    pub calls: Vec<BasicTxDetails>,
}

pub struct Corpus {
    config: FuzzCorpusConfig,
    entries: Vec<Entry>,
    comparisons: Comparisons,
    /// How many entries were dropped since `comparisons` was cleaned.
    dropped: usize,
    /// The entry that the current run was made from.
    source: Option<usize>,
    /// Foundry's numbers for the edges, in the order in which they were first seen.
    numbers: EdgeIndexMap,
    history: History,
    /// What the sequences given to be replayed reached, without the runs of this worker.
    replayed: History,
    best: Option<Best>,
}

impl Corpus {
    pub fn new(config: FuzzCorpusConfig) -> Self {
        Self { config, entries: Vec::new(), comparisons: Comparisons::default(), dropped: 0, source: None, numbers: EdgeIndexMap::default(), history: History::default(), replayed: History::default(), best: None }
    }

    pub fn len(&self) -> usize {
        self.entries.len()
    }

    pub fn favored(&self) -> usize {
        self.entries.iter().filter(|entry| entry.is_favored).count()
    }

    pub fn edges(&self) -> usize {
        self.history.reached
    }

    /// Plans a run from the state after setUp: a changed entry, or fresh calls. Lines 1134-1153.
    pub fn new_sequence(
        &mut self,
        generator: &SequenceGenerator,
        runner: &mut TestRunner,
    ) -> eyre::Result<SequencePlan> {
        let guided = self.config.is_coverage_guided();
        if guided && !self.entries.is_empty() {
            self.evict_oldest();
        }
        let entries = &self.entries;
        // A plan looks at two entries at most.
        let loaded: [OnceCell<Vec<CmpHints>>; 2] = Default::default();
        let mut free = loaded.iter();
        let entry_at = |index: usize| {
            let hints = free.next().expect("two are enough");
            let hints = hints.get_or_init(|| self.comparisons.load(&entries[index].hints));
            CorpusEntryView::new(&entries[index].calls, hints)
        };
        let plan = generator.start(runner, entries.len(), entry_at, guided)?;
        self.source = plan.source();
        Ok(plan)
    }

    /// Plans a run of fresh calls that belongs to no entry. Lines 1157-1164.
    pub fn fresh_sequence(
        &self,
        generator: &SequenceGenerator,
        runner: &mut TestRunner,
    ) -> eyre::Result<SequencePlan> {
        let no_entries = |_| Err(eyre::eyre!("fresh sequences do not read the corpus"));
        generator.start(runner, 0, no_entries, self.config.is_coverage_guided())
    }

    /// Plans a run that starts with `calls` as they are. Lines 1167-1174.
    pub fn replay_sequence(
        &mut self,
        generator: &SequenceGenerator,
        calls: Vec<BasicTxDetails>,
        runner: &mut TestRunner,
    ) -> eyre::Result<SequencePlan> {
        self.source = None;
        self.fresh_sequence(generator, runner)?.replay(calls)
    }

    /// Forgets where the current run came from: a cancelled run counts for no entry.
    pub fn cancel(&mut self) {
        self.source = None;
    }

    /// The edges where no call went before, or not as often. Lines 1416-1438.
    pub fn merge_coverage(&mut self, edges: &[Edge]) -> Vec<Edge> {
        if self.config.is_coverage_guided() { self.history.merge(&mut self.numbers, edges) } else { Vec::new() }
    }

    /// The edges that no sequence reached that was replayed before, whether or not a run of this worker
    /// did: these runs are not known to the workers that will be told of the edges.
    pub fn new_in_replay(&mut self, edges: &[Edge]) -> Vec<Edge> {
        self.replayed.merge(&mut self.numbers, edges)
    }

    /// Keeps a sequence that ran elsewhere. Those of the start corpus come first, by their numbers,
    /// as in lines 588-596.
    pub fn add(&mut self, calls: Calls, hints: Hints, file: Option<usize>) {
        let comes_later = |entry: &Entry| match (file, entry.file) {
            (Some(file), Some(other)) => file < other,
            (file, _) => file.is_some(),
        };
        let at = self.entries.iter().position(comes_later).unwrap_or(self.entries.len());
        let hints = self.comparisons.store(&hints);
        self.entries.insert(at, Entry::new(calls, hints, file));
    }

    /// Takes a finished run: credits the entry it was made from, and keeps the run if it found
    /// something. Gives back the calls of the new entry. Lines 1276-1361.
    pub fn process_inputs(
        &mut self,
        run: &Recorded,
        new_coverage: bool,
        optimization: Option<Best>,
    ) -> Option<Calls> {
        let improved = optimization.filter(|new| {
            self.best.as_ref().is_none_or(|best| new.value > best.value)
        });
        let improved_optimization = improved.is_some();

        if let Some(index) = self.source.take()
            && let Some(entry) = self.entries.get_mut(index)
        {
            entry.total_mutations += 1;
            if new_coverage || improved_optimization {
                entry.new_finds_produced += 1;
            }
            entry.is_favored = (entry.new_finds_produced as f64 / entry.total_mutations as f64)
                > FAVORABILITY_THRESHOLD;
        }
        if improved_optimization {
            self.best = improved;
        }
        if !self.config.is_coverage_guided() || !(new_coverage || improved_optimization) {
            return None;
        }

        // A run that only improved the value is kept up to the call that did it. `run` can be
        // empty although it found coverage, when its calls were all rejected or reverted.
        let stores_best = improved_optimization && (!new_coverage || run.inputs.is_empty());
        let calls = match &self.best {
            Some(best) if stores_best => Calls::from(&best.calls[..]),
            _ => Calls::from(&run.inputs[..]),
        };
        if calls.is_empty() {
            return None;
        }
        let hints = run
            .compared
            .iter()
            .zip(calls.iter())
            .enumerate()
            .map(|(index, (compared, call))| {
                // Patches are places in the calldata of the run, so they do not fit the best calls.
                let patches = if stores_best {
                    Vec::new()
                } else {
                    run.patches.get(index).cloned().unwrap_or_default()
                };
                hints(call, compared, patches)
            })
            .collect::<Vec<_>>();
        let hints = self.comparisons.store(&hints);
        self.entries.push(Entry::new(calls.clone(), hints, None));
        Some(calls)
    }

    /// Drops the first entry that was used enough and finds too little. Lines 1579-1608. Foundry
    /// spares entries it has not yet sent to other workers; an invariant test sends none that way.
    fn evict_oldest(&mut self) {
        if self.entries.len() > self.config.corpus_min_size.max(1)
            && let Some(index) = self.entries.iter().position(|entry| {
                entry.total_mutations > self.config.corpus_min_mutations && !entry.is_favored
            })
        {
            self.entries.remove(index);
            self.dropped += 1;
            // Rarely, as it takes all entries: then each of them pays for one other.
            if self.dropped >= self.entries.len() {
                self.comparisons.clean(self.entries.iter_mut().map(|entry| &mut entry.hints));
                self.dropped = 0;
            }
        }
    }
}

/// The highest count class seen for each edge.
/// crates/evm/evm/src/executors/mod.rs:1645-1746, the case `CollisionFree`.
#[derive(Default)]
struct History {
    /// The class of each edge by its number.
    classes: Vec<u8>,
    /// How many edges have one.
    reached: usize,
}

impl History {
    fn merge(&mut self, numbers: &mut EdgeIndexMap, edges: &[Edge]) -> Vec<Edge> {
        let mut new = Vec::new();
        for edge in edges {
            let Some(class) = count_class(edge.count) else { continue };
            let number = numbers.edge_index(EdgeKey {
                code_hash: edge.code_hash,
                depth: edge.depth,
                pc: edge.pc,
                jump_dest: edge.jump_dest,
            });
            if self.classes.len() <= number {
                self.classes.resize(number + 1, 0);
            }
            if self.classes[number] < class {
                self.reached += (self.classes[number] == 0) as usize;
                self.classes[number] = class;
                new.push(edge.clone());
            }
        }
        new
    }
}

/// crates/evm/evm/src/executors/mod.rs:1725-1739
const fn count_class(count: u8) -> Option<u8> {
    match count {
        0 => None,
        1 => Some(1),
        2 => Some(2),
        3 => Some(4),
        4..=7 => Some(8),
        8..=15 => Some(16),
        16..=31 => Some(32),
        32..=127 => Some(64),
        128..=255 => Some(128),
    }
}
