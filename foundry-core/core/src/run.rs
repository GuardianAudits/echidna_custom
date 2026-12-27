//! One worker's campaign: runs of calls, one after the other.
//!
//! This is Foundry's loop turned inside out. There the loop executes the calls itself; here the
//! host does, and asks for each call and tells what it did. The order of the steps, and with it
//! the order of the random draws, is Foundry's: crates/evm/evm/src/executors/invariant/mod.rs,
//! lines 1100-1670, and campaign.rs, lines 63-150, one folder up. Line numbers without a file
//! name are of invariant/mod.rs.

use crate::{
    api::{Call, CallRecord, Edge, Found, Rerun, RunStart, Settings, Start, Stats, Told, Wants},
    call,
    corpus::{self, Best, Corpus, Hints, Recorded},
    learn,
    setup::{self, Setup},
    snapshot::StateSnapshots,
    solve,
    state::SavedState,
};
use alloy_primitives::I256;
use foundry_evm_fuzz::{
    BasicTxDetails,
    sequence::{CmpHints, SequencePlan},
};
use proptest::prelude::Rng;
use std::{collections::VecDeque, mem::take};

pub struct Worker {
    settings: Settings,
    setup: Setup,
    corpus: Corpus,
    /// The states that later runs may start from, and what is known of the one after setUp.
    snapshots: StateSnapshots,
    after_setup: SavedState,
    /// How many states got a number.
    numbered: u32,
    /// Sequences of other workers that wait for their run.
    imports: VecDeque<Vec<BasicTxDetails>>,
    run: Option<Run>,
    /// The file of the start corpus that is replayed now, as far as it ran: the edges that were new,
    /// and what each call compared.
    replay: (Vec<Edge>, Vec<CmpHints>),
    /// The edges that were new in this run, and what the last one left in the corpus.
    new_edges: Vec<Edge>,
    last_find: Option<Found>,
    runs: u64,
    calls: u64,
}

/// The run that is going on. Foundry's `InvariantTestRun`, lines 623-660, and the variables of its
/// loop.
struct Run {
    /// How many calls the run makes.
    depth: u32,
    plan: SequencePlan,
    /// What `next_call` has to do.
    next: Next,
    calls: u32,
    /// Calls that ended in `vm.assume`.
    rejects: u32,
    /// The calls so far, from the state after setUp, so with those that led to the state the run
    /// started from. Reverted ones are left out, except where
    /// `keeps_reverted` says otherwise. The last one may not have run yet.
    made: Recorded,
    /// Set by the first reverted call that found new coverage: from there on, the run as the
    /// corpus gets it, with that call and later ones like it.
    with_reverts: Option<Recorded>,
    new_coverage: bool,
    /// How many calls lead up to and include the last one with new coverage.
    coverage_prefix_len: usize,
    /// The best value of an optimization test, and after how many calls it was seen.
    best: Option<(I256, usize)>,
    reverts: u32,
    /// What is known of the present state.
    state: SavedState,
}

enum Next {
    /// The last call of `made` waits to be handed out.
    Ready,
    /// It was handed out, and the host has not told what it did.
    HandedOut,
    /// The next call has to be made. `rejected`: in place of one that ended in `vm.assume`.
    Make { rejected: bool },
    /// The run has its calls.
    Finished,
    /// Too many calls ended in `vm.assume`.
    GivenUp,
}

impl Worker {
    pub fn new(start: Start) -> Result<Self, String> {
        let setup = setup::prepare(&start.state, &start.build, &start.settings, start.seed)?;
        let after_setup = SavedState::after_setup(&start.state);
        // Line 1089
        let workers = start.settings.workers as usize;
        Ok(Self {
            snapshots: StateSnapshots::new(start.settings.depth, &after_setup, workers),
            after_setup,
            numbered: 0,
            corpus: Corpus::new(setup.config.corpus.clone()),
            settings: start.settings,
            setup,
            imports: VecDeque::new(),
            run: None,
            replay: Default::default(),
            new_edges: Vec::new(),
            last_find: None,
            runs: 0,
            calls: 0,
        })
    }

    pub fn wants(&self) -> Wants {
        Wants {
            edges: self.settings.corpus,
            compared: self.uses_compared_values(),
            loaded: true,
            inner_calls: false,
        }
    }

    /// Lines 273-279; which worker looks at them is in `Settings::compared_values`.
    fn uses_compared_values(&self) -> bool {
        self.settings.compared_values && self.setup.config.corpus.mutates_evm_comparisons()
    }

    /// Whether reverted calls stay in the run: in an optimization test, and when calls wait before
    /// they run, because the time they waited stays. Lines 1361-1362, and result.rs:415-419.
    fn keeps_reverted(&self) -> bool {
        self.settings.optimization || self.setup.config.has_delay()
    }

    /// Lines 1119-1200.
    pub fn begin_run(&mut self) -> RunStart {
        if self.run.is_some() {
            self.end_run(false);
        }
        self.new_edges.clear();
        self.last_find = None;
        let mut depth = self.run_depth();
        let import = self.imports.pop_front();
        if let Some(import) = &import {
            depth = depth.max(import.len() as u32);
        }
        let (generator, runner) = (&self.setup.generator, &mut self.setup.runner);
        let start = if import.is_some() || !self.settings.saved_states {
            self.snapshots.start_from_setup(&self.after_setup)
        } else {
            self.snapshots.start(runner, &self.after_setup)
        };
        // Sequences of the corpus begin after setUp, so a run from a saved state makes fresh calls.
        let plan = match import {
            Some(import) => self.corpus.replay_sequence(generator, import, runner),
            None if start.prefix.is_empty() => self.corpus.new_sequence(generator, runner),
            None => self.corpus.fresh_sequence(generator, runner),
        }
        .expect(GENERATES);

        let led_here = start.prefix.len();
        let mut inputs = start.prefix.to_vec();
        inputs.push(plan.initial()[0].clone());
        let mut run = Run {
            depth,
            next: Next::Ready,
            calls: 0,
            rejects: 0,
            made: Recorded {
                inputs,
                compared: vec![Vec::new(); led_here],
                patches: vec![Vec::new(); led_here],
            },
            with_reverts: None,
            new_coverage: false,
            coverage_prefix_len: 0,
            best: None,
            reverts: 0,
            state: start.executor,
            plan,
        };
        if depth == 0 {
            run.made.inputs.pop();
            run.next = Next::Finished;
        }
        let saved_state = run.state.number;
        self.run = Some(run);
        RunStart { prefix: start.prefix.iter().map(call::from_foundry).collect(), saved_state }
    }

    /// Lines 214-217.
    fn run_depth(&mut self) -> u32 {
        let depths = self.setup.config.run_depths();
        if depths.start() == depths.end() {
            *depths.start()
        } else {
            self.setup.runner.rng().random_range(depths)
        }
    }

    /// Lines 1508-1520.
    pub fn next_call(&mut self) -> Option<Call> {
        let run = self.run.as_mut().expect("begin_run comes first");
        match run.next {
            Next::Finished | Next::GivenUp => return None,
            Next::HandedOut => panic!("tell comes between two calls of next_call"),
            Next::Ready => {}
            Next::Make { rejected } => {
                // Foundry also makes a call after the last one of a run and drops it. Its random
                // draws must happen here too.
                let runner = &mut self.setup.runner;
                let tx = run.plan.next(runner, rejected, run.calls as usize).expect(GENERATES);
                if run.calls >= run.depth {
                    run.next = Next::Finished;
                    return None;
                }
                run.made.inputs.push(tx);
            }
        }
        run.next = Next::HandedOut;
        Some(call::from_foundry(run.made.inputs.last().expect("the call to hand out")))
    }

    pub fn tell(&mut self, record: &CallRecord, again: &mut dyn Rerun) -> Told {
        let keeps_reverted = self.keeps_reverted();
        let uses_compared_values = self.uses_compared_values();
        let run = self.run.as_mut().expect("begin_run comes first");
        assert!(matches!(run.next, Next::HandedOut), "tell answers next_call");
        run.next = Next::Make { rejected: record.rejected };
        // What was really paid, crates/evm/evm/src/executors/campaign.rs:229-236.
        run.made.inputs.last_mut().expect("handed out").call_details.value = record.sent_value;

        // Lines 1260-1310: what the call found.
        let compared = if uses_compared_values {
            call::compared_to_foundry(&record.compared)
        } else {
            Vec::new()
        };
        let new_edges = self.corpus.merge_coverage(&record.edges);
        let new_coverage = !new_edges.is_empty();
        self.new_edges.extend(new_edges);
        // Runs the call again with changed words, to see which of them feed its comparisons.
        let mut patches = Vec::new();
        if new_coverage && !record.rejected && uses_compared_values {
            let tx = run.made.inputs.last().expect("handed out");
            if let Some(function) = self.setup.targets.targets().fuzzed_artifacts(tx).1 {
                patches = solve::input_to_state_patches(again, tx, function, &compared);
            }
        }
        run.new_coverage |= new_coverage;
        let mut told = Told { new_coverage, save_state: None, drop_states: Vec::new() };

        // Lines 1318-1333: a rejected call is dropped, and another one is made in its place.
        if record.rejected {
            run.made.inputs.pop();
            run.rejects += 1;
            if run.rejects > self.setup.config.max_assume_rejects {
                run.next = Next::GivenUp;
            }
            return told;
        }

        // Lines 1360-1400: what the corpus keeps of the call.
        if self.settings.corpus {
            let keep = !record.reverted || keeps_reverted;
            if let Some(with_reverts) = &mut run.with_reverts {
                if keep || new_coverage {
                    with_reverts.inputs.push(run.made.inputs.last().expect("handed out").clone());
                    with_reverts.compared.push(compared);
                    with_reverts.patches.push(patches);
                }
            } else {
                if keep || new_coverage {
                    run.made.compared.push(compared);
                    run.made.patches.push(patches);
                }
                if !keep && new_coverage {
                    // `made` goes on without the reverted call and needs no compared values any
                    // more: from now on the corpus takes the other one.
                    run.with_reverts = Some(Recorded {
                        inputs: run.made.inputs.clone(),
                        compared: take(&mut run.made.compared),
                        patches: take(&mut run.made.patches),
                    });
                }
            }
            if new_coverage {
                run.coverage_prefix_len = run.with_reverts.as_ref().unwrap_or(&run.made).inputs.len();
            }
        }

        if record.reverted {
            run.reverts += 1;
            // result.rs:415-419
            if !keeps_reverted {
                run.made.inputs.pop();
            }
        } else {
            // Lines 1409-1418
            let tx = run.made.inputs.last().expect("handed out");
            learn::from_call(&self.setup, &mut run.state.new_codes, tx, record, run.depth);
            // result.rs:324-329
            if let Some(value) = record.optimization_value
                && self.settings.optimization
                && run.best.is_none_or(|(best, _)| value > best)
            {
                run.best = Some((value, run.made.inputs.len()));
            }
            // Lines 1489-1505
            if self.settings.saved_states {
                let new_features = self.snapshots.observe(&record.loaded);
                run.state.add_writes(record);
                run.state.number = Some(self.numbered);
                let before = self.snapshots.numbers();
                self.snapshots.capture(&run.state, &run.made.inputs, new_features);
                let after = self.snapshots.numbers();
                if after.last() == Some(&self.numbered) {
                    told.save_state = Some(self.numbered);
                    self.numbered += 1;
                }
                told.drop_states = before.into_iter().filter(|n| !after.contains(n)).collect();
            }
        }
        run.calls += 1;
        self.calls += 1;
        told
    }

    /// Lines 1515-1520 and 1600-1670.
    pub fn end_run(&mut self, completed: bool) -> Vec<Vec<Call>> {
        let Some(mut run) = self.run.take() else { return Vec::new() };
        // Line 611: what a run learned goes with it, except the typed values from logs and results.
        self.setup.dictionary.revert();
        // A run with too many rejected calls stops the whole test in Foundry (1320-1331), so
        // nothing of it is kept.
        if !completed || matches!(run.next, Next::GivenUp) {
            self.corpus.cancel();
            return Vec::new();
        }
        if matches!(run.next, Next::Ready | Next::HandedOut) {
            // The host stopped before it told what this call did.
            run.made.inputs.pop();
        }
        self.runs += 1;
        self.snapshots.finish_run(run.new_coverage, run.calls.into(), run.reverts.into());

        let best = run
            .best
            .map(|(value, len)| Best { value, calls: run.made.inputs[..len].to_vec() });
        let mut kept = run.with_reverts.unwrap_or(run.made);
        if run.new_coverage && !self.settings.optimization {
            kept.inputs.truncate(run.coverage_prefix_len);
            kept.compared.truncate(run.coverage_prefix_len);
            kept.patches.truncate(run.coverage_prefix_len);
        }
        let Some(calls) = self.corpus.process_inputs(&kept, run.new_coverage, best) else {
            return Vec::new();
        };
        let find = Found { calls, hints: Hints::default(), edges: take(&mut self.new_edges) };
        let calls = find.calls();
        self.last_find = Some(find);
        vec![calls]
    }

    /// Foundry replays a sequence of a corpus folder only when each of its calls could come from
    /// the generator: corpus.rs:893-945 and 1989-1998.
    pub fn import(&mut self, sequence: Vec<Call>) {
        if self.takes(&sequence) {
            self.imports.push_back(sequence.iter().map(call::to_foundry).collect());
        }
    }

    /// A call that the core could not have made is replayed as it is. No mutation changes its
    /// arguments, because they look for its function first (fuzz/src/sequence.rs, `start_invariant`).
    pub fn takes(&self, sequence: &[Call]) -> bool {
        let targets = self.setup.targets.targets();
        let possible =
            |tx: BasicTxDetails| targets.can_replay(&tx) && self.setup.senders.allows(tx.sender);
        let mut calls = sequence.iter().map(call::to_foundry);
        self.settings.corpus
            && !sequence.is_empty()
            && if self.settings.foreign_calls { calls.any(possible) } else { calls.all(possible) }
    }

    /// corpus.rs:954-1030. Unlike a run it teaches the dictionary nothing.
    pub fn replay_call(&mut self, call: &Call, record: &CallRecord, again: &mut dyn Rerun) -> bool {
        let tx = call::to_foundry(call);
        let new_edges = self.corpus.new_in_replay(&record.edges);
        let new_coverage = !new_edges.is_empty();
        let compared = call::compared_to_foundry(&record.compared);
        let mut patches = Vec::new();
        if new_coverage
            && !record.rejected
            && !compared.is_empty()
            && let Some(function) = self.setup.targets.targets().fuzzed_artifacts(&tx).1
        {
            patches = solve::input_to_state_patches(again, &tx, function, &compared);
        }
        self.replay.0.extend(new_edges);
        self.replay.1.push(corpus::hints(&tx, &compared, patches));
        new_coverage
    }

    pub fn end_replay(&mut self, file: &[Call]) -> Found {
        let (edges, hints) = take(&mut self.replay);
        Found { hints: hints.into(), ..Found::new(file, edges) }
    }

    /// corpus.rs:565-596. There the entries are dealt out (409-432); here every worker has them all.
    pub fn add(&mut self, found: &Found, file: Option<usize>) -> bool {
        self.corpus.new_in_replay(&found.edges);
        let new_coverage = !self.corpus.merge_coverage(&found.edges).is_empty();
        if found.calls.is_empty() || (file.is_none() && !new_coverage) {
            return false;
        }
        let hints = if self.uses_compared_values() { found.hints.clone() } else { Hints::default() };
        self.corpus.add(found.calls.clone(), hints, file);
        true
    }

    pub fn last_find(&mut self) -> Option<Found> {
        self.last_find.take()
    }

    pub fn stats(&self) -> Stats {
        let (values, addresses) =
            self.setup.dictionary.with_dictionary(|d| (d.values().len(), d.addresses().len()));
        Stats {
            runs: self.runs,
            calls: self.calls,
            corpus: self.corpus.len(),
            favored: self.corpus.favored(),
            edges: self.corpus.edges(),
            values,
            addresses,
            saved_states: self.snapshots.numbers().len(),
        }
    }
}

/// Making a call fails only when a function has a type that `setup` would have refused.
const GENERATES: &str = "the generator makes a call for every function";
