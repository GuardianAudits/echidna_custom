//! Whole runs of a foundry worker without a step to Haskell: the core chooses, the machine runs,
//! the core learns, and only sums go back. A run with anything of interest goes back as a list of
//! calls, and Haskell makes it again on its own path, which alone judges failures and writes files.
//! Of such a run nothing stays here but what the core learned.
//!
//! ```text
//! evm2_core_setup                 once, before the first evm2_core_runs
//! again and again:
//!     evm2_core_runs              many runs, or a part of one
//! ```
//!
//! Between two calls of `evm2_core_runs` Haskell may use the machine for anything, and it may go on
//! with `evm2_core_begin`, `next`, `call` and `end`, but these only when no run is open here: finish
//! it first with a limit of 0 calls. After `evm2_core_runs` the machine has a state that Haskell does
//! not know. The choice of calls is the same on both paths, and does not depend on the batches.
use super::*;
use crate::{
    Change,
    check::check,
    coverage::OfRun,
    ffi::{ending, read_block, write_changes},
    probe::Saved,
};
use alloy_primitives::Log;
use std::{collections::BTreeMap, time::{Duration, Instant}};

/// What Haskell has set up, and what is kept from one batch to the next.
pub(super) struct Runs {
    /// The block after setUp.
    first: Block,
    /// The gas of a call, and what is taken from it before the call: at least, for each byte of
    /// calldata that is zero, for each other one.
    gas: u64,
    base_gas: u64,
    zero_byte_gas: u64,
    other_byte_gas: u64,
    /// After how many calls the questions are asked. 0: only at the end of a run.
    every: Option<u64>,
    /// The time that a reverted call passed with `warp` and `roll` stays, see `wait_longer`. The
    /// longest waits that the core chooses, seconds and blocks.
    keeps_time: Option<[U256; 2]>,
    /// The states that runs begin at, by the core's numbers.
    saved: BTreeMap<u32, (Saved, Block)>,
    open: Option<Open>,
}

/// A run that has not ended.
struct Open {
    start: RunStart,
    calls: Vec<Played>,
    /// A call that the core gave and that was not made yet.
    next: Option<(Call, Option<DynSolValue>)>,
    /// The core has no more calls for it.
    has_its_calls: bool,
    /// And the last questions were asked.
    over: bool,
    /// The questions about the present state were asked.
    asked: bool,
    /// Why it goes back: the kind and the number of the call.
    why: Vec<(u64, u64)>,
    /// After the last call.
    block: Block,
    /// With `Runs::keeps_time`, but not where a file of the start corpus is played.
    keeps_time: Option<[U256; 2]>,
    /// Seconds and blocks that the last call passed and that went with it, because it reverted. The next
    /// call waits for so long in addition, and until then it is that much later for the questions.
    passed: [U256; 2],
    /// How many of the calls, those before the saved state included, the machine has made.
    made: usize,
    /// `Machine::uses` after that. Nothing: the machine never had a state of this run.
    uses: Option<u64>,
    /// What it did in `Seen`, and `Seen::generation` then.
    seen: OfRun,
    generation: u64,
    /// What its calls changed, if Haskell wants to compare.
    changes: Vec<Change>,
}

/// A call and how it ended.
struct Played {
    call: Call,
    /// If the calldata is exactly what the ABI writes for them.
    arguments: Option<DynSolValue>,
    reverted: bool,
    /// With what was taken before the call.
    gas_used: u64,
    output: Bytes,
}

// Why a run goes back.
const NEW: u64 = 0;
const SIGN: u64 = 1;
const QUESTION: u64 = 2;
const TURN: u64 = 3;
const WANTED: u64 = 4;
const FORGOTTEN: u64 = 5;

/// What Haskell wants of one batch.
struct Order {
    until: Option<Instant>,
    most_calls: Option<u64>,
    turn: Option<u64>,
    compare: bool,
    signs: Signs,
    questions: Vec<Questions>,
}

/// How a failure may look. Haskell writes the lists beside the tests that judge it.
struct Signs {
    /// First topics of events, in any call.
    anywhere: Vec<B256>,
    /// The same in a function that is looked at.
    topics: Vec<B256>,
    /// Pieces of the output of a reverted call, and where they stand in it.
    outputs: Vec<(usize, Bytes)>,
    /// The functions that are not looked at.
    closed: HashSet<(Address, [u8; 4])>,
}

/// Questions to one contract.
struct Questions {
    target: Address,
    /// Whether any revert is a sign.
    reverts: Vec<bool>,
    /// The input of `check`, whose first words are the block; its gas is that of a call.
    input: Vec<u64>,
}

/// Why a call or question was not made. The run is as before it.
enum Halt {
    /// Something of the live chain is not known.
    Missing(Unsupported),
    /// evm2 does not do it.
    Refused(String),
    /// The core failed.
    Failed(String),
}

impl From<NotRun> for Halt {
    fn from(why: NotRun) -> Self {
        match why {
            NotRun::BrokeOff => Self::Refused(BROKE_OFF.into()),
            NotRun::Unsupported(why) => why.into(),
        }
    }
}

impl From<Unsupported> for Halt {
    fn from(why: Unsupported) -> Self {
        match why {
            Unsupported::Account(_) | Unsupported::Slot(..) => Self::Missing(why),
            why => Self::Refused(why.to_string()),
        }
    }
}

const BROKE_OFF: &str = "evm2 broke off";
const DEAD: &str = "evm2 broke off and its machine cannot start again";
const NO_CONTRACT: &str = "there is no contract at the target";

/// Why a batch ends.
enum Stop {
    /// Its time or calls are up, or Haskell has to do something with the counts.
    Enough,
    GoesBack(Box<Open>),
    Missing(Unsupported),
    Refused(Box<Open>, String),
}

/// Sums of the runs that ended and stay.
#[derive(Default)]
struct Sums {
    runs: u64,
    calls: u64,
    gas: u64,
    functions: BTreeMap<(Address, [u8; 4]), Function>,
    /// The calls that are not known to be an exact encoding.
    others: Vec<Other>,
}

struct Other {
    target: Address,
    calldata: Bytes,
    reverted: bool,
    output: Bytes,
    /// How many reverts of its function came before, see `Function::order`.
    reverts_before: usize,
}

#[derive(Default)]
struct Function {
    calls: u64,
    successes: u64,
    /// Lengths of the calldata.
    shortest: u64,
    longest: u64,
    /// Of successful calls, and of reverted ones.
    arguments: [Vec<Argument>; 2],
    /// Outputs of reverts and their counts, and which one came when.
    reverts: Vec<(Bytes, u64)>,
    numbers: HashMap<Bytes, usize>,
    order: Vec<usize>,
}

/// The values of an argument.
#[derive(Clone, Default)]
enum Argument {
    #[default]
    Nothing,
    Unsigned { count: u64, smallest: U256, largest: U256 },
    Signed { count: u64, smallest: I256, largest: I256 },
    Bool { yes: u64, no: u64 },
}

/// Prepares a core for `evm2_core_runs`. Once, when the state after setUp is known.
///
/// Input:
/// 1. the block after setUp, six numbers as in `evm2_machine_call`
/// 2. gas of a call (word)
/// 3. what is taken from it before the call: at least, for each zero byte of the calldata, for each
///    other byte (three words)
/// 4. after how many calls the invariants are asked (maybe word); 0: only at the end of a run;
///    nothing: never
/// 5. nothing, or the longest waits that the core chooses, seconds and blocks (0, or 1 and two numbers;
///    missing: nothing). With them the time that a reverted call passed with `warp` and `roll` stays, as
///    in Foundry (crates/evm/evm/src/executors/mod.rs:870-889): the next call of the run waits for so
///    long in addition, and questions before it are asked at that time. The core hears nothing of it. Calls that go back have it in their waits, but
///    not those that lead to a saved state: there it has to be added again. Files of the start corpus
///    are played as they are.
///
/// Answer: 0.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_core_setup(core: *mut Hosted, input: *const u64, len: usize, out_len: *mut usize) -> *mut u64 {
    let setup = |core: &mut Working| {
        let mut input = unsafe { reader(input, len) };
        core.runs = Some(Runs {
            first: read_block(&mut input),
            gas: input.u64(),
            base_gas: input.u64(),
            zero_byte_gas: input.u64(),
            other_byte_gas: input.u64(),
            every: maybe_word(&mut input),
            keeps_time: (!input.is_empty() && input.u64() != 0).then(|| [input.word(), input.word()]),
            saved: BTreeMap::new(),
            open: None,
        });
        Ok(ok(|_| ()))
    };
    unsafe { answer(core, out_len, setup) }
}

/// Makes runs until one of them goes back, or time or calls are up.
///
/// Input:
/// 1. milliseconds (maybe word). When they are over the batch ends after the present call, also in
///    the middle of a run. The next batch goes on there. At least one call is made.
/// 2. calls (maybe word): no new run begins once calls and runs of this batch, as in the sums, are so
///    many together. 0: only the open run is finished.
/// 3. the how manieth run that ends in this batch goes back for hevm (maybe word), 1 is the first
/// 4. every run goes back, with what Haskell needs to compare both paths (flag)
/// 5. the signs of a failure. A *topic* is a number, the first one of an event; all events count that
///    were emitted, also in frames that reverted.
///    1. topics that are a sign in any call (list of number)
///    2. topics that are a sign in a function that is looked at, and in a question (list of number)
///    3. pieces of the output of a revert there (list of: place of the first byte as word, bytes)
///    4. functions that are not looked at (list of: address, selector as a word). All others are, also
///       calldata without a selector.
///    5. questions (list of: sender, target, list of: flag, calldata as bytes), with the gas of a call
///       and the gas price 0. With the flag any revert is a sign. Asked after every so many calls of a run
///       and at its end, as `evalSeq` does, not where it begins. No more once it is known that the run
///       goes back, unless 4.
///
/// Answer: the reason, then the sums, then a word, then for the reasons 1 and 4 the run.
/// - 0: time or calls are up, or the word behind the sums is not 0. Then whether a run is open (flag).
/// - 1: a run goes back. The core has ended it.
/// - 2, 3: an account (address) or a slot (address, number) of the live chain is missing. Learn it and
///   go on with the next batch.
/// - 4: evm2 refuses a call or broke off. Then why (text). The run is not over for the core. Make its
///   calls again, without telling the core. If the run has a call without an end, the core waits for
///   it: that one goes to `evm2_core_call`, or to hevm and `evm2_core_tell_plain`. Then go on with
///   `evm2_core_next` until `evm2_core_end`.
/// - 5: the core failed (text), as everywhere. The sums of this batch are lost.
///
/// *Sums*, only of runs that ended and did not go back:
/// 1. runs, calls, gas used, with what was taken before the calls (three words)
/// 2. functions (list of), only their calls whose calldata is an exact encoding:
///    1. address, selector as a word
///    2. calls, successes, length of the shortest and the longest calldata, selector included (words)
///    3. arguments of the successful calls, then those of the reverted ones (two lists of argument).
///       A list is empty if there was no such call. An *argument* is 0: neither a number nor a bool;
///       1: uint, 2: int, each with count (word), smallest and largest (number, the word of the ABI);
///       3: bool, with the counts of true and of false (words)
///    4. outputs of the reverts (list of: bytes, count), in the order in which they first came
///    5. the number in that list for each revert, one after the other (list of word)
/// 3. calls that are not known to be an exact encoding (list of): address, calldata (bytes), reverted
///    (flag), output (bytes), and how many entries of 2.5 of the same function came before it (word)
///
/// The *word* is what the last word of `evm2_machine_call` before the advice of the core is: 1: the
/// numbers of the codes start again with the next call, 2: take the counts first, with
/// `evm2_machine_counts`. They have no entries of runs that are open or went back.
///
/// The *run*:
/// 1. why it goes back (list of: kind as word, number of the call as word, counted from 1).
///    0: the call was new to this machine, that is a block, a jump, or how a
///    call ended at its last instruction; 1: sign; 2: a question about the state after the call; 3: its
///    turn for hevm; 4: input 4; 5: what the run had reached was forgotten between two batches. For
///    3 to 5 the number is that of the last call. Empty for the reason 4.
/// 2. calls that lead to the state where it begins (list of call)
/// 3. its calls (list of): call, exact encoding (flag), reverted (flag), gas used (word), output (bytes)
/// 4. a call without an end (0, or 1, call, exact encoding as flag)
/// 5. with input 4 and the reason 1, otherwise nothing: the sums of this run alone; its line hits as a
///    list of word, which is what `evm2_machine_counts` would write; what its calls changed, one call
///    after the other, as `evm2_machine_call` writes changes. Numbers of codes are those of the
///    next `evm2_machine_call`, so read the line hits after the run was made again.
///
/// Example, a run that goes back because its second and last call was new, with waits of zero:
/// ```text
/// 1                       a run goes back
/// 0 0 0   0   0           no runs, calls, gas; no functions; no other calls
/// 0                       nothing to do with the counts
/// 1   0 2                 one reason: new, call 2
/// 0                       it begins after setUp
/// 2                       two calls
///   sender target value seconds blocks gas-price (4 words each)   4 selector   1  0  21064   0
///   sender target value seconds blocks gas-price (4 words each)   4 selector   1  1  23870   4 message
/// 0                       no call without an end
/// ```
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_core_runs(
    core: *mut Hosted,
    machine: *mut Machine,
    input: *const u64,
    len: usize,
    out_len: *mut usize,
) -> *mut u64 {
    let batch = |core: &mut Working, machine: &mut Machine| {
        if machine.dead {
            return Err(DEAD.into());
        }
        core.batch(machine, &mut unsafe { reader(input, len) })
    };
    unsafe { answer_with_machine(core, machine, out_len, batch) }
}

fn maybe_word(input: &mut Reader<'_>) -> Option<u64> {
    (input.u64() != 0).then(|| input.u64())
}

fn selector(calldata: &[u8]) -> Option<[u8; 4]> {
    calldata.first_chunk().copied()
}

impl Order {
    /// `gas`: of a call.
    fn read(input: &mut Reader<'_>, gas: u64) -> Self {
        Self {
            until: maybe_word(input).map(|most| Instant::now() + Duration::from_millis(most)),
            most_calls: maybe_word(input),
            turn: maybe_word(input),
            compare: input.u64() != 0,
            signs: Signs::read(input),
            questions: many(input, |input| Questions::read(input, gas)),
        }
    }
}

impl Signs {
    fn read(input: &mut Reader<'_>) -> Self {
        let topic = |input: &mut Reader<'_>| B256::from(input.word());
        let function = |input: &mut Reader<'_>| (input.address(), (input.u64() as u32).to_be_bytes());
        Self {
            anywhere: many(input, topic),
            topics: many(input, topic),
            outputs: many(input, |input| (input.u64() as usize, input.bytes())),
            closed: many(input, function).into_iter().collect(),
        }
    }

    /// Whether a function or question that is looked at may have failed.
    fn seen_in(&self, logs: &[Log], reverted: bool, output: &[u8]) -> bool {
        has_topic(logs, &self.topics)
            || reverted && self.outputs.iter().any(|(at, piece)| output.get(*at..).is_some_and(|rest| rest.starts_with(piece)))
    }

    fn seen_in_call(&self, call: &Call, done: &Done) -> bool {
        let closed = selector(&call.calldata).is_some_and(|selector| self.closed.contains(&(call.target, selector)));
        has_topic(&done.logs, &self.anywhere) || !closed && self.seen_in(&done.logs, !done.stop.is_success(), &done.output)
    }
}

fn has_topic(logs: &[Log], topics: &[B256]) -> bool {
    logs.iter().any(|log| log.data.topics().first().is_some_and(|topic| topics.contains(topic)))
}

impl Questions {
    fn read(input: &mut Reader<'_>, gas: u64) -> Self {
        let (sender, target) = (input.address(), input.address());
        let (reverts, calldata): (Vec<_>, Vec<_>) = many(input, |input| (input.u64() != 0, input.bytes())).into_iter().unzip();
        let mut out = Writer::default();
        write_block(&mut out, &Block::default());
        out.address(&sender);
        out.address(&target);
        out.u64(gas);
        out.word(&U256::ZERO);
        out.u64(calldata.len() as u64);
        calldata.iter().for_each(|calldata| out.bytes(calldata));
        Self { target, reverts, input: out.0 }
    }

    /// Whether one of them has a sign.
    fn ask(&mut self, machine: &mut Machine, block: &Block, signs: &Signs) -> Result<bool, Halt> {
        if !machine.has(&self.target)? {
            return Ok(true);
        }
        let mut now = Writer::default();
        write_block(&mut now, block);
        self.input[..now.0.len()].copy_from_slice(&now.0);
        let input = unsafe { reader(self.input.as_ptr(), self.input.len()) };
        let Ok(answers) = catch_unwind(AssertUnwindSafe(|| check(machine, input))) else {
            recover_or_kill(machine);
            // The run goes on after the questions, and that needs a machine.
            return if machine.dead { Err(Halt::Failed(DEAD.into())) } else { Ok(true) };
        };
        let mut answers = unsafe { reader(answers.0[2..].as_ptr(), answers.0.len() - 2) };
        let mut sign = false;
        for any_revert in &self.reverts {
            match answers.u64() {
                ended @ (0 | 1) => {
                    let (reverted, output, logs) = (ended == 1, answers.bytes(), read_logs(&mut answers));
                    sign |= reverted && *any_revert || signs.seen_in(&logs, reverted, &output);
                }
                2 => {
                    answers.bytes();
                    sign = true;
                }
                _ => match answers.u64() {
                    1 => return Err(Unsupported::Account(answers.address()).into()),
                    2 => return Err(Unsupported::Slot(answers.address(), answers.word()).into()),
                    _ => {
                        answers.bytes();
                        sign = true;
                    }
                },
            }
        }
        Ok(sign)
    }
}

fn write_block(out: &mut Writer, block: &Block) {
    out.word(&block.number);
    out.word(&block.timestamp);
    out.address(&block.coinbase);
    [block.base_fee, block.randao, block.gas_limit].iter().for_each(|number| out.word(number));
}

fn read_logs(input: &mut Reader<'_>) -> Vec<Log> {
    many(input, |input| {
        let address = input.address();
        let topics = many(input, |input| B256::from(input.word()));
        Log::new_unchecked(address, topics, input.bytes())
    })
}

impl Working {
    fn batch(&mut self, machine: &mut Machine, input: &mut Reader<'_>) -> Result<Writer, String> {
        let mut runs = self.runs.take().ok_or("evm2_core_setup comes before evm2_core_runs")?;
        let mut order = Order::read(input, runs.gas);
        let mut sums = Sums::default();
        let stop = self.play(&mut runs, machine, &mut order, &mut sums)?;
        // The numbers of the codes have to stay while a run is open.
        let then = if runs.open.is_none() { machine.seen().after_call() } else { 0 };

        let mut out = Writer::default();
        match &stop {
            Stop::Enough => out.0.extend([0, runs.open.is_some() as u64]),
            Stop::GoesBack(_) => out.u64(1),
            Stop::Missing(Unsupported::Slot(address, key)) => {
                out.u64(3);
                out.address(address);
                out.word(key);
            }
            Stop::Missing(Unsupported::Account(address)) => {
                out.u64(2);
                out.address(address);
            }
            Stop::Missing(why) => return Err(format!("{why} is nothing to learn")),
            Stop::Refused(_, why) => {
                out.u64(4);
                out.bytes(why.as_bytes());
            }
        }
        sums.write(&mut out);
        out.u64(then);
        match stop {
            Stop::GoesBack(run) => {
                run.write(&mut out);
                if order.compare {
                    run.write_compared(&mut out, machine);
                }
                run.leave_nothing(machine);
            }
            Stop::Refused(run, _) => {
                run.write(&mut out);
                run.leave_nothing(machine);
            }
            Stop::Enough | Stop::Missing(_) => {}
        }
        self.runs = Some(runs);
        Ok(out)
    }

    fn play(&mut self, runs: &mut Runs, machine: &mut Machine, order: &mut Order, sums: &mut Sums) -> Result<Stop, String> {
        let mut ended = 0;
        loop {
            let mut run = match runs.open.take() {
                Some(run) => run,
                None if order.most_calls.is_some_and(|most| sums.calls + sums.runs >= most) => return Ok(Stop::Enough),
                None => {
                    // Haskell was told so at the end of the last batch. No call of a run does it.
                    machine.before_call();
                    let start = self.begin();
                    let keeps_time = runs.keeps_time.filter(|_| self.mail.file().is_none());
                    Open::new(start, keeps_time, machine)
                }
            };
            match self.step(&mut run, runs, machine, order) {
                Ok(()) => {}
                Err(Halt::Missing(why)) => {
                    runs.open = Some(run);
                    return Ok(Stop::Missing(why));
                }
                Err(Halt::Refused(why)) => {
                    run.why.clear();
                    return Ok(Stop::Refused(Box::new(run), why));
                }
                Err(Halt::Failed(why)) => return Err(why),
            }
            if !run.over {
                runs.open = Some(run);
            } else {
                self.end(true)?;
                ended += 1;
                let last = run.calls.len() as u64;
                run.why.extend((order.turn == Some(ended)).then_some((TURN, last)));
                run.why.extend(order.compare.then_some((WANTED, last)));
                run.look_whether_forgotten(machine);
                if !run.why.is_empty() {
                    return Ok(Stop::GoesBack(Box::new(run)));
                }
                sums.add(&run.calls);
                machine.seen().keep_run(run.seen);
                if machine.seen().after_call() != 0 {
                    return Ok(Stop::Enough);
                }
            }
            if order.until.is_some_and(|until| Instant::now() >= until) {
                return Ok(Stop::Enough);
            }
        }
    }

    /// Asks the questions that are due and makes the next call, or finds that the run is over. It may be
    /// done again after an `Err`.
    fn step(&mut self, run: &mut Open, runs: &mut Runs, machine: &mut Machine, order: &mut Order) -> Result<(), Halt> {
        run.bring_back(runs, machine)?;
        let made = run.calls.len() as u64;
        // Not where the run begins, as in Foundry, which asks there only before a worker's first run:
        // crates/evm/evm/src/executors/invariant/mod.rs:1887-1898
        let due = made > 0 && runs.every.is_some_and(|every| every > 0 && made % every == 0);
        if due && !(runs.every == Some(1) && run.is_as_before()) {
            run.ask(machine, order)?;
        }
        if run.next.is_none() && !run.has_its_calls {
            match self.next().map_err(Halt::Failed)? {
                Next::Call(mut call) => {
                    run.wait_longer(&mut call);
                    let arguments = self.arguments_of(&call);
                    run.next = Some((call, arguments));
                }
                Next::Finished | Next::GivenUp => run.has_its_calls = true,
            }
        }
        let Some((call, _)) = &run.next else {
            if runs.every.is_some() && !due {
                run.ask(machine, order)?;
            }
            run.over = true;
            return Ok(());
        };

        if !machine.has(&call.target)? {
            return Err(Halt::Refused(NO_CONTRACT.into()));
        }
        let block = after_wait(run.block, call);
        let (tx, gas_taken) = runs.transaction(call);
        let gas = tx.gas;
        run.look_whether_forgotten(machine);
        machine.seen().begin_call_of_run(std::mem::take(&mut run.seen));
        let mut new = false;
        let result = self.run(machine, block, tx, |machine, done| {
            (run.seen, new) = machine.seen().end_call_of_run(done.map(|done| (done.last, ending(done))));
            run.uses = Some(machine.uses);
        });
        let (done, told) = result?;
        if order.compare {
            machine.keep();
            run.changes.append(&mut machine.changes);
        } else {
            machine.keep_unread();
        }

        let (call, arguments) = run.next.take().expect("just made");
        run.asked = false;
        run.made += 1;
        run.why.extend(new.then_some((NEW, made + 1)));
        run.why.extend(order.signs.seen_in_call(&call, &done).then_some((SIGN, made + 1)));
        run.passed = run.passed_in(&block, &done);
        run.block = block_after(block, &done);
        told.drop_states.iter().for_each(|number| drop(runs.saved.remove(number)));
        if let Some(number) = told.save_state {
            runs.saved.insert(number, (machine.save(), run.block));
        }
        let gas_used = gas_taken + gas - done.gas_left;
        run.calls.push(Played { call, arguments, reverted: !done.stop.is_success(), gas_used, output: done.output });
        Ok(())
    }
}

impl Runs {
    /// The core dropped these states on the other path.
    pub fn drop_states(&mut self, numbers: &[u32]) {
        numbers.iter().for_each(|number| drop(self.saved.remove(number)));
    }

    pub fn forget_open_run(&mut self) {
        self.open = None;
    }

    pub fn is_open(&self) -> bool {
        self.open.is_some()
    }

    /// The call as the machine takes it, and the gas that is taken before it.
    fn transaction(&self, call: &Call) -> (Tx, u64) {
        let zeros = call.calldata.iter().filter(|byte| **byte == 0).count() as u64;
        let others = call.calldata.len() as u64 - zeros;
        let taken = self.gas.min(self.base_gas + zeros * self.zero_byte_gas + others * self.other_byte_gas);
        let tx = Tx {
            sender: call.sender,
            target: call.target,
            input: call.calldata.clone(),
            value: call.value.unwrap_or_default(),
            gas: self.gas - taken,
            gas_price: U256::from(call.gas_price.unwrap_or_default()),
        };
        (tx, taken)
    }
}

fn after_wait(mut block: Block, call: &Call) -> Block {
    block.timestamp += call.wait_seconds.unwrap_or_default();
    block.number += call.wait_blocks.unwrap_or_default();
    block
}

/// What `warp` and `roll` did goes with a reverted call, the wait before it stays.
fn block_after(block: Block, done: &Done) -> Block {
    if done.stop.is_success() { Block { number: done.number, timestamp: done.timestamp, ..block } } else { block }
}

impl Open {
    fn new(start: RunStart, keeps_time: Option<[U256; 2]>, machine: &mut Machine) -> Self {
        Self {
            start,
            calls: Vec::new(),
            next: None,
            has_its_calls: false,
            over: false,
            asked: false,
            why: Vec::new(),
            block: Block::default(),
            keeps_time,
            passed: Default::default(),
            made: 0,
            uses: None,
            seen: OfRun::default(),
            generation: machine.seen().generation,
            changes: Vec::new(),
        }
    }

    /// The time that a call passed if it reverted and the time stays.
    fn passed_in(&self, block: &Block, done: &Done) -> [U256; 2] {
        if self.keeps_time.is_none() || done.stop.is_success() {
            return Default::default();
        }
        [done.timestamp.saturating_sub(block.timestamp), done.number.saturating_sub(block.number)]
    }

    /// In hevm that time goes with the call. As a wait of the next one it is part of the sequence, so hevm
    /// can confirm what fails after it. A wait over the limit is from a sequence that was kept with such
    /// time in it, and does not get it again, or it would grow each time that a change of it is kept.
    fn wait_longer(&self, call: &mut Call) {
        let Some(longest) = self.keeps_time else { return };
        let waits = [&mut call.wait_seconds, &mut call.wait_blocks];
        for (wait, (passed, longest)) in waits.into_iter().zip(self.passed.into_iter().zip(longest)) {
            let own = wait.unwrap_or_default();
            if !passed.is_zero() && own <= longest {
                *wait = Some(own.wrapping_add(passed));
            }
        }
    }

    /// The last call reverted and there was no wait before it, so the state is that before the call.
    fn is_as_before(&self) -> bool {
        let waited = |call: &Call| [call.wait_seconds, call.wait_blocks].iter().flatten().any(|wait| !wait.is_zero());
        self.calls.last().is_some_and(|last| last.reverted && !waited(&last.call)) && self.passed == [U256::ZERO; 2]
    }

    /// Gives the machine the state of this run if it has another one: a saved one if there is one, and
    /// then the calls after that.
    fn bring_back(&mut self, runs: &Runs, machine: &mut Machine) -> Result<(), Halt> {
        if self.uses != Some(machine.uses) {
            match self.start.saved_state.and_then(|number| runs.saved.get(&number)) {
                Some((state, block)) => {
                    machine.restore(state);
                    (self.block, self.made) = (*block, self.start.prefix.len());
                }
                None => {
                    machine.reset(Default::default());
                    machine.track();
                    (self.block, self.made) = (runs.first, 0);
                }
            }
            self.passed = Default::default();
            self.uses = Some(machine.uses);
        }
        let calls = self.start.prefix.iter().chain(self.calls.iter().map(|played| &played.call));
        for call in calls.skip(self.made) {
            let mut call = call.clone();
            if self.made < self.start.prefix.len() {
                self.wait_longer(&mut call);
            }
            if !machine.has(&call.target)? {
                return Err(Halt::Refused(NO_CONTRACT.into()));
            }
            let (block, tx) = (after_wait(self.block, &call), runs.transaction(&call).0);
            let Ok(result) = catch_unwind(AssertUnwindSafe(|| machine.repeat(block, &tx))) else {
                recover_or_kill(machine);
                return Err(Halt::Refused(BROKE_OFF.into()));
            };
            self.uses = Some(machine.uses);
            let done = result?;
            self.passed = self.passed_in(&block, &done);
            self.block = block_after(block, &done);
            self.made += 1;
        }
        Ok(())
    }

    /// Asks all questions about the present state, once.
    fn ask(&mut self, machine: &mut Machine, order: &mut Order) -> Result<(), Halt> {
        if self.asked || !self.why.is_empty() && !order.compare {
            return Ok(());
        }
        let [seconds, blocks] = self.passed;
        let block = Block { timestamp: self.block.timestamp + seconds, number: self.block.number + blocks, ..self.block };
        let mut sign = false;
        for questions in &mut order.questions {
            sign |= questions.ask(machine, &block, &order.signs)?;
        }
        self.asked = true;
        self.why.extend(sign.then_some((QUESTION, self.calls.len() as u64)));
        Ok(())
    }

    /// Haskell may have made the machine forget between two batches, for a call of its own. Then nobody
    /// knows any more what this run reached first, and it goes back.
    fn look_whether_forgotten(&mut self, machine: &mut Machine) {
        if self.generation != machine.seen().generation {
            (self.seen, self.generation) = (OfRun::default(), machine.seen().generation);
            self.why.push((FORGOTTEN, self.calls.len() as u64));
        }
    }

    fn leave_nothing(self, machine: &mut Machine) {
        if self.generation == machine.seen().generation {
            machine.seen().undo_run(self.seen);
        }
    }

    fn write_compared(&self, out: &mut Writer, machine: &mut Machine) {
        let mut sums = Sums::default();
        sums.add(&self.calls);
        sums.write(out);
        let mut counts = Vec::new();
        machine.seen().counts_of_run(&self.seen, &mut counts);
        out.u64(counts.len() as u64);
        out.0.append(&mut counts);
        write_changes(out, &self.changes);
    }

    fn write(&self, out: &mut Writer) {
        out.u64(self.why.len() as u64);
        self.why.iter().for_each(|(kind, call)| out.0.extend([*kind, *call]));
        out.u64(self.start.prefix.len() as u64);
        self.start.prefix.iter().for_each(|call| write_core_call(out, call));
        out.u64(self.calls.len() as u64);
        for played in &self.calls {
            write_core_call(out, &played.call);
            out.0.extend([played.arguments.is_some() as u64, played.reverted as u64, played.gas_used]);
            out.bytes(&played.output);
        }
        out.u64(self.next.is_some() as u64);
        if let Some((call, arguments)) = &self.next {
            write_core_call(out, call);
            out.u64(arguments.is_some() as u64);
        }
    }
}

impl Sums {
    fn add(&mut self, calls: &[Played]) {
        self.runs += 1;
        self.calls += calls.len() as u64;
        for played in calls {
            self.gas += played.gas_used;
            let calldata = &played.call.calldata;
            let function = selector(calldata).map(|selector| (played.call.target, selector));
            match (&played.arguments, function) {
                (Some(DynSolValue::Tuple(arguments)), Some(function)) => {
                    self.functions.entry(function).or_default().add(played, arguments);
                }
                _ => self.others.push(Other {
                    target: played.call.target,
                    calldata: calldata.clone(),
                    reverted: played.reverted,
                    output: played.output.clone(),
                    reverts_before: function.and_then(|function| self.functions.get(&function)).map_or(0, |known| known.order.len()),
                }),
            }
        }
    }

    fn write(&self, out: &mut Writer) {
        out.0.extend([self.runs, self.calls, self.gas]);
        out.u64(self.functions.len() as u64);
        for ((target, selector), function) in &self.functions {
            out.address(target);
            out.u64(u32::from_be_bytes(*selector) as u64);
            out.0.extend([function.calls, function.successes, function.shortest, function.longest]);
            for arguments in &function.arguments {
                out.u64(arguments.len() as u64);
                arguments.iter().for_each(|argument| argument.write(out));
            }
            out.u64(function.reverts.len() as u64);
            for (output, count) in &function.reverts {
                out.bytes(output);
                out.u64(*count);
            }
            out.u64(function.order.len() as u64);
            out.0.extend(function.order.iter().map(|number| *number as u64));
        }
        out.u64(self.others.len() as u64);
        for other in &self.others {
            out.address(&other.target);
            out.bytes(&other.calldata);
            out.u64(other.reverted as u64);
            out.bytes(&other.output);
            out.u64(other.reverts_before as u64);
        }
    }
}

impl Function {
    fn add(&mut self, played: &Played, arguments: &[DynSolValue]) {
        let length = played.call.calldata.len() as u64;
        self.shortest = if self.calls == 0 { length } else { self.shortest.min(length) };
        self.longest = self.longest.max(length);
        self.calls += 1;
        self.successes += !played.reverted as u64;
        let known = &mut self.arguments[played.reverted as usize];
        known.resize_with(arguments.len(), Argument::default);
        known.iter_mut().zip(arguments).for_each(|(known, value)| known.add(value));
        if played.reverted {
            let number = *self.numbers.entry(played.output.clone()).or_insert(self.reverts.len());
            if number == self.reverts.len() {
                self.reverts.push((played.output.clone(), 0));
            }
            self.reverts[number].1 += 1;
            self.order.push(number);
        }
    }
}

impl Argument {
    /// An argument has the same type in every call.
    fn add(&mut self, value: &DynSolValue) {
        match (&mut *self, value) {
            (Self::Unsigned { count, smallest, largest }, DynSolValue::Uint(value, _)) => {
                (*count, *smallest, *largest) = (*count + 1, *value.min(smallest), *value.max(largest));
            }
            (Self::Signed { count, smallest, largest }, DynSolValue::Int(value, _)) => {
                (*count, *smallest, *largest) = (*count + 1, *value.min(smallest), *value.max(largest));
            }
            (Self::Bool { yes, no }, DynSolValue::Bool(value)) => *(if *value { yes } else { no }) += 1,
            (_, DynSolValue::Uint(value, _)) => *self = Self::Unsigned { count: 1, smallest: *value, largest: *value },
            (_, DynSolValue::Int(value, _)) => *self = Self::Signed { count: 1, smallest: *value, largest: *value },
            (_, DynSolValue::Bool(value)) => *self = Self::Bool { yes: *value as u64, no: !value as u64 },
            _ => {}
        }
    }

    fn write(&self, out: &mut Writer) {
        let mut number = |kind: u64, count: u64, smallest: U256, largest: U256| {
            out.0.extend([kind, count]);
            out.word(&smallest);
            out.word(&largest);
        };
        match *self {
            Self::Nothing => out.u64(0),
            Self::Unsigned { count, smallest, largest } => number(1, count, smallest, largest),
            Self::Signed { count, smallest, largest } => number(2, count, smallest.into_raw(), largest.into_raw()),
            Self::Bool { yes, no } => out.0.extend([3, yes, no]),
        }
    }
}
