//! Tests through the C functions, used as Echidna uses them.
use super::*;
use crate::{Account, exchange::AT_ONCE, ffi::*, write};
use foundry_core::Found;
use alloy_json_abi::{Function, StateMutability};
use alloy_primitives::hex;
use evm2::{bytecode::Bytecode, evm::AccountInfo};

mod whole_runs;

const TARGET: Address = Address::with_last_byte(0xC0);
const SENDERS: [Address; 2] = [Address::repeat_byte(1), Address::repeat_byte(2)];
const SET: &str = "function set(uint256,address)";
const DEPTH: u64 = 10;

/// An answer as the caller sees it.
fn take(function: impl FnOnce(*mut usize) -> *mut u64) -> Vec<u64> {
    let mut len = 0;
    let out = function(&mut len);
    let words = unsafe { std::slice::from_raw_parts(out, len) }.to_vec();
    unsafe { evm2_free(out, len) };
    words
}

/// What the tests change in the input of `evm2_core_new`.
#[derive(Clone, Copy)]
struct Given<'a> {
    seed: u64,
    worker: u64,
    workers: u64,
    exchange: Option<u64>,
    longest_wait: Option<u64>,
    max_value: Option<u64>,
    saved_states: bool,
    rejects: bool,
    items: &'a [&'a str],
    /// What comes behind the exchange.
    more: &'a [u64],
}

const USUAL: Given = Given {
    seed: 1,
    worker: 0,
    workers: 1,
    exchange: None,
    longest_wait: None,
    max_value: None,
    saved_states: false,
    rejects: false,
    items: &[SET],
    more: &[],
};

impl Given<'_> {
    fn words(&self) -> Writer {
        let mut out = Writer::default();
        out.0.extend([self.worker, self.workers]);
        out.word(&U256::from(self.seed));
        out.u64(DEPTH);
        maybe(&mut out, self.longest_wait);
        maybe(&mut out, self.longest_wait);
        out.u64(self.max_value.is_some() as u64);
        self.max_value.iter().for_each(|most| out.word(&U256::from(*most)));
        // gas price and the three limits
        out.0.extend([0; 4]);
        out.0.extend([self.saved_states as u64, 0]);
        out.u64(self.rejects as u64);
        out.u64(0);
        out.u64(SENDERS.len() as u64);
        SENDERS.iter().for_each(|sender| out.address(sender));
        out.u64(1);
        out.address(&TARGET);
        out.bytes(b"Target");
        out.u64(self.items.len() as u64);
        self.items.iter().for_each(|item| out.bytes(item.as_bytes()));
        // no literals
        out.0.extend([0; 3]);
        out.0.extend(self.exchange.or((!self.more.is_empty()).then_some(1)));
        out.0.extend(self.more);
        out
    }
}

/// A base, a machine and a core, as a worker has them.
struct Worker {
    base: *const Base,
    machine: *mut Machine,
    core: *mut Hosted,
    block: U256,
    time: U256,
}

/// Only for the test that uses it in one thread after the other.
unsafe impl Send for Worker {}

fn base(code: &[u8]) -> Base {
    let info = AccountInfo::default().with_code(Bytecode::new_legacy(Bytes::copy_from_slice(code)));
    let mut base = Base::default();
    base.accounts.insert(TARGET, Account { info: Some(info), complete: true, ..Default::default() });
    base
}

impl Worker {
    fn new(base: Base, given: Given) -> Self {
        Self::beside(&Arc::new(base), given)
    }

    /// One of several workers with the same base.
    fn beside(base: &Arc<Base>, given: Given) -> Self {
        let base = Arc::into_raw(base.clone());
        let machine = unsafe { evm2_machine_new(base) };
        unsafe { evm2_machine_count(machine) };
        let input = given.words().0;
        let made = take(|len| unsafe { evm2_core_new(base, input.as_ptr(), input.len(), len) });
        assert!(made[0] == 0 && made.len() == 2, "{}", error(&made));
        Self { base, machine, core: made[1] as *mut Hosted, block: U256::ZERO, time: U256::ZERO }
    }

    fn begin(&mut self) {
        (self.block, self.time) = (U256::ZERO, U256::ZERO);
        unsafe { evm2_machine_reset(self.machine, std::ptr::null(), 0) };
        self.begin_at();
    }

    /// Begins a run on the machine as it is, and says which file it replays.
    fn begin_at(&mut self) -> Option<u64> {
        let answer = take(|len| unsafe { evm2_core_begin(self.core, len) });
        assert_eq!(answer[..3], [0; 3]);
        match answer[3..] {
            [0] => None,
            [1, place] => Some(place),
            _ => panic!("{answer:?}"),
        }
    }

    fn next(&mut self) -> Vec<u64> {
        take(|len| unsafe { evm2_core_next(self.core, len) })
    }

    /// The input that runs an answer of `next`.
    fn input(&mut self, next: &[u64]) -> Vec<u64> {
        let call = read_core_call(&mut reader_of(&next[1..]));
        self.time += call.wait_seconds.unwrap_or_default();
        self.block += call.wait_blocks.unwrap_or_default();
        self.input_of(&call, 0)
    }

    fn input_of(&self, call: &Call, mode: u64) -> Vec<u64> {
        let mut out = Writer::default();
        for number in [self.block, self.time, U256::ZERO, U256::ZERO, U256::ZERO, U256::MAX] {
            out.word(&number);
        }
        out.address(&call.sender);
        out.address(&call.target);
        out.word(&call.value.unwrap_or_default());
        out.u64(1 << 30);
        out.word(&U256::ZERO);
        out.bytes(&call.calldata);
        out.u64(mode);
        out.0
    }

    fn run(&mut self, input: &[u64]) -> Vec<u64> {
        take(|len| unsafe { evm2_core_call(self.core, self.machine, input.as_ptr(), input.len(), len) })
    }

    fn run_plainly(&mut self, input: &[u64]) -> Vec<u64> {
        take(|len| unsafe { evm2_machine_call(self.machine, input.as_ptr(), input.len(), len) })
    }

    /// A whole run. Gives back the largest value that it wrote into slot 1.
    fn run_all(&mut self) -> U256 {
        let mut largest = U256::ZERO;
        self.begin();
        while self.step().is_some() {
            for change in unsafe { &(*self.machine).changes } {
                let slot = change.slots.iter().find(|(key, _)| *key == U256::ONE);
                largest = largest.max(slot.map_or(U256::ZERO, |(_, value)| *value));
            }
        }
        assert_eq!(self.end()[0], 0);
        largest
    }

    /// Finds passed on, received and dropped.
    fn mail(&mut self) -> [u64; 3] {
        self.stats()[9..12].try_into().unwrap()
    }

    /// Sequences of the start corpus that this worker does not know yet, and all of them.
    fn files_left(&mut self) -> [u64; 2] {
        self.stats()[12..14].try_into().unwrap()
    }

    fn corpus(&mut self) -> u64 {
        self.stats()[3]
    }

    fn core_is_first(&mut self) -> bool {
        self.working().core.wants().compared
    }

    fn working(&mut self) -> &mut Working {
        unsafe { &mut *self.core }.working.as_mut().ok().unwrap()
    }

    /// One call of a run, or none if the run has its calls.
    fn step(&mut self) -> Option<Call> {
        let next = self.next();
        if next == [1] {
            return None;
        }
        let input = self.input(&next);
        let answer = self.run(&input);
        assert_eq!(answer[0], 0, "{}", error(&answer));
        Some(read_core_call(&mut reader_of(&next[1..])))
    }

    /// A run with all its calls.
    fn whole_run(&mut self) -> Vec<Call> {
        self.begin();
        let calls = std::iter::from_fn(|| self.step()).collect();
        assert_eq!(self.end()[0], 0);
        calls
    }

    fn import(&mut self, sequence: &[Call]) -> Vec<u64> {
        let mut out = Writer::default();
        out.u64(sequence.len() as u64);
        sequence.iter().for_each(|call| write_core_call(&mut out, call));
        take(|len| unsafe { evm2_core_import(self.core, out.0.as_ptr(), out.0.len(), len) })
    }

    fn tell_plain(&mut self, outcome: u64) -> Vec<u64> {
        take(|len| unsafe { evm2_core_tell_plain(self.core, [outcome, 0].as_ptr(), 2, len) })
    }

    fn end(&mut self) -> Vec<u64> {
        take(|len| unsafe { evm2_core_end(self.core, 1, len) })
    }

    fn stats(&mut self) -> Vec<u64> {
        take(|len| unsafe { evm2_core_stats(self.core, len) })
    }

    fn counts(&mut self) -> Vec<u64> {
        take(|len| unsafe { evm2_machine_counts(self.machine, len) })
    }

    /// What the last call wrote into slot 0, otherwise 0.
    fn first_slot(&mut self) -> U256 {
        let mut slot = None;
        for change in &unsafe { &*self.machine }.changes {
            slot = change.slots.iter().find(|(key, _)| key.is_zero()).map(|(_, value)| *value).or(slot);
        }
        slot.unwrap_or_default()
    }
}

impl Drop for Worker {
    fn drop(&mut self) {
        unsafe {
            evm2_core_free(self.core);
            drop(Box::from_raw(self.machine));
            drop(Arc::from_raw(self.base));
        }
    }
}

fn reader_of(words: &[u64]) -> Reader<'_> {
    unsafe { reader(words.as_ptr(), words.len()) }
}

fn error(answer: &[u64]) -> String {
    if answer[0] == 5 { string(&mut reader_of(&answer[1..])) } else { String::new() }
}

/// Writes 1 into slot 0 if `argument + 0x11223344 == 0x5566778899aabbcc`. Neither number is the
/// answer, so it takes a second run with a changed argument to find it.
fn sum() -> Vec<u8> {
    // PUSH1 4, CALLDATALOAD, PUSH4 .., ADD, PUSH8 .., EQ, PUSH1 26, JUMPI, STOP, 3 x STOP,
    // JUMPDEST, PUSH1 1, PUSH0, SSTORE, STOP
    hex!("600435631122334401675566778899aabbcc14601a57000000005b60015f5500").to_vec()
}

/// `evm2_core_call` answers as `evm2_machine_call`, word for word, also for calls that the core ran
/// again: these runs must take neither coverage nor counts away.
#[test]
fn echidna_gets_the_same_answer_with_a_core() {
    let mut worker = Worker::new(base(&sum()), USUAL);
    let mut plain = Worker::new(base(&sum()), USUAL);
    let mut solved = false;
    for _ in 0..200 {
        worker.begin();
        plain.begin();
        for _ in 0..DEPTH {
            let next = worker.next();
            let input = worker.input(&next);
            let (answer, wanted) = (worker.run(&input), plain.run_plainly(&input));
            assert_eq!(answer[0], 0, "{}", error(&answer));
            assert_eq!(answer[..wanted.len()], wanted);
            assert_eq!(answer[wanted.len() + 1..], [0, 0], "no states");
            solved |= worker.first_slot() == U256::ONE;
        }
        assert_eq!(worker.next(), [1]);
        assert_eq!(worker.end()[0], 0);
    }
    assert!(solved, "the core did not run calls again");
    assert_eq!(worker.counts(), plain.counts());
}

/// After too many codes the numbers of the codes and the counts start again with the next run of a
/// call. Echidna has to take the counts before that, so the core must not run anything in between.
#[test]
fn counts_of_a_call_with_many_codes_are_still_there_after_it() {
    // PUSH0
    // JUMPDEST, DUP1, PUSH0, MSTORE, PUSH1 32, PUSH0, PUSH0, CREATE, POP: a code that is the number
    // PUSH1 1, ADD, DUP1, PUSH2 3200, GT, PUSH1 1, JUMPI
    // PUSH1 4, CALLDATALOAD, PUSH2 0x1234, EQ, PUSH1 33, JUMPI, STOP, JUMPDEST, STOP
    let code = hex!("5f5b805f5260205f5ff05060010180610c801160015760043561123414602157005b00");
    assert_eq!(code[33], 0x5b);
    let mut worker = Worker::new(base(&code), USUAL);
    let mut plain = Worker::new(base(&code), USUAL);
    worker.begin();
    plain.begin();
    for _ in 0..2 {
        let next = worker.next();
        let input = worker.input(&next);
        let (answer, wanted) = (worker.run(&input), plain.run_plainly(&input));
        assert_eq!(wanted.last(), Some(&3), "forget the numbers, and take the counts before");
        assert_eq!(answer[wanted.len() - 1], 3);
        assert_eq!(worker.counts(), plain.counts());
    }
}

#[test]
fn a_core_that_breaks_off_leaves_a_machine_that_works() {
    // PUSH1 1, PUSH0, SSTORE, STOP
    let mut worker = Worker::new(base(&hex!("60015f5500")), USUAL);
    worker.begin();
    let next = worker.next();
    let input = worker.input(&next);
    // Without its run the core panics when it is told of the call, which waits in the machine then.
    let core = unsafe { &mut *worker.core };
    core.working.as_mut().ok().unwrap().core.end_run(false);
    let answer = worker.run(&input);
    assert!(error(&answer).contains("begin_run comes first"), "{answer:?}");
    // The core stays broken and says why, and the machine goes on from the state after setUp.
    assert_eq!(worker.next(), answer);
    assert_eq!(worker.stats(), answer);
    assert_eq!(worker.run(&input), answer);
    assert_eq!(worker.run_plainly(&input)[0], 0);
    assert_eq!(worker.first_slot(), U256::ONE);
}

#[test]
fn evm2_that_breaks_off_in_a_call_leaves_the_core_at_work() {
    let mut worker = Worker::new(base(&hex!("5f5460015500")), USUAL);
    worker.begin();
    let next = worker.next();
    let input = worker.input(&next);
    unsafe { &mut *worker.machine }.watcher().panic_in_hook = true;
    assert_eq!(worker.run(&input), [4]);
    assert_eq!(unsafe { &*worker.machine }.generation, 1);
    // hevm runs it, and the next call is one for evm2 again.
    assert_eq!(worker.tell_plain(0)[0], 0);
    assert!(worker.step().is_some());
}

#[test]
fn a_dead_machine_is_an_answer() {
    let mut worker = Worker::new(base(&sum()), USUAL);
    worker.begin();
    let next = worker.next();
    let input = worker.input(&next);
    unsafe { &mut *worker.machine }.dead = true;
    let (core, machine) = (worker.core, worker.machine);
    let runs = |machine| take(|len| unsafe { runs::evm2_core_runs(core, machine, std::ptr::null(), 0, len) });
    let call = |machine| take(|len| unsafe { evm2_core_call(core, machine, input.as_ptr(), input.len(), len) });
    // It is the same without a machine.
    for machine in [machine, std::ptr::null_mut()] {
        assert_eq!(call(machine), [6]);
        assert_eq!(runs(machine), [6]);
    }
    assert!(unsafe { &*machine }.dead);
    // The core was not asked, so it did not fail.
    assert_eq!(worker.tell_plain(0)[0], 0);
}

/// Here it is the number that overflows when the machine is replaced.
#[test]
#[cfg(debug_assertions)]
fn a_machine_that_dies_in_a_call_of_the_core_is_an_answer() {
    let mut worker = Worker::new(base(&sum()), USUAL);
    worker.begin();
    let next = worker.next();
    let input = worker.input(&next);
    let machine = unsafe { &mut *worker.machine };
    machine.watcher().panic_in_hook = true;
    machine.seen().generation = u64::MAX;
    assert_eq!(worker.run(&input), [6]);
    assert!(unsafe { &*worker.machine }.dead);
    assert_eq!(worker.tell_plain(0)[0], 0);
}

#[test]
fn no_core_or_input_is_an_error_and_not_the_end() {
    use std::ptr::{null, null_mut};
    let fails = |answer: Vec<u64>, text: &str| assert!(error(&answer).contains(text), "{answer:?}");
    fails(take(|len| unsafe { evm2_core_new(null(), null(), 0, len) }), "no base");
    fails(take(|len| unsafe { evm2_core_begin(null_mut(), len) }), "no core");
    fails(take(|len| unsafe { evm2_core_stats(null_mut(), len) }), "no core");
    unsafe { evm2_core_free(null_mut()) };

    // Each has a core of its own: it is of no use after the first error.
    let worker = || Worker::new(base(&sum()), USUAL);
    let (one, two, three) = (worker(), worker(), worker());
    fails(take(|len| unsafe { evm2_core_new(one.base, null(), 0, len) }), "short input");
    fails(take(|len| unsafe { evm2_core_import(one.core, [1 << 40].as_ptr(), 1, len) }), "short input");
    fails(take(|len| unsafe { evm2_core_tell_plain(two.core, null(), 0, len) }), "short input");
    fails(take(|len| unsafe { runs::evm2_core_setup(three.core, null(), 0, len) }), "short input");
}

#[test]
fn a_busy_core_or_machine_is_left_alone() {
    let mut worker = Worker::new(base(&sum()), USUAL);
    worker.begin();
    let next = worker.next();
    let input = worker.input(&next);
    let (core, machine) = (worker.core, worker.machine);
    let runs = || take(|len| unsafe { runs::evm2_core_runs(core, machine, std::ptr::null(), 0, len) });
    let busy = BusyGuard::try_acquire(unsafe { &(*machine).busy }).unwrap();
    assert_eq!(worker.run(&input), [7]);
    assert_eq!(runs(), [7]);
    drop(busy);
    let busy = BusyGuard::try_acquire(unsafe { &(*core).busy }).unwrap();
    assert_eq!(worker.run(&input), [7]);
    assert_eq!(runs(), [7]);
    assert_eq!(worker.next(), [7]);
    assert_eq!(worker.tell_plain(0), [7]);
    assert_eq!(worker.end(), [7]);
    assert_eq!(worker.stats(), [7]);
    drop(busy);
    // Neither of them was touched.
    assert_eq!(unsafe { &*worker.machine }.generation, 0);
    assert_eq!(worker.run(&input)[0], 0);
}

#[test]
fn a_wrong_order_is_an_error_and_not_a_panic() {
    let wrong = |does: &dyn Fn(&mut Worker) -> Vec<u64>, text: &str| {
        let mut worker = Worker::new(base(&sum()), USUAL);
        worker.begin();
        let answer = does(&mut worker);
        assert!(error(&answer).contains(text), "{:?}", error(&answer));
    };
    wrong(&|worker| (worker.next(), worker.next()).1, "before it was told");
    wrong(&|worker| (worker.next(), worker.end()).1, "before it was told");
    wrong(&|worker| worker.tell_plain(0), "did not give");
    let another = |worker: &mut Worker| {
        let next = worker.next();
        let mut input = worker.input(&next);
        // the first word of the arguments, behind the length of the calldata
        let at = input.len() - 2;
        input[at] ^= 1;
        worker.run(&input)
    };
    wrong(&another, "another call");
}

#[test]
fn a_function_that_cannot_be_read_is_an_error() {
    let input = Given { items: &["function set(uint256"], ..USUAL }.words().0;
    let base = base(&sum());
    let answer = take(|len| unsafe { evm2_core_new(&base, input.as_ptr(), input.len(), len) });
    assert!(error(&answer).contains("Target"), "{answer:?}");
}

/// Whether a thread does all of it or each step has its own, as with the threads of Haskell.
#[test]
fn a_worker_may_change_its_thread_between_two_steps() {
    let step = |mut worker: Worker, at: u64| {
        if at.is_multiple_of(DEPTH) {
            if at > 0 {
                worker.end();
            }
            worker.begin();
        }
        let next = worker.next();
        let input = worker.input(&next);
        let answer = worker.run(&input);
        (worker, [next, answer])
    };
    let given = Given { longest_wait: Some(1000), items: &[SET, "function other(bytes,int8[2])"], ..USUAL };
    let campaign = |threads: bool| {
        let (mut worker, mut out) = (Worker::new(base(&sum()), given), Vec::new());
        for at in 0..1000 {
            let did;
            (worker, did) = if threads {
                std::thread::spawn(move || step(worker, at)).join().unwrap()
            } else {
                step(worker, at)
            };
            out.extend(did);
        }
        out.push(worker.stats());
        out
    };
    assert!(campaign(true) == campaign(false));
}

#[test]
fn the_core_is_told_once_when_a_value_of_a_live_chain_was_missing() {
    // PUSH1 7, SLOAD, PUSH0, SSTORE, STOP
    let mut live = base(&hex!("6007545f5500"));
    live.live = true;
    live.accounts.get_mut(&TARGET).unwrap().complete = false;
    let mut worker = Worker::new(live, USUAL);
    worker.begin();
    let next = worker.next();
    let input = worker.input(&next);
    let mut missing = Vec::new();
    let answer = loop {
        let answer = worker.run(&input);
        missing.push(answer[0]);
        match answer[0] {
            1 => {
                let account = [&answer[1..], &[0]].concat();
                assert_eq!(unsafe { evm2_learn_account(worker.base, account.as_ptr(), account.len()) }, 0);
            }
            2 => {
                let slot = [&answer[1..], &[42, 0, 0, 0]].concat();
                assert_eq!(unsafe { evm2_learn_slot(worker.base, slot.as_ptr()) }, 0);
            }
            _ => break answer,
        }
    };
    assert_eq!(answer[0], 0, "{}", error(&answer));
    assert!(missing.contains(&2), "{missing:?}");
    assert_eq!(worker.stats()[2], 1);
    assert_eq!(worker.next()[0], 0);
}

#[test]
fn a_call_that_hevm_ran_has_its_place_in_the_run() {
    // PUSH0, SELFDESTRUCT
    let mut worker = Worker::new(base(&hex!("5fff")), USUAL);
    worker.begin();
    for outcome in (0..DEPTH).map(|at| at % 3) {
        let next = worker.next();
        let input = worker.input(&next);
        assert_eq!(worker.run(&input)[0], 3);
        assert_eq!(worker.tell_plain(outcome), [0; 4]);
    }
    assert_eq!(worker.next(), [1]);
    assert_eq!(worker.end(), [0, 0]);

    let mut worker = Worker::new(base(&hex!("5fff")), Given { rejects: true, ..USUAL });
    worker.begin();
    for _ in 0..3 * DEPTH {
        assert_eq!(worker.next()[0], 0);
        assert_eq!(worker.tell_plain(2), [0; 4]);
    }
}

#[test]
fn a_call_sends_what_echidna_allows() {
    // CALLVALUE, PUSH0, SSTORE, STOP
    let given = Given { max_value: Some(1000), items: &["function pay(uint8) payable"], ..USUAL };
    let mut worker = Worker::new(base(&hex!("345f5500")), given);
    let mut largest = U256::ZERO;
    for _ in 0..50 {
        worker.begin();
        for _ in 0..DEPTH {
            let next = worker.next();
            let input = worker.input(&next);
            // The senders have nothing: the machine gives it to them.
            assert_eq!(worker.run(&input)[..2], [0, 0]);
            largest = largest.max(worker.first_slot());
        }
        worker.end();
    }
    assert_eq!(largest, U256::from(1000));
}

#[test]
fn the_state_after_setup_has_slots_that_are_zero_and_what_was_learned() {
    let mut start = base(&sum());
    let slots = [(U256::from(7), U256::ZERO), (U256::from(3), U256::from(9))];
    start.accounts.get_mut(&TARGET).unwrap().storage.extend(slots);
    let learned = Address::with_last_byte(0xA0);
    {
        let mut known = write(&start.learned);
        known.accounts.insert(learned, Account { info: Some(AccountInfo::default()), ..Default::default() });
        known.accounts.insert(Address::with_last_byte(0xA1), Account::default());
        known.slots.insert((TARGET, U256::from(5)), U256::from(6));
        known.slots.insert((TARGET, U256::from(3)), U256::from(8));
    }
    let state = state(&start);
    let addresses: Vec<_> = state.accounts.iter().map(|account| account.address).collect();
    assert_eq!(addresses, [learned, TARGET]);
    let storage = [(3, 9), (5, 6), (7, 0)].map(|(key, value)| (U256::from(key), U256::from(value)));
    assert_eq!(state.accounts[1].storage, storage);

    // The key of the slot that is zero is in the dictionary.
    let key = U256::from_be_slice(&hex!("c0ffee00c0ffee00"));
    let mut values = [false, true].map(|with_slot| {
        let mut start = base(&sum());
        if with_slot {
            start.accounts.get_mut(&TARGET).unwrap().storage.insert(key, U256::ZERO);
        }
        Worker::new(start, USUAL).stats()[6]
    });
    values.sort_unstable();
    assert!(values[0] < values[1], "{values:?}");
}

/// The call that writes into slot 0 of `sum`.
fn solution() -> Call {
    let argument = U256::from(0x5566778899aabbccu64 - 0x11223344).to_be_bytes::<32>();
    let calldata = [&keccak256("set(uint256,address)")[..4], &argument, &[0; 32]].concat();
    Call {
        sender: SENDERS[1],
        target: TARGET,
        calldata: calldata.into(),
        value: None,
        wait_seconds: None,
        wait_blocks: None,
        gas_price: None,
    }
}

#[test]
fn a_sequence_that_was_given_is_the_next_run() {
    let mut worker = Worker::new(base(&sum()), USUAL);
    let call = solution();
    assert_eq!(worker.import(&[]), [0, 0]);
    assert_eq!(worker.import(&vec![call.clone(); LONGEST * DEPTH as usize + 1]), [0, 0]);
    let nobody = Call { sender: Address::ZERO, ..call.clone() };
    assert_eq!(worker.import(&[nobody]), [0, 0]);
    assert_eq!(worker.import(&[call.clone()]), [0, 1]);
    assert_eq!(worker.files_left(), [1, 1]);
    assert_eq!(worker.whole_run(), [call], "the run ends with the sequence");
    assert_eq!(worker.first_slot(), U256::ONE);
    worker.begin();
    assert_eq!((worker.files_left(), worker.corpus()), ([0, 1], 1));
    assert_eq!(worker.whole_run().len(), DEPTH as usize);
}

/// `sum`, and once slot 0 has its 1, an argument that ends in 7 writes 1 into slot 1.
fn sum_and_more() -> Vec<u8> {
    // PUSH0, SLOAD, PUSH1 34, JUMPI, then as in `sum` with the target 28, and at 34:
    // JUMPDEST, PUSH1 4, CALLDATALOAD, PUSH1 15, AND, PUSH1 7, EQ, PUSH1 48, JUMPI, STOP,
    // JUMPDEST, PUSH1 1, DUP1, SSTORE, STOP
    let first = hex!("5f54602257600435631122334401675566778899aabbcc14601c57005b60015f5500");
    let second = hex!("5b600435600f16600714603057005b6001805500");
    assert_eq!((first.len(), first[28], second[14]), (34, 0x5b, 0x5b));
    [&first[..], &second].concat()
}

/// Only the first worker looks at compared values, and nothing else leads to the first condition.
#[test]
fn a_worker_finds_what_lies_behind_a_find_of_another_one() {
    let found_by_second = |exchange: Option<u64>| {
        let base = Arc::new(base(&sum_and_more()));
        let mut workers = [0, 1].map(|worker| {
            Worker::beside(&base, Given { worker, workers: 2, exchange, ..USUAL })
        });
        let found = (0..300).map(|_| workers.each_mut().map(Worker::run_all)).any(|[_, second]| second == U256::ONE);
        (found, workers[1].mail()[1] > 0)
    };
    assert_eq!(found_by_second(None), (true, true));
    assert_eq!(found_by_second(Some(1)), (true, true));
    assert_eq!(found_by_second(Some(0)), (false, false));
}

/// A find that reaches a place which nothing else in these tests does.
fn find(place: usize) -> Found {
    let edge = foundry_core::Edge { code_hash: B256::ZERO, depth: None, pc: place, jump_dest: U256::ONE, count: 1 };
    Found::new(&[solution()], vec![edge])
}

fn campaign<const N: usize>(base: &Arc<Base>, given: Given) -> [Worker; N] {
    std::array::from_fn(|worker| Worker::beside(base, Given { worker: worker as u64, workers: N as u64, ..given }))
}

#[test]
fn what_a_worker_received_or_was_given_goes_to_nobody() {
    let base = Arc::new(base(&sum()));
    let mut workers: [_; 3] = campaign(&base, USUAL);
    assert_eq!(workers[2].import(&[solution()]), [0, 1]);
    workers[2].whole_run();
    assert_eq!(workers[2].mail(), [0; 3]);
    workers[1].working().mail.send(find(1));
    workers[2].begin();
    assert_eq!((workers[2].corpus(), workers[2].mail()), (2, [0, 1, 0]), "kept, and not passed on");
    assert_eq!(base.exchange.finds_waiting(), [1, 0, 0]);

    // The first worker replays what it receives, so it sees the coverage itself.
    let base = Arc::new(self::base(&sum()));
    let mut workers: [_; 2] = campaign(&base, USUAL);
    workers[1].working().mail.send(find(1));
    workers[0].begin();
    assert_eq!(workers[0].step(), Some(solution()));
    workers[0].end();
    assert_eq!((workers[0].corpus(), workers[0].mail()), (1, [0, 1, 0]));
    assert_eq!(base.exchange.finds_waiting(), [0; 2], "nothing came back");
}

#[test]
fn finds_fill_at_most_half_of_the_runs_of_the_worker_that_replays_them() {
    let base = Arc::new(base(&sum()));
    let [mut first, mut second] = campaign(&base, USUAL);
    (0..1005).for_each(|place| second.working().mail.send(find(place)));
    let received = [0; 5].map(|_| {
        first.whole_run();
        first.mail()[1]
    });
    assert_eq!(received, [1, 1, 2, 2, 3]);
    assert_eq!(first.mail()[2], 5, "the oldest ones are dropped");
    // The others take them without a call, all at once.
    (0..5).for_each(|place| first.working().mail.send(find(place)));
    let sent = first.mail()[0];
    second.begin();
    assert_eq!((second.mail()[1], second.corpus()), (sent, sent));
    second.end();
    first.working().mail.send(find(0));
    second.begin();
    assert_eq!((second.mail()[1], second.corpus()), (sent + 1, sent), "known already");
}

#[test]
fn a_worker_that_is_gone_leaves_the_others_alone() {
    let base = Arc::new(base(&sum()));
    let mut workers: [_; 3] = campaign(&base, USUAL);
    // One is stopped in the middle of a run and passes on nothing of it.
    workers[1].begin();
    workers[1].step();
    assert_eq!(take(|len| unsafe { evm2_core_end(workers[1].core, 0, len) }), [0, 0]);
    // One breaks off.
    workers[0].begin();
    let next = workers[0].next();
    let input = workers[0].input(&next);
    workers[0].working().core.end_run(false);
    assert_eq!(workers[0].run(&input)[0], 5);
    for _ in 0..50 {
        workers[2].run_all();
    }
    let [sent, received, _] = workers[2].mail();
    assert!(sent > 0 && received == 0);
    assert_eq!(base.exchange.finds_waiting(), [0, sent as usize, 0]);
    workers[1].begin();
    assert_eq!(workers[1].mail()[1], sent);
}

/// Sequences as a campaign leaves them, among them the one that reaches the second condition.
fn start_corpus() -> Vec<Vec<Call>> {
    let mut maker = Worker::new(base(&sum_and_more()), Given { seed: 7, ..USUAL });
    let mut files: Vec<_> = (0..30).map(|at| maker.whole_run()[..1 + at % DEPTH as usize].to_vec()).collect();
    files.insert(11, vec![solution(), solution()]);
    // A sequence that is given twice is one file.
    let mut known = Vec::new();
    files.retain(|file| !known.contains(file) && { known.push(file.clone()); true });
    files
}

/// Two workers replay the files in turn. `together`: one of them does it while the other one is in the
/// middle of a file. Gives back how many calls it took.
fn load(base: &Base, workers: &mut [Worker; 2], together: bool) -> usize {
    let mut calls = 0;
    while base.exchange.files_waiting() > 0 {
        let [first, second] = workers;
        first.begin();
        if together && base.exchange.files_waiting() > 0 {
            calls += first.step().iter().count() + second.whole_run().len();
        }
        calls += std::iter::from_fn(|| first.step()).count();
        first.end();
        workers.swap(0, 1);
    }
    calls
}

/// What a worker does after the load, and its numbers.
fn goes_on(worker: &mut Worker) -> (Vec<Vec<Call>>, Vec<u64>) {
    let runs = (0..500).map(|_| worker.whole_run()).collect();
    (runs, worker.stats()[..9].to_vec())
}

/// A large start corpus does not keep the workers from runs of their own, and is still replayed once.
#[test]
fn a_large_start_corpus_leaves_every_second_run_to_the_worker() {
    let mut maker = Worker::new(base(&sum_and_more()), Given { seed: 7, ..USUAL });
    let mut files: Vec<Vec<Call>> = Vec::new();
    while files.len() < AT_ONCE + 20 {
        let file = maker.whole_run();
        if !files.contains(&file) {
            files.push(file);
        }
    }
    let base = Arc::new(base(&sum_and_more()));
    let mut workers = campaign(&base, Given { exchange: Some(0), ..USUAL });
    workers.iter_mut().for_each(|worker| files.iter().for_each(|file| assert_eq!(worker.import(file), [0, 1])));
    // The first worker alone, and then both in turn.
    let mut replays = |worker: &mut Worker| {
        worker.begin();
        let replays = worker.working().mail.file().is_some();
        while worker.step().is_some() {}
        assert_eq!(worker.end()[0], 0);
        replays
    };
    assert!((0..AT_ONCE).all(|_| replays(&mut workers[0])));
    for _ in 0..10 {
        assert_eq!(workers.each_mut().map(&mut replays), [false; 2]);
        assert_eq!(workers.each_mut().map(&mut replays), [true; 2]);
    }
    assert_eq!(base.exchange.files_waiting(), 0);
    assert!((0..4).all(|_| !workers.each_mut().map(&mut replays).contains(&true)));
    let all = files.len() as u64;
    assert_eq!(workers.each_mut().map(Worker::files_left), [[0, all]; 2]);
}

/// Files are shared out, and yet every worker goes on as if it had replayed all of them itself.
#[test]
fn each_file_runs_once_and_all_workers_know_it() {
    let files = start_corpus();
    let given = Given { exchange: Some(0), ..USUAL };
    let give = |worker: &mut Worker| files.iter().for_each(|file| assert_eq!(worker.import(file), [0, 1]));
    let mut alone = [0, 1].map(|worker| {
        let mut worker = Worker::new(base(&sum_and_more()), Given { worker, workers: 2, ..given });
        give(&mut worker);
        files.iter().for_each(|file| assert_eq!(&worker.whole_run(), file));
        worker.begin();
        assert_eq!((worker.files_left(), worker.corpus()), ([0, files.len() as u64], files.len() as u64));
        worker
    });
    let alone = alone.each_mut().map(goes_on);
    assert!(alone[0] != alone[1]);
    for together in [false, true] {
        let base = Arc::new(base(&sum_and_more()));
        let mut workers = campaign(&base, given);
        workers.iter_mut().for_each(give);
        assert_eq!(load(&base, &mut workers, together), files.iter().map(Vec::len).sum::<usize>());
        if !workers[0].core_is_first() {
            workers.swap(0, 1);
        }
        workers.iter_mut().for_each(Worker::begin);
        assert_eq!(workers.each_mut().map(Worker::files_left), [[0, files.len() as u64]; 2]);
        let [first, second] = workers.each_mut().map(goes_on);
        assert!(second == alone[1], "together: {together}");
        // With two files at a time more calls are new to the one that runs them, so more of them are
        // solved. That changes what the first worker makes of them.
        assert!(together || first == alone[0]);
    }
}

/// The second worker does not use compared values, but it notes them for the first one.
#[test]
fn what_a_file_compared_is_kept_until_every_worker_has_it() {
    let base = Arc::new(base(&sum()));
    let [mut first, mut second] = campaign(&base, Given { exchange: Some(0), ..USUAL });
    let files = [vec![solution()], vec![solution(); 2]];
    for (at, file) in files.iter().enumerate() {
        assert_eq!(first.import(file), [0, 1]);
        first.begin();
        while first.step().is_some() {}
        first.end();
        first.begin();
        first.end();
        assert_eq!(base.exchange.files_light(), [false], "the second worker has not read it");
        assert_eq!(base.exchange.files_done(), [file.clone()]);
        if at == 0 {
            second.begin();
            second.end();
            assert_eq!(base.exchange.files_retained(), 0);
        }
    }
    // One that is gone reads nothing more, so nothing stays for it.
    drop(second);
    assert_eq!(base.exchange.files_retained(), 0);
    first.begin();
    assert_eq!(first.files_left()[0], 0);
}

#[test]
fn exchange_compacts_done_after_all_workers_read_and_handles_restart() {
    let base = Arc::new(base(&sum()));
    let given = Given { exchange: Some(0), ..USUAL };
    let [mut first, mut second] = campaign(&base, given);
    let files = [1, 2, 3].map(|calls| vec![solution(); calls]);
    let give = |worker: &mut Worker| files.iter().for_each(|file| assert_eq!(worker.import(file), [0, 1]));
    // Reads what is new, and makes no call.
    let visit = |worker: &mut Worker| {
        worker.begin();
        assert_eq!(worker.end()[0], 0);
    };
    give(&mut first);
    give(&mut second);
    files.iter().for_each(|file| assert_eq!(&first.whole_run(), file));
    visit(&mut first);
    assert_eq!(base.exchange.files_retained(), 3, "the second worker has read none");
    assert_eq!([&mut first, &mut second].map(Worker::files_left), [[0, 3], [3, 3]]);
    visit(&mut second);
    assert_eq!(base.exchange.files_retained(), 0);
    assert_eq!([&mut first, &mut second].map(Worker::files_left), [[0, 3]; 2]);
    let knew = second.stats()[3..6].to_vec();

    // While the second one is gone nothing waits for it.
    drop(second);
    let later = vec![solution(); 4];
    assert_eq!(first.import(&later), [0, 1]);
    assert_eq!(first.whole_run(), later);
    assert_eq!(base.exchange.files_retained(), 1);
    visit(&mut first);
    assert_eq!(base.exchange.files_retained(), 0);
    assert_eq!(first.files_left(), [0, 3]);

    // It starts again and is given the same files, one of them twice. Nobody replays them for it, and
    // it knows the same as before.
    let mut second = Worker::beside(&base, Given { worker: 1, workers: 2, ..given });
    give(&mut second);
    assert_eq!(second.import(&files[0]), [0, 1]);
    assert_eq!((second.files_left(), base.exchange.files_waiting()), ([3, 3], 0));
    visit(&mut second);
    assert_eq!((second.files_left(), second.corpus()), ([0, 3], 3));
    assert_eq!(second.stats()[3..6], knew);

    // And both take part as before.
    let newest = vec![solution(); 5];
    assert_eq!(second.import(&newest), [0, 1]);
    assert_eq!(second.whole_run(), newest);
    visit(&mut second);
    assert_eq!(base.exchange.files_done(), [newest], "the first worker has not read it");
    visit(&mut first);
    assert_eq!(base.exchange.files_retained(), 0);
    assert_eq!([&mut first, &mut second].map(Worker::files_left), [[0, 3]; 2]);
}

#[test]
fn the_first_worker_uses_what_a_file_compared_in_another_one() {
    let runs = [true, false].map(|with_hints| {
        let base = Arc::new(base(&sum()));
        let [mut first, mut second] = campaign(&base, Given { exchange: Some(0), ..USUAL });
        let mut call = solution();
        call.calldata = [&call.calldata[..4], &[0; 64]].concat().into();
        assert_eq!(second.import(&[call]), [0, 1]);
        second.whole_run();
        let mut found = Found::clone(&first.working().mail.new_files()[0].found);
        if !with_hints {
            found = Found::new(&found.calls(), found.edges);
        }
        first.working().core.add(&found, Some(0));
        (0..100).map(|_| first.whole_run()).collect::<Vec<_>>()
    });
    assert!(runs[0] != runs[1]);
}

#[test]
fn a_file_is_kept_whole_when_a_test_failed_or_hevm_had_to_run_a_call() {
    // PUSH0, SELFDESTRUCT
    let base = Arc::new(base(&hex!("5fff")));
    let mut workers: [_; 2] = campaign(&base, USUAL);
    let file = vec![solution(); 3];
    let another = vec![solution(); 4];
    workers.iter_mut().for_each(|worker| [&file, &another].iter().for_each(|file| assert_eq!(worker.import(file), [0, 1])));
    workers[0].begin();
    for _ in 0..3 {
        let next = workers[0].next();
        let input = workers[0].input(&next);
        assert_eq!(workers[0].run(&input)[0], 3);
        assert_eq!(workers[0].tell_plain(0), [0; 4]);
    }
    assert_eq!((workers[0].next(), workers[0].end()), (vec![1], vec![0, 1]));
    // Of the other one only the first call was made.
    workers[1].begin();
    workers[1].next();
    workers[1].tell_plain(1);
    assert_eq!(workers[1].end(), [0, 1]);
    assert_eq!(base.exchange.files_done(), [file, another]);
    for worker in &mut workers {
        worker.begin();
        assert_eq!((worker.files_left(), worker.corpus()), ([0, 2], 2));
        assert_eq!(worker.next()[0], 0);
    }
    assert_eq!(base.exchange.files_retained(), 0);
}

#[test]
fn a_file_goes_to_another_worker_when_one_is_gone_but_not_for_ever() {
    let base = Arc::new(base(&sum()));
    let mut workers: Vec<_> = Vec::from(campaign::<4>(&base, USUAL));
    let files = [vec![solution()], vec![solution(); 2]];
    workers.iter_mut().for_each(|worker| files.iter().for_each(|file| assert_eq!(worker.import(file), [0, 1])));
    // The first worker is freed in the middle of a file, and the next one gets that file.
    workers[0].begin();
    workers[0].next();
    drop(workers.remove(0));
    workers[0].begin();
    assert_eq!(workers[0].step(), Some(solution()));
    assert_eq!(workers[0].step(), None);
    // The next one is stopped, the one behind it breaks off with the same file.
    workers[1].begin();
    assert_eq!(workers[1].working().mail.file().unwrap().len(), 2);
    assert_eq!(take(|len| unsafe { evm2_core_end(workers[1].core, 0, len) }), [0, 0]);
    workers[2].begin();
    assert_eq!(workers[2].working().mail.file().unwrap().len(), 2);
    assert_eq!(workers[2].next()[0], 0);
    assert_eq!(workers[2].next()[0], 5);
    // Meanwhile no worker waits for the file that is still being replayed.
    assert_eq!(workers[1].whole_run().len(), DEPTH as usize);
    assert_eq!((workers[1].files_left(), workers[1].corpus() >= 1), ([1, 2], true));
    assert_eq!(workers[0].end(), [0, 1]);
    for worker in &mut workers[..2] {
        assert_eq!(worker.whole_run().len(), DEPTH as usize);
        assert_eq!(worker.files_left(), [0, 2]);
    }
    // A worker that starts later knows them too.
    let mut late = Worker::beside(&base, Given { worker: 3, workers: 4, ..USUAL });
    files.iter().for_each(|file| assert_eq!(late.import(file), [0, 1]));
    late.begin();
    assert_eq!(late.files_left(), [0, 2]);
    assert!(late.corpus() >= 2);
}

/// A contract in which `set` writes 1 into slot 1 once `open` wrote 1 into slot 0. The list of the
/// core has only `set`.
fn opened_first() -> Vec<u8> {
    // PUSH0, CALLDATALOAD, PUSH1 224, SHR, PUSH4 open(uint256), EQ, PUSH1 20, JUMPI,
    // PUSH0, SLOAD, PUSH1 26, JUMPI, STOP,
    // JUMPDEST, PUSH1 1, PUSH0, SSTORE, STOP, JUMPDEST, PUSH1 1, DUP1, SSTORE, STOP
    let end = hex!("146014575f54601a57005b60015f55005b600180550000");
    [&hex!("5f3560e01c63")[..], &keccak256("open(uint256)")[..4], &end].concat()
}

fn open() -> Call {
    let calldata = [&keccak256("open(uint256)")[..4], &[7; 32]].concat();
    Call { calldata: calldata.into(), ..solution() }
}

#[test]
fn a_foreign_call_in_a_file_makes_the_state_for_later_runs() {
    let base = Arc::new(base(&opened_first()));
    let mut workers: [_; 2] = campaign(&base, Given { exchange: Some(0), ..USUAL });
    let file = [solution(), open(), solution()];
    for worker in &mut workers {
        assert_eq!(worker.import(&[open()]), [0, 0], "no call of its own");
        assert_eq!(worker.import(&file), [0, 1]);
    }
    assert_eq!(workers[0].run_all(), U256::ONE);
    // The other one has only been told of the file.
    for worker in &mut workers {
        let again = (0..200).filter(|_| worker.run_all() == U256::ONE).count();
        assert!(again > 10, "{again} of 200 runs");
    }
}

/// 10,000 calls each, with and without a file that has a foreign call.
#[test]
fn the_core_makes_a_foreign_call_only_as_part_of_a_file() {
    let foreign_calls = |file: &[Call]| {
        let mut worker = Worker::new(base(&opened_first()), USUAL);
        worker.import(file);
        let made: Vec<_> = (0..1000).flat_map(|_| worker.whole_run()).collect();
        made.into_iter().filter(|call| call.calldata[..4] != solution().calldata[..4]).collect::<Vec<_>>()
    };
    assert_eq!(foreign_calls(&[solution()]), []);
    let made = foreign_calls(&[solution(), open(), solution()]);
    assert!(made.len() > 10 && made.iter().all(|call| *call == open()), "{} calls", made.len());
}

#[test]
fn a_run_says_which_file_it_replays() {
    let base = Arc::new(base(&sum()));
    let mut workers: [_; 2] = campaign(&base, Given { exchange: Some(0), ..USUAL });
    let nobody = Call { sender: Address::ZERO, ..solution() };
    let files = [vec![solution()], vec![nobody], vec![solution(); 2], vec![solution()], vec![solution(); 3]];
    for worker in &mut workers {
        assert_eq!(files.each_ref().map(|file| worker.import(file)[1]), [1, 0, 1, 1, 1]);
    }
    let [first, second] = &mut workers;
    assert_eq!((first.begin_at(), second.begin_at()), (Some(0), Some(2)));
    // One is stopped, and the other one gets its file with the same number.
    second.step();
    assert_eq!(take(|len| unsafe { evm2_core_end(second.core, 0, len) }), [0, 0]);
    first.step();
    first.end();
    assert_eq!(first.begin_at(), Some(2));
    assert_eq!(second.begin_at(), Some(4));
    first.step();
    first.end();
    assert_eq!(first.begin_at(), None, "a run of its own");
    // What is given during the campaign has no number.
    assert_eq!(first.import(&vec![solution(); 5]), [0, 1]);
    assert_eq!(first.begin_at(), None);
    assert_eq!(first.working().mail.file().unwrap().len(), 5);
}

/// Counts its calls in slot 0, goes through a loop as many times, and writes its argument into one of
/// 32 other slots. So slot 0 says whether a sequence is complete, and a long one reaches new counts.
fn counter() -> Vec<u8> {
    // PUSH0, SLOAD, PUSH1 1, ADD, DUP1, PUSH0, SSTORE,
    // 8: JUMPDEST, PUSH1 1, SWAP1, SUB, DUP1, PUSH1 8, JUMPI, POP,
    // PUSH1 4, CALLDATALOAD, DUP1, PUSH1 31, AND, PUSH1 1, ADD, SSTORE, STOP
    hex!("5f54600101805f555b60019003806008575060043580601f166001015500").to_vec()
}

/// The states that an answer of `evm2_core_call` wants to be kept and dropped.
fn states_of(answer: &[u64]) -> (Option<u64>, Vec<u64>) {
    let input = &mut reader_of(&answer[1..]);
    let skip = |input: &mut Reader<'_>, words: usize| (0..words).for_each(|_| _ = input.u64());
    // how it ended and gas left, then block and time
    skip(input, 2);
    (input.word(), input.word(), input.bytes());
    many(input, |log| (log.address(), many(log, Reader::word), log.bytes()));
    many(input, |change| {
        let (_, flags) = (change.address(), change.u64());
        (change.word(), change.u64());
        if flags & 1 != 0 {
            change.bytes();
        }
        many(change, |slot| (slot.word(), slot.word()));
    });
    many(input, |code| (code.u64(), code.u64(), code.bytes()));
    many(input, |block| (block.u64(), block.u64(), many(block, Reader::u64)));
    many(input, |edge| skip(edge, 3));
    // the last instruction, new to its kind, the numbers of the codes, new coverage
    skip(input, 5);
    let keep = (input.u64() != 0).then(|| input.u64());
    let drop = many(input, Reader::u64);
    assert!(input.is_empty());
    (keep, drop)
}

/// A worker whose caller keeps the states, as Echidna does.
struct Keeper {
    worker: Worker,
    kept: HashMap<u64, (crate::probe::Saved, U256, U256, Vec<Call>)>,
    dropped: Vec<u64>,
    last: Option<u64>,
}

impl Keeper {
    fn new(worker: Worker) -> Self {
        Self { worker, kept: HashMap::default(), dropped: Vec::new(), last: None }
    }

    /// A run. Gives back the state that it started from, and all calls from the state after setUp.
    fn run(&mut self) -> (Option<u64>, Vec<Call>) {
        let worker = &mut self.worker;
        let machine = unsafe { &mut *worker.machine };
        (worker.block, worker.time) = (U256::ZERO, U256::ZERO);
        machine.reset(crate::Patch::default());
        machine.track();
        let answer = take(|len| unsafe { evm2_core_begin(worker.core, len) });
        let input = &mut reader_of(&answer[1..]);
        let from = (input.u64() != 0).then(|| input.u64());
        let mut calls = many(input, read_core_call);
        if let Some(number) = from {
            let (saved, block, time, led_here) = &self.kept[&number];
            assert_eq!(&calls, led_here);
            machine.restore(saved);
            (worker.block, worker.time) = (*block, *time);
        }
        loop {
            let next = worker.next();
            if next == [1] {
                break;
            }
            calls.push(read_core_call(&mut reader_of(&next[1..])));
            let input = worker.input(&next);
            let answer = worker.run(&input);
            assert_eq!(answer[0], 0, "{}", error(&answer));
            let (keep, drop) = states_of(&answer);
            for number in drop {
                assert!(self.kept.remove(&number).is_some() && Some(number) != from);
                self.dropped.push(number);
            }
            if let Some(number) = keep {
                assert!(self.last < Some(number), "a number comes once");
                self.last = keep;
                self.kept.insert(number, (machine.save(), worker.block, worker.time, calls.clone()));
            }
        }
        assert_eq!(worker.end()[0], 0);
        (from, calls)
    }
}

/// The calls of a run, and the most of a run with those before its saved state.
const LENGTHS: [usize; 2] = [DEPTH as usize, LONGEST * DEPTH as usize];

#[test]
fn a_run_goes_on_from_a_state_that_was_kept() {
    let mut worker = Keeper::new(Worker::new(base(&counter()), Given { saved_states: true, longest_wait: Some(9), ..USUAL }));
    let [mut from_setup, mut longest] = [0, 0];
    for _ in 0..600 {
        let (from, calls) = worker.run();
        // The machine is where these calls lead from the state after setUp.
        assert_eq!(worker.worker.first_slot(), U256::from(calls.len()));
        let waited = calls.iter().filter_map(|call| call.wait_seconds).sum::<U256>();
        assert_eq!(worker.worker.time, waited);
        assert!(from.is_some() || calls.len() == DEPTH as usize);
        from_setup += from.is_none() as usize;
        longest = longest.max(calls.len());
    }
    assert!((1..300).contains(&from_setup), "{from_setup} of 600 runs");
    assert_eq!(longest, LENGTHS[1]);
    assert!(!worker.dropped.is_empty());
    assert_eq!(worker.worker.stats()[8], worker.kept.len() as u64);
}

/// What the core keeps of a run from a saved state has the calls before that state, also when the
/// state itself is long gone.
#[test]
fn a_find_is_complete_without_the_state_that_it_started_from() {
    let base = Arc::new(base(&counter()));
    let [mut first, second] =
        [0, 1].map(|worker| Worker::beside(&base, Given { worker, workers: 2, saved_states: worker == 1, ..USUAL }));
    let mut second = Keeper::new(second);
    let mut finds = Vec::new();
    for _ in 0..600 {
        let (from, calls) = second.run();
        while let Some(find) = first.working().mail.receive() {
            assert_eq!(find.calls()[..], calls[..find.calls().len()]);
            finds.push((from, find));
        }
    }
    finds.retain(|(from, _)| from.is_some_and(|from| second.dropped.contains(&from)));
    assert!(!finds.is_empty(), "no find from a state that is gone");
    for (_, find) in &finds {
        let calls = find.calls();
        assert!(calls.len() > DEPTH as usize);
        // The first worker replays it whole, and its next run has the usual length again.
        second.worker.working().mail.send(Found::clone(find));
        assert_eq!(first.whole_run(), calls);
        assert_eq!(first.first_slot(), U256::from(calls.len()));
        assert_eq!(first.whole_run().len(), DEPTH as usize);
    }
}

#[test]
fn a_file_may_be_as_long_as_a_run_with_a_saved_state() {
    let [usual, longest] = LENGTHS;
    for saved_states in [false, true] {
        let mut worker = Worker::new(base(&counter()), Given { saved_states, ..USUAL });
        assert_eq!(worker.import(&vec![solution(); longest + 1]), [0, 0]);
        assert_eq!(worker.import(&vec![solution(); longest]), [0, 1]);
        assert_eq!(worker.whole_run().len(), longest);
        assert_eq!(worker.first_slot(), U256::from(longest));
        assert_eq!(worker.whole_run().len(), usual, "also when it is made from the file");
    }
}

#[test]
fn a_sequence_that_is_given_during_the_campaign_stays_only_if_it_is_new() {
    let base = Arc::new(base(&sum()));
    let mut workers: [_; 2] = campaign(&base, Given { exchange: Some(0), ..USUAL });
    workers[1].whole_run();
    let before = workers[1].corpus();
    let calls = workers[1].whole_run();
    let kept = workers[1].corpus() - before;
    assert_eq!(workers[1].import(&calls[..1]), [0, 1]);
    assert_eq!(workers[1].whole_run().len(), 1);
    workers[1].begin();
    assert_eq!((workers[1].corpus(), workers[1].files_left()), (before + kept, [0, 0]));
    // To the other one it is new.
    workers[0].begin();
    assert_eq!(workers[0].corpus(), 1);
}

#[test]
fn forge_has_the_same_addresses_that_are_never_a_sender() {
    let addresses = no_senders();
    // 18 precompiles, the cheatcodes, the console and the deployer
    assert_eq!(addresses.len(), 21);
    assert!(addresses.contains(&Address::from_word(U256::from(0x100).into())));
}

/// A function or an event as Echidna writes it.
fn as_text(function: &Function) -> String {
    let outputs: Vec<_> = function.outputs.iter().map(|output| output.selector_type().into_owned()).collect();
    let payable = if function.state_mutability == StateMutability::Payable { " payable" } else { "" };
    let returns = if outputs.is_empty() { String::new() } else { format!(" returns ({})", outputs.join(",")) };
    format!("function {}{payable}{returns}", function.signature())
}

#[test]
fn functions_and_events_are_read_as_echidna_writes_them() {
    let abi = |items: &[&str]| {
        let mut out = Writer::default();
        out.address(&TARGET);
        out.bytes(b"Target");
        out.u64(items.len() as u64);
        items.iter().for_each(|item| out.bytes(item.as_bytes()));
        serde_json::from_str::<JsonAbi>(&target(&mut reader_of(&out.0)).unwrap().abi_json).unwrap()
    };
    let functions = [
        "function a()",
        "function a(uint256)",
        "function b((uint256,(address,bytes4)[2],string)[],int24,function) payable returns (uint256,(bool,bytes)[3][])",
        "function _c$1(bytes32,bool[],fixed128x18)",
    ];
    let read = abi(&functions);
    let mut texts: Vec<_> = read.functions().map(as_text).collect();
    texts.sort();
    let mut wanted = functions.map(String::from).to_vec();
    wanted.sort();
    assert_eq!(texts, wanted);
    for function in read.functions() {
        assert_eq!(function.selector(), keccak256(function.signature())[..4]);
    }
    let events = abi(&["event Moved(address indexed,(uint256,bool))", "event Raw(bytes32) anonymous"]);
    let moved = &events.events["Moved"][0];
    assert_eq!(moved.signature(), "Moved(address,(uint256,bool))");
    assert!(moved.inputs[0].indexed && !moved.inputs[1].indexed && events.events["Raw"][0].anonymous);
}

/// The lists behind the exchange.
#[derive(Default)]
struct More<'a> {
    typed: &'a [(&'a str, U256)],
    enums: &'a [(&'a str, u64)],
    libraries: &'a [Address],
    /// name, type, whether it is a getter with an index, answers
    fixtures: &'a [(&'a str, &'a str, bool, Vec<Vec<u8>>)],
}

impl More<'_> {
    fn words(&self) -> Vec<u64> {
        let mut out = Writer::default();
        out.u64(self.typed.len() as u64);
        for (kind, value) in self.typed {
            out.bytes(kind.as_bytes());
            out.word(value);
        }
        out.u64(self.enums.len() as u64);
        for (name, count) in self.enums {
            out.bytes(name.as_bytes());
            out.u64(*count);
        }
        out.u64(self.libraries.len() as u64);
        self.libraries.iter().for_each(|library| out.address(library));
        out.u64(self.fixtures.len() as u64);
        for (name, kind, by_index, answers) in self.fixtures {
            out.bytes(name.as_bytes());
            out.bytes(kind.as_bytes());
            out.u64(*by_index as u64);
            out.u64(answers.len() as u64);
            answers.iter().for_each(|answer| out.bytes(answer));
        }
        out.0
    }
}

/// The library, and an address that is written in the source of the tests.
const LIBRARY: Address = Address::repeat_byte(0x1b);
const WRITTEN: Address = Address::with_last_byte(0x77);

/// 2,000 calls to a contract that does nothing. The library is in the state after setUp.
fn calls_with(items: &[&str], more: &[u64]) -> Vec<Call> {
    let mut start = base(&[0]);
    let library = AccountInfo::default().with_code(Bytecode::new_legacy(Bytes::from_static(&[0])));
    start.accounts.insert(LIBRARY, Account { info: Some(library), complete: true, ..Default::default() });
    let mut worker = Worker::new(start, Given { items, more, ..USUAL });
    (0..200).flat_map(|_| worker.whole_run()).collect()
}

/// How often the first argument is this word.
fn count(calls: &[Call], word: U256) -> usize {
    calls.iter().filter(|call| U256::from_be_slice(&call.calldata[4..36]) == word).count()
}

/// An entry of the compiler's ABI: a function that only reads, with one parameter.
fn entry(name: &str, kind: &str, internal: &str) -> String {
    format!(
        r#"{{"type":"function","name":"{name}","stateMutability":"view","outputs":[],
            "inputs":[{{"name":"{name}Value","type":"{kind}","internalType":"{internal}"}}]}}"#
    )
}

#[test]
fn a_list_that_is_empty_changes_nothing() {
    let missing = calls_with(&[SET], &[]);
    for length in 1..=4 {
        assert!(calls_with(&[SET], &vec![0; length]) == missing, "{length} empty lists");
    }
    assert!(calls_with(&["function set(uint256 amount, address to)"], &[]) == missing);
    let json = r#"{"type":"function","name":"set","stateMutability":"pure","outputs":[],"inputs":[
        {"name":"amount","type":"uint256","internalType":"uint256"},
        {"name":"to","type":"address","internalType":"address"}]}"#;
    assert!(calls_with(&[json], &[]) == missing);
}

#[test]
fn typed_constants_become_arguments_of_their_type() {
    let minus = U256::ZERO - U256::from(123_456_789);
    let four_bytes = U256::from(0xdeadbeefu32) << 224;
    let written = U256::from_be_slice(WRITTEN.as_slice());
    let typed = [("int40", minus), ("bytes4", four_bytes), ("address", written)];
    let more = More { typed: &typed, ..Default::default() }.words();
    for (item, word) in [("a(int40)", minus), ("a(int64)", minus), ("a(bytes4)", four_bytes), ("a(address)", written)] {
        let item = format!("function {item}");
        assert_eq!(count(&calls_with(&[&item], &[]), word), 0, "{item}");
        assert!(count(&calls_with(&[&item], &more), word) > 10, "{item}");
    }
    // It is no int16, and nothing says that an address or some bytes are a number.
    for item in ["function a(int16)", "function a(bytes3)"] {
        let calls = calls_with(&[item], &more);
        assert_eq!(count(&calls, minus) + count(&calls, four_bytes), 0, "{item}");
    }
}

#[test]
fn an_enum_has_only_the_values_that_it_has() {
    let largest = |item: &str, enums: &[(&str, u64)]| {
        let calls = calls_with(&[item], &More { enums, ..Default::default() }.words());
        calls.iter().map(|call| U256::from_be_slice(&call.calldata[4..36])).max().unwrap()
    };
    let inside = entry("pick", "uint8", "enum Target.Kind");
    let outside = entry("pick", "uint8", "enum Kind");
    let enums = [("Target.Kind", 3), ("Kind", 5), ("Target.Kind", 3)];
    assert_eq!(largest(&inside, &enums), U256::from(2));
    assert_eq!(largest(&outside, &enums), U256::from(4));
    // Unknown, or with two different counts: any uint8, as before.
    let unclear = [("Target.Kind", 3), ("Target.Kind", 4)];
    for enums in [&[][..], &[("Other.Kind", 3)], &unclear] {
        assert!(largest(&inside, enums) > U256::from(100), "{enums:?}");
    }
    assert!(largest("function pick(uint8 pickValue)", &enums) > U256::from(100));
}

#[test]
fn a_library_is_no_argument() {
    let library = U256::from_be_slice(LIBRARY.as_slice());
    let item = "function a(address)";
    assert!(count(&calls_with(&[item], &[]), library) > 10);
    let more = More { libraries: &[LIBRARY], ..Default::default() }.words();
    assert_eq!(count(&calls_with(&[item], &more), library), 0);
}

#[test]
fn fixtures_are_values_for_the_parameters_with_their_name() {
    let values = [777_777_777u64, 888_888_888].map(|value| DynSolValue::Uint(U256::from(value), 256));
    let list = DynSolValue::Array(values.to_vec()).abi_encode();
    let both = |calls: &[Call]| [777_777_777u64, 888_888_888].map(|value| count(calls, U256::from(value)));
    let named = ["function set(uint256 amount,address to)"];
    let with = |items: &[&str], fixture| {
        let more = More { fixtures: &[fixture], ..Default::default() }.words();
        calls_with(items, &more)
    };
    let function = with(&named, ("fixture_amount", "uint256[]", false, vec![list.clone()]));
    assert!(both(&function).iter().all(|count| *count > 10), "{:?}", both(&function));
    // A public array is the same, read one by one, and the name may be written in another way.
    let getter = with(&named, ("fixtureAmount", "uint256", true, values.iter().map(DynSolValue::abi_encode).collect()));
    assert!(getter == function);
    let json = [&*entry("amount", "uint256", "uint256").replace("amountValue", "_amount")];
    assert!(both(&with(&json, ("fixture_amount", "uint256[]", false, vec![list.clone()]))).iter().all(|count| *count > 10));
    // Another name, another type, or no names.
    let without = calls_with(&named, &[]);
    assert_eq!(both(&without), [0; 2]);
    assert!(with(&named, ("fixture_other", "uint256[]", false, vec![list.clone()])) == without);
    assert!(with(&[SET], ("fixture_amount", "uint256[]", false, vec![list.clone()])) == without);
    let flags = DynSolValue::Array(vec![DynSolValue::Bool(true)]).abi_encode();
    assert!(with(&named, ("fixture_amount", "bool[]", false, vec![flags])) == without);
}

#[test]
fn a_list_that_cannot_be_read_is_an_error() {
    let why = |more: More| {
        let (input, base) = (Given { more: &more.words(), ..USUAL }.words().0, base(&sum()));
        error(&take(|len| unsafe { evm2_core_new(&base, input.as_ptr(), input.len(), len) }))
    };
    assert!(why(More { typed: &[("string", U256::ZERO)], ..Default::default() }).contains("type string"));
    let fixture = |name, kind, answers| why(More { fixtures: &[(name, kind, false, answers)], ..Default::default() });
    assert!(fixture("amounts", "uint256[]", vec![vec![0; 64]]).contains("amounts: not the name"));
    assert!(fixture("fixture_a", "uint256[]", vec![]).contains("one answer"));
    assert!(fixture("fixture_a", "uint256[]", vec![vec![1; 3]]).contains("fixture _a"));
}

#[test]
fn literals_have_the_types_that_foundry_gives_them() {
    let address = U256::from_be_slice(TARGET.as_slice()) | U256::ONE << 159;
    let numbers = [U256::from(300), address];
    let strings = [&b"hello"[..], b"\xff"].map(Bytes::from_static);
    let given = |typed: &[(String, U256)]| literals(&numbers, &strings, vec![Bytes::from_static(&[1, 2])], typed).unwrap();
    let literals = given(&[]);
    let words = |kind: &str| literals.words.iter().find(|(known, _)| known == kind).map(|(_, words)| words.clone());
    let (number, place) = (B256::from(U256::from(300)), B256::from(address));
    assert_eq!(words("uint8"), None);
    assert_eq!(words("uint16"), Some(vec![number]));
    assert_eq!(words("uint256"), Some(vec![number, place]));
    assert_eq!(words("address"), Some(vec![place]));
    let bytes32 = words("bytes32").unwrap();
    assert!([number, keccak256("hello"), B256::right_padding_from(b"hello")].iter().all(|word| bytes32.contains(word)));
    assert_eq!(literals.strings, ["hello", "\u{fffd}"]);
    assert_eq!(literals.bytes, [Bytes::from(vec![0xff]), Bytes::from(vec![1, 2])]);

    // As seed_num does it: the type itself, and every size that is large enough.
    let minus = |value: u64| U256::ZERO - U256::from(value);
    let typed = [("uint24", U256::from(9)), ("int24", minus(128)), ("int256", minus(129)), ("bytes2", address), ("address", U256::from(5))];
    let literals = given(&typed.map(|(kind, value)| (kind.to_string(), value)));
    let words = |kind: &str| {
        let known = literals.words.iter().find(|(known, _)| known == kind);
        known.map_or(vec![], |(_, words)| words.iter().map(|word| U256::from_be_bytes(word.0)).collect())
    };
    assert_eq!(words("uint24"), [U256::from(9)]);
    assert_eq!(words("uint8"), [U256::from(9)]);
    assert_eq!(words("uint16"), [U256::from(300), U256::from(9)]);
    assert_eq!(words("bytes32").last(), Some(&U256::from(9)));
    assert_eq!((words("int24"), words("int8")), (vec![minus(128)], vec![minus(128)]));
    assert_eq!(words("int16"), [minus(128), minus(129)]);
    assert_eq!(words("int256"), [minus(128), minus(129), minus(129)]);
    assert_eq!(words("bytes2"), [address]);
    assert_eq!(words("address"), [U256::from(5)], "no longer guessed by size");
}

#[test]
fn it_says_whether_the_calldata_is_an_encoding() {
    let base = base(&counter());
    let given = Given { items: &["function f(uint8,string)", "function none()", "function small((int8,bytes4,bool)[1])"], ..USUAL };
    let words = given.words();
    let core = Working::new(&base, reader_of(&words.0)).unwrap();
    let selector = |text: &str| keccak256(text)[..4].to_vec();
    let is_encoding = |target, calldata: Vec<u8>| {
        let call = Call { sender: SENDERS[0], target, calldata: calldata.into(), value: None, wait_seconds: None, wait_blocks: None, gas_price: None };
        core.arguments_of(&call).is_some()
    };
    let word = |number: u64| U256::from(number).to_be_bytes::<32>().to_vec();
    let mut text = b"abc".to_vec();
    text.resize(32, 0);
    let good = [selector("f(uint8,string)"), word(7), word(64), word(3), text].concat();
    assert!(is_encoding(TARGET, good.clone()));
    assert!(!is_encoding(SENDERS[0], good.clone()), "a contract that is not known");
    let changed = |at: usize, byte: u8| {
        let mut calldata = good.clone();
        calldata[at] = byte;
        is_encoding(TARGET, calldata)
    };
    assert!(changed(4 + 31, 8), "another argument");
    assert!(!changed(4 + 30, 1), "too large for a uint8");
    assert!(!changed(4 + 32 * 3 + 3, 1), "padding that is not 0");
    assert!(!changed(4 + 32 * 3, 0xff), "a string that is not text");
    assert!(!is_encoding(TARGET, [&good[..], &[0]].concat()), "a byte too many");
    assert!(!is_encoding(TARGET, good[..40].to_vec()));
    let small = |number: U256, bytes: &[u8], flag: u64| {
        let bytes = B256::right_padding_from(bytes).to_vec();
        is_encoding(TARGET, [selector("small((int8,bytes4,bool)[1])"), number.to_be_bytes::<32>().to_vec(), bytes, word(flag)].concat())
    };
    assert!(small(U256::MAX, &[1, 2, 3, 4], 1), "-1");
    assert!(small(U256::from(127), &[], 0));
    assert!(!small(U256::from(128), &[], 0) && !small(U256::MAX - U256::from(128), &[], 0));
    assert!(!small(U256::ZERO, &[1, 2, 3, 4, 5], 0));
    assert!(!small(U256::ZERO, &[], 2));
    assert!(is_encoding(TARGET, selector("none()")));
    assert!(!is_encoding(TARGET, [selector("none()"), vec![0]].concat()));
    assert!(!is_encoding(TARGET, vec![1, 2]));
}
