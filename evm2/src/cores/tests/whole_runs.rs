//! `evm2_core_runs` against the path with a step to Haskell for each call. `Books` keeps what Haskell
//! keeps, and at the end both paths must have the same books.
use super::*;
use std::collections::{BTreeMap, BTreeSet};

/// The topic of the event that is a sign.
const FAILED: u64 = 7;
const GAS: u64 = 1 << 30;
const BASE_GAS: u64 = 21000;

/// `set(uint256 a, address)` counts in slot 0 if `a & 3` is 0, reverts with a number if it is 1, fails
/// if it is 2 and the slot is 5 or more, with an event and then a plain revert, and otherwise goes
/// through a loop and returns 1. If `a & 127` is 13 it destroys itself, which evm2 refuses. With less than five bytes of calldata it is a question that fails with
/// an event if slot 0 is 6 or more.
fn contract() -> Vec<u8> {
    hex!(
        "36600511606f57" // CALLDATASIZE 5 GT @question JUMPI
        "5f5460043580600316" // PUSH0 SLOAD 4 CALLDATALOAD DUP1 3 AND
        "8015603c57" // DUP1 ISZERO @inc JUMPI
        "80600114604557" // DUP1 1 EQ @rev JUMPI
        "600214605a57" // 2 EQ @log JUMPI
        "50600716" // POP 7 AND
        "5b801560335760019003602656" // :loop DUP1 ISZERO @done JUMPI 1 SWAP1 SUB @loop JUMP
        "5b60015f5260205ff3" // :done 1 PUSH0 MSTORE 32 PUSH0 RETURN
        "5b50506001015f5500" // :inc POP POP 1 ADD PUSH0 SSTORE STOP
        "5b5080607c16600c14606c57600c165f5260205ffd" // :rev POP DUP1 124 AND 12 EQ @gone JUMPI 12 AND PUSH0 MSTORE 32 PUSH0 REVERT
        "5b50600511606a5760075f5fa15f5ffd" // :log POP 5 GT @quiet JUMPI 7 PUSH0 PUSH0 LOG1 PUSH0 PUSH0 REVERT
        "5b00" // :quiet STOP
        "5b5fff" // :gone PUSH0 SELFDESTRUCT
        "5b5f54600611606a5760075f5fa100" // :question PUSH0 SLOAD 6 GT @quiet JUMPI 7 PUSH0 PUSH0 LOG1 STOP
    )
    .to_vec()
}

/// One argument of a function: numbers with count, smallest and largest.
type Range = Option<(u64, U256, U256)>;

#[derive(Default, Debug, PartialEq)]
struct Row {
    calls: u64,
    successes: u64,
    lengths: Option<(u64, u64)>,
    first_argument: [Range; 2],
    reverts: BTreeMap<Bytes, u64>,
}

/// What Haskell knows of a campaign.
#[derive(Default, Debug, PartialEq)]
struct Books {
    runs: u64,
    calls: u64,
    gas: u64,
    twice: u64,
    functions: BTreeMap<(Address, u64), Row>,
    not_exact: Vec<(Bytes, bool, Bytes)>,
    /// Code and place: entries, and those in reverted calls.
    entries: BTreeMap<(Bytes, u64), (u64, u64)>,
    /// Code, depth and place.
    covered: BTreeSet<(Bytes, u64, u64)>,
    jumps: BTreeSet<(Bytes, u64, u64)>,
    /// Code, last instruction, how it ended.
    endings: BTreeSet<(Bytes, u64, u8)>,
    /// Run and call.
    failures: BTreeSet<(u64, u64, &'static str)>,
    /// The calls that evm2 refused, in the same way.
    refused: Vec<(u64, u64)>,
}

/// A worker, its books, and the codes behind the numbers.
struct Campaign {
    worker: Worker,
    books: Books,
    codes: BTreeMap<u64, Bytes>,
    every: Option<u64>,
    /// With kept time the longest wait, for seconds and blocks.
    longest: Option<U256>,
    /// What the last call passed and went with it, see `runs::wait_longer`.
    passed: [U256; 2],
    /// This run plays a file of the start corpus, as it is.
    replays: bool,
    /// The calls of the runs that came back, as they were made.
    came_back: Vec<Vec<Call>>,
    /// How often the numbers of the codes started again. What was covered is new for the machine then.
    started_again: u64,
}

/// How a call ended.
#[derive(Debug, PartialEq)]
struct End {
    reverted: bool,
    gas_used: u64,
    output: Bytes,
}

fn merge(range: &mut Range, count: u64, smallest: U256, largest: U256) {
    let (known, least, most) = range.unwrap_or((0, smallest, largest));
    *range = Some((known + count, least.min(smallest), most.max(largest)));
}

fn gas_before(call: &Call) -> u64 {
    BASE_GAS + call.calldata.iter().map(|byte| if *byte == 0 { 4 } else { 16 }).sum::<u64>()
}

impl Campaign {
    fn new(given: Given, every: Option<u64>) -> Self {
        Self::on(base(&contract()), given, every, None)
    }

    fn on(base: Base, given: Given, every: Option<u64>, longest: Option<U256>) -> Self {
        let worker = Worker::new(base, given);
        let mut out = Writer::default();
        // the same block as in `Worker::input_of`
        [0, 0, 0, 0, 0].iter().for_each(|number| out.word(&U256::from(*number)));
        out.word(&U256::MAX);
        out.0.extend([GAS, BASE_GAS, 4, 16]);
        maybe(&mut out, every);
        if let Some(longest) = longest {
            out.u64(1);
            [longest; 2].iter().for_each(|most| out.word(most));
        }
        let set = take(|len| unsafe { runs::evm2_core_setup(worker.core, out.0.as_ptr(), out.0.len(), len) });
        assert_eq!(set, [0]);
        Self { worker, books: Books::default(), codes: BTreeMap::new(), every, longest, passed: Default::default(), replays: false, came_back: vec![], started_again: 0 }
    }

    /// The same with a start corpus: its second call has a byte too many, so it is no exact encoding.
    fn with_a_file(given: Given, every: Option<u64>) -> Self {
        let mut campaign = Self::new(given, every);
        let mut calls = vec![question(); DEPTH as usize];
        for (number, call) in calls.iter_mut().enumerate() {
            let arguments = DynSolValue::Tuple(vec![DynSolValue::Uint(U256::from(number * 5), 256), DynSolValue::Address(TARGET)]);
            call.calldata = [&selector(SET)[..], &arguments.abi_encode_params(), &[0][..(number == 1) as usize]].concat().into();
        }
        assert_eq!(campaign.worker.import(&calls), [0, 1]);
        campaign
    }

    fn input(&mut self, call: &Call) -> Vec<u64> {
        self.worker.time += call.wait_seconds.unwrap_or_default();
        self.worker.block += call.wait_blocks.unwrap_or_default();
        let mut input = self.worker.input_of(call, 0);
        // block, sender, target and value come before the gas
        input[36] = GAS - gas_before(call);
        input
    }

    /// Sets the clock after a call that began at `began`. Gives what goes to the next one.
    fn after(&mut self, began: (U256, U256), now: (U256, U256), reverted: bool) -> [U256; 2] {
        (self.worker.block, self.worker.time) = if reverted { began } else { now };
        if reverted { [now.1 - began.1, now.0 - began.0] } else { Default::default() }
    }

    /// The call as it is made.
    fn with_passed(&self, call: &Call) -> Call {
        let mut call = call.clone();
        if let Some(longest) = self.longest
            && !self.replays
        {
            for (wait, passed) in [&mut call.wait_seconds, &mut call.wait_blocks].into_iter().zip(self.passed) {
                if !passed.is_zero() && wait.unwrap_or_default() <= longest {
                    *wait = Some(wait.unwrap_or_default() + passed);
                }
            }
        }
        call
    }

    /// Whether the question fails now.
    fn ask(&mut self, call: u64) {
        let late = self.with_passed(&question());
        let mut input = Writer::default();
        input.word(&(self.worker.block + late.wait_blocks.unwrap_or_default()));
        input.word(&(self.worker.time + late.wait_seconds.unwrap_or_default()));
        input.0.extend(&self.worker.input_of(&question(), 0)[8..32]);
        input.u64(GAS);
        input.word(&U256::ZERO);
        input.u64(1);
        input.bytes(&question().calldata);
        let machine = self.worker.machine;
        let answer = take(|len| unsafe { crate::check::evm2_machine_check(machine, input.0.as_ptr(), input.0.len(), len) });
        // it returned nothing, with an event or without
        assert_eq!(answer[..4], [0, 1, 0, 0]);
        if answer[4] == 1 {
            self.books.failures.insert((self.books.runs, call, "question"));
        }
    }

    /// After a call, the one with this number.
    fn ask_if_due(&mut self, made: u64, call: &Call, end: &End) {
        let passed = self.longest.is_some() && !self.replays && self.passed != [U256::ZERO; 2];
        let same = end.reverted && !passed && call.wait_seconds.is_none() && call.wait_blocks.is_none();
        if self.every.is_some_and(|every| every > 0 && made % every == 0) && !(self.every == Some(1) && same) {
            self.ask(made);
        }
    }

    fn ask_at_the_end(&mut self, made: u64) {
        if self.every.is_some_and(|every| every == 0 || made == 0 || made % every != 0) {
            self.ask(made);
        }
    }

    /// Books the answer to a call.
    fn book(&mut self, number: u64, call: &Call, exact: bool, answer: &[u64]) -> End {
        assert_eq!(answer[0], 0, "{}", error(answer));
        let words = &mut reader_of(&answer[1..]);
        let (reverted, gas_left) = (words.u64() != 0, words.u64());
        // `warp` and `roll` go with a reverted call
        let now = (words.word(), words.word());
        self.passed = self.after((self.worker.block, self.worker.time), now, reverted);
        let output = words.bytes();
        let logs = many(words, |words| {
            words.address();
            let topics = many(words, Reader::word);
            words.bytes();
            topics
        });
        for _ in 0..words.u64() {
            words.address();
            let flags = words.u64();
            words.word();
            words.u64();
            assert_eq!(flags, 0);
            many(words, |words| (words.word(), words.word()));
        }
        for (unit, _, code) in many(words, |words| (words.u64(), words.u64(), words.bytes())) {
            self.codes.insert(unit, code);
        }
        for (unit, depth, places) in many(words, |words| (words.u64(), words.u64(), many(words, Reader::u64))) {
            self.books.covered.extend(places.into_iter().map(|place| (self.codes[&unit].clone(), depth, place)));
        }
        for (unit, from, to) in many(words, |words| (words.u64(), words.u64(), words.u64())) {
            self.books.jumps.insert((self.codes[&unit].clone(), from, to));
        }
        let (unit, last, then) = (words.u64(), words.u64(), words.u64());
        let how = if reverted { 0 } else { 1 + output.last().copied().unwrap_or(1) };
        self.books.endings.insert((self.codes[&unit].clone(), last, how));
        self.do_what_it_said(then);

        let end = End { reverted, gas_used: GAS - gas_left, output };
        self.books.calls += 1;
        self.books.gas += end.gas_used;
        if logs.iter().any(|topics| topics[0] == U256::from(FAILED)) {
            self.books.failures.insert((self.books.runs, number, "call"));
        }
        if !exact {
            self.books.not_exact.push((call.calldata.clone(), reverted, end.output.clone()));
            return end;
        }
        let selector = u32::from_be_bytes(call.calldata[..4].try_into().unwrap()) as u64;
        let row = self.books.functions.entry((call.target, selector)).or_default();
        let length = call.calldata.len() as u64;
        row.calls += 1;
        row.successes += !reverted as u64;
        let (shortest, longest) = row.lengths.unwrap_or((length, length));
        row.lengths = Some((shortest.min(length), longest.max(length)));
        let first = U256::from_be_slice(&call.calldata[4..36]);
        merge(&mut row.first_argument[reverted as usize], 1, first, first);
        if reverted {
            *row.reverts.entry(end.output.clone()).or_default() += 1;
        }
        end
    }

    /// The line hits, which may be asked for between any two calls.
    fn take_counts(&mut self) {
        let words = self.worker.counts();
        book_counts(&words, &self.codes, &mut self.books);
    }

    /// See `Seen::after_call`.
    fn do_what_it_said(&mut self, then: u64) {
        if then & 2 != 0 {
            self.take_counts();
        }
        if then & 1 != 0 {
            self.codes.clear();
            self.started_again += 1;
        }
    }

    /// Gives the machine the state after these calls, without a trace.
    fn go_to(&mut self, before: &[Call]) {
        (self.worker.block, self.worker.time) = (U256::ZERO, U256::ZERO);
        self.passed = Default::default();
        unsafe { evm2_machine_reset(self.worker.machine, std::ptr::null(), 0) };
        for call in before {
            let input = self.input(&self.with_passed(call));
            let (block, tx, _) = read_call(reader_of(&input));
            let done = unsafe { &mut *self.worker.machine }.repeat(block, &tx);
            // of a call that evm2 refuses hevm says that it reverted
            self.passed = match done {
                Ok(done) => self.after((block.number, block.timestamp), (done.number, done.timestamp), !done.stop.is_success()),
                Err(_) => Default::default(),
            };
        }
    }

    /// A run on the path of today.
    fn step_by_step(&mut self) -> Vec<Call> {
        let answer = take(|len| unsafe { evm2_core_begin(self.worker.core, len) });
        let words = &mut reader_of(&answer[1..]);
        if words.u64() == 1 {
            words.u64();
        }
        let before = many(words, read_core_call);
        self.replays = words.u64() == 1;
        self.go_to(&before);
        let calls = self.go_on(Vec::new(), None);
        self.replays = false;
        calls
    }

    /// The rest of a run. `next`: a call that the core gave already, and whether it is exact.
    fn go_on(&mut self, mut calls: Vec<Call>, mut next: Option<(Call, bool)>) -> Vec<Call> {
        loop {
            let made = calls.len() as u64;
            let (call, exact) = match next.take() {
                Some(next) => next,
                None => match &self.worker.next()[..] {
                    [1] => {
                        self.ask_at_the_end(made);
                        assert_eq!(self.worker.end()[0], 0);
                        self.books.runs += 1;
                        return calls;
                    }
                    next => (self.with_passed(&read_core_call(&mut reader_of(&next[1..]))), next.last() == Some(&1)),
                },
            };
            let input = self.input(&call);
            let answer = self.worker.run(&input);
            let end = if matches!(answer[0], 3 | 4) {
                // hevm says that it reverted
                assert_eq!(self.worker.tell_plain(1)[0], 0);
                self.books.refused.push((self.books.runs, made + 1));
                self.passed = Default::default();
                End { reverted: true, gas_used: 0, output: Bytes::new() }
            } else {
                self.book(made + 1, &call, exact, &answer)
            };
            self.ask_if_due(made + 1, &call, &end);
            calls.push(call);
        }
    }

    fn signs(&self) -> Vec<u64> {
        let mut out = Writer::default();
        out.u64(0);
        out.u64(1);
        out.word(&U256::from(FAILED));
        out.0.extend([0, 0]);
        out.u64(self.every.is_some() as u64);
        if self.every.is_some() {
            out.address(&question().sender);
            out.address(&TARGET);
            out.0.extend([1, 0]);
            out.bytes(&question().calldata);
        }
        out.0
    }

    /// One batch. Gives back its reason, and why a run came back.
    fn batch(&mut self, most_ms: Option<u64>, most_calls: Option<u64>, turn: Option<u64>, compare: bool) -> (u64, Vec<(u64, u64)>) {
        let mut out = Writer::default();
        [most_ms, most_calls, turn].iter().for_each(|most| maybe(&mut out, *most));
        out.u64(compare as u64);
        out.0.append(&mut self.signs());
        let (core, machine) = (self.worker.core, self.worker.machine);
        let answer = take(|len| unsafe { runs::evm2_core_runs(core, machine, out.0.as_ptr(), out.0.len(), len) });
        assert!(answer[0] <= 4, "{}", error(&answer));
        let words = &mut reader_of(&answer[1..]);
        match answer[0] {
            0 => drop(words.u64()),
            1 => {}
            2 => {
                // there is no such account
                let mut account = Writer::default();
                account.address(&words.address());
                account.u64(0);
                unsafe { evm2_learn_account(self.worker.base, account.0.as_ptr(), account.0.len()) };
            }
            3 => {
                let mut slot = Writer::default();
                slot.address(&words.address());
                slot.word(&words.word());
                slot.word(&U256::ZERO);
                unsafe { evm2_learn_slot(self.worker.base, slot.0.as_ptr()) };
            }
            _ => assert_eq!(string(words), "SelfDestruct"),
        }
        read_sums(words, &mut self.books);
        self.do_what_it_said(words.u64());
        if !matches!(answer[0], 1 | 4) {
            assert!(words.is_empty());
            return (answer[0], vec![]);
        }

        let why = many(words, |words| (words.u64(), words.u64()));
        let before = many(words, read_core_call);
        let end = |words: &mut Reader<'_>| End { reverted: words.u64() != 0, gas_used: words.u64(), output: words.bytes() };
        let calls = many(words, |words| (read_core_call(words), words.u64() != 0, end(words)));
        let next = (words.u64() != 0).then(|| (read_core_call(words), words.u64() != 0));
        assert!(next.is_none() || answer[0] == 4);
        self.take_counts();
        let old = std::mem::take(&mut self.books);
        // Haskell makes it once more.
        let news = |books: &Books| books.covered.len() + books.jumps.len() + books.endings.len();
        let mut new = BTreeSet::new();
        self.books.runs = old.runs;
        // only `the_time_of_reverted_calls_stays` needs to know, and its file is played first
        self.replays = self.longest.is_some() && old.runs == 0;
        (self.books.covered, self.books.jumps, self.books.endings) = (old.covered.clone(), old.jumps.clone(), old.endings.clone());
        self.go_to(&before);
        for (number, (call, exact, end)) in (1..).zip(&calls) {
            let known = news(&self.books);
            let input = self.input(call);
            let answer = self.worker.run_plainly(&input);
            assert_eq!(self.book(number, call, *exact, &answer), *end);
            if news(&self.books) > known {
                new.insert((0, number));
            }
            self.ask_if_due(number, call, end);
        }
        if answer[0] == 4 {
            assert!(!self.replays);
            assert!(why.is_empty() && words.is_empty());
            self.go_on(calls.into_iter().map(|(call, ..)| call).collect(), next);
            self.take_counts();
            let one = std::mem::replace(&mut self.books, old);
            self.books.add(one);
            return (4, vec![]);
        }
        self.ask_at_the_end(calls.len() as u64);
        self.replays = false;
        self.came_back.push(calls.into_iter().map(|(call, ..)| call).collect());
        self.books.runs += 1;
        self.take_counts();

        // Every reason is a real one, and nothing is missing.
        let forgotten = self.started_again > 0 || why.iter().any(|(kind, _)| *kind == 5);
        assert!(forgotten || why.iter().copied().filter(|(kind, _)| *kind == 0).collect::<BTreeSet<_>>() == new);
        let failed = |what: &str| self.books.failures.iter().filter(|(_, _, kind)| *kind == what).map(|(_, call, _)| *call).collect::<Vec<_>>();
        let said = |kind: u64| why.iter().filter(|(of, _)| *of == kind).map(|(_, call)| *call).collect::<Vec<_>>();
        assert_eq!(said(1), failed("call"));
        if compare {
            assert_eq!(said(2), failed("question"));
            let mut sums = Books::default();
            read_sums(words, &mut sums);
            let counts = many(words, Reader::u64);
            book_counts(&counts, &self.codes, &mut sums);
            assert_eq!((sums.runs, sums.calls, sums.gas), (1, self.books.calls, self.books.gas));
            assert_eq!(sums.entries, self.books.entries);
            assert_eq!(sums.functions, self.books.functions);
            assert_eq!(sums.not_exact, self.books.not_exact);
            // The last value of slot 0, if it was written.
            let mut slot = None;
            for _ in 0..words.u64() {
                words.address();
                words.u64();
                words.word();
                words.u64();
                many(words, |words| (words.word(), words.word())).into_iter().for_each(|(_, value)| slot = Some(value));
            }
            let machine = unsafe { &mut *self.worker.machine };
            let now = machine.evm.state_mut().read_committed_storage(&TARGET, &U256::ZERO).ok().unwrap();
            assert!(slot.is_none_or(|slot| slot == now));
        }
        assert!(words.is_empty());
        let one = std::mem::replace(&mut self.books, old);
        self.books.add(one);
        (1, why)
    }
}

fn selector(declaration: &str) -> [u8; 4] {
    Function::parse(declaration).unwrap().selector().into()
}

/// The question as a call.
fn question() -> Call {
    let calldata = Bytes::from_static(&[1]);
    Call { sender: SENDERS[0], target: TARGET, calldata, value: None, wait_seconds: None, wait_blocks: None, gas_price: None }
}

fn book_counts(words: &[u64], codes: &BTreeMap<u64, Bytes>, books: &mut Books) {
    let words = &mut reader_of(words);
    books.twice += words.u64();
    for _ in 0..words.u64() {
        let code = codes[&words.u64()].clone();
        for (entries, reverted, places) in many(words, |words| (words.u64(), words.u64(), many(words, Reader::u64))) {
            for place in places {
                let known = books.entries.entry((code.clone(), place)).or_default();
                *known = (known.0 + entries, known.1 + reverted);
            }
        }
    }
}

fn read_sums(words: &mut Reader<'_>, books: &mut Books) {
    books.runs += words.u64();
    books.calls += words.u64();
    books.gas += words.u64();
    for _ in 0..words.u64() {
        let row = books.functions.entry((words.address(), words.u64())).or_default();
        row.calls += words.u64();
        row.successes += words.u64();
        let (shortest, longest) = row.lengths.unwrap_or((u64::MAX, 0));
        row.lengths = Some((shortest.min(words.u64()), longest.max(words.u64())));
        for range in &mut row.first_argument {
            let arguments = many(words, |words| match words.u64() {
                0 => None,
                1 => Some((words.u64(), words.word(), words.word())),
                other => panic!("no argument of kind {other}"),
            });
            if let [first, second] = arguments[..] {
                assert_eq!(second, None, "an address");
                let (count, smallest, largest) = first.unwrap();
                merge(range, count, smallest, largest);
            }
        }
        let reverts = many(words, |words| (words.bytes(), words.u64()));
        let order = many(words, Reader::u64);
        for (number, (output, count)) in reverts.into_iter().enumerate() {
            assert_eq!(order.iter().filter(|which| **which == number as u64).count() as u64, count);
            *row.reverts.entry(output).or_default() += count;
        }
    }
    for _ in 0..words.u64() {
        words.address();
        books.not_exact.push((words.bytes(), words.u64() != 0, words.bytes()));
        words.u64();
    }
}

impl Books {
    /// Adds the books of one run. Its coverage has what was known before.
    fn add(&mut self, run: Self) {
        self.runs += 1;
        self.calls += run.calls;
        self.gas += run.gas;
        self.twice += run.twice;
        for (function, new) in run.functions {
            let row = self.functions.entry(function).or_default();
            row.calls += new.calls;
            row.successes += new.successes;
            let ((a, b), (c, d)) = (row.lengths.or(new.lengths).unwrap(), new.lengths.unwrap());
            row.lengths = Some((a.min(c), b.max(d)));
            for (range, new) in row.first_argument.iter_mut().zip(new.first_argument) {
                new.into_iter().for_each(|(count, smallest, largest)| merge(range, count, smallest, largest));
            }
            new.reverts.into_iter().for_each(|(output, count)| *row.reverts.entry(output).or_default() += count);
        }
        self.not_exact.extend(run.not_exact);
        for (place, (entries, reverted)) in run.entries {
            let known = self.entries.entry(place).or_default();
            *known = (known.0 + entries, known.1 + reverted);
        }
        (self.covered, self.jumps, self.endings) = (run.covered, run.jumps, run.endings);
        self.failures.extend(run.failures);
        self.refused.extend(run.refused);
    }
}

const RUNS: u64 = 300;

/// The same campaign on both paths, with batches of every kind.
#[test]
fn whole_runs_leave_the_same_books() {
    // failed calls and questions, calls that are no exact encoding, outputs of reverts, refused calls
    let mut seen = [0; 5];
    for (saved_states, longest_wait, every) in [(false, None, Some(1)), (true, None, Some(3)), (true, Some(50), Some(0)), (false, Some(9), None)] {
        let given = Given { saved_states, longest_wait, ..USUAL };
        let mut plain = Campaign::with_a_file(given, every);
        for _ in 0..RUNS {
            plain.step_by_step();
        }
        plain.take_counts();
        plain.books.not_exact.sort();
        let stats = plain.worker.stats();
        seen[0] += plain.books.failures.iter().filter(|(_, _, kind)| *kind == "call").count();
        seen[1] += plain.books.failures.iter().filter(|(_, _, kind)| *kind == "question").count();
        seen[2] += plain.books.not_exact.len();
        seen[3] += plain.books.functions.values().map(|row| row.reverts.len()).sum::<usize>();
        seen[4] += plain.books.refused.len();

        for (milliseconds, turn, compare) in [(None, None, false), (Some(0), None, false), (None, Some(7), false), (None, None, true)] {
            let mut whole = Campaign::with_a_file(given, every);
            let mut came_back = 0;
            let mut stopped = 0;
            while whole.books.runs < RUNS {
                let left = (RUNS - whole.books.runs) * (DEPTH + 1);
                let (reason, why) = whole.batch(milliseconds, Some(left), turn, compare);
                came_back += (reason != 0) as u64;
                stopped += (reason == 0) as u64;
                assert_eq!(compare && reason == 1, why.iter().any(|(kind, _)| *kind == 4));
                // Haskell uses the machine for something else, also in the middle of a run.
                if stopped % 5 == 1 {
                    unsafe { evm2_machine_reset(whole.worker.machine, std::ptr::null(), 0) };
                }
                if stopped % 3 == 1 {
                    whole.take_counts();
                }
            }
            whole.take_counts();
            whole.books.not_exact.sort();
            assert_eq!(whole.worker.stats(), stats);
            assert_eq!(whole.books, plain.books);
            assert!(came_back > 20 && (compare || came_back < RUNS - 50), "{came_back}");
        }
    }
    assert!(seen.iter().all(|count| *count > 10), "{seen:?}");
}

/// One path may go on where the other one stopped, and neither has the states of the other.
#[test]
fn both_paths_take_turns() {
    let given = Given { saved_states: true, ..USUAL };
    let (mut plain, mut mixed) = (Campaign::new(given, Some(1)), Campaign::new(given, Some(1)));
    (0..RUNS).for_each(|_| drop(plain.step_by_step()));
    while mixed.books.runs < RUNS {
        if mixed.books.runs / 20 % 2 == 0 {
            mixed.step_by_step();
        } else {
            mixed.batch(None, Some(1), None, false);
        }
    }
    plain.take_counts();
    mixed.take_counts();
    plain.books.not_exact.sort();
    mixed.books.not_exact.sort();
    assert_eq!(mixed.worker.stats(), plain.worker.stats());
    assert_eq!(mixed.books, plain.books);
}

/// Values of a live chain are learned when they are missing, also for a question, and the run goes on.
#[test]
fn what_a_live_chain_has_is_learned_on_the_way() {
    let mut live = base(&contract());
    live.live = true;
    live.accounts.values_mut().for_each(|account| account.complete = false);
    for every in [None, Some(1)] {
        let (mut plain, mut whole) = (Campaign::new(USUAL, every), Campaign::on(live_copy(&live), USUAL, every, None));
        (0..50).for_each(|_| drop(plain.step_by_step()));
        let mut reasons = BTreeSet::new();
        while whole.books.runs < 50 {
            reasons.insert(whole.batch(None, Some(1), None, false).0);
        }
        assert!(reasons.contains(&2) && reasons.contains(&3), "{reasons:?}");
        plain.take_counts();
        whole.take_counts();
        assert_eq!(whole.books, plain.books);
    }
}

fn live_copy(base: &Base) -> Base {
    Base { live: true, accounts: base.accounts.clone(), ..Default::default() }
}

/// After too many codes their numbers start again, also if no run comes back then: line hits must not
/// come with a number that Haskell has forgotten. Several times, because a run that comes back hides it.
#[test]
fn the_books_are_the_same_after_too_many_codes() {
    let (mut plain, mut whole) = (Campaign::new(USUAL, None), Campaign::new(USUAL, None));
    (0..RUNS).for_each(|_| drop(plain.step_by_step()));
    let (mut stayed, mut filled) = (0, 0);
    while whole.books.runs < RUNS {
        if whole.books.runs >= 100 + 10 * filled {
            filled += 1;
            let seen = unsafe { &mut *whole.worker.machine }.seen();
            for number in 0..3001_u32 {
                let code = number.to_be_bytes();
                seen.unit(&Default::default(), true, keccak256(code), &code);
            }
        }
        let reason = whole.batch(None, Some(1), None, false).0;
        stayed += (whole.started_again == filled && filled > 0 && reason == 0) as u64;
    }
    assert_eq!((filled, whole.started_again), (20, 20));
    assert!(stayed > 20, "{stayed}");
    plain.take_counts();
    whole.take_counts();
    assert_eq!(whole.worker.stats(), plain.worker.stats());
    plain.books.not_exact.sort();
    whole.books.not_exact.sort();
    assert_eq!(whole.books, plain.books);
}

/// Haskell may make a call that has to report everything, in the middle of a run. What the run had
/// reached is not known any more, so it goes back.
#[test]
fn a_run_goes_back_when_the_machine_forgot_what_it_reached() {
    let mut campaign = Campaign::new(USUAL, None);
    while campaign.books.runs < 100 {
        campaign.batch(None, Some(1), None, false);
    }
    // until a run has no call that evm2 refuses
    loop {
        let calls = campaign.books.calls;
        // the first call of a run
        if campaign.batch(Some(0), None, None, false).0 != 0 {
            continue;
        }
        let input = campaign.worker.input_of(&question(), 1);
        campaign.worker.run_plainly(&input);
        campaign.take_counts();
        let (reason, why) = campaign.batch(None, Some(0), None, false);
        if reason == 1 {
            assert_eq!(why[0], (5, 1));
            assert_eq!(campaign.books.calls, calls + DEPTH);
            return;
        }
    }
}

/// `set(uint256 a, address)` keeps the time in slot 0 if `a & 1` is 0, and then fails if `a & 4` is 4 and
/// the block is later than 100,000. Otherwise it moves the block 100,000 ahead, also the time if `a & 2`
/// is 0, and reverts. The question fails if slot 0 is later than 100,000 or it
/// is later than 250,000 now. The longest wait is 50, so that
/// nothing fails without the time of the reverted calls.
fn clock() -> Vec<u8> {
    hex!("36600511609d576004358060011615607f5780600216604a5763e5d6bf0260e01b5f52620186a042016004525f5f60245f5f737109709ecfa91a80626ff3989d68f67f5b1dd12d5af1505b631f7b4f3060e01b5f52620186a043016004525f5f60245f5f737109709ecfa91a80626ff3989d68f67f5b1dd12d5af1505f5ffd5b425f5560021c600116620186a0431116609457005b60075f5fa15f5ffd5b620186a05f54116203d09042111760b057005b60075f5fa100").to_vec()
}

/// The next call begins after the time that a reverted one passed, on both paths and also in a run that
/// begins at a saved state, that is brought back, or that goes back.
#[test]
fn the_time_of_reverted_calls_stays() {
    // Without waits of its own the core leaves reverted calls out, and mostly no question follows them.
    let kinds_of_campaign = [
        (false, Some(1), Some(50), Some(50)),
        (true, Some(1), Some(50), Some(50)),
        (true, Some(0), Some(50), Some(50)),
        (true, Some(1), Some(50), None),
        (true, Some(1), None, Some(50)),
    ];
    for (saved_states, every, longest, longest_wait) in kinds_of_campaign {
        let new = || {
            let mut campaign = Campaign::on(base(&clock()), Given { saved_states, longest_wait, ..USUAL }, every, longest.map(U256::from));
            if longest.is_some() {
                // from an older campaign: the first call reverts, and the wait of the second one has its time
                let file = [(3, 0), (2, 100_010), (0, 0), (1, 100_020), (4, 100_030)].map(|(a, wait)| {
                    let arguments = DynSolValue::Tuple(vec![DynSolValue::Uint(U256::from(a), 256), DynSolValue::Address(TARGET)]);
                    let calldata = [&selector(SET)[..], &arguments.abi_encode_params()].concat().into();
                    Call { calldata, wait_blocks: Some(U256::from(wait)), ..question() }
                });
                assert_eq!(campaign.worker.import(&file), [0, 1]);
            }
            campaign
        };
        let mut plain = new();
        let runs: Vec<_> = (0..RUNS).map(|_| plain.step_by_step()).collect();
        plain.take_counts();
        let kinds: BTreeSet<_> = plain.books.failures.iter().map(|(_, _, kind)| *kind).collect();
        assert_eq!(kinds, longest.map_or(BTreeSet::new(), |_| BTreeSet::from(["call", "question"])));
        // some calls in a row that revert, each one leaves its time
        let long = |call: &Call| call.wait_blocks.is_some_and(|wait| wait > U256::from(100_000));
        assert_eq!(runs.iter().any(|calls| calls.windows(2).any(|two| two.iter().all(long))), longest.is_some());

        for (milliseconds, compare, turns) in [(None, false, false), (Some(0), false, false), (None, true, false), (None, false, true)] {
            let mut whole = new();
            let mut batches = 0;
            while whole.books.runs < RUNS {
                // A state that the other path saw is not in Rust: the calls that lead there are made again.
                if turns && whole.books.runs / 20 % 2 == 0 {
                    whole.step_by_step();
                    continue;
                }
                let left = if turns { 1 } else { (RUNS - whole.books.runs) * (DEPTH + 1) };
                whole.batch(milliseconds, Some(left), None, compare);
                batches += 1;
                // the run that is open has to be brought back
                if batches % 3 == 1 {
                    unsafe { evm2_machine_reset(whole.worker.machine, std::ptr::null(), 0) };
                }
            }
            whole.take_counts();
            assert_eq!(whole.worker.stats(), plain.worker.stats());
            assert_eq!(whole.books, plain.books);
            assert!(!compare || whole.came_back == runs);
        }
    }
}
