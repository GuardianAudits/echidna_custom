//! Checks on small contracts that run in a machine.

use crate::{Session, Step, files};
use alloy_primitives::{Address, Bytes, U256, hex, keccak256};
use echidna_evm2::{Base, Machine};
use sha2::{Digest, Sha256};
use foundry_core::*;
use std::sync::Arc;

const TARGET: Address = Address::with_last_byte(0xC0);
const CODELESS: Address = Address::with_last_byte(0xE0);
const ABI: &str = r#"[
  {"type":"function","name":"set","stateMutability":"nonpayable","outputs":[],
   "inputs":[{"name":"amount","type":"uint256"},{"name":"who","type":"address"}]},
  {"type":"function","name":"pay","stateMutability":"payable","outputs":[{"name":"","type":"uint256"}],
   "inputs":[{"name":"small","type":"uint8"}]},
  {"type":"function","name":"look","stateMutability":"view","outputs":[],"inputs":[]}]"#;

fn start(settings: Settings, seed: u64) -> Start {
    let account = |address, code: &'static [u8], storage| Account {
        address,
        nonce: 1,
        balance: U256::from(7),
        code: Bytes::from_static(code),
        storage,
    };
    Start {
        state: State {
            accounts: vec![
                // PUSH2 0xbeef; STOP
                account(TARGET, &[0x61, 0xbe, 0xef, 0x00], vec![(U256::ZERO, U256::from(4242))]),
                account(CODELESS, &[], vec![]),
            ],
        },
        build: Build {
            targets: vec![Target {
                address: TARGET,
                name: "src/Small.sol:Small".into(),
                abi_json: ABI.into(),
                only: vec![],
                never: vec![],
                storage_layout_json: None,
            }],
            senders: vec![],
            excluded_senders: vec![],
            libraries: vec![],
            literals: Literals { words: vec![], strings: vec![], bytes: vec![] },
            fixtures: vec![],
            enums: vec![],
        },
        settings,
        seed: U256::from(seed),
    }
}

/// The contract in examples/planted, which needs three right calls in one run.
fn planted() -> Start {
    let file = |text: &str| serde_json::from_str::<serde_json::Value>(text).unwrap();
    let state = file(include_str!("../examples/planted/state.json"));
    let build = file(include_str!("../examples/planted/build.json"));
    let (address, account) = state.as_object().unwrap().iter().next().unwrap();
    let mut start = start(Settings { depth: 50, ..Settings::foundry(0, 1) }, 1);
    start.state.accounts = vec![Account {
        address: address.parse().unwrap(),
        nonce: 1,
        balance: U256::ZERO,
        code: account["code"].as_str().unwrap().parse().unwrap(),
        storage: vec![],
    }];
    start.build.targets[0].address = address.parse().unwrap();
    start.build.targets[0].abi_json = build["targets"][0]["abi"].to_string();
    start
}

fn session(start: Start) -> Session {
    let block = echidna_evm2::Block { gas_limit: U256::MAX, ..Default::default() };
    Session::new(start, 1, block, 1 << 30).unwrap()
}

#[test]
fn a_session_finds_the_planted_bug_and_replays_it() {
    let holds = Bytes::copy_from_slice(&keccak256("holds()")[..4]);
    let mut fuzzer = session(planted());
    let target = planted().build.targets[0].address;
    let mut calls = 0;
    let broke = 'search: loop {
        let mut made = fuzzer.begin_run().prefix;
        while let Some(step) = fuzzer.step() {
            calls += 1;
            assert!(calls < 200_000, "the bug was not found");
            made.push(step.call);
            if !fuzzer.holds(target, holds.clone()) {
                break 'search made;
            }
        }
        fuzzer.end_run(true);
    };
    assert!(fuzzer.unsupported().is_empty());

    let mut other = session(planted());
    other.import(broke.clone());
    other.begin_run();
    for call in &broke {
        assert!(other.holds(target, holds.clone()));
        assert_eq!(&other.step().unwrap().call, call);
    }
    assert!(!other.holds(target, holds.clone()));
    // The next run starts from the beginning again.
    other.end_run(true);
    other.begin_run();
    assert!(other.holds(target, holds));
}

#[test]
fn a_call_with_a_false_assumption_leaves_nothing() {
    // SSTORE(0, 1), then vm.assume(false), then STOP
    let assume = [&[0x4c, 0x63, 0xe5, 0x62][..], &[0; 28]].concat();
    let start_of_call = hex::decode("5f525f5f60245f5f737109709ecfa91a80626ff3989d68f67f5b1dd12d5af100").unwrap();
    let code = [&[0x60, 1, 0x5f, 0x55, 0x7f][..], &assume, &start_of_call].concat();
    let mut start = start(Settings { depth: 3, ..Settings::foundry(0, 1) }, 1);
    start.state.accounts[0].code = code.into();
    start.state.accounts[0].storage.clear();
    let mut session = session(start);
    session.begin_run();
    for _ in 0..10 {
        let record = session.step().unwrap().record;
        assert!(record.rejected && record.loaded.is_empty());
    }
    assert_eq!(session.stats().calls, 0);
    assert!(session.unsupported().is_empty());
}

/// Whether a session finds the argument with `argument + 0x11223344 == 0x5566778899aabbcc`. Neither
/// number is the answer, so it takes a second run with a shifted argument to see it.
fn solves_a_sum(compared_values: bool) -> bool {
    let settings = Settings { depth: 5, compared_values, ..Settings::foundry(0, 1) };
    let mut start = start(settings, 1);
    // PUSH1 4, CALLDATALOAD, PUSH4 .., ADD, PUSH8 .., EQ, PUSH1 26, JUMPI, STOP, 3 x STOP,
    // JUMPDEST, PUSH1 1, PUSH0, SSTORE, STOP
    let code = hex::decode("60043563112233440167" .to_owned() + "5566778899aabbcc" + "14601a57000000005b60015f5500").unwrap();
    assert_eq!(code[26], 0x5b);
    start.state.accounts[0].code = code.into();
    start.build.targets[0].only = vec![keccak256("set(uint256,address)")[..4].try_into().unwrap()];
    let mut session = session(start);
    for _ in 0..200 {
        session.begin_run();
        while let Some(step) = session.step() {
            let mut slots = step.record.loaded.iter().flat_map(|account| &account.slots);
            if slots.any(|slot| slot.after == U256::ONE) {
                return true;
            }
        }
        session.end_run(true);
    }
    false
}

#[test]
fn a_session_solves_a_comparison_with_compared_values() {
    assert!(solves_a_sum(true));
    assert!(!solves_a_sum(false));
}

#[test]
fn runs_from_saved_states_are_the_same_with_and_without_the_states() {
    let campaign = |keep_states| {
        let mut session = session(planted());
        session.keep_states(keep_states);
        let (mut made, mut resumed) = (Vec::new(), 0);
        for _ in 0..200 {
            resumed += usize::from(session.begin_run().saved_state.is_some());
            while let Some(step) = session.step() {
                made.push((step.call, step.record.reverted, step.record.loaded.len()));
            }
            session.end_run(true);
        }
        (made, resumed, session.stats().saved_states)
    };
    let (made, resumed, saved) = campaign(true);
    assert!(resumed > 20 && saved > 1, "{resumed} {saved}");
    assert!((made, resumed, saved) == campaign(false));
}

/// Reverts for an odd argument. Otherwise writes the time into slot 0 and the block into slot 1.
fn clock(max_time_delay: Option<u32>, max_block_delay: Option<u32>) -> Start {
    // PUSH1 4, CALLDATALOAD, PUSH1 1, AND, PUSH1 17, JUMPI, TIMESTAMP, PUSH0, SSTORE, NUMBER,
    // PUSH1 1, SSTORE, STOP, JUMPDEST, PUSH0, PUSH0, REVERT
    let code = hex::decode("600435600116601157425f5543600155005b5f5ffd").unwrap();
    let settings =
        Settings { depth: 10, max_time_delay, max_block_delay, ..Settings::foundry(0, 1) };
    let mut start = start(settings, 1);
    start.state.accounts[0].code = code.into();
    start
}

/// Runs a campaign and gives the latest time and block that a call saw. Each call has to see the
/// sum of all waits of its run, also those before calls that reverted.
fn latest(start: Start, keep_states: bool) -> (U256, U256) {
    let mut session = session(start);
    session.keep_states(keep_states);
    let (mut latest, mut resumed, mut reverted) = ((U256::ZERO, U256::ZERO), 0, 0);
    for _ in 0..200 {
        let prefix = session.begin_run().prefix;
        resumed += usize::from(!prefix.is_empty());
        let waited = |calls: &[Call]| {
            calls.iter().fold((U256::ZERO, U256::ZERO), |(time, block), call| {
                let (seconds, blocks) = (call.wait_seconds, call.wait_blocks);
                (time + seconds.unwrap_or_default(), block + blocks.unwrap_or_default())
            })
        };
        let mut calls = prefix;
        while let Some(step) = session.step() {
            calls.push(step.call);
            if step.record.reverted {
                reverted += 1;
                continue;
            }
            let clock = &step.record.loaded.iter().find(|a| a.address == TARGET).unwrap().slots;
            let slot = |key: U256| clock.iter().find(|slot| slot.key == key).unwrap().after;
            let seen = (slot(U256::ZERO), slot(U256::ONE));
            assert_eq!(seen, waited(&calls));
            latest = latest.max(seen);
        }
        session.end_run(true);
    }
    assert!(reverted > 100, "{reverted}");
    if !latest.0.is_zero() {
        assert!(resumed > 10, "{resumed}");
    }
    latest
}

#[test]
fn a_late_time_is_reached_only_with_waits() {
    let month = U256::from(30 * 24 * 3600);
    assert_eq!(latest(clock(None, None), true), (U256::ZERO, U256::ZERO));
    let with_waits = || clock(Some(7 * 24 * 3600), Some(1000));
    let (time, block) = latest(with_waits(), true);
    assert!(time > month && block > U256::from(5000), "{time} {block}");
    // The calls that lead to a saved state wait as well when they run again.
    assert_eq!(latest(with_waits(), false), (time, block));
}

/// For an odd argument the contract calls `warp(1000000)` and reverts. Otherwise it writes the time
/// into slot 0.
#[test]
fn the_time_that_a_reverted_call_set_stays_as_in_foundry() {
    // PUSH1 4, CALLDATALOAD, PUSH1 1, AND, PUSH1 13, JUMPI, TIMESTAMP, PUSH0, SSTORE, STOP,
    // JUMPDEST, the call of `warp`, PUSH0, PUSH0, REVERT
    let warp = "63e5d6bf025f52620f42406020525f5f6024601c5f73\
                7109709ecfa91a80626ff3989d68f67f5b1dd12d5af1";
    let code = hex::decode(format!("600435600116600d57425f55005b{warp}5f5ffd")).unwrap();
    let mut start = start(Settings { depth: 10, ..Settings::foundry(0, 1) }, 1);
    start.state.accounts[0].code = code.into();
    let mut session = session(start);
    session.begin_run();
    let (mut set, mut seen) = (false, 0);
    while let Some(step) = session.step() {
        if step.record.reverted {
            set = true;
            continue;
        }
        let clock = step.record.loaded.iter().find(|a| a.address == TARGET).unwrap();
        assert_eq!(clock.slots[0].after == U256::from(1_000_000), set);
        seen += usize::from(set);
    }
    assert!(seen > 0);
}

/// `argument + time == 0x5566778899aabbcc` is solved only if the runs that are not kept see the
/// time of the call they belong to.
#[test]
fn runs_that_are_not_kept_see_the_time_of_their_call() {
    let solves = |compared_values| {
        let settings = Settings {
            depth: 5,
            compared_values,
            max_time_delay: Some(1_000_000),
            ..Settings::foundry(0, 1)
        };
        let mut start = start(settings, 1);
        // PUSH1 4, CALLDATALOAD, TIMESTAMP, ADD, PUSH8 .., EQ, PUSH1 19, JUMPI, STOP, JUMPDEST,
        // PUSH1 1, PUSH0, SSTORE, STOP
        let code = hex::decode("6004354201675566778899aabbcc14601357005b60015f5500").unwrap();
        start.state.accounts[0].code = code.into();
        start.build.targets[0].only = vec![keccak256("set(uint256,address)")[..4].try_into().unwrap()];
        let mut session = session(start);
        (0..300).any(|_| {
            session.begin_run();
            let mut solved = false;
            while let Some(step) = session.step() {
                let mut slots = step.record.loaded.iter().flat_map(|account| &account.slots);
                solved |= slots.any(|slot| slot.after == U256::ONE);
            }
            session.end_run(true);
            solved
        })
    };
    assert!(solves(true));
    assert!(!solves(false));
}

// The functions of evm2/src/cores.rs, as Haskell declares them.
#[allow(improper_ctypes, reason = "both sides are Rust here, and pointers stay pointers")]
unsafe extern "C" {
    fn evm2_machine_new(base: *const Base) -> *mut Machine;
    fn evm2_machine_reset(machine: *mut Machine, input: *const u64, len: usize);
    fn evm2_free(out: *mut u64, len: usize);
    fn evm2_core_new(base: *const Base, input: *const u64, len: usize, out_len: *mut usize) -> *mut u64;
    fn evm2_core_begin(core: u64, out_len: *mut usize) -> *mut u64;
    fn evm2_core_next(core: u64, out_len: *mut usize) -> *mut u64;
    fn evm2_core_call(core: u64, machine: *mut Machine, input: *const u64, len: usize, out_len: *mut usize) -> *mut u64;
    fn evm2_core_end(core: u64, completed: u64, out_len: *mut usize) -> *mut u64;
    fn evm2_core_stats(core: u64, out_len: *mut usize) -> *mut u64;
    fn evm2_core_free(core: u64);
}

fn answer(function: impl FnOnce(*mut usize) -> *mut u64) -> Vec<u64> {
    let mut len = 0;
    let out = function(&mut len);
    let words = unsafe { std::slice::from_raw_parts(out, len) }.to_vec();
    unsafe { evm2_free(out, len) };
    assert!([0, 1].contains(&words[0]), "{words:?}");
    words
}

fn number(out: &mut Vec<u64>, number: U256) {
    out.extend(number.as_limbs());
}

fn bytes(out: &mut Vec<u64>, bytes: &[u8]) {
    out.push(bytes.len() as u64);
    out.extend(bytes.chunks(8).map(|chunk| {
        let mut word = [0; 8];
        word[..chunk.len()].copy_from_slice(chunk);
        u64::from_le_bytes(word)
    }));
}

/// Echidna drives the core through lists of words. The calls have to be those of a session with the
/// same settings.
#[test]
fn the_c_interface_makes_the_same_calls() {
    const DEPTH: u32 = 50;
    const SENDERS: [Address; 3] = [Address::repeat_byte(1), Address::repeat_byte(2), Address::repeat_byte(3)];
    let mut start = planted();
    let settings = &mut start.settings;
    (settings.depth, settings.random_depth, settings.saved_states) = (DEPTH, false, false);
    (settings.max_time_delay, settings.max_block_delay) = (Some(1000), Some(100));
    start.build.senders = SENDERS.to_vec();
    let target = start.build.targets[0].clone();
    let code = start.state.accounts[0].code.clone();
    let seed = start.seed;
    let mut session = session(start);

    let info = evm2::evm::AccountInfo::default().with_nonce(1);
    let info = info.with_code(evm2::bytecode::Bytecode::new_legacy(code));
    let mut base = Base { chain_id: 1, ..Default::default() };
    let account = echidna_evm2::Account { info: Some(info), complete: true, ..Default::default() };
    base.accounts.insert(target.address, account);
    let base = Arc::into_raw(Arc::new(base));
    let machine = unsafe { evm2_machine_new(base) };

    let mut input = vec![0, 1];
    number(&mut input, seed);
    // the longest waits, then no limits, no states, no inner calls, no rejected calls, nothing to raise
    input.extend([DEPTH as u64, 1, 1000, 1, 100, 0, 0, 0, 0, 0, 0, 0, 0, 0]);
    input.push(SENDERS.len() as u64);
    SENDERS.iter().for_each(|sender| number(&mut input, sender.into_word().into()));
    input.push(1);
    number(&mut input, target.address.into_word().into());
    bytes(&mut input, target.name.as_bytes());
    let abi: alloy_json_abi::JsonAbi = serde_json::from_str(&target.abi_json).unwrap();
    let changing = abi.functions().filter(|function| function.state_mutability == alloy_json_abi::StateMutability::NonPayable);
    let texts: Vec<String> = changing
        .map(|function| {
            let outputs: Vec<_> = function.outputs.iter().map(|output| output.selector_type()).collect();
            let returns = if outputs.is_empty() { String::new() } else { format!(" returns ({})", outputs.join(",")) };
            format!("function {}{returns}", function.signature())
        })
        .collect();
    input.push(texts.len() as u64);
    texts.iter().for_each(|text| bytes(&mut input, text.as_bytes()));
    input.extend([0; 3]);
    let core = answer(|len| unsafe { evm2_core_new(base, input.as_ptr(), input.len(), len) })[1];

    for _ in 0..300 {
        session.begin_run();
        unsafe { evm2_machine_reset(machine, std::ptr::null(), 0) };
        answer(|len| unsafe { evm2_core_begin(core, len) });
        let (mut time, mut block) = (U256::ZERO, U256::ZERO);
        // As Echidna does it, without asking for a call after the last one.
        for _ in 0..DEPTH {
            let next = answer(|len| unsafe { evm2_core_next(core, len) });
            let word = |at: usize| U256::from_limbs(next[1 + 4 * at..5 + 4 * at].try_into().unwrap());
            (time, block) = (time + word(3), block + word(4));
            let mut input = Vec::new();
            for value in [block, time, U256::ZERO, U256::ZERO, U256::ZERO, U256::MAX, word(0), word(1), word(2)] {
                number(&mut input, value);
            }
            input.push(1 << 30);
            number(&mut input, word(5));
            let (is_encoding, next) = next.split_last().unwrap();
            assert!(*is_encoding <= 1);
            input.extend(&next[25..]);
            input.push(0);
            answer(|len| unsafe { evm2_core_call(core, machine, input.as_ptr(), input.len(), len) });

            let call = session.step().unwrap().call;
            let mut wanted = vec![0];
            let (sender, target) = (call.sender.into_word().into(), call.target.into_word().into());
            let waits = [call.wait_seconds, call.wait_blocks].map(Option::unwrap_or_default);
            for value in [sender, target, U256::ZERO, waits[0], waits[1], U256::ZERO] {
                number(&mut wanted, value);
            }
            bytes(&mut wanted, &call.calldata);
            assert_eq!(next, wanted);
        }
        assert!(session.step().is_none());
        let kept = session.end_run(true).len() as u64;
        assert_eq!(answer(|len| unsafe { evm2_core_end(core, 1, len) }), [0, kept]);
    }
    let stats = session.stats();
    let sizes = [stats.corpus, stats.favored, stats.edges, stats.values, stats.addresses, stats.saved_states];
    let alone = [0; 7];
    let wanted = [&[0, stats.runs, stats.calls][..], &sizes.map(|size| size as u64), &alone].concat();
    assert_eq!(answer(|len| unsafe { evm2_core_stats(core, len) }), wanted);
    assert!(stats.corpus > 0);
    unsafe {
        evm2_core_free(core);
        drop(Box::from_raw(machine));
        drop(Arc::from_raw(base));
    }
}

/// Forge's own campaign on examples/recorded/src/Shop.sol, 60 runs of 100 calls with seed 1: with the
/// same start the core makes the same calls, each with the same waits, sender, arguments and ether.
/// All but the first run begin at saved states. Some calls move the time and revert.
///
/// The file has a hash of each run. How it was made is in examples/recorded/fixture.py.
#[test]
fn the_calls_are_those_of_forge() {
    let json = |text: &str| serde_json::from_str::<serde_json::Value>(text).unwrap();
    let settings = Settings {
        depth: 100,
        max_time_delay: Some(604_800),
        max_block_delay: Some(60_480),
        ..Settings::foundry(0, 1)
    };
    let start = Start {
        state: files::state(&json(include_str!("../examples/recorded/state.json"))),
        build: files::build(&json(include_str!("../examples/recorded/build.json"))),
        settings,
        seed: U256::ONE,
    };
    let block = echidna_evm2::Block { number: U256::ONE, timestamp: U256::ONE, gas_limit: U256::MAX, ..Default::default() };
    let mut session = Session::new(start, 31337, block, 1 << 30).unwrap();
    let mut from_saved = 0;
    for (number, forge) in include_str!("../examples/recorded/runs.txt").lines().enumerate() {
        from_saved += session.begin_run().saved_state.is_some() as u32;
        let mut calls = String::new();
        while let Some(Step { call, .. }) = session.step() {
            let [seconds, blocks, value] = [call.wait_seconds, call.wait_blocks, call.value].map(Option::unwrap_or_default);
            calls += &format!("{seconds} {blocks} {:?} {} {value}\n", call.sender, call.calldata);
        }
        session.end_run(true);
        assert_eq!(calls.lines().count(), 100);
        assert_eq!(hex::encode(&Sha256::digest(calls)[..8]), forge, "run {number}, counted from 0");
    }
    assert!(from_saved > 50, "{from_saved}");
    assert!(session.unsupported().is_empty());
}
