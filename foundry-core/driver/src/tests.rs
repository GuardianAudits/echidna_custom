//! Checks on small contracts that run in a machine.

use crate::Session;
use alloy_primitives::{Address, Bytes, U256, hex, keccak256};
use foundry_core::*;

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
