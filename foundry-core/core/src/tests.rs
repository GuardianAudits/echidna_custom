//! Checks of the implementer on small contracts, first without a machine.

use crate::*;
use alloy_primitives::{Address, B256, Bytes, U256, hex, keccak256};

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

fn nothing_happened() -> CallRecord {
    CallRecord {
        reverted: false,
        rejected: false,
        output: Bytes::new(),
        logs: vec![],
        loaded: vec![],
        edges: vec![],
        compared: vec![],
        inner_calls: vec![],
        optimization_value: None,
        sent_value: None,
    }
}

/// A host that never runs a call a second time.
struct NoRerun;
impl Rerun for NoRerun {
    fn run_not_kept(&mut self, _: &Call) -> Option<Vec<Compared>> {
        None
    }
}

/// Tells what `call` did, and that its sender could pay for it.
fn tell(core: &mut Core, call: &Call, record: CallRecord) -> Told {
    core.tell(&CallRecord { sent_value: call.value, ..record }, &mut NoRerun)
}

/// The first `count` calls, when every call does what `does` says.
fn calls(core: &mut Core, count: usize, mut does: impl FnMut(&Call) -> CallRecord) -> Vec<Call> {
    let mut made = Vec::new();
    while made.len() < count {
        core.begin_run();
        while let Some(call) = core.next_call() {
            tell(core, &call, does(&call));
            made.push(call);
        }
        core.end_run(true);
    }
    made.truncate(count);
    made
}

fn fresh_calls(seed: u64, worker: u32) -> Vec<Call> {
    let settings = Settings { corpus: false, ..Settings::foundry(worker, 4) };
    calls(&mut Core::new(start(settings, seed)).unwrap(), 10_000, |_| nothing_happened())
}

#[test]
fn a_seed_gives_the_same_calls_every_time() {
    let first = fresh_calls(1, 0);
    assert!(first == fresh_calls(1, 0));
    assert!(first != fresh_calls(2, 0));
    assert!(first != fresh_calls(1, 1));
}

#[test]
fn fresh_calls_use_the_dictionary_and_fit_the_abi() {
    let calls = fresh_calls(1, 0);
    let set = &keccak256("set(uint256,address)")[..4];
    let pay = &keccak256("pay(uint8)")[..4];
    assert!(calls.iter().all(|call| [set, pay].contains(&&call.calldata[..4])));
    assert!(calls.iter().all(|call| call.value.is_none() || call.calldata[..4] == *pay));
    assert!(calls.iter().any(|call| call.value.is_some()));
    // A constant of the code and a stored value, both put there by setUp.
    for known in [0xbeef_u64, 4242] {
        let word = B256::from(U256::from(known));
        assert!(calls.iter().any(|call| call.calldata.get(4..36) == Some(&word[..])), "{known}");
    }
}

#[test]
fn a_corpus_file_has_foundrys_form() {
    let call = Call {
        sender: CODELESS,
        target: TARGET,
        calldata: Bytes::from_static(&[1, 2, 3, 4]),
        value: Some(U256::ZERO),
        wait_seconds: Some(U256::from(16)),
        wait_blocks: None,
        gas_price: Some(3),
    };
    let text = to_foundry_json(std::slice::from_ref(&call));
    assert_eq!(
        text,
        r#"[{"warp":"0x10","sender":"0x00000000000000000000000000000000000000e0","target":"0x00000000000000000000000000000000000000c0","calldata":"0x01020304","value":"0x0","gas_price":3}]"#
    );
    assert_eq!(from_foundry_json(&text).unwrap(), [call]);
    assert!(from_foundry_json("[{}]").is_err());
}

/// What a call did that loaded the target and wrote `after` into slot 1.
fn wrote(after: u64) -> CallRecord {
    let target = Loaded {
        address: TARGET,
        exists: true,
        code_hash: keccak256([0x61, 0xbe, 0xef, 0x00]),
        new_code: None,
        created: false,
        slots: vec![Slot { key: U256::ONE, before: U256::ZERO, after: U256::from(after) }],
    };
    CallRecord { loaded: vec![target], ..nothing_happened() }
}

/// Every call of the first run writes the word. How often `set` gets it in that run, and in the 39 runs after it in which calls do nothing.
fn uses(word_written: u64, reverted: bool) -> (usize, usize) {
    let settings = Settings { corpus: false, ..Settings::foundry(0, 1) };
    let mut core = Core::new(start(settings, 3)).unwrap();
    let word = B256::from(U256::from(word_written));
    let used = |calls: &[Call]| {
        calls.iter().filter(|call| call.calldata.get(4..36) == Some(&word[..])).count()
    };
    let run = used(&calls(&mut core, 500, |_| CallRecord { reverted, ..wrote(word_written) }));
    (run, used(&calls(&mut core, 500 * 39, |_| nothing_happened())))
}

#[test]
fn a_run_learns_from_successful_calls_and_forgets_at_its_end() {
    let (first, later) = uses(777, false);
    assert!(first > 0);
    assert_eq!(later, 0);
    assert_eq!(uses(777, true), (0, 0));
}

#[test]
fn a_run_learns_the_constants_of_a_contract_it_created() {
    // PUSH4 0xc0ffee01; STOP
    let code = Bytes::from_static(&[0x63, 0xc0, 0xff, 0xee, 0x01, 0x00]);
    let created = Loaded {
        address: Address::with_last_byte(0xAA),
        exists: true,
        code_hash: keccak256(&code),
        new_code: Some(code),
        created: true,
        slots: vec![],
    };
    let settings = Settings { corpus: false, ..Settings::foundry(0, 1) };
    let mut core = Core::new(start(settings, 3)).unwrap();
    let before = core.stats();
    core.begin_run();
    core.next_call().unwrap();
    core.tell(&CallRecord { loaded: vec![created], ..nothing_happened() }, &mut NoRerun);
    // The address and the constant, which Foundry also takes with one more and one less.
    let after = core.stats();
    assert_eq!(after.addresses, before.addresses + 1);
    assert!(after.values >= before.values + 2, "{} {}", before.values, after.values);
    core.end_run(true);
    assert_eq!((core.stats().values, core.stats().addresses), (before.values, before.addresses));
}

fn edge(pc: usize, count: u8) -> Edge {
    Edge { code_hash: B256::ZERO, depth: None, pc, jump_dest: U256::ZERO, count }
}

/// A made-up contract: `set` takes another path for each of 40 classes of its amount, `pay` always
/// the same one, and an amount that ends in 0 is refused.
fn contract(call: &Call) -> CallRecord {
    let amount = call.calldata[4..36].iter().fold(0_usize, |sum, byte| sum + *byte as usize);
    let edges = vec![edge(if call.calldata.len() > 36 { 1 + amount % 40 } else { 0 }, 1)];
    CallRecord { reverted: call.calldata[35] == 0, edges, ..nothing_happened() }
}

#[test]
fn a_seed_gives_the_same_calls_with_a_corpus() {
    let run = || {
        let mut core = Core::new(start(Settings { depth: 20, ..Settings::foundry(0, 1) }, 5)).unwrap();
        let made = calls(&mut core, 10_000, contract);
        (made, core.stats().corpus, core.stats().edges)
    };
    let (made, corpus, edges) = run();
    assert_eq!(edges, 41);
    assert!((1..41).contains(&corpus), "{corpus}");
    assert!((made, corpus, edges) == run());
}

#[test]
fn a_kept_run_ends_with_its_last_new_coverage_and_has_only_the_reverts_that_found_some() {
    let settings = Settings { depth: 6, ..Settings::foundry(0, 1) };
    let mut core = Core::new(start(settings, 5)).unwrap();
    // reverted, path: only calls 0, 1, 3 and 4 stay, 4 has the last new path.
    let does = [(false, 1), (true, 2), (true, 1), (false, 1), (false, 3), (false, 1)];
    let mut made = Vec::new();
    core.begin_run();
    for (reverted, pc) in does {
        let call = core.next_call().unwrap();
        let record = CallRecord { reverted, edges: vec![edge(pc, 1)], ..nothing_happened() };
        let told = tell(&mut core, &call, record);
        made.push(call);
        assert_eq!(told.new_coverage, [0, 1, 4].contains(&(made.len() - 1)));
    }
    assert!(core.next_call().is_none());
    let kept = core.end_run(true);
    assert_eq!(kept, [[0, 1, 3, 4].map(|index: usize| made[index].clone()).to_vec()]);
    assert_eq!(core.stats().corpus, 1);

    // The same again finds nothing, and a cancelled run is not kept.
    for completed in [true, false] {
        core.begin_run();
        core.next_call().unwrap();
        let edges = vec![edge(if completed { 1 } else { 9 }, 1)];
        core.tell(&CallRecord { edges, ..nothing_happened() }, &mut NoRerun);
        assert!(core.end_run(completed).is_empty());
    }
    assert_eq!(core.stats().corpus, 1);
}

#[test]
fn an_imported_sequence_is_replayed_as_it_is() {
    let settings = || Settings { depth: 5, ..Settings::foundry(0, 1) };
    let sequence = calls(&mut Core::new(start(settings(), 8)).unwrap(), 3, |_| nothing_happened());
    let mut core = Core::new(start(settings(), 5)).unwrap();
    let mut foreign = sequence.clone();
    foreign[1].target = CODELESS;
    core.import(foreign);
    core.import(sequence.clone());
    core.begin_run();
    for expected in &sequence {
        assert_eq!(core.next_call().as_ref(), Some(expected));
        tell(&mut core, expected, CallRecord { edges: vec![edge(1, 1)], ..nothing_happened() });
    }
    assert_eq!(core.end_run(true), [sequence[..1].to_vec()]);
}

#[test]
fn a_kept_call_has_the_amount_that_was_paid() {
    let mut core = Core::new(start(Settings { depth: 1, ..Settings::foundry(0, 1) }, 5)).unwrap();
    for pc in 1.. {
        core.begin_run();
        let call = core.next_call().unwrap();
        let edges = vec![edge(pc, 1)];
        let paid = call.value.map(|_| U256::from(3)).filter(|_| pc % 2 == 0);
        core.tell(&CallRecord { edges, sent_value: paid, ..nothing_happened() }, &mut NoRerun);
        assert_eq!(core.end_run(true), [vec![Call { value: paid, ..call }]]);
        if paid.is_some() {
            break;
        }
    }
}

/// A file of a hundred calls takes some hundred kilobytes, most of it for what the calls compared.
#[test]
fn an_entry_is_in_memory_once_for_all_workers() {
    let core = |worker| Core::new(start(Settings::foundry(worker, 3), 5)).unwrap();
    let mut cores = [core(0), core(1), core(2)];
    let file = calls(&mut core(0), 3, |_| nothing_happened());
    let compared = |call: &Call| {
        let op1 = U256::from_be_slice(&call.calldata[4..36]);
        let one = Compared { op1, op2: op1 + U256::ONE, pc: 1, address: TARGET, opcode: 0x14 };
        CallRecord { compared: vec![one], ..nothing_happened() }
    };
    for call in &file {
        cores[1].replay_call(call, &compared(call), &mut NoRerun);
    }
    let found = cores[1].end_replay(&file);
    assert!(found.hints.iter().any(|hints| !hints.operands.is_empty()));
    assert!(cores.iter_mut().all(|core| core.add(&found, Some(0))));
    assert_eq!(std::sync::Arc::strong_count(&found.calls), 4);
    assert_eq!(std::sync::Arc::strong_count(&found.hints), 1, "the first worker stores them in its own way");
    assert_eq!(found.calls(), file);
}
