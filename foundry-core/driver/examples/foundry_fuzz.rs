//! Fuzzes the contracts of a stored state with the Foundry core on evm2, on one thread.
//!
//! foundry_fuzz STATE.json INFO.txt BUILD.json --seed S --calls N [--check SELECTOR]... [OPTIONS]
//!
//! STATE.json: address -> { code, nonce, balance, storage }.
//! INFO.txt: address of the contract with the checks, block number, time, chain id.
//! BUILD.json: { "targets": [{ "address", "name", "abi", "only": [], "never": [] }], "senders": [],
//!   "excluded_senders": [], "libraries": [], "words": { "uint256": [] }, "strings": [], "bytes": [],
//!   "enums": { "Contract.Kind": 3 } };
//!   only "targets" is needed.
//! --check: a function without arguments. It fails when it reverts or returns false. The fuzzer
//!   stops when every check has failed.
//! --corpus-in, --corpus-out DIR: sequences in Foundry's JSON.
//! --depth N, --worker N, --workers N: as Foundry's settings.
//! --max-seconds N, --max-blocks N: the longest wait before a call, Foundry's max_time_delay and
//!   max_block_delay. Without them time stands still, as in Foundry.
//! --saved-states no: every run starts from the state after setUp.
//! --keep-states no: runs the calls that lead to a saved state again instead of keeping the state.
//! --max-addresses, --max-values, --max-literals N: how much the dictionary may hold. Without them
//!   Foundry's limits: 300 MB of addresses, 300 MB of values, 200 MB of literals.
use alloy_primitives::{Address, B256, Bytes, U256, hex};
use echidna_evm2::Block;
use foundry_core::*;
use foundry_driver::Session;
use serde_json::Value;
use std::{collections::BTreeMap, fs, path::Path, time::Instant};

/// Foundry's `gas_limit`. crates/config/src/lib.rs:2559
const GAS: u64 = 1 << 30;

fn number(v: &Value) -> U256 {
    v.as_str().map_or_else(|| U256::from(v.as_u64().unwrap_or(0)), |s| s.parse().unwrap())
}

fn list<V>(v: &Value, one: impl Fn(&Value) -> V) -> Vec<V> {
    v.as_array().into_iter().flatten().map(one).collect()
}

fn text(v: &Value) -> &str {
    v.as_str().expect("a string")
}

fn address(v: &Value) -> Address {
    text(v).parse().unwrap()
}

fn selector(s: &str) -> [u8; 4] {
    hex::decode(s).unwrap().try_into().expect("a selector has 4 bytes")
}

fn state(v: &Value) -> State {
    let accounts = v.get("accounts").unwrap_or(v).as_object().unwrap();
    let mut accounts: Vec<_> = accounts
        .iter()
        .map(|(address, a)| {
            let slots = a["storage"].as_object().into_iter().flatten();
            let mut storage: Vec<(U256, U256)> =
                slots.map(|(key, value)| (key.parse().unwrap(), number(value))).collect();
            storage.sort();
            Account {
                address: address.parse().unwrap(),
                nonce: number(&a["nonce"]).to(),
                balance: number(&a["balance"]),
                code: hex::decode(a["code"].as_str().unwrap_or("0x")).unwrap().into(),
                storage,
            }
        })
        .collect();
    accounts.sort_by_key(|account| account.address);
    State { accounts }
}

fn build(v: &Value) -> Build {
    let mut targets = list(&v["targets"], |t| Target {
        address: address(&t["address"]),
        name: text(&t["name"]).into(),
        abi_json: t["abi"].to_string(),
        only: list(&t["only"], |s| selector(text(s))),
        never: list(&t["never"], |s| selector(text(s))),
        storage_layout_json: None,
    });
    targets.sort_by_key(|target| target.address);
    let word = |v: &Value| B256::from(number(v));
    let words = v["words"].as_object().into_iter().flatten();
    Build {
        targets,
        senders: list(&v["senders"], address),
        excluded_senders: list(&v["excluded_senders"], address),
        libraries: list(&v["libraries"], address),
        literals: Literals {
            words: words.map(|(kind, words)| (kind.clone(), list(words, word))).collect(),
            strings: list(&v["strings"], |s| text(s).into()),
            bytes: list(&v["bytes"], |s| hex::decode(text(s)).unwrap().into()),
        },
        fixtures: vec![],
        enums: v["enums"].as_object().into_iter().flatten().map(|(name, values)| (name.clone(), values.as_u64().unwrap() as usize)).collect(),
    }
}

fn main() {
    let (mut files, mut options, mut checks) = (vec![], BTreeMap::new(), vec![]);
    let mut args = std::env::args().skip(1);
    while let Some(arg) = args.next() {
        match arg.strip_prefix("--") {
            None => files.push(arg),
            Some("check") => checks.push(selector(&args.next().expect("a selector"))),
            Some(name) => drop(options.insert(name.to_string(), args.next().expect("a value"))),
        }
    }
    let mut option = |name: &str| options.remove(name);
    let [state_file, info_file, build_file] = &files[..] else { panic!("three files first") };
    let json = |file: &str| serde_json::from_slice::<Value>(&fs::read(file).unwrap()).unwrap();

    let info = fs::read_to_string(info_file).unwrap();
    let info: Vec<&str> = info.split_whitespace().collect();
    let checked: Address = info[0].parse().unwrap();
    let block = Block {
        number: info[1].parse().unwrap(),
        timestamp: info[2].parse().unwrap(),
        gas_limit: U256::MAX,
        ..Default::default()
    };

    let mut small = |name, usual: u32| option(name).map_or(usual, |n| n.parse().unwrap());
    let mut settings = Settings::foundry(small("worker", 0), small("workers", 1));
    settings.depth = small("depth", settings.depth);
    let mut wait = |name| option(name).map(|n| n.parse().unwrap());
    settings.max_time_delay = wait("max-seconds");
    settings.max_block_delay = wait("max-blocks");
    settings.saved_states = option("saved-states").is_none_or(|word| word != "no");
    let mut limit = |name, usual: usize| option(name).map_or(usual, |n| n.parse().unwrap());
    settings.max_addresses = limit("max-addresses", settings.max_addresses);
    settings.max_values = limit("max-values", settings.max_values);
    settings.max_literals = limit("max-literals", settings.max_literals);
    let limits = (settings.max_values, settings.max_addresses);
    let most = limit("calls", 100_000) as u64;
    let seed: U256 = option("seed").expect("--seed").parse().unwrap();
    let (corpus_in, corpus_out) = (option("corpus-in"), option("corpus-out"));
    let keep_states = option("keep-states").is_none_or(|word| word != "no");
    assert!(options.is_empty(), "unknown options {options:?}");

    let start = Start { state: state(&json(state_file)), build: build(&json(build_file)), settings, seed };
    let mut session = Session::new(start, info[3].parse().unwrap(), block, GAS).unwrap();
    session.keep_states(keep_states);
    if let Some(folder) = corpus_in {
        import(&mut session, folder.as_ref());
    }
    if let Some(folder) = &corpus_out {
        fs::create_dir_all(folder).unwrap();
    }

    let (mut calls, mut reverted, mut kept, begun) = (0, 0, 0, Instant::now());
    while calls < most {
        let mut sequence = session.begin_run().prefix;
        let mut failed = Vec::new();
        while calls < most
            && failed.is_empty()
            && let Some(step) = session.step()
        {
            if step.record.rejected {
                continue;
            }
            calls += 1;
            reverted += u64::from(step.record.reverted);
            sequence.push(step.call);
            failed = checks.iter().copied().filter(|check| !session.holds(checked, Bytes::copy_from_slice(check))).collect();
        }
        if session.gave_up() {
            println!("stopped: vm.assume rejects too many calls");
            break;
        }
        for check in &failed {
            println!("failed {} after {calls} calls {}", hex::encode_prefixed(check), to_foundry_json(&sequence));
        }
        for entry in session.end_run(true) {
            if let Some(folder) = &corpus_out {
                fs::write(Path::new(folder).join(format!("{kept:06}.json")), to_foundry_json(&entry)).unwrap();
            }
            kept += 1;
        }
        checks.retain(|check| !failed.contains(check));
        if !failed.is_empty() && checks.is_empty() {
            break;
        }
    }

    let seconds = begun.elapsed().as_secs_f64();
    println!("calls {calls} reverted {reverted} seconds {seconds:.2} calls/s {:.0}", calls as f64 / seconds);
    let stats = session.stats();
    println!("{stats:?}");
    // The sizes by which Foundry sets the limits: crates/config/src/fuzz.rs:177-178.
    let megabytes = |count: usize, bytes: usize| (count * bytes) as f64 / (1 << 20) as f64;
    println!(
        "dictionary: values {:.1} of {:.0} MB, addresses {:.1} of {:.0} MB",
        megabytes(stats.values, 32),
        megabytes(limits.0, 32),
        megabytes(stats.addresses, 20),
        megabytes(limits.1, 20),
    );
    println!("not failed {:?}", checks.iter().map(hex::encode_prefixed).collect::<Vec<_>>());
    println!("not supported {:?}", session.unsupported());
}

fn import(session: &mut Session, folder: &Path) {
    let mut files: Vec<_> = fs::read_dir(folder).unwrap().map(|entry| entry.unwrap().path()).collect();
    files.sort();
    for file in files.iter().filter(|file| file.extension().is_some_and(|end| end == "json")) {
        match from_foundry_json(&fs::read_to_string(file).unwrap()) {
            Ok(sequence) => session.import(sequence),
            Err(why) => eprintln!("{}: {why}", file.display()),
        }
    }
}
