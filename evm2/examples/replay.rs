//! replay STATE.json INFO.txt SEQUENCES-DIR EXPECTED.txt: kept sequences on evm2, one thread.
//! With COUNTS in the environment it also counts how often each instruction runs.
//! Built with `--features referee`, and CHECK in the environment, it compares these counts after
//! every call with a collector that is called at every instruction, prints the first differences,
//! and ends with exit code 1 if there is one.
use alloy_primitives::{Address, Bytes, U256, hex, map::HashSet};
use echidna_evm2::*;
use evm2::{bytecode::Bytecode, evm::AccountInfo};
use serde_json::Value;
use std::{collections::BTreeMap, fs, sync::Arc, time::Instant};

fn num(v: &Value) -> U256 {
    v.as_str().map_or(U256::ZERO, |s| s.parse().unwrap())
}

fn files(dir: &std::path::Path, out: &mut Vec<std::path::PathBuf>) {
    for entry in fs::read_dir(dir).unwrap() {
        let path = entry.unwrap().path();
        if path.is_dir() { files(&path, out) } else { out.push(path) }
    }
}

fn main() {
    let args: Vec<String> = std::env::args().collect();
    let rounds: usize = args.get(5).map_or(1, |n| n.parse().unwrap());
    let state: Value = serde_json::from_slice(&fs::read(&args[1]).unwrap()).unwrap();
    let state = state.get("accounts").unwrap_or(&state);
    let mut base = Base::default();
    for (address, a) in state.as_object().unwrap() {
        let code = Bytecode::new_legacy(hex::decode(a["code"].as_str().unwrap_or("0x")).unwrap().into());
        let nonce = num(&a["nonce"]).to::<u64>();
        let info = AccountInfo::default().with_balance(num(&a["balance"])).with_nonce(nonce).with_code(code);
        let storage = a["storage"].as_object().into_iter().flatten().map(|(k, v)| (k.parse().unwrap(), num(v))).collect();
        base.accounts.insert(address.parse().unwrap(), Account { info: Some(info), storage, complete: true });
    }
    let info = fs::read_to_string(&args[2]).unwrap();
    let info: Vec<&str> = info.split_whitespace().collect();
    let (number, time): (U256, U256) = (info[1].parse().unwrap(), info[2].parse().unwrap());
    base.chain_id = info[3].parse().unwrap();
    // to list the accounts that the state file does not have
    base.live = true;
    let (mut machine, base) = { let base = Arc::new(base); (Machine::new(base.clone()), base) };
    let mut learned = Learned::default();
    let mut blocks = 0;
    let counting = std::env::var("COUNTS").is_ok();
    if counting {
        machine.count();
    }
    #[cfg(feature = "referee")]
    let mut referee = std::env::var("CHECK").is_ok().then(|| {
        machine.count();
        referee::Referee::new(base.clone())
    });
    // words, calls that ran twice
    let mut counts = (0, 0);

    let mut paths = Vec::new();
    files(args[3].as_ref(), &mut paths);
    paths.sort();
    let sequences: Vec<Vec<Value>> = paths.iter().filter_map(|p| serde_json::from_slice(&fs::read(p).ok()?).ok()).collect();
    let (mut calls, mut failed, mut situations) = (0, BTreeMap::new(), HashSet::<String>::default());
    let mut lost = BTreeMap::<String, usize>::new();
    let (mut gas, start) = (0u64, Instant::now());
    for _ in 0..rounds {
        for sequence in &sequences {
            machine.reset(Patch::default());
            #[cfg(feature = "referee")]
            if let Some(referee) = &mut referee {
                referee.reset(Patch::default());
            }
            let mut block = Block { number, timestamp: time, gas_limit: U256::MAX, ..Default::default() };
            for c in sequence {
                block.number += num(&c["roll"]);
                block.timestamp += num(&c["warp"]);
                let input: Bytes = c["calldata"].as_str().unwrap().parse().unwrap();
                let selector = hex::encode(&input[..4]);
                calls += 1;
                let limit = 1 << 62;
                let tx = Tx {
                    sender: c["sender"].as_str().unwrap().parse::<Address>().unwrap(),
                    target: c["target"].as_str().unwrap().parse().unwrap(),
                    input, value: num(&c["value"]), gas: limit, gas_price: U256::ZERO,
                };
                let mut result = machine.call(block, tx.clone(), false);
                while let Err(Unsupported::Account(address)) = result {
                    learned.accounts.insert(address, Account { complete: true, ..Default::default() });
                    base.learned.write().unwrap().accounts = learned.accounts.clone();
                    result = machine.call(block, tx.clone(), false);
                }
                blocks += machine.new_blocks();
                #[cfg(feature = "referee")]
                if let (Some(referee), Ok(done)) = (&mut referee, &result) {
                    referee.check(&mut machine, done, block, tx);
                }
                if counting && calls % 4096 == 0 {
                    let taken = machine.take_counts();
                    counts = (counts.0 + taken.len(), counts.1 + taken[0]);
                }
                match result {
                    Err(why) => *lost.entry(why.to_string()).or_default() += 1,
                    Ok(done) => {
                        if done.stop.is_success() { (block.number, block.timestamp) = (done.number, done.timestamp) }
                        gas += limit - done.gas_left;
                        if !done.stop.is_success() {
                            *failed.entry(format!("{selector} {:?} {}", done.stop, hex::encode(&done.output[..done.output.len().min(68)]))).or_insert(0) += 1;
                        }
                        for log in done.logs {
                            let text = String::from_utf8_lossy(log.data.data.get(64..).unwrap_or(&[])).trim_end_matches('\0').to_string();
                            if text.starts_with("STATE|") || text.starts_with("REJECT|") {
                                situations.insert(text);
                            }
                        }
                    }
                }
            }
        }
    }
    let s = start.elapsed().as_secs_f64();
    println!("sequences {} calls {calls} seconds {s:.2} ms/call {:.3} Mgas/s {:.0}", sequences.len() * rounds, s * 1e3 / calls as f64, gas as f64 / 1e6 / s);
    println!("failed calls {} kinds {}", failed.values().sum::<usize>(), failed.len());
    for (k, n) in failed.iter().take(12) { println!("  {n} x {}", &k[..k.len().min(200)]) }
    println!("not supported {}", lost.values().sum::<usize>());
    for (k, n) in lost.iter().take(12) { println!("  {n} x {k}") }
    let expected: HashSet<String> = fs::read_to_string(&args[4]).unwrap().lines().filter(|l| l.starts_with("STATE|") || l.starts_with("REJECT|")).map(|l| l.trim_end().to_string()).collect();
    println!("situations {} expected {}", situations.len(), expected.len());
    println!("only here {:?}", situations.difference(&expected).take(8).collect::<Vec<_>>());
    println!("missing {:?}", expected.difference(&situations).take(8).collect::<Vec<_>>());
    println!("accounts not in the state {:?}", learned.accounts.keys().collect::<Vec<_>>());
    println!("blocks {}", blocks);
    if counting {
        let taken = machine.take_counts();
        println!("counts: {} words, {} calls ran twice", counts.0 + taken.len(), counts.1 + taken[0]);
    }
    #[cfg(feature = "referee")]
    if let Some(referee) = referee {
        println!("referee: {} calls, {} instructions, {} counts compared, {} differ", referee.calls, referee.instructions, referee.places, referee.differ);
        if referee.differ > 0 {
            std::process::exit(1);
        }
    }
}
