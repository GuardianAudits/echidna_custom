//! The start of a campaign from JSON.
use alloy_primitives::{Address, B256, U256, hex};
use foundry_core::*;
use serde_json::Value;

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

pub fn selector(s: &str) -> [u8; 4] {
    hex::decode(s).unwrap().try_into().expect("a selector has 4 bytes")
}

/// `{ address: { "code", "nonce", "balance", "storage": { slot: value } } }`
pub fn state(v: &Value) -> State {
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

/// `{ "targets": [{ "address", "name", "abi", "only": [], "never": [] }], "senders": [],
/// "excluded_senders": [], "libraries": [], "words": { "uint256": [] }, "strings": [], "bytes": [],
/// "enums": { "Contract.Kind": 3 } }`; only "targets" is needed.
pub fn build(v: &Value) -> Build {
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
