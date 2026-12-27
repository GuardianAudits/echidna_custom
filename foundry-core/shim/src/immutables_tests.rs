//! Codes that differ only in immutables count as one, whichever compiler wrote them. The contracts are
//! in testdata/Immutables.sol; beside it their creation codes, built with evm_version = "cancun",
//! optimizer = true, optimizer_runs = 200, by solc 0.8.28 and by Solar 0.3.0-dev (e7a91fc7).
use crate::{
    edge::{EdgeCovInspector, EdgeCoverage},
    evm::EthEvmNetwork,
    inspector::tests::inspect,
};
use alloy_primitives::{B256, U256, hex, keccak256};
use std::collections::BTreeSet;

const COMPILERS: [&str; 2] = ["solc", "solar"];

fn creation_code(compiler: &str, contract: &str) -> Vec<u8> {
    let line = include_str!("../testdata/creation-codes.txt")
        .lines()
        .find_map(|line| line.strip_prefix(&format!("{compiler} {contract} ")))
        .unwrap();
    hex::decode(line).unwrap()
}

/// Deploys the code with these arguments, then calls `get(uint256)`. Gives back the codes, by the hash
/// under which the collector counts their edges: that of the constructor and that of the contract.
fn codes(collector: &EdgeCovInspector, creation: &[u8], arguments: &[u64]) -> BTreeSet<B256> {
    let mut data = creation.to_vec();
    arguments.iter().for_each(|word| data.extend(U256::from(*word).to_be_bytes::<32>()));
    let input = [&keccak256("get(uint256)")[..4], &[0; 32]].concat();
    let push = |number: usize| [0x61, (number >> 8) as u8, number as u8];
    let code = |start: usize| {
        [
            &push(data.len())[..], &push(start), &push(0), &[0x39], // CODECOPY
            &push(data.len()), &push(0), &push(0), &[0xf0],         // CREATE
            &push(36), &push(start + data.len()), &push(0), &[0x39], // CODECOPY
            &push(0), &push(0), &push(36), &push(0), &push(0), &[0x85, 0x5a, 0xf1, 0x00], // CALL
            &data, &input,
        ]
        .concat()
    };
    let start = code(0).len() - data.len() - input.len();
    let (_, seen) = inspect::<EthEvmNetwork, _>(&code(start), U256::ZERO, collector.clone());
    let (EdgeCoverage::CollisionFree(hits), _) = seen.into_parts() else { unreachable!() };
    hits.iter().map(|hit| hit.edge.code_hash).collect()
}

#[test]
fn ten_immutables_of_any_value_are_one_code() {
    for compiler in COMPILERS {
        let ten = creation_code(compiler, "Ten");
        let collector = EdgeCovInspector::new();
        let first = codes(&collector, &ten, &[200, 0x1234, 1, 1_000_000]);
        assert_eq!(first.len(), 2, "{compiler}: the constructor and the contract");
        // Zero in any of them is a value like the others.
        for arguments in [[7, 0x99, 0, 5], [0, 0, 0, 0], [255, 1, 1, u64::MAX], [1, 0x1234, 1, 0]] {
            assert_eq!(codes(&collector, &ten, &arguments), first, "{compiler} {arguments:?}");
        }
    }
}

#[test]
fn a_different_constant_is_a_different_code() {
    for compiler in COMPILERS {
        let [one, five] = ["HashesOne", "HashesFive"].map(|name| creation_code(compiler, name));
        assert_eq!(one.len(), five.len());
        // The same contract with a zero there, as if an immutable was to be written into it.
        let mut zero = five.clone();
        let place = (0..five.len()).find(|&at| [one[at], five[at]] == [1, 5]).unwrap();
        assert_eq!(zero[place - 1], 0x60, "PUSH1");
        zero[place] = 0;

        let collector = EdgeCovInspector::new();
        let mut seen = BTreeSet::new();
        for creation in [&zero, &one, &five] {
            let first = codes(&collector, creation, &[9]);
            // Another value of the immutable is no other code.
            assert_eq!(codes(&collector, creation, &[8]), first, "{compiler}");
            seen.extend(first);
        }
        assert_eq!(seen.len(), 4, "{compiler}: three contracts, and the same constructor in all of them");
        // Also once the immutables of all three are known.
        for creation in [&five, &one, &zero] {
            seen.extend(codes(&collector, creation, &[7]));
        }
        assert_eq!(seen.len(), 4, "{compiler}");
    }
}

#[test]
fn a_constructor_that_stops_early_is_one_code_for_all_arguments() {
    for compiler in COMPILERS {
        let picky = creation_code(compiler, "Picky");
        let collector = EdgeCovInspector::new();
        let first = codes(&collector, &picky, &[10]);
        assert_eq!(first.len(), 1, "{compiler}: there is no contract");
        assert_eq!(codes(&collector, &picky, &[11]), first, "{compiler}");
        assert_eq!(codes(&collector, &picky, &[u64::MAX]), first, "{compiler}");
    }
}
