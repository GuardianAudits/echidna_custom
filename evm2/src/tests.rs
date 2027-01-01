//! The format of the C interface. `src/test/Tests/Engines.hs` reads the same file of words in its test "golden
//! wire vectors", so a change on one side alone fails there or here.
use crate::{Base, ffi::{self, Reader, WIRE_VERSION, Writer}};
use alloy_primitives::{Address, Bytes, U256, hex};
use std::{collections::BTreeMap, fmt::Debug, sync::Arc};

const GOLDEN: &str = include_str!("../../tests/solidity/basic/evm2-wire-golden.txt");

/// Stands behind what is read, which has to stop in front of it.
const BEHIND: u64 = 0xfeed;

/// `write` gives these words, and `read` gives the value back and takes no word more.
fn golden<V: Debug + PartialEq>(
    value: V,
    words: Vec<u64>,
    write: impl Fn(&mut Writer, &V),
    read: impl Fn(&mut Reader<'_>) -> V,
) {
    let mut out = Writer::default();
    write(&mut out, &value);
    assert_eq!(out.0, words, "{value:?}");

    let input = [words, vec![BEHIND]].concat();
    let mut reader = unsafe { ffi::reader(input.as_ptr(), input.len()) };
    assert_eq!(read(&mut reader), value);
    assert_eq!(reader.u64(), BEHIND, "{value:?}");
}

/// The words of each name in the file.
fn vectors() -> BTreeMap<&'static str, Vec<u64>> {
    let lines = GOLDEN.lines().filter(|line| !line.starts_with('#') && !line.trim().is_empty());
    lines
        .map(|line| {
            let mut parts = line.split_whitespace();
            let name = parts.next().expect("a name");
            let word = |part: &str| {
                let digits = part.strip_prefix("0x").expect("a word begins with 0x");
                u64::from_str_radix(digits, 16).expect("a word of 64 bits")
            };
            (name, parts.map(word).collect())
        })
        .collect()
}

#[test]
fn golden_words_in_both_directions() {
    let mut vectors = vectors();
    let mut words = |name: &str| vectors.remove(name).unwrap_or_else(|| panic!("{name} is not in the file"));

    assert_eq!(words("version"), [WIRE_VERSION]);
    assert_eq!(ffi::evm2_wire_version(), WIRE_VERSION);

    let number = |value: U256, words| golden(value, words, |out, value| out.word(value), |input| input.word());
    number(U256::ZERO, words("u256_zero"));
    number(U256::from(1), words("u256_one"));
    let pattern = hex!("0102030405060708111213141516171821222324252627283132333435363738");
    number(U256::from_be_bytes(pattern), words("u256_pattern"));

    golden(
        Address::new(hex!("00a329c0648769a73afac7f9381e08fb43dbea72")),
        words("addr_default"),
        |out, value| out.address(value),
        |input| input.address(),
    );

    let bytes = |value: &'static [u8], words| {
        golden(Bytes::from_static(value), words, |out, value| out.bytes(value), |input| input.bytes())
    };
    bytes(b"", words("bytes_empty"));
    bytes(b"\xde\xad\xbe\xef", words("bytes_4"));
    bytes(b"\x01\x02\x03\x04\x05\x06\x07\x08\x09", words("bytes_9"));

    assert!(vectors.is_empty(), "nobody looks at {vectors:?}");
}

#[test]
fn a_base_is_only_made_from_words_of_this_version() {
    let base_new = |input: &[u64]| -> *const Base { unsafe { ffi::evm2_base_new(input.as_ptr(), input.len()) } };
    // chain id, no live chain, no accounts
    let base = base_new(&[WIRE_VERSION, 31337, 0, 0]);
    assert!(!base.is_null());
    let base = unsafe { Arc::from_raw(base) };
    assert_eq!((base.chain_id, base.live, base.accounts.len()), (31337, false, 0));

    for version in [0, 1, WIRE_VERSION + 1, u64::MAX] {
        assert!(base_new(&[version, 31337, 0, 0]).is_null(), "{version}");
    }
    // as before there were versions: the chain id comes first, also that of mainnet
    for chain_id in [1, 31337] {
        assert!(base_new(&[chain_id, 0, 0]).is_null(), "{chain_id}");
    }
}
