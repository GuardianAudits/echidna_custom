//! The format of the C interface. `src/test/Tests/Engines.hs` has the same words in its test "golden wire
//! vectors", so a change on one side alone fails there or here.
use crate::{Base, ffi::{self, Reader, WIRE_VERSION, Writer}};
use alloy_primitives::{Address, Bytes, U256, hex};
use std::{fmt::Debug, sync::Arc};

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

#[test]
fn golden_words_of_numbers() {
    let check = |value: U256, words| golden(value, words, |out, value| out.word(value), |input| input.word());
    check(U256::ZERO, vec![0, 0, 0, 0]);
    check(U256::from(1), vec![1, 0, 0, 0]);
    check(
        U256::from_be_bytes(hex!("0102030405060708111213141516171821222324252627283132333435363738")),
        vec![0x3132333435363738, 0x2122232425262728, 0x1112131415161718, 0x0102030405060708],
    );
}

#[test]
fn golden_words_of_an_address() {
    golden(
        Address::new(hex!("00a329c0648769a73afac7f9381e08fb43dbea72")),
        vec![0x381e08fb43dbea72, 0x648769a73afac7f9, 0x00a329c0, 0],
        |out, value| out.address(value),
        |input| input.address(),
    );
}

#[test]
fn golden_words_of_bytes() {
    let check = |value: &'static [u8], words| {
        golden(Bytes::from_static(value), words, |out, value| out.bytes(value), |input| input.bytes())
    };
    check(b"", vec![0]);
    check(b"\xde\xad\xbe\xef", vec![4, 0xefbeadde]);
    check(b"\x01\x02\x03\x04\x05\x06\x07\x08\x09", vec![9, 0x0807060504030201, 0x09]);
}

/// The number itself stands here too: who changes it has to change `Echidna.Evm2.Protocol`.
#[test]
fn the_library_says_its_version() {
    assert_eq!(ffi::evm2_wire_version(), WIRE_VERSION);
    assert_eq!(WIRE_VERSION, 1);
}

#[test]
fn a_base_is_only_made_from_words_of_this_version() {
    let base_new = |input: &[u64]| -> *const Base { unsafe { ffi::evm2_base_new(input.as_ptr(), input.len()) } };
    // chain id, no live chain, no accounts
    let base = base_new(&[WIRE_VERSION, 31337, 0, 0]);
    assert!(!base.is_null());
    let base = unsafe { Arc::from_raw(base) };
    assert_eq!((base.chain_id, base.live, base.accounts.len()), (31337, false, 0));

    for version in [0, WIRE_VERSION + 1, u64::MAX] {
        assert!(base_new(&[version, 31337, 0, 0]).is_null(), "{version}");
    }
    // as before there were versions: the chain id comes first
    assert!(base_new(&[31337, 0, 0]).is_null());
}
