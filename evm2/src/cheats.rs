//! The cheatcodes of hevm that suites use, with hevm's meaning (not Foundry's).
//! Everything that is not here ends the call with `Outcome::Unsupported`, and
//! Echidna runs that one call in hevm.
use alloy_primitives::{Address, B256, Bytes, I256, U256, address, keccak256};
use k256::{
    ProjectivePoint, Scalar,
    ecdsa::SigningKey,
    elliptic_curve::{ops::Reduce, point::AffineCoordinates, scalar::IsHigh},
};
use std::{collections::HashMap, sync::LazyLock};

pub const CHEATCODE: Address = address!("7109709ECfa91a80626fF3989D68f67F5b1DD12D");
pub const CONSOLE: Address = address!("000000000000000000636F6e736F6c652e6c6f67");

#[derive(Clone, Copy, Debug)]
pub enum Cheat {
    Warp, Roll, Timestamp, Number, Deal, Prank, StartPrank, StopPrank, Load, Store, Sign, Addr, Label,
    ToStringUint, ToStringInt, ToStringAddress, ToStringBool, ToStringBytes32, ToStringBytes, Record, Accesses,
    /// A check that does nothing if it holds. If not, hevm runs the call.
    Holds(fn(&[u8]) -> Option<bool>),
}

/// Checks two words, both as numbers without and with a sign. Like hevm it takes no other length.
macro_rules! two {
    ($a:ident $b:ident, $check:expr) => {
        Cheat::Holds(|input| {
            let ($a, $b) = (word(input, 0)?, word(input, 1)?);
            (input.len() == 68).then_some($check)
        })
    };
}

fn flag(input: &[u8]) -> Option<bool> {
    let value = word(input, 0)?;
    (input.len() == 36 && value <= U256::ONE).then_some(!value.is_zero())
}

fn near(input: &[u8], larger: fn(U256, U256) -> bool) -> Option<bool> {
    let (a, b, most) = (word(input, 0)?, word(input, 1)?, word(input, 2)?);
    let apart = if larger(a, b) { a.wrapping_sub(b) } else { b.wrapping_sub(a) };
    (input.len() == 100).then_some(apart <= most)
}

fn signed(word: U256) -> I256 {
    I256::from_raw(word)
}

static SELECTORS: LazyLock<HashMap<[u8; 4], Cheat>> = LazyLock::new(|| {
    use Cheat::*;
    [
        ("warp(uint256)", Warp), ("roll(uint256)", Roll), ("deal(address,uint256)", Deal),
        ("getBlockTimestamp()", Timestamp), ("getBlockNumber()", Number),
        ("prank(address)", Prank), ("startPrank(address)", StartPrank), ("stopPrank()", StopPrank),
        ("load(address,bytes32)", Load), ("store(address,bytes32,bytes32)", Store),
        ("sign(uint256,bytes32)", Sign), ("addr(uint256)", Addr), ("label(address,string)", Label),
        ("toString(uint256)", ToStringUint), ("toString(int256)", ToStringInt),
        ("toString(address)", ToStringAddress), ("toString(bool)", ToStringBool),
        ("toString(bytes32)", ToStringBytes32), ("toString(bytes)", ToStringBytes),
        ("record()", Record), ("accesses(address)", Accesses),
        ("assume(bool)", Holds(|input| Some(!word(input, 0)?.is_zero()))),
        ("assertTrue(bool)", Holds(flag)), ("assertFalse(bool)", Holds(|input| flag(input).map(|value| !value))),
        ("assertEq(bool,bool)", two!(a b, a == b && a <= U256::ONE)), ("assertNotEq(bool,bool)", two!(a b, a != b && a <= U256::ONE && b <= U256::ONE)),
        ("assertEq(address,address)", two!(a b, a == b)), ("assertNotEq(address,address)", two!(a b, a << 96 != b << 96)),
        ("assertEq(bytes32,bytes32)", two!(a b, a == b)), ("assertNotEq(bytes32,bytes32)", two!(a b, a != b)),
        ("assertEq(uint256,uint256)", two!(a b, a == b)), ("assertNotEq(uint256,uint256)", two!(a b, a != b)),
        ("assertEq(int256,int256)", two!(a b, a == b)), ("assertNotEq(int256,int256)", two!(a b, a != b)),
        ("assertLt(uint256,uint256)", two!(a b, a < b)), ("assertLt(int256,int256)", two!(a b, signed(a) < signed(b))),
        ("assertLe(uint256,uint256)", two!(a b, a <= b)), ("assertLe(int256,int256)", two!(a b, signed(a) <= signed(b))),
        ("assertGt(uint256,uint256)", two!(a b, a > b)), ("assertGt(int256,int256)", two!(a b, signed(a) > signed(b))),
        ("assertGe(uint256,uint256)", two!(a b, a >= b)), ("assertGe(int256,int256)", two!(a b, signed(a) >= signed(b))),
        ("assertApproxEqAbs(uint256,uint256,uint256)", Holds(|input| near(input, |a, b| a > b))),
        ("assertApproxEqAbs(int256,int256,uint256)", Holds(|input| near(input, |a, b| signed(a) > signed(b)))),
    ]
    .into_iter()
    .map(|(signature, cheat)| (selector(signature), cheat))
    .collect()
});

pub fn selector(signature: &str) -> [u8; 4] {
    keccak256(signature)[..4].try_into().unwrap()
}

pub fn lookup(input: &[u8]) -> Option<Cheat> {
    SELECTORS.get(input.get(..4)?).copied()
}

/// The n-th 32-byte argument.
pub fn word(input: &[u8], n: usize) -> Option<U256> {
    input.get(4 + 32 * n..36 + 32 * n).map(U256::from_be_slice)
}

pub fn addr(input: &[u8], n: usize) -> Option<Address> {
    word(input, n).map(|w| Address::from_word(B256::from(w)))
}

/// The dynamic `bytes` argument whose offset is argument n.
pub fn bytes(input: &[u8], n: usize) -> Option<&[u8]> {
    let start = 4 + usize::try_from(word(input, n)?).ok()?;
    let len = usize::try_from(U256::from_be_slice(input.get(start..start + 32)?)).ok()?;
    input.get(start + 32..(start + 32).checked_add(len)?)
}

pub fn abi_string(text: &str) -> Bytes {
    let mut out = Vec::with_capacity(96 + text.len());
    out.extend(U256::from(32).to_be_bytes::<32>());
    out.extend(U256::from(text.len()).to_be_bytes::<32>());
    out.extend(text.as_bytes());
    out.resize(64 + text.len().div_ceil(32) * 32, 0);
    out.into()
}

/// Two arrays of words, `(bytes32[], bytes32[])`.
pub fn abi_two_lists(first: &[U256], second: &[U256]) -> Bytes {
    let number = |n: usize| U256::from(n);
    let head = [number(64), number(96 + 32 * first.len()), number(first.len())];
    let words = head.iter().chain(first).chain([&number(second.len())]).chain(second).flat_map(|w| w.to_be_bytes::<32>()).collect::<Vec<_>>();
    words.into()
}

pub fn key(secret: U256) -> Option<SigningKey> {
    SigningKey::from_bytes(&secret.to_be_bytes::<32>().into()).ok()
}

pub fn key_address(key: &SigningKey) -> Address {
    let point = key.verifying_key().to_encoded_point(false);
    Address::from_raw_public_key(&point.as_bytes()[1..])
}

/// `(v, r, s)` as three words. hevm signs with the same nonce every time, and
/// so must this: a signature can end up in the state.
pub fn sign(key: &SigningKey, hash: U256) -> Option<Bytes> {
    let nonce = Scalar::from(420u64);
    let point = (ProjectivePoint::GENERATOR * nonce).to_affine();
    let reduce = |word: U256| <Scalar as Reduce<k256::U256>>::reduce_bytes(&word.to_be_bytes::<32>().into());
    let r = <Scalar as Reduce<k256::U256>>::reduce_bytes(&point.x());
    let s = nonce.invert().into_option()? * (reduce(hash) + r * **key.as_nonzero_scalar());
    let high = bool::from(s.is_high());
    let s = if high { -s } else { s };
    let odd = bool::from(point.y_is_odd()) != high;
    let mut out = [0u8; 96];
    out[31] = 27 + odd as u8;
    out[32..64].copy_from_slice(&r.to_bytes());
    out[64..].copy_from_slice(&s.to_bytes());
    Some(Bytes::copy_from_slice(&out))
}
