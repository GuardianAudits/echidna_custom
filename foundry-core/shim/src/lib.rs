//! What the copied Foundry files need from the rest of Foundry.
//!
//! Foundry's generator (`foundry-core/fuzz`) and its coverage collector (`edge.rs` here) name six
//! other Foundry crates. This one package stands in for all six, so the copied files keep their
//! import lines. Three kinds of modules:
//! - copied from Foundry by `vendor.sh`: `bytecode`, `edge`, `edgecov`, `eip2935`, `fuzz`, `invariant`;
//! - small functions copied by hand, each with its place in Foundry: here below;
//! - empty stand-ins for things the generator only names: `stand_ins`.

// The copied files say `foundry_evm_core::...` and `foundry_compilers::...`: both mean this package.
extern crate self as foundry_compilers;
extern crate self as foundry_evm_core;

pub mod bytecode;
pub mod edge;
pub mod edgecov;
pub mod eip2935;
pub mod fuzz;
pub mod invariant;
mod stand_ins;
#[cfg(test)]
mod immutables_tests;
#[cfg(test)]
mod test_machine;
#[cfg(test)]
pub use test_machine::evm;
#[cfg(test)]
mod inspector {
    pub use crate::test_machine::inspector as tests;
}

pub use fuzz::*;
pub use invariant::*;
pub use stand_ins::*;

use alloy_primitives::U256;
use serde::{Deserialize, Deserializer, Serializer};

pub mod constants {
    use alloy_primitives::{Address, address};

    /// crates/evm/core/src/constants.rs:11
    pub const CHEATCODE_ADDRESS: Address = address!("0x7109709ECfa91a80626fF3989D68f67F5b1DD12D");
}

pub mod utils {
    use alloy_json_abi::{Function, JsonAbi};
    use alloy_primitives::Selector;
    use evm2::OpcodeSet;
    use std::path::PathBuf;

    /// crates/evm/core/src/utils.rs:199-207
    pub fn get_function<'a>(
        contract_name: &str,
        selector: Selector,
        abi: &'a JsonAbi,
    ) -> eyre::Result<&'a Function> {
        abi.functions()
            .find(|func| func.selector() == selector)
            .ok_or_else(|| eyre::eyre!("{contract_name} does not have the selector {selector}"))
    }

    /// crates/evm/core/src/utils.rs:223-232
    pub const fn opcodes<const N: usize>(ops: [u8; N]) -> OpcodeSet {
        let mut set = OpcodeSet::EMPTY;
        let mut i = 0;
        while i < N {
            set.insert(ops[i]);
            i += 1;
        }
        set
    }

    /// Foundry cleans the path of a corpus folder with this. The module has no corpus folder.
    pub fn canonicalized(path: PathBuf) -> PathBuf {
        path
    }
}

pub mod abi {
    /// crates/common/src/abi.rs:84-86. Only tests use it.
    pub fn get_func(signature: &str) -> eyre::Result<alloy_json_abi::Function> {
        Ok(alloy_json_abi::Function::parse(signature)?)
    }
}

/// The code without the metadata that Solidity puts behind it.
/// crates/common/src/utils.rs:55-80, the three functions in one.
pub fn ignore_metadata_hash(bytecode: &[u8]) -> &[u8] {
    metadata_start(bytecode).map_or(bytecode, |start| &bytecode[..start])
}

/// Solidity appends the metadata as CBOR and then its length as two big-endian bytes.
fn metadata_start(bytecode: &[u8]) -> Option<usize> {
    let (cbor_end, len) = bytecode.split_last_chunk::<2>()?;
    let start = cbor_end.len().checked_sub(u16::from_be_bytes(*len) as usize)?;
    ciborium::from_reader::<ciborium::Value, _>(&cbor_end[start..]).is_ok().then_some(start)
}

// The copied settings name these for reading `foundry.toml`. The module fills the settings itself
// and never reads that file, so the plain forms are enough.

pub(crate) fn deserialize_u256_opt<'de, D: Deserializer<'de>>(
    deserializer: D,
) -> Result<Option<U256>, D::Error> {
    Option::deserialize(deserializer)
}

pub(crate) fn deserialize_stringified_percent<'de, D: Deserializer<'de>>(
    deserializer: D,
) -> Result<u32, D::Error> {
    u32::deserialize(deserializer)
}

pub(crate) fn deserialize_usize_or_max<'de, D: Deserializer<'de>>(
    deserializer: D,
) -> Result<usize, D::Error> {
    usize::deserialize(deserializer)
}

pub(crate) fn serialize_usize_or_max<S: Serializer>(
    value: &usize,
    serializer: S,
) -> Result<S::Ok, S::Error> {
    serializer.serialize_u64(*value as u64)
}
