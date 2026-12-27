// Changed from Foundry: the part that reads literals from the source with Solar is left out.
use alloy_dyn_abi::DynSolType;
use alloy_primitives::{
    Bytes,
    map::{B256IndexSet, HashMap, IndexSet},
};
use std::sync::{Arc, OnceLock};

#[derive(Clone, Debug)]
pub struct LiteralsDictionary {
    maps: Arc<OnceLock<LiteralMaps>>,
}

impl Default for LiteralsDictionary {
    fn default() -> Self {
        Self::new(LiteralMaps::default())
    }
}

impl LiteralsDictionary {
    pub fn new(literals: LiteralMaps) -> Self {
        Self { maps: Arc::new(OnceLock::from(literals)) }
    }

    /// Returns a reference to the `LiteralMaps`.
    pub fn get(&self) -> &LiteralMaps {
        self.maps.wait()
    }

    /// Test-only helper to seed the dictionary with literal values.
    #[cfg(test)]
    pub(crate) fn set(&mut self, map: super::LiteralMaps) {
        self.maps = Arc::new(OnceLock::new());
        self.maps.set(map).unwrap();
    }
}

#[derive(Debug, Default)]
pub struct LiteralMaps {
    pub words: HashMap<DynSolType, B256IndexSet>,
    pub strings: IndexSet<String>,
    pub bytes: IndexSet<Bytes>,
}

/// Maps Solidity enum definitions to their variant counts, used to constrain fuzzed enum inputs
/// to valid values (the ABI encodes enums as `uint8` without carrying the variant count).
///
/// Keys are `"<Contract>.<Enum>"` for enums declared inside a contract/library and the bare
/// `"<Enum>"` for file-level enums, mirroring the qualifier in an ABI `internalType`.
#[derive(Clone, Debug, Default)]
pub struct EnumBounds {
    inner: Arc<HashMap<String, usize>>,
}

impl EnumBounds {
    /// Takes the variant counts by key, for a host that reads the sources itself.
    pub fn new(bounds: HashMap<String, usize>) -> Self {
        Self { inner: Arc::new(bounds) }
    }

    /// Returns the number of variants for an enum identified by an optional contract qualifier and
    /// name, or `None` if it is unknown.
    pub fn variant_count(&self, contract: Option<&str>, name: &str) -> Option<usize> {
        let key = match contract {
            Some(contract) => format!("{contract}.{name}"),
            None => name.to_string(),
        };
        self.inner.get(&key).copied()
    }
}
