//! Types the generator names but the module never fills: traces, line coverage, compiled projects,
//! storage layouts. Enough to compile, and to run Foundry's own tests of the generator.

use alloy_dyn_abi::{DynSolType, DynSolValue};
use alloy_json_abi::JsonAbi;
use alloy_primitives::{Address, B256, Bytes};
use std::{collections::BTreeMap, ops::Deref, path::PathBuf, sync::Arc};

// ---- foundry-evm-traces, foundry-evm-coverage, foundry-evm-core: only fields of test reports ----

#[derive(Clone, Debug, Default)]
pub struct CallTraceArena;
#[derive(Clone, Debug, Default)]
pub struct SparsedTraceArena;
#[derive(Clone, Debug, Default)]
pub struct HitMaps;
#[derive(Clone, Debug, Default)]
pub struct Breakpoints;

// ---- foundry-common: only for printing test reports ----

pub mod calc {
    pub fn mean(values: &[u64]) -> u64 {
        values.iter().sum::<u64>() / values.len().max(1) as u64
    }

    pub fn median_sorted(values: &[u64]) -> u64 {
        values.get(values.len() / 2).copied().unwrap_or(0)
    }
}

pub mod fmt {
    use super::DynSolValue;

    pub fn format_tokens(tokens: &[DynSolValue]) -> impl Iterator<Item = String> + '_ {
        tokens.iter().map(|token| format!("{token:?}"))
    }

    pub fn format_tokens_raw(tokens: &[DynSolValue]) -> impl Iterator<Item = String> + '_ {
        format_tokens(tokens)
    }
}

// ---- foundry-common: storage slots by type ----

/// Version 1 knows no storage layouts, so every stored value goes into the dictionary without a type.
/// Default forge does the same: it has a layout only when the project asks the compiler for one.
pub mod slot_identifier {
    use super::*;

    #[derive(Clone, Debug)]
    pub struct SlotInfo {
        pub slot_type: StorageTypeInfo,
    }

    impl SlotInfo {
        pub fn decode(&self, _value: B256) -> Option<DynSolValue> {
            None
        }
    }

    #[derive(Clone, Debug)]
    pub struct StorageTypeInfo {
        pub dyn_sol_type: DynSolType,
    }

    #[derive(Clone, Debug)]
    pub struct SlotIdentifier;

    impl SlotIdentifier {
        pub fn new(_layout: Arc<artifacts::StorageLayout>) -> Self {
            Self
        }

        pub fn identify(&self, _slot: &B256, _mapping_slots: Option<&()>) -> Option<SlotInfo> {
            None
        }
    }
}

// ---- foundry-compilers and foundry-common: compiled contracts ----

/// Foundry's compiler artifacts, only the parts the generator and its tests name.
pub mod artifacts {
    use super::*;

    #[derive(Clone, Debug)]
    pub struct StorageLayout;

    #[derive(Clone, Debug)]
    pub enum BytecodeObject {
        Bytecode(Bytes),
    }

    #[derive(Clone, Debug)]
    pub struct CompactBytecode {
        pub object: BytecodeObject,
        pub source_map: Option<String>,
        pub link_references: BTreeMap<String, ()>,
        pub coverage_aliases: Vec<()>,
    }

    #[derive(Clone, Debug)]
    pub struct CompactDeployedBytecode {
        pub bytecode: Option<CompactBytecode>,
        pub immutable_references: BTreeMap<String, ()>,
    }

    #[derive(Clone, Debug)]
    pub struct CompactContractBytecode {
        pub abi: Option<JsonAbi>,
        pub bytecode: Option<CompactBytecode>,
        pub deployed_bytecode: Option<CompactDeployedBytecode>,
    }
}

#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct ArtifactId {
    pub path: PathBuf,
    pub name: String,
    pub source: PathBuf,
    pub version: String,
    pub build_id: String,
    pub profile: String,
}

impl ArtifactId {
    pub fn identifier(&self) -> String {
        format!("{}:{}", self.source.display(), self.name)
    }
}

#[derive(Clone, Debug)]
pub struct ContractData {
    pub abi: JsonAbi,
    pub storage_layout: Option<Arc<artifacts::StorageLayout>>,
    deployed_code: Option<Bytes>,
}

/// Name and ABI of each deployed contract.
pub type ContractsByAddress = BTreeMap<Address, (String, JsonAbi)>;

pub mod contracts {
    pub use super::ContractsByAddress;
}

/// All contracts of the project. The module knows its targets from the start and leaves this empty;
/// Foundry uses it to make a target of a contract that a call created.
#[derive(Clone, Debug, Default)]
pub struct ContractsByArtifact(BTreeMap<ArtifactId, ContractData>);

impl ContractsByArtifact {
    pub fn new(
        artifacts: impl IntoIterator<Item = (ArtifactId, artifacts::CompactContractBytecode)>,
    ) -> Self {
        let contract = |artifact: artifacts::CompactContractBytecode| {
            let deployed_code = artifact.deployed_bytecode.and_then(|code| code.bytecode).map(
                |code| match code.object {
                    artifacts::BytecodeObject::Bytecode(bytes) => bytes,
                },
            );
            ContractData { abi: artifact.abi.unwrap_or_default(), storage_layout: None, deployed_code }
        };
        Self(artifacts.into_iter().map(|(id, artifact)| (id, contract(artifact))).collect())
    }

    /// Foundry accepts code that is 85% alike. Here it must be equal, enough for its tests.
    pub fn find_by_deployed_code(&self, code: &[u8]) -> Option<(&ArtifactId, &ContractData)> {
        self.iter().find(|(_, contract)| {
            contract.deployed_code.as_ref().is_some_and(|deployed| deployed.as_ref() == code)
        })
    }
}

impl Deref for ContractsByArtifact {
    type Target = BTreeMap<ArtifactId, ContractData>;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}
