//! From the plain data of `Start` to the objects of Foundry's generator.

use crate::api::{Build, Fixture, Literals, Settings, State, Target};
use alloy_dyn_abi::DynSolType;
use alloy_json_abi::JsonAbi;
use alloy_primitives::{B256, Bytes, Selector, U256, keccak256, map::HashMap};
use evm2::{
    bytecode::Bytecode,
    evm::{AccountInfo, InMemoryDB},
};
use foundry_evm_fuzz::{
    FuzzFixtures, LiteralMaps, fixture_name,
    invariant::{FuzzRunIdentifiedContracts, SenderFilters, TargetedContract, TargetedContracts},
    sequence::SequenceGenerator,
    strategies::{EnumBounds, EvmFuzzState, FuzzState, LiteralsDictionary, TxGenerator},
};
use foundry_shim::InvariantConfig;
use proptest::test_runner::{Config, RngAlgorithm, TestRng, TestRunner};

/// Everything a worker needs to make calls.
pub struct Setup {
    pub config: InvariantConfig,
    pub targets: FuzzRunIdentifiedContracts,
    pub senders: SenderFilters,
    /// Foundry's dictionary: the values that calls are made of.
    pub dictionary: FuzzState,
    pub generator: SequenceGenerator,
    /// The only source of random numbers. Every draw happens in Foundry's order.
    pub runner: TestRunner,
    /// The code of each contract by its hash, as it was after setUp.
    pub codes: HashMap<B256, Bytecode>,
}

/// crates/evm/evm/src/executors/invariant/mod.rs:1840-1925, without the executor.
pub fn prepare(state: &State, build: &Build, settings: &Settings, seed: U256) -> Result<Setup, String> {
    // Foundry fills an empty dictionary with a random address that does not come from the seed
    // (crates/evm/fuzz/src/strategies/state.rs:426-429).
    if state.accounts.is_empty() {
        return Err("the state after setUp has no accounts".into());
    }
    let config = crate::settings::to_config(settings);
    let targets = targets(&build.targets)?;
    let senders = SenderFilters::new(build.senders.clone(), build.excluded_senders.clone());
    if senders.targeted.is_empty() && !build.senders.is_empty() {
        return Err("every sender is excluded".into());
    }
    let fixtures = fixtures(&build.fixtures)?.with_enum_bounds(enum_bounds(&build.enums));

    let db = database(state);
    let codes = db.cache.contracts.iter().map(|(hash, code)| (*hash, code.clone())).collect();
    let literals = LiteralsDictionary::new(literals(&build.literals, settings.max_literals)?);
    let dictionary =
        EvmFuzzState::new(&build.libraries, &db, config.dictionary, Some(&literals)).into_invariant();

    let calls = TxGenerator::invariant(
        dictionary.clone(),
        senders.clone(),
        targets.clone(),
        config.clone(),
        fixtures.clone(),
    );
    let generator = SequenceGenerator::invariant_with_fixtures(
        calls,
        dictionary.clone(),
        fixtures,
        targets.clone(),
        &config.corpus,
    )
    .map_err(|error| error.to_string())?;
    let runner = runner(seed, settings.worker);
    Ok(Setup { config, targets, senders, dictionary, generator, runner, codes })
}

/// crates/evm/evm/src/executors/invariant/mod.rs:305-319
fn runner(seed: U256, worker: u32) -> TestRunner {
    let seed = worker_seed(seed, worker);
    let rng = TestRng::from_seed(RngAlgorithm::ChaCha, &seed.to_be_bytes::<32>());
    // Proptest writes failures to a file unless told otherwise.
    let config = Config { failure_persistence: None, ..Config::default() };
    TestRunner::new_with_rng(config, rng)
}

/// The first worker keeps the seed, the others get their own.
/// crates/evm/evm/src/executors/mod.rs:2160-2167
fn worker_seed(seed: U256, worker: u32) -> U256 {
    if worker == 0 {
        seed
    } else {
        let seed_data = [&seed.to_be_bytes::<32>()[..], &worker.to_be_bytes()[..]].concat();
        keccak256(seed_data).into()
    }
}

/// The state in the form in which Foundry reads its dictionary from it. All values are taken as
/// they are given; Foundry sorts them itself.
fn database(state: &State) -> InMemoryDB {
    let mut db = InMemoryDB::default();
    for account in &state.accounts {
        let mut info = AccountInfo::default().with_nonce(account.nonce).with_balance(account.balance);
        if !account.code.is_empty() {
            info = info.with_code(Bytecode::new_legacy(account.code.clone()));
        }
        db.insert_account_info(&account.address, info);
        for (key, value) in &account.storage {
            db.insert_account_storage(&account.address, key, value);
        }
    }
    db
}

fn targets(targets: &[Target]) -> Result<FuzzRunIdentifiedContracts, String> {
    let mut contracts = TargetedContracts::new();
    for target in targets {
        let abi = serde_json::from_str::<JsonAbi>(&target.abi_json)
            .map_err(|error| format!("ABI of {}: {error}", target.name))?;
        let mut contract = TargetedContract::new(target.name.clone(), abi);
        for (selectors, exclude) in [(&target.only, false), (&target.never, true)] {
            contract
                .add_selectors(selectors.iter().copied().map(Selector::from), exclude)
                .map_err(|error| error.to_string())?;
        }
        contracts.insert(target.address, contract);
    }
    if contracts.fuzzed_functions().next().is_none() {
        return Err("no target has a function to call".into());
    }
    // Contracts created during a run do not become targets.
    Ok(FuzzRunIdentifiedContracts::new(contracts, false))
}

fn fixtures(fixtures: &[Fixture]) -> Result<FuzzFixtures, String> {
    let mut values = HashMap::default();
    for fixture in fixtures {
        let wrong = |error: &dyn std::fmt::Display| format!("fixture {}: {error}", fixture.name);
        let value = fixture
            .type_name
            .parse::<DynSolType>()
            .map_err(|error| wrong(&error))?
            .abi_decode(&fixture.encoded)
            .map_err(|error| wrong(&error))?;
        // Foundry names a fixture after its function, with or without `_` behind `fixture`.
        values.insert(fixture_name(format!("fixture_{}", fixture.name)), value);
    }
    Ok(FuzzFixtures::new(values))
}

/// Leaves out a name that stands for enums of different sizes, as Foundry does
/// (crates/evm/fuzz/src/strategies/literals.rs:104-122 and 153-169).
fn enum_bounds(enums: &[(String, usize)]) -> EnumBounds {
    let clear = |(name, count): &&(String, usize)| {
        enums.iter().all(|(other, other_count)| other != name || other_count == count)
    };
    EnumBounds::new(enums.iter().filter(clear).cloned().collect())
}

/// Takes values until there are `max` of them, as Foundry does while it reads the source
/// (crates/evm/fuzz/src/strategies/literals.rs:262-284).
fn literals(given: &Literals, max: usize) -> Result<LiteralMaps, String> {
    let mut maps = LiteralMaps::default();
    let mut total = 0;
    for (type_name, words) in &given.words {
        let ty = type_name.parse::<DynSolType>().map_err(|error| format!("literal: {error}"))?;
        for word in words {
            if total < max && maps.words.entry(ty.clone()).or_default().insert(*word) {
                total += 1;
            }
        }
    }
    for string in &given.strings {
        if total < max && maps.strings.insert(string.clone()) {
            total += 1;
        }
    }
    for bytes in &given.bytes {
        if total < max && maps.bytes.insert(Bytes::clone(bytes)) {
            total += 1;
        }
    }
    Ok(maps)
}
