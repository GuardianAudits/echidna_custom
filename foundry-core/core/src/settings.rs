//! Foundry's default settings, and the way from our settings to its own.

use crate::api::Settings;
use foundry_shim::{
    FuzzCorpusConfig, FuzzCorpusMutationWeights, FuzzDictionaryConfig, InvariantConfig,
    InvariantDepthMode,
};

/// What `forge` uses for an invariant test with a corpus folder and nothing else set.
///
/// The numbers come from the copied configuration files, so they follow Foundry when it changes.
pub fn foundry(worker: u32, workers: u32) -> Settings {
    let config = InvariantConfig::default();
    let weights = config.corpus.mutation_weights;
    // crates/evm/evm/src/executors/invariant/mod.rs:244-265: with three or more workers the last
    // one makes more fresh calls.
    let explores = workers > 2 && worker == workers - 1;
    Settings {
        worker,
        workers,
        depth: config.depth,
        min_depth: config.min_depth,
        random_depth: config.depth_mode == InvariantDepthMode::Random,
        dictionary_weight: config.dictionary.dictionary_weight,
        include_storage: config.dictionary.include_storage,
        include_push_bytes: config.dictionary.include_push_bytes,
        max_addresses: config.dictionary.max_fuzz_dictionary_addresses,
        max_values: config.dictionary.max_fuzz_dictionary_values,
        max_literals: config.dictionary.max_fuzz_dictionary_literals,
        corpus: true,
        corpus_min_mutations: config.corpus.corpus_min_mutations,
        corpus_min_size: config.corpus.corpus_min_size,
        random_sequence_weight: if explores {
            FuzzCorpusConfig::ENSEMBLE_CORPUS_RANDOM_SEQUENCE_WEIGHT
        } else {
            config.corpus.corpus_random_sequence_weight
        },
        payable_value_weight: config.corpus.payable_value_weight,
        mutation_weights: [
            weights.mutation_weight_splice,
            weights.mutation_weight_repeat,
            weights.mutation_weight_interleave,
            weights.mutation_weight_prefix,
            weights.mutation_weight_suffix,
            weights.mutation_weight_abi,
            weights.mutation_weight_cmp,
        ],
        // crates/evm/evm/src/executors/invariant/mod.rs:273-279: only the first of several workers
        // looks at compared values.
        compared_values: workers <= 1 || worker == 0,
        saved_states: true,
        inner_calls: true,
        max_time_delay: config.max_time_delay,
        max_block_delay: config.max_block_delay,
        max_gas_price: config.max_gas_price,
        optimization: false,
        foreign_calls: false,
    }
}

/// Our settings as Foundry's configuration. What we have no setting for keeps Foundry's default.
pub fn to_config(settings: &Settings) -> InvariantConfig {
    let [splice, repeat, interleave, prefix, suffix, abi, cmp] = settings.mutation_weights;
    InvariantConfig {
        depth: settings.depth,
        min_depth: settings.min_depth,
        depth_mode: if settings.random_depth {
            InvariantDepthMode::Random
        } else {
            InvariantDepthMode::Fixed
        },
        dictionary: FuzzDictionaryConfig {
            dictionary_weight: settings.dictionary_weight,
            include_storage: settings.include_storage,
            include_push_bytes: settings.include_push_bytes,
            max_fuzz_dictionary_addresses: settings.max_addresses,
            max_fuzz_dictionary_values: settings.max_values,
            max_fuzz_dictionary_literals: settings.max_literals,
            ..Default::default()
        },
        corpus: FuzzCorpusConfig {
            // Foundry learns from coverage exactly when a corpus folder is set. The name is never
            // used: files are the host's business.
            corpus_dir: settings.corpus.then(|| "corpus".into()),
            corpus_min_mutations: settings.corpus_min_mutations,
            corpus_min_size: settings.corpus_min_size,
            corpus_random_sequence_weight: settings.random_sequence_weight,
            payable_value_weight: settings.payable_value_weight,
            mutation_weights: FuzzCorpusMutationWeights {
                mutation_weight_splice: splice,
                mutation_weight_repeat: repeat,
                mutation_weight_interleave: interleave,
                mutation_weight_prefix: prefix,
                mutation_weight_suffix: suffix,
                mutation_weight_abi: abi,
                mutation_weight_cmp: cmp,
            },
            ..Default::default()
        },
        max_time_delay: settings.max_time_delay,
        max_block_delay: settings.max_block_delay,
        max_gas_price: settings.max_gas_price,
        ..Default::default()
    }
}
