//! What a call leaves in the dictionary, in the form Foundry's dictionary reads.

use crate::{
    api::{CallRecord, Loaded},
    setup::Setup,
};
use alloy_primitives::{B256, KECCAK256_EMPTY, Log, map::HashMap};
use evm2::{
    DatabaseError,
    bytecode::Bytecode,
    evm::{AccountChanges, AccountInfo, StorageOverlay, StorageSlot, Tracked},
};
use foundry_evm_fuzz::BasicTxDetails;

/// Puts the addresses, code constants, stored values, logs and output of a successful call into the
/// dictionary. `new_codes` has the code of contracts created earlier in the run, and gets the code
/// of those that this call created.
///
/// crates/evm/evm/src/executors/invariant/mod.rs:2374-2400
pub fn from_call(
    setup: &Setup,
    new_codes: &mut HashMap<B256, Bytecode>,
    tx: &BasicTxDetails,
    record: &CallRecord,
    run_depth: u32,
) {
    for account in &record.loaded {
        if let Some(code) = &account.new_code {
            new_codes.insert(account.code_hash, Bytecode::new_legacy(code.clone()));
        }
    }
    let new_codes = &*new_codes;
    let code_of = |hash| new_codes.get(&hash).or_else(|| setup.codes.get(&hash));

    let logs = record
        .logs
        .iter()
        .map(|log| Log::new_unchecked(log.address, log.topics.clone(), log.data.clone()))
        .collect::<Vec<_>>();
    let accounts = record
        .loaded
        .iter()
        // Without code the sender is only a random address, and Foundry leaves it out.
        .filter(|account| account.address != tx.sender || has_code(account))
        .map(|account| (account, account_info(account), storage(account)))
        .collect::<Vec<_>>();
    let changes = accounts.iter().map(|(account, info, storage)| AccountChanges {
        address: account.address,
        original: None,
        current: info.as_ref(),
        created: account.created,
        selfdestructed: false,
        touched: true,
        code: account
            .new_code
            .as_ref()
            .and_then(|_| code_of(account.code_hash))
            .map(|code| (account.code_hash, code)),
        storage,
    });

    setup.dictionary.collect_values_from_call(
        &setup.targets,
        tx,
        &record.output,
        &logs,
        changes,
        |hash| {
            code_of(hash).cloned().ok_or_else(|| {
                DatabaseError::new(std::io::Error::other("the host did not give this code"), false)
            })
        },
        run_depth,
    );
}

fn has_code(account: &Loaded) -> bool {
    account.exists && account.code_hash != KECCAK256_EMPTY
}

/// Of an account's data the dictionary reads only the hash of the code.
fn account_info(account: &Loaded) -> Option<AccountInfo> {
    account.exists.then(|| AccountInfo { code_hash: account.code_hash, ..Default::default() })
}

fn storage(account: &Loaded) -> StorageOverlay {
    let mut storage = StorageOverlay::default();
    for slot in &account.slots {
        let value = StorageSlot { value: Tracked::from_parts(slot.before, slot.after), ..Default::default() };
        storage.slots.insert(slot.key, value);
    }
    storage
}
