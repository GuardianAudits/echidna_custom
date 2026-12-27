//! What the core knows of a state that the host keeps.

use crate::api::{CallRecord, State};
use alloy_primitives::{Address, B256, U256, map::{HashMap, HashSet}};
use evm2::bytecode::Bytecode;
use std::sync::Arc;

/// Stands where Foundry has a copy of its whole executor.
#[derive(Clone, Default)]
pub struct SavedState {
    /// The number under which the host keeps it. `None`: the state after setUp.
    pub number: Option<u32>,
    /// The code of the contracts created since setUp, by its hash.
    pub new_codes: HashMap<B256, Bytecode>,
    /// The slots after setUp and their values. Foundry's state also has some that are zero.
    setup_slots: Arc<HashMap<(Address, U256), U256>>,
    /// Slots written since then that are not among them.
    new_slots: HashSet<(Address, U256)>,
}

impl SavedState {
    pub fn after_setup(state: &State) -> Self {
        let slots = state.accounts.iter().flat_map(|account| {
            account.storage.iter().map(|(slot, value)| ((account.address, *slot), *value))
        });
        Self { setup_slots: Arc::new(slots.collect()), ..Default::default() }
    }

    /// The slots that have a value. Only right for the state after setUp: a slot written later may
    /// be zero again.
    pub fn slots(&self) -> impl Iterator<Item = &(Address, U256)> {
        let setup = self.setup_slots.iter().filter(|(_, value)| !value.is_zero());
        setup.map(|(slot, _)| slot).chain(&self.new_slots)
    }

    pub fn slot_count(&self) -> usize {
        self.setup_slots.len() + self.new_slots.len()
    }

    /// Takes in what a successful call wrote.
    pub fn add_writes(&mut self, record: &CallRecord) {
        for account in &record.loaded {
            for slot in account.slots.iter().filter(|slot| slot.before != slot.after) {
                self.add_slot(account.address, slot.key);
            }
        }
    }

    pub fn add_slot(&mut self, address: Address, slot: U256) {
        if !self.setup_slots.contains_key(&(address, slot)) {
            self.new_slots.insert((address, slot));
        }
    }
}
