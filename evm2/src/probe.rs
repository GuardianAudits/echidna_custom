//! A second observer for the calls of a machine, calls whose changes wait before they are kept, and
//! saved states.
//!
//! `Machine::call` uses nothing of this. Someone who wants to see more of a call than `Done` tells
//! gives an inspector to `Machine::call_probed`.

use super::*;
use evm2::evm::State;
use std::any::Any;

/// Any inspector of evm2. The machine passes on `step`, `call`, `call_end` and `create_end`.
pub trait Probe: Inspector<T> + Any {}
impl<P: Inspector<T> + Any> Probe for P {}

/// The watcher of every call and a probe beside it. Only a call with a probe runs with this one, so
/// all others pay nothing for it.
pub(crate) struct Both {
    pub watcher: Box<Watcher>,
    pub probe: Box<dyn Probe>,
    /// The instructions that the probe asked for.
    wanted: OpcodeSet,
    pub isolated: Isolated,
}

/// Which slots Foundry would not know after the call. By default (`isolate`) it runs each `CALL` and
/// `CREATE` of the called contract as a transaction of its own, and afterwards the outer one only
/// loads the slots that are still warm: not those that only reverted frames read
/// (crates/evm/evm/src/inspectors/stack.rs:1425 `transact_inner`, 3066 `warm_nested`). It does not do
/// so for `STATICCALL`, `DELEGATECALL` and `CREATE2`.
///
/// Here the whole call is one transaction, as in hevm.
#[derive(Default)]
pub(crate) struct Isolated {
    /// A frame reverted since the last call or creation of the called contract ended.
    reverted: bool,
    /// The slots that were cold when such a call or creation ended, and whether Foundry misses them.
    cold: HashMap<(Address, U256), bool>,
}

impl Isolated {
    fn frame_ended(&mut self, interp: &mut Interpreter<'_, '_, T>, message: &Message<T>, stop: InstrStop) {
        self.reverted |= !stop.is_success();
        if message.depth != 1 {
            return;
        }
        let state = interp.host().state_mut();
        self.cold.retain(|(address, key), _| !is_warm(state, address, key));
        if std::mem::take(&mut self.reverted) {
            let isolated = matches!(message.kind, MessageKind::Call | MessageKind::Create);
            for slot in loaded_slots(state) {
                if !is_warm(state, &slot.0, &slot.1) {
                    self.cold.entry(slot).or_insert(isolated);
                }
            }
        }
    }

    fn misses(&self, state: &mut State<'_>, address: Address, key: U256) -> bool {
        self.cold.get(&(address, key)) == Some(&true) && !is_warm(state, &address, &key)
    }
}

fn loaded_slots(state: &State<'_>) -> Vec<(Address, U256)> {
    state.loaded_accounts().flat_map(|(address, keys)| keys.map(|key| (*address, *key))).collect()
}

fn is_warm(state: &mut State<'_>, address: &Address, key: &U256) -> bool {
    state.storage_slot(address, *key).is_ok_and(|slot| slot.is_warm())
}

impl Both {
    pub fn new(watcher: Box<Watcher>, probe: Box<dyn Probe>) -> Self {
        let wanted = probe.inspector_config().steps();
        Self { watcher, probe, wanted, isolated: Default::default() }
    }
}

impl Inspector<T> for Both {
    fn inspector_config(&self) -> InspectorConfig {
        self.watcher.inspector_config().union(self.probe.inspector_config())
    }

    fn initialize_interp(&mut self, interp: &mut Interpreter<'_, '_, T>) {
        self.watcher.initialize_interp(interp);
    }

    #[inline]
    fn step(&mut self, interp: &mut Interpreter<'_, '_, T>) {
        self.watcher.step(interp);
        // The frame leaves its loop and comes back to this instruction, see `Watcher::low`. The
        // probe sees it then, and once.
        if interp.result() == Err(InstrStop::Reload) {
            return;
        }
        // The watcher may want more instructions than the probe asked for.
        if self.wanted.contains(interp.opcode()) {
            self.probe.step(interp);
        }
    }

    #[inline]
    fn step_end(&mut self, interp: &mut Interpreter<'_, '_, T>) {
        self.watcher.step_end(interp);
    }

    fn log(&mut self, log: &Log, evm: &mut Evm<'_, T>) {
        self.watcher.log(log, evm);
    }

    fn call(&mut self, interp: &mut Interpreter<'_, '_, T>, message: &mut Message<T>) -> Option<MessageResult<T>> {
        self.probe.call(interp, message);
        self.watcher.call(interp, message)
    }

    fn call_end(&mut self, interp: &mut Interpreter<'_, '_, T>, message: &Message<T>, result: &mut MessageResult<T>) {
        self.isolated.frame_ended(interp, message, result.stop);
        self.probe.call_end(interp, message, result);
        self.watcher.call_end(interp, message, result);
    }

    fn create(&mut self, interp: &mut Interpreter<'_, '_, T>, message: &mut Message<T>) -> Option<MessageResult<T>> {
        self.watcher.create(interp, message)
    }

    fn create_end(&mut self, interp: &mut Interpreter<'_, '_, T>, message: &Message<T>, result: &mut MessageResult<T>) {
        self.isolated.frame_ended(interp, message, result.stop);
        self.probe.create_end(interp, message, result);
        self.watcher.create_end(interp, message, result);
    }

    fn selfdestruct(&mut self, contract: &Address, target: &Address, value: &U256, evm: &mut Evm<'_, T>) {
        self.watcher.selfdestruct(contract, target, value, evm);
    }
}

/// What a call loaded of an account, also when it only read it or was reverted, see `Isolated`.
pub struct Loaded {
    pub address: Address,
    /// The account after the call. `None`: there is no such account.
    pub info: Option<AccountInfo>,
    /// The call created it.
    pub created: bool,
    /// Key, value before the call, value after it.
    pub slots: Vec<(U256, U256, U256)>,
}

/// A state of a machine that it can go back to: where it differs from the starting state.
pub struct Saved {
    patch: Arc<Patch>,
    written: Written,
}

impl Machine {
    /// Like `call`, but a copy of `probe` watches it and is given back, and `Done::loaded` is
    /// filled. Two more differences:
    ///
    /// The changes of a successful call are not kept yet: they wait for `keep` or `discard`.
    /// Meanwhile only calls with `ask` are allowed, and they see the state before that call.
    ///
    /// The probe comes back also when evm2 could not finish the call.
    pub fn call_probed<P: Probe + Clone>(
        &mut self,
        block: Block,
        tx: Tx,
        ask: bool,
        probe: &P,
    ) -> (Result<Done, Unsupported>, P) {
        assert!(ask || !self.waiting, "keep or discard the last call first");
        let after = self.waiting.then(|| {
            let mut before = self.evm.state_mut().clone_with(evm2::evm::Db::new(self.db.clone()));
            before.clear_transaction_state();
            std::mem::replace(self.evm.state_mut(), before)
        });

        let copy = || Some(Box::new(probe.clone()) as Box<dyn Probe>);
        let mut result = self.attempt(block, &tx, ask, &copy);
        if let Ok(done) = &mut result {
            done.loaded = loaded(self.evm.state_mut(), &self.isolated);
        }
        match &result {
            Ok(done) if !ask && done.stop.is_success() => self.waiting = true,
            _ => self.evm.state_mut().clear_transaction_state(),
        }
        if let Some(after) = after {
            *self.evm.state_mut() = after;
        }

        let probe: Box<dyn Any> = self.probe.take().expect("the call had a probe");
        (result, *probe.downcast().expect("it is a copy of `probe`"))
    }

    /// Keeps the changes of the last `call_probed`, if there are any.
    pub fn keep(&mut self) {
        if std::mem::take(&mut self.waiting) {
            self.commit();
            self.evm.state_mut().clear_transaction_state();
        }
    }

    /// The same for a caller who does not ask what changed.
    pub fn keep_unread(&mut self) {
        if std::mem::take(&mut self.waiting) {
            self.changes.clear();
            self.commit_unread();
            self.evm.state_mut().clear_transaction_state();
        }
    }

    /// Drops them.
    pub fn discard(&mut self) {
        self.waiting = false;
        self.evm.state_mut().clear_transaction_state();
    }

    /// From now on it notes what is written, so that `save` can be used. Only right after `reset`
    /// to the starting state itself.
    pub fn track(&mut self) {
        assert!(self.db.patch.0.is_empty(), "the state is not the starting state");
        self.written = Some(Written::default());
    }

    /// The state between two calls.
    pub fn save(&mut self) -> Saved {
        const READ: &str = "it was written";
        assert!(!self.waiting, "keep or discard the last call first");
        let written = self.written.clone().expect("track comes first");
        let was_nothing = |address: &Address| {
            // setUp can write to the slots of an address without code
            let empty = |account: &Account| account.storage.is_empty() && account.info.as_ref().is_none_or(|info| info.is_empty());
            let known = self.base.accounts.get(address).map(empty);
            known.or_else(|| self.base.learned.read().unwrap().accounts.get(address).map(empty)).unwrap_or(true)
        };
        let state = self.evm.state_mut();
        let patch = written.iter().map(|(address, keys)| {
            let mut info = state.account_info_untracked(address).expect(READ);
            // The state keeps the codes elsewhere, and `Db` has to have them with the account.
            if let Some(info) = &mut info {
                info.code = Some(state.account(address).expect(READ).load_code().expect(READ));
            }
            let storage = keys.iter().map(|key| (*key, state.read_committed_storage(address, key).expect(READ))).collect();
            // The other slots of an account that was nothing before are zero.
            (*address, Account { info, storage, complete: was_nothing(address) })
        });
        let patch = Arc::new(Patch(patch.collect()));
        state.clear_transaction_state();
        Saved { patch, written }
    }

    /// Goes back to a state that this machine saved.
    pub fn restore(&mut self, saved: &Saved) {
        self.discard();
        self.uses += 1;
        self.db.patch = saved.patch.clone();
        self.evm.set_database(evm2::evm::Db::new(self.db.clone()));
        self.written = Some(saved.written.clone());
    }

    /// Whether there is an account between two calls.
    pub fn has(&mut self, address: &Address) -> Result<bool, Unsupported> {
        let info = self.evm.state_mut().account_info_untracked(address);
        let info = info.map_err(|_| Unsupported::Account(*address))?;
        // Without a live chain an address that nobody knows has an empty account.
        Ok(info.is_some_and(|info| !info.is_empty()) || self.base.accounts.contains_key(address))
    }

    /// The balance of an account between two calls.
    pub fn balance(&mut self, address: &Address) -> Result<U256, Unsupported> {
        let info = self.evm.state_mut().account_info_untracked(address);
        Ok(info.map_err(|_| Unsupported::Account(*address))?.map_or(U256::ZERO, |info| info.balance))
    }
}

fn loaded(state: &mut State<'_>, isolated: &Isolated) -> Vec<Loaded> {
    const LOADED: &str = "the call loaded it";
    let keys: Vec<(Address, Vec<U256>)> =
        state.loaded_accounts().map(|(address, keys)| (*address, keys.copied().collect())).collect();
    keys.into_iter()
        .map(|(address, mut keys)| {
            keys.retain(|key| !isolated.misses(state, address, *key));
            let account = state.account(&address).expect(LOADED);
            let (created, info) = (account.is_created(), account.get().cloned());
            drop(account);
            let slot = |key| {
                let before = state.read_committed_storage(&address, &key).expect(LOADED);
                (key, before, state.get_storage(&address, &key).expect(LOADED))
            };
            Loaded { address, info, created, slots: keys.into_iter().map(slot).collect() }
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    const COUNTER: Address = Address::repeat_byte(0xaa);

    /// Counts the instructions `SSTORE`.
    #[derive(Clone, Default)]
    struct Writes(usize);
    impl Inspector<T> for Writes {
        fn inspector_config(&self) -> InspectorConfig {
            InspectorConfig::new().with_steps(OpcodeSet::from_iter([op::SSTORE]))
        }
        fn step(&mut self, _: &mut Interpreter<'_, '_, T>) {
            self.0 += 1;
        }
    }

    fn block() -> Block {
        Block { gas_limit: U256::MAX, ..Default::default() }
    }

    fn tx() -> Tx {
        let (sender, input) = (Address::repeat_byte(1), Bytes::new());
        Tx { sender, target: COUNTER, input, value: U256::ZERO, gas: 1 << 30, gas_price: U256::ZERO }
    }

    fn counter(code: &[u8]) -> Machine {
        let info = AccountInfo::default().with_code(Bytecode::new_legacy(Bytes::copy_from_slice(code)));
        let mut base = Base::default();
        base.accounts.insert(COUNTER, Account { info: Some(info), complete: true, ..Default::default() });
        Machine::new(Arc::new(base))
    }

    /// Slot 0, as an answer that keeps nothing: `slot0 += 1; return slot0`, and the writes seen.
    fn next(machine: &mut Machine) -> (U256, usize) {
        let (done, writes) = machine.call_probed(block(), tx(), true, &Writes::default());
        (U256::from_be_slice(&done.unwrap().output), writes.0)
    }

    /// Counts the instructions `JUMPDEST`.
    #[derive(Clone, Default)]
    struct Rounds(usize);
    impl Inspector<T> for Rounds {
        fn inspector_config(&self) -> InspectorConfig {
            InspectorConfig::new().with_steps(OpcodeSet::from_iter([op::JUMPDEST]))
        }
        fn step(&mut self, _: &mut Interpreter<'_, '_, T>) {
            self.0 += 1;
        }
    }

    /// The watcher sends a frame with little gas out of its loop and back to the same instruction.
    #[test]
    fn a_probe_sees_an_instruction_once_when_the_gas_runs_low() {
        // Rounds of JUMPDEST, PUSH0, JUMP cost 11 gas each. The hook also comes when the gas is gone.
        let mut machine = counter(&[0x5b, 0x5f, 0x56]);
        for gas in [LOW_GAS - 1, LOW_GAS + 1, 2 * LOW_GAS, 5 * LOW_GAS] {
            let (result, rounds) = machine.call_probed(block(), Tx { gas, ..tx() }, false, &Rounds::default());
            assert!(matches!(result, Err(Unsupported::Stopped(_))));
            assert_eq!(rounds.0 as u64, gas / 11 + 1, "gas {gas}");
        }
    }

    #[test]
    fn changes_wait_until_they_are_kept() {
        // PUSH1 1, PUSH0, SLOAD, ADD, DUP1, PUSH0, SSTORE, PUSH0, MSTORE, PUSH1 32, PUSH0, RETURN
        let code = [0x60, 1, 0x5f, 0x54, 0x01, 0x80, 0x5f, 0x55, 0x5f, 0x52, 0x60, 32, 0x5f, 0xf3];
        let mut machine = counter(&code);
        machine.track();

        assert_eq!(next(&mut machine), (U256::from(1), 1));
        let (done, writes) = machine.call_probed(block(), tx(), false, &Writes::default());
        assert_eq!(writes.0, 1);
        let loaded = done.unwrap().loaded;
        let counter = loaded.iter().find(|account| account.address == COUNTER).unwrap();
        assert_eq!(counter.slots, [(U256::ZERO, U256::ZERO, U256::from(1))]);
        assert!(!counter.created);

        // The call waits: others do not see it.
        assert_eq!(next(&mut machine), (U256::from(1), 1));
        assert_eq!(next(&mut machine), (U256::from(1), 1));
        machine.keep();
        assert_eq!(next(&mut machine), (U256::from(2), 1));

        machine.call_probed(block(), tx(), false, &Writes::default()).0.unwrap();
        machine.discard();
        assert_eq!(next(&mut machine), (U256::from(2), 1));
        assert_eq!(U256::from_be_slice(&machine.call(block(), tx(), false).unwrap().output), U256::from(2));
        assert_eq!(next(&mut machine), (U256::from(3), 1));

        let saved = machine.save();
        machine.call(block(), tx(), false).unwrap();
        machine.reset(Patch::default());
        assert_eq!(next(&mut machine), (U256::from(1), 1));
        for _ in 0..2 {
            machine.restore(&saved);
            assert_eq!(next(&mut machine), (U256::from(3), 1));
            machine.call(block(), tx(), false).unwrap();
        }
    }

    #[test]
    fn slots_that_only_reverted_frames_read_are_missing_as_in_foundry() {
        let reader = Address::with_last_byte(0xa1);
        let middle = Address::with_last_byte(0xa2);
        // Reads slot 1. Reverts without calldata.
        let reads = [op::PUSH1, 1, op::SLOAD, op::POP, op::CALLDATASIZE, op::PUSH1, 11, op::JUMPI, op::PUSH0, op::PUSH0, op::REVERT, op::JUMPDEST, op::STOP];
        let call = |kind: u8, to: u8, input: u8| {
            let mut code = vec![op::PUSH0, op::PUSH0, op::PUSH1, input, op::PUSH0];
            code.extend((kind == op::CALL).then_some(op::PUSH0));
            code.extend([op::PUSH1, to, op::GAS, kind, op::POP]);
            code
        };
        let nested = [&[op::PUSH1, 2, op::SLOAD, op::POP][..], &call(op::CALL, 0xa1, 0)].concat();
        // The slots that are known after a call of this code.
        let known = |code: &[u8]| {
            let mut base = Base::default();
            for (address, code) in [(COUNTER, code), (reader, &reads), (middle, &nested)] {
                let info = AccountInfo::default().with_code(Bytecode::new_legacy(Bytes::copy_from_slice(code)));
                base.accounts.insert(address, Account { info: Some(info), complete: true, ..Default::default() });
            }
            let (done, _) = Machine::new(Arc::new(base)).call_probed(block(), tx(), false, &Writes::default());
            let loaded = done.unwrap().loaded;
            let slots = loaded.iter().flat_map(|account| account.slots.iter().map(|slot| (account.address, slot.0.to::<u8>())));
            let mut slots: Vec<_> = slots.collect();
            slots.sort();
            slots
        };
        assert_eq!(known(&call(op::CALL, 0xa1, 0)), []);
        assert_eq!(known(&call(op::CALL, 0xa1, 1)), [(reader, 1)]);
        assert_eq!(known(&call(op::CALL, 0xa2, 0)), [(middle, 2)]);
        // Another frame read it as well, before or after.
        assert_eq!(known(&[call(op::CALL, 0xa1, 0), call(op::CALL, 0xa1, 1)].concat()), [(reader, 1)]);
        assert_eq!(known(&[call(op::CALL, 0xa1, 1), call(op::CALL, 0xa1, 0)].concat()), [(reader, 1)]);
        // Foundry runs these inside the transaction of the called contract.
        assert_eq!(known(&call(op::STATICCALL, 0xa1, 0)), [(reader, 1)]);
        assert_eq!(known(&call(op::DELEGATECALL, 0xa1, 0)), [(COUNTER, 1)]);
        assert_eq!(known(&[call(op::STATICCALL, 0xa1, 0), call(op::CALL, 0xa1, 0)].concat()), [(reader, 1)]);
    }

    /// The first call creates a contract that has 7 in its slot 0, later ones return what that says.
    #[test]
    fn a_saved_state_has_the_contracts_that_were_created() {
        // PUSH0, SLOAD, DUP1, PUSH1 38, JUMPI,
        // PUSH20 (PUSH1 7, PUSH0, SSTORE, PUSH8 (return slot 0), PUSH0, MSTORE, PUSH1 8, PUSH1 24, RETURN),
        // PUSH0, MSTORE, PUSH1 20, PUSH1 12, PUSH0, CREATE, PUSH0, SSTORE, STOP,
        // JUMPDEST, PUSH1 32, PUSH0, PUSH0, PUSH0, DUP5, GAS, STATICCALL, POP, PUSH1 32, PUSH0, RETURN
        let code = alloy_primitives::hex!(
            "5f548060265773" "60075f55675f545f5260205ff35f5260086018f3" "5f526014600c5ff05f5500"
            "5b60205f5f5f845afa5060205ff3"
        );
        let mut machine = counter(&code);
        machine.track();
        machine.call(block(), tx(), false).unwrap();
        let saved = machine.save();
        machine.reset(Patch::default());
        assert!(machine.call(block(), tx(), true).unwrap().output.is_empty());
        for _ in 0..2 {
            machine.restore(&saved);
            assert_eq!(U256::from_be_slice(&machine.call(block(), tx(), false).unwrap().output), U256::from(7));
            // and from a state that was restored
            let again = machine.save();
            machine.restore(&again);
            assert_eq!(U256::from_be_slice(&machine.call(block(), tx(), false).unwrap().output), U256::from(7));
        }
    }

    /// The call sends 1 wei to an address that has no code, but a slot.
    #[test]
    fn a_saved_state_has_the_slots_of_an_address_without_code() {
        const PLAIN: Address = Address::repeat_byte(0xbb);
        let code = [&[op::PUSH0, op::PUSH0, op::PUSH0, op::PUSH0, op::PUSH1, 1, op::PUSH20][..], &PLAIN[..], &[op::GAS, op::CALL, op::STOP]].concat();
        let info = AccountInfo::default().with_code(Bytecode::new_legacy(code.into())).with_balance(U256::ONE);
        let mut base = Base::default();
        base.accounts.insert(COUNTER, Account { info: Some(info), complete: true, ..Default::default() });
        let storage = std::iter::once((U256::from(5), U256::from(9))).collect();
        base.accounts.insert(PLAIN, Account { info: Some(AccountInfo::default()), storage, complete: true });
        let mut machine = Machine::new(Arc::new(base));
        machine.track();
        machine.call(block(), tx(), false).unwrap();
        let saved = machine.save();
        machine.restore(&saved);
        assert_eq!(machine.balance(&PLAIN).ok(), Some(U256::ONE));
        let slot = |machine: &mut Machine, key: u64| machine.evm.state_mut().read_committed_storage(&PLAIN, &U256::from(key)).ok();
        assert_eq!((slot(&mut machine, 5), slot(&mut machine, 6)), (Some(U256::from(9)), Some(U256::ZERO)));
    }
}
