//! A second observer for the calls of a machine, calls whose changes wait before they are kept, and
//! saved states.
//!
//! `Machine::call` uses nothing of this. Someone who wants to see more of a call than `Done` tells
//! gives an inspector to `Machine::call_probed`.

use super::*;
use std::any::Any;

/// Any inspector of evm2. The machine passes on `step`, `call`, `call_end` and `create_end`.
pub trait Probe: Inspector<T> + Any {}
impl<P: Inspector<T> + Any> Probe for P {}

/// The watcher of every call and a probe beside it. Only a call with a probe runs with this one, so
/// all others pay nothing for it.
pub(crate) struct Both {
    pub watcher: Box<Watcher>,
    pub probe: Box<dyn Probe>,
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
        if self.probe.inspector_config().steps().contains(interp.opcode()) {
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
        self.probe.call_end(interp, message, result);
        self.watcher.call_end(interp, message, result);
    }

    fn create(&mut self, interp: &mut Interpreter<'_, '_, T>, message: &mut Message<T>) -> Option<MessageResult<T>> {
        self.watcher.create(interp, message)
    }

    fn create_end(&mut self, interp: &mut Interpreter<'_, '_, T>, message: &Message<T>, result: &mut MessageResult<T>) {
        self.probe.create_end(interp, message, result);
        self.watcher.create_end(interp, message, result);
    }

    fn selfdestruct(&mut self, contract: &Address, target: &Address, value: &U256, evm: &mut Evm<'_, T>) {
        self.watcher.selfdestruct(contract, target, value, evm);
    }
}

/// What a call loaded of an account, also when it only read it or was reverted.
pub struct Loaded {
    pub address: Address,
    /// The account after the call. `None`: there is no such account.
    pub info: Option<AccountInfo>,
    /// The call created it.
    pub created: bool,
    /// Key, value before the call, value after it.
    pub slots: Vec<(U256, U256, U256)>,
}

/// A state of a machine that it can go back to.
pub struct Saved {
    state: evm2::evm::State<'static>,
    db: Db,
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
            done.loaded = loaded(self.evm.state_mut());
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

    /// Drops them.
    pub fn discard(&mut self) {
        self.waiting = false;
        self.evm.state_mut().clear_transaction_state();
    }

    /// A copy of the state between two calls.
    pub fn save(&mut self) -> Saved {
        assert!(!self.waiting, "keep or discard the last call first");
        let state = self.evm.state_mut().committed_copy(evm2::evm::Db::new(self.db.clone()));
        Saved { state, db: self.db.clone() }
    }

    /// Goes back to a state that this machine saved.
    pub fn restore(&mut self, saved: &Saved) {
        self.discard();
        self.db = saved.db.clone();
        *self.evm.state_mut() = saved.state.committed_copy(evm2::evm::Db::new(self.db.clone()));
    }

    /// The balance of an account between two calls.
    pub fn balance(&mut self, address: &Address) -> Result<U256, Unsupported> {
        let info = self.evm.state_mut().account_info_untracked(address);
        Ok(info.map_err(|_| Unsupported::Account(*address))?.map_or(U256::ZERO, |info| info.balance))
    }
}

fn loaded(state: &mut evm2::evm::State<'_>) -> Vec<Loaded> {
    const LOADED: &str = "the call loaded it";
    let keys: Vec<(Address, Vec<U256>)> =
        state.loaded_accounts().map(|(address, keys)| (*address, keys.copied().collect())).collect();
    keys.into_iter()
        .map(|(address, keys)| {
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
}
