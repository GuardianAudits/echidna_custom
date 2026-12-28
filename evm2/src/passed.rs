//! Skips checks that would repeat their last one, as Foundry does:
//! crates/evm/evm/src/executors/invariant/passed.rs and `has_original_values`,
//! crates/evm/core/src/backend/mod.rs:496-525.
//!
//! Nothing of a check stays, so it gives the same answer as before unless something that it depends
//! on changed. `PassedChecks` keeps what each check loaded and compares it with the state as it is
//! now, whichever way that came about.
use crate::{Block, Machine};
use alloy_primitives::{Address, Bytes, U256};
use evm2::evm::AccountInfo;
use std::collections::HashMap;

#[derive(Default)]
pub(crate) struct PassedChecks {
    inputs: Inputs,
    /// The last check with each calldata, if it returned.
    checks: HashMap<Bytes, PassedCheck>,
    #[cfg(test)]
    skipped: usize,
}

/// What a check depends on besides its calldata and what it loads.
#[derive(Clone, Copy, Default, PartialEq)]
pub(crate) struct Inputs {
    pub block: Block,
    pub sender: Address,
    pub target: Address,
    pub gas: u64,
    pub gas_price: U256,
}

struct PassedCheck {
    loaded: Vec<LoadedAccount>,
    answer: Vec<u64>,
}

/// An account that a check loaded, with its values before the check.
struct LoadedAccount {
    address: Address,
    info: Option<AccountInfo>,
    slots: Vec<(U256, U256)>,
}

impl PassedChecks {
    /// Prepares for checks with `inputs`, and forgets those that had others.
    pub fn start(&mut self, inputs: Inputs) {
        if self.inputs != inputs {
            self.checks.clear();
            self.inputs = inputs;
        }
    }

    /// The answer of the last check with this calldata, if the check would repeat it.
    pub fn repeated(&mut self, machine: &mut Machine, calldata: &Bytes) -> Option<&[u64]> {
        let last = self.checks.get(calldata)?;
        if !last.loaded.iter().all(|account| account.is_unchanged(machine)) {
            return None;
        }
        #[cfg(test)]
        {
            self.skipped += 1;
        }
        Some(&last.answer)
    }

    /// Notes the answer of a check that just ran. `loaded`: the keys of what it loaded, or `None`
    /// if it cannot be skipped the next time.
    pub fn record(
        &mut self,
        machine: &mut Machine,
        calldata: Bytes,
        loaded: Option<Vec<(Address, Vec<U256>)>>,
        answer: &[u64],
    ) {
        let read = |(address, keys)| LoadedAccount::read(machine, address, keys);
        match loaded.and_then(|loaded| loaded.into_iter().map(read).collect()) {
            Some(loaded) => {
                self.checks.insert(calldata, PassedCheck { loaded, answer: answer.to_vec() });
            }
            None => {
                self.checks.remove(&calldata);
            }
        }
    }
}

impl LoadedAccount {
    /// The values between two calls. `None`: one of them is not known.
    fn read(machine: &mut Machine, address: Address, keys: Vec<U256>) -> Option<Self> {
        let state = machine.evm.state_mut();
        let info = state.account_info_untracked(&address).ok()?;
        let read = |key| Some((key, state.read_committed_storage(&address, &key).ok()?));
        Some(Self { address, info, slots: keys.into_iter().map(read).collect::<Option<_>>()? })
    }

    fn is_unchanged(&self, machine: &mut Machine) -> bool {
        let state = machine.evm.state_mut();
        let Ok(info) = state.account_info_untracked(&self.address) else { return false };
        same_info(self.info.as_ref(), info.as_ref())
            && self.slots.iter().all(|(key, value)| {
                state.read_committed_storage(&self.address, key).is_ok_and(|now| now == *value)
            })
    }
}

/// Nonces make no difference to a check that creates no contract, except that an account with the
/// nonce 0 can be an empty one.
fn same_info(before: Option<&AccountInfo>, now: Option<&AccountInfo>) -> bool {
    match (before, now) {
        (Some(before), Some(now)) => {
            before.balance == now.balance
                && before.code_hash == now.code_hash
                && (before.nonce == now.nonce || before.nonce > 0 && now.nonce > 0)
        }
        (before, now) => before.is_none() && now.is_none(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{Account, Base, Tx, check::evm2_machine_check, ffi::*};
    use alloy_primitives::hex;
    use evm2::bytecode::Bytecode;
    use std::sync::Arc;

    const SENDER: Address = Address::repeat_byte(0x11);
    /// Has the checks.
    const TARGET: Address = Address::repeat_byte(0x22);
    /// `READ` calls it. It loads its slot 0 and reverts with the value. With calldata it writes the
    /// first word into the slot instead.
    const CALLED: Address = Address::repeat_byte(0x33);
    /// `READ` loads its balance.
    const FUNDED: Address = Address::repeat_byte(0x44);

    /// Returns what `CALLED` reverted with, and the balance of `FUNDED`.
    const READ: &[u8] = &[0];
    /// Creates a contract and returns its address.
    const CREATE: &[u8] = &[1];
    /// Reverts.
    const REVERT: &[u8] = &[2];
    /// Fails to create a contract. Only the nonce changes.
    const FAIL: &[u8] = &[3];

    fn machine() -> Machine {
        // Jumps to `create`, `revert` or `fail` for the calldata 1, 2 or 3, otherwise goes on to `read`.
        let read = hex!(
            "60205f5f5f7333333333333333333333333333333333333333335afa50"
            "73444444444444444444444444444444444444444431602052"
            "60405ff3"
        );
        let mut target = hex!("5f3560f81c8060011460005780600214600057600314600057").to_vec();
        let create = (target.len() + read.len()) as u8;
        (target[10], target[17], target[23]) = (create, create + 11, create + 15);
        target.extend(read);
        target.extend(hex!("5b5f5f5ff05f5260205ff3"));
        target.extend(hex!("5b5f5ffd"));
        target.extend(hex!("5b60fd5f5360015f5ff000"));
        let called = hex!("36600c575f545f5260205ffd5b5f355f5500").to_vec();

        let mut base = Base::default();
        for (address, code) in [(TARGET, target), (CALLED, called), (FUNDED, vec![0])] {
            let info = AccountInfo::default().with_nonce(1).with_code(Bytecode::new_legacy(code.into()));
            base.accounts.insert(address, Account { info: Some(info), complete: true, ..Default::default() });
        }
        Machine::new(Arc::new(base))
    }

    fn block(time: u64) -> Block {
        Block { timestamp: U256::from(time), gas_limit: U256::MAX, ..Default::default() }
    }

    fn call(machine: &mut Machine, target: Address, input: &[u8], value: u64) {
        let (input, value) = (Bytes::copy_from_slice(input), U256::from(value));
        let tx = Tx { sender: SENDER, target, input, value, gas: 1 << 24, gas_price: U256::ZERO };
        assert!(machine.call(block(5), tx, false).unwrap().stop.is_success());
    }

    fn set(machine: &mut Machine, value: u64) {
        call(machine, CALLED, &U256::from(value).to_be_bytes::<32>(), 0);
    }

    /// Makes one check. Gives how it ended, the first word of its output, and whether it was skipped.
    fn check(machine: &mut Machine, calldata: &[u8], time: u64) -> (u64, U256, bool) {
        let mut input = Writer::default();
        for number in [0, time, 0, 0, 0, 1 << 40] {
            input.word(&U256::from(number));
        }
        input.address(&SENDER);
        input.address(&TARGET);
        input.u64(1 << 24);
        input.word(&U256::ZERO);
        input.u64(1);
        input.bytes(calldata);
        let before = machine.passed.skipped;
        let mut len = 0;
        let words = unsafe { evm2_machine_check(machine, input.0.as_ptr(), input.0.len(), &mut len) };
        let mut answer = unsafe { reader(words, len) };
        assert_eq!((answer.u64(), answer.u64()), (0, 1));
        let (ended, output) = (answer.u64(), answer.bytes());
        let first = output.get(..32).map(U256::from_be_slice).unwrap_or_default();
        unsafe { evm2_free(words, len) };
        (ended, first, machine.passed.skipped > before)
    }

    #[test]
    fn a_check_is_skipped_until_something_that_it_loads_changes() {
        let machine = &mut machine();
        machine.track();
        assert_eq!(check(machine, READ, 5), (0, U256::ZERO, false));
        assert_eq!(check(machine, READ, 5), (0, U256::ZERO, true));
        // It reads this slot only through another contract, in a frame that reverts.
        set(machine, 7);
        assert_eq!(check(machine, READ, 5), (0, U256::from(7), false));
        assert_eq!(check(machine, READ, 5), (0, U256::from(7), true));
        call(machine, FUNDED, &[], 1);
        assert_eq!(check(machine, READ, 5), (0, U256::from(7), false));
        // The same values again, another way.
        let saved = machine.save();
        set(machine, 8);
        machine.restore(&saved);
        assert_eq!(check(machine, READ, 5), (0, U256::from(7), true));
        // Another time, and a reset.
        assert_eq!(check(machine, READ, 6), (0, U256::from(7), false));
        machine.reset(Default::default());
        assert_eq!(check(machine, READ, 6), (0, U256::ZERO, false));
    }

    #[test]
    fn only_a_check_that_creates_a_contract_depends_on_nonces() {
        let machine = &mut machine();
        check(machine, READ, 5);
        let (_, first, _) = check(machine, CREATE, 5);
        call(machine, TARGET, FAIL, 0);
        assert!(check(machine, READ, 5).2);
        let (_, second, skipped) = check(machine, CREATE, 5);
        assert!(!skipped && first != second);
    }

    #[test]
    fn a_check_that_reverts_is_made_again() {
        let machine = &mut machine();
        for _ in 0..2 {
            assert_eq!(check(machine, REVERT, 5), (1, U256::ZERO, false));
        }
    }
}
