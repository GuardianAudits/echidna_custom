//! Checks after a call: questions to the state as it is now, of which nothing stays. One that would
//! repeat its last answer is not made again, see `passed.rs`.
use crate::{
    Block, Machine, Tx, Unsupported,
    ffi::{Reader, Writer, give, not_done, read_block, reader, replace, write_logs},
    passed::Inputs,
};
use alloy_primitives::{Address, U256};
use evm2::interpreter::InstrStop;
use std::{panic::{AssertUnwindSafe, catch_unwind}, sync::atomic::Ordering};

/// Makes some calls to one contract, each on the present state, and says how each one ended. No
/// write, coverage, count or mark of what is new stays, and no check sees what another one wrote.
///
/// Input: block, as `evm2_machine_call` takes it, with the time after the last call; sender, target,
/// gas, gas price; count, then the calldata of each check.
///
/// Answer, which belongs to the caller: 0 and the count, then for each check in the same order
/// - 0, output, events: it returned
/// - 1, output, events: it reverted
/// - 2, text: it stopped otherwise, for example without gas or at an invalid instruction
/// - 3 and the answer 1, 2 or 3 of `evm2_machine_call`: evm2 could not finish it. The caller gives
///   the account or slot that is missing and asks again, or runs it elsewhere.
///
/// Only a 4 and nothing else: evm2 broke off, as with `evm2_machine_call`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_machine_check(
    machine: *mut Machine,
    input: *const u64,
    len: usize,
    out_len: *mut usize,
) -> *mut u64 {
    let busy = unsafe { &(*machine).busy }.clone();
    assert!(!busy.swap(true, Ordering::Acquire), "evm2: two threads use one machine");
    let machine = unsafe { &mut *machine };
    let input = unsafe { reader(input, len) };
    let out = catch_unwind(AssertUnwindSafe(|| check(machine, input))).unwrap_or_else(|_| {
        replace(machine);
        Writer(vec![4])
    });
    busy.store(false, Ordering::Release);
    unsafe { give(out.0, out_len) }
}

pub(crate) fn check(machine: &mut Machine, mut input: Reader<'_>) -> Writer {
    let block = read_block(&mut input);
    let (sender, target, gas, gas_price) = (input.address(), input.address(), input.u64(), input.word());
    let mut passed = std::mem::take(&mut machine.passed);
    passed.start(Inputs { block, sender, target, gas, gas_price });

    let count = input.u64();
    let mut out = Writer(vec![0, count]);
    for _ in 0..count {
        let input = input.bytes();
        if let Some(answer) = passed.repeated(machine, &input) {
            out.0.extend(answer);
            continue;
        }
        let start = out.0.len();
        let tx = Tx { sender, target, gas, gas_price, input: input.clone(), value: Default::default() };
        let loaded = write_check(&mut out, machine, block, tx);
        passed.record(machine, input, loaded, &out.0[start..]);
    }
    machine.passed = passed;
    out
}

/// Gives the keys of what the check loaded if it returned and its answer depends on nothing else.
fn write_check(out: &mut Writer, machine: &mut Machine, block: Block, tx: Tx) -> Option<Vec<(Address, Vec<U256>)>> {
    assert!(!machine.waiting, "keep or discard the last call first");
    let result = machine.attempt(block, &tx, true, &|| None);
    let returned = result.as_ref().is_ok_and(|done| done.stop.is_success());
    let repeatable = returned && !machine.watcher().creates;
    let state = machine.evm.state_mut();
    let loaded = repeatable.then(|| state.loaded_accounts().map(|(a, keys)| (*a, keys.copied().collect())).collect());
    state.clear_transaction_state();
    match result {
        Ok(done) => {
            out.u64((done.stop == InstrStop::Revert) as u64);
            out.bytes(&done.output);
            write_logs(out, &done.logs);
        }
        Err(why @ Unsupported::Stopped(_)) => {
            out.u64(2);
            out.bytes(why.to_string().as_bytes());
        }
        Err(why) => {
            out.u64(3);
            out.0.extend(not_done(why).0);
        }
    }
    loaded
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{Account, Base, ffi::*};
    use alloy_primitives::{Bytes, hex};
    use evm2::{bytecode::Bytecode, evm::AccountInfo};
    use std::sync::Arc;

    const SENDER: Address = Address::repeat_byte(1);
    const TARGET: Address = Address::repeat_byte(2);

    /// The first byte of the calldata says where the contract goes on.
    const CODE: [&[u8]; 6] = [
        &hex!("5f3560f81c56"),
        &hex!("5b60015f5401805f555f5260205ff3"), // return ++slot0
        &hex!("5b425f5260205ffd"),               // revert with the time
        &hex!("5bfe"),                           // an invalid instruction
        &hex!("5b5fff"),                         // selfdestruct, which evm2 leaves to hevm
        &hex!("5b5f5fa0435f5260205ff3"),         // an event, return the block number
    ];
    const NEXT: u8 = 6;
    const REVERT: u8 = NEXT + 15;
    const INVALID: u8 = REVERT + 8;
    const UNSUPPORTED: u8 = INVALID + 2;
    const EVENT: u8 = UNSUPPORTED + 3;

    fn base(live: bool) -> Arc<Base> {
        let info = AccountInfo::default().with_code(Bytecode::new_legacy(CODE.concat().into()));
        let mut base = Base { live, ..Default::default() };
        base.accounts.insert(TARGET, Account { info: Some(info), complete: !live, ..Default::default() });
        Arc::new(base)
    }

    fn machine() -> Machine {
        let mut machine = Machine::new(base(false));
        machine.count();
        machine
    }

    fn answer(function: impl FnOnce(*mut usize) -> *mut u64) -> Vec<u64> {
        let mut len = 0;
        let out = function(&mut len);
        let words = unsafe { std::slice::from_raw_parts(out, len) }.to_vec();
        unsafe { evm2_free(out, len) };
        words
    }

    /// Block 7 at 700 seconds.
    fn block() -> Writer {
        let mut out = Writer::default();
        [7, 700, 0, 0, 0, 0].iter().for_each(|number| out.word(&U256::from(*number)));
        out.address(&SENDER);
        out.address(&TARGET);
        out
    }

    fn call(machine: &mut Machine, to: u8) -> Vec<u64> {
        let mut input = block();
        input.word(&U256::ZERO);
        input.u64(1_000_000);
        input.word(&U256::ZERO);
        input.bytes(&[to]);
        input.u64(0);
        answer(|len| unsafe { evm2_machine_call(machine, input.0.as_ptr(), input.0.len(), len) })
    }

    fn checks(machine: &mut Machine, checks: &[u8]) -> Vec<u64> {
        let mut input = block();
        input.u64(1_000_000);
        input.word(&U256::ZERO);
        input.u64(checks.len() as u64);
        checks.iter().for_each(|to| input.bytes(&[*to]));
        answer(|len| unsafe { evm2_machine_check(machine, input.0.as_ptr(), input.0.len(), len) })
    }

    #[test]
    fn says_of_each_check_how_it_ended() {
        let mut machine = machine();
        call(&mut machine, NEXT);
        let words = checks(&mut machine, &[NEXT, REVERT, INVALID, UNSUPPORTED, EVENT, NEXT]);
        let mut words = unsafe { reader(words.as_ptr(), words.len()) };
        let number = |words: &mut Reader<'_>| U256::from_be_slice(&words.bytes());
        let text = |words: &mut Reader<'_>| String::from_utf8(words.bytes().to_vec()).unwrap();

        assert_eq!((words.u64(), words.u64()), (0, 6));
        // It sees what the last call wrote.
        assert_eq!((words.u64(), number(&mut words), words.u64()), (0, U256::from(2), 0));
        assert_eq!((words.u64(), number(&mut words), words.u64()), (1, U256::from(700), 0));
        assert_eq!((words.u64(), text(&mut words)), (2, "Stopped(InvalidFEOpcode)".into()));
        assert_eq!((words.u64(), words.u64(), text(&mut words)), (3, 3, "SelfDestruct".into()));
        assert_eq!((words.u64(), number(&mut words), words.u64()), (0, U256::from(7), 1));
        assert_eq!((words.address(), words.u64(), words.bytes()), (TARGET, 0, Bytes::new()));
        // It does not see what the first check wrote.
        assert_eq!((words.u64(), number(&mut words), words.u64()), (0, U256::from(2), 0));
    }

    #[test]
    fn nothing_of_a_check_stays() {
        let (mut plain, mut checked) = (machine(), machine());
        // The checks reach each place before a call does.
        for to in [NEXT, REVERT, EVENT, NEXT, NEXT] {
            assert_eq!(call(&mut plain, to), call(&mut checked, to));
            checks(&mut checked, &[NEXT, REVERT, INVALID, UNSUPPORTED, EVENT]);
        }
        assert_eq!(plain.take_counts(), checked.take_counts());
    }
    /// Slot 0 of a live contract is not known at first. The answer says which slot is missing, the
    /// machine stays as it was, and the check can be made again.
    #[test]
    fn a_missing_slot_can_be_given_and_the_check_made_again() {
        let base = base(true);
        let mut machine = Machine::new(base.clone());
        let mut slot = Writer::default();
        slot.address(&TARGET);
        slot.word(&U256::ZERO);
        let missing = [&[0, 1, 3, 2][..], &slot.0].concat();
        assert_eq!(checks(&mut machine, &[NEXT]), missing);
        assert_eq!(checks(&mut machine, &[NEXT]), missing);

        slot.word(&U256::from(40));
        unsafe { evm2_learn_slot(Arc::as_ptr(&base), slot.0.as_ptr()) };
        let slot0 = |words: Vec<u64>| unsafe { reader(words[3..].as_ptr(), words.len() - 3) }.bytes()[31];
        assert_eq!(slot0(checks(&mut machine, &[NEXT])), 41);

        // The caller sets the slot to 50, as it does after a call that hevm made.
        let mut patch = Writer(vec![1]);
        patch.address(&TARGET);
        patch.u64(1 | 4);
        patch.word(&U256::ZERO);
        patch.0.extend([0, 1]);
        patch.word(&U256::ZERO);
        patch.word(&U256::from(50));
        unsafe { evm2_machine_reset(&mut machine, patch.0.as_ptr(), patch.0.len()) };
        assert_eq!(slot0(checks(&mut machine, &[NEXT])), 51);
    }
}
