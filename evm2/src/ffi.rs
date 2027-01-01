//! The C interface for Echidna. Everything is a list of 64-bit words: numbers
//! and addresses take four (lowest first), bytes a length and then their words.
//!
//! No panic leaves a C function, because that would end the process: each one has its whole body in
//! `ffi_guard`, and says what it answers in that case.
use crate::{Account, Base, Block, Change, Done, Machine, Patch, Tx, Unsupported, coverage::Ending};
use alloy_primitives::{Address, B256, Bytes, Log, U256};
use evm2::{bytecode::Bytecode, evm::AccountInfo, interpreter::InstrStop};
use std::{
    panic::{AssertUnwindSafe, catch_unwind},
    ptr,
    sync::{Arc, atomic::{AtomicBool, Ordering}},
};

pub(crate) struct Reader<'a>(&'a [u64]);

impl Reader<'_> {
    #[cfg(feature = "foundry")]
    pub(crate) fn is_empty(&self) -> bool {
        self.0.is_empty()
    }
    pub(crate) fn u64(&mut self) -> u64 {
        let (first, rest) = self.0.split_first().expect("short input");
        self.0 = rest;
        *first
    }
    /// How many things follow. Each of them has at least one word. So a wrong count panics, and does not
    /// ask for more memory than there is, which would end the process.
    pub(crate) fn count(&mut self) -> u64 {
        let count = self.u64();
        assert!(count <= self.0.len() as u64, "short input");
        count
    }
    pub(crate) fn word(&mut self) -> U256 {
        U256::from_limbs(std::array::from_fn(|_| self.u64()))
    }
    pub(crate) fn address(&mut self) -> Address {
        Address::from_word(B256::from(self.word()))
    }
    pub(crate) fn bytes(&mut self) -> Bytes {
        let len = self.u64() as usize;
        let (words, rest) = self.0.split_at(len.div_ceil(8));
        self.0 = rest;
        let mut out: Vec<u8> = words.iter().flat_map(|w| w.to_le_bytes()).collect();
        out.truncate(len);
        out.into()
    }
    /// flags: 1 exists, 2 code follows, 4 live contract, 8 slots replace all of the starting state
    fn account(&mut self, old: Option<&Account>) -> Account {
        let flags = self.u64();
        if flags & 1 == 0 {
            return Account { complete: true, ..Default::default() };
        }
        let mut info = AccountInfo::default().with_balance(self.word()).with_nonce(self.u64());
        if flags & 2 != 0 {
            let code = Bytecode::new_legacy(self.bytes());
            code.seed_hash(alloy_primitives::keccak256(code.original_byte_slice()));
            info = info.with_code(code);
        } else if let Some(old) = old.and_then(|account| account.info.as_ref()) {
            (info.code_hash, info.code) = (old.code_hash, old.code.clone());
        }
        let count = self.count();
        let storage = (0..count).map(|_| (self.word(), self.word())).collect();
        Account { info: Some(info), storage, complete: flags & 12 == 8 }
    }
}

#[derive(Default)]
pub(crate) struct Writer(pub(crate) Vec<u64>);

impl Writer {
    pub(crate) fn u64(&mut self, value: u64) {
        self.0.push(value)
    }
    pub(crate) fn word(&mut self, value: &U256) {
        self.0.extend(value.as_limbs())
    }
    pub(crate) fn address(&mut self, value: &Address) {
        self.word(&value.into_word().into())
    }
    pub(crate) fn bytes(&mut self, value: &[u8]) {
        self.u64(value.len() as u64);
        self.0.extend(value.chunks(8).map(|chunk| {
            let mut word = [0; 8];
            word[..chunk.len()].copy_from_slice(chunk);
            u64::from_le_bytes(word)
        }));
    }
}

pub(crate) unsafe fn reader<'a>(input: *const u64, len: usize) -> Reader<'a> {
    // The pointer may be null then, and a slice never is.
    if len == 0 {
        return Reader(&[]);
    }
    Reader(unsafe { std::slice::from_raw_parts(input, len) })
}

/// Runs the body of a C function. If it panics, `broke_off` gives the answer.
pub(crate) fn ffi_guard<R>(broke_off: impl FnOnce() -> R, body: impl FnOnce() -> R) -> R {
    catch_unwind(AssertUnwindSafe(body)).unwrap_or_else(|panic| {
        // What a panic carries may panic too when it is dropped.
        if let Err(another) = catch_unwind(AssertUnwindSafe(|| drop(panic))) {
            std::mem::forget(another);
        }
        broke_off()
    })
}

/// The same for a function that answers with a list, see `give`.
pub(crate) unsafe fn ffi_guard_with(
    out_len: *mut usize,
    broke_off: impl FnOnce() -> Vec<u64>,
    body: impl FnOnce() -> Vec<u64>,
) -> *mut u64 {
    ffi_guard(|| unsafe { give(broke_off(), out_len) }, || unsafe { give(body(), out_len) })
}

/// One thread works with a machine or a core as long as this lives. Two would be a mistake of the
/// caller: the second one gets nothing.
pub(crate) struct BusyGuard(Arc<AtomicBool>);

impl BusyGuard {
    pub(crate) fn try_acquire(busy: &Arc<AtomicBool>) -> Option<Self> {
        // Not `then_some`: a guard that is made and dropped would set the other thread's mark back.
        (!busy.swap(true, Ordering::Acquire)).then(|| Self(busy.clone()))
    }
}

impl Drop for BusyGuard {
    fn drop(&mut self) {
        self.0.store(false, Ordering::Release);
    }
}

/// Does `work` with a machine. Nothing, if there is no machine, another thread uses it, or it is dead.
unsafe fn with_machine<R>(machine: *mut Machine, work: impl FnOnce(&mut Machine) -> R) -> Option<R> {
    if machine.is_null() {
        return None;
    }
    let _busy = BusyGuard::try_acquire(unsafe { &(*machine).busy })?;
    let machine = unsafe { &mut *machine };
    (!machine.dead).then(|| work(machine))
}

/// The answer of `evm2_machine_call` and `evm2_machine_check`. It is a 4 and nothing else if evm2 broke
/// off, and the machine starts again from nothing then, or if `with_machine` does nothing.
pub(crate) unsafe fn answer_of(
    machine: *mut Machine,
    out_len: *mut usize,
    work: impl FnOnce(&mut Machine) -> Writer,
) -> *mut u64 {
    let broke_off = || vec![4];
    let work = |machine: &mut Machine| {
        catch_unwind(AssertUnwindSafe(|| work(machine).0)).unwrap_or_else(|_| {
            recover_or_kill(machine);
            broke_off()
        })
    };
    unsafe { ffi_guard_with(out_len, broke_off, || with_machine(machine, work).unwrap_or_else(broke_off)) }
}

/// Input: chain id, 1 with a live chain, count, then address and account each. Answer: null if the
/// input cannot be used. The other functions take that for a base too: then there is no machine.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_base_new(input: *const u64, len: usize) -> *const Base {
    ffi_guard(ptr::null, || {
        let mut input = unsafe { reader(input, len) };
        let mut base = Base::new(input.u64()).with_live(input.u64() != 0);
        for _ in 0..input.u64() {
            let address = input.address();
            let account = input.account(None);
            base.accounts.insert(address, account);
        }
        Arc::into_raw(Arc::new(base))
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_learn_slot(base: *const Base, input: *const u64) {
    ffi_guard(|| (), || {
        let Some(base) = (unsafe { base.as_ref() }) else { return };
        let mut input = unsafe { reader(input, 12) };
        // All of it is read before the lock is taken: a panic under the lock would spoil it for all workers.
        let (slot, value) = ((input.address(), input.word()), input.word());
        base.learned.write().unwrap().slots.insert(slot, value);
    })
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_learn_account(base: *const Base, input: *const u64, len: usize) {
    ffi_guard(|| (), || {
        let Some(base) = (unsafe { base.as_ref() }) else { return };
        let mut input = unsafe { reader(input, len) };
        let (address, account) = (input.address(), input.account(None));
        base.learned.write().unwrap().accounts.insert(address, account);
    })
}

/// Null if it cannot be made. The other functions take that for a machine too: it has no answers, and
/// hevm runs the calls.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_machine_new(base: *const Base) -> *mut Machine {
    ffi_guard(ptr::null_mut, || {
        if base.is_null() {
            return ptr::null_mut();
        }
        let base = unsafe {
            Arc::increment_strong_count(base);
            Arc::from_raw(base)
        };
        Box::into_raw(Box::new(Machine::new(base)))
    })
}

/// Input: count, then address and account each; nothing for the starting state itself.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_machine_reset(machine: *mut Machine, input: *const u64, len: usize) {
    let reset = |machine: &mut Machine| {
        let mut patch = Patch::default();
        if len > 0 {
            let mut input = unsafe { reader(input, len) };
            for _ in 0..input.u64() {
                let address = input.address();
                let base = machine.base.clone();
                let learned = base.learned.read().unwrap();
                let old = base.accounts.get(&address).or_else(|| learned.accounts.get(&address));
                patch.0.insert(address, input.account(old));
            }
        }
        machine.reset(patch);
    };
    ffi_guard(|| (), || {
        let work = |machine: &mut Machine| {
            // The caller does not hear of a panic and takes this for the state of the machine from now on.
            // So the machine may not answer any more: each answer could be wrong.
            machine.dead = catch_unwind(AssertUnwindSafe(|| reset(machine))).is_err();
        };
        unsafe { with_machine(machine, work) };
    })
}

/// Runs a call. The answer belongs to the caller, who gives it back to `evm2_free`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_machine_call(
    machine: *mut Machine,
    input: *const u64,
    len: usize,
    out_len: *mut usize,
) -> *mut u64 {
    unsafe { answer_of(machine, out_len, |machine| call(machine, reader(input, len))) }
}

/// Nothing of a machine that broke off in the middle can be trusted. It starts again from nothing,
/// but what is new to its kind it is still asked for. Its watcher may be gone, so what stays is read
/// from the machine itself.
pub(crate) fn replace(machine: &mut Machine) {
    let mut fresh = Machine::new(machine.base.clone());
    fresh.uses = machine.uses + 1;
    fresh.generation = machine.generation + 1;
    fresh.seen().generation = fresh.generation;
    fresh.history = machine.history.take();
    // Whoever uses the machine now still does afterwards.
    fresh.busy = machine.busy.clone();
    if machine.counting {
        fresh.count();
    }
    *machine = fresh;
}

/// `replace` after a panic. If that panics too, the machine is dead and nothing runs on it any more.
pub(crate) fn recover_or_kill(machine: &mut Machine) {
    if !machine.dead && catch_unwind(AssertUnwindSafe(|| replace(machine))).is_err() {
        machine.dead = true;
    }
}

/// Hands a list to the caller, who gives it back to `evm2_free`.
pub(crate) unsafe fn give(out: Vec<u64>, out_len: *mut usize) -> *mut u64 {
    let out = out.into_boxed_slice();
    unsafe { *out_len = out.len() };
    Box::into_raw(out).cast()
}

/// From now on the machine counts how often each instruction runs.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_machine_count(machine: *mut Machine) {
    ffi_guard(|| (), || {
        unsafe { with_machine(machine, |machine| machine.count()) };
    })
}

/// From now on the machine says for each call whether it is new to the
/// workers of this kind, by Medusa's rule.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_machine_judge(machine: *mut Machine, kind: u64) {
    ffi_guard(|| (), || {
        unsafe { with_machine(machine, |machine| machine.judge(kind)) };
    })
}

/// From now on the machine says for each call whether it is new to the calls
/// after this one, by Medusa's rule. Nothing else is compared with them.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_machine_judge_alone(machine: *mut Machine) {
    ffi_guard(|| (), || {
        unsafe { with_machine(machine, |machine| machine.judge_alone()) };
    })
}

/// The counts since the last time, see `Seen::take_counts`. The answer belongs to the caller.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_machine_counts(machine: *mut Machine, out_len: *mut usize) -> *mut u64 {
    // This also runs at the end of a campaign and must not take the reports down.
    let none = || vec![0, 0];
    let counts = || unsafe { with_machine(machine, |machine| machine.take_counts()) };
    unsafe { ffi_guard_with(out_len, none, || counts().unwrap_or_else(none)) }
}

/// Two numbers of codes are one contract, deployed with other immutables: from now on its code has
/// the number `to`, with the coverage of both. Counts can still come with the number `unit` as well.
/// Only between calls and while no run of `evm2_core_runs` is open: such a run has the old number.
/// Codes that differ in more than operands, and creation codes, stay two; the answer is 0 then.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_machine_same_code(machine: *mut Machine, unit: u64, to: u64) -> u64 {
    ffi_guard(|| 0, || {
        let (Ok(unit), Ok(to)) = (unit.try_into(), to.try_into()) else { return 0 };
        unsafe { with_machine(machine, |machine| machine.seen().same_code(unit, to)) }.unwrap_or(false) as u64
    })
}

/// Null is allowed.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_free(out: *mut u64, len: usize) {
    ffi_guard(|| (), || {
        if !out.is_null() {
            drop(unsafe { Box::from_raw(ptr::slice_from_raw_parts_mut(out, len)) });
        }
    })
}

fn call(machine: &mut Machine, input: Reader<'_>) -> Writer {
    let (block, tx, mode) = read_call(input);
    if mode == 1 {
        machine.forget(); // so that this call reports all it reaches
    }
    let ask = mode == 2;
    let done = match machine.call(block, tx, ask) {
        Ok(done) => done,
        Err(why) => return not_done(why),
    };
    let mut out = Writer::default();
    write_result(&mut out, machine, &done);
    if !ask {
        write_coverage(&mut out, machine);
        write_end(&mut out, machine, &done);
    }
    out
}

pub(crate) fn read_block(input: &mut Reader<'_>) -> Block {
    Block {
        number: input.word(),
        timestamp: input.word(),
        coinbase: input.address(),
        base_fee: input.word(),
        randao: input.word(),
        gas_limit: input.word(),
    }
}

/// The input of a call: block, call and mode.
pub(crate) fn read_call(mut input: Reader<'_>) -> (Block, Tx, u64) {
    let block = read_block(&mut input);
    let tx = Tx {
        sender: input.address(),
        target: input.address(),
        value: input.word(),
        gas: input.u64(),
        gas_price: input.word(),
        input: input.bytes(),
    };
    (block, tx, input.u64())
}

/// The answer to a call that evm2 did not finish.
pub(crate) fn not_done(why: Unsupported) -> Writer {
    let mut out = Writer::default();
    match why {
        Unsupported::Account(address) => {
            out.u64(1);
            out.address(&address);
        }
        Unsupported::Slot(address, key) => {
            out.u64(2);
            out.address(&address);
            out.word(&key);
        }
        other => {
            out.u64(3);
            out.bytes(other.to_string().as_bytes());
        }
    }
    out
}

pub(crate) fn write_logs(out: &mut Writer, logs: &[Log]) {
    out.u64(logs.len() as u64);
    for log in logs {
        out.address(&log.address);
        out.u64(log.data.topics().len() as u64);
        log.data.topics().iter().for_each(|topic| out.word(&(*topic).into()));
        out.bytes(&log.data.data);
    }
}

/// The first part of the answer to a finished call: how it ended, and its changes once they are kept.
pub(crate) fn write_result(out: &mut Writer, machine: &Machine, done: &Done) {
    out.u64(0);
    out.u64((done.stop == InstrStop::Revert) as u64);
    out.u64(done.gas_left);
    out.word(&done.number);
    out.word(&done.timestamp);
    out.bytes(&done.output);

    write_logs(out, &done.logs);

    write_changes(out, &machine.changes);
}

pub(crate) fn write_changes(out: &mut Writer, changes: &[Change]) {
    // flags: 1 code follows, 2 a new account, whose slots start from nothing
    out.u64(changes.len() as u64);
    for change in changes {
        out.address(&change.address);
        out.u64(change.new_code as u64 | (change.created as u64) << 1);
        out.word(&change.info.balance);
        out.u64(change.info.nonce);
        if change.new_code {
            out.bytes(change.info.code.as_ref().map_or(&[], |code| code.original_byte_slice()));
        }
        out.u64(change.slots.len() as u64);
        for (key, value) in &change.slots {
            out.word(key);
            out.word(value);
        }
    }
}

/// The second part: what is new in Echidna's coverage. It is gone from the machine then, and the next
/// run of a call would take it away.
pub(crate) fn write_coverage(out: &mut Writer, machine: &mut Machine) {
    let seen = machine.seen();
    let fresh = std::mem::take(&mut seen.unsent);
    out.u64(fresh.len() as u64);
    for unit in fresh {
        seen.units[unit as usize].sent = true;
        let code = &seen.units[unit as usize].code;
        out.u64(unit as u64);
        out.u64(code.creation as u64);
        out.bytes(&code.bytes);
    }
    // Blocks, and blocks up to the instruction where a frame stopped in them.
    out.u64((seen.blocks.len() + seen.parts.len()) as u64);
    let blocks = std::mem::take(&mut seen.blocks).into_iter().map(|(unit, block, depth)| (unit, block, depth, None));
    let parts = std::mem::take(&mut seen.parts).into_iter().map(|(unit, block, depth, at, _)| (unit, block, depth, Some(at)));
    for (unit, block, depth, at) in blocks.chain(parts) {
        let code = &seen.units[unit as usize].code;
        let mut block = code.blocks[block as usize];
        block.last = at.unwrap_or(block.last);
        out.u64(unit as u64);
        out.u64(depth as u64);
        out.u64(code.pcs(block).count() as u64);
        code.pcs(block).for_each(|pc| out.u64(pc as u64));
    }
    out.u64(seen.edges.len() as u64);
    for (unit, from, to) in std::mem::take(&mut seen.edges) {
        out.u64(unit as u64);
        out.u64(from as u64);
        out.u64(to as u64);
    }
}

pub(crate) fn ending(done: &Done) -> Ending {
    let is = |number: u64| done.output.len() == 32 && U256::from_be_slice(&done.output) == U256::from(number);
    match done.stop {
        InstrStop::Revert => Ending::Reverted,
        _ if is(1) => Ending::True,
        _ if is(0) => Ending::False,
        _ => Ending::Other,
    }
}

/// The last part. The next run of a call may begin the numbers of the codes again.
pub(crate) fn write_end(out: &mut Writer, machine: &mut Machine, done: &Done) {
    machine.seen().ended(done.last, ending(done));
    out.u64(done.last.0 as u64);
    out.u64(done.last.1 as u64);
    out.u64(done.new as u64);
    // 1: the numbers of the codes start again with the next call, 2: take the counts first
    out.u64(machine.seen().after_call());
}
