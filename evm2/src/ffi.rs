//! The C interface for Echidna. Everything is a list of 64-bit words: numbers
//! and addresses take four (lowest first), bytes a length and then their words.
//!
//! No panic leaves a C function, because that would end the process: each one has its whole body in
//! `ffi_guard`, and says what it answers in that case.
//!
//! How a call went is the first word of a list, or the only word that a function without a list
//! returns. `answers` has the numbers that mean the same everywhere.
use crate::{Account, Base, Block, Change, Done, Machine, Patch, Tx, Unsupported, coverage::Ending, read, write};
use alloy_primitives::{Address, B256, Bytes, Log, U256};
use evm2::{bytecode::Bytecode, evm::AccountInfo, interpreter::InstrStop};
use std::{
    io::{Write, stderr},
    panic::{AssertUnwindSafe, catch_unwind, set_hook, take_hook},
    ptr,
    sync::{Arc, Once, OnceLock, atomic::{AtomicBool, AtomicU64, Ordering}},
};

/// The version of the format of all these lists. `Echidna.Evm2.Protocol` has the same number, and
/// `evm2_base_new` refuses input of another one. Raise both with every change to the words of any function, and
/// the one in `tests/solidity/basic/evm2-wire-golden.txt`. The upper half of the 32 bits is a mark and stays: so
/// no version looks like a chain id or a count, as 1 would.
pub const WIRE_VERSION: u64 = 0xe200_0001;

/// `MISSING_ACCOUNT`, `MISSING_SLOT` and `REFUSED` are for functions that run a call. `evm2_machine_check` and
/// some functions of `cores.rs` give 1 to 4 a meaning of their own, each of them says what for.
/// `Echidna.Evm2.Protocol` has the same numbers.
pub(crate) mod answers {
    pub const DONE: u64 = 0;
    /// Only of functions that return one word: they panicked, or could not read their input.
    pub const FAILED: u64 = 1;
    /// An account of the live chain is not known. Its address follows.
    pub const MISSING_ACCOUNT: u64 = 1;
    /// A slot of the live chain is not known. Its address and key follow.
    pub const MISSING_SLOT: u64 = 2;
    /// evm2 does not do this call as hevm does. A text says why.
    pub const REFUSED: u64 = 3;
    /// evm2 panicked. The machine is a new one in the starting state.
    pub const REPLACED: u64 = 4;
    /// The Foundry core failed. A text says why.
    #[cfg(feature = "foundry")]
    pub const CORE_FAILED: u64 = 5;
    /// There is no machine, or it broke off and no new one could be made: nothing runs on it any more.
    pub const DEAD: u64 = 6;
    /// Another thread uses the machine or the core now. That is a mistake of the caller, and nothing was done.
    pub const BUSY: u64 = 7;
}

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

/// What came of it when something was to be done with a machine.
pub(crate) enum MachineAccess<R> {
    Ok(R),
    /// There is no machine.
    Null,
    /// Another thread uses it.
    Busy,
    Dead,
}

impl<R> MachineAccess<R> {
    /// The result, or the number in `answers` that says why there is none.
    pub(crate) fn or_code(self) -> Result<R, u64> {
        match self {
            Self::Ok(result) => Ok(result),
            Self::Null | Self::Dead => Err(answers::DEAD),
            Self::Busy => Err(answers::BUSY),
        }
    }
}

/// Does `work` with a machine, if there is one that can be used.
pub(crate) unsafe fn with_machine<R>(machine: *mut Machine, work: impl FnOnce(&mut Machine) -> R) -> MachineAccess<R> {
    if machine.is_null() {
        return MachineAccess::Null;
    }
    let Some(_busy) = BusyGuard::try_acquire(unsafe { &(*machine).busy }) else { return MachineAccess::Busy };
    let machine = unsafe { &mut *machine };
    if machine.dead { MachineAccess::Dead } else { MachineAccess::Ok(work(machine)) }
}

/// The answer of `evm2_machine_call` and `evm2_machine_check`. It is one word if evm2 broke off: 4 if the
/// machine starts again from nothing, 6 if it cannot. So it is without a machine that can be used, see
/// `MachineAccess::or_code`.
pub(crate) unsafe fn answer_of(
    machine: *mut Machine,
    out_len: *mut usize,
    work: impl FnOnce(&mut Machine) -> Writer,
) -> *mut u64 {
    let work = |machine: &mut Machine| {
        catch_unwind(AssertUnwindSafe(|| work(machine).0)).unwrap_or_else(|_| vec![recover_or_kill(machine)])
    };
    let body = || unsafe { with_machine(machine, work) }.or_code().unwrap_or_else(|code| vec![code]);
    unsafe { ffi_guard_with(out_len, || vec![answers::REPLACED], body) }
}

/// The answer of a function that does something with a machine and has no list to give: what `work` says,
/// or why it was not done.
unsafe fn status_of(machine: *mut Machine, work: impl FnOnce(&mut Machine) -> u64) -> u64 {
    ffi_guard(|| answers::FAILED, || unsafe { with_machine(machine, work) }.or_code().unwrap_or_else(|code| code))
}

/// The panics of this library until now.
static PANICS: AtomicU64 = AtomicU64::new(0);
/// What the first of them said, and where it was.
static FIRST_PANIC: OnceLock<String> = OnceLock::new();

/// Whether this panic is printed: the first one, and then at each power of ten.
fn is_printed(number: u64) -> bool {
    number > 0 && number == 10_u64.pow(number.ilog10())
}

/// A panic that is caught goes on with the next call, and a campaign makes thousands of calls each second.
/// So a mistake that always comes back must not fill the log: from now on few of them are printed.
/// Tests print all of theirs.
fn print_few_panics() {
    static ONCE: Once = Once::new();
    if cfg!(test) {
        return;
    }
    ONCE.call_once(|| {
        let print = take_hook();
        set_hook(Box::new(move |panic| {
            let number = PANICS.fetch_add(1, Ordering::Relaxed) + 1;
            if number == 1 {
                let _ = FIRST_PANIC.set(panic.to_string());
            }
            if !is_printed(number) {
                return;
            }
            print(panic);
            if number > 1 {
                // A panic in here would end the process, and `eprintln` panics if it cannot write.
                let first = FIRST_PANIC.get().map_or("", String::as_str);
                let _ = writeln!(stderr(), "evm2: {number} panics until now, few are printed. The first one: {first}");
            }
        }));
    });
}

/// The version of the format that this library was built with, see `WIRE_VERSION`. 0 if it broke off.
#[unsafe(no_mangle)]
pub extern "C" fn evm2_wire_version() -> u64 {
    ffi_guard(|| 0, || WIRE_VERSION)
}

/// Input: `WIRE_VERSION`, chain id, 1 with a live chain, count, then address and account each. Answer: null if
/// the version is another one or the input cannot be used. The other functions take that for a base too: then
/// there is no machine.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_base_new(input: *const u64, len: usize) -> *const Base {
    ffi_guard(ptr::null, || {
        print_few_panics();
        let mut input = unsafe { reader(input, len) };
        // The words behind another version may mean anything, so they are not read.
        if input.u64() != WIRE_VERSION {
            return ptr::null();
        }
        let mut base = Base::new(input.u64()).with_live(input.u64() != 0);
        for _ in 0..input.u64() {
            let address = input.address();
            let account = input.account(None);
            base.accounts.insert(address, account);
        }
        Arc::into_raw(Arc::new(base))
    })
}

/// Input: address, slot, value. Answer: 0, or 1 if it was not learned, or 6 if there is no base.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_learn_slot(base: *const Base, input: *const u64) -> u64 {
    ffi_guard(|| answers::FAILED, || {
        let Some(base) = (unsafe { base.as_ref() }) else { return answers::DEAD };
        let mut input = unsafe { reader(input, 12) };
        // All of it is read before the lock is taken, so input that cannot be read changes nothing.
        let (slot, value) = ((input.address(), input.word()), input.word());
        write(&base.learned).slots.insert(slot, value);
        answers::DONE
    })
}

/// Input: address, account. Answer: as for `evm2_learn_slot`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_learn_account(base: *const Base, input: *const u64, len: usize) -> u64 {
    ffi_guard(|| answers::FAILED, || {
        let Some(base) = (unsafe { base.as_ref() }) else { return answers::DEAD };
        let mut input = unsafe { reader(input, len) };
        let (address, account) = (input.address(), input.account(None));
        write(&base.learned).accounts.insert(address, account);
        answers::DONE
    })
}

/// Null if it cannot be made. The other functions take that for a machine too, a dead one.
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

/// Call it once, when nobody uses the machine any more. The pointer is of no use afterwards. Null is allowed.
/// If another thread uses it after all, it stays: its memory is lost, but that thread does not run on in
/// memory that is somebody else's.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_machine_free(machine: *mut Machine) {
    ffi_guard(|| (), || {
        if machine.is_null() {
            return;
        }
        // The guard has its own share of the mark, so it may outlive the machine.
        let Some(_busy) = BusyGuard::try_acquire(unsafe { &(*machine).busy }) else { return };
        drop(unsafe { Box::from_raw(machine) });
    })
}

/// Input: count, then address and account each; nothing for the starting state itself.
///
/// Answer: 0: the machine has that state. 4: evm2 panicked, or could not read the input, and the machine
/// starts again from nothing, so it is in the starting state. 6, 7: nothing was done, see `answers`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_machine_reset(machine: *mut Machine, input: *const u64, len: usize) -> u64 {
    let reset = |machine: &mut Machine| {
        let mut patch = Patch::default();
        if len > 0 {
            let mut input = unsafe { reader(input, len) };
            for _ in 0..input.u64() {
                let address = input.address();
                let base = machine.base.clone();
                let learned = read(&base.learned);
                let old = base.accounts.get(&address).or_else(|| learned.accounts.get(&address));
                patch.0.insert(address, input.account(old));
            }
        }
        machine.reset(patch);
    };
    let work = |machine: &mut Machine| match catch_unwind(AssertUnwindSafe(|| reset(machine))) {
        Ok(()) => answers::DONE,
        // It may have any state now.
        Err(_) => recover_or_kill(machine),
    };
    unsafe { status_of(machine, work) }
}

/// Runs a call. The answer belongs to the caller, who gives it back to `evm2_free`.
///
/// Its first word: 0, then the result, the changes and the coverage. 1, 2: an account or a slot of the live
/// chain is missing; learn it and call again. 3: evm2 does not do this, then why. 4: evm2 panicked, and the
/// machine starts again from nothing. 6: there is no machine or it is dead. 7: another thread uses it.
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
/// Gives the number in `answers` that says which of them it was.
pub(crate) fn recover_or_kill(machine: &mut Machine) -> u64 {
    if !machine.dead && catch_unwind(AssertUnwindSafe(|| replace(machine))).is_err() {
        machine.dead = true;
    }
    if machine.dead { answers::DEAD } else { answers::REPLACED }
}

/// Hands a list to the caller, who gives it back to `evm2_free`.
pub(crate) unsafe fn give(out: Vec<u64>, out_len: *mut usize) -> *mut u64 {
    let out = out.into_boxed_slice();
    unsafe { *out_len = out.len() };
    Box::into_raw(out).cast()
}

/// From now on the machine counts how often each instruction runs.
///
/// Answer: 0, or 1 if evm2 panicked and it may not count, or 6 or 7 and nothing was done, see `answers`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_machine_count(machine: *mut Machine) -> u64 {
    let work = |machine: &mut Machine| {
        machine.count();
        answers::DONE
    };
    unsafe { status_of(machine, work) }
}

/// From now on the machine says for each call whether it is new to the
/// workers of this kind, by Medusa's rule. Answer: as for `evm2_machine_count`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_machine_judge(machine: *mut Machine, kind: u64) -> u64 {
    let work = |machine: &mut Machine| {
        machine.judge(kind);
        answers::DONE
    };
    unsafe { status_of(machine, work) }
}

/// From now on the machine says for each call whether it is new to the calls
/// after this one, by Medusa's rule. Nothing else is compared with them.
/// Answer: as for `evm2_machine_count`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_machine_judge_alone(machine: *mut Machine) -> u64 {
    let work = |machine: &mut Machine| {
        machine.judge_alone();
        answers::DONE
    };
    unsafe { status_of(machine, work) }
}

/// The counts since the last time, see `Seen::take_counts`. The answer belongs to the caller. It has no
/// word that says how it went: without a machine that can be used there are no counts.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_machine_counts(machine: *mut Machine, out_len: *mut usize) -> *mut u64 {
    // This also runs at the end of a campaign and must not take the reports down.
    let none = || vec![0, 0];
    let counts = || unsafe { with_machine(machine, |machine| machine.take_counts()) };
    unsafe { ffi_guard_with(out_len, none, || counts().or_code().unwrap_or_else(|_| none())) }
}

/// Two numbers of codes are one contract, deployed with other immutables: from now on its code has
/// the number `to`, with the coverage of both. Counts can still come with the number `unit` as well.
/// Only between calls and while no run of `evm2_core_runs` is open: such a run has the old number.
/// Codes that differ in more than operands, and creation codes, stay two; the answer is 0 then.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_machine_same_code(machine: *mut Machine, unit: u64, to: u64) -> u64 {
    ffi_guard(|| 0, || {
        let (Ok(unit), Ok(to)) = (unit.try_into(), to.try_into()) else { return 0 };
        unsafe { with_machine(machine, |machine| machine.seen().same_code(unit, to)) }.or_code().unwrap_or(false) as u64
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

/// Whether a panic is caught in the program that this library was linked into: 1 if so. The program makes
/// that link, not Rust, and may leave out what a panic needs to unwind. Then it ends here.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_selftest() -> u64 {
    ffi_guard(|| 1, || panic!("evm2_selftest"))
}

/// Which global allocator this library was compiled with: 1 for mimalloc (static musl release builds),
/// 0 for the platform system allocator.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_allocator() -> u64 {
    ffi_guard(|| 0, || cfg!(all(target_env = "musl", feature = "musl-mimalloc")) as u64)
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
            out.u64(answers::MISSING_ACCOUNT);
            out.address(&address);
        }
        Unsupported::Slot(address, key) => {
            out.u64(answers::MISSING_SLOT);
            out.address(&address);
            out.word(&key);
        }
        other => {
            out.u64(answers::REFUSED);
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
    out.u64(answers::DONE);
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

#[cfg(test)]
mod tests {
    #[test]
    fn the_first_panic_is_printed_and_then_at_powers_of_ten() {
        let printed: Vec<_> = (0..=100_000).filter(|number| super::is_printed(*number)).collect();
        assert_eq!(printed, [1, 10, 100, 1_000, 10_000, 100_000]);
        assert!(!super::is_printed(u64::MAX));
    }

    #[test]
    fn allocator_and_selftest_report_build_configuration() {
        let expected = cfg!(all(target_env = "musl", feature = "musl-mimalloc")) as u64;
        assert_eq!(unsafe { super::evm2_allocator() }, expected);
        assert_eq!(unsafe { super::evm2_selftest() }, 1);
    }
}
