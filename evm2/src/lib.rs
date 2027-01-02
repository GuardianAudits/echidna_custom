//! Runs Echidna's calls in evm2. State in, one call, state changes out.
#[cfg(all(target_env = "musl", feature = "musl-mimalloc"))]
#[global_allocator]
static GLOBAL: mimalloc::MiMalloc = mimalloc::MiMalloc;

pub mod cheats;
mod check;
#[cfg(feature = "foundry")]
mod cores;
pub mod coverage;
#[cfg(feature = "foundry")]
mod exchange;
pub mod history;
mod ffi;
#[cfg(feature = "foundry")]
pub mod observed;
mod passed;
mod precompiles;
pub mod probe;
#[cfg(feature = "referee")]
pub mod referee;
mod stack;

use alloy_primitives::{Address, B256, Bytes, KECCAK256_EMPTY, Log, U256, keccak256, map::{HashMap, HashSet}};
use cheats::{CHEATCODE, CONSOLE, Cheat};
use coverage::{Codes, Seen};
use history::History;
use evm2::{
    BaseEvmTypes, Evm, ExecutionError, Inspector, InspectorConfig, OpcodeSet, Precompiles, SpecId,
    Version,
    bytecode::Bytecode,
    evm::{AccountInfo, Database, JournalEntry, env::BlockEnv, registry::TxRegistry},
    interpreter::{
        GasTracker, Host, InstrStop, Interpreter, Message, MessageInput, MessageKind,
        MessageResult, MessageResultExt, op,
    },
};
use std::{fmt, sync::{Arc, Mutex, MutexGuard, RwLock, RwLockReadGuard, RwLockWriteGuard, atomic::AtomicBool}};

type T = BaseEvmTypes;

// All workers share what is behind these locks. Rust refuses a lock for ever after a panic under it. Then one
// panic would stop every worker, but what is there is whole: at most the last entry is missing. So these
// three go on with it.
pub(crate) fn lock<T>(mutex: &Mutex<T>) -> MutexGuard<'_, T> {
    mutex.lock().unwrap_or_else(|poisoned| poisoned.into_inner())
}

pub(crate) fn read<T>(rwlock: &RwLock<T>) -> RwLockReadGuard<'_, T> {
    rwlock.read().unwrap_or_else(|poisoned| poisoned.into_inner())
}

pub(crate) fn write<T>(rwlock: &RwLock<T>) -> RwLockWriteGuard<'_, T> {
    rwlock.write().unwrap_or_else(|poisoned| poisoned.into_inner())
}

/// One account as Echidna knows it.
#[derive(Clone, Default)]
pub struct Account {
    /// `None`: there is no such account.
    pub info: Option<AccountInfo>,
    pub storage: HashMap<U256, U256>,
    /// False for contracts of a live chain: a slot that is not here is unknown, not zero.
    pub complete: bool,
}

/// The state every sequence starts from, shared by all workers. Values of a
/// live chain that nobody had read before are added when a call asks for them.
#[derive(Default)]
pub struct Base {
    pub accounts: HashMap<Address, Account>,
    pub chain_id: u64,
    /// Whether there is a live chain to ask for what is not here. Without one
    /// it is empty, and nothing has to be learned or kept.
    pub live: bool,
    pub learned: RwLock<Learned>,
    pub codes: Codes,
    /// Between the foundry workers.
    #[cfg(feature = "foundry")]
    pub exchange: Arc<exchange::Exchange>,
    /// What the workers of one kind have seen, by the number of the kind.
    histories: Mutex<HashMap<u64, Arc<History>>>,
}

impl Base {
    /// An empty state without a live chain. Other crates cannot write a `Base { .. }`: not all of it is theirs.
    pub fn new(chain_id: u64) -> Self {
        Self { chain_id, ..Self::default() }
    }

    /// Whether there is a live chain to ask for what is not here.
    pub fn with_live(mut self, live: bool) -> Self {
        self.live = live;
        self
    }

    pub fn history(&self, kind: u64) -> Arc<History> {
        lock(&self.histories).entry(kind).or_default().clone()
    }

    /// The address at which Medusa's rule counts what runs at this one.
    fn place(&self, address: Address) -> Address {
        let info = self.accounts.get(&address).and_then(|account| account.info.as_ref());
        if info.is_some_and(|info| info.code_hash != KECCAK256_EMPTY) { address } else { Address::ZERO }
    }
}

#[derive(Default)]
pub struct Learned {
    pub accounts: HashMap<Address, Account>,
    pub slots: HashMap<(Address, U256), U256>,
}

/// Why evm2 could not finish the call. Echidna then runs it in hevm.
#[derive(Clone, Debug)]
pub enum Unsupported {
    Account(Address),
    Slot(Address, U256),
    Cheatcode([u8; 4]),
    SelfDestruct,
    /// It ended with an error that hevm describes in more detail.
    Stopped(InstrStop),
    /// It ran differently the second time, see `Machine::call`.
    Changed,
}

impl fmt::Display for Unsupported {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Cheatcode([a, b, c, d]) => write!(f, "cheatcode 0x{a:02x}{b:02x}{c:02x}{d:02x}"),
            _ => write!(f, "{self:?}"),
        }
    }
}
impl std::error::Error for Unsupported {}

/// Where a worker's state differs from the starting state, when a sequence
/// goes on from a state that this worker did not make itself.
#[derive(Default)]
pub struct Patch(pub HashMap<Address, Account>);

#[derive(Clone)]
struct Db {
    base: Arc<Base>,
    patch: Arc<Patch>,
    /// The value that was missing, for `Machine::run`: evm2 wraps errors beyond recognition.
    missing: Missing,
}

type Missing = Arc<Mutex<Option<Unsupported>>>;

impl Db {
    fn miss<V>(&self, why: Unsupported) -> Result<V, Unsupported> {
        *lock(&self.missing) = Some(why.clone());
        Err(why)
    }
}

impl Database for Db {
    type Error = Unsupported;

    fn get_account(&mut self, address: &Address) -> Result<Option<AccountInfo>, Unsupported> {
        let known = self.patch.0.get(address).or_else(|| self.base.accounts.get(address));
        if *address == CHEATCODE {
            // Its balance and nonce are those of any account. The code is made
            // up: Solidity checks that there is some before it calls a cheatcode.
            let info = known.and_then(|account| account.info.clone()).unwrap_or_default();
            return Ok(Some(info.with_code(Bytecode::new_legacy(Bytes::from_static(&[0])))));
        }
        if let Some(account) = known {
            return Ok(account.info.clone());
        }
        if is_precompile(address) || *address == CONSOLE {
            return Ok(None);
        }
        match read(&self.base.learned).accounts.get(address) {
            Some(account) => Ok(account.info.clone()),
            None if !self.base.live => Ok(Some(AccountInfo::default())),
            None => self.miss(Unsupported::Account(*address)),
        }
    }

    fn get_code_by_hash(&mut self, _: &B256) -> Result<Bytecode, Unsupported> {
        unreachable!("every account carries its code")
    }

    fn get_storage(&mut self, address: &Address, key: &U256) -> Result<U256, Unsupported> {
        for account in [self.patch.0.get(address), self.base.accounts.get(address)].into_iter().flatten() {
            if let Some(value) = account.storage.get(key) {
                return Ok(*value);
            }
            if account.complete {
                return Ok(U256::ZERO);
            }
        }
        let learned = read(&self.base.learned);
        match learned.slots.get(&(*address, *key)) {
            Some(value) => Ok(*value),
            None if learned.accounts.get(address).is_some_and(|account| account.complete) => Ok(U256::ZERO),
            None if !self.base.live => Ok(U256::ZERO),
            None => self.miss(Unsupported::Slot(*address, *key)),
        }
    }

    /// hevm has no real block hashes either: it hashes the decimal number.
    fn get_block_hash(&mut self, number: &U256) -> Result<B256, Unsupported> {
        Ok(keccak256(number.to_string()))
    }
}

#[derive(Default, Clone)]
struct Frame {
    unit: u32,
    /// For Medusa's rule: the number of its place, see `Steps`.
    place: Option<u32>,
    /// The block this frame is in, and whether it was new at this depth when
    /// the frame entered it.
    block: u32,
    fresh: bool,
    /// Which frame of the call this is, in the order they start.
    number: u32,
    /// Every instruction is watched, not only `WATCHED`.
    stepped: bool,
    /// The instruction it stopped at with an error, if that one was watched.
    stopped: Option<u32>,
    /// hevm's `overrideCaller` and `resetCaller`: they belong to the frame that called `prank`.
    prank: Option<Address>,
    once: bool,
    running: bool,
}

/// Watches the call: cheatcodes, pranks, coverage, events.
struct Watcher {
    base: Arc<Base>,
    frames: Vec<Frame>,
    seen: Seen,
    /// Whether to note steps for Medusa's rule.
    steps: bool,
    logs: Vec<Log>,
    /// The slots that were read and written since `record()`, in this order.
    accesses: Option<Accesses>,
    abort: Option<Unsupported>,
    /// Only the answer matters. Then nobody looks at the coverage, which takes a third of the time.
    asking: bool,
    /// The call created a contract or tried to.
    creates: bool,
    /// Frames started in this run.
    started: u32,
    /// Frames of this run that stopped with an error at an instruction that
    /// was not watched, so that nobody knows which one it was.
    lost: Vec<u32>,
    /// Frames to watch at every instruction: those lost in the run before
    /// this one of the same call. `all`: every frame, for tests and the referee.
    find: Vec<u32>,
    all: bool,
    /// Whether the frame that runs now is one of them.
    stepping: bool,
    /// Counts every instruction on its own, see `referee.rs`.
    #[cfg(feature = "referee")]
    lines: Option<referee::LineCollector>,
    /// Every instruction that started while `all` was set, and the ends of frames.
    #[cfg(test)]
    trace: Vec<tests::Traced>,
    /// The next watched instruction panics, in the middle of a call.
    #[cfg(test)]
    pub(crate) panic_in_hook: bool,
}

#[derive(Default)]
struct Accesses {
    reads: Vec<(Address, U256)>,
    writes: Vec<(Address, U256)>,
}

/// The slots of one account, each one where it came first.
fn slots_of(address: Address, accesses: &[(Address, U256)]) -> Vec<U256> {
    let mut seen = HashSet::<U256>::default();
    accesses.iter().filter(|(a, slot)| *a == address && seen.insert(*slot)).map(|(_, slot)| *slot).collect()
}

impl Watcher {
    fn frame(&mut self, depth: u16) -> &mut Frame {
        let depth = depth as usize;
        if self.frames.len() <= depth {
            self.frames.resize(depth + 1, Frame::default());
        }
        &mut self.frames[depth]
    }

    #[inline]
    fn enter(&mut self, pc: usize, depth: u16) {
        let frame = &mut self.frames[depth as usize];
        if let Some(place) = frame.place {
            self.seen.step(place, frame.unit, frame.block, pc);
        }
        (frame.block, frame.fresh) = self.seen.enter(frame.unit, depth, frame.block, pc);
    }

    /// Before a run of a call.
    fn begin(&mut self) {
        (self.started, self.stepping, self.creates) = (0, false, false);
        self.lost.clear();
        // a run that was given up leaves frames that never ended
        self.frames.iter_mut().for_each(|frame| frame.running = false);
    }

    /// Whether a frame with so little gas is to be watched at every
    /// instruction from now on: it may stop at any of them. If so, the frame
    /// leaves its loop and comes back to this instruction with all hooks.
    #[inline]
    fn low(&mut self, interp: &mut Interpreter<'_, '_, T>) -> bool {
        if interp.gas().remaining() >= LOW_GAS {
            return false;
        }
        let frame = &mut self.frames[interp.message().depth as usize];
        if std::mem::replace(&mut frame.stepped, true) {
            return false;
        }
        self.stepping = true;
        interp.set_stop(InstrStop::Reload);
        true
    }

    /// The end of a frame, after which its caller has `left` gas. One that
    /// ran out of gas or did something forbidden stopped inside its last
    /// block. As in hevm that block counts up to the instruction that failed,
    /// so it has to be known.
    fn ended(&mut self, depth: u16, stop: InstrStop, left: u64) {
        use InstrStop::*;
        if self.asking {
            return;
        }
        // The caller goes on, watched as it was, or more if the call took its gas.
        let caller = depth.checked_sub(1).and_then(|depth| self.frames.get_mut(depth as usize));
        self.stepping = caller.is_some_and(|caller| {
            caller.stepped |= left < LOW_GAS;
            caller.stepped
        });
        let Some(frame) = self.frames.get_mut(depth as usize) else { return };
        if !std::mem::take(&mut frame.running) {
            return;
        }
        #[cfg(test)]
        if self.all {
            self.trace.push(tests::Traced::End { depth, failed: !stop.is_success() });
        }
        // These end a block, or come after the code of a creation has returned.
        let whole = matches!(
            stop,
            Stop | Return | SelfDestruct | Revert | InvalidJump | CreateContractSizeLimit | CreateContractStartingWithEF
        );
        let known = whole || frame.stopped.is_some();
        if let (Some(place), true) = (frame.place, known) {
            let at = if whole { None } else { frame.stopped };
            self.seen.end(place, frame.unit, frame.block, at, !stop.is_success());
        }
        match frame.stopped {
            _ if whole => {}
            Some(at) => self.seen.cut(frame.unit, frame.block, depth, frame.fresh, at),
            // Nobody watched that instruction: the call runs again, see
            // `Machine::call`, unless the block is known and nobody asks for more.
            None if frame.fresh || self.seen.counting || frame.place.is_some() => self.lost.push(frame.number),
            None => {}
        }
    }

    fn give_up(&mut self, interp: &mut Interpreter<'_, '_, T>, why: Unsupported) -> Option<MessageResult<T>> {
        self.abort = Some(why.clone());
        interp.fail(ExecutionError::Fatal(why.to_string().into()));
        None
    }

    fn cheat(&mut self, interp: &mut Interpreter<'_, '_, T>, message: &Message<T>) -> Option<MessageResult<T>> {
        let input = interp.host().message_input(message).to_vec();
        let Some(cheat) = cheats::lookup(&input) else {
            let selector = input.get(..4).map_or([0; 4], |s| s.try_into().unwrap());
            return self.give_up(interp, Unsupported::Cheatcode(selector));
        };
        match self.run_cheat(interp, message.depth - 1, cheat, &input) {
            Ok(output) => Some(done(message.gas_limit + WARM, output)),
            Err(why) => self.give_up(interp, why),
        }
    }

    fn run_cheat(
        &mut self,
        interp: &mut Interpreter<'_, '_, T>,
        depth: u16,
        cheat: Cheat,
        input: &[u8],
    ) -> Result<Bytes, Unsupported> {
        let bad = || Unsupported::Cheatcode(input[..4].try_into().unwrap());
        let word = |n| cheats::word(input, n).ok_or_else(bad);
        let addr = |n| cheats::addr(input, n).ok_or_else(bad);
        let evm = interp.host();
        let text = match cheat {
            Cheat::Warp | Cheat::Roll => {
                let mut block = evm.block().clone();
                let field = if matches!(cheat, Cheat::Warp) { &mut block.timestamp } else { &mut block.number };
                *field = word(0)?;
                evm.set_block(block);
                return Ok(Bytes::new());
            }
            Cheat::Timestamp => return Ok(evm.block().timestamp.to_be_bytes_vec().into()),
            Cheat::Number => return Ok(evm.block().number.to_be_bytes_vec().into()),
            Cheat::Deal => {
                evm.state_mut().account(&addr(0)?).map_err(|_| bad())?.set_balance(word(1)?);
                return Ok(Bytes::new());
            }
            Cheat::Prank | Cheat::StartPrank => {
                let frame = self.frame(depth);
                frame.prank = Some(addr(0)?);
                frame.once = matches!(cheat, Cheat::Prank);
                return Ok(Bytes::new());
            }
            Cheat::StopPrank => {
                let frame = self.frame(depth);
                (frame.prank, frame.once) = (None, false);
                return Ok(Bytes::new());
            }
            Cheat::Load => {
                let (address, key) = (addr(0)?, word(1)?);
                evm.state_mut().account(&address).map_err(|_| Unsupported::Account(address))?;
                let missing = |_| Unsupported::Slot(address, key);
                let value = evm.state_mut().storage_slot(&address, key).map_err(missing)?.current();
                return Ok(value.to_be_bytes_vec().into());
            }
            Cheat::Store => {
                let (address, key) = (addr(0)?, word(1)?);
                evm.state_mut().account(&address).map_err(|_| Unsupported::Account(address))?;
                let missing = |_| Unsupported::Slot(address, key);
                evm.state_mut().storage_slot(&address, key).map_err(missing)?.set(word(2)?);
                return Ok(Bytes::new());
            }
            Cheat::Sign => {
                let key = cheats::key(word(0)?).ok_or_else(bad)?;
                return cheats::sign(&key, word(1)?).ok_or_else(bad);
            }
            Cheat::Addr => {
                let key = cheats::key(word(0)?).ok_or_else(bad)?;
                return Ok(cheats::key_address(&key).into_word().into());
            }
            Cheat::Label => return Ok(Bytes::new()),
            Cheat::Holds(..) | Cheat::HoldsWithText(..) => return if cheat.holds(input) == Some(true) { Ok(Bytes::new()) } else { Err(bad()) },
            Cheat::Record => {
                self.accesses = Some(Accesses::default());
                return Ok(Bytes::new());
            }
            Cheat::Accesses => {
                let address = addr(0)?;
                let of = |list: fn(&Accesses) -> &[(Address, U256)]| self.accesses.as_ref().map_or(Vec::new(), |a| slots_of(address, list(a)));
                return Ok(cheats::abi_two_lists(&of(|a| &a.reads), &of(|a| &a.writes)));
            }
            Cheat::ToStringUint => word(0)?.to_string(),
            Cheat::ToStringInt => alloy_primitives::I256::from_raw(word(0)?).to_string(),
            Cheat::ToStringAddress => addr(0)?.to_checksum(None),
            Cheat::ToStringBool => (!word(0)?.is_zero()).to_string(),
            Cheat::ToStringBytes32 => B256::from(word(0)?).to_string(),
            Cheat::ToStringBytes => Bytes::copy_from_slice(cheats::bytes(input, 0).ok_or_else(bad)?).to_string(),
        };
        Ok(cheats::abi_string(&text))
    }

    /// Takes the prank of the calling frame for one call or create, as hevm does.
    fn take_prank(&mut self, depth: u16) -> Option<Address> {
        let frame = self.frame(depth);
        if frame.once { frame.prank.take() } else { frame.prank }
    }
}

fn done(gas: u64, output: Bytes) -> MessageResult<T> {
    MessageResultExt { stop: InstrStop::Return, gas: GasTracker::new(gas), output, ..Default::default() }
}

fn is_precompile(address: &Address) -> bool {
    let word = U256::from_be_slice(address.as_slice());
    (word >= U256::ONE && word <= U256::from(0x11)) || word == U256::from(0x100)
}

/// What the EVM took for calling a known address; hevm charges nothing for
/// cheatcodes and the console, so it goes back.
const WARM: u64 = 100;

/// The instructions with a hook. The last ones are there only for `step_end`:
/// what a frame stops at with an error more often than at anything else.
const WATCHED: [u8; WATCHED_LEN] = [op::JUMPDEST, op::JUMPI, op::SLOAD, op::SSTORE, op::EXTCODESIZE, op::INVALID];
const WATCHED_LEN: usize = 6;
/// Those that change the answer, see `Watcher::asking`.
const NEEDED: [u8; 3] = [op::SLOAD, op::SSTORE, op::EXTCODESIZE];

/// What JUMPI costs, in every version of the EVM.
const JUMPI_GAS: u64 = 10;

/// A frame with less gas than this is watched at every instruction. Most
/// frames that run out of gas come here first, in a loop that burns it or
/// with the little that a call left them, and then nothing has to run twice.
/// Only the speed depends on the number.
const LOW_GAS: u64 = 1000;

impl Inspector<T> for Watcher {
    fn inspector_config(&self) -> InspectorConfig {
        if self.asking {
            return InspectorConfig::new().with_steps(OpcodeSet::from_iter(NEEDED));
        }
        if self.stepping {
            return InspectorConfig::new();
        }
        InspectorConfig::new().with_steps(OpcodeSet::from_iter(WATCHED))
    }

    fn initialize_interp(&mut self, interp: &mut Interpreter<'_, '_, T>) {
        let message = interp.message();
        let depth = message.depth;
        if self.asking {
            *self.frame(depth) = Frame::default();
            return;
        }
        let code = &message.code;
        let unit = self.seen.unit(&self.base.codes, message.kind.is_create(), code.hash_slow(), code.original_byte_slice());
        let number = self.started;
        self.started += 1;
        let stepped = self.all || self.find.binary_search(&number).is_ok() || interp.gas().remaining() < LOW_GAS;
        self.stepping = stepped;
        let place = self.steps.then(|| {
            let address = self.base.place(message.destination);
            self.seen.steps.place((address, self.seen.units[unit as usize].key))
        });
        *self.frame(depth) = Frame { unit, place, block: coverage::START, running: true, number, stepped, ..Frame::default() };
        // A JUMPDEST is seen on its own, here as well.
        if interp.opcode() != op::JUMPDEST {
            self.enter(0, depth);
        }
    }

    #[inline]
    fn step(&mut self, interp: &mut Interpreter<'_, '_, T>) {
        #[cfg(test)]
        if self.panic_in_hook {
            panic!("injected mid-call hook panic");
        }
        #[cfg(feature = "referee")]
        if let Some(lines) = &mut self.lines {
            lines.step(interp);
        }
        #[cfg(test)]
        if self.all {
            let (depth, address) = (interp.message().depth, interp.message().destination);
            let unit = self.frames[depth as usize].unit;
            self.trace.push(tests::Traced::Instruction { unit, depth, address, pc: interp.pc() as u32 });
        }
        let opcode = interp.opcode();
        if !self.asking && matches!(opcode, op::JUMPDEST | op::JUMPI) && self.low(interp) {
            return;
        }
        match opcode {
            // A probe beside this one may have asked for them.
            op::JUMPDEST | op::JUMPI if self.asking => {}
            op::JUMPDEST => self.enter(interp.pc(), interp.message().depth),
            // Not taken, if it has the gas to run at all. A JUMPDEST right
            // behind it is seen on its own.
            op::JUMPI if interp.stack().peek(1).is_some_and(|c| c.is_zero()) && interp.gas().remaining() >= JUMPI_GAS => {
                let next = interp.pc() + 1;
                if interp.original_bytecode_slice().get(next) != Some(&op::JUMPDEST) {
                    self.enter(next, interp.message().depth)
                }
            }
            // hevm notes a write as a read too.
            opcode @ (op::SLOAD | op::SSTORE) if self.accesses.is_some() => {
                let write = opcode == op::SSTORE;
                if let (Some(slot), false) = (interp.stack().peek(0), write && interp.is_static()) {
                    let access = (interp.message().destination, slot);
                    let accesses = self.accesses.as_mut().unwrap();
                    accesses.reads.push(access);
                    if write {
                        accesses.writes.push(access);
                    }
                }
            }
            // Solidity asks whether there is code before some calls. For the
            // cheatcodes and the console that is free in hevm.
            op::EXTCODESIZE => {
                let asked = interp.stack().peek(0).map(|word| Address::from_word(B256::from(word)));
                if asked == Some(CHEATCODE) || asked == Some(CONSOLE) {
                    interp.gas_mut().erase_cost(WARM);
                }
            }
            _ => {}
        }
    }

    /// Where a frame stops with an error, if it is at a watched instruction.
    #[inline]
    fn step_end(&mut self, interp: &mut Interpreter<'_, '_, T>) {
        if interp.result().is_err() {
            self.frames[interp.message().depth as usize].stopped = Some(interp.pc() as u32);
        }
    }

    fn log(&mut self, log: &Log, _: &mut Evm<'_, T>) {
        self.logs.push(log.clone());
    }

    fn call(&mut self, interp: &mut Interpreter<'_, '_, T>, message: &mut Message<T>) -> Option<MessageResult<T>> {
        if message.depth == 0 {
            return None;
        }
        if message.call_target == CHEATCODE {
            return self.cheat(interp, message);
        }
        if message.call_target == CONSOLE {
            return Some(done(message.gas_limit + WARM, Bytes::new()));
        }
        if is_precompile(&message.call_target) {
            return None;
        }
        let pays = matches!(message.kind, MessageKind::Call | MessageKind::CallCode) && !message.value.is_zero();
        if pays {
            let sender = self.frame(message.depth - 1).prank.unwrap_or(message.caller);
            match interp.host().state_mut().account(&sender).map(|account| account.balance()) {
                // The call fails and the prank is still there for the next one.
                Ok(balance) if balance < message.value => {
                    message.caller = sender;
                    return None;
                }
                Ok(_) => {}
                Err(_) => return self.give_up(interp, Unsupported::Account(sender)),
            }
        }
        if let Some(sender) = self.take_prank(message.depth - 1)
            && message.kind != MessageKind::DelegateCall
        {
            message.caller = sender;
        }
        None
    }

    fn create(&mut self, interp: &mut Interpreter<'_, '_, T>, message: &mut Message<T>) -> Option<MessageResult<T>> {
        self.creates = true;
        let sender = (message.depth > 0).then(|| self.take_prank(message.depth - 1)).flatten()?;
        let address = if message.kind == MessageKind::Create2 {
            let hash = keccak256(interp.host().message_input(message));
            sender.create2(message.salt, hash)
        } else {
            let nonce = interp.host().state_mut().account(&sender).map(|account| account.nonce());
            match nonce {
                Ok(nonce) => sender.create(nonce),
                Err(_) => return self.give_up(interp, Unsupported::Account(sender)),
            }
        };
        message.caller = sender;
        message.destination = address;
        message.call_target = address;
        message.code_address = address;
        None
    }

    fn call_end(&mut self, interp: &mut Interpreter<'_, '_, T>, message: &Message<T>, result: &mut MessageResult<T>) {
        self.ended(message.depth, result.stop, interp.gas().remaining().saturating_add(result.gas.remaining()));
    }

    fn create_end(&mut self, interp: &mut Interpreter<'_, '_, T>, message: &Message<T>, result: &mut MessageResult<T>) {
        self.ended(message.depth, result.stop, interp.gas().remaining().saturating_add(result.gas.remaining()));
    }

    fn selfdestruct(&mut self, _: &Address, _: &Address, _: &U256, _: &mut Evm<'_, T>) {
        self.abort.get_or_insert(Unsupported::SelfDestruct);
    }
}

#[derive(Clone)]
pub struct Tx {
    pub sender: Address,
    pub target: Address,
    pub input: Bytes,
    pub value: U256,
    pub gas: u64,
    pub gas_price: U256,
}

/// The slots of each account.
type Written = HashMap<Address, HashSet<U256>>;

/// How an account differs after a call.
pub struct Change {
    pub address: Address,
    pub info: AccountInfo,
    pub created: bool,
    pub new_code: bool,
    /// By their keys, the lowest first and each once: `applyChange` in lib/Echidna/Evm2.hs is faster with it.
    pub slots: Vec<(U256, U256)>,
}

/// Reads the changes of a call out of the journal, whose first entry for an
/// account or slot has the value from before the call. By their addresses, the
/// lowest first, so the same call always gives the same list.
fn changes(state: &mut evm2::evm::State<'_>) -> Vec<Change> {
    let mut accounts: HashMap<Address, Option<AccountInfo>> = HashMap::default();
    let mut slots: HashMap<(Address, U256), U256> = HashMap::default();
    for entry in state.journal() {
        match entry {
            JournalEntry::AccountChange { address, previous, .. } => {
                accounts.entry(*address).or_insert_with(|| previous.clone());
            }
            JournalEntry::StorageChange { address, key, previous } => {
                slots.entry((*address, *key)).or_insert(*previous);
            }
            _ => {}
        }
    }
    const LOADED: &str = "it is in the journal";
    let mut changed: HashMap<Address, Vec<(U256, U256)>> = HashMap::default();
    for ((address, key), before) in slots {
        let now = state.storage_slot(&address, key).expect(LOADED).current();
        if now != before {
            changed.entry(address).or_default().push((key, now));
        }
    }
    let mut out = Vec::new();
    for address in accounts.keys().chain(changed.keys()).copied().collect::<HashSet<_>>() {
        let account = state.account(&address).expect(LOADED);
        let (created, info) = (account.is_created(), account.get().cloned());
        drop(account);
        let before = accounts.remove(&address);
        let mut slots = changed.remove(&address).unwrap_or_default();
        let Some(info) = info else { continue };
        let same = before.as_ref().is_none_or(|before| before.as_ref() == Some(&info));
        // An address that was only touched is not an account, unless it has slots now.
        let nothing = same || before == Some(None) && info.is_empty();
        if nothing && slots.is_empty() {
            continue;
        }
        let new_code = before.is_some_and(|before| before.map(|b| b.code_hash).unwrap_or(KECCAK256_EMPTY) != info.code_hash);
        slots.sort_unstable_by_key(|&(key, _)| key);
        out.push(Change { address, info, created, new_code, slots });
    }
    // Nothing promises the order of the set above, and Echidna keeps the first ones of what it gets.
    out.sort_unstable_by_key(|change| change.address);
    out
}

/// The block as the contracts see it.
#[derive(Clone, Copy, Default, PartialEq)]
pub struct Block {
    pub number: U256,
    pub timestamp: U256,
    pub coinbase: Address,
    pub base_fee: U256,
    pub randao: U256,
    pub gas_limit: U256,
}

pub struct Done {
    pub stop: InstrStop,
    pub output: Bytes,
    pub gas_left: u64,
    /// All events, also those of inner calls that were reverted, as in hevm.
    pub logs: Vec<Log>,
    /// Time after the call, which `warp` and `roll` may have moved.
    pub number: U256,
    pub timestamp: U256,
    /// Unit and pc of the last instruction. Not known with `ask`.
    pub last: (u32, u32),
    /// Only filled by `Machine::call_probed`.
    pub loaded: Vec<probe::Loaded>,
    /// Whether the call is new to its kind, for a machine with a history.
    pub new: bool,
}

/// One worker's machine. Calls build on each other until `reset`.
pub struct Machine {
    evm: Evm<'static, T>,
    base: Arc<Base>,
    /// Whether it counts how often each block is entered.
    counting: bool,
    /// Of the kind of its worker, if that goes by Medusa's rule.
    history: Option<Arc<History>>,
    /// Here between calls, inside `evm` during a call.
    watcher: Option<Box<Watcher>>,
    /// The changes of the last successful call.
    changes: Vec<Change>,
    /// The changes of a successful call are not kept yet, see `Machine::call_probed`.
    waiting: bool,
    /// Watches the call beside `watcher`, see `Machine::call_probed`.
    probe: Option<Box<dyn probe::Probe>>,
    isolated: probe::Isolated,
    /// The checks that need not be made again.
    passed: passed::PassedChecks,
    /// What `evm` reads from.
    db: Db,
    /// The accounts and slots written since the starting state, see `Machine::track`.
    written: Option<Written>,
    /// Another number after everything that may have changed the state.
    pub(crate) uses: u64,
    /// That of `Seen`. It is here too because the watcher may be gone after a panic, see `ffi::replace`.
    pub(crate) generation: u64,
    /// It broke off and could not be replaced: nothing runs on it any more.
    pub(crate) dead: bool,
    /// A call is running.
    busy: Arc<AtomicBool>,
    /// Where the contracts run.
    stack: stack::Stack,
}

impl Machine {
    pub fn new(base: Arc<Base>) -> Self {
        let mut version = Version::new(SpecId::OSAKA);
        version.chain_id = base.chain_id;
        version.max_code_size = usize::MAX;
        version.max_initcode_size = usize::MAX;
        version.memory_limit = 1 << 30;
        let db = Db { base: base.clone(), patch: Arc::default(), missing: Missing::default() };
        let evm = Evm::<T>::new_with_execution_config(
            evm2::ExecutionConfig::for_spec_and_version(SpecId::OSAKA, version),
            SpecId::OSAKA,
            BlockEnv::<T>::default(),
            TxRegistry::new(),
            evm2::evm::Db::new(db.clone()),
            Precompiles::base(SpecId::OSAKA),
        );
        let watcher = Watcher {
            base: base.clone(),
            frames: Vec::new(),
            seen: Seen::default(),
            steps: false,
            logs: Vec::new(),
            accesses: None,
            abort: None,
            asking: false,
            creates: false,
            started: 0,
            lost: Vec::new(),
            find: Vec::new(),
            all: false,
            stepping: false,
            #[cfg(feature = "referee")]
            lines: None,
            #[cfg(test)]
            trace: Vec::new(),
            #[cfg(test)]
            panic_in_hook: false,
        };
        Self {
            evm,
            base,
            counting: false,
            history: None,
            watcher: Some(Box::new(watcher)),
            changes: Vec::new(),
            waiting: false,
            probe: None,
            isolated: Default::default(),
            passed: Default::default(),
            db,
            written: None,
            uses: 0,
            generation: 0,
            dead: false,
            busy: Default::default(),
            stack: stack::Stack::new(),
        }
    }

    /// Back to the starting state, except for what `patch` says.
    pub fn reset(&mut self, patch: Patch) {
        self.discard();
        self.uses += 1;
        self.written = None;
        self.db.patch = Arc::new(patch);
        self.evm.set_database(evm2::evm::Db::new(self.db.clone()));
    }

    fn watcher(&mut self) -> &mut Watcher {
        self.watcher.as_mut().expect("between calls")
    }

    fn seen(&mut self) -> &mut Seen {
        &mut self.watcher().seen
    }

    /// `Seen::forget` for a caller that wants to hear of everything again.
    pub(crate) fn forget(&mut self) {
        self.seen().forget();
        self.generation = self.seen().generation;
    }

    /// `Seen::before_call`, which may forget everything too.
    pub(crate) fn before_call(&mut self) {
        self.seen().before_call();
        self.generation = self.seen().generation;
    }

    /// From now on count how often each block is entered.
    pub fn count(&mut self) {
        self.counting = true;
        self.seen().counting = true;
    }

    /// From now on say what is new by Medusa's rule, for workers of this kind.
    pub fn judge(&mut self, kind: u64) {
        self.history = Some(self.base.history(kind));
    }

    /// The same, compared with nothing but the calls of this machine from now on.
    pub fn judge_alone(&mut self) {
        self.history = Some(Arc::default());
        self.seen().steps = Default::default();
    }

    /// The counts since the last time, see `Seen::take_counts`.
    pub fn take_counts(&mut self) -> Vec<u64> {
        let mut out = Vec::new();
        self.seen().take_counts(&mut out);
        out
    }

    /// Runs one call. On success its changes stay, otherwise nothing changes.
    /// With `ask` only the answer matters: no change, coverage or count stays.
    pub fn call(&mut self, block: Block, tx: Tx, ask: bool) -> Result<Done, Unsupported> {
        assert!(!self.waiting, "keep or discard the last call first");
        let result = self.attempt(block, &tx, ask, &|| None);
        if !ask && result.as_ref().is_ok_and(|done| done.stop.is_success()) {
            self.commit();
        }
        self.evm.state_mut().clear_transaction_state();
        result
    }

    /// Runs a call once more that ran before, only for the state after it: nothing is covered, counted
    /// or reported.
    pub fn repeat(&mut self, block: Block, tx: &Tx) -> Result<Done, Unsupported> {
        assert!(!self.waiting, "keep or discard the last call first");
        self.uses += 1;
        let result = self.attempt(block, tx, true, &|| None);
        if result.as_ref().is_ok_and(|done| done.stop.is_success()) {
            self.commit_unread();
        }
        self.evm.state_mut().clear_transaction_state();
        result
    }

    /// Runs one call and leaves its changes uncommitted. `probe` makes a new one for each run.
    fn attempt(
        &mut self,
        block: Block,
        tx: &Tx,
        ask: bool,
        probe: &dyn Fn() -> Option<Box<dyn probe::Probe>>,
    ) -> Result<Done, Unsupported> {
        self.changes.clear();
        self.watcher().asking = ask;
        self.watcher().steps = self.history.is_some() && !ask;
        self.probe = probe();
        if ask {
            return self.run(block, tx);
        }
        self.uses += 1;
        self.before_call();
        let mut result = self.run(block, tx);
        // Inner frames stopped with an error where nobody watched. The call
        // runs again with every instruction of those frames watched, which
        // costs time only there. Nothing of the first run stays.
        let mut lost = std::mem::take(&mut self.watcher().lost);
        if let (Ok(first), false) = (&result, lost.is_empty()) {
            let first = (first.stop, first.gas_left);
            lost.sort_unstable();
            self.watcher().find = lost;
            self.seen().undo();
            self.seen().runs_twice();
            self.evm.state_mut().clear_transaction_state();
            self.probe = probe();
            result = self.run(block, tx);
            let watcher = self.watcher();
            watcher.find.clear();
            let same = watcher.lost.is_empty() && result.as_ref().is_ok_and(|done| (done.stop, done.gas_left) == first);
            if !same && result.is_ok() {
                result = Err(Unsupported::Changed);
            }
        }
        match &mut result {
            Ok(done) => {
                let watcher = self.watcher.as_mut().expect("between calls");
                watcher.seen.keep(done.stop == InstrStop::Revert);
                done.new = self.history.as_ref().is_some_and(|history| watcher.seen.steps.keep(history));
            }
            Err(_) => self.seen().undo(),
        }
        result
    }

    /// Adds the changes of the call that just ran to the state.
    fn commit(&mut self) {
        self.changes = changes(self.evm.state_mut());
        self.commit_unread();
    }

    fn commit_unread(&mut self) {
        let state = self.evm.state_mut();
        if let Some(written) = &mut self.written {
            for entry in state.journal() {
                match entry {
                    JournalEntry::AccountChange { address, .. } => drop(written.entry(*address).or_default()),
                    JournalEntry::StorageChange { address, key, .. } => {
                        written.entry(*address).or_default().insert(*key);
                    }
                    _ => {}
                }
            }
        }
        state.commit_transaction();
    }

    fn run(&mut self, block: Block, tx: &Tx) -> Result<Done, Unsupported> {
        let mut env = self.evm.block().clone();
        (env.number, env.timestamp) = (block.number, block.timestamp);
        (env.beneficiary, env.basefee, env.gas_limit) = (block.coinbase, block.base_fee, block.gas_limit);
        (env.difficulty, env.prevrandao) = (block.randao, block.randao);
        self.evm.set_block(env);
        let env = self.evm.tx_env_mut();
        env.origin = tx.sender;
        env.gas_price = tx.gas_price;
        let state = self.evm.state_mut();
        for address in [tx.sender, tx.target, block.coinbase, CHEATCODE, CONSOLE] {
            state.prewarm(&address);
        }
        for precompile in (1..=0x11).chain([0x100]) {
            state.prewarm(&Address::from_word(U256::from(precompile).into()));
        }
        lock(&self.db.missing).take();
        let lost = |_| Unsupported::Account(tx.target);
        let mut target = state.account(&tx.target).map_err(lost)?;
        let code = target.load_code().map_err(lost)?;
        drop(target);
        if !tx.value.is_zero() {
            // Echidna gives the target the value without taking it from the sender.
            let lost = |_| Unsupported::Account(tx.sender);
            state.account(&tx.sender).map_err(lost)?.add_balance(tx.value);
        }
        let mut message = Message::<T> {
            kind: MessageKind::Call,
            gas_limit: tx.gas,
            destination: tx.target,
            call_target: tx.target,
            code_address: tx.target,
            caller: tx.sender,
            input: MessageInput::from(tx.input.clone()),
            value: tx.value,
            code,
            ..Default::default()
        };
        self.watcher().begin();
        let result = {
            let watched = Watched::new(&mut self.evm, &mut self.watcher, &mut self.probe, &mut self.isolated);
            self.stack.run(|| Host::execute_message(&mut *watched.evm, &mut message))
        };
        let watcher = self.watcher.as_mut().expect("it is back");
        let logs = std::mem::take(&mut watcher.logs);
        watcher.accesses = None;
        if let Some(why) = watcher.abort.take() {
            return Err(why);
        }
        if let Some(why) = lock(&self.db.missing).take() {
            return Err(why);
        }
        let result = result.unwrap_or_else(|error| panic!("evm2 failed: {error}"));
        if !matches!(result.stop, InstrStop::Stop | InstrStop::Return | InstrStop::Revert) {
            return Err(Unsupported::Stopped(result.stop));
        }
        let top = &watcher.frames[0];
        let last = if watcher.asking {
            (0, 0)
        } else {
            let code = &watcher.seen.units[top.unit as usize].code;
            (top.unit, code.blocks.get(top.block as usize).map_or(0, |block| block.last))
        };
        let env = self.evm.block();
        Ok(Done {
            stop: result.stop,
            gas_left: result.gas.remaining(),
            output: result.output,
            logs,
            number: env.number,
            timestamp: env.timestamp,
            last,
            loaded: Vec::new(),
            new: false,
        })
    }

    pub fn new_blocks(&mut self) -> usize {
        let seen = self.seen();
        seen.edges.clear();
        for unit in std::mem::take(&mut seen.unsent) {
            seen.units[unit as usize].sent = true;
        }
        seen.blocks.drain(..).count() + seen.parts.drain(..).count()
    }
}

/// While this lives the watcher of a machine is inside its `evm`, and so is the probe if there is one.
/// They come back when it is dropped, also if the call panics.
struct Watched<'a> {
    evm: &'a mut Evm<'static, T>,
    watcher: &'a mut Option<Box<Watcher>>,
    probe: &'a mut Option<Box<dyn probe::Probe>>,
    isolated: &'a mut probe::Isolated,
}

impl<'a> Watched<'a> {
    fn new(
        evm: &'a mut Evm<'static, T>,
        watcher: &'a mut Option<Box<Watcher>>,
        probe: &'a mut Option<Box<dyn probe::Probe>>,
        isolated: &'a mut probe::Isolated,
    ) -> Self {
        let inside = watcher.take().expect("between calls");
        match probe.take() {
            None => evm.set_inspector(inside),
            Some(probe) => evm.set_inspector(probe::Both::new(inside, probe)),
        }
        Self { evm, watcher, probe, isolated }
    }
}

impl Drop for Watched<'_> {
    /// This may run while a panic goes on, and a second one that left it would end the process. evm2 gives no
    /// inspector back during a call, and panics if it is asked to. But the guard that marks the call is inside
    /// `execute_message` and was dropped before this one. `Stack::run` has changed back to our stack, too.
    ///
    /// Should it panic all the same, the watcher is lost. Whatever needs it next panics, and the machine is
    /// replaced then.
    fn drop(&mut self) {
        ffi::ffi_guard(|| (), || {
            if let Some(both) = self.evm.clear_inspector_as::<probe::Both>() {
                *self.watcher = Some(both.watcher);
                *self.probe = Some(both.probe);
                *self.isolated = both.isolated;
            } else if let Some(watcher) = self.evm.clear_inspector_as::<Box<Watcher>>() {
                *self.watcher = Some(*watcher);
            }
        })
    }
}

// `tests` is taken by the module below.
#[cfg(test)]
#[path = "tests.rs"]
mod wire_tests;

#[cfg(test)]
mod tests {
    use super::*;
    use alloy_primitives::hex;
    use history::Step;
    use std::collections::{BTreeMap, BTreeSet};

    /// What a machine notes that watches every instruction.
    pub enum Traced {
        Instruction { unit: u32, depth: u16, address: Address, pc: u32 },
        End { depth: u16, failed: bool },
    }

    /// An instruction of a code.
    type Place = (Vec<u8>, u32);

    /// The codes of a test are at the addresses behind this one. (The first ones are precompiles.)
    const FIRST: u8 = 0xa0;

    /// A machine with these codes at the addresses `FIRST` + 1, 2, ...
    fn machine(codes: &[Vec<u8>]) -> Machine {
        Machine::new(base(codes))
    }

    fn base(codes: &[Vec<u8>]) -> Arc<Base> {
        let mut base = Base::default();
        for (at, code) in codes.iter().enumerate() {
            let info = AccountInfo::default().with_code(Bytecode::new_legacy(Bytes::copy_from_slice(code)));
            let account = Account { info: Some(info), storage: HashMap::default(), complete: true };
            base.accounts.insert(Address::with_last_byte(FIRST + at as u8 + 1), account);
        }
        Arc::new(base)
    }

    /// What the last call reported as new: instruction and depth.
    fn covered(machine: &mut Machine) -> BTreeSet<(Place, u16)> {
        let seen = machine.seen();
        let blocks = seen.blocks.iter().map(|&(unit, block, depth)| (unit, block, depth, None));
        let parts = seen.parts.iter().map(|&(unit, block, depth, at, _)| (unit, block, depth, Some(at)));
        let mut out = BTreeSet::new();
        for (unit, block, depth, at) in blocks.chain(parts) {
            let code = &seen.units[unit as usize].code;
            let mut block = code.blocks[block as usize];
            block.last = at.unwrap_or(block.last);
            out.extend(code.pcs(block).map(|pc| ((code.bytes.clone(), pc), depth)));
        }
        machine.new_blocks();
        out
    }

    /// How often each instruction ran, from the counts that a machine hands in.
    fn counted(machine: &mut Machine) -> BTreeMap<Place, u64> {
        let words = machine.take_counts();
        let mut words = words.into_iter().skip(1);
        let mut next = || words.next().unwrap();
        let mut out = BTreeMap::new();
        for _ in 0..next() {
            let code = machine.seen().units[next() as usize].code.bytes.clone();
            for _ in 0..next() {
                let (entries, _reverted, pcs) = (next(), next(), next());
                for _ in 0..pcs {
                    *out.entry((code.clone(), next() as u32)).or_default() += entries;
                }
            }
        }
        out
    }

    /// A call of the first code.
    fn first_call(input: u64) -> (Block, Tx) {
        let tx = Tx {
            sender: Address::with_last_byte(0xee),
            target: Address::with_last_byte(FIRST + 1),
            input: U256::from(input).to_be_bytes_vec().into(),
            value: U256::ZERO,
            gas: 10_000_000,
            gas_price: U256::ZERO,
        };
        (Block { gas_limit: U256::MAX, ..Block::default() }, tx)
    }

    /// Calls the first code with this input and more than enough gas.
    fn call(machine: &mut Machine, input: u64) -> Result<Done, Unsupported> {
        let (block, tx) = first_call(input);
        machine.call(block, tx, false)
    }

    /// A code in fuzzing/coverage/coverage_maps.go:93-108, written apart from
    /// `Seen::unit`. A creation code is here without its arguments already.
    fn medusa_key(creation: bool, code: &[u8]) -> coverage::CodeKey {
        let text = code.iter().map(|&byte| byte as char).collect::<String>();
        match text.rfind("ipfsX\"").filter(|_| !creation) {
            // after the name two bytes that say what kind of hash it is
            Some(at) => (false, B256::from_slice(&text.chars().skip(text[..at].chars().count() + 8).take(32).map(|c| c as u8).collect::<Vec<_>>())),
            None => (creation, keccak256(code)),
        }
    }

    /// The steps of a call as Medusa's tracer takes them from every instruction,
    /// fuzzing/coverage/coverage_tracer.go:171-273.
    fn steps(machine: &mut Machine, trace: &[Traced]) -> HashSet<(history::Place, Step)> {
        struct FrameState { place: history::Place, last: u32, just_jumped: bool }
        let mut frames: HashMap<u16, FrameState> = HashMap::default();
        let mut out = HashSet::default();
        for traced in trace {
            match *traced {
                Traced::Instruction { unit, depth, address, pc } => {
                    // only the contracts of the start keep their address
                    let known = (1..=machine.base.accounts.len() as u8).any(|n| address == Address::with_last_byte(FIRST + n));
                    let code = &machine.seen().units[unit as usize].code;
                    let place = (if known { address } else { Address::ZERO }, medusa_key(code.creation, &code.bytes));
                    // The STOP behind the end of a code, which Medusa takes for an instruction.
                    let Some(&opcode) = machine.seen().units[unit as usize].code.bytes.get(pc as usize) else { continue };
                    match frames.get(&depth) {
                        None => _ = out.insert((place, Step::Enter)),
                        Some(frame) if frame.just_jumped => _ = out.insert((place, Step::Jump { from: frame.last, to: pc })),
                        Some(_) => {}
                    }
                    frames.insert(depth, FrameState { place, last: pc, just_jumped: matches!(opcode, op::JUMP | op::JUMPI) });
                }
                Traced::End { depth, failed } => {
                    if let Some(FrameState { place, last, .. }) = frames.remove(&depth) {
                        out.insert((place, Step::End { at: last, failed }));
                    }
                }
            }
        }
        out
    }

    /// Calls the first code with each of the inputs in two machines. One watches
    /// every instruction: what starts there is what hevm marks and counts,
    /// the instruction that fails included. The other works as in a campaign
    /// and has to report the same coverage after every call, and the same
    /// counts at the end. By Medusa's rule it has to find the same steps, and
    /// say for each call whether there was a new one. A question has the same
    /// answer and leaves the coverage alone. Returns how many calls it had to
    /// run twice without that rule.
    fn same_as_watching_all(codes: &[Vec<u8>], counting: bool, inputs: impl Iterator<Item = u64> + Clone) -> u64 {
        compare(codes, counting, true, inputs.clone());
        compare(codes, counting, false, inputs)
    }

    fn compare(codes: &[Vec<u8>], counting: bool, judged: bool, inputs: impl Iterator<Item = u64>) -> u64 {
        let (mut all, mut fast) = (machine(codes), machine(codes));
        all.watcher().all = true;
        if counting {
            fast.count();
        }
        if judged {
            fast.judge(1);
        }
        let mut known = HashSet::default();
        let (mut truth, mut reported) = (BTreeSet::new(), BTreeSet::new());
        let mut counts = BTreeMap::<Place, u64>::new();
        let mut twice = 0;
        for input in inputs {
            let (block, tx) = first_call(input);
            let asked = fast.call(block, tx, true).map(|done| (done.stop, done.gas_left)).ok();
            let (slow, done) = (call(&mut all, input).unwrap(), call(&mut fast, input).unwrap());
            assert_eq!(asked, Some((done.stop, done.gas_left)), "input {input}");
            assert_eq!((done.stop, done.gas_left), (slow.stop, slow.gas_left), "input {input}");
            let trace = std::mem::take(&mut all.watcher().trace);
            let before = known.len();
            if judged {
                known.extend(steps(&mut all, &trace));
            }
            assert_eq!(done.new, known.len() > before, "input {input}");
            assert!(fast.base.history(1).same(&known), "input {input}");
            for traced in trace {
                let Traced::Instruction { unit, depth, pc, .. } = traced else { continue };
                let code = all.seen().units[unit as usize].code.bytes.clone();
                // behind the end there is a STOP that is no instruction of the code
                if (pc as usize) < code.len() {
                    *counts.entry((code.clone(), pc)).or_default() += 1;
                    // as in hevm, which has a bit for each of the first 64 depths
                    if depth < 64 {
                        truth.insert(((code, pc), depth));
                    }
                }
            }
            twice += std::mem::take(&mut fast.seen().twice);
            reported.append(&mut covered(&mut fast));
            assert!(reported == truth, "input {input}: only reported {:?}, missing {:?}",
                reported.difference(&truth).map(|((_, pc), depth)| (pc, depth)).collect::<Vec<_>>(),
                truth.difference(&reported).map(|((_, pc), depth)| (pc, depth)).collect::<Vec<_>>());
        }
        if counting {
            let counted = counted(&mut fast);
            let differ: Vec<_> = counts.iter().filter(|(place, n)| counted.get(*place) != Some(n)).map(|((_, pc), n)| (pc, n)).collect();
            assert!(differ.is_empty() && counted.len() == counts.len(), "counts differ at {differ:?}");
        }
        twice
    }

    /// Calls the code number `to`: `first` times with all the gas, then once with the gas in its input.
    fn caller(call: u8, to: u8, first: usize) -> Vec<u8> {
        let mut code = Vec::new();
        for n in 0..=first {
            // no output, no input, and no value
            code.extend([op::PUSH0; 4]);
            if call == op::CALL {
                code.push(op::PUSH0);
            }
            code.extend([op::PUSH1, FIRST + to]);
            if n < first { code.push(op::GAS) } else { code.extend([op::PUSH0, op::CALLDATALOAD]) }
            code.extend([call, op::POP]);
        }
        code.push(op::STOP);
        code
    }

    /// A loop that runs three times and falls out of a JUMPI.
    const LOOP: [u8; 15] = [
        op::PUSH1, 3, op::JUMPDEST, op::PUSH1, 1, op::SWAP1, op::SUB, op::DUP1, op::PUSH0, op::MSTORE, op::DUP1,
        op::PUSH1, 2, op::JUMPI,
        // the block that goes on behind it starts with a second byte for the test of the counts
        op::POP,
    ];
    /// Adds one to slot 0.
    const STORE: [u8; 8] = [op::PUSH0, op::SLOAD, op::PUSH1, 1, op::ADD, op::PUSH0, op::SSTORE, op::PUSH0];
    /// An event of 32 bytes, then the end.
    const LOG: [u8; 5] = [op::PUSH1, 32, op::PUSH0, op::LOG0, op::STOP];
    /// An event of 16384 bytes, which costs more gas than a frame has when it is watched for having little.
    const LONG_LOG: [u8; 6] = [op::PUSH2, 0x40, 0, op::PUSH0, op::LOG0, op::STOP];

    /// Gas from nothing to more than enough, and down again in other steps.
    fn sweep(most: u64) -> impl Iterator<Item = u64> + Clone {
        (0..300).chain((300..most).step_by(41)).chain((0..most).rev().step_by(17))
    }

    #[test]
    fn out_of_gas_at_every_instruction() {
        let victim = [&LOOP[..], &STORE, &LOG].concat();
        for counting in [true, false] {
            let codes = [caller(op::CALL, 2, 0), victim.clone()];
            assert!(same_as_watching_all(&codes, counting, sweep(30_000)) > 0);
        }
        #[cfg(feature = "referee")]
        same_as_the_referee(&[caller(op::CALL, 2, 1), victim], sweep(30_000));
    }

    #[test]
    fn finished_first_then_out_of_gas_at_the_same_depth() {
        let victim = [&LOOP[..], &STORE, &LOG].concat();
        for counting in [true, false] {
            same_as_watching_all(&[caller(op::CALL, 2, 1), victim.clone()], counting, sweep(30_000));
        }
    }

    #[test]
    fn at_two_depths_in_one_call() {
        // the first code hands its input to the third, which calls the victim, and then calls it itself
        let mut top = vec![op::CALLDATASIZE, op::PUSH0, op::PUSH0, op::CALLDATACOPY];
        top.extend([op::PUSH0, op::PUSH0, op::PUSH1, 32, op::PUSH0, op::PUSH0, op::PUSH1, FIRST + 3, op::GAS, op::CALL, op::POP]);
        top.extend(caller(op::CALL, 2, 0));
        let codes = [top, [&LOOP[..], &STORE, &LOG].concat(), caller(op::CALL, 2, 0)];
        same_as_watching_all(&codes, true, sweep(30_000));
    }

    #[test]
    fn deeper_than_the_depths_that_are_marked() {
        // 70 codes hand the input on, the last one calls the victim: counted there, not marked
        let hand_on = |to: u8| {
            let mut code = vec![op::CALLDATASIZE, op::PUSH0, op::PUSH0, op::CALLDATACOPY];
            code.extend([op::PUSH0, op::PUSH0, op::PUSH1, 32, op::PUSH0, op::PUSH0, op::PUSH1, FIRST + to, op::GAS, op::CALL, op::STOP]);
            code
        };
        let mut codes: Vec<Vec<u8>> = (2..=70).map(hand_on).collect();
        codes.push(caller(op::CALL, 71, 0));
        codes.push([&LOOP[..], &STORE, &LOG].concat());
        assert!(same_as_watching_all(&codes, true, (0..300).chain((300..30_000).step_by(499))) > 0);
    }

    #[test]
    fn a_write_in_a_static_call() {
        // at SSTORE, which is watched, and at LOG0, which is not
        let stores = [&LOOP[..], &STORE, &LOG].concat();
        assert_eq!(same_as_watching_all(&[caller(op::STATICCALL, 2, 0), stores], true, [1_000_000, 1_000_000].into_iter()), 0);
        let logs = [&LOOP[..], &LOG].concat();
        assert_eq!(same_as_watching_all(&[caller(op::STATICCALL, 2, 0), logs.clone()], true, [1_000_000, 1_000_000].into_iter()), 2);
        same_as_watching_all(&[caller(op::STATICCALL, 2, 0), logs], true, sweep(3_000));
    }

    #[test]
    fn other_ways_to_stop() {
        let ample = || [1_000_000, 1_000_000, 1_000_000].into_iter();
        let run = |victim: &[u8], counting| same_as_watching_all(&[caller(op::CALL, 2, 0), victim.to_vec()], counting, ample());
        // the stack is empty at the second POP
        let underflow = [op::JUMPDEST, op::PUSH1, 1, op::POP, op::POP, op::STOP];
        assert_eq!(run(&underflow, true), 3);
        // 0x0c is no instruction
        let unknown = [op::JUMPDEST, op::PUSH1, 1, op::POP, 0x0c, op::PUSH1, 1, op::STOP];
        assert_eq!(run(&unknown, true), 3);
        // these end a block, nothing has to be found
        assert_eq!(run(&[op::PUSH1, 1, op::POP, op::INVALID], true), 0);
        assert_eq!(run(&[op::PUSH1, 7, op::JUMP, op::JUMPDEST, op::STOP], true), 0);
        assert_eq!(run(&[op::PUSH0, op::PUSH0, op::REVERT], true), 0);
        // The gas ends at LOG0, in a block that was finished before: without counts there is nothing to find.
        assert_eq!(same_as_watching_all(&[caller(op::CALL, 2, 1), LONG_LOG.to_vec()], false, [5_000].into_iter()), 0);
        assert_eq!(same_as_watching_all(&[caller(op::CALL, 2, 1), LONG_LOG.to_vec()], true, [5_000].into_iter()), 1);
        // With little gas the frame is watched from its start.
        assert_eq!(same_as_watching_all(&[caller(op::CALL, 2, 0), LOG.to_vec()], true, [100, 100].into_iter()), 0);
    }

    /// Calls the codes with these numbers, one after another, with all the gas.
    fn calls(to: &[u8]) -> Vec<u8> {
        to.iter().flat_map(|to| caller(op::CALL, *to, 1)[..9].to_vec()).chain([op::STOP]).collect()
    }

    /// Machines with these codes that share one history.
    fn judged<const N: usize>(codes: &[Vec<u8>]) -> [Machine; N] {
        let base = base(codes);
        std::array::from_fn(|_| {
            let mut machine = Machine::new(base.clone());
            machine.judge(1);
            machine
        })
    }

    #[test]
    fn a_loop_that_goes_round_again_is_new_once() {
        // runs a loop as often as the input says, at least once
        let code = vec![op::PUSH0, op::CALLDATALOAD, op::JUMPDEST, op::PUSH1, 1, op::SWAP1, op::SUB, op::DUP1, op::PUSH1, 2, op::JUMPI, op::STOP];
        let [mut one, mut other] = judged(&[code]);
        // straight through; round once, by the same instructions but another jump; more often
        let new = |machine: &mut Machine, input| call(machine, input).unwrap().new;
        assert_eq!([1, 1, 2, 2, 3, 7].map(|input| new(&mut one, input)), [true, false, true, false, false, false]);
        // what one machine found is not new to another
        assert_eq!([1, 2].map(|input| new(&mut other, input)), [false, false]);
        // and a machine without a history says nothing
        assert!(!call(&mut Machine::new(one.base.clone()), 1).unwrap().new);
    }

    #[test]
    fn a_machine_that_starts_again_is_still_asked_what_is_new() {
        // two ways through, by whether the input is zero
        let code = vec![op::PUSH0, op::CALLDATALOAD, op::PUSH1, 6, op::JUMPI, op::STOP, op::JUMPDEST, op::STOP];
        let [mut machine] = judged(&[code]);
        assert!(call(&mut machine, 0).unwrap().new);
        // as after a panic in a call
        ffi::replace(&mut machine);
        assert_eq!([0, 1, 1].map(|input| call(&mut machine, input).unwrap().new), [false, true, false]);
    }

    /// Adds one to slot 0 and returns it. PUSH0, SLOAD, PUSH1 1, ADD, DUP1, PUSH0, SSTORE, PUSH0, MSTORE,
    /// PUSH1 32, PUSH0, RETURN
    const COUNTER: [u8; 14] = hex!("5f54600101805f555f5260205ff3");

    /// What a C function answers.
    fn answer(function: impl FnOnce(*mut usize) -> *mut u64) -> Vec<u64> {
        let mut len = 0;
        let out = function(&mut len);
        assert!(!out.is_null());
        let words = unsafe { std::slice::from_raw_parts(out, len) }.to_vec();
        unsafe { ffi::evm2_free(out, len) };
        words
    }

    /// The block, sender and target of `first_call`.
    fn words_of_first_call() -> ffi::Writer {
        let (block, tx) = first_call(0);
        let mut out = ffi::Writer::default();
        for number in [block.number, block.timestamp, U256::ZERO, block.base_fee, block.randao, block.gas_limit] {
            out.word(&number);
        }
        out.address(&tx.sender);
        out.address(&tx.target);
        out
    }

    fn ffi_call(machine: *mut Machine) -> Vec<u64> {
        let mut input = words_of_first_call();
        input.word(&U256::ZERO);
        input.u64(10_000_000);
        input.word(&U256::ZERO);
        input.bytes(&[]);
        input.u64(0);
        answer(|len| unsafe { ffi::evm2_machine_call(machine, input.0.as_ptr(), input.0.len(), len) })
    }

    fn ffi_check(machine: *mut Machine) -> Vec<u64> {
        let mut input = words_of_first_call();
        input.u64(10_000_000);
        input.word(&U256::ZERO);
        input.u64(1);
        input.bytes(&[]);
        answer(|len| unsafe { check::evm2_machine_check(machine, input.0.as_ptr(), input.0.len(), len) })
    }

    fn ffi_counts(machine: *mut Machine) -> Vec<u64> {
        answer(|len| unsafe { ffi::evm2_machine_counts(machine, len) })
    }

    fn is_busy(machine: &Machine) -> bool {
        machine.busy.load(std::sync::atomic::Ordering::Acquire)
    }

    /// The value of slot 0 after the last call.
    fn counter(machine: &Machine) -> U256 {
        machine.changes.iter().flat_map(|change| &change.slots).next().expect("it wrote").1
    }

    #[test]
    fn the_slots_of_a_change_are_in_the_order_of_their_keys() {
        // Writes 1 to slots in no order, to one of them twice, then to 2^64 and to the last slot of all.
        let mut code = Vec::new();
        for key in [9, 3, 200, 0, 77, 5, 3, 120, 1, 64] {
            code.extend([op::PUSH1, 1, op::PUSH1, key, op::SSTORE]);
        }
        code.extend([op::PUSH1, 1, op::PUSH20]);
        code.extend(Address::from_word(U256::from(1u128 << 64).into()));
        code.push(op::SSTORE);
        // 0 - 1
        code.extend([op::PUSH1, 1, op::PUSH1, 1, op::PUSH0, op::SUB, op::SSTORE, op::STOP]);
        let mut machine = machine(&[code]);
        assert!(call(&mut machine, 0).unwrap().stop.is_success());
        let change = machine.changes.iter().find(|change| !change.slots.is_empty()).expect("it wrote");
        let mut keys = [0, 1, 3, 5, 9, 64, 77, 120, 200].map(U256::from).to_vec();
        keys.extend([U256::from(1u128 << 64), U256::MAX]);
        assert_eq!(change.slots, keys.into_iter().map(|key| (key, U256::ONE)).collect::<Vec<_>>());
    }

    #[test]
    fn mid_call_panic_through_ffi_recovers_and_serves_next_call() {
        let mut machine = machine(&[COUNTER.to_vec()]);
        machine.count();
        machine.judge(1);
        assert_eq!(ffi_call(&mut machine)[0], 0);
        assert_eq!(ffi_call(&mut machine)[0], 0);
        assert_eq!(counter(&machine), U256::from(2));
        let (uses, busy) = (machine.uses, machine.busy.clone());

        machine.watcher().panic_in_hook = true;
        assert_eq!(ffi_call(&mut machine), [4]);
        assert!(!is_busy(&machine) && !machine.dead);
        assert_eq!(machine.generation, 1);
        assert_eq!(machine.seen().generation, 1);
        assert!(machine.uses > uses);
        assert!(machine.counting && machine.seen().counting && machine.history.is_some());
        assert!(Arc::ptr_eq(&machine.busy, &busy), "whoever used it still does");

        // It starts again from nothing, and that is the state it answers from.
        assert_eq!(ffi_call(&mut machine)[0], 0);
        assert_eq!(counter(&machine), U256::ONE);
        assert!(counted(&mut machine).values().all(|count| *count == 1));
    }

    #[test]
    fn mid_check_panic_through_ffi_recovers_and_serves_next_check() {
        let mut machine = machine(&[COUNTER.to_vec()]);
        machine.watcher().panic_in_hook = true;
        assert_eq!(ffi_check(&mut machine), [4]);
        assert!(!is_busy(&machine) && !machine.dead);
        assert_eq!(machine.generation, 1);
        // One check, which returned 32 bytes and no events.
        let answer = ffi_check(&mut machine);
        assert_eq!(answer, [&[0, 1, 0, 32][..], &[0, 0, 0, 1 << 56], &[0]].concat());
        assert_eq!(ffi_call(&mut machine)[0], 0);
    }

    /// What each function with one word as its answer says of a machine: reset, count, judge, judge alone.
    fn statuses(machine: *mut Machine) -> [u64; 4] {
        unsafe {
            [
                ffi::evm2_machine_reset(machine, std::ptr::null(), 0),
                ffi::evm2_machine_count(machine),
                ffi::evm2_machine_judge(machine, 1),
                ffi::evm2_machine_judge_alone(machine),
            ]
        }
    }

    #[test]
    fn a_dead_machine_says_so_everywhere() {
        let mut machine = machine(&[COUNTER.to_vec()]);
        machine.dead = true;
        // Not even its watcher is there.
        machine.watcher = None;
        for _ in 0..2 {
            assert_eq!(ffi_call(&mut machine), [6]);
            assert_eq!(ffi_check(&mut machine), [6]);
            assert_eq!(ffi_counts(&mut machine), [0, 0]);
            assert_eq!(statuses(&mut machine), [6; 4]);
            assert_eq!(unsafe { ffi::evm2_machine_same_code(&mut machine, 0, 0) }, 0);
        }
        assert!(machine.dead && !is_busy(&machine));
        assert_eq!((machine.uses, machine.generation, machine.counting), (0, 0, false));
        assert!(machine.history.is_none());
    }

    /// The watcher is gone, so `replace` may not ask for it.
    #[test]
    fn a_machine_without_a_watcher_is_replaced() {
        let mut machine = machine(&[COUNTER.to_vec()]);
        machine.forget();
        machine.watcher = None;
        assert_eq!(ffi_call(&mut machine), [4]);
        assert!(!machine.dead);
        assert_eq!(machine.generation, 2);
        assert_eq!(ffi_call(&mut machine)[0], 0);
    }

    /// Here it is the number that overflows.
    #[test]
    #[cfg(debug_assertions)]
    fn a_machine_that_cannot_be_replaced_is_dead() {
        let mut machine = machine(&[COUNTER.to_vec()]);
        machine.seen().generation = u64::MAX;
        machine.watcher().panic_in_hook = true;
        // Not a 4 first: nothing was replaced.
        assert_eq!(ffi_call(&mut machine), [6]);
        assert!(machine.dead && !is_busy(&machine));
        assert_eq!(ffi_call(&mut machine), [6]);
        assert_eq!(statuses(&mut machine), [6; 4]);
    }

    /// The same if it breaks off while it gets another state.
    #[test]
    #[cfg(debug_assertions)]
    fn a_machine_that_cannot_be_replaced_in_a_reset_is_dead() {
        let mut machine = machine(&[COUNTER.to_vec()]);
        machine.generation = u64::MAX;
        assert_eq!(unsafe { ffi::evm2_machine_reset(&mut machine, [1, 2, 3].as_ptr(), 3) }, 6);
        assert!(machine.dead && !is_busy(&machine));
        assert_eq!(ffi_call(&mut machine), [6]);
    }

    #[test]
    fn a_panic_in_a_call_gives_watcher_and_probe_back() {
        #[derive(Clone)]
        struct Nothing;
        impl Inspector<T> for Nothing {}

        let mut machine = machine(&[COUNTER.to_vec()]);
        for probed in [false, true] {
            machine.watcher().panic_in_hook = true;
            let (block, tx) = first_call(0);
            let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| match probed {
                false => drop(machine.call(block, tx, false)),
                true => drop(machine.call_probed(block, tx, false, &Nothing)),
            }));
            let panic = result.unwrap_err();
            assert_eq!(panic.downcast_ref::<&str>(), Some(&"injected mid-call hook panic"));
            assert!(machine.evm.inspector().is_none());
            assert!(machine.watcher.is_some());
            assert_eq!(machine.probe.is_some(), probed);
        }
    }

    /// Another thread uses it, so nothing of it may change, and it stays busy.
    #[test]
    fn a_busy_machine_is_left_alone() {
        let mut machine = machine(&[COUNTER.to_vec()]);
        let busy = ffi::BusyGuard::try_acquire(&machine.busy).unwrap();
        assert_eq!(ffi_call(&mut machine), [7]);
        assert_eq!(ffi_check(&mut machine), [7]);
        assert_eq!(ffi_counts(&mut machine), [0, 0]);
        assert_eq!(statuses(&mut machine), [7; 4]);
        assert_eq!(unsafe { ffi::evm2_machine_same_code(&mut machine, 0, 0) }, 0);
        assert!(is_busy(&machine));
        assert_eq!((machine.uses, machine.generation, machine.counting), (0, 0, false));
        assert!(machine.history.is_none() && !machine.dead);
        drop(busy);
        assert_eq!(ffi_call(&mut machine)[0], 0);
        assert_eq!(statuses(&mut machine), [0; 4]);
    }

    /// The caller hears of it, so it does not take the answers for those of the state that it sent.
    #[test]
    fn a_machine_that_did_not_get_its_state_is_replaced() {
        let mut machine = machine(&[COUNTER.to_vec()]);
        machine.count();
        for _ in 0..2 {
            assert_eq!(ffi_call(&mut machine)[0], 0);
        }
        assert_eq!(counter(&machine), U256::from(2));
        assert_eq!(unsafe { ffi::evm2_machine_reset(&mut machine, [1, 2, 3].as_ptr(), 3) }, 4);
        assert!(!is_busy(&machine) && !machine.dead);
        assert!(machine.counting && machine.seen().counting);
        assert_eq!((machine.generation, machine.seen().generation), (1, 1));
        // It is in the starting state.
        assert_eq!(ffi_call(&mut machine)[0], 0);
        assert_eq!(counter(&machine), U256::ONE);
    }

    /// The machine lives, but it does not do what it was asked to, and the caller has to know.
    #[test]
    fn a_function_without_a_list_says_that_it_failed() {
        let base = base(&[COUNTER.to_vec()]);
        let shared = Arc::as_ptr(&base);
        let mut machine = Machine::new(base.clone());
        machine.watcher = None;
        unsafe {
            assert_eq!(ffi::evm2_machine_count(&mut machine), 1);
            assert_eq!(ffi::evm2_machine_judge_alone(&mut machine), 1);
            assert!(!is_busy(&machine) && !machine.dead);

            // An address, and then an account that does not exist; the same cut off; a slot with its value.
            assert_eq!(ffi::evm2_learn_account(shared, [7, 0, 0, 0, 0].as_ptr(), 5), 0);
            assert_eq!(ffi::evm2_learn_account(shared, [8, 0, 0, 0].as_ptr(), 4), 1);
            assert_eq!(ffi::evm2_learn_slot(shared, [7, 0, 0, 0, 1, 0, 0, 0, 2, 0, 0, 0].as_ptr()), 0);
        }
        let learned = read(&base.learned);
        assert_eq!(learned.accounts.len(), 1);
        assert_eq!(learned.slots.iter().next(), Some((&(Address::with_last_byte(7), U256::ONE), &U256::from(2))));
    }

    #[test]
    fn a_machine_can_be_given_back() {
        let base = base(&[COUNTER.to_vec()]);
        unsafe {
            ffi::evm2_machine_free(std::ptr::null_mut());
            let machine = ffi::evm2_machine_new(Arc::as_ptr(&base));
            assert_eq!(ffi_call(machine)[0], 0);
            assert!(Arc::strong_count(&base) > 1);
            ffi::evm2_machine_free(machine);
            // one that is dead and has no watcher
            let machine = ffi::evm2_machine_new(Arc::as_ptr(&base));
            (*machine).dead = true;
            (*machine).watcher = None;
            ffi::evm2_machine_free(machine);
            // one that another thread uses stays until that is over
            let machine = ffi::evm2_machine_new(Arc::as_ptr(&base));
            let busy = ffi::BusyGuard::try_acquire(&(*machine).busy).unwrap();
            ffi::evm2_machine_free(machine);
            assert_eq!(ffi_call(machine), [7]);
            drop(busy);
            ffi::evm2_machine_free(machine);
        }
        assert_eq!(Arc::strong_count(&base), 1, "nothing of them is left");
    }

    /// `Watched` relies on it when it is dropped.
    #[test]
    fn a_panic_while_another_one_goes_on_is_caught() {
        struct Breaks;
        impl Drop for Breaks {
            fn drop(&mut self) {
                ffi::ffi_guard(|| (), || panic!("the second"))
            }
        }
        let first = std::panic::catch_unwind(|| -> () {
            let _breaks = Breaks;
            panic!("the first")
        });
        assert_eq!(first.unwrap_err().downcast_ref::<&str>(), Some(&"the first"));
    }

    #[test]
    fn a_panic_under_a_lock_does_not_stop_the_others() {
        let base = base(&[COUNTER.to_vec()]);
        let panicked = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| -> () {
            let _learned = write(&base.learned);
            let _histories = lock(&base.histories);
            panic!("under two locks")
        }));
        assert!(panicked.is_err() && base.learned.is_poisoned() && base.histories.is_poisoned());
        let slot = [7, 0, 0, 0, 1, 0, 0, 0, 2, 0, 0, 0];
        assert_eq!(unsafe { ffi::evm2_learn_slot(Arc::as_ptr(&base), slot.as_ptr()) }, 0);
        assert_eq!(read(&base.learned).slots.len(), 1);
        let mut machine = Machine::new(base.clone());
        assert_eq!(unsafe { ffi::evm2_machine_judge(&mut machine, 1) }, 0);
        assert_eq!(ffi_call(&mut machine)[0], 0);
    }

    /// Echidna remembers the first ones of what calls write, so their order must not be that of a hash set.
    #[test]
    fn changes_come_in_the_order_of_their_addresses() {
        // The first code calls these, in an order that is not that of their addresses, and each writes one slot.
        let called = [7, 3, 9, 2, 8, 5, 4, 6];
        let mut first = Vec::new();
        for to in called {
            first.extend([op::PUSH0; 5]);
            first.extend([op::PUSH1, FIRST + to, op::GAS, op::CALL, op::POP]);
        }
        first.push(op::STOP);
        let mut codes = vec![first];
        codes.extend(called.map(|_| vec![op::PUSH1, 1, op::PUSH0, op::SSTORE, op::STOP]));

        let mut machine = machine(&codes);
        call(&mut machine, 0).expect("it runs in evm2");
        let all: Vec<_> = machine.changes.iter().map(|change| change.address).collect();
        assert!(all.is_sorted_by(|a, b| a < b), "{all:?}");
        let wrote: Vec<_> = machine.changes.iter().filter(|change| !change.slots.is_empty()).map(|change| change.address).collect();
        assert_eq!(wrote, (2..=9).map(|n| Address::with_last_byte(FIRST + n)).collect::<Vec<_>>());
    }

    #[test]
    fn the_selftest_catches_its_panic() {
        assert_eq!(unsafe { ffi::evm2_selftest() }, 1);
    }

    #[test]
    fn ffi_truncated_input_does_not_abort() {
        let base = base(&[COUNTER.to_vec()]);
        let shared = Arc::as_ptr(&base);
        // One account with more slots than there is memory for.
        let many_slots = [&[1, 0, 1][..], &[0; 4], &[1 | 8], &[0; 4], &[0], &[1 << 40]].concat();
        for input in [&[][..], &[1], &[1, 0], &[1, 0, 1], &[1, 0, 1, 2, 3], &many_slots] {
            let input = [&[ffi::WIRE_VERSION][..], input].concat();
            assert!(unsafe { ffi::evm2_base_new(input.as_ptr(), input.len()) }.is_null(), "{input:?}");
        }
        assert!(unsafe { ffi::evm2_base_new(std::ptr::null(), 0) }.is_null());

        for input in [&[][..], &[0x0a], &[0x0a, 64], &[0x0a, u64::MAX]] {
            let words = answer(|len| unsafe { precompiles::evm2_precompile(input.as_ptr(), input.len(), len) });
            assert_eq!(words, [0], "{input:?}");
        }
        let words = answer(|len| unsafe { precompiles::evm2_precompile(std::ptr::null(), 0, len) });
        assert_eq!(words, [0]);

        // What cannot be read is not learned, and the other workers can still use the lock.
        assert_eq!(unsafe { ffi::evm2_learn_account(shared, [1].as_ptr(), 1) }, 1);
        assert!(read(&base.learned).accounts.is_empty());

        let mut machine = Machine::new(base.clone());
        let short = [0; 3];
        let call = |len: *mut usize| unsafe { ffi::evm2_machine_call(&mut machine, short.as_ptr(), 3, len) };
        assert_eq!(answer(call), [4]);
        let check = |len: *mut usize| unsafe { check::evm2_machine_check(&mut machine, std::ptr::null(), 0, len) };
        assert_eq!(answer(check), [4]);
        assert_eq!(ffi_call(&mut machine)[0], 0);
    }

    /// A base or machine that could not be made is null, and the caller goes on with it.
    #[test]
    fn nothing_has_no_answers() {
        use std::ptr::{null, null_mut};
        unsafe {
            assert!(ffi::evm2_machine_new(null()).is_null());
            assert_eq!(ffi::evm2_learn_slot(null(), [0; 12].as_ptr()), 6);
            assert_eq!(ffi::evm2_learn_account(null(), [0; 5].as_ptr(), 5), 6);
            assert_eq!(statuses(null_mut()), [6; 4]);
            assert_eq!(ffi::evm2_machine_same_code(null_mut(), 0, 0), 0);
            ffi::evm2_free(null_mut(), 0);
        }
        assert_eq!(ffi_call(null_mut()), [6]);
        assert_eq!(ffi_check(null_mut()), [6]);
        assert_eq!(ffi_counts(null_mut()), [0, 0]);
    }

    #[test]
    fn a_machine_alone_starts_from_nothing() {
        // jumps with the input 1 and not with 0
        let code = vec![op::PUSH0, op::CALLDATALOAD, op::PUSH1, 5, op::JUMPI, op::JUMPDEST, op::STOP];
        let [mut one, mut other] = judged(&[code]);
        let new = |machine: &mut Machine| call(machine, 1).unwrap().new;
        assert_eq!([new(&mut one), new(&mut one), new(&mut other)], [true, false, false]);
        other.judge_alone();
        assert_eq!([new(&mut other), new(&mut other)], [true, false]);
        other.judge_alone();
        assert_eq!([new(&mut other), new(&mut other)], [true, false]);
        // the others do not hear of it
        assert_eq!(one.base.history(1).len(), 3);
    }

    #[test]
    fn a_step_counts_for_its_address_and_its_end() {
        let ends = vec![op::PUSH0, op::CALLDATALOAD, op::PUSH1, 6, op::JUMPI, op::STOP, op::JUMPDEST, op::PUSH0, op::PUSH0, op::REVERT];
        // one code at two addresses is new twice, and at each of them only once
        for to in [&[2u8, 3][..], &[2], &[3], &[2, 2]] {
            let [mut machine] = judged(&[calls(to), ends.clone(), ends.clone()]);
            assert!(call(&mut machine, 0).unwrap().new);
            assert!(!call(&mut machine, 0).unwrap().new);
            // each frame has its start and its end
            let addresses = HashSet::<u8>::from_iter(to.iter().copied()).len();
            assert_eq!(machine.base.history(1).len(), 2 + 3 * addresses);
        }
        // The frame gets as much gas as the input says. It fails at each of its
        // instructions, the last time at RETURN, for the memory, and then it returns there.
        let [mut machine] = judged(&[caller(op::CALL, 2, 0), vec![op::PUSH1, 32, op::PUSH0, op::RETURN]]);
        let new: Vec<u64> = (0..20).filter(|gas| call(&mut machine, *gas).unwrap().new).collect();
        assert_eq!(new, [0, 3, 5, 8]);
        // the caller 2, and of the frame its start and four ends
        assert_eq!(machine.base.history(1).len(), 2 + 5);
    }

    #[test]
    fn a_reverted_frame_keeps_its_steps() {
        let reverts = vec![op::PUSH0, op::PUSH0, op::REVERT];
        // an inner one, and the whole call
        let [mut machine] = judged(&[calls(&[2]), reverts.clone()]);
        assert_eq!([0, 0].map(|input| call(&mut machine, input).unwrap().new), [true, false]);
        assert_eq!(machine.base.history(1).len(), 4);
        let [mut machine] = judged(&[reverts]);
        assert_eq!([0, 0].map(|input| call(&mut machine, input).unwrap().new), [true, false]);
        assert_eq!(machine.base.history(1).len(), 2);
    }

    #[test]
    fn a_call_that_does_not_stay_leaves_no_step() {
        // without an input it ends, with one it asks for a cheatcode that does not exist
        let mut code = vec![op::PUSH0, op::CALLDATALOAD, op::PUSH1, 6, op::JUMPI, op::STOP, op::JUMPDEST];
        code.extend([op::PUSH0, op::PUSH0, op::PUSH0, op::PUSH0, op::PUSH0, op::PUSH20]);
        code.extend(CHEATCODE);
        code.extend([op::GAS, op::CALL, op::STOP]);
        let [mut machine] = judged(&[code.clone()]);
        assert!(call(&mut machine, 1).is_err());
        assert_eq!(machine.base.history(1).len(), 0);
        // so all of it is new to the first call that stays: start, jump, end
        assert!(call(&mut machine, 0).unwrap().new);
        assert_eq!(machine.base.history(1).len(), 3);
        // one that only asks for an answer leaves none either
        let [mut machine] = judged(&[code]);
        let tx = Tx { sender: Address::ZERO, target: Address::with_last_byte(FIRST + 1), input: Bytes::new(), value: U256::ZERO, gas: 100_000, gas_price: U256::ZERO };
        assert!(!machine.call(Block::default(), tx, true).unwrap().new);
        assert!(call(&mut machine, 0).unwrap().new);
        // Two frames stop where nobody watched, so the call runs twice. Only
        // the second run counts: the steps are those of one run.
        let [mut machine] = judged(&[caller(op::CALL, 2, 0), LONG_LOG.to_vec()]);
        assert!(call(&mut machine, 5_000).unwrap().new);
        assert_eq!(machine.seen().twice, 1);
        assert_eq!(machine.base.history(1).len(), 4);
        assert!(!call(&mut machine, 5_000).unwrap().new);
    }

    #[test]
    fn steps_survive_new_numbers_for_the_codes() {
        let [mut machine] = judged(&[calls(&[2]), LOG.to_vec()]);
        assert!(call(&mut machine, 0).unwrap().new);
        // as after too many codes: the machine starts from nothing
        *machine.seen() = Seen::default();
        assert!(!call(&mut machine, 0).unwrap().new);
    }

    #[test]
    fn contracts_made_later_are_at_one_place() {
        // Makes a contract that logs, or another one, by the first byte of the
        // input, and calls it. Each gets an address of its own.
        let runtime = [op::PUSH1, 32, op::PUSH0, op::LOG0, op::STOP];
        let mut init = vec![op::PUSH5];
        init.extend(runtime);
        init.extend([op::PUSH0, op::MSTORE, op::PUSH1, 5, op::PUSH1, 27, op::RETURN]);
        let mut maker = vec![op::PUSH1, init.len() as u8, op::PUSH1, 31, op::PUSH0, op::CODECOPY];
        maker.extend([op::PUSH1, init.len() as u8, op::PUSH0, op::PUSH0, op::CREATE]);
        maker.extend([op::PUSH0, op::PUSH0, op::PUSH0, op::PUSH0, op::PUSH0, op::DUP6, op::GAS, op::CALL, op::POP]);
        maker.push(op::STOP);
        maker.resize(31, op::STOP);
        maker.extend(init);
        let [mut machine] = judged(&[maker]);
        assert!(call(&mut machine, 0).unwrap().new);
        let steps = machine.base.history(1).len();
        // the maker, the creation and the new contract: a start and an end each
        assert_eq!(steps, 6);
        for _ in 0..5 {
            assert!(!call(&mut machine, 0).unwrap().new);
        }
        assert_eq!(machine.base.history(1).len(), steps);
    }

    /// A code that makes a contract with the input as constructor argument, and
    /// calls it. The new contract has the last byte of it as an immutable.
    fn maker_with_argument(metadata: &dyn Fn(u8) -> Vec<u8>) -> Vec<u8> {
        let runtime = [&[op::PUSH1, 0, op::POP, op::STOP], &metadata(1)[..]].concat();
        let len = runtime.len() as u8;
        // copies the runtime to 0 and the argument behind it, puts the last
        // byte of that into the PUSH1, and returns the runtime
        let init = |argument: u8| {
            let mut init = vec![op::PUSH1, len, op::PUSH1, 21, op::PUSH0, op::CODECOPY];
            init.extend([op::PUSH1, 32, op::PUSH1, argument, op::PUSH1, len, op::CODECOPY]);
            init.extend([op::PUSH1, len, op::MLOAD, op::PUSH1, 1, op::MSTORE8, op::PUSH1, len, op::PUSH0, op::RETURN]);
            init
        };
        let head = init(0).len() as u8;
        let mut creation = init(head + len + metadata(2).len() as u8);
        creation[3] = head;
        creation.extend(runtime);
        creation.extend(metadata(2));
        let len = creation.len() as u8;
        let mut maker = vec![op::PUSH1, len, op::PUSH1, 40, op::PUSH0, op::CODECOPY];
        maker.extend([op::PUSH0, op::CALLDATALOAD, op::PUSH1, len, op::MSTORE]);
        maker.extend([op::PUSH1, len + 32, op::PUSH0, op::PUSH0, op::CREATE]);
        maker.extend([op::PUSH0, op::PUSH0, op::PUSH0, op::PUSH0, op::PUSH0, op::DUP6, op::GAS, op::CALL, op::POP, op::STOP]);
        maker.resize(40, op::STOP);
        maker.extend(creation);
        maker
    }

    #[test]
    fn contracts_made_later_with_other_arguments_are_one_code() {
        let metadata = |source: u8| {
            let map = [&b"\xa2\x64ipfs\x58\x22\x12\x20"[..], &[source; 32], b"\x64solc\x43\x00\x08\x1c"].concat();
            [&map[..], &(map.len() as u16).to_be_bytes()].concat()
        };
        let maker = maker_with_argument(&metadata);
        let [mut machine] = judged(&[maker.clone()]);
        assert!(call(&mut machine, 0).unwrap().new);
        // the maker, the creation and the new contract: a start and an end each
        assert_eq!(machine.base.history(1).len(), 6);
        assert!((1..100).all(|input| !call(&mut machine, input).unwrap().new));
        assert_eq!(machine.base.history(1).len(), 6);
        // Coverage has the maker, one creation code, and each new contract.
        assert_eq!(machine.seen().units.len(), 2 + 100);
        same_as_watching_all(&[maker], true, 0..100);
        // without metadata nothing says that they are of one source
        let maker = maker_with_argument(&|_| Vec::new());
        let [mut machine] = judged(&[maker.clone()]);
        assert!((0..100).all(|input| call(&mut machine, input).unwrap().new));
        same_as_watching_all(&[maker], true, 0..100);
    }

    #[test]
    fn the_metadata_at_the_end_of_a_code_comes_first() {
        // the starts that compilers write, each with the bytes before the hash
        let ends: [&[u8]; 4] = [b"\xa1ebzzr0X ", b"\xa2ebzzr0X ", b"\xa2ebzzr1X ", b"\xa2dipfsX\"\x12 "];
        let metadata = |start: &[u8], hash: u8| {
            let map = [start, &[hash; 32]].concat();
            [&map[..], &(map.len() as u16).to_be_bytes()].concat()
        };
        for own in ends {
            let hash = Some(B256::repeat_byte(1));
            let code = [&[op::PUSH0, op::STOP][..], &metadata(own, 1)].concat();
            assert_eq!(coverage::source_hash(&code), hash);
            // data behind it, whose last bytes are no length
            assert_eq!(coverage::source_hash(&[&code[..], &[0xff; 7]].concat()), hash);
            for old in ends {
                let carrier = [&[op::STOP][..], &metadata(old, 2), &metadata(own, 1)].concat();
                assert_eq!(coverage::source_hash(&carrier), hash);
            }
        }
        assert_eq!(coverage::source_hash(&[op::STOP; 40]), None);
        assert_eq!(coverage::source_hash(&[]), None);
    }

    #[test]
    fn a_clone_has_its_address_and_the_code_of_all() {
        // clones of the last code, each with other data behind its program
        let count = 5;
        let clone = |data: u8| {
            let mut code = hex::decode("3d3d3d3d363d3d37610003603736393661000301").unwrap();
            code.extend([0x3d, 0x73]);
            code.extend(Address::with_last_byte(FIRST + count + 2));
            code.extend(hex::decode("5af43d3d93803e603557fd5bf3").unwrap());
            code.extend([data, 0, 3]);
            code
        };
        let to: Vec<u8> = (2..count + 2).collect();
        let mut codes = vec![calls(&to)];
        codes.extend((0..count).map(clone));
        codes.push(vec![op::PUSH0, op::PUSH0, op::RETURN]);
        let [mut machine] = judged(&codes);
        assert!(call(&mut machine, 0).unwrap().new);
        // one unit for the program, not one for each clone
        assert_eq!(machine.seen().units.len(), 3);
        // The caller has a start and an end. A clone has these and a jump, and
        // the implementation, which runs at the address of the clone, too.
        assert_eq!(machine.base.history(1).len(), 2 + count as usize * (3 + 2));
        assert!(!call(&mut machine, 0).unwrap().new);
    }

    #[test]
    fn a_creation_that_stops() {
        // the second code creates a contract from what is behind it: the loop, and 32 bytes of memory as the code
        let init = [&LOOP[..], &[op::PUSH1, 32, op::PUSH0, op::RETURN]].concat();
        let mut maker = vec![op::PUSH1, init.len() as u8, op::PUSH1, 13, op::PUSH0, op::CODECOPY];
        maker.extend([op::PUSH1, init.len() as u8, op::PUSH0, op::PUSH0, op::CREATE, op::POP, op::STOP]);
        assert_eq!(maker.len(), 13);
        maker.extend(init);
        let gas = (0..200).chain((200..32_000).step_by(997)).chain(32_000..33_000).chain((33_000..41_000).step_by(11));
        assert!(same_as_watching_all(&[caller(op::CALL, 2, 0), maker.clone()], true, gas) > 0);
        #[cfg(feature = "referee")]
        same_as_the_referee(&[caller(op::CALL, 2, 0), maker], sweep(41_000));
    }

    /// Like `same_as_watching_all`, with counts that owe nothing to our watcher.
    #[cfg(feature = "referee")]
    fn same_as_the_referee(codes: &[Vec<u8>], inputs: impl Iterator<Item = u64>) {
        let mut fast = machine(codes);
        fast.count();
        let mut referee = referee::Referee::new(fast.base.clone());
        for input in inputs {
            let (block, tx) = first_call(input);
            let done = fast.call(block, tx.clone(), false).expect("it runs in evm2");
            referee.check(&mut fast, &done, block, tx);
        }
        assert_eq!(referee.differ, 0);
    }
}
