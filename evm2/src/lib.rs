//! Runs Echidna's calls in evm2. State in, one call, state changes out.
pub mod cheats;
pub mod coverage;
mod ffi;
mod stack;

use alloy_primitives::{Address, B256, Bytes, KECCAK256_EMPTY, Log, U256, keccak256, map::{HashMap, HashSet}};
use cheats::{CHEATCODE, CONSOLE, Cheat};
use coverage::{Codes, Seen};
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
use std::{fmt, sync::{Arc, Mutex, RwLock, atomic::AtomicBool}};

type T = BaseEvmTypes;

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

struct Db {
    base: Arc<Base>,
    patch: Patch,
    /// The value that was missing, for `Machine::run`: evm2 wraps errors beyond recognition.
    missing: Missing,
}

type Missing = Arc<Mutex<Option<Unsupported>>>;

impl Db {
    fn miss<V>(&self, why: Unsupported) -> Result<V, Unsupported> {
        *self.missing.lock().unwrap() = Some(why.clone());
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
        match self.base.learned.read().unwrap().accounts.get(address) {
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
        let learned = self.base.learned.read().unwrap();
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
    /// The block this frame is in.
    block: u32,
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
    logs: Vec<Log>,
    /// The slots that were read and written since `record()`, in this order.
    accesses: Option<Accesses>,
    abort: Option<Unsupported>,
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
        frame.block = self.seen.enter(frame.unit, depth, frame.block, pc);
    }

    /// A frame that ran out of gas or did something forbidden stopped
    /// somewhere in its last block. That block does not count as reached.
    fn broke_off(&mut self, depth: u16, stop: InstrStop) {
        use InstrStop::*;
        if let Some(frame) = self.frames.get_mut(depth as usize)
            && std::mem::take(&mut frame.running)
            && !matches!(stop, Stop | Return | SelfDestruct | Revert | InvalidFEOpcode | OpcodeNotFound | InvalidJump)
        {
            self.seen.retract(frame.unit, frame.block, depth);
            self.seen.uncount(frame.unit, frame.block);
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
            Cheat::Holds(check) => return if check(input) == Some(true) { Ok(Bytes::new()) } else { Err(bad()) },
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

const WATCHED: [u8; 5] = [op::JUMPDEST, op::JUMPI, op::SLOAD, op::SSTORE, op::EXTCODESIZE];

impl Inspector<T> for Watcher {
    fn inspector_config(&self) -> InspectorConfig {
        InspectorConfig::new().with_steps(OpcodeSet::from_iter(WATCHED))
    }

    fn initialize_interp(&mut self, interp: &mut Interpreter<'_, '_, T>) {
        let message = interp.message();
        let depth = message.depth;
        let code = &message.code;
        let unit = self.seen.unit(&self.base.codes, message.kind.is_create(), code.hash_slow(), code.original_byte_slice());
        *self.frame(depth) = Frame { unit, block: coverage::START, running: true, ..Frame::default() };
        self.enter(0, depth);
    }

    #[inline]
    fn step(&mut self, interp: &mut Interpreter<'_, '_, T>) {
        match interp.opcode() {
            op::JUMPDEST => self.enter(interp.pc(), interp.message().depth),
            // Not taken. A JUMPDEST right behind it is seen on its own.
            op::JUMPI if interp.stack().peek(1).is_some_and(|c| c.is_zero()) => {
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

    fn call_end(&mut self, _: &mut Interpreter<'_, '_, T>, message: &Message<T>, result: &mut MessageResult<T>) {
        self.broke_off(message.depth, result.stop);
    }

    fn create_end(&mut self, _: &mut Interpreter<'_, '_, T>, message: &Message<T>, result: &mut MessageResult<T>) {
        self.broke_off(message.depth, result.stop);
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

/// How an account differs after a call.
pub struct Change {
    pub address: Address,
    pub info: AccountInfo,
    pub created: bool,
    pub new_code: bool,
    pub slots: Vec<(U256, U256)>,
}

/// Reads the changes of a call out of the journal, whose first entry for an
/// account or slot has the value from before the call.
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
        let slots = changed.remove(&address).unwrap_or_default();
        let Some(info) = info else { continue };
        let same = before.as_ref().is_none_or(|before| before.as_ref() == Some(&info));
        // An address that was only touched is not an account, unless it has slots now.
        let nothing = same || before == Some(None) && info.is_empty();
        if nothing && slots.is_empty() {
            continue;
        }
        let new_code = before.is_some_and(|before| before.map(|b| b.code_hash).unwrap_or(KECCAK256_EMPTY) != info.code_hash);
        out.push(Change { address, info, created, new_code, slots });
    }
    out
}

/// The block as the contracts see it.
#[derive(Clone, Copy, Default)]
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
    /// Unit and pc of the last instruction.
    pub last: (u32, u32),
}

/// One worker's machine. Calls build on each other until `reset`.
pub struct Machine {
    evm: Evm<'static, T>,
    base: Arc<Base>,
    /// Whether it counts how often each block is entered.
    counting: bool,
    /// Here between calls, inside `evm` during a call.
    watcher: Option<Box<Watcher>>,
    /// The changes of the last successful call.
    changes: Vec<Change>,
    missing: Missing,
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
        let missing = Missing::default();
        let evm = Evm::<T>::new_with_execution_config(
            evm2::ExecutionConfig::for_spec_and_version(SpecId::OSAKA, version),
            SpecId::OSAKA,
            BlockEnv::<T>::default(),
            TxRegistry::new(),
            evm2::evm::Db::new(Db { base: base.clone(), patch: Patch::default(), missing: missing.clone() }),
            Precompiles::base(SpecId::OSAKA),
        );
        let watcher = Watcher {
            base: base.clone(),
            frames: Vec::new(),
            seen: Seen::default(),
            logs: Vec::new(),
            accesses: None,
            abort: None,
        };
        Self {
            evm,
            base,
            counting: false,
            watcher: Some(Box::new(watcher)),
            changes: Vec::new(),
            missing,
            busy: Default::default(),
            stack: stack::Stack::new(),
        }
    }

    /// Back to the starting state, except for what `patch` says.
    pub fn reset(&mut self, patch: Patch) {
        self.evm.state_mut().clear_transaction_state();
        self.evm.set_database(evm2::evm::Db::new(Db { base: self.base.clone(), patch, missing: self.missing.clone() }));
    }

    fn seen(&mut self) -> &mut Seen {
        &mut self.watcher.as_mut().expect("between calls").seen
    }

    /// From now on count how often each block is entered.
    pub fn count(&mut self) {
        self.counting = true;
        self.seen().counting = true;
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
        self.changes.clear();
        self.seen().before_call();
        let result = self.run(block, tx);
        match &result {
            Ok(_) if ask => self.seen().undo(),
            Ok(done) if done.stop.is_success() => {
                self.changes = changes(self.evm.state_mut());
                self.evm.state_mut().commit_transaction();
            }
            Ok(_) => {}
            Err(_) => self.seen().undo(),
        }
        if let (Ok(done), false) = (&result, ask) {
            self.seen().keep(done.stop == InstrStop::Revert);
        }
        self.evm.state_mut().clear_transaction_state();
        result
    }

    fn run(&mut self, block: Block, tx: Tx) -> Result<Done, Unsupported> {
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
        self.missing.lock().unwrap().take();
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
            input: MessageInput::from(tx.input),
            value: tx.value,
            code,
            ..Default::default()
        };
        self.evm.set_inspector(self.watcher.take().expect("between calls"));
        let result = self.stack.run(|| Host::execute_message(&mut self.evm, &mut message));
        let watcher = self.watcher.insert(*self.evm.clear_inspector_as::<Box<Watcher>>().expect("set above"));
        let logs = std::mem::take(&mut watcher.logs);
        watcher.accesses = None;
        if let Some(why) = watcher.abort.take() {
            return Err(why);
        }
        if let Some(why) = self.missing.lock().unwrap().take() {
            return Err(why);
        }
        let result = result.unwrap_or_else(|error| panic!("evm2 failed: {error}"));
        if !matches!(result.stop, InstrStop::Stop | InstrStop::Return | InstrStop::Revert) {
            return Err(Unsupported::Stopped(result.stop));
        }
        let top = &watcher.frames[0];
        let code = &watcher.seen.units[top.unit as usize].code;
        let last = (top.unit, code.blocks.get(top.block as usize).map_or(0, |block| block.last));
        let env = self.evm.block();
        Ok(Done {
            stop: result.stop,
            gas_left: result.gas.remaining(),
            output: result.output,
            logs,
            number: env.number,
            timestamp: env.timestamp,
            last,
        })
    }

    pub fn new_blocks(&mut self) -> usize {
        let seen = self.seen();
        seen.edges.clear();
        for (unit, ..) in &seen.blocks {
            seen.units[*unit as usize].sent = true;
        }
        seen.blocks.drain(..).count()
    }
}
