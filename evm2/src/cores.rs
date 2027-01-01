//! The C interface of the Foundry core: Foundry's fuzzer (`foundry-core/`) decides the calls of a
//! worker, Echidna runs the campaign. A worker of this kind has one core beside its machine.
//!
//! What Haskell does with one worker:
//!
//! ```text
//! evm2_core_new                       once, after setUp
//! evm2_core_import                    for each sequence of the start corpus, in every worker
//! again and again, one run each:
//!     evm2_core_begin                 Echidna goes back to the state after setUp
//!     until evm2_core_next says that the run has its calls (it may be fewer than `seqLen`):
//!         evm2_core_next              gives the next call
//!         evm2_core_call              runs it in the machine, and the core learns what it did
//!           or, if hevm had to run it: evm2_core_tell_plain
//!     evm2_core_end
//! evm2_core_stats                     whenever a report wants it
//! evm2_core_free                      once
//! ```
//!
//! Only the calls that `evm2_core_next` gave go through `evm2_core_call`, each of them once. All
//! others (questions of tests, imports of the cluster, replays) go through `evm2_machine_call` on
//! the same machine as before, also between `next` and `call`; the core does not see them.
//!
//! # Lists of words
//!
//! As in `ffi.rs` everything is a list of 64-bit words. In the layouts below
//! - *word*: one of them. A flag is a word that is 0 or 1. A count is a word.
//! - *number*, *address*: four words, the lowest first.
//! - *bytes*, *text*: the length in bytes in one word, then the bytes, eight in a word.
//! - *maybe X*: the word 0, or the word 1 and X behind it.
//! - *list of X*: a count, then so many X.
//! - *call*: sender (address), target (address), value (number), seconds to wait before it
//!   (number), blocks to wait before it (number), gas price (number), calldata (bytes).
//!
//! # Answers
//!
//! Inputs belong to the caller and are not read after the function returns. Answers belong to the
//! caller, who gives them back to `evm2_free` with the length from `out_len`; they are never null.
//! The first word of an answer says how it went. 0 is always: as asked. The others are said at
//! each function, except for these three, which mean the same everywhere:
//!
//! 5: the core failed. What follows is a text for the user. That is a mistake in the core, an input
//! that it cannot use, or a call of these functions in a wrong order. After it the core is of no
//! use: every function but `evm2_core_free` answers 5 with the same text. The worker should say so
//! and stop, or go on as an echidna worker. The cores and machines of the
//! other workers are as good as before.
//!
//! 6, and nothing else, only of the functions that get a machine: there is none, or it broke off and no
//! new one could be made. Nothing runs on it any more. The worker needs another machine and another core.
//!
//! 7, and nothing else: another thread uses the core or the machine now. That is a mistake of the
//! caller. Nothing was done, and the other thread goes on undisturbed.
//!
//! A panic does not end the process, here or in `ffi.rs`. What is no panic still does, and no answer
//! comes then: a stack past its end, no memory, an abort in the C code of a dependency.
//!
//! A core may be used by one operating-system thread now and by another one later.
use crate::{
    Base, Block, Done, Machine, Tx, Unsupported,
    cheats::{CHEATCODE, CONSOLE},
    exchange::Mail,
    ffi::{
        BusyGuard, Reader, Writer, answers, ffi_guard, ffi_guard_with, not_done, read_call, reader, recover_or_kill,
        with_machine, write_coverage, write_end, write_result,
    },
    is_precompile,
    observed::{self, Collector, collected, collector},
    read,
};
use alloy_dyn_abi::{DynSolType, DynSolValue, Specifier};
use alloy_json_abi::{AbiItem, JsonAbi, StateMutability};
use alloy_primitives::{Address, B256, Bytes, I256, U256, address, keccak256, map::{HashMap, HashSet}};
use foundry_core::{
    Account, Build, Call, CallRecord, Compared, Core, Fixture, Literals, Rerun, RunStart, Settings, Start, State, Target, Told, Wants,
};
use std::{
    any::Any,
    panic::{AssertUnwindSafe, catch_unwind},
    sync::{Arc, atomic::AtomicBool},
};

/// What Haskell holds.
pub struct Hosted {
    /// Or why there is none any more.
    working: Result<Working, String>,
    busy: Arc<AtomicBool>,
}

/// A core at work. Nothing in it points into the machine.
struct Working {
    core: Core,
    /// The types of the arguments of each function that it may call.
    arguments: HashMap<(Address, [u8; 4]), DynSolType>,
    /// Copied for each call; the copy collects what the call did.
    collector: Collector,
    /// The same for the calls of a file. It also collects what they compare, for the first worker.
    file_collector: Collector,
    /// The most ether that a call sends.
    max_value: U256,
    /// Whether a call that `vm.assume` ends is rejected.
    rejects: bool,
    depth: u32,
    /// How many calls the run still has.
    left: u32,
    /// The call that `next` gave, until the core knows what it did.
    handed: Option<Call>,
    /// The last call was rejected.
    rejected: bool,
    /// How many calls the run has, and how many of these are the replay of a file or a find.
    made: usize,
    replayed: usize,
    /// The run found something by a call of its own, not by one of a replay.
    found: bool,
    /// A run was begun, so what is given from now on is not of the start corpus.
    started: bool,
    /// How many sequences it was given, also those that it left out.
    given: u64,
    /// What it shares with the other workers.
    mail: Mail,
    /// How many runs began at a saved state, and at which ones.
    from_saved: u64,
    began_at: HashSet<u32>,
    ways: Option<Ways>,
    /// For whole runs without Haskell. Not here while such runs are made.
    runs: Option<Runs>,
}

mod runs;
use runs::Runs;

/// The calls that lead to each saved state. Without waits the core leaves out the reverted ones, as
/// Foundry does, also those whose `warp` or `roll` stays (`foundryKeepsTimeOfReverts`). With waits it
/// has them all itself.
#[derive(Default)]
struct Ways {
    /// To the present state.
    here: Vec<Call>,
    to: HashMap<u32, Vec<Call>>,
}

/// How many runs long a sequence can be: before a saved state are at most the calls of four runs
/// (foundry-core/core/src/snapshot.rs, `MAX_PREFIX_DEPTHS`), and then comes a run.
const LONGEST: usize = 5;

/// Why evm2 did not run a call.
enum NotRun {
    /// The machine is a new one, or dead.
    BrokeOff,
    Unsupported(Unsupported),
}

enum Next {
    Call(Call),
    Finished,
    GivenUp,
}

/// Makes a core. Call it once for each worker of this kind, when the state after setUp is known.
///
/// `base` is the one that the worker's machine was made with. The core reads the accounts and slots
/// after setUp from it and keeps no pointer to it.
///
/// Input:
/// - Settings
///   1. number of this worker (word), counted from 0 among the foundry workers only. Foundry gives
///      the first one and the last one of three or more work of their own.
///   2. how many foundry workers there are (word)
///   3. the seed of the campaign (number), the same for all: each worker makes its own from it
///   4. calls in a run (word), Echidna's `seqLen`
///   5. longest wait before a call in seconds (maybe word), Echidna's `maxTimeDelay`; nothing: no waits
///   6. longest wait before a call in blocks (maybe word), `maxBlockDelay`
///   7. most ether that a call sends (maybe number), `maxValue`; amounts above it are cut to it
///   8. highest gas price (maybe word), `maxGasprice`; nothing: 0 for every call
///   9. how many values the dictionary holds (maybe word); nothing: Foundry's limit, 9,830,400
///   10. how many addresses (maybe word); nothing: 15,728,640
///   11. how many literals (maybe word); nothing: 6,553,600
///   12. runs from saved states (flag), as in Foundry. The core says which states the caller keeps:
///       see `evm2_core_call` and `evm2_core_begin`.
///   13. calls between contracts are reused as calls of their own (flag). 0 for now, 1 is refused.
///   14. a call that `vm.assume` ends is *rejected*, as in Foundry (flag). 0 for now: it counts as
///       reverted, see `evm2_core_tell_plain`.
///   15. optimization (list of: address, calldata as bytes): functions whose returned value the core
///       tries to make as large as possible. Empty for now, others are refused.
/// - Senders (list of address), Echidna's `sender`. Empty: any address, as in forge.
/// - Targets (list of target). A target is
///   1. its address (address)
///   2. its name (text), for messages
///   3. its functions and events as Solidity writes them, without names of parameters (list of
///      text): `function set(uint256,(address,bool)[]) payable returns (uint256,bytes)`,
///      `event Moved(address indexed,uint256)`, `event Raw(bytes32) anonymous`. The functions are
///      all that may be called, also if one only reads; so `view` and `pure` are not written.
///      From what they return and from the events the core learns which type a value has.
///      Names of parameters are allowed, `function set(uint256 amount)`. Instead of such a text a
///      function or event may be the entry of the compiler's ABI, as JSON: a text that begins with
///      `{`. Then `view` and `pure` in it do not count. Fixtures need the names, enums the JSON.
/// - Literals: the constants of the source, as they stand there. The core finds the types.
///   1. numbers (list of number)
///   2. strings (list of bytes), without the quotes, escapes resolved
///   3. byte strings, `hex"..."` (list of bytes)
/// - What follows may be missing from any point on. A missing or empty list changes nothing.
/// - Exchange (flag, missing: 1): the foundry workers whose cores were made with
///   the same `base` pass on what they find, see `exchange.rs`. Nothing else is needed for it. 0
///   keeps their finds apart, as in forge. The start corpus they share in any case. With either of
///   them the calls of a worker depend on how fast the others are.
/// - Typed constants (list of: type as text, value as number): what an expression of the source is
///   worth and which type it has. The value is the word that the ABI writes for it: `-5` as int256 is
///   2^256 - 5, and a `bytes4` stands in the four highest bytes. Give one entry for each
///   1. address that is written as such in the source, or as `address(<constant>)`: `address`
///   2. cast of a constant, `uint8(7)`, `int128(-1)`, `bytes4(0x12345678)`: the type of the cast
///   3. `type(T).max` and `type(T).min`: T
///   4. constant arithmetic, `2 ** 10 - 1` or `-5`: `uint256`, or `int256` if the result is negative
///   5. `keccak256("...")`: `bytes32`
///   What stands inside such an expression belongs to the numbers above as well, but an address does
///   not. If this list has an entry, no number is taken for an address by its size any more.
/// - Enums (list of: name as text, how many values it has as word): `Contract.Kind`, or `Kind` if it
///   stands outside of contracts. All of them may be given; a name with two different counts is left
///   out. An enum is only seen in a function that is given as the compiler's ABI writes it, because
///   the name of the enum is in `internalType`.
/// - Libraries (list of address): the ones that were deployed for linking. They do not become
///   arguments.
/// - Fixtures (list of fixture): the functions of the test contract whose name begins with
///   `fixture`, also the getters of public arrays. Call them after setUp, keep nothing of the call,
///   and leave out what reverts. They are values for the parameters of all targets that have their
///   name: `fixture_amount` and `fixtureAmount` for `amount`. So the functions of the targets need the
///   names of their parameters. A fixture is
///   1. the name of the function (text)
///   2. the type that it returns (text): `uint256[]`, or for a getter `uint256`. Leave out a function
///      that returns none or several.
///   3. whether it is a getter with an index (flag)
///   4. what it returned (list of bytes): one answer, or for a getter those for 0, 1, 2 and so on until
///      the first one that reverts. Forge has no limit there; the caller should have one.
///
/// Where this stands in the output of solc, all of it in the AST but the ABI (seen with 0.8.38). Forge
/// takes the constants from the project's own sources only, the enums from all.
/// - a number: `Literal` of the kind `number`, whose `typeDescriptions.typeString` is `int_const N`.
///   `N` has units like `days` in it. If the type is `address`, it is a typed constant and `value` has it.
/// - a string: `Literal` of the kind `string` or `hexString`, `hexValue` has the bytes
/// - 2.: `FunctionCall` of the kind `typeConversion`; its `typeString` is the type, `arguments[0]` the
///   constant
/// - 3.: `MemberAccess` with the `memberName` `max` or `min` and `type(T)` as `typeString` of its
///   `expression`
/// - 4.: `UnaryOperation` or `BinaryOperation` with the `typeString` `int_const N`. Of a long `N` solc
///   omits digits in the middle: work it out or leave it out.
/// - 5.: `FunctionCall` whose `expression.name` is `keccak256`, with a `Literal` as argument
/// - an enum: `EnumDefinition`, `canonicalName` and the length of `members`
/// - a function: its entry in the `abi` of the contract, as it is
///
/// Answer: 0, then the core as one word, which is a pointer for the functions below.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_core_new(base: *const Base, input: *const u64, len: usize, out_len: *mut usize) -> *mut u64 {
    let make = || {
        let base = unsafe { base.as_ref() }.ok_or("there is no base")?;
        Working::new(base, unsafe { reader(input, len) })
    };
    let body = || {
        let made = catch_unwind(AssertUnwindSafe(make)).unwrap_or_else(|panic| Err(text(&*panic)));
        let out = match made {
            Ok(working) => {
                let core = Hosted { working: Ok(working), busy: Default::default() };
                ok(|out| out.u64(Box::into_raw(Box::new(core)) as u64))
            }
            Err(why) => failed(&why),
        };
        out.0
    };
    unsafe { ffi_guard_with(out_len, broke_off, body) }
}

/// Gives the core a sequence that another campaign or the cluster found. Call it between two runs or
/// before the first one. What it is given before the first one is the start corpus.
///
/// Give the whole start corpus to every foundry worker, in the same order. They share the work: each
/// sequence is replayed once, in a run of the worker that comes to it first, and then all of them
/// know what it reached and may change it, as if each had replayed all. As in forge a sequence of the
/// start corpus is always kept, and one that is given later only if it reaches something new to the
/// worker. A worker that stops leaves its sequence to another one.
///
/// Input: list of call. The first one starts from the state after setUp. A sequence is left out if it
/// is empty, longer than the longest one that a run from a saved state can leave (five times setting
/// 4), or has no call that this core could have made itself. Its other calls
/// (another target, function or sender) run as they are, because the state that they lead to may be
/// what the sequence is about. They also turn up in runs that are made from the sequence, always
/// with the same arguments. The caller has to leave out sequences that create a contract, and to add
/// a wait without a call to the wait of the next call.
///
/// Answer: 0, then 0 if the sequence was left out, otherwise 1 (word).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_core_import(core: *mut Hosted, input: *const u64, len: usize, out_len: *mut usize) -> *mut u64 {
    let import = |core: &mut Working| {
        let mut input = unsafe { reader(input, len) };
        let calls = (0..input.count()).map(|_| read_core_call(&mut input)).collect();
        let taken = core.import(calls);
        Ok(ok(|out| out.u64(taken as u64)))
    };
    unsafe { answer(core, out_len, import) }
}

/// Begins a run. Call it when a worker starts a new sequence. If the last run was not ended, it is
/// dropped as with `evm2_core_end(core, 0)`.
///
/// Answer: 0, then
/// 1. the saved state to start from (maybe word): a number that an answer of `evm2_core_call` gave.
///    It was not dropped since, and is not dropped during this run. Nothing: the run starts from the
///    state after setUp, as always without setting 12.
/// 2. the calls that lead to that state from the state after setUp (list of call), for an Echidna
///    that did not keep it. They are not told to the core. Without waits (settings 5 and 6) reverted
///    calls are left out, because they change nothing.
/// 3. the sequence of the start corpus that this run replays (maybe word): which call of
///    `evm2_core_import` gave it, counted from 0, also those calls that answered 0. Of a sequence
///    that was given twice it is the first one. The number means the same in all workers, because
///    they were given the same ones in the same order. Nothing for every other run, also for one
///    that is made from such a sequence.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_core_begin(core: *mut Hosted, out_len: *mut usize) -> *mut u64 {
    let begin = |core: &mut Working| {
        core.no_run_is_open()?;
        let start = core.begin();
        Ok(ok(|out| {
            maybe(out, start.saved_state.map(u64::from));
            out.u64(start.prefix.len() as u64);
            start.prefix.iter().for_each(|call| write_core_call(out, call));
            maybe(out, core.mail.place());
        }))
    };
    unsafe { answer(core, out_len, begin) }
}

/// The next call of the run. After a 0 the core waits for exactly one `evm2_core_call` that ends
/// with 0, or one `evm2_core_tell_plain`, before the next `evm2_core_next` or `evm2_core_end`.
/// The one exception is a worker that is stopped: see `evm2_core_end`.
///
/// Answer:
/// - 0, then the call. Its value is cut to setting 7. The waits come before the call and stay also
///   if it reverts, as in Echidna. Behind the call: 1 if its calldata is exactly what the ABI writes
///   for the arguments of a function given above. 0 if not, or if that is not known: Foundry also
///   changes single bytes of the calldata, and the call of a file can have any.
/// - 1: the run has its calls. The replay of a given sequence ends with the sequence.
/// - 2: the run is over, because more than 65,536 of its calls were rejected. Only with setting 14.
///
/// Any other run has as many calls as setting 4 says; a rejected call is not one of them.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_core_next(core: *mut Hosted, out_len: *mut usize) -> *mut u64 {
    let next = |core: &mut Working| {
        core.no_run_is_open()?;
        let mut out = Writer::default();
        match core.next()? {
            Next::Call(call) => {
                out.u64(0);
                write_core_call(&mut out, &call);
                out.u64(core.arguments_of(&call).is_some() as u64);
            }
            Next::Finished => out.u64(1),
            Next::GivenUp => out.u64(2),
        }
        Ok(out)
    };
    unsafe { answer(core, out_len, next) }
}

/// Runs the call that `evm2_core_next` gave and tells the core what it did. Call it in place of
/// `evm2_machine_call`, for this one call.
///
/// Input: as for `evm2_machine_call`, with the block after the wait. Sender, target, value and
/// calldata have to be those of the call; gas and block are the caller's choice. The last word, the
/// mode, is 0 or 1 (report all coverage again), not 2. As before every call, the machine gives the
/// sender the value first.
///
/// Answer: that of `evm2_machine_call`, word for word, with the same meaning:
/// - 0, then the result, the changes and Echidna's coverage. The core was told. Behind all that
///   follows what the core says, which a caller who does not need it may leave unread:
///   1. the call reached something new for Foundry (flag)
///   2. keep the state after this call, with its block, under this number (maybe word). Only with
///      setting 12. No number comes twice. A failed test makes no difference: Foundry keeps such a
///      state too, as long as one of its tests still holds.
///   3. drop the states with these numbers (list of word). Only with setting 12.
/// - 1, 2: an account or a slot of the live chain is missing. The core was not told. Learn it and
///   call again with the same input.
/// - 3, 4: evm2 cannot do this call, or broke off and the machine starts again from nothing. The
///   core was not told. hevm runs the call, then `evm2_core_tell_plain`.
/// - 5: the core failed, and here the machine too starts again from nothing, as after a 4. Of the
///   call nothing stays; run it as any other call.
/// - 6, 7: as everywhere. The core was not told.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_core_call(
    core: *mut Hosted,
    machine: *mut Machine,
    input: *const u64,
    len: usize,
    out_len: *mut usize,
) -> *mut u64 {
    let call = |core: &mut Working, machine: &mut Machine| core.call(machine, unsafe { reader(input, len) });
    unsafe { answer_with_machine(core, machine, out_len, call) }
}

/// Tells the core about the call that `evm2_core_next` gave when hevm ran it, that is after a 3 or 4
/// of `evm2_core_call`. The core learns less from it than from a call in evm2: no events, slots or
/// coverage, so such a call is never new to Foundry.
///
/// Input: how it ended (word): 0 it ended well, 1 it reverted or stopped with an error, 2
/// `vm.assume` ended it; then what it returned (bytes).
///
/// Without setting 14 the core takes 2 as 1: the call has its place in the run, and its wait stays.
/// With it the call is rejected: neither its wait nor anything else of it may stay, and
/// `evm2_core_next` gives another one in its place.
///
/// Answer: 0, then the same three things behind the answer of `evm2_core_call`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_core_tell_plain(core: *mut Hosted, input: *const u64, len: usize, out_len: *mut usize) -> *mut u64 {
    let tell = |core: &mut Working| {
        let mut input = unsafe { reader(input, len) };
        let (outcome, output) = (input.u64(), input.bytes());
        let told = core.tell_plain(outcome, output)?;
        Ok(ok(|out| write_told(out, &told)))
    };
    unsafe { answer(core, out_len, tell) }
}

/// Ends a run. The core decides whether to keep it, and forgets what it learned from it for its
/// dictionary, as Foundry does.
///
/// `completed`: 1 when the run is to be kept if it brought something new. That is so for each run
/// whose calls were all made, also if a test failed in it, and for a run that Echidna ended before.
/// 0 when the worker was stopped in the middle of a call: nothing of the run is kept. That also ends
/// a run of `evm2_core_runs`, but only for a worker that is done: its machine still takes for known
/// what that run reached.
///
/// Answer: 0, then how many sequences the core added to its corpus (word).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_core_end(core: *mut Hosted, completed: u64, out_len: *mut usize) -> *mut u64 {
    let end = |core: &mut Working| {
        match &mut core.runs {
            Some(runs) if completed == 0 => runs.forget_open_run(),
            _ => core.no_run_is_open()?,
        }
        let kept = core.end(completed != 0)?;
        Ok(ok(|out| out.u64(kept as u64)))
    };
    unsafe { answer(core, out_len, end) }
}

/// Numbers for the status and the end report. Not while another function runs with this core, so
/// the worker itself has to ask.
///
/// Answer: 0, then fifteen words: runs, calls (both without the replays of given sequences),
/// sequences in the corpus, how many of these are favored, edges reached, values in the dictionary,
/// addresses in it, saved states; finds that this worker passed on to the others, that it received,
/// and that it never saw because too many waited for it; sequences of the start corpus that it does
/// not know yet, and how many there are; runs that began at a saved state, and at how many
/// different ones.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_core_stats(core: *mut Hosted, out_len: *mut usize) -> *mut u64 {
    let stats = |core: &mut Working| {
        let stats = core.core.stats();
        let sizes = [stats.corpus, stats.favored, stats.edges, stats.values, stats.addresses, stats.saved_states];
        let mail = &core.mail;
        Ok(ok(|out| {
            out.0.extend([stats.runs, stats.calls]);
            out.0.extend(sizes.map(|size| size as u64));
            out.0.extend([mail.sent, mail.received, mail.dropped()]);
            out.0.extend(mail.files_left());
            out.0.extend([core.from_saved, core.began_at.len() as u64]);
        }))
    };
    unsafe { answer(core, out_len, stats) }
}

/// Call it once, when the worker is done. The pointer is of no use afterwards. Null is allowed.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_core_free(core: *mut Hosted) {
    ffi_guard(|| (), || {
        if !core.is_null() {
            drop(unsafe { Box::from_raw(core) });
        }
    })
}

/// The answer 5.
fn failed(why: &str) -> Writer {
    let mut out = Writer::default();
    out.u64(answers::CORE_FAILED);
    out.bytes(why.as_bytes());
    out
}

/// The same after a panic that `with` did not see.
fn broke_off() -> Vec<u64> {
    failed("the Foundry core broke off: evm2 panicked").0
}

/// The answer 0 and what `more` writes behind it.
fn ok(more: impl FnOnce(&mut Writer)) -> Writer {
    let mut out = Writer::default();
    out.u64(0);
    more(&mut out);
    out
}

fn maybe(out: &mut Writer, value: Option<u64>) {
    out.u64(value.is_some() as u64);
    value.into_iter().for_each(|value| out.u64(value));
}

/// Lets a core do something. If it fails or panics, it is gone, and only the text stays.
unsafe fn with(core: *mut Hosted, work: impl FnOnce(&mut Working) -> Result<Writer, String>) -> Writer {
    if core.is_null() {
        return failed("there is no core");
    }
    let Some(_busy) = BusyGuard::try_acquire(unsafe { &(*core).busy }) else { return Writer(vec![answers::BUSY]) };
    let core = unsafe { &mut *core };
    let result = match &mut core.working {
        Ok(working) => {
            catch_unwind(AssertUnwindSafe(|| work(working))).unwrap_or_else(|panic| Err(text(&*panic)))
        }
        Err(why) => return failed(why),
    };
    result.unwrap_or_else(|why| {
        let out = failed(&why);
        core.working = Err(why);
        out
    })
}

unsafe fn answer(
    core: *mut Hosted,
    out_len: *mut usize,
    work: impl FnOnce(&mut Working) -> Result<Writer, String>,
) -> *mut u64 {
    unsafe { ffi_guard_with(out_len, broke_off, || with(core, work).0) }
}

/// The same for what a core does with its machine. If the core fails, the machine too starts again from
/// nothing: it may have broken off while a call waited, or while it ran another one.
unsafe fn answer_with_machine(
    core: *mut Hosted,
    machine: *mut Machine,
    out_len: *mut usize,
    work: impl FnOnce(&mut Working, &mut Machine) -> Result<Writer, String>,
) -> *mut u64 {
    let with_both = |machine: &mut Machine| {
        let out = unsafe { with(core, |core| work(core, machine)) }.0;
        if out[0] == answers::CORE_FAILED {
            recover_or_kill(machine);
        }
        // It may have died just now. Then that is the answer, whatever the core says.
        if machine.dead { vec![answers::DEAD] } else { out }
    };
    let body = || unsafe { with_machine(machine, with_both) }.or_code().unwrap_or_else(|code| vec![code]);
    unsafe { ffi_guard_with(out_len, broke_off, body) }
}

/// What a panic said.
fn text(panic: &(dyn Any + Send)) -> String {
    let text = panic.downcast_ref::<String>().map(String::as_str).or_else(|| panic.downcast_ref::<&str>().copied());
    format!("the Foundry core broke off: {}", text.unwrap_or("no reason given"))
}

/// A *call* of the interface.
fn write_core_call(out: &mut Writer, call: &Call) {
    out.address(&call.sender);
    out.address(&call.target);
    for number in [call.value, call.wait_seconds, call.wait_blocks, call.gas_price.map(U256::from)] {
        out.word(&number.unwrap_or_default());
    }
    out.bytes(&call.calldata);
}

fn read_core_call(input: &mut Reader<'_>) -> Call {
    let (sender, target) = (input.address(), input.address());
    let mut number = || Some(input.word()).filter(|number| !number.is_zero());
    let (value, wait_seconds, wait_blocks) = (number(), number(), number());
    let gas_price = number().map(|price| price.saturating_to());
    Call { sender, target, calldata: input.bytes(), value, wait_seconds, wait_blocks, gas_price }
}

fn write_told(out: &mut Writer, told: &Told) {
    out.u64(told.new_coverage as u64);
    maybe(out, told.save_state.map(u64::from));
    out.u64(told.drop_states.len() as u64);
    told.drop_states.iter().for_each(|number| out.u64(*number as u64));
}

impl Working {
    fn new(base: &Base, mut input: Reader<'_>) -> Result<Self, String> {
        let input = &mut input;
        let (settings, seed, max_value, rejects) = settings(input)?;
        let senders: Vec<_> = (0..input.count()).map(|_| input.address()).collect();
        let targets = (0..input.count()).map(|_| target(input)).collect::<Result<Vec<_>, _>>()?;
        let numbers = many(input, Reader::word);
        let (strings, byte_strings) = (many(input, Reader::bytes), many(input, Reader::bytes));
        let passes_on = input.is_empty() || input.u64() != 0;
        let typed = many(input, |input| (string(input), input.word()));
        let enums = many(input, |input| (string(input), input.u64() as usize));
        let libraries = many(input, Reader::address);
        let fixtures = many(input, fixture).into_iter().collect::<Result<Vec<_>, _>>()?;
        let literals = literals(&numbers, &strings, byte_strings, &typed)?;
        let excluded_senders = if senders.is_empty() { no_senders() } else { vec![] };
        let build = Build { targets, senders, literals, excluded_senders, libraries, fixtures, enums };
        let (depth, worker, workers) = (settings.depth, settings.worker as usize, settings.workers as usize);
        let arguments = arguments(&build.targets)?;
        let waits = settings.max_time_delay.is_some() || settings.max_block_delay.is_some();
        let core = Core::new(Start { state: state(base), build, settings, seed })?;
        let wants = core.wants();
        let finds = workers > 1 && passes_on;
        Ok(Self {
            core,
            arguments,
            collector: collector(&wants),
            file_collector: collector(&Wants { compared: true, ..wants }),
            max_value,
            rejects,
            depth,
            left: depth,
            handed: None,
            rejected: false,
            made: 0,
            replayed: 0,
            found: false,
            started: false,
            given: 0,
            mail: Mail::new(base.exchange.clone(), worker, workers, finds),
            from_saved: 0,
            began_at: HashSet::default(),
            ways: (!waits).then(Ways::default),
            runs: None,
        })
    }

    /// A run of `evm2_core_runs` has to be finished there.
    fn no_run_is_open(&self) -> Result<(), String> {
        match &self.runs {
            Some(runs) if runs.is_open() => Err("a run of evm2_core_runs is open".into()),
            _ => Ok(()),
        }
    }

    fn import(&mut self, sequence: Vec<Call>) -> bool {
        let fits = sequence.len() <= LONGEST * self.depth as usize && self.core.takes(&sequence);
        if fits {
            let mut words = Writer::default();
            sequence.iter().for_each(|call| write_core_call(&mut words, call));
            let bytes: Vec<u8> = words.0.iter().flat_map(|word| word.to_le_bytes()).collect();
            self.mail.give_file(keccak256(bytes), sequence, (!self.started).then_some(self.given));
        }
        self.given += 1;
        fits
    }

    fn begin(&mut self) -> RunStart {
        if let Some(file) = self.mail.file() {
            self.core.end_replay(file);
            self.mail.file_was_not_finished();
        }
        let after_replay = self.replayed > 0;
        (self.handed, self.left, self.rejected) = (None, self.depth, false);
        (self.made, self.replayed, self.found, self.started) = (0, 0, false, true);
        for file in self.mail.new_files() {
            self.core.add(&file.found, file.number);
        }
        if self.mail.take_file() {
            return RunStart { prefix: Vec::new(), saved_state: None };
        }
        if !self.core.wants().compared {
            while let Some(found) = self.mail.receive() {
                self.core.add(&found, None);
            }
        } else if !after_replay && let Some(found) = self.mail.receive() {
            // This worker has to see what the calls compare. It replays at most every second run, so
            // that it has time for calls of its own.
            let calls = found.calls();
            self.replayed = calls.len();
            self.left = self.left.max(calls.len() as u32);
            self.core.import(calls);
        }
        let mut start = self.core.begin_run();
        if let Some(ways) = &mut self.ways {
            if let Some(way) = start.saved_state.and_then(|number| ways.to.get(&number)) {
                start.prefix.clone_from(way);
            }
            ways.here.clone_from(&start.prefix);
        }
        self.from_saved += start.saved_state.is_some() as u64;
        self.began_at.extend(start.saved_state);
        start
    }

    fn next(&mut self) -> Result<Next, String> {
        if self.handed.is_some() {
            return Err("asked for a call before it was told what the last one did".into());
        }
        let call = match self.mail.file() {
            Some(file) => file.get(self.made).cloned(),
            None => self.core.next_call(),
        };
        let Some(mut call) = call else {
            // The core has no other way to say that it gave up.
            let gave_up = self.rejected && self.mail.file().is_none();
            return Ok(if gave_up { Next::GivenUp } else { Next::Finished });
        };
        self.made += 1;
        call.value = call.value.map(|value| value.min(self.max_value));
        self.handed = Some(call.clone());
        Ok(Next::Call(call))
    }

    /// The arguments of a call, if its calldata comes out the same when they are written again.
    fn arguments_of(&self, call: &Call) -> Option<DynSolValue> {
        let (selector, encoded) = call.calldata.split_first_chunk::<4>()?;
        let types = self.arguments.get(&(call.target, *selector))?;
        let arguments = types.abi_decode_params(encoded).ok()?;
        (fits(&arguments) && arguments.abi_encode_params() == encoded).then_some(arguments)
    }

    fn call(&mut self, machine: &mut Machine, input: Reader<'_>) -> Result<Writer, String> {
        let (block, tx, mode) = read_call(input);
        let call = self.handed.as_ref().ok_or("told of a call that it did not give")?;
        let wanted = (call.sender, call.target, call.value.unwrap_or_default(), &call.calldata);
        if wanted != (tx.sender, tx.target, tx.value, &tx.input) || mode > 1 {
            return Err("another call was run than the one it gave".into());
        }
        if mode == 1 {
            machine.forget(); // so that this call reports all it reaches
        }
        let mut coverage = Writer::default();
        let result = self.run(machine, block, tx, |machine, done| {
            if done.is_some() {
                write_coverage(&mut coverage, machine);
            }
        });
        let (done, told) = match result {
            Ok(done) => done,
            // or 6, see `answer_with_machine`
            Err(NotRun::BrokeOff) => return Ok(Writer(vec![answers::REPLACED])),
            Err(NotRun::Unsupported(why)) => return Ok(not_done(why)),
        };
        machine.keep();

        let mut out = Writer::default();
        write_result(&mut out, machine, &done);
        out.0.append(&mut coverage.0);
        write_end(&mut out, machine, &done);
        write_told(&mut out, &told);
        Ok(out)
    }

    /// Runs the call that was given and tells the core. The changes wait for `Machine::keep`.
    ///
    /// `read` is called when the call was made, also if evm2 could not finish it. The core may run it
    /// again with other arguments, and each of these runs takes the coverage of the one before out of
    /// `Seen`. So Echidna's part has to be read then.
    fn run(
        &mut self,
        machine: &mut Machine,
        block: Block,
        tx: Tx,
        read: impl FnOnce(&mut Machine, Option<&Done>),
    ) -> Result<(Done, Told), NotRun> {
        let (gas, paid) = (tx.gas, tx.value);
        let collector = if self.mail.file().is_some() { &self.file_collector } else { &self.collector };
        let Ok((result, seen)) =
            catch_unwind(AssertUnwindSafe(|| machine.call_probed(block, tx, false, collector)))
        else {
            recover_or_kill(machine);
            return Err(NotRun::BrokeOff);
        };
        read(machine, result.as_ref().ok());
        let mut done = result.map_err(NotRun::Unsupported)?;
        let passed_time = (done.timestamp, done.number) != (block.timestamp, block.number);
        let record = observed::record(&mut done, seen, paid);
        let told = self.tell(&record, passed_time, &mut Again { machine, block, gas, max_value: self.max_value });
        Ok((done, told))
    }

    fn tell_plain(&mut self, outcome: u64, output: Bytes) -> Result<Told, String> {
        let call = self.handed.as_ref().ok_or("told of a call that it did not give")?;
        let record = CallRecord {
            rejected: outcome == 2 && self.rejects,
            sent_value: call.value.filter(|value| !value.is_zero()),
            ..observed::plain(outcome != 0, output)
        };
        Ok(self.tell(&record, false, &mut NotAgain))
    }

    fn tell(&mut self, record: &CallRecord, passed_time: bool, again: &mut dyn Rerun) -> Told {
        let handed = self.handed.take();
        if self.mail.file().is_some()
            && let Some(call) = &handed
        {
            let new_coverage = self.core.replay_call(call, record, again);
            return Told { new_coverage, save_state: None, drop_states: Vec::new() };
        }
        self.rejected = record.rejected;
        self.left -= !record.rejected as u32;
        let told = self.core.tell(record, again);
        self.found |= told.new_coverage && self.made > self.replayed;
        if let Some(ways) = &mut self.ways {
            ways.here.extend(handed.filter(|_| !record.rejected && (!record.reverted || passed_time)));
            ways.to.extend(told.save_state.map(|number| (number, ways.here.clone())));
            told.drop_states.iter().for_each(|number| drop(ways.to.remove(number)));
        }
        if let Some(runs) = &mut self.runs {
            runs.drop_states(&told.drop_states);
        }
        told
    }

    fn end(&mut self, completed: bool) -> Result<usize, String> {
        if completed && self.handed.is_some() {
            return Err("a run ended before it was told what its last call did".into());
        }
        if let Some(file) = self.mail.file() {
            self.handed = None;
            // A run may end before its file does, when a test failed. The file is kept whole.
            let found = self.core.end_replay(file);
            if completed {
                self.mail.file_is_done(found);
            } else {
                self.mail.file_was_not_finished();
            }
            return Ok(completed as usize);
        }
        // Foundry makes one more call after the last one of a run and drops it. Without that its
        // random numbers would be others from here on.
        if self.left == 0 && self.core.next_call().is_some() {
            return Err("a run has more calls than it should".into());
        }
        (self.handed, self.left) = (None, self.depth);
        let kept = self.core.end_run(completed);
        // What a replay found, the others know already.
        if let Some(find) = self.core.last_find()
            && self.found
        {
            self.mail.send(find);
        }
        Ok(kept.len())
    }
}

/// Runs a call once more on the state before the one that waits.
struct Again<'a> {
    machine: &'a mut Machine,
    /// Block and gas of the call that waits.
    block: Block,
    gas: u64,
    max_value: U256,
}

impl Rerun for Again<'_> {
    fn run_not_kept(&mut self, call: &Call) -> Option<Vec<Compared>> {
        let tx = Tx {
            sender: call.sender,
            target: call.target,
            input: call.calldata.clone(),
            value: call.value.unwrap_or_default().min(self.max_value),
            gas: self.gas,
            gas_price: U256::from(call.gas_price.unwrap_or_default()),
        };
        let (result, seen) = self.machine.call_probed(self.block, tx, true, &Collector::with_cmp_log_only());
        result.ok().map(|_| collected(seen).1)
    }
}

/// For a call that hevm ran: there is no state to run it on.
struct NotAgain;

impl Rerun for NotAgain {
    fn run_not_kept(&mut self, _: &Call) -> Option<Vec<Compared>> {
        None
    }
}

/// The addresses that are never a sender when any other may be one:
/// crates/evm/evm/src/executors/invariant/mod.rs:2097-2104.
fn no_senders() -> Vec<Address> {
    const CREATE2_DEPLOYER: Address = address!("0x4e59b44847b379578588920ca78fbf26c0b4956c");
    let precompiles = (0..=0x100).map(|number| Address::from_word(U256::from(number).into())).filter(is_precompile);
    precompiles.chain([CHEATCODE, CONSOLE, CREATE2_DEPLOYER]).collect()
}

/// The settings of the core, the seed, the most ether of a call, and whether calls are rejected.
fn settings(input: &mut Reader<'_>) -> Result<(Settings, U256, U256, bool), String> {
    let mut settings = Settings::foundry(input.u64() as u32, input.u64() as u32);
    let seed = input.word();
    settings.depth = input.u64().try_into().map_err(|_| "too many calls in a run")?;
    settings.random_depth = false;
    settings.foreign_calls = true;
    let maybe = |input: &mut Reader<'_>| (input.u64() != 0).then(|| input.u64());
    // The core takes 32 bits. A longest wait of nothing is no wait.
    let wait = |longest: Option<u64>| longest.filter(|n| *n > 0).map(|n| n.try_into().unwrap_or(u32::MAX));
    settings.max_time_delay = wait(maybe(input));
    settings.max_block_delay = wait(maybe(input));
    let max_value = if input.u64() != 0 { input.word() } else { U256::MAX };
    settings.max_gas_price = maybe(input);
    for limit in [&mut settings.max_values, &mut settings.max_addresses, &mut settings.max_literals] {
        *limit = maybe(input).map_or(*limit, |most| most as usize);
    }
    let (saved_states, inner_calls, rejects) = (input.u64(), input.u64(), input.u64() != 0);
    let functions_to_raise = input.u64();
    if (inner_calls, functions_to_raise) != (0, 0) {
        return Err("inner calls and optimization are not connected yet".into());
    }
    settings.saved_states = saved_states != 0;
    (settings.inner_calls, settings.optimization) = (false, false);
    Ok((settings, seed, max_value, rejects))
}

/// The state after setUp. Of a live chain it has what is known by now.
fn state(base: &Base) -> State {
    let learned = read(&base.learned);
    let mut slots: HashMap<Address, HashMap<U256, U256>> = HashMap::default();
    for ((address, key), value) in &learned.slots {
        slots.entry(*address).or_default().insert(*key, *value);
    }
    let mut addresses: Vec<_> = base.accounts.keys().chain(learned.accounts.keys()).copied().collect();
    addresses.sort_unstable();
    addresses.dedup();
    let account = |address: Address| {
        let account = base.accounts.get(&address).or_else(|| learned.accounts.get(&address))?;
        let info = account.info.as_ref()?;
        let mut storage = slots.remove(&address).unwrap_or_default();
        storage.extend(&account.storage);
        let mut storage: Vec<_> = storage.into_iter().collect();
        storage.sort_unstable();
        let code = info.code.as_ref().map(|code| code.original_bytes()).unwrap_or_default();
        Some(Account { address, nonce: info.nonce, balance: info.balance, code, storage })
    };
    State { accounts: addresses.into_iter().filter_map(account).collect() }
}

fn target(input: &mut Reader<'_>) -> Result<Target, String> {
    let (address, name) = (input.address(), string(input));
    let items: Vec<String> = (0..input.count()).map(|_| string(input)).collect();
    let abi = items.iter().map(|item| abi_item(item)).collect::<Result<JsonAbi, _>>()
        .map_err(|why| format!("a function or event of {name}: {why}"))?;
    let abi_json = serde_json::to_string(&abi).map_err(|why| why.to_string())?;
    Ok(Target { address, name, abi_json, only: vec![], never: vec![], storage_layout_json: None })
}

fn arguments(targets: &[Target]) -> Result<HashMap<(Address, [u8; 4]), DynSolType>, String> {
    let mut out = HashMap::default();
    for target in targets {
        let abi: JsonAbi = serde_json::from_str(&target.abi_json).map_err(|why| why.to_string())?;
        for function in abi.functions() {
            let types = function.inputs.iter().map(|input| input.resolve()).collect::<Result<_, _>>();
            let types = types.map_err(|why| format!("the arguments of {}: {why}", function.name))?;
            out.insert((target.address, function.selector().into()), DynSolType::Tuple(types));
        }
    }
    Ok(out)
}

/// Whether each value fits its type. `alloy` reads the whole word and does not look.
fn fits(value: &DynSolValue) -> bool {
    match value {
        DynSolValue::Uint(number, bits) => number.bit_len() <= *bits,
        // It fits if all bits from the sign on are the same.
        DynSolValue::Int(number, bits) => [I256::ZERO, I256::MINUS_ONE].contains(&number.asr(bits - 1)),
        DynSolValue::FixedBytes(word, size) => word[*size..].iter().all(|byte| *byte == 0),
        DynSolValue::Array(values) | DynSolValue::FixedArray(values) | DynSolValue::Tuple(values) => values.iter().all(fits),
        DynSolValue::Bool(_) | DynSolValue::Address(_) | DynSolValue::Bytes(_) | DynSolValue::String(_) => true,
        _ => false,
    }
}

/// A function or event as Solidity writes it, or as the compiler's ABI does.
fn abi_item(text: &str) -> Result<AbiItem<'static>, String> {
    if !text.starts_with('{') {
        return AbiItem::parse(text).map_err(|why| why.to_string());
    }
    let mut item: AbiItem<'static> = serde_json::from_str(text).map_err(|why| why.to_string())?;
    // Echidna decides what is called, so a function that only reads is one like the others.
    if let AbiItem::Function(function) = &mut item
        && function.state_mutability != StateMutability::Payable
    {
        function.to_mut().state_mutability = StateMutability::NonPayable;
    }
    Ok(item)
}

/// crates/forge/src/runner.rs:840-877, where forge calls the functions itself.
fn fixture(input: &mut Reader<'_>) -> Result<Fixture, String> {
    let (function, type_name, by_index) = (string(input), string(input), input.u64() != 0);
    let answers = many(input, Reader::bytes);
    let wrong = |why: &str| format!("{function}: {why}");
    let name = function.strip_prefix("fixture").ok_or_else(|| wrong("not the name of a fixture"))?.to_string();
    if !by_index {
        let [encoded] = answers.try_into().map_err(|_| wrong("a function without an index has one answer"))?;
        return Ok(Fixture { name, type_name, encoded });
    }
    let kind = DynSolType::parse(&type_name).map_err(|why| wrong(&why.to_string()))?;
    let values = answers.iter().map(|answer| kind.abi_decode(answer)).collect::<Result<_, _>>();
    let values = DynSolValue::Array(values.map_err(|why| wrong(&why.to_string()))?);
    Ok(Fixture { name, type_name: format!("{type_name}[]"), encoded: values.abi_encode().into() })
}

/// A list, or nothing if the input ends before it.
fn many<'a, T>(input: &mut Reader<'a>, mut one: impl FnMut(&mut Reader<'a>) -> T) -> Vec<T> {
    let count = if input.is_empty() { 0 } else { input.count() };
    (0..count).map(|_| one(input)).collect()
}

fn string(input: &mut Reader<'_>) -> String {
    String::from_utf8_lossy(&input.bytes()).into_owned()
}

/// The types that Foundry gives the constants of a source:
/// crates/evm/fuzz/src/strategies/literals.rs:236-311 and 407-436.
fn literals(numbers: &[U256], strings: &[Bytes], bytes: Vec<Bytes>, typed: &[(String, U256)]) -> Result<Literals, String> {
    let mut out = Literals { words: vec![], strings: vec![], bytes: vec![] };
    let mut word = |kind: &str, word: B256| match out.words.iter_mut().find(|(known, _)| known == kind) {
        Some((_, words)) => words.push(word),
        None => out.words.push((kind.into(), vec![word])),
    };
    let sizes = [8, 16, 32, 64, 128, 256];
    let unsigned = |number: U256, word: &mut dyn FnMut(&str, B256)| {
        for bits in sizes.into_iter().filter(|bits| number.bit_len() <= *bits) {
            word(&format!("uint{bits}"), number.into());
        }
        word("bytes32", number.into());
    };
    for number in numbers {
        unsigned(*number, &mut word);
        // Foundry sees in the source which numbers are addresses. Without typed constants a number is
        // one if it could hardly be anything else.
        if typed.is_empty() && (97..=160).contains(&number.bit_len()) {
            word("address", (*number).into());
        }
    }
    for raw in strings {
        let string = String::from_utf8_lossy(raw).into_owned();
        if string.as_bytes() != &raw[..] {
            out.bytes.push(raw.clone());
        }
        word("bytes32", keccak256(&string));
        if string.len() <= 32 {
            word("bytes32", B256::right_padding_from(string.as_bytes()));
        }
        out.strings.push(string);
    }
    for (kind, value) in typed {
        word(kind, (*value).into());
        match DynSolType::parse(kind) {
            Ok(DynSolType::Uint(_)) => unsigned(*value, &mut word),
            Ok(DynSolType::Int(_)) => {
                // It fits if all bits from the sign on are the same.
                let signed = I256::from_raw(*value);
                let fits = |bits: &usize| [I256::ZERO, I256::MINUS_ONE].contains(&signed.asr(bits - 1));
                sizes.iter().filter(|bits| fits(bits)).for_each(|bits| word(&format!("int{bits}"), (*value).into()));
            }
            Ok(DynSolType::Address | DynSolType::FixedBytes(_)) => {}
            _ => return Err(format!("a constant cannot have the type {kind}")),
        }
    }
    out.bytes.extend(bytes);
    Ok(out)
}

#[cfg(test)]
mod tests;
