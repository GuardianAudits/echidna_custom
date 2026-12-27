//! The C interface of the Foundry core: Foundry's fuzzer (`foundry-core/`) decides the calls of a
//! worker, Echidna runs the campaign. A worker of this kind has one core beside its machine.
//!
//! What Haskell does with one worker:
//!
//! ```text
//! evm2_core_new                       once, after setUp
//! evm2_core_import                    for each sequence of the start corpus
//! again and again, one run each:
//!     evm2_core_begin                 Echidna goes back to the state after setUp
//!     until evm2_core_next says that the run has its calls:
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
//! each function, except for one that they all have:
//!
//! 5: the core failed. What follows is a text for the user. That is a mistake in the core, an input
//! that it cannot use, or a call of these functions in a wrong order. After it the core is of no
//! use: every function but `evm2_core_free` answers 5 with the same text. The worker should say so
//! and stop, or go on as an echidna worker. Its machine is as good as before, and so are the
//! cores of the other workers. Nothing here ends the process, with one exception as in `ffi.rs`:
//! two threads that use one core or one machine at the same time.
//!
//! A core may be used by one operating-system thread now and by another one later.
use crate::{Base, Machine, ffi::{Writer, give}};

/// What Haskell holds. Nothing in it points into the machine.
pub struct Hosted {}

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
///   12. runs from saved states (flag). 0 for now, 1 is refused until Echidna can do it, see
///       `evm2_core_begin`.
///   13. calls between contracts are reused as calls of their own (flag). 0 for now, 1 is refused.
///   14. a call that `vm.assume` ends is *rejected*, as in Foundry (flag). 0 for now: it counts as
///       reverted, see `evm2_core_tell_plain`.
///   15. optimization (list of: address, calldata as bytes): functions whose returned value the core
///       tries to make as large as possible. Empty for now, others are refused.
/// - Senders (list of address), Echidna's `sender`. Empty: any address, as in forge.
/// - Targets (list of target). A target is
///   1. its address (address)
///   2. its name (text), for messages
///   3. its functions (list of: signature as text, payable as flag): all that may be called, and
///      nothing else. A signature is written like `set(uint256,(address,bool)[])`.
/// - Literals: the constants of the source, as they stand there. The core finds the types.
///   1. numbers (list of number)
///   2. strings (list of bytes), without the quotes, escapes resolved
///   3. byte strings, `hex"..."` (list of bytes)
///
/// Answer: 0, then the core as one word, which is a pointer for the functions below.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_core_new(base: *const Base, input: *const u64, len: usize, out_len: *mut usize) -> *mut u64 {
    let _ = (base, input, len);
    unsafe { not_yet(out_len) }
}

/// Gives the core a sequence that another campaign, another worker or the cluster found. Call it
/// between two runs (or before the first one). A later run replays the sequence, and the core keeps
/// it only if it reaches something new to this core. That is why nothing is reported here.
///
/// Input: list of call. The first one starts from the state after setUp. A sequence is left out
/// without an error if it is empty, longer than a run, or has a call that this core could not have
/// made (another target, function or sender). The caller has to leave out sequences that create a
/// contract, and to add a wait without a call to the wait of the next call.
///
/// Answer: 0, then 1 if the sequence waits for its run and 0 if it was left out.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_core_import(core: *mut Hosted, input: *const u64, len: usize, out_len: *mut usize) -> *mut u64 {
    let _ = (core, input, len);
    unsafe { not_yet(out_len) }
}

/// Begins a run. Call it when a worker starts a new sequence. If the last run was not ended, it is
/// dropped as with `evm2_core_end(core, 0)`.
///
/// Answer: 0, then
/// 1. the saved state to start from (maybe word): a number that an answer of `evm2_core_call` gave.
///    Without setting 12 always nothing, and the run starts from the state after setUp.
/// 2. the calls that lead to that state from the state after setUp (list of call), for an Echidna
///    that did not keep it. They are not told to the core. Without setting 12 always empty.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_core_begin(core: *mut Hosted, out_len: *mut usize) -> *mut u64 {
    let _ = core;
    unsafe { not_yet(out_len) }
}

/// The next call of the run. After a 0 the core waits for exactly one `evm2_core_call` that ends
/// with 0, or one `evm2_core_tell_plain`, before the next `evm2_core_next` or `evm2_core_end`.
/// The one exception is a worker that is stopped: see `evm2_core_end`.
///
/// Answer:
/// - 0, then the call. Its value is cut to setting 7. The waits come before the call and stay also
///   if it reverts, as in Echidna.
/// - 1: the run has its calls.
/// - 2: the run is over, because more than 65,536 of its calls were rejected. Only with setting 14.
///
/// It gives as many calls as setting 4 says; a rejected call is not one of them.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_core_next(core: *mut Hosted, out_len: *mut usize) -> *mut u64 {
    let _ = core;
    unsafe { not_yet(out_len) }
}

/// Runs the call that `evm2_core_next` gave and tells the core what it did. Call it in place of
/// `evm2_machine_call`, for this one call.
///
/// Input: as for `evm2_machine_call`, with the block after the wait. Sender, target, value and
/// calldata have to be those of the call; gas and block are the caller's choice. The last word, the
/// mode, is 0 or 1 (report all coverage again), not 2.
///
/// Answer: that of `evm2_machine_call`, word for word, with the same meaning:
/// - 0, then the result, the changes and Echidna's coverage. The core was told. Behind all that
///   follows what the core says, which a caller who does not need it may leave unread:
///   1. the call reached something new for Foundry (flag)
///   2. keep the state after this call under this number (maybe word). Only with setting 12.
///   3. drop the states with these numbers (list of word). Only with setting 12.
/// - 1, 2: an account or a slot of the live chain is missing. The core was not told. Learn it and
///   call again with the same input.
/// - 3, 4: evm2 cannot do this call, or broke off and the machine starts again from nothing. The
///   core was not told. hevm runs the call, then `evm2_core_tell_plain`.
/// - 5: the core failed. Of the call nothing stays in the machine; run it as any other call.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_core_call(
    core: *mut Hosted,
    machine: *mut Machine,
    input: *const u64,
    len: usize,
    out_len: *mut usize,
) -> *mut u64 {
    let _ = (core, machine, input, len);
    unsafe { not_yet(out_len) }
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
    let _ = (core, input, len);
    unsafe { not_yet(out_len) }
}

/// Ends a run. The core decides whether to keep it, and forgets what it learned from it for its
/// dictionary, as Foundry does.
///
/// `completed`: 1 when the run is to be kept if it brought something new. That is so for each run
/// whose calls were all made, also if a test failed in it, and for a run that Echidna ended before.
/// 0 when the worker was stopped in the middle of a call: nothing of the run is kept.
///
/// Answer: 0, then how many sequences the core added to its corpus (word).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_core_end(core: *mut Hosted, completed: u64, out_len: *mut usize) -> *mut u64 {
    let _ = (core, completed);
    unsafe { not_yet(out_len) }
}

/// Numbers for the status and the end report. Not while another function runs with this core, so
/// the worker itself has to ask.
///
/// Answer: 0, then eight words: runs, calls, sequences in the corpus, how many of these are
/// favored, edges reached, values in the dictionary, addresses in it, saved states.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_core_stats(core: *mut Hosted, out_len: *mut usize) -> *mut u64 {
    let _ = core;
    unsafe { not_yet(out_len) }
}

/// Call it once, when the worker is done. The pointer is of no use afterwards. Null is allowed.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn evm2_core_free(core: *mut Hosted) {
    if !core.is_null() {
        drop(unsafe { Box::from_raw(core) });
    }
}

/// The answer 5.
fn failed(why: &str) -> Writer {
    let mut out = Writer::default();
    out.u64(5);
    out.bytes(why.as_bytes());
    out
}

unsafe fn not_yet(out_len: *mut usize) -> *mut u64 {
    unsafe { give(failed("the Foundry core is not connected yet").0, out_len) }
}
