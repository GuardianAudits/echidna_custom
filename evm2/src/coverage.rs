//! Coverage by pieces of straight code: Echidna marks every instruction and
//! every jump, here each piece and jump is reported once per worker and depth.
use alloy_primitives::{B256, hex, keccak256, map::{HashMap, HashSet}};
use crate::{history::{Step, Steps}, read, write};
use evm2::interpreter::op;
use std::{borrow::Cow, collections::BTreeMap, ops::Range, sync::{Arc, RwLock, atomic::{AtomicUsize, Ordering}}};

/// Straight code from `start`: it can only be entered there, and `last` is its last instruction.
#[derive(Clone, Copy)]
pub struct Block {
    pub start: u32,
    pub last: u32,
    pub jumps: bool,
}

pub struct Code {
    pub creation: bool,
    pub bytes: Vec<u8>,
    pub blocks: Vec<Block>,
    /// pc -> block that starts there
    index: Vec<u32>,
}

const NONE: u32 = u32::MAX;

fn size(opcode: u8) -> usize {
    if (op::PUSH1..=op::PUSH32).contains(&opcode) { 2 + (opcode - op::PUSH1) as usize } else { 1 }
}

impl Code {
    fn new(creation: bool, bytes: &[u8]) -> Self {
        let mut index = vec![NONE; bytes.len()];
        let mut blocks: Vec<Block> = Vec::new();
        let (mut pc, mut open) = (0, false);
        while pc < bytes.len() {
            let opcode = bytes[pc];
            if !open || opcode == op::JUMPDEST {
                index[pc] = blocks.len() as u32;
                blocks.push(Block { start: pc as u32, last: pc as u32, jumps: false });
            }
            let block = blocks.last_mut().expect("just opened");
            (block.last, block.jumps) = (pc as u32, matches!(opcode, op::JUMP | op::JUMPI));
            open = !matches!(
                opcode,
                op::JUMP | op::JUMPI | op::STOP | op::RETURN | op::REVERT | op::INVALID | op::SELFDESTRUCT
            );
            pc += size(opcode);
        }
        Self { creation, bytes: bytes.to_vec(), blocks, index }
    }

    /// The operands in which another runtime code differs, or nothing if it differs anywhere else.
    /// Codes that differ in operands only have the same blocks.
    fn other_operands(&self, other: &Self) -> Option<Vec<Range<usize>>> {
        if self.creation || other.creation || self.bytes.len() != other.bytes.len() {
            return None;
        }
        let (mut pc, mut found) = (0, Vec::new());
        while pc < self.bytes.len() {
            let next = (pc + size(self.bytes[pc])).min(self.bytes.len());
            if self.bytes[pc] != other.bytes[pc] {
                return None;
            }
            if self.bytes[pc..next] != other.bytes[pc..next] {
                found.push(pc + 1..next);
            }
            pc = next;
        }
        Some(found)
    }

    /// Whether these bytes are this code but for some of its operands.
    fn is_but_for(&self, operands: &[Range<usize>], bytes: &[u8]) -> bool {
        if self.bytes.len() != bytes.len() {
            return false;
        }
        let mut from = 0;
        for operand in operands {
            if self.bytes[from..operand.start] != bytes[from..operand.start] {
                return false;
            }
            from = operand.end;
        }
        self.bytes[from..] == bytes[from..]
    }

    /// The instructions of a block.
    pub fn pcs(&self, block: Block) -> impl Iterator<Item = u32> {
        let mut pc = block.start;
        std::iter::from_fn(move || {
            (pc <= block.last).then(|| {
                let this = pc;
                pc += size(self.bytes[pc as usize]) as u32;
                this
            })
        })
    }
}

/// Analysed codes, shared by all workers.
#[derive(Default)]
pub struct Codes(RwLock<HashMap<(bool, B256), Arc<Code>>>, AtomicUsize);

impl Codes {
    fn get(&self, creation: bool, hash: B256, bytes: &[u8]) -> Arc<Code> {
        if let Some(code) = read(&self.0).get(&(creation, hash)) {
            return code.clone();
        }
        let code = Arc::new(Code::new(creation, bytes));
        let mut codes = write(&self.0);
        // Some creation codes never come back: constructor arguments that
        // `code_program` cannot tell from the code make a new one each time.
        if self.1.fetch_add(bytes.len(), Ordering::Relaxed) > 40 << 20 {
            codes.clear();
            self.1.store(0, Ordering::Relaxed);
        }
        codes.insert((creation, hash), code.clone());
        code
    }
}

/// What one worker knows of a block. One record, so that counting touches no
/// memory that the depth check does not touch already.
#[derive(Clone, Copy, Default)]
#[repr(C, align(32))]
struct Mark {
    /// The call depths it was entered at, as bits.
    depths: u64,
    /// Entries in the running call.
    in_call: u64,
    /// Entries in finished calls that Echidna has not taken yet, and those of
    /// them in calls that reverted.
    done: u64,
    reverted: u64,
}

/// Whether it creates a contract, and a hash: that of the code, or of what
/// `code_program` leaves of it.
pub type CodeKey = (bool, B256);

/// What one worker has seen of a code.
pub struct Unit {
    /// For Medusa's rule for what is new, see `source_hash`.
    pub key: CodeKey,
    pub code: Arc<Code>,
    /// Echidna knows the bytes behind this number.
    pub sent: bool,
    /// Per block.
    marks: Vec<Mark>,
    /// Same table and hash as Echidna's `recordEdge`.
    edges: Vec<u64>,
    /// The operands that differ between the codes of this unit, in order, see `Seen::same_code`.
    immutables: Vec<Range<usize>>,
}

#[derive(Default)]
pub struct Seen {
    pub units: Vec<Unit>,
    /// The unit of a code. Several codes can be one unit.
    numbers: HashMap<CodeKey, u32>,
    /// The codes that Echidna has not been sent yet. One that only runs
    /// deeper than the depths that are marked is never new, and still counted.
    pub unsent: Vec<u32>,
    /// New in this call: (unit, block, depth) and (unit, from, to).
    pub blocks: Vec<(u32, u32, u16)>,
    pub edges: Vec<(u32, u32, u32)>,
    /// New in this call, where a frame stopped inside a block: (unit, block,
    /// depth, the last instruction it reached, the one known before).
    pub parts: Vec<(u32, u32, u16, u32, Option<u32>)>,
    /// How far a block is known at a depth at which no frame has finished it.
    reached: HashMap<(u32, u32, u16), u32>,
    /// Whether to count how often each block is entered.
    pub counting: bool,
    /// Blocks entered in the running call: (unit, block).
    entered: Vec<(u32, u32)>,
    /// Frames of the running call that stopped inside a block: (unit, block,
    /// the last instruction they reached).
    stopped: Vec<(u32, u32, u32)>,
    /// The same for finished calls since Echidna took the counts: how many
    /// frames, and how many of them in calls that reverted.
    stops: HashMap<(u32, u32, u32), (u64, u64)>,
    /// Calls since then that ran twice, see `Machine::call`.
    pub twice: u64,
    /// Calls since Echidna took the counts.
    waiting: u32,
    /// Too many codes: forget everything before the next call.
    full: bool,
    /// The last instructions of calls, and how these calls ended.
    endings: HashSet<(u32, u32, Ending)>,
    /// What a run did here that may be taken back, only while one of its calls is made.
    run: Option<OfRun>,
    /// Another number as soon as what was known here, or the numbers of the codes, are gone.
    pub generation: u64,
    /// For a worker that goes by Medusa's rule for what is new.
    pub steps: Steps,
}

/// How a call ended, as far as Echidna's coverage tells it apart: `getResult` in Tx.hs.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub enum Ending {
    True,
    False,
    Other,
    Reverted,
}

/// What the calls of one run did here so far. Their entries are not in the totals yet, but what
/// they reached is known. In the end the run stays (`Seen::keep_run`) or not (`Seen::undo_run`).
#[derive(Default)]
pub struct OfRun {
    blocks: Vec<(u32, u32, u16)>,
    edges: Vec<(u32, u32, u32)>,
    parts: Vec<(u32, u32, u16, u32, Option<u32>)>,
    endings: Vec<(u32, u32, Ending)>,
    /// Unit, block, entries, whether the call reverted.
    entered: Vec<(u32, u32, u64, bool)>,
    /// As in `Seen`, and whether the call reverted.
    stopped: Vec<((u32, u32, u32), bool)>,
    twice: u64,
    calls: u32,
}

/// Blocks and beginnings of blocks by unit: entries, and those in calls that reverted.
type Pieces = BTreeMap<u32, Vec<(Block, u64, u64)>>;

/// Echidna takes the counts after this many calls.
const TAKE_EVERY: u32 = 4096;

/// Clones made by ClonesWithImmutableArgs carry their data behind their code,
/// so each has a hash of its own although all clones of one implementation run
/// the same program. This is that program: the code up to the data, with the
/// sizes that depend on the data set to zero. Only this exact layout is one:
///
/// creation: 61 [runtime size] 3d 81 60 0a 3d 39 f3, then the runtime
/// runtime:  3d 3d 3d 3d 36 3d 3d 37 61 [length] 60 37 36 39 36 61 [length] 01 3d
///           73 [implementation] 5a f4 3d 3d 93 80 3e 60 35 57 fd 5b f3, then the data
///
/// `cloneProgram` in SourceMapping.hs is the same function.
fn clone_program(creation: bool, bytes: &[u8]) -> Option<Vec<u8>> {
    const CREATION: [u8; 7] = hex!("3d81600a3d39f3");
    const RUNTIME: [(usize, &[u8]); 4] =
        [(0, &hex!("3d3d3d3d363d3d3761")), (11, &hex!("603736393661")), (19, &hex!("013d73")), (42, &hex!("5af43d3d93803e603557fd5bf3"))];
    let (head, runtime) = if creation { bytes.split_at_checked(10)? } else { bytes.split_at(0) };
    if creation && (head[0] != 0x61 || head[3..] != CREATION) {
        return None;
    }
    let runtime = runtime.get(..55)?;
    if !RUNTIME.iter().all(|(at, part)| runtime[*at..].starts_with(part)) {
        return None;
    }
    let mut program = [head, runtime].concat();
    for size in [1, head.len() + 9, head.len() + 17].into_iter().skip(!creation as usize) {
        program[size..size + 2].fill(0);
    }
    Some(program)
}

/// Where the constructor arguments start in a creation code: behind the last
/// metadata of the compiler that has a hash of the sources. Two codes that are
/// the same up to there are the same contract: the hash covers its sources and
/// settings, and what else can follow is constant data of those sources.
/// `None` without such metadata (solc before 0.5.9, `bytecode_hash = "none"`,
/// other languages): then nothing tells arguments from code.
///
/// a map of two: a2, "ipfs" or "bzzr0" or "bzzr1" and a hash, the name of the
/// compiler and its version as bytes or as text; then the length of the map
///
/// `constructorArguments` in SourceMapping.hs is the same function.
fn constructor_arguments(creation: &[u8]) -> Option<usize> {
    const HASHES: [&[u8]; 3] = [b"\xa2\x64ipfs\x58\x22", b"\xa2\x65bzzr0\x58\x20", b"\xa2\x65bzzr1\x58\x20"];
    (0..creation.len()).rev().find_map(|start| {
        let map = &creation[start..];
        let hash = HASHES.into_iter().find(|hash| map.starts_with(hash))?;
        let name = hash.len() + hash[hash.len() - 1] as usize;
        let version = name + 1 + (*map.get(name)? as usize & 0x1f);
        let length = version + match *map.get(version)? {
            0x43 => 4,
            0x78 => 2 + *map.get(version + 1)? as usize,
            _ => return None,
        };
        let end = length + 2;
        (map.get(length..end)? == (length as u16).to_be_bytes()).then_some(start + end)
    })
}

/// The part of a code that tells contracts apart, if that is not all of it:
/// without the data of a clone and without constructor arguments. Its hash is
/// the key of the contract in the coverage. Echidna is sent this part and
/// hashes it, and `codeProgram` in SourceMapping.hs finds the same part for
/// hevm, so both engines have one key.
pub fn code_program(creation: bool, bytes: &[u8]) -> Option<Cow<'_, [u8]>> {
    if let Some(clone) = clone_program(creation, bytes) {
        return Some(clone.into());
    }
    let end = if creation { constructor_arguments(bytes)? } else { return None };
    (end < bytes.len()).then(|| bytes[..end].into())
}

/// The hash of the sources and settings in the metadata of a runtime code.
/// Contracts of one source that differ in their immutables have it in common.
/// `None` without such metadata.
///
/// The metadata at the very end of the code comes first. Medusa only searches
/// (compilation/types/contract_metadata.go:14-19, :32-51, :75-86), so for it all
/// contracts that carry the same old bytecode as a constant are one.
pub fn source_hash(runtime: &[u8]) -> Option<B256> {
    // the last two bytes are the length of the metadata before them
    let own = runtime.split_last_chunk::<2>().and_then(|(code, length)| {
        code.get(code.len().checked_sub(u16::from_be_bytes(*length) as usize)?..)
    });
    // which starts with a map in CBOR
    let own = own.filter(|own| matches!(own.first(), Some(0xa0..=0xbf)));
    own.and_then(find_hash).or_else(|| find_hash(runtime))
}

fn find_hash(code: &[u8]) -> Option<B256> {
    const HASHES: [&[u8]; 4] =
        [b"\xa1\x65bzzr0\x58\x20", b"\xa2\x65bzzr0\x58\x20", b"\xa2\x65bzzr1\x58\x20", b"\xa2\x64ipfs\x58\x22"];
    HASHES.into_iter().find_map(|name| {
        let start = code.windows(name.len()).rposition(|part| part == name)? + name.len();
        let hash = code.get(start..start + name[name.len() - 1] as usize)?;
        Some(B256::from_slice(&hash[hash.len() - 32..]))
    })
}

impl Seen {
    pub fn unit(&mut self, codes: &Codes, creation: bool, hash: B256, bytes: &[u8]) -> u32 {
        // All clones of one implementation are one unit, with one table, and so
        // is one contract with all its constructor arguments.
        let program = code_program(creation, bytes);
        let (hash, bytes) = program.as_ref().map_or((hash, bytes), |program| (keccak256(program), &program[..]));
        if let Some(&number) = self.numbers.get(&(creation, hash)) {
            return number;
        }
        let known = |unit: &Unit| !creation && !unit.immutables.is_empty() && unit.code.is_but_for(&unit.immutables, bytes);
        let number = self.units.iter().position(known).unwrap_or(self.units.len()) as u32;
        self.numbers.insert((creation, hash), number);
        if number as usize == self.units.len() {
            let code = codes.get(creation, hash, bytes);
            let marks = vec![Mark::default(); code.blocks.len()];
            // fuzzing/coverage/coverage_maps.go:93-108, but see `source_hash`
            let source = if creation { None } else { source_hash(bytes) };
            let key = (creation, source.unwrap_or(hash));
            self.units.push(Unit { key, code, sent: false, marks, edges: vec![0; 1024], immutables: Vec::new() });
            self.unsent.push(number);
        }
        number
    }

    /// Echidna found that two units are one contract, deployed with other immutables. From now on
    /// the code of `unit` belongs to unit `to`, which then knows what both have reached, and so does
    /// every later code that differs from it in the same operands only. The number `unit` stays
    /// valid: its counts so far are still taken under it. Only between calls. Returns whether the
    /// codes are one, which they are not if they differ in more than operands.
    pub fn same_code(&mut self, unit: u32, to: u32) -> bool {
        let now = |seen: &Self, number: u32| {
            let code = &seen.units.get(number as usize)?.code;
            seen.numbers.get(&(code.creation, keccak256(&code.bytes))).copied()
        };
        let (Some(unit), Some(to)) = (now(self, unit), now(self, to)) else { return false };
        if unit == to {
            return true;
        }
        let Some(mut immutables) = self.units[to as usize].code.other_operands(&self.units[unit as usize].code) else {
            return false;
        };
        let old = &mut self.units[unit as usize];
        immutables.append(&mut old.immutables);
        let depths: Vec<u64> = old.marks.iter().map(|mark| mark.depths).collect();
        let edges = old.edges.clone();

        let new = &mut self.units[to as usize];
        immutables.append(&mut new.immutables);
        immutables.sort_by_key(|operand| operand.start);
        immutables.dedup();
        new.immutables = immutables;
        new.marks.iter_mut().zip(depths).for_each(|(mark, depths)| mark.depths |= depths);
        new.edges.iter_mut().zip(edges).for_each(|(word, edges)| *word |= edges);

        self.numbers.values_mut().filter(|number| **number == unit).for_each(|number| *number = to);
        let reached: Vec<_> = self.reached.extract_if(|known, _| known.0 == unit).collect();
        for ((_, block, depth), at) in reached {
            let known = self.reached.entry((to, block, depth)).or_default();
            *known = at.max(*known);
        }
        let endings: Vec<_> = self.endings.extract_if(|known| known.0 == unit).collect();
        self.endings.extend(endings.into_iter().map(|(_, last, ending)| (to, last, ending)));
        true
    }

    /// Enters the block at `pc`, coming from block `from` of the same frame.
    /// Returns the block, and whether it is new at this depth.
    #[inline]
    pub fn enter(&mut self, number: u32, depth: u16, from: u32, pc: usize) -> (u32, bool) {
        let unit = &mut self.units[number as usize];
        let Some(&at) = unit.code.index.get(pc) else { return (from, false) };
        if at == NONE {
            return (from, false);
        }
        let mark = &mut unit.marks[at as usize];
        if self.counting {
            if mark.in_call == 0 {
                self.entered.push((number, at));
            }
            mark.in_call += 1;
        }
        let fresh = depth < 64 && mark.depths >> depth & 1 == 0;
        if fresh {
            mark.depths |= 1 << depth;
            self.blocks.push((number, at, depth));
        }
        if from != NONE {
            let block = unit.code.blocks[from as usize];
            if block.jumps {
                let hash = ((block.last << 1) ^ pc as u32) & 0xffff;
                let word = &mut unit.edges[hash as usize >> 6];
                if *word >> (hash & 63) & 1 == 0 {
                    *word |= 1 << (hash & 63);
                    self.edges.push((number, block.last, pc as u32));
                }
            }
        }
        (at, fresh)
    }

    /// Notes for Medusa's rule that a frame at `place` goes from block `from`,
    /// or from `START`, to the instruction at `pc`.
    pub fn step(&mut self, place: u32, number: u32, from: u32, pc: usize) {
        let code = &self.units[number as usize].code;
        // Behind the end of the code is a STOP that is no instruction of it.
        if pc >= code.bytes.len() {
            return;
        }
        if from == START {
            self.steps.note(place, Step::Enter);
        } else if let block = code.blocks[from as usize] && block.jumps {
            self.steps.note(place, Step::Jump { from: block.last, to: pc as u32 });
        }
    }

    /// Notes for Medusa's rule that a frame at `place` ended in `block`, at
    /// its last instruction or, if it stopped before that, at `at`.
    pub fn end(&mut self, place: u32, number: u32, block: u32, at: Option<u32>, failed: bool) {
        if let Some(block) = self.units[number as usize].code.blocks.get(block as usize) {
            self.steps.note(place, Step::End { at: at.unwrap_or(block.last), failed });
        }
    }

    /// A frame stopped at the instruction `at` and did not finish `block`,
    /// the last one it entered; `fresh` is what `enter` said then. As in hevm
    /// the block counts up to that instruction, for this one time.
    pub fn cut(&mut self, number: u32, block: u32, depth: u16, fresh: bool, at: u32) {
        let unit = &mut self.units[number as usize];
        let Some(&whole) = unit.code.blocks.get(block as usize) else { return };
        if at == whole.last {
            return;
        }
        let mark = &mut unit.marks[block as usize];
        if fresh {
            // Nothing has finished it at this depth. A frame that finished it
            // before this one entered it keeps what it reported.
            mark.depths &= !(1 << depth);
            if let Some(known) = self.blocks.iter().rposition(|known| *known == (number, block, depth)) {
                self.blocks.swap_remove(known);
            }
        }
        // Not inside: the instruction that leads here failed, the block was never reached.
        let inside = (whole.start..whole.last).contains(&at);
        if self.counting {
            mark.in_call = mark.in_call.saturating_sub(1);
            if inside {
                self.stopped.push((number, block, at));
            }
        }
        if inside && depth < 64 && mark.depths >> depth & 1 == 0 {
            let before = self.reached.get(&(number, block, depth)).copied();
            if before.is_none_or(|before| before < at) {
                self.reached.insert((number, block, depth), at);
                self.parts.push((number, block, depth, at, before));
            }
        }
    }

    /// The call is over and stays: its entries go to the totals.
    pub fn keep(&mut self, reverted: bool) {
        if !self.counting {
            return;
        }
        for (unit, block) in self.entered.drain(..) {
            let mark = &mut self.units[unit as usize].marks[block as usize];
            let entries = std::mem::take(&mut mark.in_call);
            if entries == 0 {
                continue; // every frame stopped inside the block, see `cut`
            }
            if let Some(run) = &mut self.run {
                run.entered.push((unit, block, entries, reverted));
                continue;
            }
            mark.done += entries;
            if reverted {
                mark.reverted += entries;
            }
        }
        if let Some(run) = &mut self.run {
            run.stopped.extend(self.stopped.drain(..).map(|stop| (stop, reverted)));
            run.calls += 1;
            return;
        }
        for stop in self.stopped.drain(..) {
            let (frames, reverts) = self.stops.entry(stop).or_default();
            *frames += 1;
            *reverts += reverted as u64;
        }
        self.waiting += 1;
    }

    /// A call is made a second time, see `Machine::call`.
    pub fn runs_twice(&mut self) {
        match &mut self.run {
            Some(run) => run.twice += 1,
            None => self.twice += 1,
        }
    }

    /// Notes the last instruction of a call and how it ended. Whether that is new.
    pub fn ended(&mut self, last: (u32, u32), ending: Ending) -> bool {
        self.endings.insert((last.0, last.1, ending))
    }

    /// From now to `end_call_of_run` a call belongs to a run that may be taken back.
    pub fn begin_call_of_run(&mut self, run: OfRun) {
        self.run = Some(run);
    }

    /// `ended`: the last instruction of the call and how it ended, or nothing if the call was not
    /// finished. Also says whether the call reached something new, which is not reported then.
    pub fn end_call_of_run(&mut self, ended: Option<((u32, u32), Ending)>) -> (OfRun, bool) {
        let mut run = self.run.take().expect("the call of a run was begun");
        let mut new = !(self.blocks.is_empty() && self.edges.is_empty() && self.parts.is_empty());
        run.blocks.append(&mut self.blocks);
        run.edges.append(&mut self.edges);
        run.parts.append(&mut self.parts);
        if let Some((last, ending)) = ended
            && self.ended(last, ending)
        {
            run.endings.push((last.0, last.1, ending));
            new = true;
        }
        (run, new)
    }

    /// The run stays: its entries go to the totals.
    pub fn keep_run(&mut self, run: OfRun) {
        for (unit, block, entries, reverted) in run.entered {
            let mark = &mut self.units[unit as usize].marks[block as usize];
            mark.done += entries;
            mark.reverted += if reverted { entries } else { 0 };
        }
        for (stop, reverted) in run.stopped {
            let (frames, reverts) = self.stops.entry(stop).or_default();
            *frames += 1;
            *reverts += reverted as u64;
        }
        self.twice += run.twice;
        self.waiting += run.calls;
    }

    /// The run is made again elsewhere: what it reached is new once more.
    pub fn undo_run(&mut self, run: OfRun) {
        for ending in &run.endings {
            self.endings.remove(ending);
        }
        (self.blocks, self.edges, self.parts) = (run.blocks, run.edges, run.parts);
        self.undo();
    }

    /// The counts of one run, written as `take_counts` does.
    pub fn counts_of_run(&self, run: &OfRun, out: &mut Vec<u64>) {
        let mut entered: BTreeMap<(u32, u32), (u64, u64)> = BTreeMap::new();
        for &(unit, block, entries, reverted) in &run.entered {
            let (all, reverts) = entered.entry((unit, block)).or_default();
            *all += entries;
            *reverts += if reverted { entries } else { 0 };
        }
        let mut stopped: BTreeMap<(u32, u32, u32), (u64, u64)> = BTreeMap::new();
        for &(stop, reverted) in &run.stopped {
            let (frames, reverts) = stopped.entry(stop).or_default();
            *frames += 1;
            *reverts += reverted as u64;
        }
        let mut pieces = Pieces::new();
        let block = |unit: u32, block: u32| self.units[unit as usize].code.blocks[block as usize];
        for ((unit, at), (entries, reverted)) in entered {
            pieces.entry(unit).or_default().push((block(unit, at), entries, reverted));
        }
        for ((unit, at, last), (frames, reverts)) in stopped {
            pieces.entry(unit).or_default().push((Block { last, ..block(unit, at) }, frames, reverts));
        }
        self.write_counts(run.twice, &pieces, out);
    }

    /// The call is given back to hevm, which reports its coverage itself, or
    /// it runs again.
    pub fn undo(&mut self) {
        self.steps.undo();
        for (unit, block) in self.entered.drain(..) {
            self.units[unit as usize].marks[block as usize].in_call = 0;
        }
        self.stopped.clear();
        for (unit, block, depth, _, before) in self.parts.drain(..).rev() {
            match before {
                Some(at) => self.reached.insert((unit, block, depth), at),
                None => self.reached.remove(&(unit, block, depth)),
            };
        }
        for (unit, block, depth) in self.blocks.drain(..) {
            self.units[unit as usize].marks[block as usize].depths &= !(1 << depth);
        }
        for (unit, from, to) in self.edges.drain(..) {
            let hash = ((from << 1) ^ to) & 0xffff;
            self.units[unit as usize].edges[hash as usize >> 6] &= !(1 << (hash & 63));
        }
    }

    /// Nothing was covered yet. The codes keep their numbers, and their counts.
    ///
    /// Only for `Machine::forget`, which has to hear of the new `generation`.
    pub(super) fn forget(&mut self) {
        for unit in &mut self.units {
            unit.marks.iter_mut().for_each(|mark| mark.depths = 0);
            unit.edges.fill(0);
        }
        self.reached.clear();
        self.endings.clear();
        self.generation += 1;
    }

    /// The counts since the last time, by instruction, only between calls:
    /// calls that ran twice, number of units, then for each unit its number
    /// and the number of pieces, and for each piece the entries, those in
    /// reverted calls, the number of instructions and their pcs. A piece is a
    /// block, or a block up to the instruction where frames stopped in it.
    pub fn take_counts(&mut self, out: &mut Vec<u64>) {
        let twice = std::mem::take(&mut self.twice);
        self.waiting = 0;
        // A code that Echidna has not been sent keeps its counts until it has.
        let mut pieces = Pieces::new();
        for (number, Unit { code, marks, .. }) in self.units.iter_mut().enumerate().filter(|(_, unit)| unit.sent) {
            let whole = marks.iter_mut().zip(&code.blocks).filter(|(mark, _)| mark.done != 0);
            let whole = whole.map(|(mark, block)| (*block, std::mem::take(&mut mark.done), std::mem::take(&mut mark.reverted)));
            let whole: Vec<_> = whole.collect();
            if !whole.is_empty() {
                pieces.insert(number as u32, whole);
            }
        }
        let units = &self.units;
        self.stops.retain(|&(number, block, at), &mut (frames, reverts)| {
            let unit = &units[number as usize];
            if unit.sent {
                let part = Block { last: at, ..unit.code.blocks[block as usize] };
                pieces.entry(number).or_default().push((part, frames, reverts));
            }
            !unit.sent
        });
        self.write_counts(twice, &pieces, out);
    }

    fn write_counts(&self, twice: u64, pieces: &Pieces, out: &mut Vec<u64>) {
        out.extend([twice, pieces.len() as u64]);
        for (&number, pieces) in pieces {
            let code = &self.units[number as usize].code;
            out.extend([number as u64, pieces.len() as u64]);
            for &(piece, entries, reverted) in pieces {
                out.extend([entries, reverted, code.pcs(piece).count() as u64]);
                out.extend(code.pcs(piece).map(u64::from));
            }
        }
    }

    /// After a call, what Echidna has to do. 1: forget the numbers of the
    /// codes, they start again with the next call. 2: take the counts, before that.
    pub fn after_call(&mut self) -> u64 {
        self.full = self.units.len() > 3000 || self.numbers.len() > 100_000;
        let take = self.counting && (self.full || self.waiting >= TAKE_EVERY);
        self.full as u64 | (take as u64) << 1
    }

    /// Before a call, and before a run that may be taken back: forget everything
    /// once there were too many codes. Echidna then hears about old blocks
    /// again, which changes nothing.
    ///
    /// Only for `Machine::before_call`, for the same reason as `forget`.
    pub(super) fn before_call(&mut self) {
        if self.full && self.run.is_none() {
            *self = Self { counting: self.counting, generation: self.generation + 1, ..Self::default() };
        }
    }
}

pub const START: u32 = NONE;

#[cfg(test)]
mod tests {
    use super::*;

    /// Two pushes of 32 bytes in the first block, and a jump to one of two ends.
    fn with_immutables(first: u8, second: u8) -> Vec<u8> {
        [&[op::PUSH32][..], &[first; 32], &[op::PUSH32], &[second; 32], &hex!("5f35604857005b00")].concat()
    }

    #[test]
    fn a_run_has_the_same_counts_as_its_calls() {
        let code = with_immutables(1, 1);
        let counts = |of_run: bool, calls: &[(bool, bool)]| {
            let (mut seen, codes) = (Seen::default(), Codes::default());
            seen.counting = true;
            let unit = seen.unit(&codes, false, keccak256(&code), &code);
            seen.units[unit as usize].sent = true;
            let (mut run, mut out) = (OfRun::default(), Vec::new());
            for &(stops, reverted) in calls {
                if of_run {
                    seen.begin_call_of_run(std::mem::take(&mut run));
                }
                let (block, _) = seen.enter(unit, 0, START, 0);
                let (block, fresh) = seen.enter(unit, 0, block, code.len() - 2);
                if stops {
                    seen.cut(unit, block, 0, fresh, code.len() as u32 - 2);
                }
                seen.keep(reverted);
                if of_run {
                    run = seen.end_call_of_run(None).0;
                }
            }
            if of_run { seen.counts_of_run(&run, &mut out) } else { seen.take_counts(&mut out) }
            out
        };
        // whether the frame stops inside the second block, and whether the call reverts
        let all = [(true, false), (true, true), (false, true), (false, false)];
        for calls in [&all[..], &all[..2], &all[2..]] {
            assert_eq!(counts(true, calls), counts(false, calls));
        }
    }

    #[test]
    fn a_contract_is_one_unit_with_all_its_immutables() {
        let (mut seen, codes) = (Seen::default(), Codes::default());
        seen.counting = true;
        let unit = |seen: &mut Seen, creation, code: &[u8]| seen.unit(&codes, creation, keccak256(code), code);
        let first = unit(&mut seen, false, &with_immutables(1, 1));
        let second = unit(&mut seen, false, &with_immutables(2, 1));
        assert_ne!(first, second, "nobody said yet that they are one contract");
        let end = with_immutables(1, 1).len() - 2;

        // each of them reaches something else, and one of them stops inside its first block at depth 1
        seen.enter(first, 0, START, 0);
        seen.enter(second, 0, 0, end);
        seen.ended((second, end as u32 + 1), Ending::Other);
        let (block, fresh) = seen.enter(second, 1, START, 0);
        seen.cut(second, block, 1, fresh, 33);
        seen.keep(false);
        let new = |seen: &mut Seen| (std::mem::take(&mut seen.blocks), std::mem::take(&mut seen.edges), std::mem::take(&mut seen.parts));
        let (blocks, edges, parts) = new(&mut seen);
        assert_eq!((blocks.len(), edges.len(), parts.len()), (2, 1, 1));

        assert!(seen.same_code(second, first));
        assert!(seen.same_code(second, first), "again, with the old number");
        assert_eq!(unit(&mut seen, false, &with_immutables(2, 1)), first);
        // nothing that either of them reached is new
        seen.enter(first, 0, 0, end);
        assert!(!seen.ended((first, end as u32 + 1), Ending::Other));
        let (block, fresh) = seen.enter(first, 1, START, 0);
        seen.cut(first, block, 1, fresh, 33);
        assert_eq!(new(&mut seen), Default::default());
        seen.keep(true);
        // and no entry is lost, also none of the old number
        seen.units.iter_mut().for_each(|unit| unit.sent = true);
        let entries = |seen: &Seen, unit: u32| seen.units[unit as usize].marks.iter().map(|mark| mark.done).sum::<u64>();
        assert_eq!((entries(&seen, first), entries(&seen, second)), (2, 1));
        assert_eq!(seen.stops.len(), 2);
        let mut counts = Vec::new();
        seen.take_counts(&mut counts);
        assert_eq!(counts[..2], [0, 2], "both numbers have counts");

        // a third value of the same immutable is known at once, one of another is not
        let units = seen.units.len();
        assert_eq!(unit(&mut seen, false, &with_immutables(3, 1)), first);
        assert_eq!(seen.units.len(), units);
        let other = unit(&mut seen, false, &with_immutables(3, 2));
        assert_ne!(other, first);
        let last = unit(&mut seen, false, &with_immutables(3, 3));
        assert!(seen.same_code(last, other) && seen.same_code(second, last));
        for code in [with_immutables(1, 1), with_immutables(3, 2), with_immutables(8, 9)] {
            assert_eq!(unit(&mut seen, false, &code), other);
        }

        // other instructions, another length, creation codes, numbers that do not exist
        let mut changed = with_immutables(1, 1);
        changed[end + 1] = op::INVALID;
        let changed = unit(&mut seen, false, &changed);
        let longer = unit(&mut seen, false, &[&with_immutables(1, 1)[..], &[0]].concat());
        let creation = [1, 2].map(|value| unit(&mut seen, true, &with_immutables(value, 1)));
        assert_ne!(creation[0], creation[1]);
        for (unit, to) in [(changed, first), (longer, first), (creation[0], creation[1]), (creation[0], first), (99, first), (first, 99)] {
            assert!(!seen.same_code(unit, to));
        }
    }

    #[test]
    fn clones_of_one_implementation_are_one_unit() {
        let clone = |creation: bool, implementation: u8, data: &[u8]| {
            let length = (data.len() as u16 + 2).to_be_bytes();
            let parts: [&[u8]; 9] = [&hex!("3d3d3d3d363d3d3761"), &length, &hex!("603736393661"), &length, &hex!("013d73"), &[implementation; 20],
                &hex!("5af43d3d93803e603557fd5bf3"), data, &length];
            let runtime = parts.concat();
            let size = (runtime.len() as u16).to_be_bytes();
            let parts: [&[u8]; 4] = [&[0x61], &size, &hex!("3d81600a3d39f3"), &runtime];
            if creation { parts.concat() } else { runtime }
        };
        let (mut seen, codes) = (Seen::default(), Codes::default());
        let mut unit = |creation, code: &[u8]| seen.unit(&codes, creation, keccak256(code), code);
        for creation in [false, true] {
            let first = unit(creation, &clone(creation, 1, b"one"));
            assert_eq!(unit(creation, &clone(creation, 1, b"another, and longer")), first);
            assert_eq!(unit(creation, &clone(creation, 1, b"")), first);
            let other = unit(creation, &clone(creation, 2, b"one"));
            assert_ne!(other, first);
            assert_eq!(unit(creation, &clone(creation, 2, b"two")), other);
            // one other byte anywhere but in the sizes, and it is a code of its own
            let code = clone(creation, 1, b"one");
            let sizes: Vec<usize> = if creation { vec![1, 2, 19, 20, 27, 28] } else { vec![9, 10, 17, 18] };
            let mut own = vec![first, other];
            for at in 0..code.len() - 5 {
                let mut changed = code.clone();
                changed[at] ^= 1;
                let number = unit(creation, &changed);
                assert_eq!(number == first, sizes.contains(&at), "byte {at}");
                assert!(number == first || !own.contains(&number), "byte {at}");
                own.push(number);
            }
        }
        // the same program for the code as it is sent to Echidna
        let program = clone_program(false, &clone(false, 1, b"one")).unwrap();
        assert_eq!(clone_program(false, &program), Some(program.clone()));
        assert_eq!(program.len(), 55);
        assert_eq!(clone_program(true, &clone(true, 1, b"one")).unwrap()[10..], program);
        assert_eq!(clone_program(true, &clone(false, 1, b"one")), None);
        assert_eq!(clone_program(false, &program[..54]), None);
    }

    #[test]
    fn a_contract_is_one_unit_with_all_its_constructor_arguments() {
        let ipfs = |hash: u8, compiler: &[u8]| {
            let map = [&b"\xa2\x64ipfs\x58\x22\x12\x20"[..], &[hash; 32], compiler].concat();
            [&map[..], &(map.len() as u16).to_be_bytes()].concat()
        };
        let bzzr = [&b"\xa2\x65bzzr1\x58\x20"[..], &[7; 32], b"\x64solc\x43\x00\x05\x11\x00\x32"].concat();
        let solc = &b"\x64solc\x43\x00\x08\x1c"[..];
        let all = [ipfs(1, solc), ipfs(1, b"\x65solar\x43\x00\x03\x00"), ipfs(1, b"\x65solar\x78\x090.3.0-dev"), bzzr];
        let (mut seen, codes) = (Seen::default(), Codes::default());
        let mut unit = |creation, parts: &[&[u8]]| {
            let code = parts.concat();
            seen.unit(&codes, creation, keccak256(&code), &code)
        };
        let word = |n: u8| [n; 32];
        let mut known = Vec::new();
        for metadata in &all {
            let first = unit(true, &[&[op::PUSH0, op::STOP], metadata]);
            assert!(!known.contains(&first));
            for n in 0..20 {
                assert_eq!(unit(true, &[&[op::PUSH0, op::STOP], metadata, &word(n)]), first);
                assert_eq!(unit(true, &[&[op::PUSH0, op::STOP], metadata, &word(n), b"and longer"]), first);
            }
            // another code before the metadata is another contract
            let other = unit(true, &[&[op::PUSH1, 1, op::STOP], metadata, &word(1)]);
            assert_ne!(other, first);
            // a contract that is an argument, or is made by the constructor, is not cut in two
            let mut inner = |inner: u8| unit(true, &[&[op::PUSH0, op::STOP], metadata, &[inner], &ipfs(9, solc), &word(1)]);
            let (one, two) = (inner(1), inner(2));
            assert!(one != two && ![first, other].contains(&one) && ![first, other].contains(&two));
            // runtime code keeps what is behind its metadata
            let mut runtime = |n: u8| unit(false, &[&[op::PUSH0, op::STOP], metadata, &word(n)]);
            assert_ne!(runtime(1), runtime(2));
            known.extend([first, other, one, two]);
        }
        // other sources, the same code
        assert!(!known.contains(&unit(true, &[&[op::PUSH0, op::STOP], &ipfs(2, solc), &word(1)])));
        // Without a hash of the sources, or with a wrong length, nothing is cut.
        let mut broken = all[0].clone();
        *broken.last_mut().unwrap() += 1;
        for metadata in [&b"\xa1\x64solc\x43\x00\x08\x1c\x00\x0a"[..], &broken, &all[0][..all[0].len() - 1], &[]] {
            assert_ne!(unit(true, &[&[op::PUSH0, op::STOP], metadata, &word(1)]), unit(true, &[&[op::PUSH0, op::STOP], metadata, &word(2)]));
        }
        // the part that Echidna is sent is found again as it is
        let code = [&[op::PUSH0, op::STOP], &all[0][..], &word(1)].concat();
        let program = code_program(true, &code).unwrap();
        assert_eq!(program[..], code[..code.len() - 32]);
        assert_eq!(code_program(true, &program), None);
    }

    #[test]
    fn counts_of_kept_calls_only() {
        // PUSH1 0, PUSH1 0, REVERT and then a block that is never entered
        let code = [op::PUSH1, 0, op::PUSH1, 0, op::REVERT, op::JUMPDEST, op::STOP];
        let mut seen = Seen { counting: true, ..Seen::default() };
        let unit = seen.unit(&Codes::default(), false, B256::ZERO, &code);
        seen.units[unit as usize].sent = true;
        let enter = |seen: &mut Seen| seen.enter(unit, 0, START, 0);

        enter(&mut seen);
        enter(&mut seen);
        seen.keep(false);
        enter(&mut seen);
        seen.keep(true);
        // a frame that stops at the second instruction, in a call that does not stay
        let (block, fresh) = enter(&mut seen);
        seen.cut(unit, block, 0, fresh, 2);
        seen.undo();
        // and in calls that stay
        for reverted in [false, true] {
            let (block, fresh) = enter(&mut seen);
            seen.cut(unit, block, 0, fresh, 2);
            seen.keep(reverted);
        }
        // one that stops at the last instruction has run the whole block
        let (block, fresh) = enter(&mut seen);
        seen.cut(unit, block, 0, fresh, 4);
        seen.keep(false);

        let mut out = Vec::new();
        seen.take_counts(&mut out);
        // no call ran twice; one unit, number 0, two pieces: the block 4 times, once
        // reverted, 3 instructions; its first two instructions twice, once reverted
        assert_eq!(out, [0, 1, 0, 2, 4, 1, 3, 0, 2, 4, 2, 1, 2, 0, 2]);
        out.clear();
        seen.take_counts(&mut out);
        assert_eq!(out, [0, 0]);
    }

    /// What a call reports as new: blocks, and (last instruction, depth) of
    /// blocks in which a frame stopped. The lists are empty after it.
    fn news(seen: &mut Seen) -> (Vec<(u32, u32, u16)>, Vec<(u32, u16)>) {
        let parts = seen.parts.drain(..).map(|(_, _, depth, at, _)| (at, depth)).collect();
        (seen.blocks.drain(..).collect(), parts)
    }

    #[test]
    fn a_block_is_known_as_far_as_a_frame_came() {
        let code = [op::PUSH1, 0, op::PUSH1, 0, op::REVERT, op::JUMPDEST, op::STOP];
        let mut seen = Seen::default();
        let unit = seen.unit(&Codes::default(), false, B256::ZERO, &code);
        let stop = |seen: &mut Seen, depth: u16, at: u32| {
            let (block, fresh) = seen.enter(unit, depth, START, 0);
            seen.cut(unit, block, depth, fresh, at);
        };
        // up to the first instruction; then the same and less are not new, more is
        stop(&mut seen, 0, 0);
        assert_eq!(news(&mut seen), (vec![], vec![(0, 0)]));
        stop(&mut seen, 0, 0);
        assert_eq!(news(&mut seen), (vec![], vec![]));
        stop(&mut seen, 0, 2);
        assert_eq!(news(&mut seen), (vec![], vec![(2, 0)]));
        stop(&mut seen, 0, 0);
        assert_eq!(news(&mut seen), (vec![], vec![]));
        // each depth on its own
        stop(&mut seen, 1, 0);
        assert_eq!(news(&mut seen), (vec![], vec![(0, 1)]));
        // the last instruction is the whole block; after that nothing is new there
        stop(&mut seen, 0, 4);
        assert_eq!(news(&mut seen), (vec![(unit, 0, 0)], vec![]));
        stop(&mut seen, 0, 2);
        assert_eq!(news(&mut seen), (vec![], vec![]));
        assert_eq!(seen.enter(unit, 0, START, 0), (0, false));
        // a call that does not stay leaves nothing known
        stop(&mut seen, 2, 2);
        seen.undo();
        stop(&mut seen, 2, 0);
        assert_eq!(news(&mut seen), (vec![], vec![(0, 2)]));
        // and all of it is new again for a call that has to report everything
        seen.forget();
        stop(&mut seen, 0, 0);
        assert_eq!(news(&mut seen), (vec![], vec![(0, 0)]));
    }

    #[test]
    fn finished_first_and_stopped_later_in_one_call() {
        let code = [op::PUSH1, 0, op::PUSH1, 0, op::REVERT];
        let mut seen = Seen::default();
        let unit = seen.unit(&Codes::default(), false, B256::ZERO, &code);
        // twice in one call at the same depth; the second frame stops half way
        assert_eq!(seen.enter(unit, 1, START, 0), (0, true));
        let (block, fresh) = seen.enter(unit, 1, START, 0);
        seen.cut(unit, block, 1, fresh, 2);
        assert_eq!(news(&mut seen), (vec![(unit, 0, 1)], vec![]));
        // the other way round the block is new with the frame that finishes it
        let (block, fresh) = seen.enter(unit, 2, START, 0);
        seen.cut(unit, block, 2, fresh, 2);
        assert_eq!(seen.enter(unit, 2, START, 0), (0, true));
        assert_eq!(news(&mut seen), (vec![(unit, 0, 2)], vec![(2, 2)]));
    }

    #[test]
    fn counts_wait_for_the_code() {
        let mut seen = Seen { counting: true, ..Seen::default() };
        let unit = seen.unit(&Codes::default(), false, B256::ZERO, &[op::PUSH0, op::STOP]);
        seen.enter(unit, 0, START, 0);
        seen.keep(false);
        let (block, fresh) = seen.enter(unit, 0, START, 0);
        seen.cut(unit, block, 0, fresh, 0);
        seen.keep(false);
        let mut out = Vec::new();
        seen.take_counts(&mut out);
        assert_eq!(out, [0, 0]);
        seen.units[unit as usize].sent = true;
        out.clear();
        seen.take_counts(&mut out);
        // the block once, both instructions; and once only the first
        assert_eq!(out, [0, 1, 0, 2, 1, 0, 2, 0, 1, 1, 0, 1, 0]);
    }
}
