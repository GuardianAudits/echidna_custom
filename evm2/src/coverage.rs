//! Coverage by pieces of straight code: Echidna marks every instruction and
//! every jump, here each piece and jump is reported once per worker and depth.
use alloy_primitives::{B256, map::HashMap};
use evm2::interpreter::op;
use std::sync::{Arc, RwLock, atomic::{AtomicUsize, Ordering}};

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
        if let Some(code) = self.0.read().unwrap().get(&(creation, hash)) {
            return code.clone();
        }
        let code = Arc::new(Code::new(creation, bytes));
        let mut codes = self.0.write().unwrap();
        // Constructor arguments make creation codes that never come back.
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

/// What one worker has seen of a code.
pub struct Unit {
    pub code: Arc<Code>,
    /// Echidna knows the bytes behind this number.
    pub sent: bool,
    /// Per block.
    marks: Vec<Mark>,
    /// Same table and hash as Echidna's `recordEdge`.
    edges: Vec<u64>,
}

#[derive(Default)]
pub struct Seen {
    pub units: Vec<Unit>,
    numbers: HashMap<(bool, B256), u32>,
    /// New in this call: (unit, block, depth) and (unit, from, to).
    pub blocks: Vec<(u32, u32, u16)>,
    pub edges: Vec<(u32, u32, u32)>,
    /// Whether to count how often each block is entered.
    pub counting: bool,
    /// Blocks entered in the running call: (unit, block).
    entered: Vec<(u32, u32)>,
    /// Frames that stopped inside a block, where the block is not counted: in
    /// the running call, and in finished calls since Echidna took the counts.
    broken_in_call: u64,
    broken: u64,
    /// Calls since Echidna took the counts.
    waiting: u32,
    /// Too many codes: forget everything before the next call.
    full: bool,
}

/// Echidna takes the counts after this many calls.
const TAKE_EVERY: u32 = 4096;

impl Seen {
    pub fn unit(&mut self, codes: &Codes, creation: bool, hash: B256, bytes: &[u8]) -> u32 {
        let next = self.units.len() as u32;
        let number = *self.numbers.entry((creation, hash)).or_insert(next);
        if number == next {
            let code = codes.get(creation, hash, bytes);
            let marks = vec![Mark::default(); code.blocks.len()];
            self.units.push(Unit { code, sent: false, marks, edges: vec![0; 1024] });
        }
        number
    }

    /// Enters the block at `pc`, coming from block `from` of the same frame. Returns the block.
    #[inline]
    pub fn enter(&mut self, number: u32, depth: u16, from: u32, pc: usize) -> u32 {
        let unit = &mut self.units[number as usize];
        let Some(&at) = unit.code.index.get(pc) else { return from };
        if at == NONE {
            return from;
        }
        let mark = &mut unit.marks[at as usize];
        if self.counting {
            if mark.in_call == 0 {
                self.entered.push((number, at));
            }
            mark.in_call += 1;
        }
        if depth < 64 && mark.depths >> depth & 1 == 0 {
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
        at
    }

    /// The block was not finished; it counts when it is reached again.
    pub fn retract(&mut self, unit: u32, block: u32, depth: u16) {
        let entry = (unit, block, depth);
        if let Some(at) = self.blocks.iter().rposition(|known| *known == entry) {
            self.blocks.swap_remove(at);
            self.units[unit as usize].marks[block as usize].depths &= !(1 << depth);
        }
    }

    /// The frame stopped somewhere inside this block, its last one. Nobody
    /// knows where, so this entry is not counted.
    pub fn uncount(&mut self, unit: u32, block: u32) {
        if !self.counting {
            return;
        }
        if let Some(mark) = self.units[unit as usize].marks.get_mut(block as usize) {
            mark.in_call = mark.in_call.saturating_sub(1);
        }
        self.broken_in_call += 1;
    }

    /// The call is over and stays: its entries go to the totals.
    pub fn keep(&mut self, reverted: bool) {
        if !self.counting {
            return;
        }
        for (unit, block) in self.entered.drain(..) {
            let mark = &mut self.units[unit as usize].marks[block as usize];
            let entries = std::mem::take(&mut mark.in_call);
            mark.done += entries;
            if reverted {
                mark.reverted += entries;
            }
        }
        self.broken += std::mem::take(&mut self.broken_in_call);
        self.waiting += 1;
    }

    /// The call is given back to hevm, which reports its coverage itself, or
    /// it runs again.
    pub fn undo(&mut self) {
        for (unit, block) in self.entered.drain(..) {
            self.units[unit as usize].marks[block as usize].in_call = 0;
        }
        self.broken_in_call = 0;
        for (unit, block, depth) in self.blocks.drain(..) {
            self.units[unit as usize].marks[block as usize].depths &= !(1 << depth);
        }
        for (unit, from, to) in self.edges.drain(..) {
            let hash = ((from << 1) ^ to) & 0xffff;
            self.units[unit as usize].edges[hash as usize >> 6] &= !(1 << (hash & 63));
        }
    }

    /// Nothing was covered yet. The codes keep their numbers, and their counts.
    pub fn forget(&mut self) {
        for unit in &mut self.units {
            unit.marks.iter_mut().for_each(|mark| mark.depths = 0);
            unit.edges.fill(0);
        }
    }

    /// The counts since the last time, by instruction, only between calls:
    /// broken frames, number of units, then for each unit its number and the
    /// number of blocks, and for each block the entries, those in reverted
    /// calls, the number of instructions and their pcs.
    pub fn take_counts(&mut self, out: &mut Vec<u64>) {
        out.push(std::mem::take(&mut self.broken));
        self.waiting = 0;
        let counted: Vec<usize> = (0..self.units.len())
            // A code that Echidna has not been sent keeps its counts until it has.
            .filter(|at| self.units[*at].sent && self.units[*at].marks.iter().any(|mark| mark.done != 0))
            .collect();
        out.push(counted.len() as u64);
        for number in counted {
            let Unit { code, marks, .. } = &mut self.units[number];
            out.push(number as u64);
            out.push(marks.iter().filter(|mark| mark.done != 0).count() as u64);
            for (mark, block) in marks.iter_mut().zip(&code.blocks).filter(|(mark, _)| mark.done != 0) {
                out.push(std::mem::take(&mut mark.done));
                out.push(std::mem::take(&mut mark.reverted));
                out.push(code.pcs(*block).count() as u64);
                out.extend(code.pcs(*block).map(u64::from));
            }
        }
    }

    /// After a call, what Echidna has to do. 1: forget the numbers of the
    /// codes, they start again with the next call. 2: take the counts, before that.
    pub fn after_call(&mut self) -> u64 {
        self.full = self.units.len() > 3000;
        let take = self.counting && (self.full || self.waiting >= TAKE_EVERY);
        self.full as u64 | (take as u64) << 1
    }

    /// Before a call: forget everything once there were too many codes. Echidna
    /// then hears about old blocks again, which changes nothing.
    pub fn before_call(&mut self) {
        if self.full {
            *self = Self { counting: self.counting, ..Self::default() };
        }
    }
}

pub const START: u32 = NONE;

#[cfg(test)]
mod tests {
    use super::*;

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
        let block = enter(&mut seen);
        seen.uncount(unit, block);
        seen.undo();
        let block = enter(&mut seen);
        seen.uncount(unit, block);
        seen.keep(false);

        let mut out = Vec::new();
        seen.take_counts(&mut out);
        // one broken frame, one unit: number 0, one block: 3 entries, 1 reverted, 3 instructions
        assert_eq!(out, [1, 1, 0, 1, 3, 1, 3, 0, 2, 4]);
        out.clear();
        seen.take_counts(&mut out);
        assert_eq!(out, [0, 0]);
    }

    #[test]
    fn counts_wait_for_the_code() {
        let mut seen = Seen { counting: true, ..Seen::default() };
        let unit = seen.unit(&Codes::default(), false, B256::ZERO, &[op::STOP]);
        seen.enter(unit, 0, START, 0);
        seen.keep(false);
        let mut out = Vec::new();
        seen.take_counts(&mut out);
        assert_eq!(out, [0, 0]);
        seen.units[unit as usize].sent = true;
        out.clear();
        seen.take_counts(&mut out);
        assert_eq!(out, [0, 1, 0, 1, 1, 0, 1, 0]);
    }
}
