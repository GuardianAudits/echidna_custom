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

/// What one worker has seen of a code.
pub struct Unit {
    pub code: Arc<Code>,
    /// Echidna knows the bytes behind this number.
    pub sent: bool,
    /// Per block: the call depths, as bits.
    depths: Vec<u64>,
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
}

impl Seen {
    pub fn unit(&mut self, codes: &Codes, creation: bool, hash: B256, bytes: &[u8]) -> u32 {
        let next = self.units.len() as u32;
        let number = *self.numbers.entry((creation, hash)).or_insert(next);
        if number == next {
            let code = codes.get(creation, hash, bytes);
            let depths = vec![0; code.blocks.len()];
            self.units.push(Unit { code, sent: false, depths, edges: vec![0; 1024] });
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
        if depth < 64 {
            let depths = &mut unit.depths[at as usize];
            if *depths >> depth & 1 == 0 {
                *depths |= 1 << depth;
                self.blocks.push((number, at, depth));
            }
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
            self.units[unit as usize].depths[block as usize] &= !(1 << depth);
        }
    }

    /// The call is given back to hevm, which reports its coverage itself.
    pub fn undo(&mut self) {
        for (unit, block, depth) in self.blocks.drain(..) {
            self.units[unit as usize].depths[block as usize] &= !(1 << depth);
        }
        for (unit, from, to) in self.edges.drain(..) {
            let hash = ((from << 1) ^ to) & 0xffff;
            self.units[unit as usize].edges[hash as usize >> 6] &= !(1 << (hash & 63));
        }
    }

    /// Nothing was covered yet. The codes keep their numbers.
    pub fn forget(&mut self) {
        for unit in &mut self.units {
            unit.depths.fill(0);
            unit.edges.fill(0);
        }
    }

    /// After a call: forget everything once there are too many codes. Echidna
    /// then hears about old blocks again, which changes nothing.
    pub fn trim(&mut self) -> bool {
        let full = self.units.len() > 3000;
        if full {
            *self = Self::default();
        }
        full
    }
}

pub const START: u32 = NONE;
