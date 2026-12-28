//! What the calls of the corpus compared, with equal comparisons stored once.
//!
//! Foundry keeps a list of its own for each call. Most calls of a suite compare the same values, so
//! on one with heavy calls these lists are most of what a worker needs, and only one in seven of
//! their comparisons is different from the others.

use alloy_primitives::map::DefaultHashBuilder;
use foundry_evm_fuzz::sequence::{CmpHints, ComparisonHint, WordPatch};
use indexmap::IndexSet;

/// `CmpHints` of a call, with the numbers of its comparisons.
pub struct Stored {
    operands: Box<[u32]>,
    patches: Box<[WordPatch]>,
}

/// The comparisons of one worker's corpus. The place of one is its number.
#[derive(Default)]
pub struct Comparisons(IndexSet<ComparisonHint, DefaultHashBuilder>);

impl Comparisons {
    pub fn store(&mut self, hints: &[CmpHints]) -> Vec<Stored> {
        hints.iter().map(|call| self.store_call(call)).collect()
    }

    fn store_call(&mut self, call: &CmpHints) -> Stored {
        let mut number = |hint: &ComparisonHint| {
            u32::try_from(self.0.insert_full(*hint).0).expect("no memory holds that many")
        };
        let operands = call.operands.iter().map(&mut number).collect();
        Stored { operands, patches: call.patches.clone().into() }
    }

    /// Exactly what was given to `store`.
    pub fn load(&self, stored: &[Stored]) -> Vec<CmpHints> {
        let load_call = |call: &Stored| CmpHints {
            operands: call.operands.iter().map(|number| self.0[*number as usize]).collect(),
            patches: call.patches.to_vec(),
        };
        stored.iter().map(load_call).collect()
    }

    /// Forgets the comparisons that are in none of `kept`, and gives the others new numbers.
    pub fn clean<'a>(&mut self, kept: impl Iterator<Item = &'a mut Vec<Stored>>) {
        let mut cleaned = Self::default();
        for stored in kept {
            *stored = cleaned.store(&self.load(stored));
        }
        cleaned.0.shrink_to_fit();
        *self = cleaned;
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use alloy_primitives::U256;

    fn call(pairs: &[(u64, u64)]) -> CmpHints {
        let hint = |&(lhs, rhs): &(u64, u64)| ComparisonHint { lhs: U256::from(lhs), rhs: U256::from(rhs) };
        let patches = vec![WordPatch { offset: 4, word: U256::from(pairs.len()) }];
        CmpHints { operands: pairs.iter().map(hint).collect(), patches }
    }

    #[test]
    fn lists_come_back_as_they_were_and_equal_comparisons_are_stored_once() {
        let first = [call(&[(1, 2), (3, 4)]), call(&[]), call(&[(3, 4), (2, 1), (1, 2)])];
        let second = [call(&[(5, 6), (3, 4)])];
        let mut comparisons = Comparisons::default();
        let gone = comparisons.store(&first);
        let mut kept = comparisons.store(&second);
        assert_eq!(comparisons.0.len(), 4);
        assert_eq!(comparisons.load(&gone), first);
        assert_eq!(comparisons.load(&kept), second);

        comparisons.clean([&mut kept].into_iter());
        assert_eq!(comparisons.0.len(), 2);
        assert_eq!(comparisons.load(&kept), second);
    }
}
