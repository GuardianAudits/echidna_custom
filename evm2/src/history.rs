//! What is new for a medusish worker, by Medusa's rule: a step that no worker
//! of its kind made before. Translated from Medusa,
//! fuzzing/coverage/coverage_tracer.go.
use crate::coverage::CodeKey;
use alloy_primitives::{Address, map::{HashMap, HashSet}};
use std::sync::Mutex;

/// A step of a frame. Straight code between two of them says nothing more.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Step {
    /// The frame started (:233-235).
    Enter,
    /// From a JUMP or JUMPI to the instruction after it, taken or not (:236-237).
    Jump { from: u32, to: u32 },
    /// The last instruction, and whether the frame failed there (:178-185).
    End { at: u32, failed: bool },
}

/// Steps count for a code at an address (:151, :268). Clones of one
/// implementation have one key, and so have contracts of one source with other
/// constructor arguments or immutables, but each its address. What was made after the
/// starting state is all at the address zero (:131-142): otherwise each new
/// contract would make everything new again.
pub type Place = (Address, CodeKey);

/// The steps of all workers of one kind.
#[derive(Default)]
pub struct History(Mutex<HashSet<(Place, Step)>>);

impl History {
    pub fn len(&self) -> usize {
        self.0.lock().unwrap().len()
    }

    #[cfg(test)]
    pub fn same(&self, steps: &HashSet<(Place, Step)>) -> bool {
        *self.0.lock().unwrap() == *steps
    }
}

/// The steps that one machine knows. It asks the shared history only about
/// steps that are new to itself, which are few after a while.
#[derive(Default)]
pub struct Steps {
    places: Vec<(Place, HashSet<Step>)>,
    numbers: HashMap<Place, u32>,
    /// New to this machine in the running call: number of the place, and step.
    new: Vec<(u32, Step)>,
}

impl Steps {
    pub fn place(&mut self, place: Place) -> u32 {
        *self.numbers.entry(place).or_insert_with(|| {
            self.places.push((place, HashSet::default()));
            self.places.len() as u32 - 1
        })
    }

    #[inline]
    pub fn note(&mut self, place: u32, step: Step) {
        if self.places[place as usize].1.insert(step) {
            self.new.push((place, step));
        }
    }

    /// The call does not stay, or it runs again.
    pub fn undo(&mut self) {
        for (place, step) in self.new.drain(..) {
            self.places[place as usize].1.remove(&step);
        }
    }

    /// The call stays, reverted or not. Whether one of its steps is new to all.
    pub fn keep(&mut self, history: &History) -> bool {
        if self.new.is_empty() {
            return false;
        }
        let mut known = history.0.lock().unwrap();
        // every step has to go in, so this does not stop at the first new one
        self.new.drain(..).fold(false, |new, (place, step)| known.insert((self.places[place as usize].0, step)) | new)
    }
}
