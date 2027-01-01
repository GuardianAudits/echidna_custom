//! What the foundry workers of one campaign share, so that a call runs in one of them and all learn
//! from it. All workers whose cores were made with the same `Base` have the same `Exchange`.
//!
//! - The start corpus. As in forge each file is replayed once, for all workers. There one worker
//!   does it before the others begin (`WorkerCorpusSeed`, crates/evm/evm/src/executors/corpus.rs:452),
//!   and the files are dealt out afterwards. Here the workers replay them together, and each worker
//!   gets all of them. Nobody waits: a worker that finds no file left begins with its own runs, and
//!   takes in the rest when it is there. After the first `AT_ONCE` files every second run is its own.
//! - What they find later. This is ours: the workers of forge pass on their finds when they test one
//!   function (`WorkerCorpus::sync`, the same file, 1923), but not in invariant tests.
use crate::lock;
use alloy_primitives::B256;
use foundry_core::{Call, Edge, Found};
use std::{
    collections::{BTreeMap, HashMap, VecDeque},
    sync::{Arc, Mutex, MutexGuard},
};

/// How many finds may wait for one worker. Newer ones push out the oldest.
const MOST: usize = 1000;

/// How often a file is begun. One that never came to its end is kept without having been replayed,
/// so that it is neither lost nor stops one worker after the other.
const TRIES: usize = 2;

/// So many files are replayed one after the other. From then on a worker replays a file at most
/// every second run, because a large start corpus of a slow suite takes far longer than these.
pub const AT_ONCE: usize = 200;

#[derive(Default)]
pub struct Exchange(Mutex<Shared>);

#[derive(Default)]
struct Shared {
    /// The hashes of all files that were given, because every worker is given the same ones, and
    /// their numbers in the start corpus.
    known: HashMap<B256, Option<usize>>,
    start_files: usize,
    waiting: VecDeque<File>,
    /// What was replayed and some worker has not read yet. What all have read goes: each worker has it
    /// in a smaller form.
    done: VecDeque<Replayed>,
    /// So many are gone from the front of `done`. The places in `read` and `Mail::read` count them.
    dropped: usize,
    /// The files of the start corpus among them, by their numbers, with the edges that were new. A
    /// worker that starts again is given the calls once more, but nobody replays them for it.
    dropped_start_files: HashMap<usize, Vec<Edge>>,
    /// How much each worker has read of all that was replayed, by its number.
    read: Vec<usize>,
    /// The finds for each worker, by its number.
    inboxes: Vec<Inbox>,
}

/// A sequence that waits to be replayed.
struct File {
    calls: Vec<Call>,
    number: Option<usize>,
    /// Which one it was of all that the workers were given, also of those that were left out.
    place: Option<u64>,
    tries: usize,
}

/// A sequence that was replayed. The number is that of a file of the start corpus. Sequences that
/// were given later have none.
#[derive(Clone)]
pub struct Replayed {
    pub number: Option<usize>,
    pub found: Arc<Found>,
}

#[derive(Default)]
struct Inbox {
    /// The worker is there and takes part.
    open: bool,
    finds: VecDeque<Arc<Found>>,
    dropped: u64,
}

impl Exchange {
    fn shared(&self) -> MutexGuard<'_, Shared> {
        lock(&self.0)
    }

    #[cfg(test)]
    pub fn finds_waiting(&self) -> Vec<usize> {
        self.shared().inboxes.iter().map(|inbox| inbox.finds.len()).collect()
    }

    #[cfg(test)]
    pub fn files_waiting(&self) -> usize {
        self.shared().waiting.len()
    }

    /// How many files that were replayed are still there for a worker that has not read them.
    #[cfg(test)]
    pub fn files_retained(&self) -> usize {
        self.shared().done.len()
    }

    /// For each of these, whether what its calls compared is missing.
    #[cfg(test)]
    pub fn files_light(&self) -> Vec<bool> {
        self.shared().done.iter().map(|file| file.found.is_light()).collect()
    }

    /// And its calls.
    #[cfg(test)]
    pub fn files_done(&self) -> Vec<Vec<Call>> {
        self.shared().done.iter().map(|file| file.found.calls()).collect()
    }
}

impl Shared {
    fn done(&mut self, file: File, found: Found) {
        self.done.push_back(Replayed { number: file.number, found: Arc::new(found) });
    }

    /// How many were replayed, also those that are gone.
    fn replayed(&self) -> usize {
        self.dropped + self.done.len()
    }

    /// A worker that is gone has read everything, see `Mail::drop`.
    fn compact_what_all_read(&mut self) {
        let total = self.replayed();
        let all_read = self.read.iter().copied().min().unwrap_or(total).min(total);
        for file in self.done.drain(..all_read.saturating_sub(self.dropped)) {
            self.dropped += 1;
            if let Some(number) = file.number {
                self.dropped_start_files.insert(number, file.found.edges.clone());
            }
        }
        // A large start corpus leaves a large buffer.
        if self.done.is_empty() && self.done.capacity() > 64 {
            self.done.shrink_to(0);
        }
    }

    fn give_back(&mut self, mut file: File) {
        file.tries += 1;
        if file.tries == TRIES {
            let found = Found::new(&file.calls, Vec::new());
            self.done(file, found);
        } else {
            self.waiting.push_front(file);
        }
    }
}

/// One worker's part in the exchange.
pub struct Mail {
    exchange: Arc<Exchange>,
    worker: usize,
    /// How much it has read of all that was replayed, as in `Shared::read`.
    read: usize,
    /// Files of the start corpus that were gone when this worker started, by their numbers, until it
    /// takes them in.
    missed: BTreeMap<usize, Arc<Found>>,
    /// The file that it replays now.
    file: Option<File>,
    /// It left the next file for later, and makes a run of its own.
    file_later: bool,
    /// Whether it passes on what it finds and gets what others find.
    finds: bool,
    pub sent: u64,
    pub received: u64,
}

impl Mail {
    /// Every worker has an inbox from the first one on, also before it starts, and what is replayed
    /// stays until it has read it. One that starts again begins with what is still there.
    pub fn new(exchange: Arc<Exchange>, worker: usize, workers: usize, finds: bool) -> Self {
        let mut shared = exchange.shared();
        let count = shared.inboxes.len().max(workers).max(worker + 1);
        shared.inboxes.resize_with(count, || Inbox { open: true, ..Default::default() });
        shared.inboxes[worker].open = finds;
        let read = shared.dropped;
        shared.read.resize(count, read);
        shared.read[worker] = read;
        drop(shared);
        let missed = BTreeMap::new();
        Self { exchange, worker, read, missed, file: None, file_later: false, finds, sent: 0, received: 0 }
    }

    /// Takes a file to be replayed, unless another worker brought it before. A file of the start
    /// corpus has a place among them. If all others have read it already, this worker started later
    /// than they did, and gets it without a replay.
    pub fn give_file(&mut self, hash: B256, calls: Vec<Call>, place: Option<u64>) {
        let mut shared = self.exchange.shared();
        let Some(known) = shared.known.get(&hash).copied() else {
            let number = place.map(|_| shared.start_files);
            shared.known.insert(hash, number);
            shared.start_files += place.is_some() as usize;
            shared.waiting.push_back(File { calls, number, place, tries: 0 });
            return;
        };
        // Before its first run a worker has read nothing, so what is gone now was gone when it started.
        if let Some(number) = known.filter(|_| place.is_some())
            && let Some(edges) = shared.dropped_start_files.get(&number)
        {
            self.missed.insert(number, Arc::new(Found::new(&calls, edges.clone())));
        }
    }

    /// Begins with the next file, if one is left and it is not the turn of an own run.
    pub fn take_file(&mut self) -> bool {
        let mut shared = self.exchange.shared();
        self.file_later = !self.file_later && shared.replayed() >= AT_ONCE;
        self.file = if self.file_later { None } else { shared.waiting.pop_front() };
        self.file.is_some()
    }

    /// The calls of the file that is replayed now.
    pub fn file(&self) -> Option<&[Call]> {
        self.file.as_ref().map(|file| &file.calls[..])
    }

    pub fn place(&self) -> Option<u64> {
        self.file.as_ref()?.place
    }

    pub fn file_is_done(&mut self, found: Found) {
        if let Some(file) = self.file.take() {
            self.exchange.shared().done(file, found);
        }
    }

    pub fn file_was_not_finished(&mut self) {
        if let Some(file) = self.file.take() {
            self.exchange.shared().give_back(file);
        }
    }

    /// The files that were replayed since the last time, by this worker or by another one.
    pub fn new_files(&mut self) -> Vec<Replayed> {
        let mut shared = self.exchange.shared();
        let missed = std::mem::take(&mut self.missed).into_iter();
        let missed = missed.map(|(number, found)| Replayed { number: Some(number), found });
        let offset = self.read.saturating_sub(shared.dropped);
        let new = missed.chain(shared.done.iter().skip(offset).cloned()).collect();
        self.read = shared.replayed();
        shared.read[self.worker] = self.read;
        shared.compact_what_all_read();
        new
    }

    /// Files of the start corpus that this worker has not taken in yet, and how many there are.
    pub fn files_left(&self) -> [u64; 2] {
        let shared = self.exchange.shared();
        let offset = self.read.saturating_sub(shared.dropped);
        let in_queue = shared.done.iter().take(offset).filter(|file| file.number.is_some()).count();
        let read = (shared.dropped_start_files.len() + in_queue).saturating_sub(self.missed.len());
        [shared.start_files.saturating_sub(read), shared.start_files].map(|count| count as u64)
    }

    /// Gives a find to all others.
    pub fn send(&mut self, found: Found) {
        if !self.finds {
            return;
        }
        let found = Arc::new(found);
        for (worker, inbox) in self.exchange.shared().inboxes.iter_mut().enumerate() {
            if worker == self.worker || !inbox.open {
                continue;
            }
            if inbox.finds.len() == MOST {
                inbox.finds.pop_front();
                inbox.dropped += 1;
            }
            inbox.finds.push_back(found.clone());
        }
        self.sent += 1;
    }

    /// The oldest find of another worker.
    pub fn receive(&mut self) -> Option<Arc<Found>> {
        let found = self.exchange.shared().inboxes[self.worker].finds.pop_front();
        self.received += found.is_some() as u64;
        found
    }

    pub fn dropped(&self) -> u64 {
        self.exchange.shared().inboxes[self.worker].dropped
    }
}

/// Nobody writes to a worker that is gone, and another one takes over its file.
impl Drop for Mail {
    fn drop(&mut self) {
        self.file_was_not_finished();
        let mut shared = self.exchange.shared();
        shared.inboxes[self.worker] = Inbox::default();
        // It reads no more, so nothing has to stay for it.
        shared.read[self.worker] = usize::MAX;
        shared.compact_what_all_read();
    }
}
