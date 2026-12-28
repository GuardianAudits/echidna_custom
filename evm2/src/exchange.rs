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
use alloy_primitives::B256;
use foundry_core::{Call, Found};
use std::{
    collections::{HashSet, VecDeque},
    sync::{Arc, Mutex, MutexGuard, PoisonError},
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
    /// The hashes of all files that were given, because every worker is given the same ones.
    known: HashSet<B256>,
    start_files: usize,
    waiting: VecDeque<File>,
    /// Never gets shorter: each worker remembers how far it has read.
    done: Vec<Replayed>,
    /// How many of `done` each worker has read, by its number.
    read: Vec<usize>,
    /// So many of `done` were read by all, and are there without what their calls compared: each
    /// worker has that in a smaller form.
    light: usize,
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
        self.0.lock().unwrap_or_else(PoisonError::into_inner)
    }

    #[cfg(test)]
    pub fn finds_waiting(&self) -> Vec<usize> {
        self.shared().inboxes.iter().map(|inbox| inbox.finds.len()).collect()
    }

    #[cfg(test)]
    pub fn files_waiting(&self) -> usize {
        self.shared().waiting.len()
    }

    /// For each file that was replayed, whether what its calls compared is gone.
    #[cfg(test)]
    pub fn files_light(&self) -> Vec<bool> {
        self.shared().done.iter().map(|file| file.found.is_light()).collect()
    }

    #[cfg(test)]
    pub fn files_done(&self) -> Vec<Vec<Call>> {
        self.shared().done.iter().map(|file| file.found.calls()).collect()
    }
}

impl Shared {
    fn done(&mut self, file: File, found: Found) {
        self.done.push(Replayed { number: file.number, found: Arc::new(found) });
    }

    fn lighten_what_all_read(&mut self) {
        let all_read = self.read.iter().copied().min().unwrap_or_default().min(self.done.len());
        for file in self.done.get_mut(self.light..all_read).into_iter().flatten() {
            file.found = Arc::new(file.found.light());
        }
        self.light = self.light.max(all_read);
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
    /// How much of `Shared::done` it has read.
    read: usize,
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
    /// Every worker has an inbox from the first one on, also before it starts.
    pub fn new(exchange: Arc<Exchange>, worker: usize, workers: usize, finds: bool) -> Self {
        let mut shared = exchange.shared();
        let count = shared.inboxes.len().max(workers).max(worker + 1);
        shared.inboxes.resize_with(count, || Inbox { open: true, ..Default::default() });
        shared.inboxes[worker].open = finds;
        shared.read.resize(count, 0);
        shared.read[worker] = 0;
        drop(shared);
        Self { exchange, worker, read: 0, file: None, file_later: false, finds, sent: 0, received: 0 }
    }

    /// Takes a file to be replayed, unless another worker brought it before. A file of the start
    /// corpus has a place among them.
    pub fn give_file(&mut self, hash: B256, calls: Vec<Call>, place: Option<u64>) {
        let mut shared = self.exchange.shared();
        if shared.known.insert(hash) {
            let number = place.map(|_| shared.start_files);
            shared.start_files += place.is_some() as usize;
            shared.waiting.push_back(File { calls, number, place, tries: 0 });
        }
    }

    /// Begins with the next file, if one is left and it is not the turn of an own run.
    pub fn take_file(&mut self) -> bool {
        let mut shared = self.exchange.shared();
        self.file_later = !self.file_later && shared.done.len() >= AT_ONCE;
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
        let new = shared.done[self.read..].to_vec();
        self.read += new.len();
        shared.read[self.worker] = self.read;
        shared.lighten_what_all_read();
        new
    }

    /// Files of the start corpus that this worker has not taken in yet, and how many there are.
    pub fn files_left(&self) -> [u64; 2] {
        let shared = self.exchange.shared();
        let read = shared.done[..self.read].iter().filter(|file| file.number.is_some()).count();
        [shared.start_files - read, shared.start_files].map(|count| count as u64)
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
    }
}
