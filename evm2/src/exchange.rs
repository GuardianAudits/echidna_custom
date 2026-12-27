//! Foundry workers of one campaign pass on what they find. This is ours: the workers of forge do it
//! when they test one function (`WorkerCorpus::sync`, crates/evm/evm/src/executors/corpus.rs:1923),
//! but not in invariant tests. As there, a worker replays what it receives and keeps it by its own
//! rule. Other than there nothing is written to disk, and there is no master in the middle.
use foundry_core::Call;
use std::{
    collections::VecDeque,
    sync::{Arc, Mutex, MutexGuard, PoisonError},
};

/// How many sequences may wait for one worker. Newer ones push out the oldest.
const MOST: usize = 1000;

/// What waits for each worker, by its number. All workers of a campaign have the same one.
#[derive(Default)]
pub struct Exchange(Mutex<Vec<Inbox>>);

#[derive(Default)]
struct Inbox {
    waiting: VecDeque<Vec<Call>>,
    dropped: u64,
    /// The worker is gone.
    closed: bool,
}

impl Exchange {
    fn inboxes(&self) -> MutexGuard<'_, Vec<Inbox>> {
        self.0.lock().unwrap_or_else(PoisonError::into_inner)
    }

    #[cfg(test)]
    pub fn waiting(&self) -> Vec<usize> {
        self.inboxes().iter().map(|inbox| inbox.waiting.len()).collect()
    }
}

/// One worker's part in the exchange.
pub struct Mail {
    exchange: Arc<Exchange>,
    worker: usize,
    /// The last run was one that this worker received.
    replayed: bool,
    pub sent: u64,
    pub received: u64,
}

impl Mail {
    /// Every worker has an inbox from the first one on, also before it starts.
    pub fn new(exchange: Arc<Exchange>, worker: usize, workers: usize) -> Self {
        let mut inboxes = exchange.inboxes();
        let count = inboxes.len().max(workers);
        inboxes.resize_with(count, Inbox::default);
        inboxes[worker].closed = false;
        drop(inboxes);
        Self { exchange, worker, replayed: false, sent: 0, received: 0 }
    }

    /// Gives a sequence to all others.
    pub fn send(&mut self, sequence: &[Call]) {
        for (worker, inbox) in self.exchange.inboxes().iter_mut().enumerate() {
            if worker == self.worker || inbox.closed {
                continue;
            }
            if inbox.waiting.len() == MOST {
                inbox.waiting.pop_front();
                inbox.dropped += 1;
            }
            inbox.waiting.push_back(sequence.to_vec());
        }
        self.sent += 1;
    }

    /// What to replay in the run that begins now. Never in two runs one after the other, so that a
    /// worker spends at least half of its runs on calls of its own.
    pub fn receive(&mut self) -> Option<Vec<Call>> {
        let sequence = if self.replayed { None } else { self.exchange.inboxes()[self.worker].waiting.pop_front() };
        self.replayed = sequence.is_some();
        self.received += self.replayed as u64;
        sequence
    }

    pub fn dropped(&self) -> u64 {
        self.exchange.inboxes()[self.worker].dropped
    }
}

/// Nobody writes to a worker that is gone.
impl Drop for Mail {
    fn drop(&mut self) {
        let inbox = &mut self.exchange.inboxes()[self.worker];
        inbox.closed = true;
        inbox.waiting = VecDeque::new();
    }
}
