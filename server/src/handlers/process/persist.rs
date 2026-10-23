// SPDX-License-Identifier: GPL-3.0-or-later

//! Pipe-process persistence across client connections (daemon mode).
//!
//! In daemon mode every managed pipe process gets an [`OutputLog`].  Its
//! persistent push drains the pipes into the log whether or not a client is
//! attached, and delivers the log to the client generation that owns it.
//! Each chunk carries a sequence number; the client reports the last one it
//! received when it reattaches, and delivery resumes after it.
//!
//! Delivered chunks are retained (up to [`SENT_RETAIN_BYTES`]) because a
//! successful write only means the bytes reached the dying transport, not the
//! client.  Undelivered chunks are never dropped: once [`UNSENT_CAP_BYTES`] are
//! pending the push stops reading and the child sees pipe backpressure.
//!
//! The log outlives the process: after exit it keeps the exit status until a
//! client has received it (plus [`EXITED_RETAIN`]), or until a reattach that
//! no longer lists the PID.

use std::collections::{HashMap, HashSet, VecDeque};
use std::process::ExitStatus;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex as StdMutex, OnceLock};
use std::time::{Duration, Instant};

use rmpv::{Value, ext::from_value};
use serde::Deserialize;
use tokio::sync::{Mutex, Notify};

use super::super::HandlerResult;
use super::pipe::{discard_pipe_process, get_process_map};
use super::push::{current_generation, current_writer, exit_params, write_notification};
use crate::msgpack_map;
use crate::protocol::RpcError;

/// Set in daemon mode: pipe processes outlive their client connection.
pub(crate) static PERSIST_PROCESSES: AtomicBool = AtomicBool::new(false);

const UNSENT_CAP_BYTES: usize = 8 * 1024 * 1024;
const SENT_RETAIN_BYTES: usize = 2 * 1024 * 1024;
/// How long an exit status that was written to a client is kept for a
/// reattach that might not have seen it.
pub(crate) const EXITED_RETAIN: Duration = Duration::from_secs(10 * 60);

pub(crate) fn enabled() -> bool {
    PERSIST_PROCESSES.load(Ordering::Acquire)
}

struct Chunk {
    seq: u64,
    stdout: Vec<u8>,
    stderr: Vec<u8>,
}

impl Chunk {
    fn len(&self) -> usize {
        self.stdout.len() + self.stderr.len()
    }
}

struct LogState {
    chunks: VecDeque<Chunk>,
    next_seq: u64,
    /// Highest sequence written to the attached client.
    sent_seq: u64,
    unsent_bytes: usize,
    retained_bytes: usize,
    /// Highest sequence evicted from the retained window.
    evicted_seq: u64,
    /// `Some` once the child exited and both pipes reached EOF.
    finished: Option<Option<ExitStatus>>,
    exit_sent_at: Option<Instant>,
    /// Client generation the log is delivered to.
    attached_generation: u64,
}

pub(super) struct OutputLog {
    state: StdMutex<LogState>,
    /// Serializes delivery so chunks reach the client in sequence order.
    send_lock: Mutex<()>,
    /// Signalled when undelivered output drops below the cap.
    pub(super) space: Notify,
}

enum Delivery {
    Output(u64, Vec<u8>, Vec<u8>),
    Exit(Option<ExitStatus>),
}

impl OutputLog {
    fn new(generation: u64) -> Self {
        Self {
            state: StdMutex::new(LogState {
                chunks: VecDeque::new(),
                next_seq: 1,
                sent_seq: 0,
                unsent_bytes: 0,
                retained_bytes: 0,
                evicted_seq: 0,
                finished: None,
                exit_sent_at: None,
                attached_generation: generation,
            }),
            send_lock: Mutex::new(()),
            space: Notify::new(),
        }
    }

    fn state(&self) -> std::sync::MutexGuard<'_, LogState> {
        self.state
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
    }

    pub(super) fn has_space(&self) -> bool {
        self.state().unsent_bytes < UNSENT_CAP_BYTES
    }

    pub(super) fn push(&self, stdout: Vec<u8>, stderr: Vec<u8>) {
        let mut state = self.state();
        let seq = state.next_seq;
        state.next_seq += 1;
        state.unsent_bytes += stdout.len() + stderr.len();
        state.chunks.push_back(Chunk {
            seq,
            stdout,
            stderr,
        });
    }

    pub(super) fn finish(&self, status: Option<ExitStatus>) {
        let mut state = self.state();
        if state.finished.is_none() {
            state.finished = Some(status);
        }
    }

    fn is_finished(&self) -> bool {
        self.state().finished.is_some()
    }

    fn attached_generation(&self) -> u64 {
        self.state().attached_generation
    }

    /// Next item for GENERATION, or `None` when nothing is pending for it.
    fn next_delivery(&self, generation: u64) -> Option<Delivery> {
        let state = self.state();
        if state.attached_generation != generation {
            return None;
        }
        let sent = state.sent_seq;
        let start = state.chunks.partition_point(|chunk| chunk.seq <= sent);
        if let Some(chunk) = state.chunks.get(start) {
            return Some(Delivery::Output(
                chunk.seq,
                chunk.stdout.clone(),
                chunk.stderr.clone(),
            ));
        }
        match state.finished {
            Some(status) if state.exit_sent_at.is_none() => Some(Delivery::Exit(status)),
            _ => None,
        }
    }

    fn mark_sent(&self, generation: u64, delivery: &Delivery) {
        let mut state = self.state();
        // A reattach may have re-targeted the log while the write was pending.
        if state.attached_generation != generation {
            return;
        }
        match delivery {
            Delivery::Output(seq, stdout, stderr) => {
                if *seq <= state.sent_seq {
                    return;
                }
                let len = stdout.len() + stderr.len();
                state.sent_seq = *seq;
                state.unsent_bytes -= len;
                state.retained_bytes += len;
                while state.retained_bytes > SENT_RETAIN_BYTES {
                    let Some(front) = state.chunks.front() else {
                        break;
                    };
                    if front.seq > state.sent_seq {
                        break;
                    }
                    let front = state.chunks.pop_front().expect("front chunk");
                    state.retained_bytes -= front.len();
                    state.evicted_seq = front.seq;
                }
            }
            Delivery::Exit(_) => state.exit_sent_at = Some(Instant::now()),
        }
        drop(state);
        self.space.notify_one();
    }

    /// Deliver the log to GENERATION, resuming after SINCE.
    /// Returns true when output after SINCE was already evicted.
    fn attach(&self, generation: u64, since: u64) -> bool {
        let mut state = self.state();
        let since = since.min(state.sent_seq);
        while state.chunks.front().is_some_and(|chunk| chunk.seq <= since) {
            let front = state.chunks.pop_front().expect("front chunk");
            state.retained_bytes -= front.len();
        }
        let lost = state.evicted_seq > since;
        // Every remaining chunk is now pending again.
        state.unsent_bytes += state.retained_bytes;
        state.retained_bytes = 0;
        state.sent_seq = since;
        state.exit_sent_at = None;
        state.attached_generation = generation;
        lost
    }

    fn exit_delivered_before(&self, deadline: Instant) -> bool {
        self.state().exit_sent_at.is_some_and(|at| at < deadline)
    }
}

static LOGS: OnceLock<StdMutex<HashMap<u32, Arc<OutputLog>>>> = OnceLock::new();

fn logs() -> std::sync::MutexGuard<'static, HashMap<u32, Arc<OutputLog>>> {
    LOGS.get_or_init(|| StdMutex::new(HashMap::new()))
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner())
}

/// Give the new pipe process PID an output log owned by the current client.
pub(super) fn register(pid: u32) {
    if enabled() {
        logs().insert(pid, Arc::new(OutputLog::new(current_generation())));
    }
}

pub(super) fn log_for(pid: u32) -> Option<Arc<OutputLog>> {
    logs().get(&pid).cloned()
}

pub(super) fn forget(pid: u32) {
    logs().remove(&pid);
}

/// True while any output log exists, including exit records of finished
/// processes not yet delivered.
pub fn has_state() -> bool {
    !logs().is_empty()
}

/// Write pending output and exit of PID's LOG to the attached client.
/// Stops at the first failed write; the remainder stays pending.
pub(super) async fn flush(pid: u32, log: &OutputLog) {
    let _guard = log.send_lock.lock().await;
    loop {
        let Some((writer, generation)) = current_writer() else {
            return;
        };
        let Some(delivery) = log.next_delivery(generation) else {
            return;
        };
        let written = match &delivery {
            Delivery::Output(seq, stdout, stderr) => {
                let params = msgpack_map! {
                    "pid" => pid,
                    "seq" => *seq,
                    "stdout" => if stdout.is_empty() { Value::Nil } else { Value::Binary(stdout.clone()) },
                    "stderr" => if stderr.is_empty() { Value::Nil } else { Value::Binary(stderr.clone()) }
                };
                write_notification(&writer, "process.output", params).await
            }
            Delivery::Exit(status) => {
                write_notification(&writer, "process.exit", exit_params(pid, *status)).await
            }
        };
        if written.is_err() {
            return;
        }
        log.mark_sent(generation, &delivery);
    }
}

/// Deliver every log owned by the current client.
pub async fn flush_attached() {
    let generation = current_generation();
    let attached: Vec<(u32, Arc<OutputLog>)> = logs()
        .iter()
        .filter(|(_, log)| log.attached_generation() == generation)
        .map(|(pid, log)| (*pid, Arc::clone(log)))
        .collect();
    for (pid, log) in attached {
        flush(pid, &log).await;
    }
}

/// Drop exit records that were delivered more than [`EXITED_RETAIN`] ago.
pub fn sweep_delivered_exits() {
    let Some(deadline) = Instant::now().checked_sub(EXITED_RETAIN) else {
        return;
    };
    logs().retain(|_, log| !log.exit_delivered_before(deadline));
}

/// Reattach the calling client to processes started by earlier connections.
///
/// Params: `{processes: [{pid, since}]}` lists every process the client still
/// tracks, with the last output sequence it received.  Listed processes are
/// delivered to this client from `since` on, including an exit that happened
/// while detached.  Processes from earlier connections that are not listed
/// have no client handle any more: running ones are terminated and exit
/// records are dropped.
///
/// Returns `{missing: [pid], lost: [pid]}`: listed PIDs the server no longer
/// knows, and PIDs whose output after `since` was partly evicted.  Pending
/// output is delivered after the response is written.
pub async fn reattach(params: Value) -> HandlerResult {
    #[derive(Deserialize)]
    struct Entry {
        pid: u32,
        #[serde(default)]
        since: u64,
    }
    #[derive(Deserialize)]
    struct Params {
        #[serde(default)]
        processes: Vec<Entry>,
    }

    if !enabled() {
        return Err(RpcError::invalid_params(
            "process.reattach requires a persistent server",
        ));
    }
    let params: Params = from_value(params).map_err(|e| RpcError::invalid_params(e.to_string()))?;
    let wanted: HashMap<u32, u64> = params
        .processes
        .iter()
        .map(|entry| (entry.pid, entry.since))
        .collect();
    let generation = current_generation();

    let snapshot: Vec<(u32, Arc<OutputLog>)> = logs()
        .iter()
        .map(|(pid, log)| (*pid, Arc::clone(log)))
        .collect();
    let known: HashSet<u32> = snapshot.iter().map(|(pid, _)| *pid).collect();

    let mut lost = Vec::new();
    let mut orphans = Vec::new();
    for (pid, log) in &snapshot {
        if let Some(since) = wanted.get(pid) {
            if log.attach(generation, *since) {
                lost.push(Value::from(*pid));
            }
        } else if log.attached_generation() != generation {
            if log.is_finished() {
                forget(*pid);
            } else {
                orphans.push(*pid);
            }
        }
    }
    let missing: Vec<Value> = wanted
        .keys()
        .filter(|pid| !known.contains(pid))
        .map(|pid| Value::from(*pid))
        .collect();

    crate::daemon::daemon_log!(
        "process.reattach: listed={} missing={} lost={} orphans={orphans:?}",
        wanted.len(),
        missing.len(),
        lost.len()
    );
    for pid in orphans {
        forget(pid);
        tokio::spawn(discard_pipe_process(pid));
    }

    Ok(msgpack_map! {
        "missing" => Value::Array(missing),
        "lost" => Value::Array(lost)
    })
}

/// True while any managed pipe process is running.
pub async fn has_live_processes() -> bool {
    !get_process_map().lock().await.is_empty()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn chunk_seqs(log: &OutputLog) -> Vec<u64> {
        log.state().chunks.iter().map(|chunk| chunk.seq).collect()
    }

    #[test]
    fn delivery_follows_sequence_and_stops_for_other_generations() {
        let log = OutputLog::new(1);
        log.push(b"a".to_vec(), Vec::new());
        log.push(Vec::new(), b"b".to_vec());
        assert!(log.next_delivery(2).is_none());
        let first = log.next_delivery(1).expect("first chunk");
        assert!(matches!(first, Delivery::Output(1, ..)));
        log.mark_sent(1, &first);
        let second = log.next_delivery(1).expect("second chunk");
        assert!(matches!(second, Delivery::Output(2, ..)));
        log.mark_sent(1, &second);
        assert!(log.next_delivery(1).is_none());
        log.finish(None);
        let exit = log.next_delivery(1).expect("exit");
        assert!(matches!(exit, Delivery::Exit(None)));
        log.mark_sent(1, &exit);
        assert!(log.next_delivery(1).is_none());
    }

    #[test]
    fn attach_replays_after_since_and_redelivers_exit() {
        let log = OutputLog::new(1);
        for byte in *b"123" {
            log.push(vec![byte], Vec::new());
        }
        log.finish(None);
        while let Some(delivery) = log.next_delivery(1) {
            log.mark_sent(1, &delivery);
        }
        assert!(!log.attach(2, 1));
        assert_eq!(chunk_seqs(&log), vec![2, 3]);
        assert_eq!(log.state().unsent_bytes, 2);
        let mut seqs = Vec::new();
        let mut exit = false;
        while let Some(delivery) = log.next_delivery(2) {
            match &delivery {
                Delivery::Output(seq, ..) => seqs.push(*seq),
                Delivery::Exit(_) => exit = true,
            }
            log.mark_sent(2, &delivery);
        }
        assert_eq!(seqs, vec![2, 3]);
        assert!(exit);
    }

    #[test]
    fn since_beyond_sent_is_clamped() {
        let log = OutputLog::new(1);
        log.push(b"x".to_vec(), Vec::new());
        assert!(!log.attach(2, 99));
        let delivery = log.next_delivery(2).expect("unsent chunk survives");
        assert!(matches!(delivery, Delivery::Output(1, ..)));
    }

    #[test]
    fn retained_window_is_bounded_and_eviction_reports_loss() {
        let log = OutputLog::new(1);
        let big = vec![0u8; SENT_RETAIN_BYTES / 2 + 1];
        for _ in 0..3 {
            log.push(big.clone(), Vec::new());
        }
        while let Some(delivery) = log.next_delivery(1) {
            log.mark_sent(1, &delivery);
        }
        assert!(log.state().retained_bytes <= SENT_RETAIN_BYTES);
        assert_eq!(log.state().evicted_seq, 2);
        assert!(!log.attach(2, 2), "nothing after seq 2 was evicted");
        assert!(log.attach(3, 1), "seq 2 was evicted after since=1");
    }

    #[test]
    fn unsent_output_is_capped_not_dropped() {
        let log = OutputLog::new(1);
        log.push(vec![0u8; UNSENT_CAP_BYTES], Vec::new());
        assert!(!log.has_space());
        assert_eq!(log.state().chunks.len(), 1);
        let delivery = log.next_delivery(1).expect("chunk");
        log.mark_sent(1, &delivery);
        assert!(log.has_space());
    }

    #[test]
    fn stale_generation_cannot_mark_sent() {
        let log = OutputLog::new(1);
        log.push(b"x".to_vec(), Vec::new());
        let delivery = log.next_delivery(1).expect("chunk");
        log.attach(2, 0);
        log.mark_sent(1, &delivery);
        assert_eq!(log.state().sent_seq, 0);
        assert!(log.next_delivery(2).is_some());
    }
}
