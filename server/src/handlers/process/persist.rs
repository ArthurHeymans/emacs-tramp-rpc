// SPDX-License-Identifier: GPL-3.0-or-later

//! Pipe-process persistence across client connections (daemon mode).
//!
//! In daemon mode every managed pipe process gets an [`OutputLog`].  Its
//! persistent push drains the pipes into the log whether or not a client is
//! attached; the single sender task ([`run_sender`]) delivers logs to the
//! client generation that owns them.  Pushes never write to a client, so a
//! client that stopped reading cannot stall the children.
//!
//! Each chunk carries a sequence number.  A written chunk is kept until the
//! client acknowledges it with `process.ack`, because a successful write only
//! means the bytes entered a transport that may be dying.  On reattach the
//! client reports the last sequence it received and delivery resumes after
//! it, so output is never lost.  Once [`PENDING_CAP_BYTES`] are unacknowledged
//! the push stops reading and the child sees ordinary pipe backpressure.
//!
//! The log outlives the process: it keeps the exit status until the client
//! acknowledges it, or until a reattach that no longer lists the PID.

use std::collections::{HashMap, HashSet, VecDeque};
use std::process::ExitStatus;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex as StdMutex, OnceLock};

use rmpv::{Value, ext::from_value};
use serde::Deserialize;
use tokio::sync::Notify;

use super::super::HandlerResult;
use super::pipe::discard_pipe_process;
use super::push::{
    current_generation, current_writer, exit_params, target_changed, write_notification,
};
use super::registry;
use crate::WriterHandle;
use crate::msgpack_map;
use crate::protocol::RpcError;

/// Set in daemon mode: pipe processes outlive their client connection.
pub(crate) static PERSIST_PROCESSES: AtomicBool = AtomicBool::new(false);

/// Output a process may have pending, unsent or unacknowledged, before its
/// push stops reading.
const PENDING_CAP_BYTES: usize = 16 * 1024 * 1024;

/// Set by the first `process.reattach` this daemon serves.
static REATTACHED: AtomicBool = AtomicBool::new(false);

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
    /// Bytes written but not yet acknowledged.
    retained_bytes: usize,
    /// `Some` once the child exited and both pipes reached EOF.
    finished: Option<Option<ExitStatus>>,
    exit_sent: bool,
    /// Client generation the log is delivered to.
    attached_generation: u64,
    /// Incremented on every `attach` (including same-generation reattaches) so
    /// an in-flight `mark_sent` from before the reattach cannot corrupt byte
    /// accounting or skip reset chunks.
    attach_epoch: u64,
    /// Highest sequence the client acknowledged before its delivery was
    /// marked sent: the client can read a chunk before the sender records
    /// the write.  Applied once `mark_sent` catches up.
    early_ack: u64,
    /// Set by `attach` until the reattach response is written, so replayed
    /// output cannot overtake the response.
    staged: bool,
}

pub(super) struct OutputLog {
    state: StdMutex<LogState>,
    /// Signalled when pending output drops below the cap.
    pub(super) space: Notify,
}

enum Delivery {
    Output(u64, Vec<u8>, Vec<u8>),
    /// The exit status, and the sequence of the last output before it.
    Exit(Option<ExitStatus>, u64),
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
                finished: None,
                exit_sent: false,
                attached_generation: generation,
                attach_epoch: 0,
                early_ack: 0,
                staged: false,
            }),
            space: Notify::new(),
        }
    }

    fn state(&self) -> std::sync::MutexGuard<'_, LogState> {
        self.state
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
    }

    pub(super) fn has_space(&self) -> bool {
        let state = self.state();
        state.unsent_bytes + state.retained_bytes < PENDING_CAP_BYTES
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
            drop(state);
            notify_idle_state_changed();
        }
    }

    fn is_finished(&self) -> bool {
        self.state().finished.is_some()
    }

    fn attached_generation(&self) -> u64 {
        self.state().attached_generation
    }

    /// Next item for GENERATION, or `None` when nothing is pending for it.
    /// Returns the `attach_epoch` captured alongside the item so `mark_sent`
    /// ignores deliveries whose state was reset by a concurrent `attach`.
    fn next_delivery(&self, generation: u64) -> Option<(u64, Delivery)> {
        let state = self.state();
        if state.attached_generation != generation || state.staged {
            return None;
        }
        let epoch = state.attach_epoch;
        let sent = state.sent_seq;
        let start = state.chunks.partition_point(|chunk| chunk.seq <= sent);
        if let Some(chunk) = state.chunks.get(start) {
            return Some((
                epoch,
                Delivery::Output(chunk.seq, chunk.stdout.clone(), chunk.stderr.clone()),
            ));
        }
        match state.finished {
            Some(status) if !state.exit_sent => {
                Some((epoch, Delivery::Exit(status, state.next_seq - 1)))
            }
            _ => None,
        }
    }

    fn mark_sent(&self, generation: u64, epoch: u64, delivery: &Delivery) {
        let mut state = self.state();
        // A reattach (even on the same generation) may have reset the log while
        // the write was pending.
        if state.attached_generation != generation || state.attach_epoch != epoch {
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
                let through = state.early_ack.min(state.sent_seq);
                if release_through(&mut state, through) {
                    drop(state);
                    self.space.notify_one();
                }
            }
            Delivery::Exit(..) => state.exit_sent = true,
        }
    }

    /// Release output up to SEQ the client confirmed it received.  Returns
    /// true when EXIT confirms the exit status too, so the log is done.
    fn ack(&self, seq: u64, exit: bool) -> bool {
        let mut state = self.state();
        if seq > state.sent_seq {
            state.early_ack = state.early_ack.max(seq);
        }
        let through = seq.min(state.sent_seq);
        release_through(&mut state, through);
        // Only require `finished.is_some()` when `exit` is acknowledged: if a
        // reattach reset `exit_sent` just before an already-in-flight exit ack
        // arrived, the client has already observed the exit.
        let done = exit && (state.exit_sent || state.finished.is_some());
        drop(state);
        self.space.notify_one();
        done
    }

    /// Deliver the log to GENERATION, resuming after SINCE.
    fn attach(&self, generation: u64, since: u64) {
        let mut state = self.state();
        let since = since.min(state.sent_seq);
        release_through(&mut state, since);
        // Every remaining chunk is pending again.
        state.unsent_bytes += state.retained_bytes;
        state.retained_bytes = 0;
        state.sent_seq = since;
        state.exit_sent = false;
        state.attached_generation = generation;
        state.attach_epoch = state.attach_epoch.wrapping_add(1);
        state.early_ack = 0;
        state.staged = true;
        drop(state);
        self.space.notify_one();
    }

    /// Start delivering a log staged by `attach` to GENERATION.
    fn activate(&self, generation: u64) {
        let mut state = self.state();
        if state.attached_generation == generation {
            state.staged = false;
        }
    }
}

/// Drop chunks up to SEQ, which the client has.  Returns true if any were.
fn release_through(state: &mut LogState, seq: u64) -> bool {
    let mut released = false;
    while state.chunks.front().is_some_and(|chunk| chunk.seq <= seq) {
        let front = state.chunks.pop_front().expect("front chunk");
        state.retained_bytes -= front.len();
        released = true;
    }
    released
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
    if logs().remove(&pid).is_some() {
        notify_idle_state_changed();
    }
}

/// True while any output log exists, including exit records of finished
/// processes not yet delivered.
pub fn has_state() -> bool {
    !logs().is_empty()
}

static IDLE_STATE_CHANGED: Notify = Notify::const_new();

/// Wake the daemon loop to recompute its idle deadline when a process exits or
/// its log is removed while disconnected.
pub(super) fn notify_idle_state_changed() {
    IDLE_STATE_CHANGED.notify_one();
}

/// Wait until a persistent process finishes or its state is removed.
pub async fn idle_state_changed() {
    IDLE_STATE_CHANGED.notified().await;
}

static SENDER_WAKE: Notify = Notify::const_new();

/// Ask the sender task to deliver pending output and exits.
pub fn wake_sender() {
    SENDER_WAKE.notify_one();
}

/// Deliver the logs a `process.reattach` attached to GENERATION, once its
/// response is written.
pub fn activate_reattached(generation: u64) {
    for log in logs().values() {
        log.activate(generation);
    }
    wake_sender();
}

/// Deliver output logs to the attached client, for the daemon's lifetime.
///
/// This is the only task that writes logs to a client.  A client that stops
/// reading blocks it, not the output pushes; a new client abandons the
/// blocked write, which belonged to a connection that is being torn down.
pub async fn run_sender() {
    loop {
        SENDER_WAKE.notified().await;
        let Some((writer, generation)) = current_writer() else {
            continue;
        };
        tokio::select! {
            () = deliver(&writer, generation) => {}
            () = target_changed(generation) => {}
        }
    }
}

/// Write what is pending for GENERATION, one item per log per pass so a
/// chatty process cannot starve the others.  Stops at the first failed write.
async fn deliver(writer: &WriterHandle, generation: u64) {
    loop {
        let attached: Vec<(u32, Arc<OutputLog>)> = logs()
            .iter()
            .filter(|(_, log)| log.attached_generation() == generation)
            .map(|(pid, log)| (*pid, Arc::clone(log)))
            .collect();
        let mut progressed = false;
        for (pid, log) in attached {
            let Some((epoch, delivery)) = log.next_delivery(generation) else {
                continue;
            };
            let written = match &delivery {
                Delivery::Output(seq, stdout, stderr) => {
                    let params = msgpack_map! {
                        "pid" => pid,
                        "seq" => *seq,
                        "stdout" => if stdout.is_empty() { Value::Nil } else { Value::Binary(stdout.clone()) },
                        "stderr" => if stderr.is_empty() { Value::Nil } else { Value::Binary(stderr.clone()) }
                    };
                    write_notification(writer, "process.output", params).await
                }
                Delivery::Exit(status, last_seq) => {
                    // The client holds back an exit that overtook output it
                    // has not received; the reattach replays both.
                    let mut params = exit_params(pid, *status);
                    if let Value::Map(pairs) = &mut params {
                        pairs.push((Value::String("seq".into()), Value::from(*last_seq)));
                    }
                    write_notification(writer, "process.exit", params).await
                }
            };
            if written.is_err() {
                return;
            }
            log.mark_sent(generation, epoch, &delivery);
            progressed = true;
        }
        if !progressed {
            return;
        }
    }
}

/// Release output and exits the client confirmed it received.
///
/// Params: `{processes: [{pid, seq, exit}]}`: the last output sequence
/// received per PID, and `exit` once its exit status arrived.
pub async fn ack(params: Value) -> HandlerResult {
    #[derive(Deserialize)]
    struct Entry {
        pid: u32,
        #[serde(default)]
        seq: u64,
        #[serde(default)]
        exit: bool,
    }
    #[derive(Deserialize)]
    struct Params {
        #[serde(default)]
        processes: Vec<Entry>,
    }

    if !enabled() {
        return Err(RpcError::invalid_params(
            "process.ack requires a persistent server",
        ));
    }
    let params: Params = from_value(params).map_err(|e| RpcError::invalid_params(e.to_string()))?;
    for entry in params.processes {
        if let Some(log) = log_for(entry.pid)
            && log.ack(entry.seq, entry.exit)
        {
            forget(entry.pid);
        }
    }
    Ok(Value::Boolean(true))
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
/// `discarded: [{pid, reason}]` names processes whose client handle was
/// deleted while the client was disconnected; the reason is logged when such
/// a process is terminated.
///
/// With `supersedes: PREFIX` every other live daemon whose session starts
/// with PREFIX is terminated (see [`crate::daemon::terminate_superseded`]).
///
/// Returns `{missing: [pid], fresh: bool, superseded: [session]}`.
/// `missing` lists PIDs the server does not know.  `fresh` is true on the
/// first reattach this daemon serves: it started after the client's
/// processes, so it never knew them, rather than having forgotten an exit.
/// Pending output is delivered after the response is written: call
/// [`activate_reattached`] with the returned generation then.
pub async fn reattach(params: Value) -> Result<(Value, u64), RpcError> {
    #[derive(Deserialize)]
    struct Entry {
        pid: u32,
        #[serde(default)]
        since: u64,
    }
    #[derive(Deserialize)]
    struct Discarded {
        pid: u32,
        reason: String,
    }
    #[derive(Deserialize)]
    struct Params {
        #[serde(default)]
        processes: Vec<Entry>,
        #[serde(default)]
        discarded: Vec<Discarded>,
        #[serde(default)]
        supersedes: Option<String>,
    }

    if !enabled() {
        return Err(RpcError::invalid_params(
            "process.reattach requires a persistent server",
        ));
    }
    let params: Params = from_value(params).map_err(|e| RpcError::invalid_params(e.to_string()))?;
    let mut reasons: HashMap<u32, String> = params
        .discarded
        .into_iter()
        .map(|entry| (entry.pid, entry.reason))
        .collect();
    let superseded = match &params.supersedes {
        Some(prefix) => crate::daemon::terminate_superseded(prefix)?,
        None => Vec::new(),
    };
    let fresh = !REATTACHED.swap(true, Ordering::AcqRel);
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

    let mut orphans = Vec::new();
    let mut reattached_pids = Vec::new();
    for (pid, log) in &snapshot {
        if let Some(since) = wanted.get(pid) {
            log.attach(generation, *since);
            reattached_pids.push(*pid);
        } else if log.attached_generation() != generation {
            if log.is_finished() {
                forget(*pid);
            } else {
                orphans.push(*pid);
            }
        }
    }
    // Ensure every listed live process has an output push (covers an abort
    // between `process.start`'s response write and `start_output_push`).
    if !reattached_pids.is_empty() {
        let mut processes = registry().lock();
        for pid in reattached_pids {
            if let Some(managed) = processes.get_mut(&pid)
                && managed.is_pipe()
                && matches!(managed.delivery, super::Delivery::Idle)
            {
                managed.delivery = super::Delivery::Pushing(managed.backend.push_output(pid));
            }
        }
    }
    let missing: Vec<Value> = wanted
        .keys()
        .filter(|pid| !known.contains(pid))
        .map(|pid| Value::from(*pid))
        .collect();

    crate::daemon::daemon_log!(
        "process.reattach: listed={} missing={} fresh={fresh} orphans={orphans:?} superseded={superseded:?}",
        wanted.len(),
        missing.len()
    );
    for pid in orphans {
        forget(pid);
        tokio::spawn(discard_pipe_process(pid, reasons.remove(&pid)));
    }

    Ok((
        msgpack_map! {
            "missing" => Value::Array(missing),
            "fresh" => Value::Boolean(fresh),
            "superseded" => Value::Array(superseded.into_iter().map(Value::from).collect())
        },
        generation,
    ))
}

/// True while any managed pipe process is running.
pub async fn has_live_processes() -> bool {
    registry().lock().values().any(|managed| managed.is_pipe())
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
        let (e1, first) = log.next_delivery(1).expect("first chunk");
        assert!(matches!(first, Delivery::Output(1, ..)));
        log.mark_sent(1, e1, &first);
        let (e2, second) = log.next_delivery(1).expect("second chunk");
        assert!(matches!(second, Delivery::Output(2, ..)));
        log.mark_sent(1, e2, &second);
        assert!(log.next_delivery(1).is_none());
        log.finish(None);
        let (e3, exit) = log.next_delivery(1).expect("exit");
        // The exit names the last output before it.
        assert!(matches!(exit, Delivery::Exit(None, 2)));
        log.mark_sent(1, e3, &exit);
        assert!(log.next_delivery(1).is_none());
    }

    #[test]
    fn attach_replays_after_since_and_redelivers_exit() {
        let log = OutputLog::new(1);
        for byte in *b"123" {
            log.push(vec![byte], Vec::new());
        }
        log.finish(None);
        while let Some((epoch, delivery)) = log.next_delivery(1) {
            log.mark_sent(1, epoch, &delivery);
        }
        log.attach(2, 1);
        log.activate(2);
        assert_eq!(chunk_seqs(&log), vec![2, 3]);
        assert_eq!(log.state().unsent_bytes, 2);
        let mut seqs = Vec::new();
        let mut exit = false;
        while let Some((epoch, delivery)) = log.next_delivery(2) {
            match &delivery {
                Delivery::Output(seq, ..) => seqs.push(*seq),
                Delivery::Exit(..) => exit = true,
            }
            log.mark_sent(2, epoch, &delivery);
        }
        assert_eq!(seqs, vec![2, 3]);
        assert!(exit);
    }

    #[test]
    fn since_beyond_sent_is_clamped() {
        let log = OutputLog::new(1);
        log.push(b"x".to_vec(), Vec::new());
        log.attach(2, 99);
        log.activate(2);
        let (_, delivery) = log.next_delivery(2).expect("unsent chunk survives");
        assert!(matches!(delivery, Delivery::Output(1, ..)));
    }

    #[test]
    fn sent_output_is_kept_until_acked() {
        let log = OutputLog::new(1);
        for byte in *b"123" {
            log.push(vec![byte], Vec::new());
        }
        while let Some((epoch, delivery)) = log.next_delivery(1) {
            log.mark_sent(1, epoch, &delivery);
        }
        assert_eq!(chunk_seqs(&log), vec![1, 2, 3], "written is not received");
        assert!(!log.ack(2, false));
        assert_eq!(chunk_seqs(&log), vec![3]);
        log.attach(2, 2);
        log.activate(2);
        assert!(matches!(
            log.next_delivery(2),
            Some((_, Delivery::Output(3, ..)))
        ));
    }

    #[test]
    fn ack_before_mark_sent_releases_the_chunk_once_sent() {
        let log = OutputLog::new(1);
        log.push(b"a".to_vec(), Vec::new());
        let (epoch, delivery) = log.next_delivery(1).expect("delivery");
        // The client read the chunk before the sender recorded the write.
        log.ack(1, false);
        assert_eq!(chunk_seqs(&log), vec![1]);
        log.mark_sent(1, epoch, &delivery);
        assert!(chunk_seqs(&log).is_empty());
        assert_eq!(log.state().retained_bytes, 0);
        // Output not yet written stays until it is sent and acknowledged.
        log.push(b"b".to_vec(), Vec::new());
        log.ack(5, false);
        let (epoch, delivery) = log.next_delivery(1).expect("delivery");
        log.mark_sent(1, epoch, &delivery);
        assert!(chunk_seqs(&log).is_empty());
        log.push(b"c".to_vec(), Vec::new());
        assert_eq!(chunk_seqs(&log), vec![3]);
    }

    #[test]
    fn reattached_log_waits_for_activation() {
        let log = OutputLog::new(1);
        log.push(b"a".to_vec(), Vec::new());
        log.attach(2, 0);
        assert!(log.next_delivery(2).is_none());
        log.activate(1);
        assert!(log.next_delivery(2).is_none());
        log.activate(2);
        assert!(log.next_delivery(2).is_some());
    }

    #[test]
    fn ack_never_releases_unsent_output() {
        let log = OutputLog::new(1);
        log.push(b"x".to_vec(), Vec::new());
        assert!(!log.ack(5, true));
        assert_eq!(chunk_seqs(&log), vec![1]);
    }

    #[test]
    fn acked_exit_releases_the_log() {
        let log = OutputLog::new(1);
        log.push(b"x".to_vec(), Vec::new());
        log.finish(None);
        while let Some((epoch, delivery)) = log.next_delivery(1) {
            log.mark_sent(1, epoch, &delivery);
        }
        assert!(!log.ack(1, false));
        assert!(log.ack(1, true));
    }

    #[test]
    fn pending_output_is_capped_until_acked() {
        let log = OutputLog::new(1);
        log.push(vec![0u8; PENDING_CAP_BYTES], Vec::new());
        assert!(!log.has_space());
        let (epoch, delivery) = log.next_delivery(1).expect("chunk");
        log.mark_sent(1, epoch, &delivery);
        assert!(!log.has_space(), "written but unacknowledged");
        log.ack(1, false);
        assert!(log.has_space());
    }

    #[test]
    fn stale_generation_cannot_mark_sent() {
        let log = OutputLog::new(1);
        log.push(b"x".to_vec(), Vec::new());
        let (epoch, delivery) = log.next_delivery(1).expect("chunk");
        log.attach(2, 0);
        log.activate(2);
        log.mark_sent(1, epoch, &delivery);
        assert_eq!(log.state().sent_seq, 0);
        assert!(log.next_delivery(2).is_some());
    }

    #[test]
    fn same_generation_reattach_during_inflight_write_preserves_accounting() {
        let log = OutputLog::new(1);
        log.push(b"aa".to_vec(), Vec::new());
        log.push(b"bbb".to_vec(), Vec::new());
        let (e1, d1) = log.next_delivery(1).expect("first");
        log.mark_sent(1, e1, &d1);
        // Second chunk is in flight when a same-generation reattach resets since=0.
        let (e2, d2) = log.next_delivery(1).expect("second");
        log.attach(1, 0);
        log.activate(1);
        // In-flight mark_sent from before attach must be ignored.
        log.mark_sent(1, e2, &d2);
        assert_eq!(log.state().sent_seq, 0);
        assert_eq!(log.state().retained_bytes, 0);
        assert_eq!(log.state().unsent_bytes, 5);
        // Replaying and acking both chunks must not underflow.
        while let Some((epoch, delivery)) = log.next_delivery(1) {
            log.mark_sent(1, epoch, &delivery);
        }
        assert!(!log.ack(2, false));
        assert_eq!(log.state().retained_bytes, 0);
        assert_eq!(log.state().unsent_bytes, 0);
    }

    #[test]
    fn exit_ack_after_reattach_reset_still_releases_finished_log() {
        let log = OutputLog::new(1);
        log.finish(None);
        let (e1, exit) = log.next_delivery(1).expect("exit");
        log.mark_sent(1, e1, &exit);
        log.attach(1, 0);
        log.activate(1);
        assert!(log.ack(0, true));
    }
}
