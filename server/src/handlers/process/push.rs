// SPDX-License-Identifier: GPL-3.0-or-later

//! Server-pushed managed-process output notifications.

use crate::WriterHandle;
use crate::msgpack_map;
use crate::protocol::{Notification, RpcError, exit_fields};
use rmpv::Value;
use std::process::ExitStatus;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex as StdMutex};
use tokio::sync::Notify;
use tokio::task::JoinHandle;

use super::persist::{self, OutputLog};
use super::pipe::{get_process_map, read_output, terminate_pipe_process};
use super::pty::{get_pty_process_map, read_pty_now, terminate_pty_process, wait_for_pty_readable};

const PUSH_READ_MAX_BYTES: usize = 65_536;
const PUSH_READ_TIMEOUT_MS: u64 = 200;
const PUSH_IDLE_WAIT: std::time::Duration = std::time::Duration::from_millis(20);
/// Upper bound on a persistent push waiting for its output log to drain.
/// Space is normally signalled; this only bounds a missed wake-up.
const LOG_SPACE_WAIT: std::time::Duration = std::time::Duration::from_secs(1);
const _: () = assert!(PUSH_READ_MAX_BYTES <= 64 * 1024);
const _: () = assert!(PUSH_READ_MAX_BYTES < crate::MAX_FRAME_SIZE);

/// The client connection notifications go to, and its generation.
///
/// The stdio server has exactly one connection.  The daemon replaces it on
/// every client takeover; the generation lets persistent output logs tell the
/// current client from the one that started their process.
struct NotificationTarget {
    writer: Option<WriterHandle>,
    generation: u64,
}

/// Notified whenever notifications start going to a different writer.
static TARGET_CHANGED: Notify = Notify::const_new();

static NOTIFICATION_TARGET: StdMutex<NotificationTarget> = StdMutex::new(NotificationTarget {
    writer: None,
    generation: 0,
});

fn target() -> std::sync::MutexGuard<'static, NotificationTarget> {
    NOTIFICATION_TARGET
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner())
}

pub(super) struct OutputPush {
    stop: Arc<AtomicBool>,
    wake: Arc<Notify>,
    pub(super) task: JoinHandle<()>,
}

pub(super) async fn stop_output_push(push: OutputPush) {
    push.stop.store(true, Ordering::Release);
    push.wake.notify_one();
    let _ = push.task.await;
}

/// Route notifications to WRITER as a new connection generation.
/// Returns the generation.
pub fn attach_notification_writer(writer: WriterHandle) -> u64 {
    let generation = {
        let mut target = target();
        target.generation += 1;
        target.writer = Some(writer);
        target.generation
    };
    TARGET_CHANGED.notify_waiters();
    generation
}

/// Stop routing notifications until the next connection attaches.
pub fn detach_notification_writer() {
    target().writer = None;
    TARGET_CHANGED.notify_waiters();
}

/// Return once notifications no longer go to GENERATION's writer.
pub(super) async fn target_changed(generation: u64) {
    loop {
        let changed = TARGET_CHANGED.notified();
        tokio::pin!(changed);
        changed.as_mut().enable();
        if current_writer().is_none_or(|(_, current)| current != generation) {
            return;
        }
        changed.await;
    }
}

pub fn init_notification_writer(writer: WriterHandle) {
    attach_notification_writer(writer);
}

pub(super) fn current_writer() -> Option<(WriterHandle, u64)> {
    let target = target();
    target
        .writer
        .as_ref()
        .map(|writer| (Arc::clone(writer), target.generation))
}

pub(super) fn current_generation() -> u64 {
    target().generation
}

pub(super) async fn write_notification(
    writer: &WriterHandle,
    method: &str,
    params: Value,
) -> Result<(), RpcError> {
    let notification = Notification::new(method, params);
    let bytes = rmp_serde::to_vec_named(&notification)
        .map_err(|e| RpcError::internal_error(format!("Failed to encode notification: {e}")))?;
    writer
        .write_frame(&bytes)
        .await
        .map_err(|e| RpcError::internal_error(format!("Failed to write notification: {e}")))
}

pub(super) async fn send_process_notification(method: &str, params: Value) -> Result<(), RpcError> {
    let (writer, _) = current_writer()
        .ok_or_else(|| RpcError::internal_error("Process notification writer not attached"))?;
    write_notification(&writer, method, params).await
}

/// STATUS as `code=N`, `signal=N`, or `status=unknown` for the daemon log.
pub(super) fn describe_exit(status: Option<ExitStatus>) -> String {
    use std::os::unix::process::ExitStatusExt;
    match status {
        Some(status) => match (status.code(), status.signal()) {
            (Some(code), _) => format!("code={code}"),
            (None, Some(signal)) => format!(
                "signal={signal}{}",
                if status.core_dumped() {
                    " core_dumped"
                } else {
                    ""
                }
            ),
            (None, None) => format!("status={status}"),
        },
        None => "status=unknown".to_string(),
    }
}

pub(super) fn exit_params(pid: u32, status: Option<ExitStatus>) -> Value {
    let mut pairs = vec![(Value::String("pid".into()), Value::from(pid))];
    pairs.extend(exit_fields(status));
    Value::Map(pairs)
}

/// Send the terminal `process.exit` notification for PID.
/// STATUS is `None` when the remote status is unknown.
pub(super) async fn send_exit_notification(pid: u32, status: Option<ExitStatus>) {
    crate::daemon::daemon_log!("process.exit: pid={pid} {}", describe_exit(status));
    let _ = send_process_notification("process.exit", exit_params(pid, status)).await;
}

pub(super) fn output_params(pid: u32, stdout: Vec<u8>, stderr: Vec<u8>) -> Value {
    let bytes_or_nil = |data: Vec<u8>| {
        if data.is_empty() {
            Value::Nil
        } else {
            Value::Binary(data)
        }
    };
    msgpack_map! {
        "pid" => pid,
        "stdout" => bytes_or_nil(stdout),
        "stderr" => bytes_or_nil(stderr)
    }
}

/// EOF need not mean child exit: it can close its output and keep running.
/// Back off between empty reads without delaying an explicit push stop.
async fn wait_for_idle_push(stop: &AtomicBool, wake: &Notify) -> bool {
    if stop.load(Ordering::Acquire) {
        return false;
    }
    tokio::select! {
        _ = wake.notified() => false,
        _ = tokio::time::sleep(PUSH_IDLE_WAIT) => !stop.load(Ordering::Acquire),
    }
}

/// Terminate PID after its output could not be read.  The client treats the
/// resulting exit as final, so the child must not outlive it.
async fn abandon_unreadable_pipe(pid: u32) -> Option<ExitStatus> {
    crate::daemon::daemon_log!("process output error: pid={pid}, terminating");
    let shared = get_process_map()
        .lock()
        .await
        .get(&pid)
        .map(|managed| Arc::clone(&managed.shared_exit_status));
    let _ = terminate_pipe_process(pid, libc::SIGKILL, false).await;
    get_process_map().lock().await.remove(&pid);
    shared.and_then(|status| *status.lock().expect("shared exit status"))
}

fn spawn_pipe_push(pid: u32, stop: Arc<AtomicBool>, wake: Arc<Notify>) -> JoinHandle<()> {
    if let Some(log) = persist::log_for(pid) {
        return tokio::spawn(persistent_pipe_push(pid, log, stop, wake));
    }
    // A pipe read is deliberately allowed to finish after stop is requested:
    // cancelling it after it consumed bytes could lose output.
    tokio::spawn(async move {
        while !stop.load(Ordering::Acquire) {
            let Ok(result) = read_output(pid, PUSH_READ_MAX_BYTES, PUSH_READ_TIMEOUT_MS).await
            else {
                let status = abandon_unreadable_pipe(pid).await;
                send_exit_notification(pid, status).await;
                break;
            };

            let idle = result.stdout.is_empty() && result.stderr.is_empty();
            if !idle {
                let _ = send_process_notification(
                    "process.output",
                    output_params(pid, result.stdout, result.stderr),
                )
                .await;
                tokio::task::yield_now().await;
            }

            if result.exited {
                send_exit_notification(pid, result.exit).await;
                break;
            }
            if idle && !wait_for_idle_push(&stop, &wake).await {
                break;
            }
        }
    })
}

/// Drain PID into its output log and deliver the log to the attached client.
///
/// Unlike the per-connection push this keeps reading while no client is
/// attached, so the child is not blocked on a full pipe during a short
/// disconnect.  Once the log holds its cap of undelivered output, reading
/// pauses and the child sees ordinary pipe backpressure instead of losing data.
async fn persistent_pipe_push(
    pid: u32,
    log: Arc<OutputLog>,
    stop: Arc<AtomicBool>,
    wake: Arc<Notify>,
) {
    while !stop.load(Ordering::Acquire) {
        if !log.has_space() {
            tokio::select! {
                _ = log.space.notified() => {}
                _ = wake.notified() => {}
                _ = tokio::time::sleep(LOG_SPACE_WAIT) => {}
            }
            continue;
        }
        let result = match read_output(pid, PUSH_READ_MAX_BYTES, PUSH_READ_TIMEOUT_MS).await {
            Ok(result) => result,
            Err(_) => {
                let status = abandon_unreadable_pipe(pid).await;
                log.finish(status);
                persist::wake_sender();
                break;
            }
        };
        let idle = result.stdout.is_empty() && result.stderr.is_empty();
        if !idle {
            log.push(result.stdout, result.stderr);
        }
        if result.exited {
            crate::daemon::daemon_log!("process.exit: pid={pid} {}", describe_exit(result.exit));
            log.finish(result.exit);
        }
        if !idle || result.exited {
            persist::wake_sender();
        }
        if result.exited {
            break;
        }
        if idle && !wait_for_idle_push(&stop, &wake).await {
            break;
        }
        if !idle {
            tokio::task::yield_now().await;
        }
    }
}

fn spawn_pty_push(pid: u32, stop: Arc<AtomicBool>, wake: Arc<Notify>) -> JoinHandle<()> {
    tokio::spawn(async move {
        while !stop.load(Ordering::Acquire) {
            let Ok(result) = read_pty_now(pid, PUSH_READ_MAX_BYTES).await else {
                // The client treats the exit as final, so the child must not
                // outlive it.
                let shared = get_pty_process_map()
                    .lock()
                    .await
                    .get(&pid)
                    .map(|managed| Arc::clone(&managed.shared_exit_status));
                let _ = terminate_pty_process(pid, libc::SIGKILL, true, true).await;
                get_pty_process_map().lock().await.remove(&pid);
                let status = shared.and_then(|status| *status.lock().expect("shared exit status"));
                send_exit_notification(pid, status).await;
                break;
            };
            if result.pending {
                tokio::select! {
                    _ = wake.notified() => break,
                    _ = wait_for_pty_readable(pid) => {}
                }
                continue;
            }
            let idle = result.output.is_empty();
            if !idle {
                let _ = send_process_notification(
                    "process.output",
                    msgpack_map! {
                        "pid" => pid,
                        "stdout" => Value::Binary(result.output)
                    },
                )
                .await;
                tokio::task::yield_now().await;
            }
            if result.exited {
                send_exit_notification(pid, result.exit).await;
                break;
            }
            if idle && !wait_for_idle_push(&stop, &wake).await {
                break;
            }
        }
    })
}

pub(super) fn new_pipe_push(pid: u32) -> OutputPush {
    let stop = Arc::new(AtomicBool::new(false));
    let wake = Arc::new(Notify::new());
    let task = spawn_pipe_push(pid, Arc::clone(&stop), Arc::clone(&wake));
    OutputPush { stop, wake, task }
}

pub(super) fn new_pty_push(pid: u32) -> OutputPush {
    let stop = Arc::new(AtomicBool::new(false));
    let wake = Arc::new(Notify::new());
    let task = spawn_pty_push(pid, Arc::clone(&stop), Arc::clone(&wake));
    OutputPush { stop, wake, task }
}

/// Start pushing output and exit notifications for the newly started PID.
///
/// Runs once the start response has been written, so a notification for a
/// PID never precedes the response that announces it.  PIDs come from one
/// counter shared by pipe and PTY processes.
pub async fn start_output_push(pid: u32) {
    if let Some(managed) = get_process_map().lock().await.get_mut(&pid) {
        if !managed.terminating && managed.output_push.is_none() {
            managed.output_push = Some(new_pipe_push(pid));
        }
        return;
    }
    if let Some(managed) = get_pty_process_map().lock().await.get_mut(&pid)
        && !managed.terminating
        && managed.output_push.is_none()
    {
        managed.output_push = Some(new_pty_push(pid));
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::os::unix::process::ExitStatusExt;

    #[test]
    fn describe_exit_names_code_or_signal() {
        assert_eq!(describe_exit(Some(ExitStatus::from_raw(3 << 8))), "code=3");
        assert_eq!(describe_exit(Some(ExitStatus::from_raw(9))), "signal=9");
        assert_eq!(
            describe_exit(Some(ExitStatus::from_raw(11 | 0x80))),
            "signal=11 core_dumped"
        );
        assert_eq!(describe_exit(None), "status=unknown");
    }

    #[tokio::test]
    async fn idle_push_backs_off_and_stop_wakes_it() {
        let stop = AtomicBool::new(false);
        let wake = Notify::new();
        let before = tokio::time::Instant::now();
        assert!(wait_for_idle_push(&stop, &wake).await);
        assert!(before.elapsed() >= PUSH_IDLE_WAIT);

        let wait = wait_for_idle_push(&stop, &wake);
        tokio::pin!(wait);
        assert!(futures::poll!(&mut wait).is_pending());
        stop.store(true, Ordering::Release);
        wake.notify_one();
        assert_eq!(futures::poll!(&mut wait), std::task::Poll::Ready(false));
        assert!(!wait_for_idle_push(&stop, &wake).await);
    }
}
