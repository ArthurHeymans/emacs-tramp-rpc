// SPDX-License-Identifier: GPL-3.0-or-later

//! Persistent daemon and its SSH-side proxy.
//!
//! # Daemon mode (`--daemon SESSION_ID [--idle-timeout SECS] [--ready-fd FD]`)
//!
//! Serves the RPC protocol on the Unix socket
//! `$HOME/.cache/emacs/tramp-rpc/daemons/<SESSION_ID>.sock`.  Managed pipe
//! processes outlive client connections (see `handlers::process::persist`);
//! PTYs still end with the connection that started them.
//!
//! One client is served at a time and the newest connection wins: accepting a
//! client closes the previous one.  A transport that died without closing
//! (laptop sleep, network change) leaves a silent proxy behind on this host,
//! and the reconnecting client must not wait for it.
//!
//! Without a client the daemon exits after the idle timeout, or after ten
//! minutes once no pipe process or undelivered exit remains.  `daemon.shutdown`
//! and SIGTERM terminate all managed processes and exit.
//!
//! A `flock` on `<SESSION_ID>.lock` makes the daemon single-instance; the
//! lock holder owns the socket and PID file.
//!
//! # Connect mode (`--connect SESSION_ID [--idle-timeout SECS]`)
//!
//! Started by Emacs over SSH.  Connects to the daemon, starting it when no
//! daemon answers, then copies stdin/stdout to the socket until either side
//! closes.

use crate::WriterHandle;
use crate::output::FrameWriter;
use std::os::fd::{AsRawFd, FromRawFd, OwnedFd};
use std::os::unix::fs::{DirBuilderExt, PermissionsExt};
use std::path::{Path, PathBuf};
use std::process::ExitCode;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::time::Duration;
use tokio::io::{AsyncRead, AsyncReadExt, AsyncWrite, AsyncWriteExt, BufWriter};
use tokio::net::{UnixListener, UnixStream};
use tokio::sync::Notify;
use tokio::task::JoinHandle;
use tokio::time::Instant;

use crate::handlers::HandlerResult;
use crate::handlers::process::{
    PERSIST_PROCESSES, attach_notification_writer, cleanup_managed_processes,
    detach_notification_writer, has_live_processes, has_state, run_sender,
};
use crate::protocol::RpcError;

/// Default idle timeout while pipe processes are alive.
const DEFAULT_IDLE_TIMEOUT: Duration = Duration::from_secs(7 * 24 * 3600);
/// Idle timeout when only exit records of finished processes remain.
const IDLE_WITH_EXIT_RECORDS: Duration = Duration::from_secs(24 * 3600);
/// Idle timeout once nothing is left to preserve.
const IDLE_WITHOUT_PROCESSES: Duration = Duration::from_secs(10 * 60);
/// Bound on a replaced connection's teardown before it is aborted.
const SESSION_END_WAIT: Duration = Duration::from_secs(10);
const DAEMON_READY_WAIT: Duration = Duration::from_secs(10);
/// How long connect mode retries when another starter won the lock race.
const CONNECT_RETRY_WAIT: Duration = Duration::from_secs(5);
const LOG_MAX_BYTES: u64 = 1024 * 1024;
/// `sun_path` holds 104 bytes on macOS/BSD and 108 on Linux, including NUL.
const MAX_SOCKET_PATH: usize = 103;

const READY: u8 = b'R';
const BUSY: u8 = b'B';

// --- Logging ----------------------------------------------------------------

/// Set only in daemon mode, whose stderr is its log file.  Keeps
/// `daemon_log!` silent in connect and stdio mode, where stderr is the SSH
/// transport.
static LOG_ENABLED: AtomicBool = AtomicBool::new(false);

fn is_leap_year(y: u32) -> bool {
    (y.is_multiple_of(4) && !y.is_multiple_of(100)) || y.is_multiple_of(400)
}

/// The current UTC time as `YYYY-MM-DDTHH:MM:SSZ`.
fn utc_timestamp() -> String {
    use std::time::{SystemTime, UNIX_EPOCH};
    let secs = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map(|d| d.as_secs())
        .unwrap_or(0);
    let ss = (secs % 60) as u32;
    let mm = ((secs / 60) % 60) as u32;
    let hh = ((secs / 3600) % 24) as u32;
    let mut days = secs / 86400;
    let mut year = 1970u32;
    loop {
        let len = if is_leap_year(year) { 366 } else { 365 };
        if days < len {
            break;
        }
        days -= len;
        year += 1;
    }
    let feb = if is_leap_year(year) { 29 } else { 28 };
    let mut month = 1u32;
    for len in [31, feb, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31] {
        if days < len {
            break;
        }
        days -= len;
        month += 1;
    }
    let day = days as u32 + 1;
    format!("{year:04}-{month:02}-{day:02}T{hh:02}:{mm:02}:{ss:02}Z")
}

pub(crate) fn daemon_log_str(msg: &str) {
    if LOG_ENABLED.load(Ordering::Relaxed) {
        eprintln!("[{}] {}", utc_timestamp(), msg);
    }
}

macro_rules! daemon_log {
    ($($arg:tt)*) => {
        $crate::daemon::daemon_log_str(&format!($($arg)*))
    };
}
pub(crate) use daemon_log;

// --- Shutdown request -------------------------------------------------------

static SHUTDOWN_REQUESTED: AtomicBool = AtomicBool::new(false);
static SHUTDOWN: Notify = Notify::const_new();

/// Make the daemon loop terminate managed processes and exit.
///
/// The flag survives a wake-up lost to a concurrent loop event, such as the
/// requesting client disconnecting right after the response.
pub fn request_shutdown() {
    SHUTDOWN_REQUESTED.store(true, Ordering::Release);
    SHUTDOWN.notify_one();
}

/// `daemon.shutdown`: the client is going away for good.  The daemon exits
/// once this response has been written.
pub async fn shutdown_handler() -> HandlerResult {
    if !PERSIST_PROCESSES.load(Ordering::Acquire) {
        return Err(RpcError::invalid_params(
            "daemon.shutdown requires a persistent server",
        ));
    }
    Ok(rmpv::Value::Boolean(true))
}

// --- Superseded daemons -----------------------------------------------------

/// This daemon's session ID, set once in daemon mode.
static SESSION_ID: std::sync::OnceLock<String> = std::sync::OnceLock::new();

/// Terminate every other live daemon whose session ID starts with PREFIX.
///
/// The client calls this when it settles on this daemon: a daemon of the
/// same client session and connection that it no longer talks to, typically
/// one served by an older server build, has processes no client can reach.
/// PREFIX must be a prefix of this daemon's own session ID.  Returns the
/// session IDs that were signalled.
pub fn terminate_superseded(prefix: &str) -> Result<Vec<String>, RpcError> {
    let Some(own) = SESSION_ID.get() else {
        return Err(RpcError::invalid_params(
            "superseding daemons requires a persistent server",
        ));
    };
    if prefix.is_empty() || !own.starts_with(prefix) {
        return Err(RpcError::invalid_params(format!(
            "{prefix:?} is not a prefix of this daemon's session"
        )));
    }
    Ok(terminate_siblings(&daemon_dir(), prefix, own))
}

/// Send SIGTERM to the daemons in DIR whose session starts with PREFIX,
/// except OWN.  SIGTERM makes a daemon terminate its processes and exit.
///
/// A daemon counts as live only while it holds its session lock; its PID file
/// is written after the lock is taken.  Where `/proc` exists the PID must
/// also still run `--daemon SESSION`, so a recycled PID is left alone.
fn terminate_siblings(dir: &Path, prefix: &str, own: &str) -> Vec<String> {
    let Ok(entries) = std::fs::read_dir(dir) else {
        return Vec::new();
    };
    let mut terminated = Vec::new();
    for entry in entries.flatten() {
        let name = entry.file_name();
        let Some(session) = name
            .to_str()
            .and_then(|name| name.strip_suffix(".pid"))
            .filter(|session| session.starts_with(prefix) && *session != own)
        else {
            continue;
        };
        let Ok(lock) = std::fs::File::open(dir.join(format!("{session}.lock"))) else {
            continue;
        };
        // SAFETY: flock on a descriptor owned by LOCK.
        if unsafe { libc::flock(lock.as_raw_fd(), libc::LOCK_SH | libc::LOCK_NB) } == 0 {
            continue;
        }
        let Some(pid) = std::fs::read_to_string(entry.path())
            .ok()
            .and_then(|pid| pid.trim().parse::<i32>().ok())
            .filter(|pid| *pid > 1)
        else {
            continue;
        };
        if Path::new("/proc/self").exists() && !runs_daemon(pid, session) {
            continue;
        }
        daemon_log!("terminating superseded daemon session={session} pid={pid}");
        if nix::sys::signal::kill(
            nix::unistd::Pid::from_raw(pid),
            nix::sys::signal::Signal::SIGTERM,
        )
        .is_ok()
        {
            terminated.push(session.to_string());
        }
    }
    terminated.sort();
    terminated
}

fn runs_daemon(pid: i32, session: &str) -> bool {
    std::fs::read(format!("/proc/{pid}/cmdline")).is_ok_and(|cmdline| {
        let args: Vec<&[u8]> = cmdline.split(|byte| *byte == 0).collect();
        args.windows(2)
            .any(|pair| pair[0] == b"--daemon" && pair[1] == session.as_bytes())
    })
}

// --- Arguments and paths ----------------------------------------------------

struct Options {
    session_id: String,
    idle_timeout: Duration,
    ready_fd: Option<i32>,
}

fn parse_options(args: &[String]) -> Option<Options> {
    let session_id = args.first()?.clone();
    let valid = !session_id.is_empty()
        && session_id.len() <= 64
        && session_id
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b == b'-' || b == b'_');
    if !valid {
        return None;
    }
    let mut options = Options {
        session_id,
        idle_timeout: DEFAULT_IDLE_TIMEOUT,
        ready_fd: None,
    };
    let mut rest = args[1..].iter();
    while let Some(flag) = rest.next() {
        let value = rest.next()?;
        match flag.as_str() {
            "--idle-timeout" => {
                options.idle_timeout = Duration::from_secs(value.parse().ok()?);
            }
            "--ready-fd" => options.ready_fd = Some(value.parse().ok()?),
            _ => return None,
        }
    }
    Some(options)
}

/// Dispatch daemon and connect modes.  Returns `None` for the stdio server.
pub async fn run_mode(args: &[String]) -> Option<ExitCode> {
    let (mode, rest) = args.split_first()?;
    let daemon = match mode.as_str() {
        "--daemon" => true,
        "--connect" => false,
        _ => return None,
    };
    Some(match parse_options(rest) {
        Some(options) if daemon => run_daemon(options).await,
        Some(options) => run_connect(options).await,
        None => ExitCode::FAILURE,
    })
}

fn daemon_dir() -> PathBuf {
    let home = std::env::var_os("HOME")
        .map(PathBuf::from)
        .unwrap_or_else(|| PathBuf::from("/tmp"));
    home.join(".cache/emacs/tramp-rpc/daemons")
}

fn session_file(session_id: &str, extension: &str) -> PathBuf {
    daemon_dir().join(format!("{session_id}.{extension}"))
}

fn socket_path(session_id: &str) -> Option<PathBuf> {
    let path = session_file(session_id, "sock");
    (path.as_os_str().len() <= MAX_SOCKET_PATH).then_some(path)
}

fn ensure_daemon_dir() -> std::io::Result<()> {
    let dir = daemon_dir();
    std::fs::DirBuilder::new()
        .recursive(true)
        .mode(0o700)
        .create(&dir)?;
    std::fs::set_permissions(&dir, std::fs::Permissions::from_mode(0o700))
}

// --- Daemon mode ------------------------------------------------------------

/// Take the single-instance lock, or `None` when another daemon holds it.
fn lock_session(session_id: &str) -> std::io::Result<Option<std::fs::File>> {
    let file = std::fs::OpenOptions::new()
        .create(true)
        .truncate(false)
        .write(true)
        .open(session_file(session_id, "lock"))?;
    // SAFETY: flock on a descriptor owned by FILE.
    if unsafe { libc::flock(file.as_raw_fd(), libc::LOCK_EX | libc::LOCK_NB) } == 0 {
        return Ok(Some(file));
    }
    let error = std::io::Error::last_os_error();
    if error.kind() == std::io::ErrorKind::WouldBlock {
        Ok(None)
    } else {
        Err(error)
    }
}

/// Tell the starting `--connect` process how startup went, then close the
/// descriptor so no managed child inherits it.
fn report_ready(ready: &mut Option<OwnedFd>, status: u8) {
    if let Some(fd) = ready.take() {
        let mut file = std::fs::File::from(fd);
        let _ = std::io::Write::write_all(&mut file, &[status]);
    }
}

struct Session {
    writer: WriterHandle,
    task: JoinHandle<()>,
    /// The `--connect` proxy on the other end of the socket.
    peer_pid: Option<i32>,
}

fn start_session(stream: UnixStream) -> Session {
    let peer_pid = stream.peer_cred().ok().and_then(|cred| cred.pid());
    let (read_half, write_half) = stream.into_split();
    let writer: WriterHandle = Arc::new(FrameWriter::new(BufWriter::new(
        Box::new(write_half) as Box<dyn AsyncWrite + Unpin + Send>
    )));
    let generation = attach_notification_writer(Arc::clone(&writer));
    // The watcher's debounce loop writes to one connection; give it the new
    // one.  The client re-registers its watches after reconnecting.
    match crate::watcher::WatchManager::new(Arc::clone(&writer)) {
        Ok(manager) => crate::watcher::init(manager),
        Err(_) => crate::watcher::set_unavailable(),
    }
    daemon_log!("client connected: generation={generation}");
    let task = tokio::spawn({
        let writer = Arc::clone(&writer);
        async move {
            let _ = crate::run_connection(
                read_half,
                writer,
                #[cfg(test)]
                None,
            )
            .await;
        }
    });
    Session {
        writer,
        task,
        peer_pid,
    }
}

/// Terminate PID, the proxy of a connection a new client replaced.
///
/// It is typically blocked writing to an SSH session that stopped delivering
/// anything, so it never sees the closed socket, and it keeps that sshd
/// session alive with it.  Only a process still running this session's
/// `--connect` is signalled, so a recycled PID is left alone.  Without
/// `/proc` the proxy is left to exit on its own.
fn terminate_replaced_proxy(pid: i32, session_id: &str) {
    let Ok(cmdline) = std::fs::read(format!("/proc/{pid}/cmdline")) else {
        return;
    };
    let args: Vec<&[u8]> = cmdline.split(|byte| *byte == 0).collect();
    if args
        .windows(2)
        .any(|pair| pair[0] == b"--connect" && pair[1] == session_id.as_bytes())
    {
        daemon_log!("terminating replaced proxy pid={pid}");
        let _ = nix::sys::signal::kill(
            nix::unistd::Pid::from_raw(pid),
            nix::sys::signal::Signal::SIGTERM,
        );
    }
}

/// Close SESSION and wait for its teardown, so that no part of it overlaps
/// the next connection.  When REPLACED_IN names the session, the connection
/// was replaced by a new client and its proxy is terminated as well.
async fn end_session(mut session: Session, replaced_in: Option<&str>) {
    detach_notification_writer();
    session.writer.close();
    if tokio::time::timeout(SESSION_END_WAIT, &mut session.task)
        .await
        .is_err()
    {
        daemon_log!("connection teardown timed out; aborting it");
        session.task.abort();
        let _ = session.task.await;
    }
    if let (Some(session_id), Some(pid)) = (replaced_in, session.peer_pid) {
        terminate_replaced_proxy(pid, session_id);
    }
}

async fn wait_session(session: &mut Option<Session>) {
    match session {
        Some(session) => {
            let _ = (&mut session.task).await;
        }
        None => std::future::pending().await,
    }
}

fn truncate_large_log(session_id: &str) {
    let path = session_file(session_id, "log");
    if std::fs::metadata(&path).is_ok_and(|meta| meta.len() > LOG_MAX_BYTES) {
        let _ = std::fs::OpenOptions::new()
            .write(true)
            .truncate(true)
            .open(&path);
    }
}

/// How long to wait for a client, given CONFIGURED for running processes.
/// Finished processes only wait to report their exit; nothing at all leaves
/// nothing to wait for.
async fn idle_timeout(configured: Duration) -> Duration {
    let timeout = if has_live_processes().await {
        configured
    } else if has_state() {
        IDLE_WITH_EXIT_RECORDS
    } else {
        IDLE_WITHOUT_PROCESSES
    };
    timeout.min(configured)
}

async fn run_daemon(options: Options) -> ExitCode {
    use tokio::signal::unix::{SignalKind, signal};

    LOG_ENABLED.store(true, Ordering::Relaxed);
    // SAFETY: the descriptor was passed by our parent for this purpose and is
    // used only here.
    let mut ready = options
        .ready_fd
        .map(|fd| unsafe { OwnedFd::from_raw_fd(fd) });
    if let Some(fd) = &ready {
        let _ = rustix::io::fcntl_setfd(fd, rustix::io::FdFlags::CLOEXEC);
    }
    let session_id = options.session_id.as_str();
    truncate_large_log(session_id);

    let Some(path) = socket_path(session_id) else {
        daemon_log!("socket path for {session_id} exceeds the platform limit");
        return ExitCode::FAILURE;
    };
    if let Err(error) = ensure_daemon_dir() {
        daemon_log!("cannot create {}: {error}", daemon_dir().display());
        return ExitCode::FAILURE;
    }
    let _lock = match lock_session(session_id) {
        Ok(Some(lock)) => lock,
        Ok(None) => {
            report_ready(&mut ready, BUSY);
            return ExitCode::SUCCESS;
        }
        Err(error) => {
            daemon_log!("cannot lock session: {error}");
            return ExitCode::FAILURE;
        }
    };
    // The lock proves any existing socket belongs to a dead daemon.
    let _ = std::fs::remove_file(&path);
    let listener = match UnixListener::bind(&path) {
        Ok(listener) => listener,
        Err(error) => {
            daemon_log!("cannot bind {}: {error}", path.display());
            return ExitCode::FAILURE;
        }
    };
    let _ = std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o600));
    let pid_path = session_file(session_id, "pid");
    let _ = std::fs::write(&pid_path, format!("{}\n", std::process::id()));

    let (Ok(mut sigterm), Ok(mut sigint), Ok(mut sighup)) = (
        signal(SignalKind::terminate()),
        signal(SignalKind::interrupt()),
        signal(SignalKind::hangup()),
    ) else {
        daemon_log!("cannot install signal handlers");
        return ExitCode::FAILURE;
    };

    let _ = SESSION_ID.set(session_id.to_string());
    PERSIST_PROCESSES.store(true, Ordering::Release);
    tokio::spawn(run_sender());
    daemon_log!(
        "daemon started: session={session_id} pid={} idle_timeout={}s",
        std::process::id(),
        options.idle_timeout.as_secs()
    );
    report_ready(&mut ready, READY);

    let mut session: Option<Session> = None;
    let mut idle_since = Instant::now();
    let reason = loop {
        if SHUTDOWN_REQUESTED.load(Ordering::Acquire) {
            break "shutdown requested";
        }
        let idle_deadline = idle_since + idle_timeout(options.idle_timeout).await;
        tokio::select! {
            accepted = listener.accept() => match accepted {
                Ok((stream, _)) => {
                    if let Some(previous) = session.take() {
                        daemon_log!("new client replaces the current connection");
                        end_session(previous, Some(session_id)).await;
                    }
                    session = Some(start_session(stream));
                }
                Err(error) => {
                    // Typically EMFILE; the listener itself stays usable.
                    daemon_log!("accept error: {error}");
                    tokio::time::sleep(Duration::from_millis(100)).await;
                }
            },
            () = wait_session(&mut session) => {
                session = None;
                detach_notification_writer();
                idle_since = Instant::now();
                daemon_log!("client disconnected");
            }
            () = tokio::time::sleep_until(idle_deadline), if session.is_none() => {
                // The deadline was computed before the sleep; re-evaluate
                // in case a process exited or started meanwhile.
                if idle_since.elapsed() >= idle_timeout(options.idle_timeout).await {
                    break "idle timeout";
                }
            }
            () = SHUTDOWN.notified() => break "shutdown requested",
            _ = sigterm.recv() => break "SIGTERM",
            _ = sigint.recv() => break "SIGINT",
            _ = sighup.recv() => daemon_log!("ignoring SIGHUP"),
        }
    };

    daemon_log!("daemon exiting: {reason}");
    PERSIST_PROCESSES.store(false, Ordering::Release);
    if let Some(previous) = session.take() {
        end_session(previous, None).await;
    }
    // Without persistence this terminates and reaps every managed child.
    if let Err(error) = cleanup_managed_processes().await {
        daemon_log!("{}", error.message);
    }
    // A daemon that lost its files to a manual cleanup must not remove a
    // successor's.
    let own_pid = format!("{}\n", std::process::id());
    if std::fs::read_to_string(&pid_path).is_ok_and(|pid| pid == own_pid) {
        let _ = std::fs::remove_file(&path);
        let _ = std::fs::remove_file(&pid_path);
    }
    daemon_log!("daemon exited");
    ExitCode::SUCCESS
}

// --- Connect mode -----------------------------------------------------------

/// Start a detached daemon and wait until it reports readiness or exits.
async fn start_daemon(options: &Options) -> std::io::Result<()> {
    use std::os::unix::process::CommandExt;
    use std::process::Stdio;

    ensure_daemon_dir()?;
    let log = std::fs::OpenOptions::new()
        .create(true)
        .append(true)
        .open(session_file(&options.session_id, "log"))
        .map(Stdio::from)
        .unwrap_or_else(|_| Stdio::null());
    let (read_end, write_end) = rustix::pipe::pipe()?;
    rustix::io::fcntl_setfd(&read_end, rustix::io::FdFlags::CLOEXEC)?;
    rustix::io::fcntl_setfd(&write_end, rustix::io::FdFlags::CLOEXEC)?;
    let child_fd = write_end.as_raw_fd();

    let mut command = std::process::Command::new(std::env::current_exe()?);
    command
        .arg("--daemon")
        .arg(&options.session_id)
        .arg("--idle-timeout")
        .arg(options.idle_timeout.as_secs().to_string())
        .arg("--ready-fd")
        .arg(child_fd.to_string())
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(log);
    // SAFETY: setsid and fcntl are async-signal-safe.  The daemon leaves the
    // SSH session so it survives it; the ready pipe stays open across exec.
    unsafe {
        command.pre_exec(move || {
            libc::setsid();
            if libc::fcntl(child_fd, libc::F_SETFD, 0) == -1 {
                return Err(std::io::Error::last_os_error());
            }
            Ok(())
        });
    }
    let mut child = command.spawn()?;
    drop(write_end);

    let mut receiver = tokio::net::unix::pipe::Receiver::from_owned_fd(read_end)?;
    let mut status = [0u8; 1];
    let _ = tokio::time::timeout(DAEMON_READY_WAIT, receiver.read(&mut status)).await;
    // A busy daemon exits at once; reap it rather than leave a zombie behind
    // for the lifetime of this proxy.
    if status[0] == BUSY {
        let _ = child.wait();
    }
    Ok(())
}

async fn connect_with_retry(path: &Path, wait: Duration) -> Option<UnixStream> {
    let deadline = Instant::now() + wait;
    loop {
        if let Ok(stream) = UnixStream::connect(path).await {
            return Some(stream);
        }
        if Instant::now() >= deadline {
            return None;
        }
        tokio::time::sleep(Duration::from_millis(50)).await;
    }
}

async fn copy_flushing<R, W>(mut reader: R, mut writer: W)
where
    R: AsyncRead + Unpin,
    W: AsyncWrite + Unpin,
{
    let mut buffer = vec![0u8; 64 * 1024];
    loop {
        let n = match reader.read(&mut buffer).await {
            Ok(0) | Err(_) => return,
            Ok(n) => n,
        };
        if writer.write_all(&buffer[..n]).await.is_err() || writer.flush().await.is_err() {
            return;
        }
    }
}

async fn run_connect(options: Options) -> ExitCode {
    let Some(path) = socket_path(&options.session_id) else {
        return ExitCode::FAILURE;
    };
    // Use the first connection that succeeds: a probe connection would be one
    // more client for the daemon to serve and replace.
    let stream = match UnixStream::connect(&path).await {
        Ok(stream) => stream,
        Err(_) => {
            if start_daemon(&options).await.is_err() {
                return ExitCode::FAILURE;
            }
            match connect_with_retry(&path, CONNECT_RETRY_WAIT).await {
                Some(stream) => stream,
                None => return ExitCode::FAILURE,
            }
        }
    };
    let (socket_read, socket_write) = stream.into_split();
    tokio::select! {
        () = copy_flushing(tokio::io::stdin(), socket_write) => {}
        () = copy_flushing(socket_read, tokio::io::stdout()) => {}
    }
    ExitCode::SUCCESS
}

#[cfg(test)]
mod tests {
    use super::*;

    fn args(list: &[&str]) -> Vec<String> {
        list.iter().map(|s| s.to_string()).collect()
    }

    #[test]
    fn options_reject_unsafe_session_ids() {
        assert!(parse_options(&args(&["../evil"])).is_none());
        assert!(parse_options(&args(&["a/b"])).is_none());
        assert!(parse_options(&args(&[""])).is_none());
        assert!(parse_options(&args(&[&"x".repeat(65)])).is_none());
        assert!(parse_options(&args(&["abc-123_x"])).is_some());
    }

    #[test]
    fn options_parse_idle_timeout_and_ready_fd() {
        let options =
            parse_options(&args(&["sid", "--idle-timeout", "60", "--ready-fd", "7"])).unwrap();
        assert_eq!(options.idle_timeout, Duration::from_secs(60));
        assert_eq!(options.ready_fd, Some(7));
        assert!(parse_options(&args(&["sid", "--idle-timeout"])).is_none());
        assert!(parse_options(&args(&["sid", "--bogus", "1"])).is_none());
    }

    fn hold_lock(dir: &Path, session: &str) -> std::fs::File {
        let file = std::fs::File::create(dir.join(format!("{session}.lock"))).unwrap();
        assert_eq!(
            unsafe { libc::flock(file.as_raw_fd(), libc::LOCK_EX | libc::LOCK_NB) },
            0
        );
        file
    }

    #[test]
    fn terminate_siblings_signals_only_live_daemons_of_the_prefix() {
        let dir = tempfile::tempdir().unwrap();
        // A stand-in daemon whose command line names its session.
        let spawn = |session: &str| {
            std::process::Command::new("sh")
                .args(["-c", "while :; do sleep 1; done", "--daemon", session])
                .spawn()
                .unwrap()
        };
        let mut sibling = spawn("pfx-old");
        let mut other = spawn("other-old");
        let mut unlocked = spawn("pfx-dead");
        for (session, child) in [
            ("pfx-old", &sibling),
            ("other-old", &other),
            ("pfx-dead", &unlocked),
            ("pfx-own", &sibling),
        ] {
            std::fs::write(
                dir.path().join(format!("{session}.pid")),
                format!("{}\n", child.id()),
            )
            .unwrap();
        }
        let _locks = [
            hold_lock(dir.path(), "pfx-old"),
            hold_lock(dir.path(), "other-old"),
            hold_lock(dir.path(), "pfx-own"),
        ];
        std::fs::File::create(dir.path().join("pfx-dead.lock")).unwrap();

        let terminated = terminate_siblings(dir.path(), "pfx-", "pfx-own");
        assert_eq!(terminated, vec!["pfx-old".to_string()]);
        let status = sibling.wait().unwrap();
        assert_eq!(
            std::os::unix::process::ExitStatusExt::signal(&status),
            Some(libc::SIGTERM)
        );
        assert!(other.try_wait().unwrap().is_none());
        assert!(unlocked.try_wait().unwrap().is_none());
        let _ = other.kill();
        let _ = unlocked.kill();
        let _ = other.wait();
        let _ = unlocked.wait();
    }

    #[test]
    fn terminate_superseded_requires_daemon_mode() {
        assert!(terminate_superseded("pfx-").is_err());
    }

    #[test]
    fn timestamp_is_iso8601_utc() {
        let stamp = utc_timestamp();
        assert_eq!(stamp.len(), 20);
        assert!(stamp.ends_with('Z'));
    }
}
