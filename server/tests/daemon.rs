// SPDX-License-Identifier: GPL-3.0-or-later

//! End-to-end tests of daemon persistence: real `--connect` proxies talking
//! to a real daemon, in an isolated HOME.

use rmpv::Value;
use std::io::{Read, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, ChildStdin, Command, Stdio};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::mpsc::{Receiver, RecvTimeoutError, channel};
use std::time::{Duration, Instant};

const BIN: &str = env!("CARGO_BIN_EXE_tramp-rpc-server");
const WAIT: Duration = Duration::from_secs(10);

struct Home {
    dir: tempfile::TempDir,
}

impl Home {
    fn new() -> Self {
        // Unix socket paths are short; keep HOME out of macOS's long TMPDIR.
        let dir = tempfile::Builder::new()
            .prefix("trd")
            .tempdir_in("/tmp")
            .expect("temp HOME");
        Self { dir }
    }

    fn path(&self) -> &Path {
        self.dir.path()
    }

    fn daemon_file(&self, sid: &str, ext: &str) -> PathBuf {
        self.path()
            .join(".cache/emacs/tramp-rpc/daemons")
            .join(format!("{sid}.{ext}"))
    }

    fn log(&self, sid: &str) -> String {
        std::fs::read_to_string(self.daemon_file(sid, "log")).unwrap_or_default()
    }

    /// OS PID of the process the daemon for SID registered as PID.
    fn os_pid(&self, sid: &str, pid: u64) -> i32 {
        let marker = format!("process.start: pid={pid} os_pid=");
        let log = self.log(sid);
        let rest = &log[log.find(&marker).expect("process.start log line") + marker.len()..];
        rest.split_whitespace()
            .next()
            .and_then(|os_pid| os_pid.parse().ok())
            .expect("os_pid")
    }

    fn daemon_pid(&self, sid: &str) -> Option<i32> {
        std::fs::read_to_string(self.daemon_file(sid, "pid"))
            .ok()?
            .trim()
            .parse()
            .ok()
    }
}

impl Drop for Home {
    fn drop(&mut self) {
        // Terminate every daemon this test started.
        let dir = self.path().join(".cache/emacs/tramp-rpc/daemons");
        if let Ok(entries) = std::fs::read_dir(dir) {
            for entry in entries.flatten() {
                if entry.path().extension().is_some_and(|ext| ext == "pid")
                    && let Ok(pid) = std::fs::read_to_string(entry.path())
                    && let Ok(pid) = pid.trim().parse::<i32>()
                {
                    unsafe { libc::kill(pid, libc::SIGTERM) };
                }
            }
        }
    }
}

struct Client {
    child: Child,
    stdin: Option<ChildStdin>,
    frames: Receiver<Option<Value>>,
    next_id: u64,
    notifications: Vec<Value>,
    /// While set the reader stops consuming the proxy's output, like an SSH
    /// session that no longer delivers anything.
    paused: Arc<AtomicBool>,
}

fn field<'a>(value: &'a Value, key: &str) -> Option<&'a Value> {
    value
        .as_map()?
        .iter()
        .find(|(k, _)| k.as_str() == Some(key))
        .map(|(_, v)| v)
}

impl Client {
    fn connect(home: &Home, sid: &str) -> Self {
        Self::connect_with_options(home, sid, &[], &[])
    }

    fn connect_with_options(
        home: &Home,
        sid: &str,
        extra_args: &[&str],
        extra_env: &[(&str, Option<&str>)],
    ) -> Self {
        let mut command = Command::new(BIN);
        command
            .args(["--connect", sid, "--idle-timeout", "120"])
            .args(extra_args)
            .env("HOME", home.path())
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null());
        for (k, v) in extra_env {
            match v {
                Some(val) => {
                    command.env(k, val);
                }
                None => {
                    command.env_remove(k);
                }
            }
        }
        let mut child = command.spawn().expect("spawn --connect");
        let stdin = child.stdin.take();
        let mut stdout = child.stdout.take().expect("stdout");
        let (sender, frames) = channel();
        let paused = Arc::new(AtomicBool::new(false));
        let reader_paused = Arc::clone(&paused);
        std::thread::spawn(move || {
            loop {
                while reader_paused.load(Ordering::Acquire) {
                    std::thread::sleep(Duration::from_millis(10));
                }
                let mut header = [0u8; 4];
                if stdout.read_exact(&mut header).is_err() {
                    let _ = sender.send(None);
                    return;
                }
                let mut payload = vec![0u8; u32::from_be_bytes(header) as usize];
                if stdout.read_exact(&mut payload).is_err() {
                    let _ = sender.send(None);
                    return;
                }
                let value = rmpv::decode::read_value(&mut payload.as_slice()).expect("msgpack");
                if sender.send(Some(value)).is_err() {
                    return;
                }
            }
        });
        Self {
            child,
            stdin,
            frames,
            next_id: 0,
            notifications: Vec::new(),
            paused,
        }
    }

    fn pause(&self) {
        self.paused.store(true, Ordering::Release);
    }

    fn send(&mut self, method: &str, params: Value) -> u64 {
        self.next_id += 1;
        let request = Value::Map(vec![
            ("version".into(), "2.0".into()),
            ("id".into(), Value::from(self.next_id)),
            ("method".into(), method.into()),
            ("params".into(), params),
        ]);
        let mut payload = Vec::new();
        rmpv::encode::write_value(&mut payload, &request).expect("encode");
        // A replaced proxy has exited; the failed write then shows up as a
        // missing response.
        let stdin = self.stdin.as_mut().expect("open stdin");
        let _ = stdin
            .write_all(&(payload.len() as u32).to_be_bytes())
            .and_then(|()| stdin.write_all(&payload))
            .and_then(|()| stdin.flush());
        self.next_id
    }

    /// The response to request ID; notifications seen meanwhile are kept.
    fn response(&mut self, id: u64, wait: Duration) -> Option<Value> {
        let deadline = Instant::now() + wait;
        loop {
            let left = deadline.checked_duration_since(Instant::now())?;
            match self.frames.recv_timeout(left) {
                Ok(Some(frame)) => {
                    if field(&frame, "id").and_then(Value::as_u64) == Some(id) {
                        return Some(frame);
                    }
                    self.notifications.push(frame);
                }
                Ok(None) | Err(RecvTimeoutError::Disconnected) | Err(RecvTimeoutError::Timeout) => {
                    return None;
                }
            }
        }
    }

    fn call(&mut self, method: &str, params: Value) -> Value {
        let id = self.send(method, params);
        let response = self
            .response(id, WAIT)
            .unwrap_or_else(|| panic!("no response to {method}"));
        assert!(
            field(&response, "error").is_none_or(Value::is_nil),
            "{method} failed: {response:?}"
        );
        field(&response, "result").cloned().unwrap_or(Value::Nil)
    }

    /// Collect notifications until PID's exit arrives.
    fn until_exit(&mut self, pid: u64) -> Option<Value> {
        let deadline = Instant::now() + WAIT;
        loop {
            if let Some(exit) = self.notifications.iter().find(|n| {
                field(n, "method").and_then(Value::as_str) == Some("process.exit")
                    && field(n, "params")
                        .and_then(|p| field(p, "pid"))
                        .and_then(Value::as_u64)
                        == Some(pid)
            }) {
                return Some(exit.clone());
            }
            let left = deadline.checked_duration_since(Instant::now())?;
            match self.frames.recv_timeout(left) {
                Ok(Some(frame)) => self.notifications.push(frame),
                _ => return None,
            }
        }
    }

    /// Wait for the first output notification of PID; returns its seq.
    fn first_output_seq(&mut self, pid: u64) -> u64 {
        let deadline = Instant::now() + WAIT;
        loop {
            if let Some((seq, _)) = outputs(&self.notifications, pid).first() {
                return *seq;
            }
            let left = deadline
                .checked_duration_since(Instant::now())
                .expect("output before timeout");
            match self.frames.recv_timeout(left) {
                Ok(Some(frame)) => self.notifications.push(frame),
                _ => panic!("connection closed before output"),
            }
        }
    }

    /// True once the daemon closed this proxy's connection.
    fn closed_within(&mut self, wait: Duration) -> bool {
        let deadline = Instant::now() + wait;
        loop {
            let Some(left) = deadline.checked_duration_since(Instant::now()) else {
                return false;
            };
            match self.frames.recv_timeout(left) {
                Ok(Some(frame)) => self.notifications.push(frame),
                Ok(None) | Err(RecvTimeoutError::Disconnected) => return true,
                Err(RecvTimeoutError::Timeout) => return false,
            }
        }
    }

    /// Simulate a transport that died: the proxy disappears abruptly.
    fn kill(mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

impl Drop for Client {
    fn drop(&mut self) {
        drop(self.stdin.take());
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// `(seq, stdout)` of every output notification for PID, in arrival order.
fn outputs(notifications: &[Value], pid: u64) -> Vec<(u64, Vec<u8>)> {
    notifications
        .iter()
        .filter(|n| field(n, "method").and_then(Value::as_str) == Some("process.output"))
        .filter_map(|n| field(n, "params"))
        .filter(|p| field(p, "pid").and_then(Value::as_u64) == Some(pid))
        .map(|p| {
            let seq = field(p, "seq").and_then(Value::as_u64).expect("seq");
            let stdout = match field(p, "stdout") {
                Some(Value::Binary(bytes)) => bytes.clone(),
                _ => Vec::new(),
            };
            (seq, stdout)
        })
        .collect()
}

fn map(pairs: &[(&str, Value)]) -> Value {
    Value::Map(
        pairs
            .iter()
            .map(|(k, v)| (Value::from(*k), v.clone()))
            .collect(),
    )
}

fn start(client: &mut Client, script: &str) -> u64 {
    let result = client.call(
        "process.start",
        map(&[
            ("cmd", "sh".into()),
            ("args", Value::Array(vec!["-c".into(), script.into()])),
            ("cwd", "/tmp".into()),
        ]),
    );
    field(&result, "pid").and_then(Value::as_u64).expect("pid")
}

fn reattach(client: &mut Client, entries: &[(u64, u64)]) -> Value {
    let processes = entries
        .iter()
        .map(|(pid, since)| map(&[("pid", (*pid).into()), ("since", (*since).into())]))
        .collect();
    client.call(
        "process.reattach",
        map(&[("processes", Value::Array(processes))]),
    )
}

fn ack(client: &mut Client, pid: u64, seq: u64, exit: bool) {
    client.call(
        "process.ack",
        map(&[(
            "processes",
            Value::Array(vec![map(&[
                ("pid", pid.into()),
                ("seq", seq.into()),
                ("exit", exit.into()),
            ])]),
        )]),
    );
}

fn wait_for(what: &str, mut condition: impl FnMut() -> bool) {
    let deadline = Instant::now() + WAIT;
    while !condition() {
        assert!(Instant::now() < deadline, "timed out waiting for {what}");
        std::thread::sleep(Duration::from_millis(50));
    }
}

fn pids(result: &Value, key: &str) -> Vec<u64> {
    field(result, key)
        .and_then(Value::as_array)
        .map(|list| list.iter().filter_map(Value::as_u64).collect())
        .unwrap_or_default()
}

#[test]
fn newest_client_replaces_a_silent_one() {
    let home = Home::new();
    let sid = "takeover";
    let mut first = Client::connect(&home, sid);
    first.call("system.info", Value::Nil);

    // FIRST stays connected but silent, like the proxy of a frozen SSH session.
    let mut second = Client::connect(&home, sid);
    let id = second.send("system.info", Value::Nil);
    assert!(
        second.response(id, Duration::from_secs(5)).is_some(),
        "a silent client must not block a new one"
    );
    assert!(
        first.closed_within(Duration::from_secs(5)),
        "the replaced connection is closed"
    );
    let log = home.log(sid);
    assert_eq!(
        log.matches("client connected").count(),
        2,
        "no probe connections: {log}"
    );
}

#[test]
fn reattach_resumes_after_since_including_exit_while_detached() {
    let home = Home::new();
    let sid = "replay";
    let mut first = Client::connect(&home, sid);
    first.call("system.info", Value::Nil);
    let pid = start(
        &mut first,
        "echo one; sleep 0.5; echo two; sleep 0.2; echo three; exit 7",
    );
    let since = first.first_output_seq(pid);
    first.kill();

    std::thread::sleep(Duration::from_millis(1500));
    let mut second = Client::connect(&home, sid);
    second.call("system.info", Value::Nil);
    let result = reattach(&mut second, &[(pid, since)]);
    assert!(pids(&result, "missing").is_empty());
    let exit = second.until_exit(pid).expect("exit is replayed");
    let code = field(&exit, "params")
        .and_then(|p| field(p, "exit_code"))
        .and_then(Value::as_i64);
    assert_eq!(code, Some(7));

    let replayed = outputs(&second.notifications, pid);
    assert!(replayed.iter().all(|(seq, _)| *seq > since));
    let text: Vec<u8> = replayed.into_iter().flat_map(|(_, out)| out).collect();
    assert_eq!(String::from_utf8_lossy(&text), "two\nthree\n");
}

#[test]
fn output_is_not_delivered_before_reattach() {
    let home = Home::new();
    let sid = "gated";
    let mut first = Client::connect(&home, sid);
    first.call("system.info", Value::Nil);
    let pid = start(&mut first, "sleep 0.3; echo late; sleep 30");
    first.kill();

    let mut second = Client::connect(&home, sid);
    second.call("system.info", Value::Nil);
    std::thread::sleep(Duration::from_millis(800));
    second.call("system.info", Value::Nil);
    assert!(
        outputs(&second.notifications, pid).is_empty(),
        "a detached process waits for reattach"
    );
    reattach(&mut second, &[(pid, 0)]);
    let deadline = Instant::now() + WAIT;
    while outputs(&second.notifications, pid).is_empty() && Instant::now() < deadline {
        if let Ok(Some(frame)) = second.frames.recv_timeout(Duration::from_millis(100)) {
            second.notifications.push(frame);
        }
    }
    let text: Vec<u8> = outputs(&second.notifications, pid)
        .into_iter()
        .flat_map(|(_, out)| out)
        .collect();
    assert_eq!(String::from_utf8_lossy(&text), "late\n");
}

#[test]
fn unlisted_processes_are_terminated_on_reattach() {
    let home = Home::new();
    let sid = "orphans";
    let mut first = Client::connect(&home, sid);
    first.call("system.info", Value::Nil);
    let kept = start(&mut first, "sleep 30");
    let orphan = start(&mut first, "sleep 30");
    first.kill();

    let mut second = Client::connect(&home, sid);
    second.call("system.info", Value::Nil);
    let fresh = start(&mut second, "sleep 30");
    let result = reattach(&mut second, &[(kept, 0)]);
    assert!(pids(&result, "missing").is_empty());

    std::thread::sleep(Duration::from_millis(500));
    let mut third = Client::connect(&home, sid);
    third.call("system.info", Value::Nil);
    let result = reattach(&mut third, &[(kept, 0), (orphan, 0), (fresh, 0)]);
    assert_eq!(pids(&result, "missing"), vec![orphan]);
}

#[test]
fn discarded_processes_are_logged_with_the_client_reason() {
    let home = Home::new();
    let sid = "discarded";
    let mut first = Client::connect(&home, sid);
    first.call("system.info", Value::Nil);
    let explained = start(&mut first, "sleep 30");
    let unexplained = start(&mut first, "sleep 30");
    first.kill();

    let mut second = Client::connect(&home, sid);
    second.call("system.info", Value::Nil);
    second.call(
        "process.reattach",
        map(&[
            ("processes", Value::Array(Vec::new())),
            (
                "discarded",
                Value::Array(vec![map(&[
                    ("pid", explained.into()),
                    ("reason", "relay ended in Emacs; command kill-buffer".into()),
                ])]),
            ),
        ]),
    );
    wait_for("both discards", || {
        home.log(sid).matches("discarding pid=").count() == 2
    });
    let log = home.log(sid);
    assert!(
        log.contains(&format!(
            "discarding pid={explained}: no client holds it; reason=relay ended in Emacs; command kill-buffer"
        )),
        "{log}"
    );
    assert!(
        log.contains(&format!(
            "discarding pid={unexplained}: no client holds it\n"
        )),
        "{log}"
    );
}

#[test]
fn only_the_first_reattach_is_fresh() {
    let home = Home::new();
    let sid = "freshness";
    let mut first = Client::connect(&home, sid);
    first.call("system.info", Value::Nil);
    let result = reattach(&mut first, &[(999_999, 0)]);
    assert_eq!(field(&result, "fresh"), Some(&Value::Boolean(true)));
    assert_eq!(pids(&result, "missing"), vec![999_999]);
    first.kill();

    let mut second = Client::connect(&home, sid);
    second.call("system.info", Value::Nil);
    let result = reattach(&mut second, &[]);
    assert_eq!(field(&result, "fresh"), Some(&Value::Boolean(false)));
}

#[test]
fn reattach_terminates_superseded_daemons_and_their_processes() {
    let home = Home::new();
    let (old_sid, new_sid, unrelated_sid) =
        ("emacs1-conn-old", "emacs1-conn-new", "emacs2-conn-old");
    let mut old = Client::connect(&home, old_sid);
    old.call("system.info", Value::Nil);
    let orphan = home.os_pid(old_sid, start(&mut old, "sleep 30"));
    assert_eq!(
        unsafe { libc::kill(orphan, 0) },
        0,
        "orphan runs before reattach"
    );
    let old_daemon = home.daemon_pid(old_sid).expect("old daemon pid");
    old.kill();
    let mut unrelated = Client::connect(&home, unrelated_sid);
    unrelated.call("system.info", Value::Nil);
    let unrelated_daemon = home
        .daemon_pid(unrelated_sid)
        .expect("unrelated daemon pid");

    let mut new = Client::connect(&home, new_sid);
    new.call("system.info", Value::Nil);
    let result = new.call(
        "process.reattach",
        map(&[
            ("processes", Value::Array(vec![])),
            ("supersedes", "emacs1-conn-".into()),
        ]),
    );
    assert_eq!(
        field(&result, "superseded"),
        Some(&Value::Array(vec![old_sid.into()]))
    );
    wait_for("superseded daemon exit", || unsafe {
        libc::kill(old_daemon, 0) != 0
    });
    wait_for("orphan termination", || unsafe {
        libc::kill(orphan, 0) != 0
    });
    assert!(home.log(old_sid).contains("SIGTERM"));
    assert_eq!(unsafe { libc::kill(unrelated_daemon, 0) }, 0);

    let id = new.send("process.reattach", map(&[("supersedes", "emacs2-".into())]));
    let response = new.response(id, WAIT).expect("response");
    assert!(field(&response, "error").is_some_and(|e| !e.is_nil()));
}

#[test]
fn concurrent_connects_start_one_daemon() {
    let home = Home::new();
    let sid = "race";
    let mut racers: Vec<Client> = (0..4).map(|_| Client::connect(&home, sid)).collect();
    // Each racer either gets its reply or is replaced by a later one; both
    // prove it reached the one live daemon.
    for racer in &mut racers {
        let id = racer.send("system.info", Value::Nil);
        let _ = racer.response(id, WAIT);
    }
    // A fresh client now replaces whichever racer was accepted last; none may
    // be stranded on an orphaned listener.
    let mut fresh = Client::connect(&home, sid);
    fresh.call("system.info", Value::Nil);
    for racer in &mut racers {
        assert!(
            racer.closed_within(WAIT),
            "racer replaced by the fresh client"
        );
    }
    let log = home.log(sid);
    assert_eq!(log.matches("daemon started").count(), 1, "{log}");
}

#[test]
fn shutdown_terminates_processes_and_removes_the_socket() {
    let home = Home::new();
    let sid = "shutdown";
    let mut client = Client::connect(&home, sid);
    client.call("system.info", Value::Nil);
    start(&mut client, "sleep 30");
    let daemon = home.daemon_pid(sid).expect("daemon pid file");
    client.call("daemon.shutdown", Value::Nil);

    let deadline = Instant::now() + WAIT;
    while unsafe { libc::kill(daemon, 0) } == 0 && Instant::now() < deadline {
        std::thread::sleep(Duration::from_millis(50));
    }
    assert_ne!(unsafe { libc::kill(daemon, 0) }, 0, "daemon exited");
    assert!(!home.daemon_file(sid, "sock").exists());
    assert!(!home.daemon_file(sid, "pid").exists());
    assert!(home.log(sid).contains("shutdown requested"));
}

#[test]
fn shutdown_is_honoured_when_the_client_closes_at_once() {
    let home = Home::new();
    let sid = "shutclose";
    let mut client = Client::connect(&home, sid);
    client.call("system.info", Value::Nil);
    start(&mut client, "sleep 30");
    let daemon = home.daemon_pid(sid).expect("daemon pid file");
    client.send("daemon.shutdown", Value::Nil);
    drop(client.stdin.take());

    let deadline = Instant::now() + WAIT;
    while unsafe { libc::kill(daemon, 0) } == 0 && Instant::now() < deadline {
        std::thread::sleep(Duration::from_millis(50));
    }
    assert_ne!(unsafe { libc::kill(daemon, 0) }, 0, "daemon exited");
}

#[test]
fn sigkill_cancelled_by_a_lost_connection_still_kills_and_reports() {
    let home = Home::new();
    let sid = "killcancel";
    let mut client = Client::connect(&home, sid);
    client.call("system.info", Value::Nil);
    // Each SIGTERM to a process that ignores it holds the process for a
    // while, so the SIGKILL request is still running when the proxy dies.
    let pid = start(&mut client, "trap '' TERM; while :; do sleep 0.1; done");
    std::thread::sleep(Duration::from_millis(200));
    for signal in [15, 15, 9] {
        client.send(
            "process.kill",
            map(&[("pid", pid.into()), ("signal", signal.into())]),
        );
    }
    std::thread::sleep(Duration::from_millis(20));
    client.kill();

    let mut client = Client::connect(&home, sid);
    reattach(&mut client, &[(pid, 0)]);
    let exit = client
        .until_exit(pid)
        .unwrap_or_else(|| panic!("no exit after reattach:\n{}", home.log(sid)));
    assert_eq!(
        field(field(&exit, "params").expect("params"), "signal").and_then(Value::as_u64),
        Some(9),
        "{exit:?}"
    );
}

#[test]
fn kills_are_logged_with_reason_and_exit_signal() {
    let home = Home::new();
    let sid = "killog";
    let mut client = Client::connect(&home, sid);
    client.call("system.info", Value::Nil);
    let pid = start(&mut client, "sleep 30");
    client.call(
        "process.kill",
        map(&[
            ("pid", pid.into()),
            ("signal", 9.into()),
            ("reason", "relay deleted; command kill-buffer".into()),
        ]),
    );
    client.until_exit(pid).expect("exit notification");
    let log = home.log(sid);
    assert!(
        log.contains(&format!("process.start: pid={pid} os_pid=")),
        "{log}"
    );
    assert!(
        log.contains(&format!(
            "process.kill: pid={pid} signal=9 reason=relay deleted; command kill-buffer"
        )),
        "{log}"
    );
    assert!(
        log.contains(&format!("process.exit: pid={pid} signal=9")),
        "{log}"
    );

    let other = start(&mut client, "exit 3");
    client.until_exit(other).expect("exit notification");
    let log = home.log(sid);
    assert!(
        log.contains(&format!("process.exit: pid={other} code=3")),
        "{log}"
    );
}

#[test]
fn sigterm_exits_cleanly() {
    let home = Home::new();
    let sid = "sigterm";
    let mut client = Client::connect(&home, sid);
    client.call("system.info", Value::Nil);
    let daemon = home.daemon_pid(sid).expect("daemon pid file");
    unsafe { libc::kill(daemon, libc::SIGTERM) };
    assert!(client.closed_within(WAIT));
    let deadline = Instant::now() + WAIT;
    while home.daemon_file(sid, "sock").exists() && Instant::now() < deadline {
        std::thread::sleep(Duration::from_millis(50));
    }
    assert!(!home.daemon_file(sid, "sock").exists());
    assert!(home.log(sid).contains("SIGTERM"));
}

/// The sequence of `seq 1 N` as written by the shell.
fn seq_output(n: u32) -> Vec<u8> {
    (1..=n)
        .map(|i| format!("{i}\n"))
        .collect::<String>()
        .into_bytes()
}

#[test]
fn a_stuck_client_stalls_no_process_and_loses_nothing() {
    let home = Home::new();
    let sid = "stuck";
    let mut first = Client::connect(&home, sid);
    first.call("system.info", Value::Nil);
    // Several MB: far beyond every pipe and socket buffer in the way.
    let pid = start(&mut first, "sleep 0.3; seq 1 600000; exit 3");
    // FIRST stops reading, like a client behind a dead SSH session: writes
    // to it block and everything written so far never arrives.
    first.pause();
    wait_for("the child to finish while its client is stuck", || {
        home.log(sid).contains(&format!("process.exit: pid={pid}"))
    });

    let mut second = Client::connect(&home, sid);
    second.call("system.info", Value::Nil);
    let result = reattach(&mut second, &[(pid, 0)]);
    assert!(pids(&result, "missing").is_empty());
    let exit = second.until_exit(pid).expect("exit after reattach");
    let output: Vec<u8> = outputs(&second.notifications, pid)
        .into_iter()
        .flat_map(|(_, stdout)| stdout)
        .collect();
    assert!(
        output == seq_output(600_000),
        "every byte replayed, including those written to the stuck client ({} bytes)",
        output.len()
    );
    let code = field(&exit, "params").and_then(|p| field(p, "exit_code"));
    assert_eq!(code.and_then(Value::as_i64), Some(3));

    // The stuck proxy never sees its socket close; the daemon ends it.
    #[cfg(target_os = "linux")]
    wait_for("the replaced proxy to be terminated", || {
        first.child.try_wait().ok().flatten().is_some()
    });
}

#[test]
fn acknowledged_output_is_released() {
    let home = Home::new();
    let sid = "acks";
    let mut first = Client::connect(&home, sid);
    first.call("system.info", Value::Nil);
    let pid = start(
        &mut first,
        "echo one; echo two; sleep 1; echo three; sleep 30",
    );
    wait_for("two lines", || {
        let _ = first.closed_within(Duration::from_millis(50));
        outputs(&first.notifications, pid).len() >= 2
            || outputs(&first.notifications, pid)
                .iter()
                .map(|(_, out)| out.len())
                .sum::<usize>()
                >= 8
    });
    let acked = outputs(&first.notifications, pid).last().expect("output").0;
    ack(&mut first, pid, acked, false);
    first.kill();

    // Only output after the acknowledgement is replayed, even for since=0.
    let mut second = Client::connect(&home, sid);
    second.call("system.info", Value::Nil);
    reattach(&mut second, &[(pid, 0)]);
    let replayed = second.first_output_seq(pid);
    assert!(
        replayed > acked,
        "acked output {acked} replayed as {replayed}"
    );
}

#[test]
fn an_acknowledged_exit_releases_the_process() {
    let home = Home::new();
    let sid = "ackexit";
    let mut first = Client::connect(&home, sid);
    first.call("system.info", Value::Nil);
    let pid = start(&mut first, "echo done; exit 4");
    first.until_exit(pid).expect("exit");
    let last = outputs(&first.notifications, pid).last().expect("output").0;
    ack(&mut first, pid, last, true);
    first.kill();

    let mut second = Client::connect(&home, sid);
    second.call("system.info", Value::Nil);
    let result = reattach(&mut second, &[(pid, last)]);
    assert_eq!(
        pids(&result, "missing"),
        vec![pid],
        "nothing left to report"
    );
}

#[test]
fn sigkill_preserves_unacked_output_and_replays_exit_on_reconnect() {
    let home = Home::new();
    let sid = "sigkilllog";
    let mut first = Client::connect(&home, sid);
    first.call("system.info", Value::Nil);
    let pid = start(&mut first, "echo before-kill; sleep 30");
    wait_for("initial output", || {
        let _ = first.closed_within(Duration::from_millis(50));
        !outputs(&first.notifications, pid).is_empty()
    });
    // Do NOT ack output; SIGKILL and immediately disconnect.
    first.call(
        "process.kill",
        Value::Map(vec![
            (Value::from("pid"), Value::from(pid)),
            (Value::from("signal"), Value::from(9)),
            (Value::from("reason"), Value::from("test")),
        ]),
    );
    first.kill();

    let mut second = Client::connect(&home, sid);
    second.call("system.info", Value::Nil);
    let result = reattach(&mut second, &[(pid, 0)]);
    assert!(pids(&result, "missing").is_empty());
    let exit = second.until_exit(pid).expect("replayed sigkill exit");
    let exit_params = field(&exit, "params").expect("exit params");
    assert_eq!(
        field(exit_params, "signal").and_then(Value::as_u64),
        Some(9)
    );
    let bytes: Vec<u8> = outputs(&second.notifications, pid)
        .into_iter()
        .flat_map(|(_, s)| s)
        .collect();
    let text = String::from_utf8_lossy(&bytes);
    assert!(
        text.contains("before-kill"),
        "expected unacked output before exit, got {text:?}"
    );
}

#[test]
fn daemon_updates_ssh_session_env_across_reconnects() {
    let home = Home::new();
    let sid = "envrefresh";
    let read_env = |client: &mut Client| {
        let result = client.call(
            "process.run",
            Value::Map(vec![
                (Value::from("cmd"), Value::from("sh")),
                (
                    Value::from("args"),
                    Value::Array(vec![
                        Value::from("-c"),
                        Value::from("printf '%s|%s' \"$SSH_AUTH_SOCK\" \"$DISPLAY\""),
                    ]),
                ),
            ]),
        );
        field(&result, "stdout")
            .and_then(Value::as_slice)
            .expect("stdout bytes")
            .to_vec()
    };

    // First connection has agent forwarding and DISPLAY.
    let mut first = Client::connect_with_options(
        &home,
        sid,
        &[],
        &[
            ("SSH_AUTH_SOCK", Some("/tmp/agent-1.sock")),
            ("DISPLAY", Some(":10")),
        ],
    );
    assert_eq!(read_env(&mut first), b"/tmp/agent-1.sock|:10");
    first.kill();

    // Second connection has a new agent socket and no DISPLAY.
    let mut second = Client::connect_with_options(
        &home,
        sid,
        &[],
        &[
            ("SSH_AUTH_SOCK", Some("/tmp/agent-2.sock")),
            ("DISPLAY", None),
        ],
    );
    assert_eq!(read_env(&mut second), b"/tmp/agent-2.sock|");
}

#[test]
fn process_write_deduplicates_replayed_seq() {
    let home = Home::new();
    let sid = "writededupe";
    let mut client = Client::connect(&home, sid);
    client.call("system.info", Value::Nil);
    let pid = start(&mut client, "cat");
    // Send seq=1 twice (simulating an in-flight write replayed after reconnect)
    // followed by seq=2, then close stdin.
    let send = |client: &mut Client, seq: u64, data: &[u8]| {
        client.call(
            "process.write",
            Value::Map(vec![
                (Value::from("pid"), Value::from(pid)),
                (Value::from("seq"), Value::from(seq)),
                (Value::from("data"), Value::Binary(data.to_vec())),
            ]),
        );
    };
    send(&mut client, 1, b"first\n");
    send(&mut client, 1, b"first\n");
    send(&mut client, 2, b"second\n");
    client.call(
        "process.close_stdin",
        Value::Map(vec![(Value::from("pid"), Value::from(pid))]),
    );
    client.until_exit(pid).expect("cat exit");
    let bytes: Vec<u8> = outputs(&client.notifications, pid)
        .into_iter()
        .flat_map(|(_, s)| s)
        .collect();
    assert_eq!(bytes, b"first\nsecond\n");
}

#[test]
fn idle_timeout_shortens_when_last_process_exits_while_disconnected() {
    let home = Home::new();
    let sid = "idleshort";
    // Start daemon with 120s configured timeout, but 1s exit-record timeout.
    let mut first = Client::connect_with_options(
        &home,
        sid,
        &["--idle-exit-timeout", "1", "--idle-empty-timeout", "1"],
        &[],
    );
    first.call("system.info", Value::Nil);
    // Process exits shortly after client disconnects.
    start(&mut first, "sleep 0.3");
    let daemon_pid = home.daemon_pid(sid).expect("daemon pid");
    first.kill();

    // Daemon should recompute its idle deadline once the process finishes and
    // exit well before the 120s configured timeout.
    wait_for("daemon exits on shortened idle timeout", || unsafe {
        libc::kill(daemon_pid, 0) != 0
    });
}

#[test]
fn reconnect_immediately_after_shutdown_starts_fresh_daemon() {
    let home = Home::new();
    let sid = "shutdownrace";
    let mut first = Client::connect(&home, sid);
    first.call("system.info", Value::Nil);
    start(&mut first, "sleep 30");
    let old_pid = home.daemon_pid(sid).expect("old daemon pid");
    first.call("daemon.shutdown", Value::Nil);
    first.kill();

    let mut second = Client::connect(&home, sid);
    second.call("system.info", Value::Nil);
    let new_pid = home.daemon_pid(sid).expect("new daemon pid");
    assert_ne!(old_pid, new_pid);
}
