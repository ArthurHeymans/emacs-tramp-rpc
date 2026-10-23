// SPDX-License-Identifier: GPL-3.0-or-later

//! End-to-end tests of daemon persistence: real `--connect` proxies talking
//! to a real daemon, in an isolated HOME.

use rmpv::Value;
use std::io::{Read, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, ChildStdin, Command, Stdio};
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
        let mut child = Command::new(BIN)
            .args(["--connect", sid, "--idle-timeout", "120"])
            .env("HOME", home.path())
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn()
            .expect("spawn --connect");
        let stdin = child.stdin.take();
        let mut stdout = child.stdout.take().expect("stdout");
        let (sender, frames) = channel();
        std::thread::spawn(move || {
            loop {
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
        }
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
    assert!(pids(&result, "lost").is_empty());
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
