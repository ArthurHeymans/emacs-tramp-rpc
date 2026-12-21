// SPDX-License-Identifier: GPL-3.0-or-later

//! Randomized process lifecycle tests against a server behind a relay.
//!
//! The server and `scripts/chaos-relay.py` are copied to a temporary
//! directory on the test host, so running sessions are not affected.  The
//! relay splits and delays the byte stream at seeded random offsets, which
//! tears frames across reads or coalesces them with the frames behind them.

use std::io::{BufRead, BufReader};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};

use anyhow::{Context as _, Result, bail, ensure};
use clap::Args;

use crate::Context;
use crate::remote::TestHost;

#[derive(Args)]
pub struct ChaosArgs {
    /// First seed
    #[arg(long, default_value_t = 1)]
    seed: u32,
    /// Number of consecutive seeds
    #[arg(long, default_value_t = 20)]
    seeds: u32,
    /// Percentage of connection filter calls whose input is split
    #[arg(long, default_value_t = 50)]
    split: u32,
    /// Run the server directly instead of behind the relay (needs no python3)
    #[arg(long)]
    no_relay: bool,
    /// Pin the server to these CPUs (a taskset list such as 0)
    #[arg(long)]
    cpus: Option<String>,
    /// Run this many busy loops on those CPUs while testing
    #[arg(long, default_value_t = 0)]
    load: u32,
    /// Test the server binary that is already built instead of rebuilding it
    #[arg(long)]
    pub no_build: bool,
    /// Server binary (default: the release build of this checkout)
    #[arg(long)]
    server: Option<PathBuf>,
    /// Arguments passed to Emacs before the tests run, such as --eval FORM
    #[arg(last = true)]
    emacs_args: Vec<String>,
}

/// Busy loops on the test host, stopped on drop.
struct Loaders(Vec<Child>);

impl Drop for Loaders {
    fn drop(&mut self) {
        for loader in &mut self.0 {
            let _ = loader.kill();
            let _ = loader.wait();
        }
    }
}

pub fn run(context: &Context, args: &ChaosArgs) -> Result<()> {
    let server = match &args.server {
        Some(server) => server.clone(),
        None => context.server()?,
    };
    ensure!(server.is_file(), "no server at {}", server.display());

    let host = TestHost::open(context, &[])?;
    let remote = host.remote();
    let pin = args
        .cpus
        .as_ref()
        .map(|cpus| format!("taskset -c {cpus} "))
        .unwrap_or_default();
    // One relay seed per run; vary --seed to get other byte streams.
    let launch = if args.no_relay {
        format!("{pin}{remote}/tramp-rpc-server")
    } else {
        format!(
            "{pin}python3 {remote}/chaos-relay.py --seed {} {remote}/tramp-rpc-server",
            args.seed
        )
    };
    let launcher = host.local().join("server.sh");
    std::fs::write(&launcher, format!("#!/bin/sh\nexec {launch} \"$@\"\n"))?;
    set_executable(&launcher)?;
    host.upload(&[
        &server,
        &context.root.join("scripts/chaos-relay.py"),
        &launcher,
    ])?;

    let mut loaders = Loaders(Vec::new());
    for _ in 0..args.load {
        let loader = host
            .ssh()
            .arg(format!("{pin}sh -c 'while :; do :; done'"))
            .spawn()
            .context("cannot start a load generator")?;
        loaders.0.push(loader);
    }

    let emacs: Command = context
        .emacs
        .batch(context.emacs.core())
        .env("TRAMP_RPC_TEST_HOST", host.host())
        .env("TRAMP_RPC_CHAOS_SEED", args.seed.to_string())
        .env("TRAMP_RPC_CHAOS_SEEDS", args.seeds.to_string())
        .env("TRAMP_RPC_CHAOS_SPLIT", args.split.to_string())
        .eval(host.uploaded_form("server.sh"))
        .load("test/tramp-rpc-chaos-tests.el")
        .args(&args.emacs_args)
        .eval("(tramp-rpc-test--run-guarded \"^tramp-rpc-chaos-test\")")
        .into();

    // Batch Emacs would die of SIGPIPE when it writes to a transport a test
    // just killed, and a spawned child gets the default disposition back.
    // Ignore it in a shell, whose ignored signals survive the exec.
    let mut command = Command::new("sh");
    command
        .args(["-c", "trap '' PIPE; exec \"$@\" 2>&1", "sh"])
        .arg(emacs.get_program())
        .args(emacs.get_args())
        .stdout(Stdio::piped());
    for (key, value) in emacs.get_envs() {
        if let Some(value) = value {
            command.env(key, value);
        }
    }
    context.prepare(&mut command);

    let mut child = command.spawn().context("cannot run Emacs")?;
    let output = BufReader::new(child.stdout.take().context("Emacs has no output pipe")?);
    // Errors escaping tramp-rpc's own filters and sentinels are only printed.
    let mut escaped = false;
    for line in output.split(b'\n') {
        let line = String::from_utf8_lossy(&line?).into_owned();
        println!("{line}");
        escaped |=
            line.contains("error in process filter") || line.contains("error in process sentinel");
    }
    let status = child.wait()?;
    if escaped {
        bail!("errors escaped process filters or sentinels");
    }
    ensure!(status.success(), "the chaos tests failed: {status}");
    Ok(())
}

fn set_executable(file: &Path) -> Result<()> {
    use std::os::unix::fs::PermissionsExt as _;
    std::fs::set_permissions(file, std::fs::Permissions::from_mode(0o755))?;
    Ok(())
}
