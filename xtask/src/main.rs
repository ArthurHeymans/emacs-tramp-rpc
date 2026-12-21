// SPDX-License-Identifier: GPL-3.0-or-later

//! `cargo xtask`: the one entry point for verifying tramp-rpc.
//!
//! CI and local runs go through the same steps, so a check that passes here
//! is the check CI runs.

mod chaos;
mod config;
mod emacs;
mod remote;
mod steps;

use std::path::{Path, PathBuf};
use std::process::Command;

use anyhow::{Context as _, Result, bail};
use clap::{Args, Parser, Subcommand};

use config::Config;
use emacs::Emacs;
use steps::Target;

#[derive(Parser)]
#[command(about = "Verify tramp-rpc the way CI does")]
struct Cli {
    #[command(subcommand)]
    command: Cmd,
}

#[derive(Subcommand)]
enum Cmd {
    /// Run verification steps or tiers, in the order given
    Verify(VerifyArgs),
    /// Run the randomized process lifecycle tests against a server
    Chaos(chaos::ChaosArgs),
}

#[derive(Args)]
struct VerifyArgs {
    /// What to run (default: fast)
    #[arg(value_enum)]
    targets: Vec<Target>,
    /// Test the server binary that is already built instead of rebuilding it
    #[arg(long)]
    no_build: bool,
}

/// What every step needs to know about this checkout and machine.
pub struct Context {
    pub root: PathBuf,
    pub config: Config,
    pub emacs: Emacs,
    pub build_server: bool,
}

impl Context {
    fn new(build_server: bool) -> Result<Self> {
        let root = Path::new(env!("CARGO_MANIFEST_DIR"))
            .parent()
            .context("xtask has no parent directory")?
            .to_owned();
        let config = Config::load(&root);
        let emacs = Emacs::new(&root, &config)?;
        Ok(Self {
            root,
            config,
            emacs,
            build_server,
        })
    }

    /// Run COMMAND from the project root with the local settings exported.
    pub fn run(&self, command: impl Into<Command>) -> Result<()> {
        let mut command = command.into();
        self.prepare(&mut command);
        run(command)
    }

    pub fn prepare(&self, command: &mut Command) {
        command.current_dir(&self.root);
        self.config.export(command);
    }

    pub fn cargo(&self, args: &[&str]) -> Result<()> {
        let mut command = Command::new("cargo");
        command.args(args);
        self.run(command)
    }

    /// The server binary to test, rebuilt first unless told otherwise.
    pub fn server(&self) -> Result<PathBuf> {
        if self.build_server {
            self.cargo(&["build", "--release", "--locked"])?;
            return Ok(self.root.join("target/release/tramp-rpc-server"));
        }
        // The same places, in the same order, as the Elisp suites search.
        [
            "target/release",
            "server/target/release",
            "target/x86_64-unknown-linux-musl/release",
            "target/debug",
            "server/target/debug",
        ]
        .iter()
        .map(|directory| self.root.join(directory).join("tramp-rpc-server"))
        .find(|server| server.is_file())
        .context("no built server found; drop --no-build or run `cargo build --release`")
    }
}

/// Echo COMMAND, run it, and fail unless it succeeds.
pub fn run(mut command: Command) -> Result<()> {
    eprintln!("$ {}", display(&command));
    let status = command
        .status()
        .with_context(|| format!("cannot run {:?}", command.get_program()))?;
    if !status.success() {
        bail!("{:?} failed: {status}", command.get_program());
    }
    Ok(())
}

fn display(command: &Command) -> String {
    std::iter::once(command.get_program())
        .chain(command.get_args())
        .map(|arg| arg.to_string_lossy())
        .collect::<Vec<_>>()
        .join(" ")
}

fn main() -> Result<()> {
    // Survive an interrupt: the children share the terminal's signal, and
    // once they exit the temporary files and remote state are cleaned up.
    ctrlc::set_handler(|| {}).context("cannot install the interrupt handler")?;

    match Cli::parse().command {
        Cmd::Verify(args) => {
            let context = Context::new(!args.no_build)?;
            let targets = if args.targets.is_empty() {
                vec![Target::Fast]
            } else {
                args.targets
            };
            targets
                .iter()
                .try_for_each(|target| target.verify(&context))
        }
        Cmd::Chaos(args) => chaos::run(&Context::new(!args.no_build)?, &args),
    }
}
