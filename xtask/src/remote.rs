// SPDX-License-Identifier: GPL-3.0-or-later

//! A test host prepared so a run cannot disturb sessions already using it.

use std::path::Path;
use std::process::{Command, Stdio};

use anyhow::{Context as _, Result, ensure};

use crate::Context;

/// A temporary directory on the test host for the server under test, and a
/// local directory for the run's own SSH ControlMaster sockets.
///
/// A suite pointed at these never deploys over the binary a live session
/// runs, nor shares or closes that session's connection.  Both directories
/// are removed, and the run's master connections closed, on drop.
pub struct TestHost {
    host: String,
    /// The test host as SSH reaches it, then the peers to clean up as well.
    destinations: Vec<String>,
    local: tempfile::TempDir,
    remote: String,
}

impl TestHost {
    /// Prepare `TRAMP_RPC_TEST_HOST` (default localhost), logging in as
    /// `TRAMP_RPC_TEST_USER` if set.  PEERS are further hosts the suite
    /// deploys to under the same directory, which is one setting.
    /// Not every suite honors the user, so any login may use the directory.
    pub fn open(context: &Context, peers: &[String]) -> Result<Self> {
        let host = context
            .config
            .get("TRAMP_RPC_TEST_HOST")
            .unwrap_or_else(|| "localhost".to_owned());
        let login = match context.config.get("TRAMP_RPC_TEST_USER") {
            Some(user) => format!("{user}@{host}"),
            None => host.clone(),
        };
        // Socket paths are short-lived and length-limited; keep them in /tmp.
        let local = tempfile::Builder::new()
            .prefix("tramp-rpc-test.")
            .tempdir_in("/tmp")?;
        let output = Command::new("ssh")
            .arg(&login)
            .arg(
                "dir=$(mktemp -d /tmp/tramp-rpc-test.XXXXXX) && chmod 755 \"$dir\" && echo \"$dir\"",
            )
            .stderr(Stdio::inherit())
            .output()
            .context("cannot run ssh")?;
        ensure!(
            output.status.success(),
            "cannot create a directory on {login}"
        );
        Ok(Self {
            host,
            destinations: std::iter::once(login)
                .chain(peers.iter().cloned())
                .collect(),
            local,
            remote: String::from_utf8(output.stdout)?.trim().to_owned(),
        })
    }

    pub fn host(&self) -> &str {
        &self.host
    }

    pub fn local(&self) -> &Path {
        self.local.path()
    }

    /// The temporary directory on the test host.
    pub fn remote(&self) -> &str {
        &self.remote
    }

    /// An `ssh` command on the test host.
    pub fn ssh(&self) -> Command {
        let mut command = Command::new("ssh");
        command.arg(&self.destinations[0]);
        command
    }

    /// Copy FILES into the remote directory on the test host.
    pub fn upload(&self, files: &[&Path]) -> Result<()> {
        let mut scp = Command::new("scp");
        scp.arg("-q")
            .args(files)
            .arg(format!("{}:{}/", self.destinations[0], self.remote));
        crate::run(scp)
    }

    /// Elisp that makes a suite deploy its server into the remote directory,
    /// as a user's Emacs would into its default one, over connections of
    /// its own.  Emacs picks the artifact: one built for the host's
    /// architecture, such as `scripts/build-all.sh` produces.
    pub fn deploy_form(&self) -> String {
        format!(
            "(setq tramp-rpc-deploy-remote-directory \"{}\" \
                   tramp-rpc-controlmaster-path \"{}/%C\")",
            self.remote,
            self.local.path().display()
        )
    }

    /// Elisp that makes a suite run PROGRAM, uploaded to the remote
    /// directory, as its server without deploying, over connections of
    /// its own.
    pub fn uploaded_form(&self, program: &str) -> String {
        format!(
            "(setq tramp-rpc-deploy-never-deploy t \
                   tramp-rpc-deploy-remote-binary-path \"{}/{program}\" \
                   tramp-rpc-controlmaster-path \"{}/%C\")",
            self.remote,
            self.local.path().display()
        )
    }
}

impl Drop for TestHost {
    fn drop(&mut self) {
        use std::os::unix::fs::FileTypeExt as _;
        let sockets = std::fs::read_dir(self.local.path())
            .into_iter()
            .flatten()
            .flatten()
            .filter(|entry| entry.file_type().is_ok_and(|kind| kind.is_socket()));
        for socket in sockets {
            let _ = Command::new("ssh")
                .arg("-o")
                .arg(format!("ControlPath={}", socket.path().display()))
                .args(["-O", "exit", &self.destinations[0]])
                .stderr(Stdio::null())
                .status();
        }
        for destination in &self.destinations {
            let _ = Command::new("ssh")
                .args([destination, "rm", "-rf", &self.remote])
                .status();
        }
    }
}
