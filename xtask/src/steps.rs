// SPDX-License-Identifier: GPL-3.0-or-later

//! The verification steps and the tiers that group them.

use std::path::{Path, PathBuf};
use std::process::Command;

use anyhow::{Context as _, Result, ensure};
use clap::ValueEnum;

use crate::Context;
use crate::emacs::{Batch, Installed, tramp_library_directory};
use crate::remote::TestHost;

/// A step or a tier, as named on the command line.
#[derive(Clone, Copy, ValueEnum)]
pub enum Target {
    /// Tier: fmt, clippy, versions, rust-test, byte-compile, mock
    Fast,
    /// Tier: fast, then lint, autoload, multi-hop, server, stress
    Full,
    /// Rust formatting
    Fmt,
    /// Clippy with warnings as errors
    Clippy,
    /// Cargo.toml and the Elisp version constants agree
    Versions,
    /// Server and xtask unit tests
    RustTest,
    /// Byte-compile each module alone, then all together, warnings as errors
    ByteCompile,
    /// package-lint, checkdoc and check-declare
    Lint,
    /// Autoload tests in a fresh Emacs
    Autoload,
    /// Mock ERT suite (no server or SSH)
    Mock,
    /// Multi-hop ERT suite (no server or SSH)
    MultiHop,
    /// ERT suite against a local server process
    Server,
    /// Pushed-output stress tests against a local server process
    Stress,
    /// Full ERT suite over SSH to TRAMP_RPC_TEST_HOST, deploying the server
    Remote,
    /// Pushed-output stress tests over SSH, deploying the server
    StressRemote,
    /// Upstream tramp-tests.el from TRAMP_TEST_SOURCE over SSH, deploying the server
    Upstream,
    /// Access predicates compared with native Emacs
    Access,
    /// Access with real POSIX ACLs in a user namespace (Linux)
    Acl,
    /// Real Magit over SSH in disposable repositories
    Magit,
    /// Real Majutsu over SSH in disposable workspaces (needs jj on the host)
    Majutsu,
}

const FAST: &[Target] = &[
    Target::Fmt,
    Target::Clippy,
    Target::Versions,
    Target::RustTest,
    Target::ByteCompile,
    Target::Mock,
];

const FULL: &[Target] = &[
    Target::Fast,
    Target::Lint,
    Target::Autoload,
    Target::MultiHop,
    Target::Server,
    Target::Stress,
];

const XTASK_MANIFEST: &str = "xtask/Cargo.toml";
const MOCK_TESTS: &str = "test/tramp-rpc-mock-tests.el";
const REMOTE_TESTS: &str = "test/tramp-rpc-tests.el";
/// Connect before the suite runs.  The tests skip when they cannot reach
/// the host, so one with no server to deploy would pass on the few tests
/// that need none; fail with the reason instead.
const CONNECT: &str = "(make-directory (tramp-rpc-test--remote-directory) t)";

impl Target {
    /// Announce this step or tier, run it, and name it if it fails.
    pub fn verify(self, context: &Context) -> Result<()> {
        let name = self
            .to_possible_value()
            .map(|value| value.get_name().to_owned())
            .unwrap_or_default();
        eprintln!("\n==> {name}");
        self.run(context)
            .with_context(|| format!("`{name}` failed"))
    }

    fn run(self, context: &Context) -> Result<()> {
        let tier = |steps: &[Target]| steps.iter().try_for_each(|step| step.verify(context));
        match self {
            Self::Fast => tier(FAST),
            Self::Full => tier(FULL),
            Self::Fmt => {
                context.cargo(&["fmt", "--all", "--check"])?;
                context.cargo(&["fmt", "--manifest-path", XTASK_MANIFEST, "--check"])
            }
            Self::Clippy => {
                let lint = ["--all-targets", "--locked", "--", "-D", "warnings"];
                context.cargo(&[&["clippy"], &lint[..]].concat())?;
                context.cargo(&[&["clippy", "--manifest-path", XTASK_MANIFEST], &lint[..]].concat())
            }
            Self::Versions => versions(&context.root),
            Self::RustTest => {
                context.cargo(&["test", "--locked"])?;
                context.cargo(&["test", "--manifest-path", XTASK_MANIFEST, "--locked"])
            }
            Self::ByteCompile => byte_compile(context),
            Self::Lint => lint(context),
            Self::Autoload => context.run(
                core(context)
                    .load("test/tramp-rpc-autoload-tests.el")
                    .args(["-f", "ert-run-tests-batch-and-exit"]),
            ),
            Self::Mock => mock_suite(
                context,
                "'(and \"^tramp-rpc-mock-test\" (not (tag :multi-hop)) (not (tag :server)))",
            ),
            Self::MultiHop => mock_suite(context, "'(tag :multi-hop)"),
            Self::Server => {
                context.server()?;
                mock_suite(context, "'(tag :server)")
            }
            Self::Stress => {
                context.server()?;
                context.run(
                    core(context)
                        .load(MOCK_TESTS)
                        .load("test/tramp-rpc-stress-tests.el")
                        .eval("(tramp-rpc-mock-test--run-guarded \"^tramp-rpc-stress-test-\")"),
                )
            }
            Self::Remote => {
                // The suite copies and renames between the two hosts.
                let peers: Vec<_> = context
                    .config
                    .get("TRAMP_RPC_TEST_HOST_2")
                    .into_iter()
                    .collect();
                let host = TestHost::open(context, &peers)?;
                context.run(
                    core(context)
                        .env("TRAMP_RPC_TEST_HOST", host.host())
                        .eval("(setq debug-on-error t)")
                        .eval(host.deploy_form())
                        .load(REMOTE_TESTS)
                        .eval(CONNECT)
                        .eval("(tramp-rpc-test--run-guarded \"^tramp-rpc-test\")"),
                )
            }
            Self::StressRemote => {
                let host = TestHost::open(context, &[])?;
                context.run(
                    core(context)
                        .env("TRAMP_RPC_TEST_HOST", host.host())
                        .eval(host.deploy_form())
                        // For its guard against a run that skips every test.
                        .load(REMOTE_TESTS)
                        .load("test/tramp-rpc-stress-remote-tests.el")
                        .eval(CONNECT)
                        .eval("(tramp-rpc-test--run-guarded \"^tramp-rpc-stress-remote-test-\")"),
                )
            }
            Self::Upstream => upstream(context),
            Self::Access => access(context, AccessChecks::Native),
            Self::Acl => access(context, AccessChecks::PosixAcl),
            Self::Magit => frontend(context, "magit", magit_source(context)?, None),
            Self::Majutsu => frontend(
                context,
                "majutsu",
                context
                    .config
                    .path("MAJUTSU_SOURCE")
                    .map(|source| (MAJUTSU, source)),
                magit_source(context)?,
            ),
        }
    }
}

fn core(context: &Context) -> Batch {
    context.emacs.batch(context.emacs.core())
}

fn mock_suite(context: &Context, selector: &str) -> Result<()> {
    context.run(
        core(context)
            .eval("(setq debug-on-error t)")
            .load(MOCK_TESTS)
            .eval(format!("(tramp-rpc-mock-test--run-guarded {selector})")),
    )
}

/// The line of TEXT starting with PREFIX, up to the next `"` or line end.
fn field_after<'a>(text: &'a str, prefix: &str) -> Option<&'a str> {
    let rest = &text[text.find(prefix)? + prefix.len()..];
    rest.split(['"', '\n']).next().map(str::trim)
}

fn versions(root: &Path) -> Result<()> {
    let read = |file: &str, prefix: &str| -> Result<String> {
        let text = std::fs::read_to_string(root.join(file))
            .with_context(|| format!("cannot read {file}"))?;
        field_after(&text, prefix)
            .map(str::to_owned)
            .with_context(|| format!("{file} has no `{prefix}`"))
    };
    let cargo = read("Cargo.toml", "\nversion = \"")?;
    let package = read("lisp/tramp-rpc.el", "\n;; Version: ")?;
    let deploy = read("lisp/tramp-rpc-deploy.el", "tramp-rpc-deploy-version \"")?;
    eprintln!("Cargo.toml {cargo}, tramp-rpc.el {package}, tramp-rpc-deploy.el {deploy}");
    ensure!(
        cargo == package && cargo == deploy,
        "Cargo.toml, lisp/tramp-rpc.el and lisp/tramp-rpc-deploy.el disagree on the version"
    );
    Ok(())
}

fn lisp_modules(root: &Path) -> Result<Vec<String>> {
    let mut modules = std::fs::read_dir(root.join("lisp"))?
        .map(|entry| Ok(entry?.file_name().to_string_lossy().into_owned()))
        .filter(|name: &Result<String>| name.as_ref().is_ok_and(|name| name.ends_with(".el")))
        .map(|name| name.map(|name| format!("lisp/{name}")))
        .collect::<Result<Vec<_>>>()?;
    modules.sort();
    Ok(modules)
}

/// Removes compiled modules when created and again when dropped: stale
/// bytecode would otherwise shadow the sources in every later test run.
struct CompiledModules<'a>(&'a Path);

impl CompiledModules<'_> {
    fn remove(&self) {
        let Ok(entries) = std::fs::read_dir(self.0.join("lisp")) else {
            return;
        };
        for entry in entries.flatten() {
            if entry.path().extension().is_some_and(|ext| ext == "elc") {
                let _ = std::fs::remove_file(entry.path());
            }
        }
    }
}

impl Drop for CompiledModules<'_> {
    fn drop(&mut self) {
        self.remove();
    }
}

fn byte_compile(context: &Context) -> Result<()> {
    const STRICT: &str =
        "(setq byte-compile-error-on-warn t byte-compile-warnings t load-prefer-newer t)";
    let modules = lisp_modules(&context.root)?;
    let compiled = CompiledModules(&context.root);
    // Compiling modules together carries definitions into later files, and
    // activated packages carry autoloads.  Neither may hide a missing require.
    let unactivated = match context.emacs.core() {
        Installed::Ignore => Installed::Ignore,
        Installed::Activate | Installed::LoadPathOnly => Installed::LoadPathOnly,
    };
    for module in &modules {
        compiled.remove();
        context.run(context.emacs.batch(unactivated).eval(STRICT).args([
            "-f",
            "batch-byte-compile",
            module,
        ]))?;
    }
    compiled.remove();
    context.run(
        core(context)
            .eval(STRICT)
            .args(["-f", "batch-byte-compile"])
            .args(&modules),
    )
}

fn lint(context: &Context) -> Result<()> {
    let modules = lisp_modules(&context.root)?;
    context.run(
        context
            .emacs
            .batch(Installed::Activate)
            .eval("(require 'package-lint)")
            .eval("(setq package-lint-main-file \"lisp/tramp-rpc.el\")")
            .eval("(setq package-lint-batch-fail-on-warnings t)")
            .args(["-f", "package-lint-batch-and-exit"])
            .args(&modules),
    )?;
    context.run(
        context
            .emacs
            .batch(Installed::Ignore)
            .eval("(require 'checkdoc)")
            .eval("(setq checkdoc-autofix-flag 'never)")
            .eval(
                "(setq checkdoc-create-error-function \
                   (lambda (text start _end &optional _unfixable) \
                     (error \"%s:%d: checkdoc: %s\" \
                            buffer-file-name (line-number-at-pos start) text)))",
            )
            .eval("(dolist (file command-line-args-left) (checkdoc-file file))")
            .args(&modules),
    )?;
    context.run(
        context
            .emacs
            .batch(Installed::Activate)
            .eval("(require 'check-declare)")
            .eval("(kill-emacs (if (check-declare-directory \"lisp\") 1 0))"),
    )
}

fn upstream(context: &Context) -> Result<()> {
    let source = context
        .config
        .path("TRAMP_TEST_SOURCE")
        .or_else(|| context.config.path("TRAMP_SOURCE"))
        .context("upstream tests need TRAMP_TEST_SOURCE or TRAMP_SOURCE")?;
    ensure!(
        source.join("test/tramp-tests.el").is_file(),
        "no test/tramp-tests.el in the TRAMP source tree {}",
        source.display()
    );
    // Test the checkout's TRAMP, not an installed package's autoloads over it.
    let emacs = context.emacs.with_source(
        &["tramp"],
        tramp_library_directory(&source, "TRAMP_TEST_SOURCE")?,
    );
    let host = TestHost::open(context, &[])?;
    context.run(
        emacs
            .batch(Installed::Activate)
            .env("TRAMP_TEST_SOURCE", &source)
            .env("TRAMP_RPC_TEST_HOST", host.host())
            // Before the suite loads: it probes the host once and caches that.
            .eval(host.deploy_form())
            .load("test/run-tramp-tests.el")
            // Emacs 31.1.90 cannot infer tar-mode after stripping .gz.
            .eval(
                "(when (equal emacs-version \"31.1.90\") \
                   (push (cons (rx \".tar.gz\" eos) (function tar-mode)) auto-mode-alist))",
            )
            // The asynchronous-requests stress test is timing-sensitive behind
            // the RPC process relay.  Its number differs between TRAMP versions.
            .eval(
                "(tramp-rpc-test-run-tests-batch-and-exit \
                   '(and (not (tag :unstable)) \
                         (not \"^tramp-test[0-9]+-asynchronous-requests$\")) t)",
            ),
    )
}

/// The name the uploaded server has on the test host.
const SERVER: &str = "tramp-rpc-server";

/// The test host with this checkout's server uploaded for the run.
fn test_host(context: &Context) -> Result<TestHost> {
    let server = context.server()?;
    let host = TestHost::open(context, &[])?;
    host.upload(&[&server])?;
    Ok(host)
}

/// A source directory and the installed packages it stands in for.
type Selected = (&'static [&'static str], PathBuf);

const MAGIT: &[&str] = &["magit", "magit-section"];
const MAJUTSU: &[&str] = &["majutsu"];

/// The `lisp/` directory of a MAGIT_SOURCE checkout, if one is selected.
fn magit_source(context: &Context) -> Result<Option<Selected>> {
    let Some(source) = context.config.path("MAGIT_SOURCE") else {
        return Ok(None);
    };
    let lisp = source.join("lisp");
    ensure!(
        lisp.join("magit.el").is_file(),
        "MAGIT_SOURCE does not contain lisp/magit.el: {}",
        source.display()
    );
    Ok(Some((MAGIT, lisp)))
}

/// Run the suite for the Emacs front end NAME over SSH.  These suites run
/// only where the front end is set up, so a skipped test is a failure too.
///
/// The front end and what it builds on come from installed packages.
/// Selecting OWN, the front end's source, instead takes every dependency
/// from source directories: BASE, the ones the usual variables name, and
/// those listed in `<NAME>_DEPENDENCY_DIRS`.
fn frontend(
    context: &Context,
    name: &str,
    own: Option<Selected>,
    base: Option<Selected>,
) -> Result<()> {
    let upper = name.to_uppercase();
    let installed = match own {
        Some(_) => Installed::Ignore,
        None => Installed::Activate,
    };
    let emacs = own
        .into_iter()
        .chain(base)
        .fold(context.emacs.clone(), |emacs, (packages, directory)| {
            emacs.with_source(packages, directory)
        });
    let dependencies = context
        .config
        .get(&format!("{upper}_DEPENDENCY_DIRS"))
        .unwrap_or_default();

    let host = test_host(context)?;
    let mut batch = emacs.batch(installed);
    for directory in dependencies.split(':').filter(|dir| !dir.is_empty()) {
        batch = batch.directory(directory);
    }
    context.run(
        batch
            .env("TRAMP_RPC_TEST_HOST", host.host())
            .env(
                "TRAMP_RPC_TEST_SERVER",
                format!("{}/{SERVER}", host.remote()),
            )
            .eval("(setq load-prefer-newer t)")
            .eval(host.uploaded_form(SERVER))
            .load(format!("test/tramp-rpc-{name}-tests.el"))
            .eval(format!(
                "(let* ((selector (or (getenv \"TRAMP_RPC_{upper}_TEST_SELECTOR\") \
                                      \"^tramp-rpc-{name}-test-\")) \
                        (tests (ert-select-tests selector t))) \
                   (unless tests (error \"ERT selector %S selected zero tests\" selector)) \
                   (let ((stats (ert-run-tests-batch selector))) \
                     (kill-emacs \
                      (if (and (zerop (ert-stats-completed-unexpected stats)) \
                               (zerop (ert-stats-skipped stats))) \
                          0 1))))"
            )),
    )
}

enum AccessChecks {
    /// Compare with what native Emacs reports for the same files.
    Native,
    /// Also grant and mask real ACL entries for another user.
    PosixAcl,
}

fn access(context: &Context, checks: AccessChecks) -> Result<()> {
    let server = match context.config.path("TRAMP_RPC_ACCESS_TEST_SERVER") {
        Some(server) => server,
        None => context.server()?,
    };
    // The suite execs the server from fixtures it then makes unreadable;
    // give it a private copy.
    let sandbox = tempfile::Builder::new()
        .prefix("tramp-rpc-access.")
        .tempdir_in("/tmp")?;
    let copy = sandbox.path().join("tramp-rpc-server");
    std::fs::copy(&server, &copy)
        .with_context(|| format!("cannot copy the server {}", server.display()))?;

    let emacs = core(context)
        .env("TRAMP_RPC_ACCESS_TEST_SERVER", &copy)
        .load("test/run-access-tests.el");
    match checks {
        AccessChecks::Native => context.run(emacs),
        AccessChecks::PosixAcl => {
            for tool in ["unshare", "newuidmap", "newgidmap", "setpriv", "setfacl"] {
                ensure!(on_path(tool), "the ACL checks need `{tool}`");
            }
            // Namespace UID/GID 0 is the caller and 1 a subordinate ID.  Keep
            // CHOWN/FOWNER for the fixtures but drop both DAC bypasses from
            // the bounding set, so neither Emacs nor the server regains them.
            let emacs = Command::from(emacs.env("TRAMP_RPC_ACCESS_TEST_ACL", "1"));
            let mut command = Command::new("unshare");
            command
                .args(["--map-auto", "--map-root-user", "setpriv"])
                .arg("--bounding-set=-dac_override,-dac_read_search")
                .arg(emacs.get_program())
                .args(emacs.get_args());
            for (key, value) in emacs.get_envs() {
                if let Some(value) = value {
                    command.env(key, value);
                }
            }
            context.run(command)
        }
    }
}

fn on_path(program: &str) -> bool {
    std::env::var_os("PATH")
        .is_some_and(|path| std::env::split_paths(&path).any(|dir| dir.join(program).is_file()))
}
