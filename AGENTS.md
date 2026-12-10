# TRAMP RPC

for details about the project see @README.org, @doc/DEVELOPMENT.org, @doc/RPC_METHODS.org, and @doc/TECHNICAL_COMPARISON.org
When adding, removing, or changing RPC methods or their params in `server/src/`, update `server/src/docgen.rs` and regenerate `doc/RPC_METHODS.org` with `UPDATE_RPC_DOCS=1 cargo test rpc_methods_doc_is_up_to_date`.

# Backwards compatibility
Elisp code needs to match the respective rust server. There is no backwards compatibility.

# Building the Rust server
The script to build the rust server is located at: scripts/build-all.sh

If building for a target other than linux, refer to that script for options.

# Config settings

The settings for this setup are located in `.config.local`

@.config.local

This can include:

- remote target
- remote OS
- default tramp method
- tramp source code directory
- msgpack package path
- any other relevant instructions or information

# Testing updates

NEVER use emacsclient, unless the user specifically request this to reload the configuration.
That will interfere with the users configuration

Always use `emacs -Q --batch --eval <lisp commands>`

Always test changes to the code.  `cargo xtask verify`, run from the repository root, is what CI runs; `cargo xtask verify --help` lists every step.

- Before pushing: `cargo xtask verify fast` (rustfmt, Clippy, version consistency, Rust tests, byte-compilation with warnings as errors, mock ERT suite).
- No SSH needed: `cargo xtask verify full` adds linting, autoloads, multi-hop, and the suites against a local server process.
- Over SSH: `TRAMP_RPC_TEST_HOST=<host> cargo xtask verify remote` and `cargo xtask chaos`.

The SSH steps keep the server in a temporary directory on the host and use their own ControlMaster sockets, so they do not interfere with existing sessions.  `remote`, `stress-remote` and `upstream` let Emacs deploy the server there as it would for a user, so build one for the host first with `scripts/build-all.sh`; they fail if there is none newer than the sources.  The other steps rebuild the server themselves.  When testing a server by hand, do the same: copy it to a temporary location and set `tramp-rpc-deploy-remote-directory` to that path.

## Test quality

- Test observable behavior and regressions, not source text, generated-file
  spelling, or the existence of definitions exercised by other tests.
- For shell builders, execute the command against temporary local files and
  assert outputs, exit status, and filesystem effects instead of command text.
- Keep mocks at external boundaries.  Do not duplicate the implementation in
  the expected result or add prerequisite skips for dependencies already required
  by the suite.  Keep skips for genuinely optional platform capabilities.

## Benchmark Example

running "file-exists" and "file-read" benchmarks with rpc
```sh
  emacs -Q --batch -l benchmark/benchmark.el \
    --eval '(add-to-list (quote load-path) "/path/to/msgpack")' \
    --eval '(add-to-list (quote load-path) (expand-file-name "lisp" default-directory))' \
    --eval '(require (quote tramp-rpc))' \
    --eval '(setq tramp-rpc-benchmark-host "remote-host")' \
    --eval '(tramp-rpc-benchmark-run-subset (quote ("file-exists" "file-read")) (quote ("rpc")))'
```

# Before pushing Elisp changes

The project byte-compiles with `byte-compile-error-on-warn`, so a missing `declare-function` for a cross-module call fails `cargo xtask verify byte-compile`.

When adding a function in one module (e.g. `tramp-rpc.el`) and calling it from another (e.g. `tramp-rpc-process.el`), add a `declare-function` in the calling module. See the existing declarations at the top of each file for the pattern.
