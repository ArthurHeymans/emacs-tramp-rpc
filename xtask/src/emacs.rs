// SPDX-License-Identifier: GPL-3.0-or-later

//! Batch Emacs invocations with one rule for finding TRAMP and msgpack.

use std::ffi::{OsStr, OsString};
use std::path::{Path, PathBuf};
use std::process::Command;

use anyhow::{Result, bail};

use crate::config::Config;

/// How a batch Emacs finds packages that were not given as source directories.
#[derive(Clone, Copy)]
pub enum Installed {
    /// Activate them, as `package-initialize` does in a user's Emacs.
    Activate,
    /// Put them on `load-path` without loading their autoloads, so a missing
    /// `require` in the code under test cannot hide behind them.
    LoadPathOnly,
    /// Use only the selected sources and what Emacs bundles.
    Ignore,
}

/// A source directory selected instead of the installed packages it provides.
#[derive(Clone)]
struct Source {
    packages: &'static [&'static str],
    directory: PathBuf,
}

#[derive(Clone)]
pub struct Emacs {
    program: OsString,
    lisp: PathBuf,
    sources: Vec<Source>,
}

impl Emacs {
    pub fn new(root: &Path, config: &Config) -> Result<Self> {
        let mut sources = Vec::new();
        if let Some(source) = config.path("TRAMP_SOURCE") {
            sources.push(Source {
                packages: &["tramp"],
                directory: tramp_library_directory(&source, "TRAMP_SOURCE")?,
            });
        }
        if let Some(source) = config.path("MSGPACK_SOURCE") {
            if !source.join("msgpack.el").is_file() {
                bail!(
                    "MSGPACK_SOURCE does not contain msgpack.el: {}",
                    source.display()
                );
            }
            sources.push(Source {
                packages: &["msgpack"],
                directory: source,
            });
        }
        Ok(Self {
            program: std::env::var_os("EMACS").unwrap_or_else(|| "emacs".into()),
            lisp: root.join("lisp"),
            sources,
        })
    }

    /// Use DIRECTORY for PACKAGES instead of their installed copies.
    pub fn with_source(&self, packages: &'static [&'static str], directory: PathBuf) -> Self {
        let mut emacs = self.clone();
        emacs.sources.retain(|source| source.packages != packages);
        emacs.sources.push(Source {
            packages,
            directory,
        });
        emacs
    }

    /// The dependencies every suite needs: installed packages are only
    /// consulted for whichever of TRAMP and msgpack has no source directory.
    pub fn core(&self) -> Installed {
        let selected = |package| {
            self.sources
                .iter()
                .any(|source| source.packages.contains(&package))
        };
        if selected("tramp") && selected("msgpack") {
            Installed::Ignore
        } else {
            Installed::Activate
        }
    }

    /// `emacs -Q --batch` with the dependency sources and `lisp/` on `load-path`.
    pub fn batch(&self, installed: Installed) -> Batch {
        let mut command = Command::new(&self.program);
        command.args(["-Q", "--batch"]);
        let mut batch = Batch { command };
        for source in &self.sources {
            batch = batch.directory(&source.directory);
        }
        batch = batch.directory(&self.lisp);
        // A selected source must not be shadowed by an installed package of
        // the same name, nor have that package's autoloads loaded over it.
        // The same goes for an installed tramp-rpc and this checkout.
        let selected = self
            .sources
            .iter()
            .flat_map(|source| source.packages)
            .copied()
            .chain(["tramp-rpc"])
            .collect::<Vec<_>>();
        match installed {
            Installed::Ignore => batch,
            Installed::Activate => {
                let disabled = selected
                    .iter()
                    .map(|package| format!("({package} nil) "))
                    .collect::<String>();
                // A package-quickstart file activates what it recorded,
                // whatever `package-load-list' says; name one that cannot exist.
                batch.eval(format!(
                    "(progn (require 'package) \
                       (setq package-load-list '({disabled}all) \
                             package-quickstart-file \"/dev/null/none\") \
                       (package-initialize))"
                ))
            }
            Installed::LoadPathOnly => batch.eval(format!(
                "(progn (require 'package) \
                   (package-load-all-descriptors) \
                   (dolist (entry package-alist) \
                     (unless (memq (car entry) '({})) \
                       (push (package-desc-dir (cadr entry)) load-path))))",
                selected.join(" ")
            )),
        }
    }
}

/// The directory holding tramp.el in SOURCE, a checkout or a flat package.
pub fn tramp_library_directory(source: &Path, variable: &str) -> Result<PathBuf> {
    let has_library = |directory: &Path| {
        ["tramp.el", "tramp.elc", "tramp.el.gz"]
            .iter()
            .any(|name| directory.join(name).is_file())
    };
    let checkout = source.join("lisp");
    if has_library(&checkout) {
        Ok(checkout)
    } else if has_library(source) {
        Ok(source.to_owned())
    } else {
        bail!(
            "{variable} does not contain lisp/tramp.el or tramp.el: {}",
            source.display()
        )
    }
}

/// One batch Emacs command under construction.
pub struct Batch {
    command: Command,
}

impl Batch {
    pub fn directory(mut self, directory: impl AsRef<OsStr>) -> Self {
        self.command.arg("-L").arg(directory);
        self
    }

    pub fn eval(mut self, form: impl AsRef<OsStr>) -> Self {
        self.command.arg("--eval").arg(form);
        self
    }

    pub fn load(mut self, file: impl AsRef<OsStr>) -> Self {
        self.command.arg("-l").arg(file);
        self
    }

    pub fn args<I, S>(mut self, args: I) -> Self
    where
        I: IntoIterator<Item = S>,
        S: AsRef<OsStr>,
    {
        self.command.args(args);
        self
    }

    pub fn env(mut self, key: &str, value: impl AsRef<OsStr>) -> Self {
        self.command.env(key, value);
        self
    }
}

impl From<Batch> for Command {
    fn from(batch: Batch) -> Self {
        batch.command
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;

    /// A fake installed package whose library and autoloads hold LIBRARY
    /// and AUTOLOADS.
    fn install(elpa: &Path, name: &str, library: &str, autoloads: &str) {
        let directory = elpa.join(format!("{name}-1.0"));
        fs::create_dir_all(&directory).unwrap();
        for (file, contents) in [
            (
                format!("{name}-pkg.el"),
                &*format!("(define-package \"{name}\" \"1.0\" \"Test package\" nil)"),
            ),
            (format!("{name}.el"), library),
            (
                // As generated autoloads do, before the package's own forms.
                format!("{name}-autoloads.el"),
                &*format!(
                    "(add-to-list 'load-path \
                       (directory-file-name (file-name-directory load-file-name)))\n\
                     {autoloads}"
                ),
            ),
        ] {
            fs::write(directory.join(file), contents).unwrap();
        }
    }

    /// An installed TRAMP must neither shadow nor load its autoloads over the
    /// selected checkout, while other installed dependencies stay reachable.
    #[test]
    fn selected_source_wins_over_the_installed_package() {
        let home = tempfile::tempdir().unwrap();
        let elpa = home.path().join(".emacs.d/elpa");
        install(
            &elpa,
            "tramp",
            "(error \"installed TRAMP loaded\")",
            "(error \"installed TRAMP autoloads ran\")",
        );
        install(&elpa, "msgpack", "(provide 'msgpack)", "");
        install(
            &elpa,
            "tramp-rpc",
            "(error \"installed tramp-rpc loaded\")",
            "(error \"installed tramp-rpc autoloads ran\")",
        );
        fs::write(
            home.path().join(".emacs.d/package-quickstart.el"),
            format!(
                "(push {:?} load-path)",
                elpa.join("tramp-1.0").to_str().unwrap()
            ),
        )
        .unwrap();
        let checkout = home.path().join("tramp/lisp");
        fs::create_dir_all(&checkout).unwrap();
        fs::write(checkout.join("tramp.el"), "(provide 'tramp)").unwrap();

        let root = home.path().join("project");
        fs::create_dir_all(root.join("lisp")).unwrap();
        fs::write(root.join("lisp/tramp-rpc.el"), "(provide 'tramp-rpc)").unwrap();
        let config = Config::load(&root);
        let emacs = Emacs::new(&root, &config)
            .unwrap()
            .with_source(&["tramp"], checkout);

        for installed in [Installed::Activate, Installed::LoadPathOnly] {
            let mut command = Command::from(
                emacs
                    .batch(installed)
                    .eval("(mapc #'require '(tramp msgpack tramp-rpc))"),
            );
            command
                .env("HOME", home.path())
                .env_remove("XDG_CONFIG_HOME")
                .env_remove("EMACSLOADPATH");
            let output = command.output().unwrap();
            assert!(
                output.status.success(),
                "{}",
                String::from_utf8_lossy(&output.stderr)
            );
        }
    }
}
