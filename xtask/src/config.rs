// SPDX-License-Identifier: GPL-3.0-or-later

//! Local test settings: `.config.local` overlaid by the environment.

use std::collections::BTreeMap;
use std::env;
use std::path::{Path, PathBuf};
use std::process::Command;

/// Settings from `.config.local` that the environment does not already set.
///
/// The file holds `KEY=value` lines, optionally prefixed with `export` and
/// optionally quoted; anything else in it is ignored.
pub struct Config {
    local: BTreeMap<String, String>,
}

impl Config {
    pub fn load(root: &Path) -> Self {
        let text = std::fs::read_to_string(root.join(".config.local")).unwrap_or_default();
        let home = env::var("HOME").ok();
        Self::parse(&text, home.as_deref(), |key| env::var_os(key).is_some())
    }

    fn parse(text: &str, home: Option<&str>, in_environment: impl Fn(&str) -> bool) -> Self {
        let local = text
            .lines()
            .filter_map(parse_assignment)
            .filter(|(key, _)| !in_environment(key))
            .map(|(key, value)| (key.to_owned(), expand_home(value, home)))
            .collect();
        Self { local }
    }

    pub fn get(&self, key: &str) -> Option<String> {
        env::var(key)
            .ok()
            .or_else(|| self.local.get(key).cloned())
            .filter(|value| !value.is_empty())
    }

    pub fn path(&self, key: &str) -> Option<PathBuf> {
        let home = env::var("HOME").ok();
        self.get(key)
            .map(|value| PathBuf::from(expand_home(&value, home.as_deref())))
    }

    /// Pass the file's settings on to a child, which reads them as
    /// environment.  What the step set on COMMAND itself stays.
    pub fn export(&self, command: &mut Command) {
        let chosen: Vec<_> = command.get_envs().map(|(key, _)| key.to_owned()).collect();
        let inherited = self
            .local
            .iter()
            .filter(|(key, _)| !chosen.iter().any(|set| set == key.as_str()));
        command.envs(inherited);
    }
}

fn parse_assignment(line: &str) -> Option<(&str, &str)> {
    let line = line.trim();
    let line = line.strip_prefix("export ").unwrap_or(line).trim_start();
    let (key, value) = line.split_once('=')?;
    let is_name = !key.is_empty()
        && !key.starts_with(|c: char| c.is_ascii_digit())
        && key.chars().all(|c| c.is_ascii_alphanumeric() || c == '_');
    if !is_name {
        return None;
    }
    let value = value.trim();
    let unquoted = ['"', '\''].into_iter().find_map(|quote| {
        value
            .strip_prefix(quote)
            .and_then(|rest| rest.strip_suffix(quote))
    });
    Some((key, unquoted.unwrap_or(value)))
}

fn expand_home(value: &str, home: Option<&str>) -> String {
    match (value.strip_prefix('~'), home) {
        (Some(""), Some(home)) => home.to_owned(),
        (Some(rest), Some(home)) if rest.starts_with('/') => format!("{home}{rest}"),
        _ => value.to_owned(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn file_settings_yield_to_what_a_step_sets() {
        let config = Config::parse("SERVER=/original\nHOST=lab\n", None, |_| false);
        let mut command = Command::new("true");
        command.env("SERVER", "/sandbox/copy");
        config.export(&mut command);
        let mut exported: Vec<_> = command
            .get_envs()
            .map(|(key, value)| (key.to_str().unwrap(), value.unwrap().to_str().unwrap()))
            .collect();
        exported.sort();
        assert_eq!(exported, [("HOST", "lab"), ("SERVER", "/sandbox/copy")]);
    }

    #[test]
    fn file_settings_yield_to_the_environment() {
        let config = Config::parse(
            "# hosts\n\
             export TRAMP_RPC_TEST_HOST=lab\n\
             TRAMP_SOURCE=\"~/src/tramp\"\n\
             MSGPACK_SOURCE='/opt/msg pack'\n\
             The remote runs Linux; use the rpc method.\n",
            Some("/home/me"),
            |key| key == "TRAMP_RPC_TEST_HOST",
        );
        let local: Vec<_> = config
            .local
            .iter()
            .map(|(key, value)| (key.as_str(), value.as_str()))
            .collect();
        assert_eq!(
            local,
            [
                ("MSGPACK_SOURCE", "/opt/msg pack"),
                ("TRAMP_SOURCE", "/home/me/src/tramp"),
            ]
        );
    }
}
