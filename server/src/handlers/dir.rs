// SPDX-License-Identifier: GPL-3.0-or-later

//! Directory operations
//!
//! Optimized to use:
//! - `d_type` from readdir to get file type without extra syscalls
//! - `fstatat` with directory fd for efficient attribute collection
//! - Synchronous blocking task to avoid per-entry async overhead

use crate::protocol::{DirEntry, FileAttributes, FileType, RpcError, from_value};
use rmpv::Value;
use rustix::fs::{AtFlags, Mode, OFlags, Stat};
use serde::Deserialize;
use std::os::fd::{AsFd, BorrowedFd, OwnedFd};
use std::os::unix::ffi::OsStrExt;
use std::path::{Path, PathBuf};
use tokio::fs;

use super::HandlerResult;
use super::file::{bytes_to_path, file_type_from_metadata_ft, map_io_error};

use crate::protocol::path_or_bytes;

/// Upper bound on one `dir.list` payload.  The response is checked against the
/// frame limit only after it is fully serialized, so an unbounded entry list
/// could allocate far more than the transport can send.  Failing at a
/// deterministic byte budget keeps the peak bounded and reports a clear error
/// instead of an opaque oversized-frame rejection.
const MAX_DIR_LISTING_BYTES: usize = 64 * 1024 * 1024;
/// Per-entry accounting overhead.  Attribute maps dominate the payload; names
/// and link targets are added separately.
const DIR_ENTRY_BUDGET_BYTES: usize = 256;
/// Overhead for a completion listing, whose entries carry only a name and a
/// type.  Using the attribute estimate here would reject large flat
/// directories whose real payload is far smaller than the budget.
const DIR_ENTRY_BUDGET_BYTES_NO_ATTRS: usize = 32;

/// Extract time and mode fields from `stat` in a cross-platform way
/// Returns (atime, mtime, ctime, mode)
/// - On Linux: st_mode is u32; time fields are i32 on 32-bit, i64 on 64-bit
/// - On macOS and FreeBSD: st_mode is u16, time fields are i64
#[inline]
fn stat_time_to_i64<T: Into<i64>>(time: T) -> i64 {
    time.into()
}

#[inline]
fn extract_stat_fields(stat_buf: &Stat) -> (i64, i64, i64, u32) {
    #[cfg(any(target_os = "macos", target_os = "freebsd"))]
    let mode = stat_buf.st_mode as u32;
    #[cfg(not(any(target_os = "macos", target_os = "freebsd")))]
    let mode = stat_buf.st_mode;

    (
        stat_time_to_i64(stat_buf.st_atime),
        stat_time_to_i64(stat_buf.st_mtime),
        stat_time_to_i64(stat_buf.st_ctime),
        mode,
    )
}

/// Get FileAttributes using fstatat relative to directory fd.
/// When `resolve_names` is false, `uname`/`gname` are left as None so the
/// caller can batch-resolve distinct uid/gids once per listing instead of
/// once per entry (critical under NSS outage: each miss can cost ~2s).
fn get_file_attributes_at(
    dir_fd: BorrowedFd<'_>,
    name: &[u8],
    follow_symlinks: bool,
) -> Option<FileAttributes> {
    get_file_attributes_at_inner(dir_fd, name, follow_symlinks, true)
}

fn get_file_attributes_at_raw(
    dir_fd: BorrowedFd<'_>,
    name: &[u8],
    follow_symlinks: bool,
) -> Option<FileAttributes> {
    get_file_attributes_at_inner(dir_fd, name, follow_symlinks, false)
}

fn get_file_attributes_at_inner(
    dir_fd: BorrowedFd<'_>,
    name: &[u8],
    follow_symlinks: bool,
    resolve_names: bool,
) -> Option<FileAttributes> {
    let flags = if follow_symlinks {
        AtFlags::empty()
    } else {
        AtFlags::SYMLINK_NOFOLLOW
    };

    // rustix accepts raw path bytes and rejects embedded NULs itself.
    let stat_buf = rustix::fs::statat(dir_fd, name, flags).ok()?;

    // Determine file type from stat mode
    let file_type = match rustix::fs::FileType::from_raw_mode(stat_buf.st_mode as _) {
        rustix::fs::FileType::RegularFile => FileType::File,
        rustix::fs::FileType::Directory => FileType::Directory,
        rustix::fs::FileType::Symlink => FileType::Symlink,
        rustix::fs::FileType::CharacterDevice => FileType::CharDevice,
        rustix::fs::FileType::BlockDevice => FileType::BlockDevice,
        rustix::fs::FileType::Fifo => FileType::Fifo,
        rustix::fs::FileType::Socket => FileType::Socket,
        rustix::fs::FileType::Unknown => FileType::Unknown,
    };

    // Get link target if symlink
    let link_target = if file_type == FileType::Symlink {
        if name == b"." || name == b".." {
            // For . and .., we need the full path for readlink
            None
        } else {
            // Use readlinkat with the dir fd
            rustix::fs::readlinkat(dir_fd, name, Vec::new())
                .ok()
                .map(std::ffi::CString::into_bytes)
        }
    } else {
        None
    };

    let uid = stat_buf.st_uid;
    let gid = stat_buf.st_gid;
    let (atime, mtime, ctime, mode) = extract_stat_fields(&stat_buf);
    // Batch path (resolve_names=false) defers NSS so the listing can resolve
    // each distinct uid/gid once instead of once per entry.
    let (uname, gname) = if resolve_names {
        (
            super::file::get_user_name(uid),
            super::file::get_group_name(gid),
        )
    } else {
        (None, None)
    };

    Some(FileAttributes {
        file_type,
        nlinks: stat_buf.st_nlink as u64,
        uid,
        gid,
        uname,
        gname,
        atime,
        mtime,
        ctime,
        size: stat_buf.st_size as u64,
        mode,
        inode: stat_buf.st_ino as u64,
        dev: stat_buf.st_dev as u64,
        link_target,
        executable: None,
    })
}

/// List directory contents using optimized synchronous I/O with d_type and fstatat
pub async fn list(params: Value) -> HandlerResult {
    #[derive(Deserialize)]
    struct Params {
        #[serde(with = "path_or_bytes")]
        path: Vec<u8>,
        /// Include file attributes for each entry
        #[serde(default)]
        include_attrs: bool,
        /// Include hidden files (starting with .)
        #[serde(default = "default_true")]
        include_hidden: bool,
    }

    fn default_true() -> bool {
        true
    }

    let params: Params = from_value(params).map_err(|e| RpcError::invalid_params(e.to_string()))?;

    let path = bytes_to_path(&params.path).await?;
    let path_str = path.to_string_lossy().into_owned();
    let include_attrs = params.include_attrs;
    let include_hidden = params.include_hidden;

    // Do all I/O in a single blocking task for efficiency
    let results = tokio::task::spawn_blocking(move || {
        list_dir_sync(&path, include_attrs, include_hidden, MAX_DIR_LISTING_BYTES)
    })
    .await
    .map_err(|e| RpcError::internal_error(format!("Task join error: {e}")))?
    .map_err(|e| map_io_error(e, &path_str))?;

    // Convert to array of map values with named fields
    let values: Vec<Value> = results.iter().map(|e| e.to_value()).collect();
    Ok(Value::Array(values))
}

/// Synchronous directory listing with d_type and fstatat optimizations.
///
/// BUDGET_BYTES bounds the accounted payload so a directory with millions of
/// entries cannot allocate unbounded memory before the frame-size check.
fn list_dir_sync(
    path: &Path,
    include_attrs: bool,
    include_hidden: bool,
    budget_bytes: usize,
) -> Result<Vec<DirEntry>, std::io::Error> {
    // Open directory fd for fstatat.  The `OwnedFd` closes it on all exit paths.
    let dir_handle: Option<OwnedFd> = if include_attrs {
        Some(rustix::fs::open(
            path,
            OFlags::RDONLY | OFlags::DIRECTORY | OFlags::CLOEXEC,
            Mode::empty(),
        )?)
    } else {
        None
    };
    let dir_fd = dir_handle.as_ref().map(AsFd::as_fd);

    let mut results: Vec<DirEntry> = Vec::new();
    let mut budget_used: usize = 0;

    // Add . and .. entries
    if include_hidden {
        results.push(DirEntry {
            name: b".".to_vec(),
            file_type: FileType::Directory,
            attrs: dir_fd.and_then(|fd| get_file_attributes_at(fd, b".", true)),
        });

        results.push(DirEntry {
            name: b"..".to_vec(),
            file_type: FileType::Directory,
            attrs: dir_fd.and_then(|fd| get_file_attributes_at(fd, b"..", true)),
        });
    }

    // Use std::fs::read_dir which exposes d_type on Linux via DirEntry::file_type()
    let read_dir = std::fs::read_dir(path)?;

    for entry_result in read_dir {
        let entry = entry_result?;
        let name_bytes = entry.file_name().as_bytes().to_vec();

        // Skip hidden files if not requested
        let is_hidden = name_bytes.first() == Some(&b'.');
        if !include_hidden && is_hidden {
            continue;
        }

        // Get file type - std::fs::DirEntry::file_type() uses d_type on Linux
        // (no extra syscall needed unless d_type is DT_UNKNOWN)
        let mut file_type = match entry.file_type() {
            Ok(ft) => file_type_from_metadata_ft(&ft),
            Err(_) => FileType::Unknown,
        };

        // For completion paths (include_attrs=false), treat symlinks to
        // directories as directories
        if !include_attrs
            && file_type == FileType::Symlink
            && std::fs::metadata(entry.path()).is_ok_and(|m| m.is_dir())
        {
            file_type = FileType::Directory;
        }

        let attrs = if include_attrs {
            // Use lstat (follow_symlinks=false) so symlinks show as symlinks
            // with their link_target resolved, matching Emacs expectations.
            // Defer NSS: resolve each distinct uid/gid once below instead of
            // once per entry, so an LDAP outage costs per-id, not per-entry.
            dir_fd.and_then(|fd| get_file_attributes_at_raw(fd, &name_bytes, false))
        } else {
            None
        };

        let per_entry_bytes = if include_attrs {
            DIR_ENTRY_BUDGET_BYTES
        } else {
            DIR_ENTRY_BUDGET_BYTES_NO_ATTRS
        };
        budget_used += per_entry_bytes
            + name_bytes.len()
            + attrs
                .as_ref()
                .and_then(|attrs| attrs.link_target.as_ref())
                .map_or(0, Vec::len);
        if budget_used > budget_bytes {
            return Err(std::io::Error::other(format!(
                "Directory listing for {} exceeds {budget_bytes} bytes",
                path.display()
            )));
        }

        results.push(DirEntry {
            name: name_bytes,
            file_type,
            attrs,
        });
    }

    // Batch-resolve NSS names for distinct ids only.  With the transient
    // negative cache in file.rs, an outage yields at most one ~2s miss per
    // distinct id per TTL window, not one per directory entry.
    if include_attrs {
        use std::collections::{HashMap, HashSet};
        let mut uids = HashSet::new();
        let mut gids = HashSet::new();
        for entry in &results {
            if let Some(attrs) = entry.attrs.as_ref() {
                uids.insert(attrs.uid);
                gids.insert(attrs.gid);
            }
        }
        let unames: HashMap<u32, Option<String>> = uids
            .into_iter()
            .map(|uid| (uid, super::file::get_user_name(uid)))
            .collect();
        let gnames: HashMap<u32, Option<String>> = gids
            .into_iter()
            .map(|gid| (gid, super::file::get_group_name(gid)))
            .collect();
        for entry in &mut results {
            if let Some(attrs) = entry.attrs.as_mut() {
                attrs.uname = unames.get(&attrs.uid).cloned().flatten();
                attrs.gname = gnames.get(&attrs.gid).cloned().flatten();
            }
        }
    }

    // Sort by name
    results.sort_by(|a, b| a.name.cmp(&b.name));

    Ok(results)
}

/// Return the directory components that do not exist yet, from top to bottom.
fn missing_directory_chain(path: &Path) -> Vec<PathBuf> {
    let mut missing = Vec::new();
    let mut current = Some(path);

    while let Some(component) = current {
        if component.exists() {
            break;
        }
        missing.push(component.to_path_buf());
        current = component.parent();
    }

    missing.reverse();
    missing
}

/// Create a directory
pub async fn create(params: Value) -> HandlerResult {
    #[derive(Deserialize)]
    struct Params {
        #[serde(with = "path_or_bytes")]
        path: Vec<u8>,
        /// Create parent directories if they don't exist
        #[serde(default)]
        parents: bool,
        /// Directory mode (permissions)
        #[serde(default = "default_mode")]
        mode: u32,
    }

    fn default_mode() -> u32 {
        0o755
    }

    let params: Params = from_value(params).map_err(|e| RpcError::invalid_params(e.to_string()))?;

    let path = bytes_to_path(&params.path).await?;
    let path_str = path.to_string_lossy().into_owned();

    let created_paths = if params.parents {
        missing_directory_chain(&path)
    } else {
        vec![path.clone()]
    };

    let result = if params.parents {
        fs::create_dir_all(&path).await
    } else {
        fs::create_dir(&path).await
    };

    result.map_err(|e| map_io_error(e, &path_str))?;

    // Set permissions only on directories created by this request.  This keeps
    // the previous RPC behavior for new parent components while avoiding chmod
    // side effects when `make-directory DIR t' is called for an existing dir.
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let perms = std::fs::Permissions::from_mode(params.mode);
        for created_path in &created_paths {
            fs::set_permissions(created_path, perms.clone())
                .await
                .map_err(|e| map_io_error(e, &created_path.to_string_lossy()))?;
        }
    }

    // Return whether this call created PATH.  Existing clients ignored the old
    // unconditional `true'; the Lisp handler now uses false to preserve the
    // `make-directory DIR t' return value when DIR already exists.
    Ok(Value::Boolean(!created_paths.is_empty()))
}

/// Remove a directory
pub async fn remove(params: Value) -> HandlerResult {
    #[derive(Deserialize)]
    struct Params {
        #[serde(with = "path_or_bytes")]
        path: Vec<u8>,
        /// Remove recursively
        #[serde(default)]
        recursive: bool,
    }

    let params: Params = from_value(params).map_err(|e| RpcError::invalid_params(e.to_string()))?;

    let path = bytes_to_path(&params.path).await?;
    let path_str = path.to_string_lossy().into_owned();

    let result = if params.recursive {
        fs::remove_dir_all(&path).await
    } else {
        fs::remove_dir(&path).await
    };

    result.map_err(|e| map_io_error(e, &path_str))?;

    Ok(Value::Boolean(true))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn listing_over_budget_is_rejected_instead_of_allocated() {
        let tmp = tempfile::tempdir().expect("create tempdir");
        for index in 0..8 {
            std::fs::write(tmp.path().join(format!("entry-{index}")), b"x").unwrap();
        }

        let error = list_dir_sync(tmp.path(), false, true, 64)
            .expect_err("a tiny budget must stop the listing");
        assert!(
            error.to_string().contains("exceeds 64 bytes"),
            "unexpected error: {error}"
        );

        let listed = list_dir_sync(tmp.path(), false, true, 64 * 1024)
            .expect("a normal budget lists the directory");
        assert!(listed.len() >= 8);
    }
}
