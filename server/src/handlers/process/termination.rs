// SPDX-License-Identifier: GPL-3.0-or-later

//! Why a managed process is signalled.

/// A signal a client asked to forward, other than SIGKILL.
#[derive(Clone, Copy)]
pub(super) struct Forwarded(i32);

/// Why a managed process is signalled, which decides how far the call goes.
#[derive(Clone, Copy)]
pub(super) enum Termination {
    /// Forward a client's signal.  The process may survive it, so its entry
    /// and unread output stay.
    Signal(Forwarded),
    /// A client's SIGKILL: the process dies and its unread output is dropped.
    Kill,
    /// Give the process up, as closing a PTY does: SIGKILL, then wait for
    /// the whole group to go.
    Close,
    /// The connection is gone: SIGTERM, then SIGKILL what is left of the group.
    Cleanup,
}

impl Termination {
    /// A client's request to send SIGNAL.
    pub(super) fn forward(signal: i32) -> Self {
        if signal == libc::SIGKILL {
            Self::Kill
        } else {
            Self::Signal(Forwarded(signal))
        }
    }

    pub(super) fn signal(self) -> i32 {
        match self {
            Self::Signal(Forwarded(signal)) => signal,
            Self::Kill | Self::Close => libc::SIGKILL,
            Self::Cleanup => libc::SIGTERM,
        }
    }

    /// Whether the process group is killed if it outlives the signal.
    pub(super) fn escalates(self) -> bool {
        matches!(self, Self::Close | Self::Cleanup)
    }

    /// Whether the process is given up along with its unread output.  A
    /// process that is already gone then counts as torn down, not as missing.
    pub(super) fn is_teardown(self) -> bool {
        !matches!(self, Self::Signal(_))
    }
}
