;;; tramp-rpc-transport.el --- RPC transport layer for TRAMP-RPC -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Arthur Heymans <arthur@aheymans.xyz>

;; Author: Arthur Heymans <arthur@aheymans.xyz>
;; Assisted-by: various LLMs
;; Keywords: comm, processes

;; This file is part of tramp-rpc.

;; tramp-rpc is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; This file owns everything needed to reach a remote RPC server and talk
;; to it, independent of any TRAMP file operation:
;; - Hop-chain analysis, including sudo-via-RPC privilege elevation
;; - SSH ControlMaster and multi-hop (ProxyJump) setup, authentication
;;   through `tramp-process-actions', and server process startup
;; - Connection generations: lookup, replacement, and cleanup
;; - The RPC call primitives: synchronous calls, batches, pipelines and
;;   asynchronous calls with callbacks
;;
;; The effective environment handed to remote processes (PATH, login
;; shell, direnv) lives in tramp-rpc-environment.el, on top of these
;; call primitives.
;;
;; Every other tramp-rpc module builds on this one.  It must not depend
;; on the file handlers in tramp-rpc.el; the few callbacks it needs from
;; higher layers are declared below.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'tramp)
(require 'tramp-sh)
(require 'tramp-rpc-protocol)
(require 'tramp-rpc-connection)
(require 'tramp-rpc-hops)
(require 'tramp-rpc-deploy)

;; Emitted inside the autoload form in tramp-rpc.el.
(defvar tramp-rpc-method)
(declare-function tramp-rpc--sudo-file-name-p "tramp-rpc")
(declare-function tramp-rpc-deploy-plan "tramp-rpc-deploy" (vec &optional explicit force))
(declare-function tramp-rpc-protocol-batch-params "tramp-rpc-protocol" (requests))
(declare-function tramp-rpc--persist-pinned-binary "tramp-rpc-process" (vec))

;; ============================================================================
;; Hooks into higher layers
;; ============================================================================

;; The transport does not know about caches, relays, watches or file
;; notifications.  Higher modules register on these hooks at load time; the
;; order in which tramp-rpc.el requires them fixes the call order.

(defvar tramp-rpc-connection-invalidate-functions nil
  "Functions called with VEC when VEC's connection state must be forgotten.
Run before a new generation becomes visible and when a generation is
retired, so caches keyed by the TRAMP connection spelling can be dropped.
These are cache-only invalidators: they must not open, replace or remove
connections.  Reconnecting client callbacks run after invalidation and
transport cleanup.  Each invalidator is isolated from errors and quits.")

(defvar tramp-rpc-transport-terminate-functions nil
  "Functions called with VEC, PROCESS and CONNECTION before a transport dies.
The transport PROCESS is still live and CONNECTION is its generation, so
functions may still send final RPCs through it, for example to kill
remote children.")

(defvar tramp-rpc-transport-cleanup-functions nil
  "Functions called with VEC and PROCESS once a transport generation is dead.
No RPC can be sent any more; functions remove local state tied to PROCESS.")

(defvar tramp-rpc-notification-functions nil
  "Functions called with PROCESS, METHOD and PARAMS for server notifications.
METHOD is the notification name, for example \"fs.events\", and PARAMS its
decoded parameters.  Notifications nobody handles are discarded.")

(defvar tramp-rpc-connection-established-functions nil
  "Functions called with VEC and CONNECTION once a new transport is ready.
CONNECTION has passed its system.info handshake and accepts RPCs.  Errors
are logged and do not fail the connection.")

(defvar tramp-rpc-controlmaster-shared-functions nil
  "Predicates called with (SOCKET-PATH) when checking ControlMaster sharing.
Return non-nil when a live consumer outside `tramp-rpc--connections' (such as
a direct SSH PTY) is using SOCKET-PATH.")

(define-error 'tramp-rpc-server-unavailable
  "TRAMP-RPC server binary is unavailable" 'remote-file-error)

(define-error 'tramp-rpc-incompatible-server
  "TRAMP-RPC server protocol is incompatible" 'remote-file-error)

(define-error 'tramp-rpc-server-busy
  "TRAMP-RPC server rejected the request before running it" 'remote-file-error)

(defconst tramp-rpc--server-busy-retry-delay 0.02
  "Seconds to wait before resending a request the server rejected as busy.")

(defcustom tramp-rpc-call-timeout 30
  "Maximum seconds to wait for a synchronous RPC call to complete.
The value must be a positive number."
  :type 'number
  :group 'tramp-rpc)

(defcustom tramp-rpc-poll-interval 0.1
  "Seconds between synchronous RPC response polls.
The value must be a positive number."
  :type 'number
  :group 'tramp-rpc)

(defun tramp-rpc--configured-call-timeout ()
  "Return the validated synchronous RPC call timeout."
  (unless (and (numberp tramp-rpc-call-timeout)
               (> tramp-rpc-call-timeout 0))
    (user-error "`tramp-rpc-call-timeout' must be a positive number"))
  tramp-rpc-call-timeout)

(defun tramp-rpc--configured-poll-interval ()
  "Return the validated synchronous RPC poll interval."
  (unless (and (numberp tramp-rpc-poll-interval)
               (> tramp-rpc-poll-interval 0))
    (user-error "`tramp-rpc-poll-interval' must be a positive number"))
  tramp-rpc-poll-interval)

(defcustom tramp-rpc-use-controlmaster t
  "Whether to use SSH ControlMaster for connection sharing.
When enabled, multiple connections to the same host share a single
SSH connection, significantly reducing connection overhead.

The control socket is stored in `tramp-rpc-controlmaster-path'."
  :type 'boolean
  :group 'tramp-rpc)

(defcustom tramp-rpc-controlmaster-path "~/.ssh/tramp-rpc/%C"
  "Path template for SSH ControlMaster socket.
Use SSH escape sequences: %r=remote user, %h=host, %p=port, %C=connection hash.
The %C token (available in OpenSSH 6.7+) creates a unique hash from
%l%h%p%r (local host, remote host, port, user), avoiding path length issues.
For older OpenSSH versions, use: ~/.ssh/tramp-rpc-%r@%h:%p
The directory must exist and be writable."
  :type 'string
  :group 'tramp-rpc)

(defvar tramp-rpc--owned-controlmasters (make-hash-table :test 'equal)
  "Map owned ControlMaster socket paths to (PROCESS . INODE) pairs.
PROCESS is the establishing SSH process (may be dead when `ControlPersist'
backgrounds the master).  INODE is the inode number of the socket file at the
time it was created, used to distinguish this socket instance from a
replacement created at the same path by another Emacs process.")

(defcustom tramp-rpc-controlmaster-persist "no"
  "How long to keep ControlMaster connections alive via SSH `ControlPersist'.
The default \"no\" keeps the dedicated ControlMaster running in the foreground
as an Emacs child process for the lifetime of the session, matching upstream
TRAMP.  Forking a persistent background master (an integer number of seconds
or \"yes\") causes OpenSSH's session-leader process to exit its local PTY,
which sends SIGHUP to any `ProxyJump'/`ProxyCommand' child and terminates the
master; only use a background persist value on direct, non-proxied hosts."
  :type '(choice (const :tag "Foreground (recommended)" "no")
                 (integer :tag "Seconds")
                 (const :tag "Indefinitely" "yes"))
  :group 'tramp-rpc)

(defcustom tramp-rpc-ssh-options nil
  "Additional SSH options to pass when connecting.
This is a list of strings, each of which is passed as an SSH -o option.
For example, to disable strict host key checking:
  (setq tramp-rpc-ssh-options \\='(\"StrictHostKeyChecking=no\"
                                 \"UserKnownHostsFile=/dev/null\"))

Note: The following options are always passed by default:
  - BatchMode=yes (for RPC connection; ControlMaster handles auth first)
  - ControlMaster/ControlPath/ControlPersist (if `tramp-rpc-use-controlmaster')
  - `tramp-rpc--default-ssh-options' (StrictHostKeyChecking and keepalives)

SSH uses the first value given for an option, so these options override
`tramp-rpc--default-ssh-options' (such as StrictHostKeyChecking,
ServerAliveInterval, and ConnectTimeout)."
  :type '(repeat string)
  :group 'tramp-rpc)

(defconst tramp-rpc--default-ssh-options
  '("StrictHostKeyChecking=accept-new"
    "ServerAliveInterval=30"
    "ServerAliveCountMax=3"
    "ConnectTimeout=10")
  "SSH options passed after `tramp-rpc-ssh-options'.
OpenSSH uses the first value specified for any option, so placing these
defaults after `tramp-rpc-ssh-options' allows user overrides (such as
\"StrictHostKeyChecking=no\" or \"ServerAliveInterval=0\") to take effect.
Server-pushed process notifications generate no traffic while remote
processes are idle, so keepalives stop firewalls and NAT routers from
silently discarding the connection, and detect a dead connection.
ConnectTimeout bounds the TCP connect and the SSH handshake: right after
a network change, packets to the host can vanish without an error, and
an unbounded connection attempt would block Emacs until it is quit.")

(defun tramp-rpc--ssh-option-args ()
  "Return the -o arguments for user and default SSH options."
  (mapcan (lambda (opt) (list "-o" opt))
          (append tramp-rpc-ssh-options tramp-rpc--default-ssh-options)))

(defcustom tramp-rpc-persist-processes nil
  "When non-nil, remote pipe processes survive a lost connection.
The server then runs as a daemon on the remote host.  When the SSH session
dies unexpectedly (sleep, network change), pipe processes keep running and
their output is buffered remotely.  On the next connection to the host the
local process objects are reattached and the missed output is delivered.

PTY processes and explicit disconnects (`tramp-cleanup-connection') still
terminate remote processes.  Exiting Emacs shuts the daemons down.

Takes effect for new connections."
  :type 'boolean
  :group 'tramp-rpc)

(defcustom tramp-rpc-persist-idle-timeout (* 7 24 3600)
  "Seconds a remote daemon with running processes waits for Emacs.
After this long without a connection the daemon terminates its processes
and exits.  A daemon without processes exits after ten minutes."
  :type 'integer
  :group 'tramp-rpc)

(defcustom tramp-rpc-persist-reconnect-delays '(5 15 30 60)
  "Delays in seconds between automatic reconnection attempts.
After a connection with suspended processes is lost, tramp-rpc probes the
host in the background and reconnects once it answers.  The last delay
repeats.  Hosts that need a password are not reconnected automatically;
any access to the host or to a suspended process reconnects them."
  :type '(repeat number)
  :group 'tramp-rpc)

(defcustom tramp-rpc-persist-session-directory
  (locate-user-emacs-file "tramp-rpc-sessions/")
  "Directory recording which Emacs uses which daemon session ID.
Each file is named after a session ID and holds the PID and host of the
Emacs that uses it.  A new Emacs takes over the ID of an Emacs that is no
longer running, so on the next connection to a host it reaches the daemons
the previous Emacs left behind: their unreachable processes are terminated,
and daemons of an older server build are shut down."
  :type 'directory
  :group 'tramp-rpc)

(defvar tramp-rpc--session-uuid nil
  "Identifier of this Emacs session, or nil until first needed.
Each Emacs session talks to its own remote daemons.  See
`tramp-rpc-persist-session-directory'.")

(defvar tramp-rpc--local-host-id nil
  "Cached stable identifier for this local machine, or nil until first needed.")

(defun tramp-rpc--read-trimmed-file (file)
  "Return the trimmed contents of FILE, or nil if unreadable or empty."
  (condition-case nil
      (when (file-readable-p file)
        (let ((text (string-trim
                     (with-temp-buffer
                       (insert-file-contents file)
                       (buffer-string)))))
          (and (not (string-empty-p text)) text)))
    (file-error nil)))

(defun tramp-rpc--compute-local-host-id ()
  "Return a stable, whitespace-free identifier for this local machine.
Unlike the function `system-name', this does not change on macOS when DHCP
or VPN changes the hostname.  Falls back to the function `system-name'."
  (let* ((default-directory (expand-file-name "~/"))
         (raw
          (or
           ;; Linux / systemd / D-Bus machine-id.
           (tramp-rpc--read-trimmed-file "/etc/machine-id")
           (tramp-rpc--read-trimmed-file "/var/lib/dbus/machine-id")
           ;; BSD hostid.
           (tramp-rpc--read-trimmed-file "/etc/hostid")
           ;; macOS hardware platform UUID (stable across DHCP/VPN).
           (when (eq system-type 'darwin)
             (condition-case nil
                 (with-temp-buffer
                   (when (eql 0 (call-process "ioreg" nil t nil
                                              "-rd1" "-c" "IOPlatformExpertDevice"))
                     (goto-char (point-min))
                     (when (re-search-forward "\"IOPlatformUUID\"[[:space:]]*=[[:space:]]*\"\\([^\"]+\\)\"" nil t)
                       (match-string 1))))
               (error nil)))
           (system-name))))
    (replace-regexp-in-string "[ \t\n\r]+" "_" raw)))

(defun tramp-rpc--local-host-id ()
  "Return a cached stable identifier for this local machine."
  (or tramp-rpc--local-host-id
      (setq tramp-rpc--local-host-id (tramp-rpc--compute-local-host-id))))

(defun tramp-rpc--session-owner-live-p (owner)
  "Return non-nil when OWNER, a \"PID HOST\" string, may still run.
An owner on another host cannot be checked and counts as live."
  (pcase (split-string owner " " t "[ \t\n]+")
    (`(,pid ,host)
     (or (not (equal host (tramp-rpc--local-host-id)))
         (let ((comm (alist-get 'comm (process-attributes (string-to-number pid)))))
           (and comm (string-match-p "emacs" (downcase comm))))))
    (_ nil)))

(defun tramp-rpc--create-session-file (file owner)
  "Create FILE holding OWNER.  Return nil when FILE already exists."
  (condition-case nil
      (progn (write-region owner nil file nil 'silent nil 'excl) t)
    (file-already-exists nil)))

(defun tramp-rpc--take-over-session (file owner)
  "Make OWNER the owner of session FILE when its owner is gone.
Return the session ID, or nil when FILE is in use or another Emacs took
it over first."
  (when-let* ((previous (condition-case nil
                            (with-temp-buffer
                              (insert-file-contents file)
                              (buffer-string))
                          (file-missing nil)))
              ((not (tramp-rpc--session-owner-live-p previous)))
              (claim (format "%s.%d" file (emacs-pid))))
    ;; Renaming is atomic: of several Emacsen taking over FILE at once only
    ;; one moves it away.  Re-read CLAIM after the rename to guard against
    ;; another Emacs finishing its rename+recreate before our rename ran.
    (when (condition-case nil
              (progn (rename-file file claim) t)
            ((file-missing file-already-exists) nil))
      (let ((claimed (condition-case nil
                         (with-temp-buffer
                           (insert-file-contents claim)
                           (buffer-string))
                       (file-missing nil))))
        (if (equal claimed previous)
            (progn
              (delete-file claim)
              (and (tramp-rpc--create-session-file file owner)
                   (file-name-nondirectory file)))
          ;; Another Emacs replaced FILE with a new owner before our rename;
          ;; restore it if nobody else recreated FILE yet.
          (condition-case nil
              (rename-file claim file)
            ((file-missing file-already-exists)
             (ignore-errors (delete-file claim))))
          nil)))))

(defun tramp-rpc--claim-session-uuid ()
  "Return a session ID for this Emacs, reusing one of an exited Emacs."
  ;; The first claim usually happens while connecting from a remote buffer;
  ;; `process-attributes' would then ask that host about a local PID.
  (let ((default-directory (expand-file-name "~/"))
        (dir (file-name-as-directory tramp-rpc-persist-session-directory))
        (owner (format "%d %s\n" (emacs-pid) (tramp-rpc--local-host-id))))
    (condition-case err
        (progn
          (make-directory dir t)
          (or (seq-some (lambda (file) (tramp-rpc--take-over-session file owner))
                        (directory-files dir t "\\`[0-9a-f]\\{12\\}\\'"))
              (let (uuid)
                (while (not (tramp-rpc--create-session-file
                             (expand-file-name
                              (setq uuid (format "%06x%06x" (random #x1000000)
                                                 (random #x1000000)))
                              dir)
                             owner)))
                uuid)))
      (file-error
       (message "tramp-rpc: cannot record session in %s: %s"
                dir (error-message-string err))
       (format "%06x%06x" (random #x1000000) (random #x1000000))))))

(defun tramp-rpc--session-uuid ()
  "Return the session ID of this Emacs, claiming one on first use."
  (or tramp-rpc--session-uuid
      (setq tramp-rpc--session-uuid (tramp-rpc--claim-session-uuid))))

(defun tramp-rpc--short-hash (object)
  "Return a 6-character hash of OBJECT's printed representation."
  (substring (secure-hash 'sha256 (prin1-to-string object)) 0 6))

(defun tramp-rpc--persist-session-prefix (vec)
  "Return the prefix shared by the daemon session IDs of VEC in this Emacs."
  (format "%s-%s-"
          (tramp-rpc--session-uuid)
          (tramp-rpc--short-hash (tramp-rpc--connection-key vec))))

(defun tramp-rpc--persist-session-id (vec binary-path)
  "Return the daemon session ID for VEC served by BINARY-PATH.
A different server build or protocol revision gets a different daemon, so
a redeployed or in-place upgraded binary never talks to a daemon speaking
an older protocol.  The ID is kept short because it ends up in a Unix
socket path."
  (concat (tramp-rpc--persist-session-prefix vec)
          (tramp-rpc--short-hash (cons binary-path tramp-rpc-protocol-revision))))

(defun tramp-rpc--persist-server-args (vec binary-path)
  "Return extra server arguments for VEC's BINARY-PATH, or nil."
  (when tramp-rpc-persist-processes
    (list "--connect" (tramp-rpc--persist-session-id vec binary-path)
          "--idle-timeout"
          (number-to-string (max 1 (truncate tramp-rpc-persist-idle-timeout))))))

(defun tramp-rpc--persistent-transport-p (process)
  "Return non-nil when transport PROCESS talks to a persistent daemon."
  (and (processp process) (process-get process :tramp-rpc-persistent)))

(defcustom tramp-rpc-ssh-args nil
  "Raw SSH arguments to pass when connecting.
This is a list of strings that are passed directly to SSH.
For example: \\='(\"-v\" \"-F\" \"/path/to/config\")

Unlike `tramp-rpc-ssh-options' which adds -o options, this allows
passing any SSH command-line arguments."
  :type '(repeat string)
  :group 'tramp-rpc)

(defcustom tramp-rpc-use-direct-ssh-pty t
  "Whether to use direct SSH connections for PTY processes.
When non-nil, interactive terminal processes (`vterm', `shell-mode',
`term-mode') use a direct SSH connection with `-t` for the PTY.  This provides
much lower latency than the RPC-based PTY.  The SSH connection reuses the
existing ControlMaster socket, so authentication is already handled.

Note: `signal-process' on direct SSH PTY sends signal to the local SSH
process, which may not propagate to the remote process in all cases."
  :type 'boolean
  :group 'tramp-rpc)


;; ============================================================================
;; Connection management
;; ============================================================================

(defvar tramp-rpc--connections (make-hash-table :test 'equal)
  "Hash table mapping normalized connection keys to `tramp-rpc-connection'.
Keys include target method/user/host/port plus the effective route (explicit
or hidden TRAMP ad-hoc proxy hops).")

(defvar tramp-rpc--connection-lifecycle-mutexes (make-hash-table :test 'equal)
  "Mutexes serializing connection replacement and ControlMaster teardown.")

(defconst tramp-rpc--daemon-shutdown-timeout 3
  "Seconds to wait for a daemon to acknowledge `daemon.shutdown'.")

(defun tramp-rpc--shutdown-daemon (vec connection)
  "Ask the daemon behind CONNECTION for VEC to stop its processes and exit."
  (let ((tramp-rpc-call-timeout tramp-rpc--daemon-shutdown-timeout))
    (condition-case err
        (tramp-rpc--call vec "daemon.shutdown" nil connection)
      ((error quit)
       (tramp-rpc--debug "daemon.shutdown failed for %s: %S"
                         (tramp-file-name-host vec) err)))))

(defun tramp-rpc--shutdown-all-daemons ()
  "Shut down the daemons of all live persistent connections.
Run from `kill-emacs-hook': once Emacs exits nothing can reattach to the
remote processes, so they must not run until the idle timeout."
  (let (live)
    (maphash (lambda (_key conn)
               (let ((process (tramp-rpc-connection-process conn)))
                 (when (and (process-live-p process)
                            (tramp-rpc--persistent-transport-p process))
                   (push conn live))))
             tramp-rpc--connections)
    ;; Send all shutdown requests asynchronously first, then wait up to one
    ;; shared timeout window so N half-dead hosts do not block for 3*N seconds.
    (when live
      (let ((pending (length live))
            (deadline (+ (float-time) tramp-rpc--daemon-shutdown-timeout)))
        (dolist (conn live)
          (condition-case err
              (tramp-rpc--call-async
               (tramp-rpc-connection-vec conn) "daemon.shutdown" nil
               (lambda (_resp) (cl-decf pending))
               conn)
            ((error quit)
             (cl-decf pending)
             (tramp-rpc--debug "daemon.shutdown failed for %s: %S"
                               (tramp-file-name-host
                                (tramp-rpc-connection-vec conn))
                               err))))
        (while (and (> pending 0) (< (float-time) deadline))
          (accept-process-output nil 0.05))))))

(add-hook 'kill-emacs-hook #'tramp-rpc--shutdown-all-daemons)

;; `tramp-rpc--managed-processes' is defined in tramp-rpc-process.el (loaded
;; via require below).  Per-request state (pending IDs, buffered responses,
;; async callbacks) lives on each `tramp-rpc-connection' generation; see
;; tramp-rpc-connection.el.

(defvar tramp-rpc--process-timer-recorder nil
  "Function called for process timers created during a suspended RPC wait.
Called with the new timer and a predicate reporting whether that timer
is still its process's current timer.")

;; tramp-rpc--process-write-queues is defined in tramp-rpc-process.el

(defconst tramp-rpc--generic-route-connection-properties
  '("uname" "uid-integer" "uid-string" "gid-integer" "gid-string" "~")
  "Generic TRAMP properties populated by tramp-rpc that depend on the route.
Home-directory properties named ~USER are route-sensitive as well.")

(defconst tramp-rpc--system-info-property "tramp-rpc-system-info"
  "TRAMP connection property storing the cached system.info response.")

(defconst tramp-rpc--owned-route-connection-properties
  `("rpc-signal-strings"
    " rpc-acl-enabled" " rpc-selinux-enabled" ,tramp-rpc--system-info-property)
  "Project-specific route-aware TRAMP connection properties.")

(defvar tramp-rpc--route-property-access nil
  "Non-nil while accessing an explicitly route-qualified TRAMP property.")

(defun tramp-rpc--generic-route-connection-property-p (vec property)
  "Return non-nil when PROPERTY on VEC needs route-aware TRAMP storage."
  (and (tramp-file-name-p vec)
       (or (string= (tramp-file-name-method vec) tramp-rpc-method)
           ;; The sudo predicate consults TRAMP method/connection metadata.
           ;; Suppress this advice during that probe to avoid recursive
           ;; property qualification.
           (let ((tramp-rpc--route-property-access t))
             (tramp-rpc--sudo-file-name-p vec)))
       (stringp property)
       (or (member property tramp-rpc--generic-route-connection-properties)
           (string-prefix-p "~" property))))

(defun tramp-rpc--compute-route-hash (key)
  "Return the SHA-1 hash string for connection KEY."
  (let ((print-length nil) (print-level nil) (print-circle nil))
    (secure-hash 'sha1 (prin1-to-string key))))

(defun tramp-rpc--route-hash (vec)
  "Return the SHA-1 route hash for VEC, reusing the live connection's cache."
  (or (when-let* ((conn (tramp-rpc--get-connection vec)))
        (tramp-rpc-connection-route-hash conn))
      (tramp-rpc--compute-route-hash (tramp-rpc--connection-key vec))))

(defun tramp-rpc--route-property-name (vec property)
  "Return PROPERTY qualified by VEC's complete RPC route."
  (format "%s:%s" property (tramp-rpc--route-hash vec)))

(defun tramp-rpc--route-generic-connection-property-advice
    (original vec property &rest args)
  "Call ORIGINAL with route-aware PROPERTY when VEC is an RPC target.
ARGS contains the remaining arguments of the advised TRAMP property function."
  (apply original vec
         (if (and (not tramp-rpc--route-property-access)
                  (tramp-rpc--generic-route-connection-property-p vec property))
             (tramp-rpc--route-property-name vec property)
           property)
         args))

(defmacro tramp-rpc--with-route-connection-property (vec property &rest body)
  "Evaluate BODY once and cache it under route-aware PROPERTY for VEC."
  (declare (indent 2) (debug t))
  (let ((cached-vec (make-symbol "vec"))
        (cached-property (make-symbol "property"))
        (missing (make-symbol "missing"))
        (value (make-symbol "value")))
    `(let* ((,cached-vec ,vec)
            (,cached-property ,property)
            (,missing (make-symbol "missing"))
            (,value (tramp-rpc--get-route-connection-property
                     ,cached-vec ,cached-property ,missing)))
       (if (eq ,value ,missing)
           (let ((,value (progn ,@body)))
             (tramp-rpc--set-route-connection-property
              ,cached-vec ,cached-property ,value)
             ,value)
         ,value))))

(defun tramp-rpc--get-route-connection-property (vec property default)
  "Return route-aware connection PROPERTY for VEC, or DEFAULT."
  (let ((tramp-rpc--route-property-access t))
    (tramp-get-connection-property
     vec (tramp-rpc--route-property-name vec property) default)))

(defun tramp-rpc--set-route-connection-property (vec property value)
  "Set route-aware connection PROPERTY for VEC to VALUE."
  (let ((tramp-rpc--route-property-access t))
    (tramp-set-connection-property
     vec (tramp-rpc--route-property-name vec property) value)))

(defun tramp-rpc--flush-route-connection-property (vec property)
  "Flush route-aware connection PROPERTY for VEC."
  (let ((tramp-rpc--route-property-access t))
    (tramp-flush-connection-property
     vec (tramp-rpc--route-property-name vec property))))

(defun tramp-rpc--flush-owned-route-connection-properties (vec &optional keep-host-identity)
  "Flush VEC's owned route properties and invalidate pending metadata probes.
With KEEP-HOST-IDENTITY, keep system.info and the properties it seeds so
`expand-file-name' on ~ paths keeps working while the transport is replaced."
  (when-let* ((connection (tramp-rpc--get-connection vec)))
    (cl-incf (tramp-rpc-connection-metadata-epoch connection))
    (unless keep-host-identity
      (setf (tramp-rpc-connection-system-info connection) nil)))
  (dolist (property (if keep-host-identity
                        (remove "tramp-rpc-system-info"
                                tramp-rpc--owned-route-connection-properties)
                      (append tramp-rpc--owned-route-connection-properties
                              tramp-rpc--generic-route-connection-properties
                              (when-let* ((user (tramp-file-name-user vec)))
                                (unless (string-empty-p user)
                                  (list (concat "~" user)))))))
    (tramp-rpc--flush-route-connection-property vec property)))

(defun tramp-rpc--process-directory (localname)
  "Return the remote working directory for processes started in LOCALNAME.
Unquote LOCALNAME, and map an empty one (as in \"/rpc:host:\") to \"~\":
like tramp-sh, it denotes the remote home directory, and the server
expands a leading \"~\" in process working directories."
  (let ((localname (file-name-unquote localname)))
    (if (string-empty-p localname) "~" localname)))

(defun tramp-rpc--connection-key-route-hop (hop-vec)
  "Return normalized route identity for HOP-VEC."
  (list (tramp-rpc--hop-component-string (tramp-file-name-method hop-vec))
        (tramp-rpc--hop-component-string (tramp-file-name-user hop-vec))
        (tramp-rpc--hop-component-string (tramp-file-name-domain hop-vec))
        (tramp-rpc--hop-component-string (tramp-file-name-host hop-vec))
        (or (tramp-rpc--port-to-string (tramp-file-name-port hop-vec)) "22")))

(defun tramp-rpc--connection-key (vec)
  "Generate a connection key for VEC.
Includes the effective hop chain, including hidden TRAMP ad-hoc proxy hops, so
that different multi-hop routes to the same host produce distinct connections.
Hidden and explicit rpc+sudo spellings for the same route share a key, while a
direct root rpc connection does not collide with sudo over an unprivileged rpc
hop."
  (list :method (tramp-rpc--hop-component-string (tramp-file-name-method vec))
        :host (tramp-rpc--hop-component-string (tramp-file-name-host vec))
        :user (tramp-rpc--hop-component-string (tramp-file-name-user vec))
        :port (or (tramp-rpc--port-to-string (tramp-file-name-port vec)) "22")
        :route (mapcar (lambda (hop)
                         (tramp-rpc--connection-key-route-hop (cdr hop)))
                       (tramp-rpc--hop-pairs vec))))

(defun tramp-rpc--get-connection (vec)
  "Get the RPC connection for VEC, or nil if not connected."
  (gethash (tramp-rpc--connection-key vec) tramp-rpc--connections))

(defun tramp-rpc--connection-lifecycle-mutex (vec)
  "Return the connection lifecycle mutex for VEC."
  (let ((key (tramp-rpc--connection-key vec)))
    (or (gethash key tramp-rpc--connection-lifecycle-mutexes)
        (puthash key (make-mutex "tramp-rpc connection lifecycle")
                 tramp-rpc--connection-lifecycle-mutexes))))

(defun tramp-rpc--run-connection-invalidators (vec)
  "Drop route-keyed caches for VEC without interrupting generation cleanup.
Invalidators must only clear their own caches; they must not reconnect."
  (run-hook-wrapped
   'tramp-rpc-connection-invalidate-functions
   (lambda (function vec)
     (condition-case err
         (funcall function vec)
       ((error quit)
        (tramp-rpc--debug "Connection invalidation %S failed: %S" function err)))
     nil)
   vec))

(defun tramp-rpc--set-connection (vec process buffer
                                      &optional stderr-buffer stderr-process)
  "Store the RPC connection for VEC.
Caches keyed only by the TRAMP connection spelling are invalidated before a
new generation is made visible.
PROCESS is the RPC transport process.
BUFFER receives the RPC response stream.
STDERR-BUFFER receives the transport's standard error output.
STDERR-PROCESS is the exact pipe process feeding STDERR-BUFFER, or nil."
  (tramp-rpc--run-connection-invalidators vec)
  (let* ((key (tramp-rpc--connection-key vec))
         (connection
          (tramp-rpc--make-connection
           :process process :buffer buffer
           :stderr-buffer stderr-buffer
           :stderr-process stderr-process
           :vec vec :route-hash (tramp-rpc--compute-route-hash key))))
    ;; Retain the exact generation and vector on its transport so late cleanup
    ;; cannot accidentally route RPCs through a replacement connection.
    (tramp-rpc--attach-connection connection)
    (puthash key connection tramp-rpc--connections)))

(defun tramp-rpc--remove-connection (vec &optional process keep-host-identity)
  "Remove VEC's connection, optionally only when PROCESS is current.
Generation-local environment state leaves with its connection object.
With KEEP-HOST-IDENTITY, system.info and what it seeds stay cached while
the transport is replaced."
  (let* ((key (tramp-rpc--connection-key vec))
         (current (gethash key tramp-rpc--connections)))
    (when (and current
               (or (null process) (eq process (tramp-rpc-connection-process current))))
      (remhash key tramp-rpc--connections)
      (tramp-rpc--flush-owned-route-connection-properties vec keep-host-identity))))

(defun tramp-rpc--connection-error-response (vec event)
  "Return an RPC error response for a transport failure on VEC.
EVENT is the process event string."
  (list :error
        (list :code -32098
              :type 'remote-file-error
              :message (format "RPC transport closed for %s%s"
                               (tramp-file-name-host vec)
                               (if event (format " (%s)" (string-trim event)) "")))))

(defun tramp-rpc--track-pending-request (conn id)
  "Record synchronous request ID as pending on generation CONN."
  (puthash id 'pending (tramp-rpc-connection-pending-responses conn)))

(defun tramp-rpc--release-pending-requests (conn ids)
  "Untrack IDS on generation CONN and drop their buffered responses.
This is idempotent so it can run from every synchronous wait exit path."
  (let ((responses (tramp-rpc-connection-pending-responses conn)))
    (dolist (id ids)
      (remhash id responses))))

(defmacro tramp-rpc--with-pending-requests (spec &rest body)
  "Run BODY, releasing unresolved request IDS on every exit.
SPEC is (CONN IDS).  Abandoning a wait, including on user quit, leaves the
transport reusable: `tramp-rpc--connection-filter' discards replies whose ID
no longer has a waiter, so unrelated requests and processes on CONN survive
a quit.  Only an ambiguously framed write retires the generation; see
`tramp-rpc--send-request-frame'."
  (declare (indent 1) (debug t))
  (let ((conn (nth 0 spec))
        (ids (nth 1 spec)))
    `(unwind-protect
         (progn ,@body)
       (tramp-rpc--release-pending-requests ,conn ,ids))))

(defun tramp-rpc--send-request-frame (conn vec bytes event)
  "Write request frame BYTES to generation CONN for VEC.
EVENT describes the interrupted operation for transport diagnostics.
A user quit inside the write leaves frame delivery ambiguous, so the
generation is retired.  So does a throw out of the write, such as from
`while-no-input' or `with-timeout': otherwise the caller's request is
neither answered nor failed.  Quits before or after a complete write keep
the transport usable and must not disconnect its other users."
  ;; Only a throw leaves both flags unset.  A quit deferred until after a
  ;; complete write is caught by the outer handler and keeps the transport.
  (let (finished signaled)
    (unwind-protect
        (condition-case outer
            (progn
              (condition-case interrupted
                  (process-send-string (tramp-rpc-connection-process conn) bytes)
                (quit
                 (tramp-rpc--invalidate-interrupted-connection
                  (tramp-rpc-connection-process conn) vec event)
                 (signal (car interrupted) (cdr interrupted))))
              (setq finished t))
          (t
           (setq signaled t)
           (signal (car outer) (cdr outer))))
      (unless (or finished signaled)
        (tramp-rpc--invalidate-interrupted-connection
         (tramp-rpc-connection-process conn) vec event)))))

(defun tramp-rpc--claim-connection-generation (process vec event reason)
  "Claim PROCESS as a dead generation and detach it from VEC's connection table.
Marks the generation as being cleaned up and, when PROCESS is still the
current connection for VEC, removes it so a replacement can take over.
Returns the claimed `tramp-rpc-connection', or nil when PROCESS has no
generation or it was already claimed.
EVENT is the process event string.
REASON describes why the process ended."
  (when (processp process)
    (let* ((current-connection (tramp-rpc--get-connection vec))
           (current-p (or (null current-connection)
                          (eq process (tramp-rpc-connection-process
                                       current-connection))))
           (conn (or (tramp-rpc--process-connection process)
                     (and current-p current-connection))))
      (when (and conn (not (tramp-rpc-connection-cleanup-started conn)))
        (setf (tramp-rpc-connection-cleanup-started conn) t
              (tramp-rpc-connection-cleanup-reason conn) reason
              (tramp-rpc-connection-cleanup-event conn) event)
        ;; Detach the generation before any relay sentinel can reenter
        ;; connection lookup.  Explicit cleanup retains CONN locally for its
        ;; final kill RPCs.
        (when current-p
          (tramp-rpc--run-connection-invalidators vec)
          (tramp-rpc--remove-connection
           vec process
           (memq reason '(:transport-death :timeout :protocol-error))))
        conn))))

(defun tramp-rpc--kill-stderr-buffer (stderr-buffer &optional stderr-process)
  "Delete STDERR-PROCESS (if any) and kill STDERR-BUFFER.
When STDERR-PROCESS is non-nil, only that exact pipe process is deleted and
STDERR-BUFFER is only killed if no newer process owns it."
  (when (and (processp stderr-process) (process-live-p stderr-process))
    (delete-process stderr-process))
  (when (buffer-live-p stderr-buffer)
    (let ((buf-proc (get-buffer-process stderr-buffer))
          (kill-buffer-query-functions nil))
      (cond
       ((null stderr-process)
        (when (and (processp buf-proc) (process-live-p buf-proc))
          (delete-process buf-proc))
        (kill-buffer stderr-buffer))
       ((or (null buf-proc) (eq buf-proc stderr-process))
        (kill-buffer stderr-buffer))))))

(defun tramp-rpc--finish-connection-generation-cleanup
    (process vec event conn &optional remote-cleanup defer-callbacks)
  "Complete cleanup of claimed generation CONN whose transport is PROCESS.
VEC is the TRAMP vector CONN served.  REMOTE-CLEANUP requests termination
before local relay deletion when PROCESS is still live.  When
DEFER-CALLBACKS is non-nil, this returns (ERROR-RESPONSE . CALLBACKS)
instead of invoking the callbacks.  EVENT is the process event string."
  (let ((error-response (tramp-rpc--connection-error-response vec event))
        (callback-table (tramp-rpc-connection-async-callbacks conn))
        callbacks)
    ;; Kill acknowledgements must still be accepted by the live transport.
    ;; Mark it dead only after these captured-generation calls complete.
    ;; Teardown is best effort: the hooks issue synchronous RPCs, so a hook
    ;; error or user quit here must not leave the generation half-cleaned and
    ;; permanently unclaimable (`cleanup-started' was already set).
    (when (and remote-cleanup (process-live-p process))
      (condition-case hook-error
          (run-hook-with-args 'tramp-rpc-transport-terminate-functions
                              vec process conn)
        ((error quit)
         (tramp-rpc--debug "transport terminate hook failed: %S" hook-error)))
      ;; An explicit disconnect ends every remote process anyway; let the
      ;; daemon exit now instead of after its idle timeout.
      (when (tramp-rpc--persistent-transport-p process)
        (tramp-rpc--shutdown-daemon vec conn)))
    (setf (tramp-rpc-connection-transport-cleaned conn) t
          (tramp-rpc-connection-transport-dead conn) t)
    ;; Wake synchronous callers still awaiting replies after remote cleanup.
    ;; Already-buffered responses are preserved; pending entries receive the
    ;; injected transport error until their waiters consume them.
    (let ((responses (tramp-rpc-connection-pending-responses conn))
          pending-ids)
      (maphash (lambda (id value)
                 (when (eq value 'pending)
                   (push id pending-ids)))
               responses)
      (dolist (id pending-ids)
        (puthash id error-response responses)))
    ;; Detach callbacks before invoking them, so callback code cannot observe
    ;; or recreate a callback belonging to this dead generation.
    (maphash (lambda (_id callback) (push callback callbacks)) callback-table)
    (clrhash callback-table)
    ;; Cleanup functions keep local relays tracked through delete-process so
    ;; their wrapped sentinels can preserve the user's sentinel.  Remote
    ;; termination was completed above using the captured connection.  The
    ;; dead/cleaned flags and the transport deletion below must still run when
    ;; one hook fails, otherwise local relays leak for the session.
    (condition-case hook-error
        (run-hook-with-args 'tramp-rpc-transport-cleanup-functions vec process)
      ((error quit)
       (tramp-rpc--debug "transport cleanup hook failed: %S" hook-error)))
    (unless defer-callbacks
      (dolist (callback callbacks)
        (condition-case callback-error
            (funcall callback error-response)
          ((error quit)
           (tramp-rpc--debug "transport cleanup callback failed: %S"
                             callback-error)))))
    ;; Explicit disconnect owns transport deletion; unexpected death is
    ;; already dispatched by Emacs and this is harmlessly idempotent.
    (when (and remote-cleanup (process-live-p process))
      (delete-process process))
    ;; Kill this generation's dedicated RPC stdout and SSH stderr buffers once
    ;; retired, unless startup handshake error inspection still owns them.
    (unless (tramp-rpc-connection-starting conn)
      (when-let* ((main-buf (tramp-rpc-connection-buffer conn))
                  ((buffer-live-p main-buf)))
        (let ((buf-proc (get-buffer-process main-buf))
              (kill-buffer-query-functions nil))
          (when (or (null buf-proc) (eq buf-proc process))
            (kill-buffer main-buf))))
      ;; A successor started while this generation still held TRAMP's buffer
      ;; name, for example from a cleanup callback, got a private name.
      (tramp-rpc--adopt-tramp-buffer-name vec)
      (tramp-rpc--kill-stderr-buffer
       (tramp-rpc-connection-stderr-buffer conn)
       (tramp-rpc-connection-stderr-process conn)))
    (when defer-callbacks
      (cons error-response callbacks))))

(defun tramp-rpc--adopt-tramp-buffer-name (vec)
  "Give VEC's current transport buffer TRAMP's connection buffer name.
TRAMP finds a connection's process only through that name
\(`tramp-get-process', used for example by `unlock-file').  Nothing
happens while another buffer still has the name."
  (when-let* ((conn (tramp-rpc--get-connection vec))
              (buffer (tramp-rpc-connection-buffer conn))
              ((buffer-live-p buffer))
              (name (tramp-buffer-name vec))
              ((not (equal (buffer-name buffer) name)))
              ((not (get-buffer name))))
    (with-current-buffer buffer
      (rename-buffer name))))

(defun tramp-rpc--cleanup-connection-generation
    (process vec event reason &optional remote-cleanup defer-callbacks)
  "Clean up one PROCESS generation for VEC.
REASON and EVENT are retained on the generation and used for both explicit
disconnect and unexpected transport death.  REMOTE-CLEANUP requests
termination before local relay deletion when PROCESS is still live.  When
DEFER-CALLBACKS is non-nil, callback invocation is left to the caller and
this returns (ERROR-RESPONSE . CALLBACKS)."
  (when-let* ((conn (tramp-rpc--claim-connection-generation
                     process vec event reason)))
    (tramp-rpc--finish-connection-generation-cleanup
     process vec event conn remote-cleanup defer-callbacks)))

(defun tramp-rpc--connection-transport-death (process vec event)
  "Clean up unexpected death of PROCESS generation for VEC.
EVENT is the process event string."
  (tramp-rpc--cleanup-connection-generation
   process vec event :transport-death nil))

(defun tramp-rpc--install-connection-sentinel (process vec)
  "Install the transport sentinel on PROCESS for VEC's generation.
PROCESS must already be attached to its generation, which records that the
sentinel is in place so a second call cannot wrap it twice."
  (let ((conn (tramp-rpc--process-connection process)))
    (unless (tramp-rpc-connection-sentinel-installed conn)
      (setf (tramp-rpc-connection-sentinel-installed conn) t)
      (let ((sentinel (process-sentinel process)))
        (set-process-sentinel
         process
         (lambda (proc event)
           (when sentinel
             (funcall sentinel proc event))
           (when (memq (process-status proc) '(exit signal))
             (tramp-rpc--connection-transport-death proc vec event))))))))

(defvar tramp-rpc--connecting-keys nil
  "Connection keys this thread is currently establishing.
Bound dynamically around `tramp-rpc--connect', so each thread sees
only its own attempts.")

(defun tramp-rpc--ensure-connection (vec)
  "Ensure we have an active RPC connection to VEC.
Returns the connection plist.
When `non-essential' is non-nil and no live connection exists,
throws `non-essential' instead of opening a new connection.
This prevents background operations (timers, fontification,
completion) from blocking on unreachable hosts."
  (let ((conn (tramp-rpc--get-connection vec)))
    (if (and conn
             (process-live-p (tramp-rpc-connection-process conn))
             (buffer-live-p (tramp-rpc-connection-buffer conn)))
        conn
      (with-mutex (tramp-rpc--connection-lifecycle-mutex vec)
        ;; Another thread may have reconnected while this one waited.
        (setq conn (tramp-rpc--get-connection vec))
        (if (and conn
                 (process-live-p (tramp-rpc-connection-process conn))
                 (buffer-live-p (tramp-rpc-connection-buffer conn)))
            conn
          ;; Stale connection - remove it before reconnecting.
          (when conn
            (tramp-rpc--remove-connection vec))
          ;; During non-essential operations, don't open new connections.
          ;; This mirrors the (unless (tramp-connectable-p vec)
          ;; (throw 'non-essential 'non-essential)) pattern used by every
          ;; standard TRAMP backend in their maybe-open-connection functions.
          (unless (tramp-connectable-p vec)
            (throw 'non-essential 'non-essential))
          ;; The lifecycle mutex is recursive, so it does not stop this
          ;; thread from re-entering while it is still connecting to VEC.
          ;; That happens when a timer runs during the connection setup,
          ;; e.g. while TRAMP waits for ssh or deploy output.  A nested
          ;; attempt would reuse and tear down the outer attempt's auth
          ;; buffer, ControlMaster socket and deployment connection, so
          ;; refuse it the way TRAMP refuses reentrant use of a busy
          ;; connection.
          (let ((key (tramp-rpc--connection-key vec)))
            (when (member key tramp-rpc--connecting-keys)
              (tramp-error vec 'remote-file-error
                           "Forbidden reentrant call of Tramp")))
          ;; Need to establish connection.
          (let ((tramp-rpc--connecting-keys
                 (cons (tramp-rpc--connection-key vec)
                       tramp-rpc--connecting-keys)))
            (tramp-rpc--connect vec)))))))

(defun tramp-rpc--ensure-controlmaster-directory ()
  "Ensure the ControlMaster socket directory exists.
Creates the directory from `tramp-rpc-controlmaster-path' if needed."
  (when tramp-rpc-use-controlmaster
    (let* ((path (expand-file-name tramp-rpc-controlmaster-path))
           (dir (file-name-directory path)))
      (when (and dir (not (file-directory-p dir)))
        (make-directory dir t)
        ;; Set restrictive permissions for security
        (set-file-modes dir #o700)))))

;; ============================================================================
;;; Authentication via tramp-process-actions
;; ============================================================================

;; Reuse upstream TRAMP's `tramp-process-actions' state machine for all
;; interactive authentication (SSH passwords, sudo, host-key prompts,
;; OTP, security keys).  This gives us auth-source integration, password
;; caching, wrong-password detection, and locale-aware prompt matching
;; for free, instead of reimplementing with a custom regexp + loop.

(defvar tramp-rpc--controlmaster-socket-path nil
  "Dynamically bound socket path during ControlMaster establishment.
Used by `tramp-rpc--action-controlmaster-established'.")

(defconst tramp-rpc--controlmaster-idle-timeout 60
  "Seconds a ControlMaster attempt may go without output or progress.")

(defvar tramp-rpc--controlmaster-deadline nil
  "Time at which the current ControlMaster attempt is abandoned.
Pushed back whenever ssh prints something, so time spent answering a
password or host-key prompt does not count.")

(defvar tramp-rpc--controlmaster-output-size nil
  "Size of the ControlMaster process buffer when it was last checked.")

(defvar tramp-rpc--controlmaster-socket-grace-retries 50
  "Number of checks for a late ControlMaster socket after ssh exits.")

(defvar tramp-rpc--controlmaster-socket-grace-delay 0.02
  "Seconds between checks for a late ControlMaster socket.")

(defun tramp-rpc--action-controlmaster-established (proc _vec)
  "Succeed when the ControlMaster socket file appears, fail on process death.
The target socket path is read from the dynamic variable
`tramp-rpc--controlmaster-socket-path'.
PROC is the process being handled.
With ControlPersist, the ssh parent exits as soon as it forks the
persistent master into the background, and the socket can become visible a
few milliseconds after that exit.  Give a dead process a short grace period
for the socket to appear before declaring the attempt dead.

`tramp-process-actions' polls without a timeout, so Emacs never runs
timers inside it and its own TIMEOUT argument cannot fire.  This action
runs on every pass of that loop; it enforces the deadline itself and waits
briefly for output, without running timers, instead of spinning."
  (let ((size (buffer-size (process-buffer proc))))
    (unless (eql size tramp-rpc--controlmaster-output-size)
      (setq tramp-rpc--controlmaster-output-size size
            tramp-rpc--controlmaster-deadline
            (+ (float-time) tramp-rpc--controlmaster-idle-timeout))))
  (cond
   ((file-exists-p tramp-rpc--controlmaster-socket-path)
    (throw 'tramp-action 'ok))
   ((and (process-live-p proc)
         (> (float-time) tramp-rpc--controlmaster-deadline))
    (throw 'tramp-action 'timeout))
   ((not (process-live-p proc))
    (while (tramp-accept-process-output proc))
    (dotimes (_ tramp-rpc--controlmaster-socket-grace-retries)
      (when (file-exists-p tramp-rpc--controlmaster-socket-path)
        (throw 'tramp-action 'ok))
      (sleep-for tramp-rpc--controlmaster-socket-grace-delay))
    (throw 'tramp-action 'process-died))
   (t
    (unless (with-local-quit
              ;; An integer JUST-THIS-ONE keeps timers from running mid-connection.
              (accept-process-output proc 0.05 nil 1)
              t)
      (keyboard-quit))
    nil)))

(defconst tramp-rpc--controlmaster-actions
  '((tramp-password-prompt-regexp tramp-action-password)
    (tramp-wrong-passwd-regexp tramp-action-permission-denied)
    (tramp-yesno-prompt-regexp tramp-action-yesno)
    (tramp-yn-prompt-regexp tramp-action-yn)
    (tramp-process-alive-regexp tramp-rpc--action-controlmaster-established))
  "Actions for SSH ControlMaster establishment.
Handles password prompts, host-key verification, and detects the
ControlMaster socket file appearing as the success condition.")

;; ============================================================================
;;; Sudo password I/O and SSH command building
;; ============================================================================

(define-error 'tramp-rpc-sudo-auth-rejected
  "Sudo authentication was rejected" 'remote-file-error)

(define-error 'tramp-rpc-sudo-password-required
  "Sudo requires a password" 'remote-file-error)

(defun tramp-rpc--password-string (password)
  "Return PASSWORD as a string, unwrapping auth-source cache entries.
Some Emacs/auth-source combinations can hand `password-read' callers a
cached auth-source plist whose `:secret' is a function.  Normalize that
shape before passing the value to `sudo -S'."
  (while (and (listp password) (plist-member password :secret))
    (setq password (plist-get password :secret)))
  (while (functionp password)
    (setq password (funcall password))
    (while (and (listp password) (plist-member password :secret))
      (setq password (plist-get password :secret))))
  (unless (stringp password)
    (error "Sudo password is not a string: %S" password))
  password)

(defun tramp-rpc--sudo-read-password (vec ssh-user)
  "Read sudo password for SSH-USER on VEC using TRAMP auth machinery."
  (let* ((route (tramp-rpc--analyze-route vec))
         (host (tramp-rpc-route-host route))
         (port (tramp-rpc-route-ssh-port route))
         (buffer (generate-new-buffer " *tramp-rpc-sudo-password*"))
         (process (make-pipe-process
                   :name "tramp-rpc-sudo-password"
                   :buffer buffer
                   :noquery t)))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert "Password:"))
          (process-put process 'tramp-vector vec)
          (tramp-set-connection-property process "hop-vector" vec)
          (tramp-set-connection-property
           process "pw-vector"
           (make-tramp-file-name
            :method "sudo" :user ssh-user :host host :port port))
          (tramp-rpc--password-string
           (tramp-read-passwd
            process
            (format "Password for /sudo:%s%s: "
                    (if ssh-user (concat ssh-user "@") "") host))))
      (when (process-live-p process)
        (delete-process process))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(defun tramp-rpc--sudo-auth-rejected-p (stderr-buffer)
  "Return non-nil when STDERR-BUFFER confirms sudo authentication rejection."
  (when (buffer-live-p stderr-buffer)
    (with-current-buffer stderr-buffer
      (let ((case-fold-search t))
        (string-match-p
         (rx (or "sorry, try again"
                 (seq (+ digit) " incorrect password attempt")
                 "authentication failure"))
         (buffer-substring-no-properties (point-min) (point-max)))))))

(defun tramp-rpc--sudo-password-required-stderr-p (stderr-buffer)
  "Return non-nil when STDERR-BUFFER indicates `sudo -n' requires a password."
  (when (buffer-live-p stderr-buffer)
    (with-current-buffer stderr-buffer
      (let ((case-fold-search t))
        (string-match-p
         (rx (or "a password is required"
                 "password is required"))
         (buffer-substring-no-properties (point-min) (point-max)))))))

(defun tramp-rpc--clear-sudo-password (vec)
  "Clear the cached sudo password for VEC.
Called when sudo explicitly rejects a password so the next attempt prompts
for a fresh password instead of silently reusing the rejected one."
  (tramp-clear-passwd vec))

(defun tramp-rpc--ssh-controlpath-option (socket-path)
  "Format OpenSSH's ControlPath option for literal filesystem SOCKET-PATH.
Doubles `%' so OpenSSH never expands tokens left inside usernames or
unrecognized template sequences away from the path Emacs probes."
  (format "ControlPath=%s"
          (replace-regexp-in-string "%" "%%" socket-path t t)))

(defun tramp-rpc--controlmaster-socket-path (vec)
  "Return the ControlMaster socket path for VEC.
Expands SSH escape sequences in `tramp-rpc-controlmaster-path' in a single
pass.  Includes resolved hidden proxy hops and, for sudo-via-RPC paths,
uses the SSH user and excludes the sudo hop so the socket is shared with
the normal rpc connection."
  (let* ((route (tramp-rpc--analyze-route vec))
         (host (tramp-rpc-route-host route))
         ;; Only a socket key: an unnamed user stands for the local login
         ;; name, as for plain rpc paths, so both share one socket.
         (user (or (tramp-rpc-route-ssh-user route) (user-login-name)))
         (port (or (tramp-rpc-route-ssh-port route) "22"))
         ;; Use resolved proxy hops so hidden `tramp-default-proxies-alist'
         ;; routes do not collide while sudo shares its underlying rpc socket.
         (hop (tramp-rpc-route-proxy-hop-string route))
         (hash nil)
         (path (let ((case-fold-search nil))
                 (replace-regexp-in-string
                  "%[%hrpC]"
                  (lambda (match)
                    (pcase match
                      ("%%" "%")
                      ("%h" host)
                      ("%r" user)
                      ("%p" port)
                      ("%C" (or hash
                                (setq hash
                                      (md5 (format "%s%s%s%s%s"
                                                   (system-name) host port user
                                                   (or hop ""))))))
                      (_ match)))
                  tramp-rpc-controlmaster-path t t))))
    (expand-file-name path)))

(defun tramp-rpc--ssh-identity-args (user port proxyjump)
  "Return SSH -l/-p/-J arguments for USER, PORT, and PROXYJUMP.
Each of USER, PORT, and PROXYJUMP may be nil, in which case the
corresponding argument is omitted."
  (append (when user (list "-l" user))
          (when port (list "-p" port))
          (when proxyjump (list "-J" proxyjump))))

(cl-defun tramp-rpc--build-ssh-args
    (vec &key request-tty leading-options batch-mode controlmaster extra-args
         remote-command)
  "Build an SSH argv list (starting with \"ssh\") for VEC.
REQUEST-TTY, when eq to `no', places `-o RequestTTY=no' before user args so
ssh_config or `tramp-rpc-ssh-args' cannot force a remote PTY on a multiplexer
or binary pipe.  LEADING-OPTIONS are `-o' option strings placed there too,
so they take precedence over user options under OpenSSH's first-value-wins
rule.  BATCH-MODE, when non-nil, adds `-o BatchMode=yes'.
CONTROLMASTER may be nil, `master' (ControlMaster=yes), or `auto'
\(ControlMaster=auto).  EXTRA-ARGS are inserted right before the host.
REMOTE-COMMAND is a list of remote command tokens appended after the host."
  (let* ((route (tramp-rpc--analyze-route vec))
         (host (tramp-rpc-route-host route))
         (user (tramp-rpc-route-ssh-user route))
         (port (tramp-rpc-route-ssh-port route))
         (proxyjump (tramp-rpc-route-proxyjump route))
         (socket-path (when controlmaster
                        (tramp-rpc--controlmaster-socket-path vec))))
    (append
     (list "ssh")
     (when (eq request-tty 'no)
       (list "-o" "RequestTTY=no"))
     (mapcan (lambda (option) (list "-o" option)) leading-options)
     tramp-rpc-ssh-args
     (tramp-rpc--ssh-identity-args user port proxyjump)
     (when batch-mode
       (list "-o" "BatchMode=yes"))
     (when controlmaster
       (list "-o" (if (eq controlmaster 'master)
                      "ControlMaster=yes"
                    "ControlMaster=auto")
             "-o" (tramp-rpc--ssh-controlpath-option socket-path)
             "-o" (format "ControlPersist=%s"
                          tramp-rpc-controlmaster-persist)))
     ;; User `tramp-rpc-ssh-options' come before `tramp-rpc--default-ssh-options'
     ;; (including StrictHostKeyChecking=accept-new and keepalives) so user
     ;; options win under OpenSSH's first-value-wins rule.
     (tramp-rpc--ssh-option-args)
     extra-args
     (list host)
     remote-command)))

(defun tramp-rpc--ssh-config-user (vec)
  "Return the configured SSH user for VEC, or nil.
Runs \"ssh -G\", which evaluates the configuration without connecting."
  (let ((port (tramp-rpc--port-to-string (tramp-rpc--ssh-detail-port vec))))
    (with-temp-buffer
      (and (eq 0 (ignore-errors
                   (apply #'call-process "ssh" nil '(t nil) nil
                          (append tramp-rpc-ssh-args
                                  (tramp-rpc--ssh-option-args)
                                  (tramp-rpc--ssh-identity-args nil port nil)
                                  (list "-G" (tramp-file-name-host vec))))))
           (progn (goto-char (point-min))
                  (re-search-forward (rx bol "user " (group (+ nonl)) eol)
                                     nil t))
           (match-string 1)))))

(defun tramp-rpc--sudo-ssh-user (vec)
  "Return the SSH user whose sudo password VEC needs.
Use the explicit SSH user when present; otherwise, consult the SSH
configuration."
  (or (tramp-rpc--ssh-detail-user vec) (tramp-rpc--ssh-config-user vec)))

(defun tramp-rpc--controlmaster-check (vec &optional destination)
  "Run `ssh -O check' on VEC's ControlMaster socket and return its exit code.
Return nil when the socket does not exist.  DESTINATION is as for
`call-process'."
  (let* ((route (tramp-rpc--analyze-route vec))
         (socket-path (tramp-rpc--controlmaster-socket-path vec))
         (host (tramp-rpc-route-host route))
         (user (tramp-rpc-route-ssh-user route))
         (port (tramp-rpc-route-ssh-port route))
         (proxyjump (tramp-rpc-route-proxyjump route)))
    (and (file-exists-p socket-path)
         (apply #'call-process "ssh" nil destination nil
                (append
                 (tramp-rpc--ssh-identity-args user port proxyjump)
                 (list "-o" (tramp-rpc--ssh-controlpath-option socket-path)
                       "-O" "check"
                       host))))))

(defun tramp-rpc--controlmaster-active-p (vec)
  "Return non-nil if a ControlMaster connection is active for VEC."
  (eql (tramp-rpc--controlmaster-check vec) 0))

(defun tramp-rpc--controlmaster-master-pid (vec)
  "Return the PID of the ControlMaster answering on VEC's socket, or nil."
  (with-temp-buffer
    (and (eql (tramp-rpc--controlmaster-check vec t) 0)
         (progn (goto-char (point-min))
                (re-search-forward "(pid=\\([0-9]+\\))" nil t))
         (string-to-number (match-string 1)))))

(cl-defun tramp-rpc--establish-controlmaster (vec)
  "Establish a ControlMaster connection for VEC.
This creates an interactive SSH connection (without BatchMode) that can
prompt for passwords if needed, then keeps it running as a ControlMaster.
Subsequent BatchMode connections reuse this socket.
Returns non-nil on success."
  ;; Check if already connected
  (when (tramp-rpc--controlmaster-active-p vec)
    (tramp-rpc--debug "ControlMaster already active for %s" (tramp-file-name-host vec))
    (cl-return-from tramp-rpc--establish-controlmaster t))
  (tramp-rpc--ensure-controlmaster-directory)
  (let* ((route (tramp-rpc--analyze-route vec))
         (host (tramp-rpc-route-host route))
         (user (tramp-rpc-route-ssh-user route))
         (port (tramp-rpc-route-ssh-port route))
         (socket-path (tramp-rpc--controlmaster-socket-path vec))
         ;; Key auth buffer/process on the route hash so concurrent or distinct
         ;; routes to the same host (different users/ports/hops) do not collide.
         (route-tag (substring (tramp-rpc--route-hash vec) 0 12))
         (process-name (format "*tramp-rpc-auth %s %s*" host route-tag))
         (buffer (get-buffer-create (format " *tramp-rpc-auth %s %s*" host route-tag)))
         ;; Never let this master ask for a remote pseudo-terminal (`request-tty 'no'
         ;; places RequestTTY=no before user args, see #213).  NO BatchMode so
         ;; OpenSSH can prompt for passwords/host keys.
         (ssh-args (tramp-rpc--build-ssh-args
                    vec
                    :request-tty 'no
                    :batch-mode nil
                    :controlmaster 'master
                    :extra-args '("-N")))
         process)
    ;; Drop any lingering foreground ControlMaster process we previously owned
    ;; for this socket path before starting a replacement.
    (let* ((stale-entry (gethash socket-path tramp-rpc--owned-controlmasters))
           (stale-proc (and (consp stale-entry) (car stale-entry))))
      (when stale-entry
        (when (and (processp stale-proc) (process-live-p stale-proc))
          (delete-process stale-proc))
        (remhash socket-path tramp-rpc--owned-controlmasters)))
    ;; If the socket file exists but `tramp-rpc--controlmaster-active-p' did
    ;; not accept it, it is stale.  OpenSSH exits immediately when asked to
    ;; create a ControlMaster on top of a stale ControlPath, which later shows
    ;; up as a generic "Tramp failed to connect" during unrelated file ops.
    (when (file-exists-p socket-path)
      (delete-file socket-path))
    (with-current-buffer buffer
      (erase-buffer))
    (let (success)
      (unwind-protect
          (progn
            ;; Start SSH with a local PTY.  OpenSSH writes password and
            ;; passphrase prompts to, and reads the reply from, its
            ;; controlling terminal; `tramp-process-actions' matches those
            ;; prompts in the process buffer and answers via stdin, which
            ;; with a PTY is that same terminal.  Only the local side gets a
            ;; terminal; `RequestTTY=no' above keeps any remote tty request
            ;; out of the ControlMaster itself.
            (let ((process-connection-type t))
              (setq process (apply #'start-process process-name buffer ssh-args)))
            (set-process-query-on-exit-flag process nil)
            (set-process-sentinel process #'ignore)
            ;; Set up process properties for tramp-process-actions /
            ;; tramp-read-passwd.  pw-vector tells auth-source where to look
            ;; up credentials.
            (process-put process 'tramp-vector vec)
            (tramp-set-connection-property process "hop-vector" vec)
            (tramp-set-connection-property
             process "pw-vector"
             (make-tramp-file-name
              :method "ssh" :user user :host host :port port))
            ;; Use upstream tramp-process-actions for password/host-key
            ;; handling.  The custom action checks for the ControlMaster
            ;; socket appearing.
            (let ((tramp-rpc--controlmaster-socket-path socket-path)
                  (tramp-rpc--controlmaster-output-size nil)
                  (tramp-rpc--controlmaster-deadline nil))
              (tramp-process-actions process vec nil
                                     tramp-rpc--controlmaster-actions 60))
            ;; Record the socket's inode alongside the process so cleanup can
            ;; verify it is still our socket and not a replacement created at
            ;; the same path by another Emacs process.
            (let* ((socket-attrs (file-attributes socket-path 'integer))
                   (socket-inode (and socket-attrs
                                      (file-attribute-inode-number socket-attrs))))
              (puthash socket-path (cons process socket-inode)
                       tramp-rpc--owned-controlmasters))
            (setq success t))
        (unless success
          (remhash socket-path tramp-rpc--owned-controlmasters)
          (when (and process (process-live-p process))
            (delete-process process))
          (when (buffer-live-p buffer)
            (kill-buffer buffer))))
      success)))

(defun tramp-rpc--server-binary-unavailable-p (process)
  "Return non-nil when PROCESS reports a remote exec failure.
A missing or non-executable remote binary is reported by the remote shell as
127 or 126, which ssh propagates.  Do not infer this from free-form stderr:
wrappers and dynamic loaders can print the same text for unrelated failures."
  (and (not (process-live-p process))
       (memq (process-exit-status process) '(126 127))))


(defun tramp-rpc--start-server-process (vec binary-path &optional sudo-password)
  "Start the RPC server on VEC at BINARY-PATH and verify it responds.
BINARY-PATH is the remote localname of the server binary (may contain ~).
For sudo-via-RPC paths, the server is started via sudo.  If SUDO-PASSWORD
is non-nil, feed it to sudo -S before the RPC server starts reading stdin.
Returns the connection struct.  Signals `remote-file-error' (or a subtype
such as `tramp-rpc-sudo-password-required', `tramp-rpc-sudo-auth-rejected',
`tramp-rpc-server-unavailable', or `tramp-rpc-incompatible-server') on failure."
  (let* ((sudo (tramp-rpc--detect-sudo-elevation vec))
         (host (tramp-file-name-host vec))
         ;; For sudo elevation, wrap the binary in sudo.  This is the RPC
         ;; analogue of TRAMP's native sudo method: open an elevated
         ;; long-lived backend connection, then run process operations inside
         ;; that connection.
         (remote-cmd
          (append
           (if sudo
               (append
                (list "sudo")
                ;; Do not use an empty sudo prompt here.  OpenSSH builds the
                ;; remote command from argv and drops the empty argument,
                ;; making sudo parse "-u" as the prompt string instead of the
                ;; user option.
                (if sudo-password
                    '("-k" "-S" "-p" "Password:")
                  '("-n"))
                ;; Match TRAMP's sudo method: run with the target user's home
                ;; environment rather than preserving the SSH user's HOME.
                (list "-u" (tramp-file-name-user vec) "-H" binary-path))
             (list binary-path))
           (tramp-rpc--persist-server-args vec binary-path)))
         ;; Build SSH command to run the RPC server.  Only use BatchMode=yes
         ;; when ControlMaster handles auth; without it, BatchMode=yes
         ;; prevents password prompts.
         (ssh-args (tramp-rpc--build-ssh-args
                    vec
                    :request-tty 'no
                    :batch-mode tramp-rpc-use-controlmaster
                    :controlmaster (when tramp-rpc-use-controlmaster 'auto)
                    :remote-command remote-cmd))
         ;; Use TRAMP's standard naming as the base, allocating private buffers
         ;; per generation so distinct proxy routes or reconnecting generations
         ;; never share or clobber each other's protocol stream or stderr pipe.
         (process-name (tramp-get-connection-name vec))
         (buffer-name (tramp-buffer-name vec))
         ;; TRAMP finds a connection's process through the buffer with this
         ;; name (`tramp-get-process', used for example by `unlock-file').
         ;; TRAMP may already have created it without a process, for example
         ;; while establishing the ControlMaster; take it over then.  Only a
         ;; buffer still attached to another generation's process is skipped.
         (buffer (let ((existing (get-buffer buffer-name)))
                   (if (and existing (not (get-buffer-process existing)))
                       existing
                     (generate-new-buffer buffer-name))))
         (stderr-buffer (generate-new-buffer (concat buffer-name " stderr")))
         process
         stderr-process
         connection)

    ;; Clear buffers.  The main buffer must be unibyte for binary MessagePack
    ;; framing.  Keep SSH stderr in a separate buffer: OpenSSH diagnostics (for
    ;; example ControlMaster mux messages) are not part of the RPC protocol, and
    ;; if they are mixed into the stdout buffer the length-prefixed reader loses
    ;; framing and every call waits for the full RPC timeout.
    (with-current-buffer buffer
      ;; This internal transport buffer is continuously appended to and
      ;; drained by the process filter.  Recording those binary changes in an
      ;; undo list wastes memory and can exceed `undo-outer-limit'.  Disable
      ;; undo before clearing a reused buffer so that erase is not recorded.
      (buffer-disable-undo)
      (erase-buffer)
      (set-buffer-multibyte nil)
      (set-marker (mark-marker) (point-min)))
    (with-current-buffer stderr-buffer
      (buffer-disable-undo)
      (erase-buffer))

    ;; Start the process with pipe connection (not PTY).  PTYs have line
    ;; buffering and ~4KB line length limits that break large MessagePack
    ;; requests.  Use `make-process' rather than `start-process' so local SSH
    ;; stderr can be separated from the binary stdout protocol stream.
    (setq process
          (make-process
           :name process-name
           :buffer buffer
           :command ssh-args
           :connection-type 'pipe
           :coding 'binary
           :noquery t
           :stderr stderr-buffer
           :filter #'tramp-rpc--connection-filter))
    (when tramp-rpc-persist-processes
      (process-put process :tramp-rpc-persistent t)
      (process-put process :tramp-rpc-binary-path binary-path))
    (setq stderr-process (get-buffer-process stderr-buffer))

    (condition-case start-error
        (progn
          ;; If sudo is reading the password from stdin, send it before the RPC
          ;; server starts.  sudo consumes this line; after exec, the same pipe
          ;; carries MessagePack-RPC frames to the server.  Keep this inside the
          ;; startup cleanup region because the transport can exit before the
          ;; password write is accepted.
          (when sudo-password
            (process-send-string process (concat sudo-password "\n")))

          ;; Store connection and keep stderr-buffer alive during handshake so
          ;; startup errors can inspect sudo diagnostics even if the sentinel
          ;; fires first.
          (setq connection
                (tramp-rpc--set-connection
                 vec process buffer stderr-buffer stderr-process))
          (setf (tramp-rpc-connection-starting connection) t)

          ;; Install the generation sentinel before the first RPC can be sent.
          (process-put process 'tramp-vector vec)
          (tramp-rpc--install-connection-sentinel process vec)

          ;; Wait for server to be ready by sending system.info, and seed the
          ;; connection-local cache for later uid/gid/home/shell/signal lookups.
          (let* ((metadata-epoch (tramp-rpc-connection-metadata-epoch connection))
                 (info (tramp-rpc--call vec "system.info" nil connection))
                 (revision (alist-get 'protocol_revision info)))
            (unless (equal revision tramp-rpc-protocol-revision)
              (signal 'tramp-rpc-incompatible-server
                      (list (format "Server on %s reports protocol revision %S; expected %d.  Rebuild and redeploy the matching server"
                                    host revision tramp-rpc-protocol-revision))))
            (tramp-rpc--cache-system-info vec info connection metadata-epoch))

          ;; Startup handshake succeeded; subsequent teardown owns stderr-buffer.
          (setf (tramp-rpc-connection-starting connection) nil)

          ;; Publish the new generation's buffer before applying connection-local
          ;; variables so `tramp-set-connection-local-variables' targets this
          ;; live buffer rather than a retired previous generation's buffer.
          ;; Keep TRAMP's private leading-space connection properties.
          (tramp-set-connection-property vec " process-buffer" buffer)

          (let ((conn (tramp-rpc--get-connection vec)))
            (condition-case hook-error
                (run-hook-with-args
                 'tramp-rpc-connection-established-functions vec conn)
              (error
               (tramp-rpc--debug "connection-established hook failed: %S"
                                 hook-error))))

          ;; Set connection-local variables in the connection buffer.
          ;; Every TRAMP backend must call this after establishing the
          ;; connection so that connection-local variable profiles
          ;; (registered via `connection-local-set-profiles') are applied.
          ;; This enables variables like `tramp-direct-async-process',
          ;; `shell-file-name', `path-separator' etc. to take effect in the
          ;; connection buffer.
          (tramp-set-connection-local-variables vec)

          ;; Mark as connected for TRAMP's connectivity checks (used by
          ;; projectile, etc.)
          (tramp-set-connection-property process "connected" t)

          ;; Mark as connected on the vec so `tramp-list-connections' finds
          ;; this connection and `tramp-cleanup-connection' can offer it
          ;; interactively.  The value is the connection buffer, matching the
          ;; convention in `tramp-get-buffer'.
          (tramp-set-connection-property vec " connected" buffer)

          (tramp-rpc--get-connection vec))
      ((quit error)
       ;; Drain any remaining stderr bytes from SSH/sudo before inspecting them.
       (when (and (processp stderr-process) (process-live-p stderr-process))
         (while (and (process-live-p stderr-process)
                     (accept-process-output stderr-process 0.05 nil t))))
       (let* ((binary-unavailable
               (tramp-rpc--server-binary-unavailable-p process))
              (sudo-exited-1
               (and sudo
                    (not sudo-password)
                    (not (process-live-p process))
                    (eql (process-exit-status process) 1)))
              (sudo-auth-rejected
               (and sudo-password
                    (tramp-rpc--sudo-auth-rejected-p stderr-buffer)))
              (sudo-password-required
               (and sudo
                    (not sudo-password)
                    (tramp-rpc--sudo-password-required-stderr-p stderr-buffer)))
              (sudo-command-runs nil))
         ;; Missing binaries and other transport failures also reach this
         ;; handler.  Forget the password only when sudo explicitly rejected
         ;; it, so the next attempt prompts for a fresh password.
         (when sudo-auth-rejected
           (tramp-rpc--clear-sudo-password vec))
         (when connection
           (setf (tramp-rpc-connection-starting connection) nil))
         ;; Always clean up failed startup resources BEFORE any fallback probe
         ;; so a C-g or probe failure can never leak processes or buffers.
         (tramp-rpc--remove-connection vec process)
         (when (process-live-p process)
           (delete-process process))
         (when (buffer-live-p buffer)
           (kill-buffer buffer))
         (tramp-rpc--kill-stderr-buffer stderr-buffer stderr-process)
         ;; A user quit ends startup; it must not turn into a password prompt
         ;; because sudo already printed a diagnostic.
         (when (eq (car start-error) 'quit)
           (signal 'quit (cdr start-error)))
         ;; Non-English locales translate sudo's stderr message.  Only when
         ;; `sudo -n' actually exited with status 1 (not SSH network exit 255,
         ;; timeouts, missing binary 126/127, or user quit) confirm via the
         ;; C-locale probe.
         (when (and sudo-exited-1
                    (not sudo-password-required)
                    (not binary-unavailable)
                    (not (eq (car start-error) 'quit))
                    (not (eq (car start-error) 'tramp-rpc-incompatible-server)))
           (let ((probe (condition-case nil
                            (tramp-rpc--sudo-probe vec binary-path)
                          (error nil))))
             (setq sudo-password-required
                   (and probe (tramp-rpc--sudo-probe-password-required-p
                               probe binary-path))
                   ;; sudo now runs the exact command without a password, so
                   ;; status 1 was neither a password nor a policy failure.
                   ;; The probe's unprivileged connection may have deployed a
                   ;; missing binary; report it as unavailable so the caller
                   ;; ensures the binary and retries the elevated start.
                   sudo-command-runs
                   (and probe (eq (plist-get probe :exit-code) 0)))))
         (cond (sudo-auth-rejected
                (signal 'tramp-rpc-sudo-auth-rejected (cdr start-error)))
               (sudo-password-required
                (signal 'tramp-rpc-sudo-password-required (cdr start-error)))
               ((or binary-unavailable sudo-command-runs)
                (signal 'tramp-rpc-server-unavailable (cdr start-error)))
               (t
                (signal (car start-error) (cdr start-error)))))))))

(defun tramp-rpc--cleanup-failed-connection (vec)
  "Clean up a failed connection attempt for VEC.
Kills the process if still alive and removes the connection entry."
  (let ((conn (tramp-rpc--get-connection vec)))
    (when conn
      (let ((proc (tramp-rpc-connection-process conn))
            (buffer (tramp-rpc-connection-buffer conn))
            (stderr-buffer (tramp-rpc-connection-stderr-buffer conn))
            (stderr-process (tramp-rpc-connection-stderr-process conn)))
        (when (process-live-p proc)
          (delete-process proc))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))
        (tramp-rpc--kill-stderr-buffer stderr-buffer stderr-process))
      (tramp-rpc--remove-connection vec))))

(defun tramp-rpc--cleanup-bootstrap-connection (vec)
  "Remove the scpx/scp bootstrap connection for VEC if it has state.
The bootstrap connection is only needed during deployment.  Leaving its
TRAMP cache entries behind lets background packages keep using tramp-sh for
the same host while tramp-rpc is active.  In particular, a tramp-sh liveness
probe can then interleave with RPC startup and corrupt the protocol stream."
  (let* ((bootstrap-vec (tramp-rpc-deploy--bootstrap-vec vec))
         (proc (tramp-get-connection-process bootstrap-vec)))
    (when (or (process-live-p proc)
              (tramp-connection-property-p bootstrap-vec " process-buffer")
              (tramp-connection-property-p bootstrap-vec " connected"))
      ;; Preserve authentication and unrelated asynchronous processes while
      ;; removing the bootstrap shell, buffers, timers, and cached connection
      ;; properties.
      (tramp-cleanup-connection
       bootstrap-vec 'keep-debug 'keep-password 'keep-processes))))

(defconst tramp-rpc--probe-timeout 120
  "Seconds before a background reachability probe is abandoned.
Generous because SSH authentication can fall back through several methods
when an agent does not answer non-interactive requests.")

(defconst tramp-rpc--probe-foreign-master-grace 2
  "Seconds a probe may run while another process's master answers.
Longer means the probe lost a race for the socket to another Emacs.")

(defun tramp-rpc--ssh-probe-command (vec &optional socket-path)
  "Return an SSH command to test non-interactive login to VEC's host.
With SOCKET-PATH the command establishes the ControlMaster there, so the
reconnect that follows reuses it; it exits once the master runs in the
background, or keeps running as the master when `ControlPersist' is no.
Without, it runs `true' over a connection of its own."
  (let* ((sudo-ssh-user (tramp-rpc--detect-sudo-elevation vec))
         (user (or sudo-ssh-user (tramp-file-name-user vec)))
         (port (tramp-rpc--port-to-string (tramp-rpc--ssh-detail-port vec)))
         (proxyjump (tramp-rpc--hops-to-proxyjump vec)))
    (append (list "ssh" "-n" "-o" "RequestTTY=no")
            tramp-rpc-ssh-args
            (tramp-rpc--ssh-identity-args user port proxyjump)
            ;; Put user-configured SSH options before our defaults because
            ;; OpenSSH honors the first occurrence of each option.
            (tramp-rpc--ssh-option-args)
            (list "-o" "BatchMode=yes"
                  "-o" "ConnectTimeout=10"
                  "-o" "StrictHostKeyChecking=accept-new")
            (if socket-path
                (list "-o" "ControlMaster=yes"
                      "-o" (format "ControlPath=%s" socket-path)
                      "-o" (format "ControlPersist=%s"
                                   tramp-rpc-controlmaster-persist))
              (list "-o" "ControlMaster=no" "-o" "ControlPath=none"))
            (if socket-path
                (list "-N" (tramp-file-name-host vec))
              (list (tramp-file-name-host vec) "true")))))

(defun tramp-rpc--start-reachability-probe (vec callback)
  "Check in the background whether VEC's host accepts a connection.
Never prompts.  Call CALLBACK with non-nil when the host is reachable.
With `tramp-rpc-use-controlmaster' a live master proves it at once;
otherwise the probe establishes one.  Returns the probe process, or nil
when CALLBACK has already been called."
  (if (and tramp-rpc-use-controlmaster
           (tramp-rpc--controlmaster-active-p vec))
      (progn (funcall callback t) nil)
    (let* ((socket-path (and tramp-rpc-use-controlmaster
                             (tramp-rpc--controlmaster-socket-path vec)))
           done timer poll foreign-since process)
      (when socket-path
        (tramp-rpc--ensure-controlmaster-directory)
        ;; Not active, so stale: OpenSSH refuses to create a master on it.
        (when (file-exists-p socket-path)
          (remhash socket-path tramp-rpc--owned-controlmasters)
          (delete-file socket-path)))
      (cl-labels ((finish (reachable)
                    (unless done
                      (setq done t)
                      (when timer (cancel-timer timer))
                      (when poll (cancel-timer poll))
                      (funcall callback reachable)))
                  (own-socket (probe)
                    (let ((attrs (file-attributes socket-path 'integer)))
                      (puthash socket-path (cons probe (nth 10 attrs))
                               tramp-rpc--owned-controlmasters))))
        (setq process
              (make-process
               :name (format " *tramp-rpc-probe %s*" (tramp-file-name-host vec))
               :command (tramp-rpc--ssh-probe-command vec socket-path)
               :connection-type 'pipe
               :noquery t
               :sentinel
               (lambda (probe _event)
                 (unless (process-live-p probe)
                   (let ((reachable (and (eq (process-exit-status probe) 0)
                                         (or (null socket-path)
                                             (file-exists-p socket-path)))))
                     (when (and reachable socket-path (not done))
                       (own-socket probe))
                     (finish reachable))))))
        ;; With `tramp-rpc-controlmaster-persist' "no" the master stays in
        ;; the foreground and never exits to report success, so detect its
        ;; socket answering and keep the live probe as the owned master.
        (when socket-path
          (setq poll (run-at-time
                      0.5 0.5
                      (lambda ()
                        (when-let* (((not done))
                                    ((process-live-p process))
                                    ((file-exists-p socket-path))
                                    (master (tramp-rpc--controlmaster-master-pid vec)))
                          (cond
                           ((eql master (process-id process))
                            (own-socket process)
                            (finish t))
                           ;; A forking master (timed ControlPersist) has its
                           ;; own PID, and the probe exits at once to report
                           ;; it.  A probe still running lost a race with
                           ;; another Emacs's master: use that master without
                           ;; claiming it.
                           ((not foreign-since)
                            (setq foreign-since (float-time)))
                           ((> (- (float-time) foreign-since)
                               tramp-rpc--probe-foreign-master-grace)
                            (finish t)
                            (delete-process process))))))))
        (setq timer (run-at-time tramp-rpc--probe-timeout nil
                                 (lambda ()
                                   (when (process-live-p process)
                                     (delete-process process))
                                   (finish nil))))
        process))))

(defun tramp-rpc--start-pinned-server-process (vec start)
  "Reconnect VEC through the server binary its live processes run under.
After an upgrade the expected binary differs from the one whose daemon
still runs VEC's processes, and a daemon of the new binary would not know
them.  Return the connection, or nil when there is no such binary or it
is gone or incompatible; the caller then starts the expected binary, and
that daemon terminates the superseded one on reattach.  START is called
with the binary path to start the server, asking for a sudo password
when one is needed."
  (when-let* ((pinned (and tramp-rpc-persist-processes
                           (tramp-rpc--persist-pinned-binary vec)))
              ((not (equal pinned (tramp-rpc-deploy-expected-binary-localname)))))
    (condition-case err
        (progn
          (tramp-rpc--cleanup-bootstrap-connection vec)
          (funcall start pinned))
      ((tramp-rpc-server-unavailable tramp-rpc-incompatible-server)
       (tramp-rpc--debug "pinned server %s on %s unusable: %S"
                         pinned (tramp-file-name-host vec) err)
       (tramp-rpc--cleanup-failed-connection vec)
       nil))))

(defun tramp-rpc--connect (vec)
  "Establish an RPC connection to VEC."
  (tramp-rpc--check-msgpack-version)
  ;; Ensure ControlMaster directory exists
  (tramp-rpc--ensure-controlmaster-directory)
  ;; When ControlMaster is enabled, establish it first.
  ;; This handles both key-based and password authentication:
  ;; - Key-based: connects silently
  ;; - Password: prompts user, then subsequent connections reuse it
  (when tramp-rpc-use-controlmaster
    (condition-case err
        (tramp-rpc--establish-controlmaster vec)
      ((file-error remote-file-error)
       ;; A stale ControlMaster socket can make OpenSSH exit immediately while
       ;; TRAMP reports only a generic connection failure.  Remove the socket
       ;; and retry once before surfacing the error.  Retry likewise when no
       ;; socket exists at all: the first attempt may have died transiently
       ;; before creating one.  Only a socket that still answers ControlMaster
       ;; checks must be left alone.
       (let ((socket-path (tramp-rpc--controlmaster-socket-path vec)))
         (if (tramp-rpc--controlmaster-active-p vec)
             ;; Do not tear down a socket that still answers ControlMaster
             ;; checks merely because authentication failed for another reason.
             (signal (car err) (cdr err))
           (condition-case nil
               (delete-file socket-path)
             (file-missing nil))
           (condition-case nil
               (tramp-rpc--establish-controlmaster vec)
             ((file-error remote-file-error)
              (signal (car err) (cdr err)))))))))
  (let* ((tramp-rpc-deploy--plan (tramp-rpc-deploy-plan vec))
         (sudo (tramp-rpc--detect-sudo-elevation vec))
         (sudo-password nil))
    ;; Try `sudo -n' directly first (no extra unprivileged RPC connection or
    ;; RTT when NOPASSWD or a sudo ticket is active).  Prompt for a password
    ;; only when `sudo -n' reports a password is required, and re-prompt once
    ;; if a stale cached password is rejected.
    (cl-labels
        ((start-with-sudo (binary-path)
           (condition-case err
               (tramp-rpc--start-server-process vec binary-path sudo-password)
             (tramp-rpc-sudo-password-required
              (setq sudo-password
                    (tramp-rpc--sudo-read-password
                     vec (tramp-rpc--sudo-ssh-user vec)))
              (condition-case nil
                  (tramp-rpc--start-server-process vec binary-path sudo-password)
                (tramp-rpc-sudo-auth-rejected
                 (setq sudo-password
                       (tramp-rpc--sudo-read-password
                        vec (tramp-rpc--sudo-ssh-user vec)))
                 (tramp-rpc--start-server-process
                  vec binary-path sudo-password))))
             (tramp-rpc-sudo-auth-rejected
              (if sudo
                  (progn
                    (setq sudo-password
                          (tramp-rpc--sudo-read-password
                           vec (tramp-rpc--sudo-ssh-user vec)))
                    (tramp-rpc--start-server-process
                     vec binary-path sudo-password))
                (signal (car err) (cdr err)))))))
      (if (eq (tramp-rpc-deploy-plan-mode tramp-rpc-deploy--plan) 'never)
          ;; Never-deploy mode: use the configured path directly, no fallback.
          (let ((binary-path (tramp-rpc-deploy-ensure-binary vec)))
            (condition-case err
                (progn
                  (tramp-rpc--cleanup-bootstrap-connection vec)
                  (start-with-sudo binary-path))
              ((tramp-rpc-incompatible-server
                tramp-rpc-sudo-auth-rejected
                tramp-rpc-sudo-password-required)
               (tramp-rpc--cleanup-failed-connection vec)
               (signal (car err) (cdr err)))
              (remote-file-error
               (tramp-rpc--cleanup-failed-connection vec)
               (signal 'remote-file-error
                       (list (format
                              "tramp-rpc-server not found at \"%s\" on %s (never-deploy is set, no deployment attempted). Set `tramp-rpc-deploy-remote-binary-path' to the correct path. Original error: %s"
                              binary-path (tramp-file-name-host vec)
                              (error-message-string err)))))))
        ;; Normal mode: try expected path first, deploy on failure.
        ;; This avoids opening a bootstrap (scpx) connection just to run
        ;; `test -x binary', which takes ~6s for tramp-sh to establish the
        ;; shell.  If the binary exists (the common case after first deploy),
        ;; this connects directly.  If it doesn't exist (first time or after
        ;; version bump), SSH exits immediately, we catch the error, deploy
        ;; via scpx, and retry.
        (condition-case nil
            (or (tramp-rpc--start-pinned-server-process vec #'start-with-sudo)
                (progn
                  ;; Remove bootstrap state left by an earlier deployment before the
                  ;; startup probe begins exchanging MessagePack frames.
                  (tramp-rpc--cleanup-bootstrap-connection vec)
                  (start-with-sudo (tramp-rpc-deploy-expected-binary-localname))))
          (tramp-rpc-server-unavailable
           ;; Binary missing.  Clean up and deploy via bootstrap connection,
           ;; then start using the already-resolved sudo credential if any.
           (tramp-rpc--cleanup-failed-connection vec)
           (unwind-protect
               (let ((binary-path (tramp-rpc-deploy-ensure-binary vec)))
                 (tramp-rpc--cleanup-bootstrap-connection vec)
                 (start-with-sudo binary-path))
             (tramp-rpc--cleanup-bootstrap-connection vec))))))))

(defun tramp-rpc--disconnect (vec)
  "Disconnect the RPC connection to VEC explicitly."
  (when-let* ((conn (tramp-rpc--get-connection vec))
              (connection-process (tramp-rpc-connection-process conn)))
    (tramp-rpc--cleanup-connection-generation
     connection-process vec "explicit disconnect\n" :explicit-disconnect t))
  ;; Flush TRAMP caches so a reconnect gets fresh data (home dir, uid, etc.).
  (tramp-flush-directory-properties vec "/")
  (tramp-flush-connection-properties vec))

(defun tramp-rpc--controlmaster-socket-shared-p (vec &optional except-process)
  "Return non-nil when another live connection shares VEC's ControlMaster socket.
A connection other than EXCEPT-PROCESS is considered to share the socket when
its process is live and its ControlMaster socket path equals VEC's.  Tearing
down VEC's ControlMaster in that case would disrupt the still-live connection."
  (let ((socket-path (tramp-rpc--controlmaster-socket-path vec)))
    (or (catch 'shared
          (maphash
           (lambda (_key conn)
             (let ((other-process (tramp-rpc-connection-process conn))
                   (other-vec (tramp-rpc-connection-vec conn)))
               (when (and other-process
                          other-vec
                          (not (eq other-process except-process))
                          (process-live-p other-process)
                          (equal socket-path
                                 (tramp-rpc--controlmaster-socket-path other-vec)))
                 (throw 'shared t))))
           tramp-rpc--connections)
          nil)
        (run-hook-with-args-until-success
         'tramp-rpc-controlmaster-shared-functions socket-path))))

(defun tramp-rpc--cleanup-controlmaster-unlocked (vec)
  "Clean up VEC's owned ControlMaster while holding its lifecycle mutex.
A socket reused from another Emacs process is not owned here and must not
receive `ssh -O exit', which would disconnect that other session."
  (when tramp-rpc-use-controlmaster
    (let* ((route (tramp-rpc--analyze-route vec))
           (host (tramp-rpc-route-host route))
           (user (tramp-rpc-route-ssh-user route))
           (port (tramp-rpc-route-ssh-port route))
           (proxyjump (tramp-rpc-route-proxyjump route))
           (socket-path (tramp-rpc--controlmaster-socket-path vec))
           (entry (gethash socket-path tramp-rpc--owned-controlmasters))
           (auth-process (and (consp entry) (car entry)))
           (stored-inode (and (consp entry) (cdr entry)))
           (auth-buffer (and (processp auth-process)
                             (process-buffer auth-process)))
           ;; Verify the socket's inode to distinguish our socket from a
           ;; replacement created at the same path by another Emacs process.
           (current-inode (let ((attrs (and stored-inode
                                            (file-attributes socket-path
                                                             'integer))))
                            (and attrs (file-attribute-inode-number attrs))))
           (owned (and (processp auth-process)
                       stored-inode
                       (equal stored-inode current-inode))))
      ;; Close the ControlMaster socket gracefully via ssh -O exit.
      ;; This is a local control message (no network round-trip), so fast.
      (when (and owned (file-exists-p socket-path))
        (condition-case err
            (apply #'call-process "ssh" nil nil nil
                   (append
                    (tramp-rpc--ssh-identity-args user port proxyjump)
                    (list "-o" (tramp-rpc--ssh-controlpath-option socket-path)
                          "-O" "exit" host)))
          (file-error
           (tramp-rpc--debug "ControlMaster cleanup failed: %s"
                             (error-message-string err)))))
      ;; Kill the auth process.
      (when (and auth-process (process-live-p auth-process))
        (delete-process auth-process))
      ;; Kill the auth buffer.
      (when (buffer-live-p auth-buffer)
        (kill-buffer auth-buffer))
      (remhash socket-path tramp-rpc--owned-controlmasters))))

(defun tramp-rpc--cleanup-controlmaster (vec &optional expected-process)
  "Clean up the ControlMaster process and socket for VEC.
Sends an SSH -O exit command to gracefully close the ControlMaster socket, then
kills the auth process and buffer.  Skip cleanup when EXPECTED-PROCESS is
non-nil and a newer RPC connection has replaced that process, or when another
live connection shares VEC's ControlMaster socket."
  (with-mutex (tramp-rpc--connection-lifecycle-mutex vec)
    (let ((current (tramp-rpc--get-connection vec)))
      (when (and (or (null expected-process)
                     (null current)
                     (eq expected-process (tramp-rpc-connection-process current)))
                 (not (tramp-rpc--controlmaster-socket-shared-p
                       vec expected-process)))
        (tramp-rpc--cleanup-controlmaster-unlocked vec)))))

(defun tramp-rpc--invalidate-timed-out-connection (process vec event)
  "Discard PROCESS and its ControlMaster after a timeout on VEC.
EVENT describes the timed-out operation for transport diagnostics.  A timed-out
stream cannot safely be reused because its response may still arrive later and
the underlying SSH ControlMaster may be half-open after a network interruption."
  (let ((claimed
         (with-mutex (tramp-rpc--connection-lifecycle-mutex vec)
           (prog1 (tramp-rpc--claim-connection-generation
                   process vec event :timeout)
             ;; Tear down the ControlMaster while holding the lifecycle mutex
             ;; and only when no replacement connection is already current, so
             ;; a reconnect cannot reuse the half-open socket between removal
             ;; and teardown.
             (let ((current (tramp-rpc--get-connection vec)))
               (when (and (or (null current)
                              (eq process (tramp-rpc-connection-process current)))
                          (not (tramp-rpc--controlmaster-socket-shared-p
                                vec process)))
                 (tramp-rpc--cleanup-controlmaster-unlocked vec)))))))
    (when claimed
      (let ((deferred (tramp-rpc--finish-connection-generation-cleanup
                       process vec event claimed nil t)))
        (when (process-live-p process)
          (delete-process process))
        ;; Invoke the generation's callbacks only after the protected lifecycle
        ;; transition has completed and the transport is fully detached.
        (dolist (callback (cdr deferred))
          (condition-case callback-error
              (funcall callback (car deferred))
            (error
             (tramp-rpc--debug "transport cleanup callback failed: %S"
                               callback-error))))))))

(defun tramp-rpc--invalidate-interrupted-connection (process vec event)
  "Retire PROCESS after an interrupted synchronous request on VEC.
EVENT describes the interrupted operation.  Cleanup errors are logged so the
original user quit is always re-signalled."
  (condition-case cleanup-error
      (tramp-rpc--invalidate-timed-out-connection process vec event)
    (error
     (tramp-rpc--debug "interrupted transport cleanup failed: %S"
                       cleanup-error))))

(defun tramp-rpc--sudo-password-required-p (vec &optional command)
  "Return non-nil when sudo on VEC needs a password for non-PTY use.
COMMAND is as for `tramp-rpc--sudo-probe'."
  (tramp-rpc--sudo-probe-password-required-p
   (tramp-rpc--sudo-probe vec command) command))

(defun tramp-rpc--sudo-probe-password-required-p (probe command)
  "Return non-nil if sudo needs a password according to PROBE.
PROBE is a result of `tramp-rpc--sudo-probe' for COMMAND."
  (let ((exit-code (plist-get probe :exit-code))
        (stderr (plist-get probe :stderr)))
    (and (not (eq exit-code 0))
         (not (and (stringp stderr)
                   (string-match-p
                    "not in the sudoers\\|not allowed to execute"
                    stderr)))
         (or (null command)
             (and (stringp stderr)
                  (let ((case-fold-search t))
                    (string-match-p
                     "password is required\\|no tty present\\|terminal is required"
                     stderr)))))))

(defun tramp-rpc--sudo-probe (vec &optional command)
  "Run `sudo -n' on VEC and return a plist with :exit-code and :stderr.
Probe by running a command rather than with `sudo -v': with the default
`verifypw=all', -v requires authentication unless every matching sudoers
entry is NOPASSWD, even when `sudo -n COMMAND' (how the elevated server is
started) succeeds.  For sudo-via-RPC, probe as the same target user the
server runs as, since sudoers may require a password for some targets
only.  When COMMAND is non-nil, probe that exact command with `-H' so
command-scoped sudoers rules that permit the RPC server while denying
`true' are classified accurately.  Runs in C locale so diagnostics are
not translated."
  (let* ((auth-vec (or (tramp-rpc--sudo-auth-vec vec) vec))
         (target (and (tramp-rpc--detect-sudo-elevation vec)
                      (tramp-file-name-user vec)))
         (resolved-command
          (cond
           ((null command) nil)
           ((string-prefix-p "~/" command)
            (let* ((info (or (tramp-rpc--cached-system-info auth-vec)
                             (ignore-errors
                               (tramp-rpc--call auth-vec "system.info" nil))))
                   (home (tramp-rpc--decode-string (alist-get 'home info))))
              (if (and (stringp home) (not (string-empty-p home)))
                  (concat (directory-file-name home) (substring command 1))
                command)))
           (t command)))
         (args (vconcat '("-n")
                        (and target (list "-u" target))
                        (if resolved-command
                            (list "-H" resolved-command)
                          '("true"))))
         (result (tramp-rpc--call auth-vec "process.run"
                                  `((cmd . "sudo")
                                    (args . ,args)
                                    (cwd . "/")
                                    (env . (("LC_ALL" . "C")
                                            ("LANGUAGE" . "C"))))))
         (exit-code (alist-get 'exit_code result))
         (stderr (tramp-rpc--decode-string (alist-get 'stderr result))))
    (list :exit-code exit-code :stderr stderr)))

;; ============================================================================
;; RPC error signalling
;; ============================================================================

(defconst tramp-rpc--invalid-params-error-code -32602
  "JSON-RPC error code for invalid request parameters.")

(defun tramp-rpc--batch-error-p (value)
  "Return non-nil when VALUE is an error object from `tramp-rpc--call-batch'."
  (and (consp value) (plist-get value :error)))

(defun tramp-rpc--batch-error-errno (error)
  "Return OS errno from batched RPC ERROR, or nil."
  (when-let* ((data (plist-get error :data)))
    (alist-get 'os_errno data)))

(defun tramp-rpc--error-args (operation detail message filename &optional data)
  "Build signal args for OPERATION, DETAIL, MESSAGE, FILENAME, and DATA."
  (append
   (cond
    ((and filename detail) (list operation detail filename message))
    (filename (list operation filename message))
    (detail (list operation detail message))
    (t (list operation message)))
   (when data (list data))))

(defun tramp-rpc--signal-rpc-error
    (operation message code os-errno &optional filename data)
  "Signal RPC error CODE/OS-ERRNO and optional structured DATA for OPERATION.
MESSAGE describes the error.  Prefers the portable `error_kind' field in DATA
over platform-specific OS errno numbers."
  (let ((error-kind (alist-get 'error_kind data)))
    (cond
     ((eql code tramp-rpc-protocol-error-server-busy)
      (signal 'tramp-rpc-server-busy
              (tramp-rpc--error-args operation nil message filename data)))
     ((= code tramp-rpc-protocol-error-file-not-found)
      (signal 'file-missing
              (tramp-rpc--error-args operation "No such file" message filename data)))
     ((= code tramp-rpc-protocol-error-permission-denied)
      (signal 'permission-denied
              (tramp-rpc--error-args operation "Permission denied" message filename data)))
     ;; process.run can report ENOENT for its executable or its cwd.  Only the
     ;; server's explicit marker represents command-not-found status 127.
     ((and (= code tramp-rpc-protocol-error-process)
           (eq (alist-get 'spawn_not_found data) t))
      (signal 'file-missing
              (tramp-rpc--error-args operation "No such file" message filename data)))
     ((and (not (= code tramp-rpc-protocol-error-process))
           (or (equal error-kind "not_found") (eql os-errno 2)))
      (signal 'file-missing
              (tramp-rpc--error-args operation "No such file" message filename data)))
     ((equal error-kind "permission_denied")
      (signal 'permission-denied
              (tramp-rpc--error-args operation "Permission denied" message filename data)))
     ((or (equal error-kind "already_exists") (eql os-errno 17))
      (signal 'file-already-exists
              (tramp-rpc--error-args operation nil message filename data)))
     ((or (equal error-kind "directory_not_empty") (eql os-errno 39))
      (signal 'file-error
              (tramp-rpc--error-args operation "Directory not empty" message filename data)))
     ((or (equal error-kind "not_a_directory") (eql os-errno 20))
      (signal 'file-error
              (tramp-rpc--error-args operation "Not a directory" message filename data)))
     ((or (equal error-kind "is_a_directory") (eql os-errno 21))
      (signal 'file-error
              (tramp-rpc--error-args operation "Is a directory" message filename data)))
     ((or (equal error-kind "symlink_loop") (eql os-errno 40))
      (signal 'file-error
              (tramp-rpc--error-args
               operation "Too many levels of symbolic links" message filename data)))
     (t
      (signal 'remote-file-error
              (tramp-rpc--error-args operation nil message filename data))))))

(defun tramp-rpc--signal-batch-failure (operation filename error)
  "Signal ERROR returned by a batched RPC for OPERATION on FILENAME."
  (tramp-rpc--signal-rpc-error
   operation
   (or (plist-get error :message) "RPC batch subrequest failed")
   (plist-get error :error)
   (tramp-rpc--batch-error-errno error)
   filename
   (plist-get error :data)))

(defun tramp-rpc--batch-result-or-signal (operation filename result)
  "Return batched RESULT, or signal its embedded error for FILENAME.
OPERATION names the attempted operation."
  (if (tramp-rpc--batch-error-p result)
      (tramp-rpc--signal-batch-failure operation filename result)
    result))

;; ============================================================================
;; RPC communication
;; ============================================================================

(defun tramp-rpc--connection-filter (process output)
  "Filter for RPC connection PROCESS receiving OUTPUT.
Handles async responses by dispatching to registered callbacks.
Uses length-prefixed binary framing: <4-byte BE length><msgpack payload>."
  (let ((buffer (process-buffer process))
        response)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        ;; Append output to buffer
        (goto-char (point-max))
        (insert output)
        (tramp-rpc--debug "FILTER received %d bytes, buffer-size=%d"
                          (length output) (buffer-size))
        ;; Process complete messages
        (goto-char (point-min))
        (let ((tramp-rpc-protocol--message-target process))
          (while
              (and (buffer-live-p buffer)
                   (eq (current-buffer) buffer)
                   (condition-case protocol-error
                       (setq response
                             (tramp-rpc-protocol-try-read-message buffer))
                     (error
                      ;; A malformed or incorrectly framed response makes stream
                      ;; reuse unsafe.  Fail the generation immediately instead of
                      ;; allowing an error in the process filter to strand pending
                      ;; callers.
                      (let* ((vec (process-get process :tramp-rpc-vec))
                             (event (format "RPC protocol error: %s"
                                            (error-message-string protocol-error))))
                        (tramp-rpc--debug "%s" event)
                        (when vec
                          (tramp-rpc--cleanup-connection-generation
                           process vec event :protocol-error nil))
                        (when (process-live-p process)
                          (delete-process process)))
                      nil)))
                ;; Replace buffer contents with remaining data.
                (when (and (buffer-live-p buffer)
                           (eq (current-buffer) buffer))
                  (delete-region (point-min) (mark-marker))
                  (goto-char (point-min)))
                ;; Check for server-initiated notification (no id, has method).
                ;; Isolated: a throwing notification handler must not strand
                ;; already-buffered frames behind it in the process filter.
                (if (plist-get response :notification)
                    (condition-case notify-error
                        (run-hook-with-args 'tramp-rpc-notification-functions
                                            process
                                            (plist-get response :method)
                                            (plist-get response :params))
                      (error
                       (tramp-rpc--debug
                        "notification handler failed for %s: %S"
                        (plist-get response :method) notify-error)))
                  ;; A cleaned generation may still receive buffered output.
                  ;; Its injected transport-death errors belong to live waiters
                  ;; and must not be overwritten by late normal responses.  A
                  ;; process without a generation has nobody waiting.
                  (when-let* ((conn (tramp-rpc--process-connection process))
                              ((not (tramp-rpc-connection-transport-cleaned conn)))
                              ((not (tramp-rpc-connection-transport-dead conn))))
                    (let* ((id (plist-get response :id))
                           (callbacks (tramp-rpc-connection-async-callbacks conn))
                           (callback (gethash id callbacks)))
                      (if callback
                          (progn
                            (tramp-rpc--debug
                             "FILTER dispatching async id=%s" id)
                            (remhash id callbacks)
                            (condition-case callback-error
                                (funcall callback response)
                              (error
                               ;; One client callback must not strand complete
                               ;; responses already buffered behind its frame.
                               (tramp-rpc--debug
                                "async response callback failed for id=%s: %S"
                                id callback-error))))
                        ;; Store only responses for this generation's live
                        ;; waiters.  Late responses from an abandoned
                        ;; generation are discarded.
                        (let ((pending-table
                               (tramp-rpc-connection-pending-responses conn)))
                          (cond
                           ((eq (gethash id pending-table) 'pending)
                            (tramp-rpc--debug
                             "FILTER storing sync response id=%s" id)
                            (puthash id response pending-table))
                           ;; An error without an ID cannot be correlated with
                           ;; concurrent requests.  Fail the whole generation,
                           ;; including async callers, rather than guess a waiter.
                           ((and (null id) (plist-get response :error))
                            (let ((event (format "Uncorrelated RPC error: %S"
                                                 (plist-get response :error))))
                              (tramp-rpc--cleanup-connection-generation
                               process (tramp-rpc-connection-vec conn)
                               event :protocol-error nil)
                              (when (process-live-p process)
                                (delete-process process))))
                           ((plist-get response :error)
                            (tramp-rpc--debug
                             "FILTER dropping unmatched error response: %S"
                             response))))))))))))))

(defun tramp-rpc--call-async (vec method params callback &optional connection)
  "Call METHOD with PARAMS asynchronously on the RPC server for VEC.
CALLBACK is called with the response plist when it arrives.  CONNECTION, when
non-nil, is the captured connection generation to use.
Returns the request ID."
  (let* ((conn (or connection (tramp-rpc--ensure-connection vec)))
         (process (tramp-rpc-connection-process conn))
         (id-and-request (let ((tramp-rpc-protocol--message-target process))
                           (tramp-rpc-protocol-encode-request-with-id
                            method params)))
         (id (car id-and-request))
         (request (cdr id-and-request)))
    (tramp-rpc--debug "SEND-ASYNC id=%s method=%s" id method)
    ;; Register callback with its exact transport generation.  Roll registration
    ;; back if the transport rejects the send; no response can arrive for a
    ;; request that was never accepted by the process object.  A quit during
    ;; send retires the whole generation (like the synchronous path) so the
    ;; callback is invoked via cleanup rather than the rollback remhash.
    (puthash id callback (tramp-rpc-connection-async-callbacks conn))
    (let (sent)
      (unwind-protect
          (prog1
              (progn
                ;; Send request (binary data with length prefix, no newline).
                ;; Like the synchronous paths, a quit inside the write
                ;; leaves framing ambiguous and must retire the generation.
                (tramp-rpc--send-request-frame
                 conn vec request "Async RPC interrupted while sending\n")
                id)
            (setq sent t))
        ;; Cover non-quit errors.  Quits retire the generation, clearing the
        ;; callback table, so remhash is a harmless no-op in that case.
        (unless sent
          (remhash id (tramp-rpc-connection-async-callbacks conn)))))))

(defun tramp-rpc--call (vec method params &optional connection)
  "Call METHOD with PARAMS on the RPC server for VEC.
CONNECTION, when non-nil, is the captured connection generation to use.
Returns the result or signals an error."
  (tramp-rpc--call-with-timeout
   vec method params (tramp-rpc--configured-call-timeout)
   (tramp-rpc--configured-poll-interval) connection))

(defun tramp-rpc--probe-live-connection (vec conn process method)
  "Probe CONN after a timeout to detect a dead connection for VEC.
Sends a lightweight request on the captured generation CONN.  If the probe
also fails, invalidates the generation so the next caller reconnects instead
of hitting the full timeout again.  PROCESS is CONN's transport process.
METHOD names the timed-out call for logging.  The probe itself times out
on CONN, which must not start another probe, but a timeout on another
generation probes that generation independently."
  (unless (tramp-rpc-connection-probing conn)
    (tramp-rpc--debug "PROBE after timeout on method=%s" method)
    (condition-case _err
        (unwind-protect
            (progn
              (setf (tramp-rpc-connection-probing conn) t)
              (tramp-rpc--call-with-timeout
               vec "system.ping" nil 10
               (tramp-rpc--configured-poll-interval) conn))
          (setf (tramp-rpc-connection-probing conn) nil))
      (remote-file-error
       (tramp-rpc--debug "PROBE failed; invalidating connection for method=%s" method)
       (tramp-rpc--invalidate-timed-out-connection
        process vec
        (format "dead connection detected after RPC timeout (method=%s)\n" method))))))

(defun tramp-rpc--find-response-by-id (conn expected-id)
  "Check generation CONN's pending responses for EXPECTED-ID.
Returns the response plist if found and removes it from pending, nil
otherwise."
  (let* ((responses (tramp-rpc-connection-pending-responses conn))
         (response (gethash expected-id responses)))
    (when (and response (not (eq response 'pending)))
      (remhash expected-id responses)
      response)))

(defun tramp-rpc--process-accessible-p (process)
  "Return t if PROCESS can be accessed from the current thread.
Returns nil if the process is locked to a different thread."
  (let ((locked-thread (process-thread process)))
    (or (null locked-thread)
        (eq locked-thread (current-thread)))))

(defconst tramp-rpc-stderr-buffer-limit 65536
  "Maximum bytes retained in a connection's SSH stderr buffer.
Only the tail is used for diagnostics, so the buffer is truncated to this
many bytes after draining to bound growth over a long-lived connection
with `-v' or a chatty ProxyJump.")

(defun tramp-rpc--drain-connection-stderr (conn)
  "Drain pending stderr output for CONN's SSH process.
`make-process' with `:stderr' creates a separate stderr process.  The RPC
wait loops accept output with JUST-THIS-ONE for the stdout protocol process,
so explicitly service stderr as well to prevent the stderr pipe from filling
and blocking SSH or the remote server."
  (when-let* ((stderr-buffer (tramp-rpc-connection-stderr-buffer conn))
              ((buffer-live-p stderr-buffer))
              (stderr-process (get-buffer-process stderr-buffer))
              ((tramp-rpc--process-accessible-p stderr-process)))
    (while (accept-process-output stderr-process 0 nil t))
    ;; Keep the diagnostic tail only; an unbounded stderr buffer grows for the
    ;; whole lifetime of the connection.  Deleting before the process mark
    ;; leaves the mark at the end, so later appends stay in order.
    (with-current-buffer stderr-buffer
      (when (> (buffer-size) tramp-rpc-stderr-buffer-limit)
        (delete-region (point-min)
                       (- (point-max) tramp-rpc-stderr-buffer-limit))))))

(defun tramp-rpc--connection-stderr-tail (conn &optional max-bytes)
  "Return a diagnostic tail from CONN's stderr buffer, or nil.
MAX-BYTES limits the number of bytes returned."
  (when-let* ((stderr-buffer (tramp-rpc-connection-stderr-buffer conn))
              ((buffer-live-p stderr-buffer)))
    (with-current-buffer stderr-buffer
      (when (> (buffer-size) 0)
        (buffer-substring-no-properties
         (max (point-min) (- (point-max) (or max-bytes 1024)))
         (point-max))))))

(defmacro tramp-rpc--with-suspended-timers-preserving-process-timers (&rest body)
  "Run BODY with external timers suspended, preserving new process timers.
Sentinels run inside BODY and can start a nested wait.  Timers it restores
land in the enclosing wait's `timer-list', so they are also handed to the
enclosing recorder, which restores them again when that wait ends."
  (declare (indent 0) (debug t))
  (let ((recorded (make-symbol "recorded-process-timers")))
    `(let (,recorded)
       (unwind-protect
           (let ((tramp-rpc--process-timer-recorder
                  (lambda (&rest timer-state)
                    (push timer-state ,recorded))))
             (with-tramp-suspended-timers
               ,@body))
         (dolist (timer-state (nreverse ,recorded))
           (pcase-let ((`(,timer ,current-p) timer-state))
             (when (and (timerp timer)
                        (not (memq timer timer-list))
                        (funcall current-p))
               (timer-activate timer)
               (when tramp-rpc--process-timer-recorder
                 (apply tramp-rpc--process-timer-recorder timer-state)))))))))

(defun tramp-rpc--wait-for-response-ids (conn ids timeout poll-interval label)
  "Wait for IDS from generation CONN and return response state.
TIMEOUT is a wall-clock limit, and POLL-INTERVAL controls output polling.
LABEL is used only for debug messages.  The returned plist contains
:responses, :remaining, :elapsed, and :process-live."
  (let ((process (tramp-rpc-connection-process conn))
        (start-time (float-time))
        (deadline (+ (float-time) timeout))
        (remaining (copy-sequence ids))
        (responses (make-hash-table :test 'eql)))
    (cl-labels
        ((collect ()
           (dolist (id (copy-sequence remaining))
             (when-let* ((response (tramp-rpc--find-response-by-id conn id)))
               (puthash id response responses)
               (setq remaining (delete id remaining))))))
      (collect)
      (while (and remaining
                  (< (float-time) deadline)
                  (process-live-p process))
        (if (not (tramp-rpc--process-accessible-p process))
            (if non-essential
                (progn
                  (tramp-rpc--debug "LOCKED-%s (non-essential, bailing)" label)
                  (throw 'non-essential 'non-essential))
              (sleep-for poll-interval)
              (collect))
          (if (tramp-rpc--with-suspended-timers-preserving-process-timers
                (with-local-quit
                  (accept-process-output process poll-interval nil t)
                  (tramp-rpc--drain-connection-stderr conn)
                  t))
              (collect)
            (tramp-rpc--debug "QUIT-%s (user interrupted)" label)
            (keyboard-quit)))))
    (list :responses responses
          :remaining remaining
          :elapsed (- (float-time) start-time)
          :process-live (process-live-p process))))

(defun tramp-rpc--call-with-timeout (vec method params total-timeout poll-interval
                                         &optional connection)
  "Call METHOD with PARAMS on the RPC server for VEC.
TOTAL-TIMEOUT is maximum seconds to wait.
POLL-INTERVAL is seconds between `accept-process-output' checks.
CONNECTION, when non-nil, is the captured connection generation to use.
A request the server rejects as busy never ran, so it is sent again, on
the same connection generation, until TOTAL-TIMEOUT expires.
Returns the result or signals an error."
  (let* ((conn (or connection (tramp-rpc--ensure-connection vec)))
         ;; The retry budget starts with the call, not the first rejection.
         (deadline (time-add nil total-timeout))
         (timeout total-timeout))
    (catch 'tramp-rpc--call-done
      (while t
        (condition-case err
            (throw 'tramp-rpc--call-done
                   (tramp-rpc--call-with-timeout-once
                    vec method params timeout poll-interval conn))
          (tramp-rpc-server-busy
           (setq timeout (- (float-time (time-subtract deadline nil))
                            tramp-rpc--server-busy-retry-delay))
           (when (<= timeout 0)
             (signal (car err) (cdr err)))
           (tramp-rpc--debug "BUSY method=%s; retrying" method)
           (accept-process-output
            (tramp-rpc-connection-process conn)
            tramp-rpc--server-busy-retry-delay nil t)))))))

(defun tramp-rpc--call-with-timeout-once
    (vec method params total-timeout poll-interval connection)
  "Send METHOD with PARAMS once on CONNECTION for VEC.
TOTAL-TIMEOUT and POLL-INTERVAL are as for `tramp-rpc--call-with-timeout'.
Returns the result or signals an error."
  (let* ((conn connection)
         (process (tramp-rpc-connection-process conn))
         (id-and-request (let ((tramp-rpc-protocol--message-target process))
                           (tramp-rpc-protocol-encode-request-with-id
                            method params)))
         (expected-id (car id-and-request))
         (request (cdr id-and-request)))

    (tramp-rpc--debug "SEND id=%s method=%s" expected-id method)
    (tramp-rpc--track-pending-request conn expected-id)

    (tramp-rpc--with-pending-requests (conn (list expected-id))
      ;; Send request (binary data with length prefix, no newline)
      (tramp-rpc--send-request-frame
       conn vec request
       (format "RPC interrupted while sending %s\n" method))

      (let* ((state (tramp-rpc--wait-for-response-ids
                     conn (list expected-id) total-timeout
                     poll-interval "CALL"))
             (response (gethash expected-id (plist-get state :responses))))

        (unless response
          (if (or (tramp-rpc-connection-transport-dead conn)
                  (not (plist-get state :process-live)))
              (signal 'remote-file-error
                      (list (format "RPC transport disconnected from %s"
                                    (tramp-file-name-host vec))))
            (let ((elapsed (plist-get state :elapsed))
                  (stderr-tail (tramp-rpc--connection-stderr-tail conn)))
              (tramp-rpc--debug
               "TIMEOUT id=%s method=%s elapsed=%.1fs buffer-size=%d process-live=%s stderr-tail=%S"
               expected-id method elapsed
               (let ((buf (tramp-rpc-connection-buffer conn)))
                 (if (buffer-live-p buf) (buffer-size buf) -1))
               (process-live-p process) stderr-tail)
              ;; Probe the connection to distinguish a busy server from a dead
              ;; SSH tunnel.  If the probe fails the generation is invalidated
              ;; so the next caller reconnects rather than hitting another full
              ;; timeout on a dead connection.
              (tramp-rpc--probe-live-connection vec conn process method)
              (signal
               'remote-file-error
               (list (concat
                      (format
                       "Timeout waiting for RPC response from %s (id=%s, method=%s, waited %.1fs)"
                       (tramp-file-name-host vec) expected-id method elapsed)
                      (when stderr-tail
                        (format "; SSH stderr: %s" stderr-tail))))))))

        (tramp-rpc--debug "RECV id=%s (found)" expected-id)
        (if (tramp-rpc-protocol-error-p response)
            (let ((code (tramp-rpc-protocol-error-code response))
                  (msg (tramp-rpc-protocol-error-message response))
                  (data (tramp-rpc-protocol-error-data response))
                  (os-errno (tramp-rpc-protocol-error-errno response)))
              (tramp-rpc--debug "ERROR id=%s code=%s msg=%s errno=%s"
				expected-id code msg os-errno)
              (tramp-rpc--signal-rpc-error "RPC" msg code os-errno nil data))
          (plist-get response :result))))))

(defconst tramp-rpc--batch-max-entries 64
  "Maximum number of requests the server accepts in one batch.")

(defconst tramp-rpc--batch-max-pipelined-chunks 16
  "Maximum number of batch chunks pipelined in flight per wave.
Keeps all server batch worker slots saturated without flooding its
deferred request queue.  A chunk the server cannot queue, for example
because its frame does not fit beside the other active chunks, is answered
with a retryable busy error and sent again on its own.")

(defun tramp-rpc--call-batch (vec requests &optional connection)
  "Execute multiple RPC REQUESTS in a single round-trip for VEC.
REQUESTS is a list of (METHOD . PARAMS) cons cells.
CONNECTION, when non-nil, is the captured connection generation to use.
Returns a list of results (or error plists) in the same order.
More than `tramp-rpc--batch-max-entries' requests are split into chunks and
pipelined in waves of at most `tramp-rpc--batch-max-pipelined-chunks'.

Example:
  (tramp-rpc--call-batch vec
    \\='((\"file.exists\" . ((path . \"/foo\")))
      (\"file.stat\" . ((path . \"/bar\")))
      (\"process.run\" . ((cmd . \"git\") (args . [\"status\"])))))

Returns:
  (t                          ; file.exists result
   ((type . \"file\") ...)    ; file.stat result
   (:error -32001 :message \"...\"))  ; or error plist"
  (when requests
    (if (length> requests tramp-rpc--batch-max-entries)
        (let* ((chunks (seq-split requests tramp-rpc--batch-max-entries))
               (waves (seq-split chunks tramp-rpc--batch-max-pipelined-chunks))
               ;; Validate the settings before any chunk is sent, so a
               ;; configuration error cannot leave requests without a waiter.
               (timeout (tramp-rpc--configured-call-timeout))
               (_ (tramp-rpc--configured-poll-interval))
               (conn (or connection (tramp-rpc--ensure-connection vec))))
          (cl-mapcan
           (lambda (wave)
             (let* ((batch-reqs
                     (mapcar (lambda (chunk)
                               (cons "batch"
                                     (tramp-rpc-protocol-batch-params chunk)))
                             wave))
                    (ids (tramp-rpc--send-requests vec batch-reqs conn))
                    (responses (tramp-rpc--receive-responses
                                vec ids timeout conn)))
               (cl-mapcan
                (lambda (chunk id-response)
                  (let ((response (cdr id-response)))
                    (if (eql (tramp-rpc-protocol-error-code response)
                             tramp-rpc-protocol-error-server-busy)
                        ;; Rejected at admission, so the chunk never ran.
                        ;; Resend only this chunk; the ordinary call path
                        ;; retries busy rejections within its timeout.
                        (tramp-rpc--call-batch-1 vec chunk conn)
                    (when (tramp-rpc-protocol-error-p response)
                      (tramp-rpc--signal-rpc-error
                       "RPC"
                       (tramp-rpc-protocol-error-message response)
                       (tramp-rpc-protocol-error-code response)
                       (tramp-rpc-protocol-error-errno response)
                       nil
                       (tramp-rpc-protocol-error-data response)))
                    (let* ((result (plist-get response :result))
                           (results (alist-get 'results result)))
                      (unless (and (or (listp results) (vectorp results))
                                   (= (length results) (length chunk)))
                        (signal 'remote-file-error
                                '("Malformed batch RPC response: result count mismatch")))
                      (tramp-rpc-protocol-decode-batch-response response)))))
                wave responses)))
           waves))
      (tramp-rpc--call-batch-1 vec requests connection))))

(defun tramp-rpc--call-batch-1 (vec requests &optional connection)
  "Send REQUESTS for VEC in one batch on captured CONNECTION.
Request tracking, timeout and transport errors use the ordinary RPC lifecycle."
  (let* ((params (tramp-rpc-protocol-batch-params requests))
         (result (if connection
                     (tramp-rpc--call vec "batch" params connection)
                   (tramp-rpc--call vec "batch" params)))
         (results (alist-get 'results result)))
    (unless (and (or (listp results) (vectorp results))
                 (= (length results) (length requests)))
      (signal 'remote-file-error '("Malformed batch RPC response: result count mismatch")))
    (tramp-rpc-protocol-decode-batch-response (list :result result))))

;; ============================================================================
;; Request pipelining support
;; ============================================================================

(defun tramp-rpc--send-requests (vec requests &optional connection)
  "Send multiple REQUESTS to the RPC server for VEC without waiting.
REQUESTS is a list of (METHOD . PARAMS) cons cells.
CONNECTION, when non-nil, is the captured connection generation to use.
Coalesces all encoded frames into a single transport write.
Returns a list of request IDs in the same order."
  (let* ((conn (or connection (tramp-rpc--ensure-connection vec)))
         (process (tramp-rpc-connection-process conn))
         ids frames completed)
    (unwind-protect
        (progn
          (dolist (req requests)
            (let* ((id-and-bytes
                    (let ((tramp-rpc-protocol--message-target process))
                      (tramp-rpc-protocol-encode-request-with-id
                       (car req) (cdr req))))
                   (id (car id-and-bytes))
                   (bytes (cdr id-and-bytes)))
              (tramp-rpc--debug "SEND-PIPE id=%s method=%s" id (car req))
              (push id ids)
              (push bytes frames)))
          (dolist (id ids)
            (tramp-rpc--track-pending-request conn id))
          (when frames
            (tramp-rpc--send-request-frame
             conn vec
             (if (cdr frames)
                 (apply #'concat (nreverse frames))
               (car frames))
             "Pipelined RPC interrupted while sending\n"))
          (setq completed t)
          (nreverse ids))
      (unless completed
        (tramp-rpc--release-pending-requests conn ids)))))

(defun tramp-rpc--receive-responses (vec ids &optional timeout connection)
  "Receive responses for request IDS from the RPC server for VEC.
Returns an alist mapping each ID to its response plist.
TIMEOUT is the maximum time to wait in seconds.
When nil, `tramp-rpc-call-timeout' is used.  CONNECTION, when non-nil, is the
captured connection generation to use."
  (let* ((timeout (or timeout (tramp-rpc--configured-call-timeout)))
         (poll-interval (tramp-rpc--configured-poll-interval))
         (conn (or connection (tramp-rpc--ensure-connection vec))))
    (tramp-rpc--debug "RECV-PIPE waiting for %d responses: %S" (length ids) ids)
    (tramp-rpc--with-pending-requests (conn ids)
      (let* ((state (tramp-rpc--wait-for-response-ids
                     conn ids timeout poll-interval "PIPE"))
             (remaining-ids (plist-get state :remaining))
             (responses (plist-get state :responses)))
        (when remaining-ids
          (tramp-rpc--debug "RECV-PIPE missing ids: %S" remaining-ids)
          (let ((process (tramp-rpc-connection-process conn))
                (process-live (plist-get state :process-live))
                (stderr-tail (tramp-rpc--connection-stderr-tail conn)))
            (when process-live
              (tramp-rpc--probe-live-connection vec conn process "pipeline"))
            (signal
             'remote-file-error
             (list
              (if process-live
                  (concat
                   (format
                    "Timeout waiting for pipelined RPC responses from %s (missing ids: %S)"
                    (tramp-file-name-host vec) remaining-ids)
                   (when stderr-tail
                     (format "; SSH stderr: %s" stderr-tail)))
                (format
                 "RPC process died waiting for pipelined responses from %s (missing ids: %S)"
                 (tramp-file-name-host vec) remaining-ids))))))
        (mapcar (lambda (id) (cons id (gethash id responses))) ids)))))

(defun tramp-rpc--call-pipelined (vec requests)
  "Execute multiple REQUESTS in a pipelined fashion for VEC.
REQUESTS is a list of (METHOD . PARAMS) cons cells.
Returns a list of results in the same order as REQUESTS.
Each result is either the actual result or an error plist.

Unlike `tramp-rpc--call-batch', this sends each request as a separate
RPC call, allowing the server to process them concurrently.
This is more efficient when the server has async support."
  (let* ((timeout (tramp-rpc--configured-call-timeout))
         (connection (tramp-rpc--ensure-connection vec))
         (ids (tramp-rpc--send-requests vec requests connection))
         (responses (tramp-rpc--receive-responses
                     vec ids timeout connection)))
    ;; Process responses in order and extract results
    (mapcar (lambda (id-response)
              (let ((response (cdr id-response)))
                (if (tramp-rpc-protocol-error-p response)
                    (let ((code (tramp-rpc-protocol-error-code response))
                          (msg (tramp-rpc-protocol-error-message response)))
                      (list :error code :message msg))
                  (plist-get response :result))))
            responses)))


;; ============================================================================
;; system.info
;; ============================================================================

(defcustom tramp-rpc-watcher-unavailable-ttl 30
  "TTL cap in seconds for caches when push notifications are unavailable.
When the server reports `watcher_available' as false, `fs.events'
notifications are not running and caches are TTL-only.  Capping to a short
TTL bounds staleness instead of serving up to `tramp-rpc--cache-ttl'
seconds of stale metadata."
  :type 'number
  :group 'tramp-rpc)

(defun tramp-rpc--watcher-available-p (vec)
  "Return non-nil when VEC's connection has server-side watcher notifications.
Defaults to t when VEC has no live connection or when `watcher_available' was
not explicitly reported false."
  (let ((conn (and vec (tramp-rpc--get-connection vec))))
    (if conn
        (tramp-rpc-connection-watcher-available conn)
      (let* ((info (and vec (tramp-rpc--cached-system-info vec)))
             (cell (and info (assq 'watcher_available info))))
        (or (null cell) (eq (cdr cell) t))))))

(defun tramp-rpc--current-system-info-probe-p (vec connection metadata-epoch)
  "Return non-nil if CONNECTION and METADATA-EPOCH still own VEC's metadata."
  (and (eq connection (tramp-rpc--get-connection vec))
       (= metadata-epoch (tramp-rpc-connection-metadata-epoch connection))))

(defun tramp-rpc--cache-system-info (vec info &optional connection metadata-epoch)
  "Store system.info INFO for VEC and seed related TRAMP properties.
When CONNECTION is supplied, it must still serve VEC.  METADATA-EPOCH,
when supplied, also rejects replies predating a reset on that connection."
  (when (and info
             (or (null connection)
                 (tramp-rpc--current-system-info-probe-p
                  vec connection (or metadata-epoch
                                     (tramp-rpc-connection-metadata-epoch connection)))))
    (when-let* ((conn (or connection (tramp-rpc--get-connection vec))))
      (setf (tramp-rpc-connection-system-info conn) info)
      (let ((cell (assq 'watcher_available info)))
        (setf (tramp-rpc-connection-watcher-available conn)
              (or (null cell) (eq (cdr cell) t)))))
    (tramp-rpc--set-route-connection-property
     vec "tramp-rpc-system-info" info)
    ;; Store remote uname so `tramp-check-remote-uname' works.  The server
    ;; returns "linux" or "macos"; map to the kernel names tramp-sh expects.
    (when-let* ((os (alist-get 'os info)))
      (tramp-set-connection-property
       vec "uname"
       (pcase os
         ("macos" "Darwin")
         ("linux" "Linux")
         (_ os))))
    ;; Match this backend's existing string uid/gid behavior: string format is
    ;; the numeric id rendered as text, not the login/group name.
    (when-let* ((uid (alist-get 'uid info)))
      (tramp-set-connection-property vec "uid-integer" uid)
      (tramp-set-connection-property vec "uid-string" (number-to-string uid)))
    (when-let* ((gid (alist-get 'gid info)))
      (tramp-set-connection-property vec "gid-integer" gid)
      (tramp-set-connection-property vec "gid-string" (number-to-string gid)))
    (when-let* ((home (tramp-rpc--decode-string (alist-get 'home info))))
      ;; `tramp-get-home-directory' caches under "~" when USER is nil and
      ;; under "~USER" when USER is explicit.  Seed both current-user forms.
      (tramp-set-connection-property vec "~" home)
      (when-let* ((user (tramp-file-name-user vec)))
        (unless (string-empty-p user)
          (tramp-set-connection-property vec (concat "~" user) home)))))
  info)

(defun tramp-rpc--cached-system-info (vec)
  "Return the system.info cached for VEC, or nil.  Never issues an RPC."
  (or (when-let* ((conn (tramp-rpc--get-connection vec)))
        (tramp-rpc-connection-system-info conn))
      (tramp-rpc--get-route-connection-property
       vec "tramp-rpc-system-info" nil)))

(defun tramp-rpc--system-info (vec)
  "Return cached system.info for VEC.
Fetch fresh metadata after a cache reset."
  (or (tramp-rpc--cached-system-info vec)
      (let ((connection (tramp-rpc--ensure-connection vec)))
        ;; Startup already fetches system.info; avoid a second cold RPC.
        (or (tramp-rpc--cached-system-info vec)
            (let* ((metadata-epoch (tramp-rpc-connection-metadata-epoch connection))
                   (info (tramp-rpc--call vec "system.info" nil connection)))
              (if (tramp-rpc--current-system-info-probe-p vec connection metadata-epoch)
                  (tramp-rpc--cache-system-info vec info connection metadata-epoch)
                ;; TRAMP callers also cache our return value.  Do not return
                ;; stale metadata after either replacement or an explicit reset.
                (or (tramp-rpc--cached-system-info vec)
                    (signal 'remote-file-error
                            '("RPC connection or metadata changed during system.info")))))))))

(provide 'tramp-rpc-transport)
;;; tramp-rpc-transport.el ends here
