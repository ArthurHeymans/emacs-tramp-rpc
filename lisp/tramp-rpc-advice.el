;;; tramp-rpc-advice.el --- Process handlers for TRAMP-RPC -*- lexical-binding: t; -*-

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

;; This file provides all the own Tramp handlers that tramp-rpc
;; installs on Emacs built-in process functions:
;; - process-send-string / process-send-region (route to remote stdin)
;; - process-send-eof (close remote stdin or send Ctrl-D to PTY)
;; - signal-process (forward signals to remote PID)
;; - interrupt-process (interrupt the remote process, not its local relay)
;; - process-status / process-exit-status (return remote process state)
;; - process-command / process-tty-name (return stored metadata)
;; - set-process-sentinel / process-sentinel (keep tramp-rpc's own sentinel)
;; - vc-call-backend (ensure default-directory for remote VC files)
;; - vc-exec-after (handle native-compiled VC process state races)
;; - python-shell--tramp-with-environment (avoid sending shell commands to the RPC server)
;; - eglot--cmd (bypass shell wrapping for RPC connections)
;; - magit-start-process (force pipe mode when INPUT will be piped to the process)
;; - vc-dir-refresh (clean up stale processes)

;;; Code:

(require 'tramp)
(require 'msgpack)
(require 'tramp-rpc-protocol)
(require 'tramp-rpc-connection)
(require 'tramp-rpc-hops)
(require 'tramp-rpc-transport)
(require 'tramp-rpc-process)

;; Functions from tramp-rpc.el
(declare-function tramp-rpc-file-name-p "tramp-rpc")
(declare-function tramp-rpc--forget-managed-process "tramp-rpc-process" (process))
(declare-function tramp-rpc--persist-resume "tramp-rpc-process" (process))
(declare-function tramp-rpc--signal-reason "tramp-rpc-process" (trigger &optional process))

;; Variables from tramp-rpc.el / tramp-rpc-process.el

;; Functions from vc-dispatcher.el (used by vc-exec-after handler)
(declare-function vc-exec-after "vc-dispatcher")
(declare-function vc-set-mode-line-busy-indicator "vc-dispatcher")

;; Functions from python.el (used by python-shell integration)
(declare-function python-shell--tramp-with-environment "python")

;; Variables from vc-dir.el / tramp.el (used in integration handlers)
(defvar vc-dir-process-buffer)
(defvar tramp-remote-process-environment)
(defvar tramp-file-name-for-operation-external)

;; ============================================================================
;; Process coding state
;; ============================================================================

(defun tramp-rpc--process-coding-advised-p (process)
  "Return non-nil when PROCESS has a public relay coding state."
  (and (processp process)
       (process-get process :tramp-rpc-coding)))

(defun tramp-rpc--set-process-coding-system-advice
    (orig-fun process &optional decoding encoding)
  "Keep relay output binary while exposing the requested coding pair.
RPC relays receive raw bytes through their write side, so only their read side
is configured with DECODING.  ENCODING is retained for RPC stdin writes and
for `process-coding-system' callers.
ORIG-FUN is the original advised function.
PROCESS is the process being handled."
  (if (tramp-rpc--process-coding-advised-p process)
      (let ((effective-encoding (or encoding 'raw-text-unix)))
        ;; Validate both public sides before changing the relay.  Passing the
        ;; binary write side to Emacs would otherwise hide an invalid requested
        ;; encoding until the next process write.
        (check-coding-system decoding)
        (check-coding-system effective-encoding)
        (funcall orig-fun process decoding 'binary)
        (process-put process :tramp-rpc-coding
                     (cons decoding effective-encoding)))
    (funcall orig-fun process decoding encoding)))

(defun tramp-rpc--process-coding-system-advice (orig-fun process)
  "Return a relay's requested coding pair rather than its binary write side.
ORIG-FUN is the original advised function.
PROCESS is the process being handled."
  (or (and (tramp-rpc--process-coding-advised-p process)
           (process-get process :tramp-rpc-coding))
      (funcall orig-fun process)))

;; ============================================================================
;; Process I/O handler
;; ============================================================================

(defun tramp-rpc--resolve-process (process)
  "Return the process object denoted by PROCESS, or nil."
  (cond
   ((processp process) process)
   ((bufferp process) (get-buffer-process process))
   ((stringp process)
    (when-let* ((buffer (get-buffer process)))
      (get-buffer-process buffer)))))

(defun tramp-rpc--send-managed-process-string (process string operation)
  "Send STRING to RPC-managed PROCESS for OPERATION.
Return `not-managed' when PROCESS must use the native handler."
  (let ((proc (tramp-rpc--managed-send-process process)))
    (cond
     ((not proc) 'not-managed)
     ((process-get proc :tramp-rpc-pty)
      (let ((vec (process-get proc :tramp-rpc-vec))
            (pid (process-get proc :tramp-rpc-pid)))
        (tramp-rpc--debug "%s PTY pid=%s len=%d" operation pid (length string))
        (tramp-rpc--call
         vec "process.write_pty"
         `((pid . ,pid)
           (data . ,(msgpack-bin-make
                     (tramp-rpc--encode-process-input proc string))))
         (process-get proc :tramp-rpc-connection))
        nil))
     (t
      (tramp-rpc--persist-resume proc)
      (let ((vec (process-get proc :tramp-rpc-vec))
            (pid (process-get proc :tramp-rpc-pid)))
        (tramp-rpc--debug "%s pipe pid=%s len=%d" operation pid (length string))
        (tramp-rpc--write-remote-process
         vec pid (tramp-rpc--encode-process-input proc string) proc)
        (when tramp-rpc-synchronous-pipe-writes
          (tramp-rpc--drain-write-queue vec pid proc)))))))

(defun tramp-rpc--managed-send-process (process)
  "Return PROCESS's RPC-managed process, or nil when native delivery is needed."
  (when-let* ((proc (tramp-rpc--resolve-process process)))
    (and (not (process-get proc :tramp-rpc-direct-ssh))
         (process-get proc :tramp-rpc-pid)
         (process-get proc :tramp-rpc-vec)
         proc)))

(defun tramp-rpc-handle-process-send-string (process string)
  "Send STRING to the TRAMP-RPC PROCESS."
  (when (eq (tramp-rpc--send-managed-process-string
             process string "SEND-STRING")
            'not-managed)
    (tramp-run-real-handler #'process-send-string (list process string))))

(defun tramp-rpc-handle-process-send-region (process start end)
  "Handler for `process-send-region' for TRAMP-RPC processes.
PROCESS is the process being handled.
START and END are buffer positions delimiting the text to send."
  (if-let* ((proc (tramp-rpc--managed-send-process process)))
      (tramp-rpc--send-managed-process-string
       proc (buffer-substring-no-properties start end) "SEND-REGION")
    ;; Preserve native region delivery for bypasses and non-RPC processes.
    (tramp-run-real-handler #'process-send-region
                            (list process start end))))

(defun tramp-rpc-handle-process-send-eof (&optional process)
  "Handler for `process-send-eof' for TRAMP-RPC processes.
PROCESS is the process being handled."
  ;; When closing a local cat relay, bypass this handler entirely so
  ;; the EOF reaches the local process rather than the remote one.
  (if tramp-rpc--closing-local-relay
      (tramp-run-real-handler #'process-send-eof (and process (list process)))
    (let ((proc (or process (get-buffer-process (current-buffer)))))
      (cond
       ;; Direct SSH PTY - use normal process-send-eof
       ((and proc (process-get proc :tramp-rpc-direct-ssh))
         (tramp-run-real-handler #'process-send-eof (and process (list process))))
       ;; RPC-managed process
       ((and proc
             (process-get proc :tramp-rpc-pid)
             (process-get proc :tramp-rpc-vec))
        (let ((pid (process-get proc :tramp-rpc-pid))
              (vec (process-get proc :tramp-rpc-vec)))
          ;; Only try to send EOF if the process hasn't already exited.
          ;; Short-lived processes (like git apply) may exit before we call
          ;; process-send-eof, which is fine - stdin was already closed on exit.
          (unless (or (process-get proc :tramp-rpc-exited)
                      (not (process-live-p proc)))
            (if (process-get proc :tramp-rpc-pty)
                ;; PTY processes: send Ctrl-D (EOF character) via the PTY.
                (let ((eof-char (string ?\C-d))) ; ASCII 4 = Ctrl-D
                  (tramp-rpc--call vec "process.write_pty"
                                   `((pid . ,pid)
                                     (data . ,(msgpack-bin-make eof-char)))
                                   (process-get proc :tramp-rpc-connection)))
              ;; Pipe processes: a queue failure must reach the caller.
              (progn
                (tramp-rpc--persist-resume proc)
                (tramp-rpc--close-remote-stdin vec pid proc))))))
       ;; Not a tramp-rpc process
       (t (tramp-run-real-handler #'process-send-eof (and process (list process))))))))

(defun tramp-rpc-handle-signal-process (process sigcode &optional remote current-group)
  "Handler for `signal-process' of TRAMP-RPC processes.
It will be added to `signal-process-functions'.
PROCESS is the process object or remote PID being handled.
SIGCODE identifies the signal to send.  REMOTE identifies the host when
PROCESS is a PID.  CURRENT-GROUP selects an RPC PTY's foreground job;
`lambda' skips the signal when the terminal's leader owns the foreground."
  (when (stringp process)
    (setq process
          (or (get-process process)
              (and (string-match-p (rx bol (+ digit) eol) process)
                   (string-to-number process)))))
  (let (pid vec rpc-process)
    (cond
     ((processp process)
      (setq pid (process-get process :tramp-rpc-pid)
            vec (process-get process :tramp-rpc-vec)
            rpc-process process))
     ((and (numberp process)
           (stringp remote)
           (tramp-rpc--managed-file-name-p remote))
      (setq pid process
            vec (tramp-dissect-file-name remote))))
    (when (and pid vec)
      (let (connection)
        (condition-case err
            (progn
              (when rpc-process
                (tramp-rpc--persist-resume rpc-process)
                (setq connection (process-get rpc-process :tramp-rpc-connection)))
              (let ((reason (tramp-rpc--signal-reason "signal-process" rpc-process)))
                (cond
                 ;; A numeric PID names an arbitrary remote OS process, not an
                 ;; entry in the RPC server's managed-process registry.
                 ((not rpc-process)
                  (tramp-rpc--call vec "process.signal"
                                   `((pid . ,pid) (signal . ,sigcode)
                                     (reason . ,reason))))
                 ;; Use PTY kill for PTY processes, regular kill for pipes.
                 ((process-get rpc-process :tramp-rpc-pty)
                  (tramp-rpc--call vec "process.kill_pty"
                                   (append `((pid . ,pid) (signal . ,sigcode)
                                             (reason . ,reason))
                                           (when current-group
                                             `((group . ,(if (eq current-group 'lambda)
                                                             "foreground_unless_leader"
                                                           "foreground")))))
                                   connection))
                 (t
                  (tramp-rpc--kill-remote-process
                   vec pid sigcode connection reason))))
              0) ; Return 0 for success.
          (error
           ;; If the user asked to forcibly kill a suspended pipe relay and
           ;; reconnecting failed, delete the local relay so its sentinel
           ;; records the discard for the next reattach rather than silently
           ;; leaving the process running.
           (if (and rpc-process
                    (process-get rpc-process :tramp-rpc-suspended)
                    (not (process-get rpc-process :tramp-rpc-pty))
                    (memq sigcode '(9 KILL SIGKILL))
                    (process-live-p rpc-process))
               (progn
                 (delete-process rpc-process)
                 0)
             (message "tramp-rpc: Error signaling process: %s" err)
             -1)))))))

(defun tramp-rpc-handle-interrupt-process (&optional process current-group)
  "Interrupt TRAMP-RPC PROCESS remotely, for `interrupt-process-functions'.
The default would signal the local relay, which ends it and, through its
sentinel, kills the remote process instead of interrupting it.  A direct SSH
PTY gets the interrupt character, like a terminal.  PROCESS can be a
process, a buffer, a process or buffer name, or nil for the current buffer.
CURRENT-GROUP selects the foreground job for RPC PTYs, as in
`interrupt-process'.  Return nil for other processes."
  (when-let* ((proc (if process
                        (or (and (stringp process) (get-process process))
                            (tramp-rpc--resolve-process process))
                      (get-buffer-process (current-buffer))))
              ((or (process-get proc :tramp-rpc-direct-ssh)
                   (process-get proc :tramp-rpc-pid))))
    (unless (process-live-p proc)
      (error "Process %s is not active" (process-name proc)))
    (if (process-get proc :tramp-rpc-direct-ssh)
        (process-send-string proc (string ?\C-c))
      (unless (eq 0 (tramp-rpc-handle-signal-process proc 2 nil current-group))
        (signal 'remote-file-error '("Failed to interrupt remote process"))))
    t))

;; ============================================================================
;; Process metadata handlers
;; ============================================================================

(defun tramp-rpc-handle-process-status (process)
  "Handler for `process-status' for TRAMP-RPC processes.
PROCESS is the process being handled."
  (if (and (processp process) (process-get process :tramp-rpc-pid))
      (cond
       ;; Use the real handler to check local relay liveness, not
       ;; `process-live-p' (which would recurse).  Do not perform synchronous
       ;; remote status RPCs here: callers such as mode-line redisplay,
       ;; Flymake, and LSP process management may ask for process status while
       ;; the user is typing.  The relay stays live until the remote output has
       ;; been delivered, so the remote exit status only applies after that.
       ((and (not (process-get process :tramp-rpc-exited))
             (memq (tramp-run-real-handler #'process-status (list process))
	           '(run open listen connect)))
	'run)
       ;; A remote signal death is reported as `signal', matching local
       ;; processes.  Callers such as LSP and compile branch on this.
       ((integerp (process-get process :tramp-rpc-exit-signal)) 'signal)
       (t 'exit))
    (tramp-run-real-handler #'process-status (list process))))

(defun tramp-rpc-handle-process-exit-status (process)
  "Handler for `process-exit-status' for TRAMP-RPC processes.
PROCESS is the process being handled.  Signal deaths report the signal
number, like local processes."
  (if (and (processp process) (process-get process :tramp-rpc-pid))
      (or (process-get process :tramp-rpc-exit-signal)
          (process-get process :tramp-rpc-exit-code)
          0)
    (tramp-run-real-handler #'process-exit-status (list process))))

(defun tramp-rpc-handle-process-command (process)
  "Handler for `process-command' to return stored command for PTY processes.
PROCESS is the process being handled."
  (if (and (processp process) (process-get process :tramp-rpc-command))
      (process-get process :tramp-rpc-command)
    (tramp-run-real-handler #'process-command (list process))))

(defun tramp-rpc-handle-process-tty-name (process &optional stream)
  "Handler for `process-tty-name' to return stored TTY name for PTY processes.
For TRAMP-RPC PTY processes, return the remote TTY name stored during creation.
For direct SSH PTY processes, use the original function (returns local PTY).
PROCESS is the process being handled.
STREAM is the output stream being handled."
  (if (and (processp process)
           (process-get process :tramp-rpc-pty)
           (not (process-get process :tramp-rpc-direct-ssh)))
      (process-get process :tramp-rpc-tty-name)
    (tramp-run-real-handler #'process-tty-name (list process stream))))

(defun tramp-rpc-handle-set-process-sentinel (process sentinel)
  "Handler for `set-process-sentinel' for TRAMP-RPC processes.
Replacing tramp-rpc's own sentinel would lose the remote exit status and the
remote cleanup, so store SENTINEL as the caller's sentinel that it calls.
PROCESS is the process being handled."
  (if (and (processp process) (process-get process :tramp-rpc-own-sentinel))
      (progn
        (process-put process :tramp-rpc-user-sentinel sentinel)
        sentinel)
    (tramp-run-real-handler #'set-process-sentinel (list process sentinel))))

(defun tramp-rpc-handle-process-sentinel (process)
  "Handler for `process-sentinel' for TRAMP-RPC processes.
Return the caller's sentinel of PROCESS, or `ignore' when there is none:
tramp-rpc never runs the default sentinel."
  (if (and (processp process) (process-get process :tramp-rpc-own-sentinel))
      (or (process-get process :tramp-rpc-user-sentinel) #'ignore)
    (tramp-run-real-handler #'process-sentinel (list process))))

;; ============================================================================
;; VC integration handler
;; ============================================================================

;; VC backends like vc-git-state use process-file internally, but they don't
;; set default-directory to the remote file's directory. This means process-file
;; runs locally instead of going through our tramp handler. We fix this by
;; advising vc-call-backend to set default-directory when the file is remote.

(defun tramp-rpc--vc-call-backend-file-name-for-operation
    (_operation _backend function-name &rest args)
  "Helper function for `vc-call-backend' handler.
FUNCTION-NAME names the function being checked.
ARGS contains the original function arguments."
  (or (and ;; Operations that take a file and may call process-file
           (memq function-name '(registered state state-heuristic dir-status-files
                                 working-revision previous-revision next-revision
                                 responsible-p))
	   (stringp (car args)) (car args))
      ""))

(defun tramp-rpc-handle-vc-call-backend (backend function-name &rest args)
  "Handler for `vc-call-backend' for TRAMP files correctly.
When FUNCTION-NAME is an operation that takes a file argument and that file is
a TRAMP path, ensure `default-directory' is set to the file's directory so that
`process-file' calls are routed through the TRAMP handler.
BACKEND is the VC backend."
  (let ((default-directory (file-name-directory (car args))))
    (tramp-run-real-handler
     #'vc-call-backend (append `(,backend ,function-name) args))))

(defun tramp-rpc--vc-exec-after-real (code okstatus proc)
  "Call the real `vc-exec-after' with the arity this Emacs supports.
CODE is the process exit code.
OKSTATUS lists successful exit statuses.
PROC is the process being handled."
  (tramp-run-real-handler
   #'vc-exec-after
   (if (and proc (>= (cdr (func-arity #'vc-exec-after)) 3))
       (list code okstatus proc)       ; Emacs 31+
     (list code okstatus))))           ; Emacs 30

(defun tramp-rpc-handle-vc-exec-after (code &optional okstatus proc)
  "Handler for `vc-exec-after' to handle TRAMP-RPC relay processes.

Some native-compiled VC functions can observe the raw local relay process
state instead of the logical state provided by the `process-status' handler.  A
short-lived remote command can leave the local cat relay in a non-`run' and
non-`exit' state while TRAMP-RPC has already recorded the remote exit.  The
stock `vc-exec-after' then signals \"Unexpected process state\".  For
TRAMP-RPC processes, reproduce `vc-exec-after' using the logical process
state.
CODE is the process exit code.
OKSTATUS lists successful exit statuses.
PROC is the process being handled."
  (let ((proc (or proc (get-buffer-process (current-buffer)))))
    (if (and (processp proc)
             (process-get proc :tramp-rpc-pid))
        (let ((status (cond
                       ((process-get proc :tramp-rpc-exited) 'exit)
                       ((memq (process-status proc) '(run open listen connect)) 'run)
                       (t 'exit))))
          (cond
           ((eq status 'exit)
            ;; Match `vc-exec-after': drain pending output before the next VC
            ;; stage.  Use zero-timeout accepts so we drain what is immediately
            ;; available without blocking callers such as Dired/diff-hl that
            ;; run with `inhibit-quit' bound; Emacs 30 warns about blocking
            ;; `accept-process-output' in that context.
            (while (accept-process-output proc 0 nil t))
            (when (cond
                   ((null okstatus) t)
                   ((processp okstatus) (zerop (process-exit-status okstatus))) ; Emacs 30
                   ((integerp okstatus) (<= (process-exit-status proc) okstatus))) ; Emacs 31+
              (if (functionp code) (funcall code) (eval code t))))
           ((eq status 'run)
            (vc-set-mode-line-busy-indicator)
            (letrec ((fun (lambda (p _msg)
                            (remove-function (process-sentinel p) fun)
                            (when-let* ((buf (process-buffer p))
                                        (_ (buffer-live-p buf)))
                              (with-current-buffer buf
                                (tramp-rpc-handle-vc-exec-after code okstatus p))))))
              (add-function :after (process-sentinel proc) fun)))
           (t
            (tramp-rpc--vc-exec-after-real code okstatus proc))))
      (tramp-rpc--vc-exec-after-real code okstatus proc)))
  nil)

;; ============================================================================
;; Python shell integration
;; ============================================================================

(defun tramp-rpc-handle-python-shell--tramp-with-environment
    (_vec extraenv bodyfun)
  "Run Python shell BODYFUN without tramp-sh environment refresh for RPC.

`python-shell--tramp-with-environment' assumes that every TRAMP connection
has an interactive shell and refreshes environment variables by calling
`tramp-send-command'.  A tramp-rpc connection process is the MessagePack RPC
server, not a shell, so sending shell snippets to it can block commands such as
`run-python'.  For rpc connections, keep the requested environment in a
dynamic `tramp-remote-process-environment' binding and let tramp-rpc's process
handlers pass it directly to the server.
EXTRAENV is a list of extra environment bindings."
  (let ((tramp-remote-process-environment
         (append extraenv tramp-remote-process-environment)))
    (funcall bodyfun)))

(defun tramp-rpc-handle-python-shell--tramp-with-environment-compat
    (orig-fun vec extraenv bodyfun)
  "Compatibility advice for older Tramp versions.

Tramp 2.8.2 adds `tramp-file-name' as ARG-TYPE for
`tramp-add-external-operation', which lets
`python-shell--tramp-with-environment' be registered as a regular Tramp
external operation.  Until tramp-rpc can require Tramp 2.8.2, keep this
fallback so released Tramp versions do not fail when python.el is loaded.
ORIG-FUN is the original advised function.
VEC is the TRAMP connection vector.
EXTRAENV is a list of extra environment bindings.
BODYFUN performs the wrapped operation."
  (if (tramp-rpc-file-name-p vec)
      (tramp-rpc-handle-python-shell--tramp-with-environment
       vec extraenv bodyfun)
    (funcall orig-fun vec extraenv bodyfun)))

(defun tramp-rpc--python-tramp-file-name-external-operation-p ()
  "Return non-nil if Tramp supports `tramp-file-name' external ARG-TYPE."
  (let ((tramp-file-name-for-operation-external
         (cons '(tramp-rpc--external-operation-probe . tramp-file-name)
               tramp-file-name-for-operation-external))
        (debug-ignored-errors (cons 'remote-file-error debug-ignored-errors)))
    (condition-case nil
        (stringp
         (tramp-file-name-for-operation
          'tramp-rpc--external-operation-probe
          (make-tramp-file-name :method "rpc" :host "host" :localname "/")))
      (remote-file-error nil))))

;; ============================================================================
;; Eglot integration
;; ============================================================================

;; Eglot wraps remote commands with `/bin/sh -c "stty raw > /dev/null; cmd"`
;; to disable line buffering. This doesn't work with tramp-rpc because:
;; 1. Our pipe processes don't have a TTY, so stty fails
;; 2. We don't need this workaround - our RPC handles binary data correctly
;;
;; This handler bypasses the shell wrapper for tramp-rpc connections.

(defun tramp-rpc-handle-eglot--cmd (contact)
  "Handler for `eglot--cmd' to avoid shell wrapping for tramp-rpc.
For tramp-rpc connections, return CONTACT directly without wrapping
in a shell command.  This is safe because tramp-rpc uses pipes (not PTYs)
and handles binary data correctly."
  (if (tramp-rpc-file-name-p default-directory)
      contact
    (tramp-run-real-handler 'eglot--cmd (list contact))))

;; ============================================================================
;; Magit: force pipe mode for stdin piping
;; ============================================================================

;; When `magit-tramp-pipe-stty-settings' is `pty', magit forces PTY mode for
;; all remote processes, including `git apply' which reads a patch from stdin.
;; On a PTY, `process-send-eof' sends Ctrl-D instead of closing the pipe.
;; Ctrl-D only signals EOF when the line buffer is empty; if the patch data
;; doesn't end at a line boundary the first Ctrl-D just flushes the buffer
;; and git waits for more input — hanging Emacs.
;;
;; The `pty' workaround exists for tramp-sh (#4720, #5220) where pipe stty
;; settings broke hunk staging.  tramp-rpc doesn't need it: stdin data goes
;; via RPC (pipe processes) or direct SSH pipes, both of which handle EOF
;; correctly.  This handler forces pipe mode only for tramp-rpc connections
;; when input will be piped, leaving other TRAMP methods untouched.

;; Declared special so the dynamic let-binding in the handler below
;; is not flagged as an unused lexical variable by the byte-compiler.
(defvar magit-tramp-pipe-stty-settings)

(defun tramp-rpc-handle-magit-start-process (program &optional input &rest args)
  "Force pipe mode for tramp-rpc when INPUT will be piped to the process.
PTY mode breaks stdin piping because `process-send-eof' sends Ctrl-D
which does not close the pipe — git waits for more input forever.
PROGRAM is the executable name."
  (if input
      ;; Let-bind magit-tramp-pipe-stty-settings to "" so that
      ;; magit-start-process sets process-connection-type to nil (pipe).
      (let ((magit-tramp-pipe-stty-settings ""))
	(tramp-run-real-handler
	 'magit-start-process (append `(,program ,input) args)))
    (tramp-run-real-handler
     'magit-start-process (append `(,program ,input) args))))

;; ============================================================================
;; vc-dir stale-process guard
;; ============================================================================

;; `vc-dir-busy' tests (get-buffer-process vc-dir-process-buffer).
;; In Emacs, `get-buffer-process' returns ANY process associated with the
;; buffer -- including exited ones -- as long as `delete-process' has not
;; been called.  Normally `tramp-rpc--pipe-relay-sentinel' deletes the exited
;; relay, but if its timer hasn't fired yet (or if the cat relay got stuck),
;; the stale process causes "Another update process is in progress".
;; This handler acts as a safety net: before `vc-dir-refresh' checks the
;; busy flag, we delete any exited tramp-rpc relay process from the buffer.

(defun tramp-rpc--vc-dir-refresh-file-name-for-operation
    (_operation)
  "Helper function for `vc-dir-refresh' handler."
  (if (and (bound-and-true-p vc-dir-process-buffer)
           (buffer-live-p vc-dir-process-buffer))
      (tramp-get-default-directory vc-dir-process-buffer)
      ""))

(defun tramp-rpc-handle-vc-dir-refresh ()
  "Handler for `vc-dir-refresh' to clean up stale TRAMP-RPC relay processes.
If the `vc-dir' process buffer has a tramp-rpc cat relay that has already
exited (remote side finished), delete it so the refresh can proceed."
  (let ((proc (get-buffer-process vc-dir-process-buffer)))
    (when (and proc
               (process-get proc :tramp-rpc-pid)
               (or (process-get proc :tramp-rpc-exited)
                   (not (process-live-p proc))))
      (tramp-rpc--forget-managed-process proc)
      (delete-process proc)))
  (tramp-run-real-handler 'vc-dir-refresh nil))

;; ============================================================================
;; Install and uninstall handler
;; ============================================================================

(defun tramp-rpc-handler-install ()
  "Install all process handler for tramp-rpc."
  (unless (advice-member-p #'tramp-rpc--set-process-coding-system-advice
                           'set-process-coding-system)
    (advice-add 'set-process-coding-system :around
                #'tramp-rpc--set-process-coding-system-advice))
  (unless (advice-member-p #'tramp-rpc--process-coding-system-advice
                           'process-coding-system)
    (advice-add 'process-coding-system :around
                #'tramp-rpc--process-coding-system-advice))
  (tramp-rpc--add-external-operation
     'process-send-string
     #'tramp-rpc-handle-process-send-string 'tramp-rpc 'process)
    (tramp-rpc--add-external-operation
     'process-send-region
     #'tramp-rpc-handle-process-send-region 'tramp-rpc 'process)
  (tramp-rpc--add-external-operation
     'process-send-eof
     #'tramp-rpc-handle-process-send-eof 'tramp-rpc 'process)
  ;; This must be before `tramp-signal-process'.  Since tramp.el is
  ;; required, this is guaranteed.
  (add-hook 'signal-process-functions #'tramp-rpc-handle-signal-process)
  ;; Likewise before `tramp-interrupt-process'.
  (add-hook 'interrupt-process-functions #'tramp-rpc-handle-interrupt-process)
  (tramp-rpc--add-external-operation
     'process-status
     #'tramp-rpc-handle-process-status 'tramp-rpc 'process)
    (tramp-rpc--add-external-operation
     'process-exit-status
     #'tramp-rpc-handle-process-exit-status 'tramp-rpc 'process)
    (tramp-rpc--add-external-operation
     'process-command
     #'tramp-rpc-handle-process-command 'tramp-rpc 'process)
  (tramp-rpc--add-external-operation
     'process-tty-name
     #'tramp-rpc-handle-process-tty-name 'tramp-rpc 'process)
  (tramp-rpc--add-external-operation
     'set-process-sentinel
     #'tramp-rpc-handle-set-process-sentinel 'tramp-rpc 'process)
  (tramp-rpc--add-external-operation
     'process-sentinel
     #'tramp-rpc-handle-process-sentinel 'tramp-rpc 'process)
  (tramp-rpc--add-external-operation
     'vc-call-backend
     #'tramp-rpc-handle-vc-call-backend 'tramp-rpc
     #'tramp-rpc--vc-call-backend-file-name-for-operation)
  (tramp-rpc--add-external-operation
     'vc-exec-after
     #'tramp-rpc-handle-vc-exec-after 'tramp-rpc 'default-directory)
  (tramp-rpc--add-external-operation
   'vc-dir-refresh
   #'tramp-rpc-handle-vc-dir-refresh 'tramp-rpc
   #'tramp-rpc--vc-dir-refresh-file-name-for-operation))

(defun tramp-rpc-advice-install-optional-handlers ()
  "Install handlers for loaded optional integration packages."
  (when (featurep 'python)
      (if (tramp-rpc--python-tramp-file-name-external-operation-p)
          (condition-case err
              (tramp-rpc--add-external-operation
               'python-shell--tramp-with-environment
               #'tramp-rpc-handle-python-shell--tramp-with-environment
               'tramp-rpc 'tramp-file-name)
            (remote-file-error
             (signal (car err) (cdr err))))
        ;; Compatibility fallback for Tramp < 2.8.2.  Remove this advice
        ;; path once tramp-rpc can require a Tramp release supporting
        ;; `tramp-file-name' ARG-TYPE for external operations.
        (unless (advice-member-p
                 #'tramp-rpc-handle-python-shell--tramp-with-environment-compat
                 'python-shell--tramp-with-environment)
          (advice-add
           'python-shell--tramp-with-environment
           :around
           #'tramp-rpc-handle-python-shell--tramp-with-environment-compat))))
  (when (featurep 'eglot)
    (tramp-rpc--add-external-operation
       'eglot--cmd
       #'tramp-rpc-handle-eglot--cmd 'tramp-rpc 'default-directory))
  (when (featurep 'magit-process)
    (tramp-rpc--add-external-operation
       'magit-start-process
       #'tramp-rpc-handle-magit-start-process 'tramp-rpc 'default-directory)))

(defun tramp-rpc-handler-remove ()
  "Remove all process handler installed by tramp-rpc."
  (advice-remove 'set-process-coding-system
                 #'tramp-rpc--set-process-coding-system-advice)
  (advice-remove 'process-coding-system
                 #'tramp-rpc--process-coding-system-advice)
  (tramp-rpc--remove-external-operation 'process-send-string 'tramp-rpc)
  (tramp-rpc--remove-external-operation 'process-send-region 'tramp-rpc)
  (tramp-rpc--remove-external-operation 'process-send-eof 'tramp-rpc)
  (remove-hook 'signal-process-functions #'tramp-rpc-handle-signal-process)
  (remove-hook 'interrupt-process-functions #'tramp-rpc-handle-interrupt-process)
  (tramp-rpc--remove-external-operation 'process-status 'tramp-rpc)
  (tramp-rpc--remove-external-operation 'process-exit-status 'tramp-rpc)
  (tramp-rpc--remove-external-operation 'process-command 'tramp-rpc)
  (tramp-rpc--remove-external-operation 'process-tty-name 'tramp-rpc)
  (tramp-rpc--remove-external-operation 'set-process-sentinel 'tramp-rpc)
  (tramp-rpc--remove-external-operation 'process-sentinel 'tramp-rpc)
  (tramp-rpc--remove-external-operation 'vc-call-backend 'tramp-rpc)
  (tramp-rpc--remove-external-operation 'vc-exec-after 'tramp-rpc)
  (tramp-rpc--remove-external-operation
   'python-shell--tramp-with-environment 'tramp-rpc)
  (when (fboundp 'python-shell--tramp-with-environment)
    (advice-remove
     'python-shell--tramp-with-environment
     #'tramp-rpc-handle-python-shell--tramp-with-environment-compat))
  (tramp-rpc--remove-external-operation 'eglot--cmd 'tramp-rpc)
  (tramp-rpc--remove-external-operation 'magit-start-process 'tramp-rpc)
  (tramp-rpc--remove-external-operation 'vc-dir-refresh 'tramp-rpc))


;; ============================================================================
;; Unload support
;; ============================================================================

(defun tramp-rpc-advice-unload-function ()
  "Unload function for tramp-rpc-advice.
Removes handler."
  ;; Remove all handler.
  (tramp-rpc-handler-remove)
  ;; Return nil to allow normal unload to proceed
  nil)

(provide 'tramp-rpc-advice)
;;; tramp-rpc-advice.el ends here
