;;; tramp-rpc-process.el --- Async and PTY process support for TRAMP-RPC -*- lexical-binding: t; -*-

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

;; This file provides async (pipe) and PTY process support for tramp-rpc.
;; It handles:
;; - Starting remote processes (pipe and PTY modes)
;; - Server-pushed output and exit notifications for pipe and RPC PTY
;;   processes (used by LSP, compilation, terminals)
;; - PTY process support via direct SSH or RPC
;; - Terminal resize handling for vterm/eat/shell-mode
;; - Process write queuing and serialization

;;; Code:

(require 'cl-lib)
(require 'nadvice)
(require 'msgpack)
(require 'tramp)
(require 'tramp-sh)
(require 'tramp-rpc-protocol)
(require 'tramp-rpc-connection)
(require 'tramp-rpc-transport)


;; Silence byte-compiler warnings for variables defined in vterm / deploy
(defvar vterm-copy-mode)
(defvar vterm-min-window-width)
(defvar tramp-rpc-deploy-auto-deploy)

;; Emitted inside the autoload form in tramp-rpc.el.
(declare-function tramp-rpc-file-name-p "tramp-rpc")
(declare-function tramp-rpc-protocol-signal-description "tramp-rpc-protocol"
                  (signal &optional os))
(declare-function tramp-rpc--cached-system-info "tramp-rpc-transport" (vec))
(declare-function tramp-rpc--persist-session-id "tramp-rpc-transport" (vec binary-path))
(declare-function tramp-rpc--persist-session-prefix "tramp-rpc-transport" (vec))

;; ============================================================================
;; Process tracking state
;; ============================================================================

(defmacro tramp-rpc--best-effort (&rest body)
  "Run BODY for teardown and log failures instead of hiding them.
Best-effort cleanup must not replace an active transport or process error, but
unexpected failures remain visible in TRAMP-RPC debug output."
  (declare (indent 0) (debug t))
  `(condition-case err
       (progn ,@body)
     (error
      (tramp-rpc--debug "best-effort cleanup failed in %S: %s"
                        ',(car body) (error-message-string err))
      nil)))

(defconst tramp-rpc--native-process-send-string
  (advice--cd*r (symbol-function 'process-send-string))
  "Unadvised `process-send-string' used to feed local output relays.
Strip existing advice as well: another TRAMP backend may already have
installed process routing before this module loads.")

(defun tramp-rpc--send-local-relay-string (relay string)
  "Write STRING to local output RELAY without process routing.
A blocked write can run filters and timers which write to the remote
process.  Bypassing advice only for this call, rather than dynamically
suppressing routing, keeps those nested writes remote."
  (funcall tramp-rpc--native-process-send-string relay string))

(defvar tramp-rpc--closing-local-relay nil
  "Non-nil while sending EOF to a local cat relay process.
Tells the `process-send-eof' advice to call the original function
instead of routing to the remote process.")

(defcustom tramp-rpc-synchronous-pipe-writes nil
  "Whether pipe process writes wait for remote acknowledgement.
When nil, `process-send-string' and `process-send-region' enqueue ordered
writes and return without a network round trip.  Asynchronous failures are
reported by the next write or by a flush operation such as
`process-send-eof'.  When non-nil, every write drains its queue before
returning, providing immediate error reporting at the cost of one or more
round trips."
  :type 'boolean
  :group 'tramp-rpc)

(defvar tramp-rpc--async-processes (make-hash-table :test 'eq)
  "Hash table mapping local relay processes to their remote process info.
Value is a plist with :vec, :pid, :connection-process, :delivery-timer,
:stderr-buffer.")

(defvar tramp-rpc--pty-processes (make-hash-table :test 'eq)
  "Hash table mapping local relay processes to their remote PTY process info.
Value is a plist with :vec, :pid.")

(defun tramp-rpc--track-managed-process
    (process vec pid connection pty &optional stderr-buffer stderr-process)
  "Register PROCESS with PID on VEC using its starting CONNECTION.
PTY selects the RPC PTY index; direct SSH PTYs are registered separately.
STDERR-BUFFER and STDERR-PROCESS identify the optional separate stderr relay.
Terminal status remains on PROCESS after its live index entry is removed."
  (process-put process :tramp-rpc-vec vec)
  (process-put process :tramp-rpc-pid pid)
  (process-put process :tramp-rpc-connection connection)
  (process-put process :tramp-rpc-connection-process
               (tramp-rpc-connection-process connection))
  (when pty (process-put process :tramp-rpc-pty t))
  (puthash process
           (list :vec vec :pid pid
                 :connection-process (tramp-rpc-connection-process connection)
                 :rpc-pty pty :stderr-buffer stderr-buffer
                 :stderr-process stderr-process :pending-output nil
                 :pending-exit nil :delivery-timer nil)
           (if pty tramp-rpc--pty-processes tramp-rpc--async-processes)))

(defun tramp-rpc--forget-managed-process (process)
  "Release PROCESS's live indexes and timers, retaining its terminal status."
  (dolist (table (list tramp-rpc--async-processes tramp-rpc--pty-processes))
    (tramp-rpc--cancel-process-timers table process)
    (remhash process table)))

(defvar tramp-rpc--process-write-queues (make-hash-table :test 'equal)
  "Hash table mapping (connection process . remote PID) to write queue state.
Value is a plist with :vec, :connection, :connection-process, :owner-process,
:pending, :current, :writing, and :failure.")

(defcustom tramp-rpc-write-queue-drain-timeout 5.0
  "Seconds to wait for queued process writes before signaling an error."
  :type 'number
  :group 'tramp-rpc)

(defun tramp-rpc--schedule-process-timer (table process timer-key function &rest args)
  "Schedule FUNCTION in PROCESS's TIMER-KEY slot in TABLE.
A callback that runs after cleanup sees no tracking entry and cannot
reschedule itself."
  (when-let* ((info (gethash process table)))
    (when-let* ((old (plist-get info timer-key)))
      (cancel-timer old))
    (let (timer)
      (setq timer
            (run-at-time
             0 nil
             (lambda ()
               (when-let* ((current (gethash process table))
                           ((eq timer (plist-get current timer-key))))
                 (puthash process (plist-put current timer-key nil) table)
                 (apply function args)))))
      (puthash process (plist-put info timer-key timer) table)
      (when tramp-rpc--process-timer-recorder
        (funcall tramp-rpc--process-timer-recorder
                 timer table process timer-key))
      timer)))

(defun tramp-rpc--cancel-process-timers (table process)
  "Cancel and clear PROCESS's delivery timer in TABLE."
  (when-let* ((info (gethash process table)))
    (when-let* ((timer (plist-get info :delivery-timer)))
      (cancel-timer timer)
      (setq info (plist-put info :delivery-timer nil)))
    (puthash process info table)))

(define-error 'tramp-rpc-process-write-error
  "TRAMP-RPC process write failed" 'remote-file-error)


(defun tramp-rpc--process-write-queue-key (vec pid &optional connection)
  "Return the write queue key for VEC and remote PID.
CONNECTION is the captured RPC connection process."
  (list (or connection
            (tramp-rpc--connection-transport (tramp-rpc--get-connection vec))
            vec)
        pid))

(defun tramp-rpc--process-write-queue-current-p (queue)
  "Return non-nil when QUEUE still belongs to VEC's current connection."
  (let ((connection (plist-get queue :connection-process))
        (current (tramp-rpc--get-connection (plist-get queue :vec))))
    (and connection current
         (eq connection (tramp-rpc-connection-process current)))))

(defun tramp-rpc--process-write-queue-live-p (queue)
  "Return non-nil when QUEUE still owns live local and RPC processes."
  (let ((connection (plist-get queue :connection-process))
        (owner (plist-get queue :owner-process)))
    (and queue
         (or (not (processp connection)) (process-live-p connection))
         (or (not (processp owner)) (process-live-p owner)))))

(defun tramp-rpc--process-write-data-bytes (data)
  "Return already-encoded DATA as a unibyte string for the server.
The process I/O handlers perform the requested input encoding before DATA
enters the queue.  Keep this helper byte-preserving so queued data cannot be
encoded a second time."
  (if (multibyte-string-p data)
      (encode-coding-string data 'binary)
    data))

(defun tramp-rpc--process-coding (process)
  "Return PROCESS's public (DECODING . ENCODING) coding pair."
  (or (process-get process :tramp-rpc-coding)
      (cons (car default-process-coding-system)
            (cdr default-process-coding-system))))

(defun tramp-rpc--encode-process-input (process data)
  "Encode DATA once with PROCESS's public encoding coding system.
Return raw unibyte bytes suitable for MessagePack bin payloads."
  ;; Coding unibyte input preserves arbitrary bytes for binary and
  ;; no-conversion, while Latin-1 and UTF-8 apply their normal semantics.
  (encode-coding-string data (cdr (tramp-rpc--process-coding process))))

(defun tramp-rpc--start-cat-relays (name buffer stderr-buffer cleanup)
  "Start local cat relays for NAME, BUFFER, and STDERR-BUFFER.
If relay construction fails, delete any relay already created and call CLEANUP
before propagating the original error.
Return (STDOUT-PROCESS . STDERR-PROCESS)."
  (let ((default-directory (default-toplevel-value 'temporary-file-directory))
        (exec-path (default-toplevel-value 'exec-path))
        (process-environment (default-toplevel-value 'process-environment))
        stdout-process stderr-process complete)
    (unwind-protect
        (prog1
            (progn
              (let ((process-connection-type nil))
                (setq stdout-process
                      (start-process name buffer "cat")))
              (when stderr-buffer
                (let ((process-connection-type nil))
                  (setq stderr-process
                        (start-process (format "%s-stderr" name)
                                       stderr-buffer "cat")))
                (set-process-query-on-exit-flag stderr-process nil))
              (cons stdout-process stderr-process))
          (setq complete t))
      (unless complete
        (dolist (process (list stderr-process stdout-process))
          (when (process-live-p process)
            (tramp-rpc--best-effort (delete-process process))))
        (tramp-rpc--best-effort (funcall cleanup))))))

(defun tramp-rpc--configure-relay-coding (process coding)
  "Configure PROCESS's binary relay and remember public CODING.
The relay's write side stays binary because output delivered to it is already
raw remote bytes.  Its read side remains the requested decoder, allowing
Emacs to retain decoder state across RPC chunks."
  (let* ((requested (tramp-rpc--normalize-coding
                     (or coding default-process-coding-system)))
         (pair (if (consp requested)
                   requested
                 (cons requested requested))))
    (set-process-coding-system process (car pair) 'binary)
    (process-put process :tramp-rpc-coding pair)
    pair))

(defun tramp-rpc--process-write-queue-pending-bytes (queue)
  "Return the number of bytes still held by QUEUE, including its current write."
  (+ (length (tramp-rpc--process-write-data-bytes
              (or (plist-get queue :current) "")))
     (cl-loop for item in (plist-get queue :pending)
              sum (length (tramp-rpc--process-write-data-bytes
                           (plist-get item :data))))))

(defun tramp-rpc--process-write-queue-fail (queue reason &optional error)
  "Mark QUEUE failed for REASON, preserving its unsent bytes and ERROR."
  (unless (plist-get queue :failure)
    (setq queue
          (plist-put queue :failure
                     (list :reason reason :error error
                           :pending-bytes
                           (tramp-rpc--process-write-queue-pending-bytes queue)))))
  (plist-put queue :writing nil))

(defun tramp-rpc--signal-process-write-failure (queue)
  "Signal QUEUE's structured write failure."
  (let ((failure (plist-get queue :failure)))
    (when failure
      (signal 'tramp-rpc-process-write-error
              (list (format "Process write failed (%s; %d pending bytes)"
                            (plist-get failure :reason)
                            (plist-get failure :pending-bytes))
                    failure)))))

(defun tramp-rpc--process-write-queue-key-for-owner (vec pid owner)
  "Return the exact queue key for VEC, PID, and OWNER.
Capture a connection only when this is the first operation for OWNER."
  (or (and (processp owner) (process-get owner :tramp-rpc-write-queue-key))
      (let* ((connection (or (and (processp owner)
                                  (process-get owner :tramp-rpc-connection))
                             (tramp-rpc--ensure-connection vec)))
             (key (tramp-rpc--process-write-queue-key
                   vec pid (tramp-rpc-connection-process connection))))
        (when (processp owner)
          (process-put owner :tramp-rpc-connection connection)
          (process-put owner :tramp-rpc-write-queue-key key))
        key)))

;; ============================================================================
;; Remote process primitives
;; ============================================================================

(defun tramp-rpc--start-remote-process (vec program args cwd &optional env connection)
  "Start PROGRAM with ARGS in CWD on remote host VEC.
ENV is an optional alist of environment variables.
CONNECTION is the captured generation that will own the process.
Returns the remote process PID."
  (let ((result (tramp-rpc--call vec "process.start"
                                 `((cmd . ,program)
                                   (args . ,(vconcat args))
                                   (cwd . ,cwd)
                                   ,@(when env `((env . ,env))))
                                 connection)))
    (alist-get 'pid result)))

(defun tramp-rpc--forget-write-queue (local-process info)
  "Remove the write queue of relay LOCAL-PROCESS with tracking INFO."
  (when-let* ((pid (plist-get info :pid))
              (vec (plist-get info :vec)))
    (remhash (or (process-get local-process :tramp-rpc-write-queue-key)
                 (tramp-rpc--process-write-queue-key
                  vec pid (plist-get info :connection-process)))
             tramp-rpc--process-write-queues)))

(defun tramp-rpc--next-write-seq (owner-process)
  "Allocate the next monotonic write sequence number for OWNER-PROCESS."
  (when (processp owner-process)
    (let ((seq (1+ (or (process-get owner-process :tramp-rpc-write-seq) 0))))
      (process-put owner-process :tramp-rpc-write-seq seq)
      seq)))

(defun tramp-rpc--write-remote-process (vec pid data &optional owner-process seq)
  "Write DATA to stdin of remote process PID on VEC.
The queue remains bound to OWNER-PROCESS's original connection generation.
Like for a local process, writing after OWNER-PROCESS has died is an error;
its queue is gone and must not be created again.  Optional SEQ reuses a
previously assigned sequence number when replaying after reconnect."
  (when (and (processp owner-process) (not (process-live-p owner-process)))
    (error "Process %s not running" (process-name owner-process)))
  (let* ((queue-key (tramp-rpc--process-write-queue-key-for-owner
                     vec pid owner-process))
         (queue (gethash queue-key tramp-rpc--process-write-queues))
         (connection (or (plist-get queue :connection)
                         (and (processp owner-process)
                              (process-get owner-process :tramp-rpc-connection))
                         (tramp-rpc--ensure-connection vec)))
         (write-seq (or seq (tramp-rpc--next-write-seq owner-process)))
         (state (or queue
                    (list :vec vec :pid pid :connection connection
                          :connection-process (tramp-rpc-connection-process connection)
                          :owner-process owner-process :pending nil
                          :current nil :current-seq nil :writing nil))))
    (cond
     ((plist-get state :failure)
      (tramp-rpc--signal-process-write-failure state))
     ((not (tramp-rpc--process-write-queue-current-p state))
      (setq state (tramp-rpc--process-write-queue-fail
                   state :connection-replaced))
      (puthash queue-key state tramp-rpc--process-write-queues)
      (tramp-rpc--signal-process-write-failure state))
     (t
      (setq state (plist-put state :pending
                             (append (plist-get state :pending)
                                     (list (list :vec vec :pid pid
                                                 :data data :seq write-seq)))))
      (puthash queue-key state tramp-rpc--process-write-queues)
      (unless (plist-get state :writing)
        (tramp-rpc--process-write-queue queue-key))))))

(defun tramp-rpc--process-write-queue (queue-key)
  "Process the next pending write for QUEUE-KEY."
  (let* ((queue (gethash queue-key tramp-rpc--process-write-queues))
         (pending (plist-get queue :pending)))
    (when (and pending (not (plist-get queue :failure)))
      (cond
       ((not (tramp-rpc--process-write-queue-current-p queue))
        (puthash queue-key (tramp-rpc--process-write-queue-fail
                            queue :connection-replaced)
                 tramp-rpc--process-write-queues))
       ((not (tramp-rpc--process-write-queue-live-p queue))
        (puthash queue-key (tramp-rpc--process-write-queue-fail
                            queue :connection-unavailable)
                 tramp-rpc--process-write-queues))
       (t
        (let* ((item (car pending))
               (vec (plist-get item :vec))
               (pid (plist-get item :pid))
               (data (plist-get item :data))
               (seq (plist-get item :seq))
               (state (plist-put (plist-put (plist-put (copy-sequence queue)
                                                       :pending (cdr pending))
                                            :current data)
                                 :current-seq seq)))
          (setq state (plist-put state :writing t))
          (puthash queue-key state tramp-rpc--process-write-queues)
          (condition-case err
              (tramp-rpc--call-async
               vec "process.write"
               `((pid . ,pid)
                 (data . ,(msgpack-bin-make
                            (tramp-rpc--process-write-data-bytes data)))
                 ,@(when seq `((seq . ,seq))))
               (lambda (response)
                 ;; Cleanup may have removed the queue while this response was
                 ;; in flight.  Never recreate it or affect another generation.
                 (when-let* ((q (gethash queue-key
                                         tramp-rpc--process-write-queues)))
                   (cond
                    ((not (tramp-rpc--process-write-queue-current-p q))
                     (puthash queue-key (tramp-rpc--process-write-queue-fail
                                         q :connection-replaced)
                              tramp-rpc--process-write-queues))
                    ((plist-get response :error)
                     (puthash queue-key (tramp-rpc--process-write-queue-fail
                                         q :rpc-error (plist-get response :error))
                              tramp-rpc--process-write-queues))
                    (t
                     (setq q (plist-put q :current nil))
                     (setq q (plist-put q :current-seq nil))
                     (setq q (plist-put q :writing nil))
                     (puthash queue-key q tramp-rpc--process-write-queues)
                     (tramp-rpc--process-write-queue queue-key)))))
               (plist-get state :connection))
            (error
             (let ((q (gethash queue-key tramp-rpc--process-write-queues)))
               (when q
                 (puthash queue-key
                          (tramp-rpc--process-write-queue-fail
                           q :send-error err)
                          tramp-rpc--process-write-queues)))
             (signal (car err) (cdr err))))))))))

(defun tramp-rpc--drain-write-queue (vec pid &optional owner-process)
  "Wait for VEC and PID's exact captured write queue to complete.
OWNER-PROCESS owns the request."
  (let* ((queue-key (tramp-rpc--process-write-queue-key-for-owner
                     vec pid owner-process))
         (deadline (+ (float-time) tramp-rpc-write-queue-drain-timeout)))
    (while (let ((queue (gethash queue-key tramp-rpc--process-write-queues)))
             (and queue (not (plist-get queue :failure))
                  (tramp-rpc--process-write-queue-current-p queue)
                  (tramp-rpc--process-write-queue-live-p queue)
                  (or (plist-get queue :writing) (plist-get queue :pending))
                  (< (float-time) deadline)))
      (accept-process-output nil 0.01))
    (when-let* ((queue (gethash queue-key tramp-rpc--process-write-queues)))
      (cond
       ((not (tramp-rpc--process-write-queue-current-p queue))
        (setq queue (tramp-rpc--process-write-queue-fail
                     queue :connection-replaced))
        (puthash queue-key queue tramp-rpc--process-write-queues))
       ((not (tramp-rpc--process-write-queue-live-p queue))
        (setq queue (tramp-rpc--process-write-queue-fail
                     queue :connection-unavailable))
        (puthash queue-key queue tramp-rpc--process-write-queues))
       ((or (plist-get queue :writing) (plist-get queue :pending))
        (setq queue (tramp-rpc--process-write-queue-fail queue :timeout))
        (puthash queue-key queue tramp-rpc--process-write-queues)))
      (tramp-rpc--signal-process-write-failure queue))))

(defun tramp-rpc--process-error-kind (err)
  "Return the structured process error kind carried by condition ERR."
  (when (eq (car err) 'remote-file-error)
    (let ((data (car (last (cdr err)))))
      (and (listp data) (alist-get 'process_error data)))))

(defun tramp-rpc--close-remote-stdin (vec pid &optional owner-process)
  "Close stdin on OWNER-PROCESS's original RPC connection generation.
VEC is the TRAMP connection vector.
PID is the remote process ID."
  (let* ((queue-key (tramp-rpc--process-write-queue-key-for-owner
                     vec pid owner-process))
         (queue (gethash queue-key tramp-rpc--process-write-queues))
         (connection (or (plist-get queue :connection)
                         (and (processp owner-process)
                              (process-get owner-process :tramp-rpc-connection))
                         (tramp-rpc--ensure-connection vec))))
    ;; The drain reports a replaced connection itself.  Do not store QUEUE
    ;; again: cleanup may have removed it while the drain waited.
    (tramp-rpc--drain-write-queue vec pid owner-process)
    (unless (eq (tramp-rpc-connection-process connection)
                (tramp-rpc--connection-transport (tramp-rpc--get-connection vec)))
      (tramp-rpc--signal-process-write-failure
       (list :failure (list :reason :connection-replaced
                            :pending-bytes 0))))
    (condition-case err
        (tramp-rpc--call vec "process.close_stdin" `((pid . ,pid)) connection)
      (error
       ;; Closing stdin is idempotent: the remote process may be reaped after
       ;; the successful queue drain but before this RPC reaches the server.
       ;; Match the server's structured subtype so diagnostic wording can change
       ;; without turning that benign race into a client-visible failure.
       (unless (equal (tramp-rpc--process-error-kind err) "not_found")
         (signal (car err) (cdr err)))))))

(defconst tramp-rpc--signal-reason-callers 6
  "How many Lisp callers `tramp-rpc--signal-reason' records.")

(defun tramp-rpc--signal-reason (trigger &optional process)
  "Describe for the remote daemon log why a signal is sent.
TRIGGER names the tramp-rpc code path and PROCESS the local relay.  The
nearest Lisp callers outside TRAMP name what asked for it: a relay's
sentinel runs inside the `delete-process' that ended it, so they include
the code that deleted the relay."
  (let (callers)
    (mapbacktrace
     (lambda (evald fun _args _flags)
       (when (and evald (symbolp fun)
                  (length< callers tramp-rpc--signal-reason-callers)
                  (not (memq fun '(mapbacktrace funcall apply)))
                  (not (string-prefix-p "tramp-" (symbol-name fun))))
         (push fun callers))))
    (mapconcat
     #'identity
     (delq nil
           (list trigger
                 (and (processp process)
                      (format "relay %s" (process-name process)))
                 (and callers
                      (format "callers %s"
                              (mapconcat #'symbol-name (nreverse callers) " < ")))
                 (and this-command (format "command %s" this-command))))
     "; ")))

(defun tramp-rpc--kill-remote-process (vec pid &optional signal connection reason)
  "Send SIGNAL to remote process PID on VEC through CONNECTION.
REASON, a string from `tramp-rpc--signal-reason', is recorded in the
remote daemon log."
  (tramp-rpc--call vec "process.kill"
                   `((pid . ,pid)
                     (signal . ,(or signal 15))
                     ,@(when reason `((reason . ,reason))))
                   connection))

;; ============================================================================
;; Server-pushed Process Output (for LSP and interactive processes)
;; ============================================================================

(defvar tramp-rpc--process-starts 0
  "Number of managed process starts awaiting local registration.")

(defvar tramp-rpc--early-process-notifications nil
  "Notifications for PIDs whose start is not registered yet, oldest first.
Entries are (TRANSPORT PID METHOD . PARAMS).")

(defmacro tramp-rpc--with-process-start (&rest body)
  "Run BODY to start a managed process and register its relay.
The server pushes output as soon as the start response is written, so that
output can be handled together with the response, before BODY registers the
relay.  Notifications for unknown PIDs are therefore kept while BODY runs
and claimed by `tramp-rpc--register-managed-process'."
  (declare (indent 0) (debug t))
  `(progn
     (cl-incf tramp-rpc--process-starts)
     (unwind-protect
         (progn ,@body)
       (when (zerop (cl-decf tramp-rpc--process-starts))
         (setq tramp-rpc--early-process-notifications nil)))))

(defun tramp-rpc--register-managed-process (local-process)
  "Save LOCAL-PROCESS's remote OS and deliver its early notifications."
  ;; Keep the OS on the relay: teardown can clear the connection cache before
  ;; its sentinel runs.  The startup system.info is already cached, so no RPC
  ;; is needed while registering or reporting an exit.
  (when-let* ((vec (process-get local-process :tramp-rpc-vec)))
    (process-put local-process :tramp-rpc-remote-os
                 (alist-get 'os (tramp-rpc--cached-system-info vec))))
  (let ((transport (process-get local-process :tramp-rpc-connection-process))
        (pid (process-get local-process :tramp-rpc-pid)))
    (dolist (entry tramp-rpc--early-process-notifications)
      (when (and (eq (nth 0 entry) transport) (eql (nth 1 entry) pid))
        (setq tramp-rpc--early-process-notifications
              (delq entry tramp-rpc--early-process-notifications))
        (tramp-rpc--dispatch-process-notification
         local-process (nth 2 entry) (nthcdr 3 entry))))
    ;; Transport teardown may have run while process.start was waiting, before
    ;; there was a relay to clean up.  Do not leave that late registration live.
    (when (tramp-rpc--transport-dead-p transport)
      (let ((pty (process-get local-process :tramp-rpc-pty))
            (vec (process-get local-process :tramp-rpc-vec)))
        ;; A final notification received with the start response is still valid.
        ;; Deliver it before deciding whether connection death killed the child.
        (if pty
            (tramp-rpc--deliver-pending-pty-output local-process)
          (tramp-rpc--deliver-pending-process-output local-process))
        (unless (process-get local-process :tramp-rpc-remote-exited)
          (if pty
              (tramp-rpc--cleanup-pty-processes vec transport)
            (tramp-rpc--cleanup-async-processes vec transport)))))))

(defun tramp-rpc--find-notification-process (table connection pid)
  "Find the relay in TABLE for remote PID on exact CONNECTION generation."
  (let (match)
    (when (and (processp connection) (integerp pid))
      (maphash
       (lambda (local-process info)
         (when (and (null match)
                    (process-live-p local-process)
                    (= (or (plist-get info :pid) -1) pid)
                    (eq connection (plist-get info :connection-process)))
           (setq match local-process)))
       table))
    match))

(defun tramp-rpc--handle-process-output-notification (local-process params)
  "Queue output PARAMS for pipe relay LOCAL-PROCESS.
A persistent server numbers output with `seq'; the last one received is the
point where a reattach resumes, and anything at or before it is a replay
already delivered."
  (when-let* ((info (gethash local-process tramp-rpc--async-processes))
              ((or (not (integerp (alist-get 'seq params)))
                   (> (alist-get 'seq params)
                      (or (plist-get info :last-seq) 0)))))
    (when-let* ((seq (alist-get 'seq params))
                ((integerp seq)))
      (puthash local-process (plist-put info :last-seq seq)
               tramp-rpc--async-processes)
      (tramp-rpc--persist-note-received local-process seq nil))
    (let ((stdout (when-let* ((value (alist-get 'stdout params)))
                    (tramp-rpc--binary-bytes value)))
          (stderr (when-let* ((value (alist-get 'stderr params)))
                    (tramp-rpc--binary-bytes value))))
      (when (or stdout stderr)
        (tramp-rpc--queue-process-output
         local-process stdout stderr (plist-get info :stderr-buffer))))))

(defun tramp-rpc--deliver-process-output (local-process stdout stderr stderr-buffer)
  "Deliver STDOUT and STDERR to LOCAL-PROCESS.
Writes to the local cat relay process, which triggers proper I/O events
that satisfy function `accept-process-output'.
STDERR-BUFFER is the separate stderr buffer, or nil to mix with stdout."
  (when (and (processp local-process) (process-live-p local-process))
    ;; Feed cat directly, generating the real I/O events needed by
    ;; `accept-process-output' without redirecting nested client writes.
    (when (and stdout (> (length stdout) 0))
      (tramp-rpc--debug "DELIVER stdout %d bytes to %s" (length stdout) local-process)
      (tramp-rpc--send-local-relay-string local-process stdout))
    (when (and stderr (> (length stderr) 0))
      (tramp-rpc--debug "DELIVER stderr %d bytes" (length stderr))
      (let ((stderr-process
             (when stderr-buffer
               (plist-get (gethash local-process tramp-rpc--async-processes)
                          :stderr-process))))
        (tramp-rpc--send-local-relay-string
         (if (and stderr-process (process-live-p stderr-process))
             stderr-process
           local-process)
         stderr)))))

(defun tramp-rpc--take-pending (local-process table key)
  "Remove and return the first item of LOCAL-PROCESS's KEY queue in TABLE.
The :pending-exit slot holds a single item rather than a list."
  (when-let* ((info (gethash local-process table))
              (pending (plist-get info key)))
    (puthash local-process
             (plist-put info key (and (eq key :pending-output) (cdr pending)))
             table)
    (if (eq key :pending-output) (car pending) pending)))

(defun tramp-rpc--deliver-pending (local-process table deliver finish)
  "Deliver LOCAL-PROCESS's queued output from TABLE in order, then its exit.
DELIVER is called with each queued output chunk and FINISH with the queued
exit.  Writing a chunk to a full relay pipe lets Emacs run timers and
filters, which can queue newer chunks and call this again for the same
process.  Only the outermost call delivers: it takes one chunk at a time,
so newer chunks still follow older ones, and the exit, which closes the
relay, waits until every chunk is written."
  (when-let* ((info (gethash local-process table))
              ((not (plist-get info :delivering))))
    (puthash local-process (plist-put info :delivering t) table)
    (unwind-protect
        (let (item)
          (while (setq item (tramp-rpc--take-pending
                             local-process table :pending-output))
            (funcall deliver item))
          (when (setq item (tramp-rpc--take-pending
                            local-process table :pending-exit))
            (funcall finish item)))
      (when-let* ((info (gethash local-process table)))
        (puthash local-process (plist-put info :delivering nil) table)))))

(defun tramp-rpc--deliver-pending-process-output (local-process)
  "Deliver queued output and then any exit for LOCAL-PROCESS."
  (tramp-rpc--deliver-pending
   local-process tramp-rpc--async-processes
   (lambda (chunk)
     (apply #'tramp-rpc--deliver-process-output local-process chunk))
   (lambda (pending-exit)
     (accept-process-output local-process 0.01 nil t)
     (apply #'tramp-rpc--handle-process-exit local-process
            (cdr pending-exit)))))

(defun tramp-rpc--queue-process-output (local-process stdout stderr stderr-buffer)
  "Queue one non-exit output chunk and schedule its exact delivery once.
LOCAL-PROCESS is the local relay process.
STDOUT is the process standard output.
STDERR is the process standard error output.
STDERR-BUFFER receives standard error output."
  (when-let* ((info (gethash local-process tramp-rpc--async-processes)))
    (setq info (plist-put info :pending-output
                          (append (plist-get info :pending-output)
                                  (list (list stdout stderr stderr-buffer)))))
    (puthash local-process info tramp-rpc--async-processes)
    (unless (plist-get info :delivery-timer)
      (tramp-rpc--schedule-process-timer
       tramp-rpc--async-processes local-process :delivery-timer
       #'tramp-rpc--deliver-pending-process-output local-process))))

(defun tramp-rpc--queue-process-exit (local-process exit-code &optional exit-signal)
  "Queue EXIT-CODE after all pending output for LOCAL-PROCESS.
EXIT-SIGNAL is the signal number that terminated the process, if any."
  (when-let* ((info (gethash local-process tramp-rpc--async-processes)))
    (setq info (plist-put info :pending-exit
                          (list 'exit (if (integerp exit-code) exit-code -1)
                                exit-signal)))
    (puthash local-process info tramp-rpc--async-processes)
    (unless (plist-get info :delivery-timer)
      (tramp-rpc--schedule-process-timer
       tramp-rpc--async-processes local-process :delivery-timer
       #'tramp-rpc--deliver-pending-process-output local-process))))

(defun tramp-rpc--call-user-sentinel-once (process sentinel event)
  "Call SENTINEL for PROCESS once, recording that it was called."
  (when (and sentinel
             (not (process-get process :tramp-rpc-user-sentinel-called)))
    (process-put process :tramp-rpc-user-sentinel-called t)
    (funcall sentinel process event)))

(defun tramp-rpc--pipe-process-sentinel (proc event &optional user-sentinel)
  "Sentinel for pipe relay PROC, preserving USER-SENTINEL exactly once.
The relay remains tracked while its sentinel runs; cleanup removes it after
that chain has completed.
EVENT is the process event string."
  (when (and (memq (process-status proc) '(exit signal))
             (gethash proc tramp-rpc--async-processes))
    (let* ((info (gethash proc tramp-rpc--async-processes))
           (vec (plist-get info :vec))
           (pid (plist-get info :pid))
           (connection (plist-get info :connection-process)))
      (tramp-rpc--cancel-process-timers tramp-rpc--async-processes proc)
      ;; A relay killed or deleted locally never sees the remote exit,
      ;; which otherwise removes the queue.
      (tramp-rpc--forget-write-queue proc info)
      ;; A suspended relay has no transport; the daemon terminates the
      ;; process at the next reattach, which no longer lists it.
      (let* ((ended (or (process-get proc :tramp-rpc-exited)
                        (process-get proc :tramp-rpc-remote-exited)
                        (process-get proc :tramp-rpc-transport-cleanup)))
             (unreachable (or (process-get proc :tramp-rpc-suspended)
                              (tramp-rpc--transport-dead-p connection)))
             (kill-remote (not (or ended unreachable))))
        ;; Mark the relay terminal before waiting for the remote kill, so a
        ;; sentinel call nested in that wait does not kill it again.
        (process-put proc :tramp-rpc-exited t)
        (when (and vec pid)
          (cond
           (kill-remote
            (tramp-rpc--best-effort
              (tramp-rpc--kill-remote-process
               vec pid 9 (process-get proc :tramp-rpc-connection)
               (tramp-rpc--signal-reason "relay ended in Emacs" proc))))
           ((and (not ended)
                 (or (process-get proc :tramp-rpc-suspended)
                     (tramp-rpc--persistent-transport-p connection)))
            (tramp-rpc--persist-record-discard proc vec pid)))))
      (when-let* ((stderr-process (plist-get info :stderr-process)))
        (when (process-live-p stderr-process)
          (tramp-rpc--best-effort (delete-process stderr-process))))
      (tramp-rpc--call-user-sentinel-once
       proc user-sentinel (tramp-rpc--remote-exit-event proc event))
      (remhash proc tramp-rpc--async-processes))))

(defun tramp-rpc--remote-exit-event (process fallback)
  "Return the sentinel event for the remote exit of PROCESS.
FALLBACK is used when the remote status is unknown.  Signal deaths use the
lowercase signal description, like local processes (\"killed\\n\")."
  (let ((exit-signal (process-get process :tramp-rpc-exit-signal))
        (exit-code (process-get process :tramp-rpc-exit-code)))
    (cond
     ((integerp exit-signal)
      (format "%s\n" (downcase (tramp-rpc-protocol-signal-description
                                 exit-signal
                                 (process-get process :tramp-rpc-remote-os)))))
     ((null exit-code) fallback)
     ((= exit-code 0) "finished\n")
     (t (format "exited abnormally with code %d\n" exit-code)))))


(defun tramp-rpc--handle-process-exit (local-process exit-code &optional exit-signal)
  "Handle exit of remote process associated with LOCAL-PROCESS.
Stores the remote exit code and sends EOF to the local cat relay so
it flushes remaining output and exits naturally.  The process sentinel
\(`tramp-rpc--pipe-process-sentinel') fires when cat exits, handles
cleanup, and calls the user's sentinel with the correct event string.

This design follows TRAMP's approach: let Emacs's process machinery
handle sentinel dispatch rather than fighting it with `delete-process'
+ deferred `run-at-time' sentinel calls.  Doing `delete-process'
before the cat relay drains its pipe causes a stale FD that makes
`input-pending-p' return t permanently, starving keyboard input.
EXIT-CODE is the process exit status and EXIT-SIGNAL the terminating signal
number, if any."
  (let ((info (gethash local-process tramp-rpc--async-processes)))
    (when info
      (tramp-rpc--cancel-process-timers tramp-rpc--async-processes local-process)
      (tramp-rpc--forget-write-queue local-process info)
      (process-put local-process :tramp-rpc-exit-code (or exit-code 0))
      (process-put local-process :tramp-rpc-exit-signal
                   (and (natnump exit-signal) exit-signal))
      (process-put local-process :tramp-rpc-remote-exited t)
      ;; Finish a separate stderr relay before closing stdout, so the public
      ;; process cannot report exit while final stderr bytes remain queued.
      (if-let* ((stderr-process (plist-get info :stderr-process))
                ((process-live-p stderr-process)))
          (let ((old-sentinel (process-sentinel stderr-process)))
            (set-process-sentinel
             stderr-process
             (lambda (process event)
               (when (memq (process-status process) '(exit signal))
                 (tramp-rpc--close-local-relay local-process))
               (when old-sentinel
                 (tramp-rpc--best-effort
                   (funcall old-sentinel process event)))))
            (condition-case nil
                (process-send-eof stderr-process)
              (error (tramp-rpc--close-local-relay local-process))))
        (tramp-rpc--close-local-relay local-process)))))

(defun tramp-rpc--close-local-relay (local-process)
  "Send local EOF to LOCAL-PROCESS and let its output drain naturally."
  (when (process-live-p local-process)
    (let ((tramp-rpc--closing-local-relay t))
      (tramp-rpc--best-effort (process-send-eof local-process)))))

;; ============================================================================
;; Sentinels
;; ============================================================================

(defun tramp-rpc--install-own-sentinel (process sentinel)
  "Install tramp-rpc's SENTINEL on relay PROCESS for its whole lifetime.
Callers such as `vc-do-command' and `compile' set the sentinel after the
process has started.  Once SENTINEL is installed, `set-process-sentinel' and
`process-sentinel' on PROCESS reach the caller's sentinel kept in its
:tramp-rpc-user-sentinel property instead, which SENTINEL calls with the
remote exit status."
  (set-process-sentinel process sentinel)
  (process-put process :tramp-rpc-own-sentinel sentinel))

(defun tramp-rpc--pipe-relay-sentinel (process event)
  "Sentinel of pipe relay PROCESS for local EVENT.
After the sentinel has run, delete the exited relay.  Otherwise
`get-buffer-process' keeps returning it, and `vc-dir-busy' reports an
update in progress."
  (tramp-rpc--pipe-process-sentinel
   process event (process-get process :tramp-rpc-user-sentinel))
  (when (memq (process-status process) '(exit signal))
    (run-at-time 0 nil (lambda ()
                         (unless (process-live-p process)
                           (tramp-rpc--best-effort (delete-process process)))))))

;; ============================================================================
;; Coding helper
;; ============================================================================

(defun tramp-rpc--coding-args (coding)
  "Return list of arguments for `set-process-coding-system' from CODING.
CODING is a non-nil `make-process' :coding value: either a symbol
\(used for both decoding and encoding) or a cons cell (DECODING .
ENCODING).  When DECODING or ENCODING is nil inside a cons, it is
replaced with the corresponding default from
`default-process-coding-system', matching how native `make-process'
handles nil :coding elements."
  (let ((coding (tramp-rpc--normalize-coding coding)))
    (if (consp coding)
        (list (car coding) (cdr coding))
      (list coding coding))))

(defun tramp-rpc--normalize-coding (coding)
  "Normalize a `make-process' :coding value for internal use.

CODING may be nil, a coding-system symbol, or a cons cell
\(DECODING . ENCODING).  Nil sides in a cons are replaced with the
corresponding side of `default-process-coding-system', like native
`make-process'.  When the resolved decoding and encoding coding systems
are identical, return the single symbol form.  This preserves native
semantics while avoiding fragile paths which assume a same-sided coding
pair is a symbol."
  (cond
   ((null coding) nil)
   ((consp coding)
    (let ((decoding (or (car coding) (car default-process-coding-system)))
          (encoding (or (cdr coding) (cdr default-process-coding-system))))
      (if (eq decoding encoding)
          decoding
        (cons decoding encoding))))
   (t coding)))

(defun tramp-rpc--maybe-login-shell-command (vec command)
  "Add login-shell args to interactive PTY login-shell COMMAND.
Non-shell commands, `shell -c ...', and script launches are left untouched.
Login args are appended after the existing args: `M-x shell' passes bash
`--noediting -i', and bash rejects the long `--noediting' option once a short
option like `-l' precedes it (an invalid-option error).
VEC is the TRAMP connection vector."
  (let* ((program (car command))
         (args (cdr command))
         (base (and (stringp program) (file-name-nondirectory program)))
         (login-args (tramp-get-method-parameter
                      vec 'tramp-remote-shell-login)))
    (if (and base
             (or (null args)
                 (member "-i" args)
                 (member "--interactive" args))
             (not (member "-c" args))
             (not (member "--command" args))
             (not (member "--login" args))
             (not (cl-intersection login-args args :test #'string=))
             (equal base
                    (condition-case err
                        (file-name-nondirectory
                         (tramp-rpc--get-remote-login-shell vec))
                      ((file-error remote-file-error)
                       (tramp-rpc--debug "login shell probe failed: %s"
                                         (error-message-string err))
                       nil))))
        ;; bash refuses `bash -l --noediting -i' but accepts `bash --noediting -i -l'.
        (append command login-args)
      command)))

;; ============================================================================
;; make-process handler
;; ============================================================================

(defun tramp-rpc--make-process-skeleton-args (args)
  "Return ARGS adjusted for `tramp-skeleton-make-process'.
TRAMP's skeleton uses `or' when resolving `:connection-type', which would
turn an explicit nil into the dynamic `process-connection-type'.  Native
`make-process' treats explicit nil as a pipe, so pass `pipe' to the skeleton
for that one case.

A remote string `:stderr' value retains TRAMP's same-remote file semantics.
For compatibility, a non-remote string names an Emacs buffer."
  (let ((args (copy-sequence args)))
    (when (and (plist-member args :connection-type)
               (null (plist-get args :connection-type)))
      (setq args (plist-put args :connection-type 'pipe)))
    (when-let* ((stderr (plist-get args :stderr)))
      (when (and (stringp stderr)
                 (not (tramp-tramp-file-p stderr)))
        (setq args (plist-put args :stderr (get-buffer-create stderr)))))
    args))

(defun tramp-rpc--redirect-command-stderr (command stderr-file)
  "Return COMMAND wrapped to redirect stderr to remote STDERR-FILE safely."
  (append
   (list "/bin/sh" "-c"
         (format "exec \"$@\" 2>%s"
                 (tramp-shell-quote-argument stderr-file))
         "tramp-rpc-stderr")
   command))

(defun tramp-rpc-handle-make-process (&rest args)
  "Create an async process on the remote host.
ARGS are keyword arguments as per `make-process'.
Supports PTY allocation when :connection-type is \='pty or t,
or when `process-connection-type' is t.
For pipe mode, the server pushes output as it arrives.
Resolves program path and loads direnv environment from working directory."
  (let ((args (tramp-rpc--make-process-skeleton-args args)))
    ;; Reuse TRAMP's make-process skeleton for type checks, unique process names,
    ;; buffer setup, stderr validation, and TRAMP file-name parsing.  The body
    ;; below is only the RPC-specific process creation path.
    (tramp-skeleton-make-process args nil t
      ;; Unquote localname in case of file-name-quoted paths (e.g. /: prefix).
      (setq localname (file-name-unquote localname))
      (let* ((sudo-command (and (car command)
                                (string= (file-name-nondirectory (car command))
                                         "sudo")))
             ;; The skeleton normalizes t to `pty'.  `pipe' and nil are both
             ;; non-PTY from the RPC process launcher's perspective.
             (use-pty (eq connection-type 'pty))
             (pipe-sudo (and sudo-command (not use-pty)))
             (stderr-file (when (stringp stderr)
                            (tramp-file-local-name
                             (expand-file-name stderr))))
             (sudo-password nil)
             ;; Native process creation resolves omitted/nil coding from
             ;; `default-process-coding-system'.
             (coding (tramp-rpc--normalize-coding
                      (or coding default-process-coding-system))))
        ;; For non-PTY literal sudo commands, validate sudo in the same RPC pipe
        ;; execution context that will run the command.  If a password is needed,
        ;; use sudo's stdin wrapper; a separate PTY preauth can miss tty-scoped
        ;; sudo timestamps and leave the pipe-mode command unauthenticated.
        (when pipe-sudo
          (let ((ssh-user (or (tramp-rpc--ssh-detail-user v) (user-login-name))))
            (if (tramp-rpc--sudo-password-required-p v)
                (setq sudo-password (tramp-rpc--sudo-read-password v ssh-user)
                      ;; This RPC path invokes sudo directly, so unlike the SSH
                      ;; server-start path the empty prompt argument is preserved.
                      ;; Suppress prompt text so it does not pollute the async
                      ;; process' stdout/stderr.
                      command (append (list (car command) "-k" "-S" "-p" "")
                                      (cdr command)))
              (setq command (append (list (car command) "-n")
                                    (cdr command))))))
        (when (and use-pty sudo-command stderr-file)
          (tramp-error
           v 'file-error
           "Cannot redirect stderr for an interactive PTY sudo process"))
        (when use-pty
          (setq command (tramp-rpc--maybe-login-shell-command v command)))
        ;; TRAMP string :stderr means a same-remote file, in both pipe and PTY
        ;; modes.  Redirect in one argv-safe shell wrapper; buffer stderr keeps
        ;; using the separate local relay below.  PTY sudo is rejected above
        ;; because redirecting its prompt would leave the user waiting blindly.
        (when stderr-file
          (setq command (tramp-rpc--redirect-command-stderr command stderr-file)
                stderr nil))
        ;; Use the same effective environment as synchronous and parallel RPC
        ;; processes, including configured PATH, direnv, and caller overrides.
        (let ((process-env (tramp-rpc--process-environment v localname)))
          (if use-pty
              ;; PTY mode - start async process with PTY.  Do not add -n or
              ;; pre-authenticate here; sudo owns the terminal prompt.
              (tramp-rpc--make-pty-process
               v name buffer command coding noquery
               filter sentinel localname process-env)
            ;; Pipe mode - use a local cat process as relay for proper I/O events.
            ;; This is needed because accept-process-output waits for actual I/O,
            ;; not just filter calls.  Leave relative PROGRAM names unresolved so
            ;; the server's process launcher searches the PATH we pass in
            ;; PROCESS-ENV.
            (tramp-rpc--with-process-start
              (let* ((program (car command))
                     (program-args (cdr command))
                     (connection (tramp-rpc--ensure-connection v))
                     (remote-pid (tramp-rpc--start-remote-process
                                  v program program-args localname process-env
                                  connection))
                     (stderr-buffer (cond
                                     ((bufferp stderr) stderr)
                                     ((stringp stderr) (get-buffer-create stderr))
                                     (t nil)))
                     ;; Construct both local relays as one transaction.  If the
                     ;; second `cat' fails, tear down the first and the remote
                     ;; process rather than leaving either orphaned.
                     (relays
                      (tramp-rpc--start-cat-relays
                       (or name "tramp-rpc-async") buffer stderr-buffer
                       (lambda ()
                         (tramp-rpc--best-effort
                           (tramp-rpc--kill-remote-process
                            v remote-pid 9 connection
                            (tramp-rpc--signal-reason "local relay setup failed"))))))
                     (local-process (car relays))
                     (stderr-process (cdr relays)))

                ;; The public pair controls user input encoding.  The local
                ;; relay itself reads with the requested decoder and writes
                ;; binary remote bytes without another encoding pass.
                (tramp-rpc--configure-relay-coding local-process coding)
                (when stderr-process
                  (tramp-rpc--configure-relay-coding stderr-process coding))
                (set-process-query-on-exit-flag local-process (not noquery))

                (tramp-rpc--track-managed-process
                 local-process v remote-pid connection nil stderr-buffer stderr-process)

                ;; Feed sudo's stdin password before exposing the relay to callers;
                ;; subsequent writes use the same queue and stay ordered after it.
                (when sudo-password
                  (condition-case err
                      (tramp-rpc--write-remote-process
                       v remote-pid (tramp-rpc--encode-process-input
                                     local-process (concat sudo-password "\n"))
                       local-process)
                    ((error quit)
                     (tramp-rpc--forget-managed-process local-process)
                     (remhash (process-get local-process :tramp-rpc-write-queue-key)
                              tramp-rpc--process-write-queues)
                     (dolist (relay (list (car relays) (cdr relays)))
                       (when (processp relay)
                         (set-process-sentinel relay #'ignore)
                         (tramp-rpc--best-effort (delete-process relay))))
                     (tramp-rpc--best-effort
                       (tramp-rpc--kill-remote-process
                        v remote-pid 9 connection
                        (tramp-rpc--signal-reason "sudo password write failed")))
                     (signal (car err) (cdr err)))))
                (process-put local-process 'tramp-vector v)
                (process-put local-process 'remote-command orig-command)

                (when filter
                  (set-process-filter local-process filter))
                (process-put local-process :tramp-rpc-user-sentinel sentinel)
                (tramp-rpc--install-own-sentinel
                 local-process #'tramp-rpc--pipe-relay-sentinel)

                (tramp-rpc--debug
                  "MAKE-PROCESS created local=%s remote-pid=%s program=%s"
                  local-process remote-pid program)

                (tramp-rpc--register-managed-process local-process)

                local-process))))))))

(defun tramp-rpc-handle-start-file-process (name buffer program &rest args)
  "Start async process on remote host.
NAME is the process name, BUFFER is the output buffer,
PROGRAM is the command to run, ARGS are its arguments."
  (tramp-rpc-handle-make-process
   :name name
   :buffer buffer
   :command (cons program args)))

;; ============================================================================
;; PTY Process Support
;; ============================================================================

(defun tramp-rpc--make-pty-process (vec name buffer command coding noquery
                                         filter sentinel localname &optional direnv-env)
  "Create a PTY-based process for terminal emulators.
VEC is the tramp connection vector.
NAME, BUFFER, COMMAND, CODING, NOQUERY, FILTER, SENTINEL are process params.
LOCALNAME is the remote working directory.
DIRENV-ENV is an optional alist of environment variables from direnv.

When `tramp-rpc-use-direct-ssh-pty' is non-nil (the default), this uses
a direct SSH connection for the PTY, providing much lower latency for
interactive terminal use.  Otherwise, uses the RPC-based PTY implementation."
  (if (and tramp-rpc-use-direct-ssh-pty
           ;; Sudo-via-RPC paths must not use the final sudo vec for direct SSH,
           ;; because that would attempt to SSH as root instead of using the rpc
           ;; hop's identity and elevated RPC server.
           (not (tramp-rpc--sudo-rpc-hop-vec vec)))
      ;; Use direct SSH for low-latency PTY
      (tramp-rpc--make-direct-ssh-pty-process
       vec name buffer command coding noquery filter sentinel localname direnv-env)
    ;; Use RPC-based PTY
    (tramp-rpc--make-rpc-pty-process
     vec name buffer command coding noquery filter sentinel localname direnv-env)))

(defun tramp-rpc--direct-ssh-pty-sentinel (process event)
  "Remove direct SSH PTY PROCESS and invoke its user sentinel once.
EVENT is the process event string."
  (when (memq (process-status process) '(exit signal))
    (remhash process tramp-rpc--pty-processes)
    (tramp-rpc--call-user-sentinel-once
     process (process-get process :tramp-rpc-user-sentinel) event)))

(defun tramp-rpc--make-direct-ssh-pty-process (vec name buffer command coding noquery
                                                    filter sentinel localname &optional direnv-env)
  "Create a PTY process using direct SSH connection.
This provides much lower latency than the RPC-based PTY by using a direct
SSH connection with `-t` for the terminal.  The SSH connection reuses the
existing ControlMaster socket, so authentication is already handled.

VEC is the tramp connection vector.
NAME, BUFFER, COMMAND, CODING, NOQUERY, FILTER, SENTINEL are process params.
LOCALNAME is the remote working directory.
DIRENV-ENV is an optional alist of environment variables from direnv."
  (let* ((host (tramp-file-name-host vec))
         (user (tramp-file-name-user vec))
         (port (tramp-rpc--port-to-string (tramp-file-name-port vec)))
         (program (car command))
         (program-args (cdr command))
         ;; Build environment exports for the remote command
         (env-exports (mapconcat
                       (lambda (pair)
                          (format "export %s=%s;"
                                  (car pair)
                                  (tramp-shell-quote-argument (cdr pair))))
                       (append direnv-env
                               `(("TERM" . ,(or (getenv "TERM") "xterm-256color"))))
                       " "))
         ;; Build the remote command - cd to dir, export env, exec program
         (remote-cmd (format "cd %s && %s exec %s %s"
                             (tramp-shell-quote-argument localname)
                             env-exports
                              (tramp-shell-quote-argument program)
                              (mapconcat #'tramp-shell-quote-argument program-args " ")))
         (proxyjump (tramp-rpc--hops-to-proxyjump vec))
         ;; Build SSH arguments for direct PTY connection
         (ssh-args (append
                    (list "ssh")
                    ;; Request PTY allocation
                    (list "-t" "-t")  ; Force PTY even without controlling terminal
                    ;; Reuse ControlMaster if enabled
                    (when tramp-rpc-use-controlmaster
                      (list "-o" "ControlMaster=auto"
                            "-o" (format "ControlPath=%s"
                                         (tramp-rpc--controlmaster-socket-path vec))
                            "-o" (format "ControlPersist=%s"
                                         tramp-rpc-controlmaster-persist)))
                    ;; Only use BatchMode=yes when ControlMaster handles auth;
                    ;; without it, BatchMode=yes prevents password prompts.
                    (when tramp-rpc-use-controlmaster
                      (list "-o" "BatchMode=yes"))
                    (list "-o" "StrictHostKeyChecking=accept-new")
                    ;; Suppress "Shared connection to ... closed." messages
                    (list "-o" "LogLevel=error")
                    ;; User-specified and default SSH options
                    (tramp-rpc--ssh-option-args)
                    ;; Raw SSH arguments
                    tramp-rpc-ssh-args
                    ;; Connection parameters
                    (tramp-rpc--ssh-identity-args user port proxyjump)
                    ;; Host and command
                    (list host remote-cmd)))
         ;; Normalize buffer
         (actual-buffer (cond
                         ((bufferp buffer) buffer)
                         ((stringp buffer) (get-buffer-create buffer))
                         ((eq buffer t) (current-buffer))
                         (t nil)))
         ;; Start the SSH process with PTY
         (process-connection-type t)  ; Use PTY
         (process (apply #'start-process
                         (or name "tramp-rpc-direct-pty")
                         actual-buffer
                         ssh-args)))

    (tramp-rpc--debug "DIRECT-SSH-PTY started: %s -> %s %S"
                     process host command)

    ;; Configure the process
    (when coding
      (apply #'set-process-coding-system process
             (tramp-rpc--coding-args coding)))
    (set-process-query-on-exit-flag process (not noquery))

    ;; Set up filter
    (when filter
      (set-process-filter process filter))

    ;; Normal exits must remove PTY tracking.
    (tramp-rpc--install-own-sentinel process #'tramp-rpc--direct-ssh-pty-sentinel)

    ;; Store tramp-rpc metadata for compatibility with other code
    (let ((connection (tramp-rpc--get-connection vec)))
      (process-put process :tramp-rpc-connection-process
                   (tramp-rpc--connection-transport connection)))
    (puthash process
             (list :vec vec
                   :connection-process
                   (process-get process :tramp-rpc-connection-process)
                   :direct-ssh t)
             tramp-rpc--pty-processes)
    (process-put process :tramp-rpc-pty t)
    (process-put process :tramp-rpc-direct-ssh t)
    (process-put process :tramp-rpc-vec vec)
    (process-put process :tramp-rpc-user-sentinel sentinel)
    (process-put process :tramp-rpc-command command)
    ;; Standard tramp property expected by tests and upstream code
    (process-put process 'remote-command command)
    (process-put process 'tramp-vector vec)

    process))

(defun tramp-rpc--make-rpc-pty-process (vec name buffer command coding noquery
                                             filter sentinel localname &optional direnv-env)
  "Create a PTY-based process using the RPC server.
This is the fallback when direct SSH PTY is disabled.

VEC is the tramp connection vector.
NAME, BUFFER, COMMAND, CODING, NOQUERY, FILTER, SENTINEL are process params.
LOCALNAME is the remote working directory.
DIRENV-ENV is an optional alist of environment variables for the process."
  (tramp-rpc--with-process-start
    (let* ((program (car command))
           (program-args (cdr command))
           ;; Get terminal dimensions from buffer or use defaults
           (size (tramp-rpc--get-terminal-size buffer))
           (rows (cdr size))
           (cols (car size))
           ;; Build environment - add TERM after caller/remote env so it wins.
           (term-env (or (getenv "TERM") "xterm-256color"))
           (full-env (append direnv-env `(("TERM" . ,term-env))))
           ;; Capture before starting: the wait can invalidate or replace the
           ;; connection registered under VEC.
           (connection (tramp-rpc--ensure-connection vec))
           (result (tramp-rpc--call vec "process.start_pty"
                                    `((cmd . ,program)
                                      (args . ,(vconcat program-args))
                                      (cwd . ,localname)
                                      (rows . ,rows)
                                      (cols . ,cols)
                                      (env . ,full-env)) connection))
           (remote-pid (alist-get 'pid result))
           (tty-name (alist-get 'tty_name result))
           ;; Normalize buffer - it can be t, nil, a buffer, or a string
           (actual-buffer (cond
                           ((bufferp buffer) buffer)
                           ((stringp buffer) (get-buffer-create buffer))
                           ((eq buffer t) (current-buffer))
                           (t nil)))
           ;; Use a local cat relay so Emacs owns incremental decoding of raw
           ;; PTY bytes, exactly as it does for pipe process output.  If local
           ;; construction fails, close the already-created remote PTY through
           ;; the generation that created it.
           (relays
            (tramp-rpc--start-cat-relays
             (or name "tramp-rpc-pty") actual-buffer nil
             (lambda ()
               (tramp-rpc--best-effort
                (tramp-rpc--call vec "process.close_pty"
                                 `((pid . ,remote-pid)) connection)))))
           (local-process (car relays)))

      ;; Configure the local relay process.  Its write side is binary; the
      ;; public coding pair is retained for process API and input encoding.
      (tramp-rpc--configure-relay-coding local-process coding)
      (set-process-filter local-process (or filter #'tramp-rpc--pty-default-filter))
      (tramp-rpc--install-own-sentinel local-process #'tramp-rpc--pty-sentinel)
      (set-process-query-on-exit-flag local-process (not noquery))

      ;; Store process info
      (tramp-rpc--track-managed-process local-process vec remote-pid connection t)
      (process-put local-process :tramp-rpc-user-sentinel sentinel)
      (process-put local-process :tramp-rpc-command command)
      (process-put local-process :tramp-rpc-tty-name tty-name)
      ;; Standard tramp property expected by tests and upstream code
      (process-put local-process 'remote-command command)
      (process-put local-process 'tramp-vector vec)

      ;; Set up window size adjustment function
      (process-put local-process 'adjust-window-size-function
                   #'tramp-rpc--adjust-pty-window-size)

      (tramp-rpc--register-managed-process local-process)

      local-process)))

(defun tramp-rpc--pty-default-filter (process output)
  "Default filter for PTY processes - insert output into process buffer.
PROCESS is the process being handled.
OUTPUT is the process output received."
  (when-let* ((buf (process-buffer process)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (let ((moving (= (point) (process-mark process))))
          (save-excursion
            (goto-char (process-mark process))
            (insert output)
            (set-marker (process-mark process) (point)))
          (when moving
            (goto-char (process-mark process))))))))

(defun tramp-rpc--get-terminal-size (buffer)
  "Get terminal size for BUFFER.
Returns (COLS . ROWS)."
  (let ((buf (cond
              ((bufferp buffer) buffer)
              ((stringp buffer) (get-buffer buffer))
              (t nil))))
    (if (and buf (buffer-live-p buf))
        (with-current-buffer buf
          (let ((window (get-buffer-window buf)))
            (if window
                (cons (window-body-width window)
                      (window-body-height window))
              '(80 . 24))))
      '(80 . 24))))

(defun tramp-rpc--deliver-pending-pty-output (local-process)
  "Deliver queued PTY bytes and then any exit for LOCAL-PROCESS."
  (tramp-rpc--deliver-pending
   local-process tramp-rpc--pty-processes
   (lambda (output)
     (when (process-live-p local-process)
       (tramp-rpc--send-local-relay-string local-process output)))
   (lambda (pending-exit)
     (apply #'tramp-rpc--handle-pty-exit local-process (cdr pending-exit)))))

(defun tramp-rpc--queue-pty-delivery
    (local-process &optional output exit-code exit-p exit-signal)
  "Queue PTY OUTPUT and optional EXIT-CODE for LOCAL-PROCESS.
EXIT-P marks a terminal delivery; EXIT-SIGNAL is the terminating signal."
  (when-let* ((info (gethash local-process tramp-rpc--pty-processes)))
    (when output
      (setq info (plist-put info :pending-output
                            (append (plist-get info :pending-output)
                                    (list output)))))
    (when exit-p
      (setq info (plist-put info :pending-exit
                            (list 'exit
                                  (if (integerp exit-code) exit-code -1)
                                  exit-signal))))
    (puthash local-process info tramp-rpc--pty-processes)
    (unless (plist-get info :delivery-timer)
      (tramp-rpc--schedule-process-timer
       tramp-rpc--pty-processes local-process :delivery-timer
       #'tramp-rpc--deliver-pending-pty-output local-process))))

(defun tramp-rpc--handle-pty-exit (local-process exit-code &optional exit-signal)
  "Handle exit of PTY process associated with LOCAL-PROCESS.
EXIT-CODE is the process exit status and EXIT-SIGNAL the terminating signal
number, if any.  The server already released the remote PTY when it reported
the exit."
  (when (gethash local-process tramp-rpc--pty-processes)
    (tramp-rpc--cancel-process-timers tramp-rpc--pty-processes local-process)
    ;; A terminal server response without a status is abnormal.  In
    ;; particular, do not translate a killed remote PTY into local success.
    (process-put local-process :tramp-rpc-exit-code
                 (if (integerp exit-code) exit-code -1))
    (process-put local-process :tramp-rpc-exit-signal
                 (and (natnump exit-signal) exit-signal))
    (process-put local-process :tramp-rpc-remote-exited t)
    ;; Close the relay's local stdin and let cat flush the final PTY bytes
    ;; before exiting naturally.  A zero-timeout `accept-process-output' after
    ;; `process-send-string' does not wait for the relay round trip, while
    ;; deleting it here discards the final output returned with EXITED.
    (when (process-live-p local-process)
      (let ((tramp-rpc--closing-local-relay t))
        (tramp-rpc--best-effort (process-send-eof local-process))))))

(defun tramp-rpc--pty-sentinel (process event)
  "Sentinel for PTY relay PROCESS, preserving its user sentinel once.
EVENT is the process event string."
  (when (memq (process-status process) '(exit signal))
    (when-let* ((info (gethash process tramp-rpc--pty-processes)))
      (tramp-rpc--cancel-process-timers tramp-rpc--pty-processes process)
      ;; A transport cleanup already requested/closed the remote PTY.
      (let ((kill-remote
             (not (or (process-get process :tramp-rpc-exited)
                      (process-get process :tramp-rpc-remote-exited)
                      (process-get process :tramp-rpc-transport-cleanup)
                      (tramp-rpc--transport-dead-p
                       (plist-get info :connection-process))))))
        ;; As for pipe relays, mark terminal before the synchronous kill wait
        ;; can re-enter this sentinel.
        (process-put process :tramp-rpc-exited t)
        (when (and kill-remote (plist-get info :vec) (plist-get info :pid))
          (tramp-rpc--best-effort
            (tramp-rpc--call (plist-get info :vec) "process.kill_pty"
                             `((pid . ,(plist-get info :pid)) (signal . 9)
                               (reason . ,(tramp-rpc--signal-reason
                                           "PTY relay ended in Emacs" process)))
                             (process-get process :tramp-rpc-connection)))))
      (tramp-rpc--call-user-sentinel-once
       process (process-get process :tramp-rpc-user-sentinel)
       (tramp-rpc--remote-exit-event process event))
      ;; Run after the wrapped/user sentinel has observed the exit.
      (remhash process tramp-rpc--pty-processes))))

;; ============================================================================
;; PTY window resize support
;; ============================================================================

(defun tramp-rpc--adjust-pty-window-size (process _windows)
  "Adjust PTY window size after an Emacs window resize.
PROCESS is the local relay process, WINDOWS is the list of windows.
Returns nil to tell Emacs not to call `set-process-window-size' on
the local relay process (we handle resizing via RPC to the remote)."
  (when (and (process-live-p process)
             (process-get process :tramp-rpc-pty))
    (when-let* ((vec (process-get process :tramp-rpc-vec))
               (pid (process-get process :tramp-rpc-pid)))
      (let ((size (tramp-rpc--get-terminal-size (process-buffer process))))
        ;; Resize the remote PTY.  A transport race is expected when the
        ;; process exits while Emacs is dispatching a window change.
        (condition-case err
            (tramp-rpc--call-fast vec "process.resize_pty"
                                  `((pid . ,pid)
                                    (cols . ,(car size))
                                    (rows . ,(cdr size))))
          ((file-error remote-file-error)
           (tramp-rpc--debug "PTY resize failed: %s"
                             (error-message-string err)))))))
  ;; Return nil - we handle resizing ourselves, Emacs shouldn't try to
  ;; set-process-window-size on our local relay process
  nil)

(defun tramp-rpc--handle-pty-resize (process windows size-adjuster display-updater)
  "Handle PTY resize for tramp-rpc PROCESS displayed in WINDOWS.
SIZE-ADJUSTER is a function (width height) -> (width . height) that adjusts
the calculated size for the specific terminal emulator.
DISPLAY-UPDATER is a function (width height) that updates the terminal display.
Returns the final (width . height) cons, or nil if resize was not handled."
  (when (process-live-p process)
    (when-let* ((vec (process-get process :tramp-rpc-vec))
               (pid (process-get process :tramp-rpc-pid))
               (buf (process-buffer process)))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (let* ((size (funcall window-adjust-process-window-size-function
                                process windows))
                 (width (car size))
                 (height (cdr size))
                 (inhibit-read-only t))
            (when size
              ;; Let terminal-specific code adjust size
              (when size-adjuster
                (let ((adjusted (funcall size-adjuster width height)))
                  (setq width (car adjusted)
                        height (cdr adjusted))))
              (when (and (> width 0) (> height 0))
                ;; Resize remote PTY.  Ignore only the expected transport race
                ;; when the process exits during a display update.
                (condition-case err
                    (tramp-rpc--call-fast vec "process.resize_pty"
                                          `((pid . ,pid)
                                            (cols . ,width)
                                            (rows . ,height)))
                  ((file-error remote-file-error)
                   (tramp-rpc--debug "terminal resize failed: %s"
                                     (error-message-string err))))
                ;; Let terminal-specific code update display
                (when display-updater
                  (funcall display-updater width height))
                (cons width height)))))))))

(defun tramp-rpc-handle-vterm--window-adjust-process-window-size (process windows)
  "Handler for vterm's window adjust function to handle TRAMP-RPC PTY processes.
For tramp-rpc processes, resize the remote PTY and update vterm's display.
For direct SSH PTY, let the original function handle it (SSH handles resize).
PROCESS is the process being handled.
WINDOWS is the list of windows displaying the process buffer."
  (cond
   ;; Direct SSH PTY - let original function handle it
   ((and (processp process)
         (process-get process :tramp-rpc-direct-ssh))
    (tramp-run-real-handler
     'vterm--window-adjust-process-window-size (list process windows)))
   ;; RPC-based PTY - resize via RPC
   ((and (processp process)
         (process-get process :tramp-rpc-pty))
    (unless vterm-copy-mode
        (tramp-rpc--handle-pty-resize
         process windows
         ;; Size adjuster: apply vterm margins and minimum width
         (lambda (width height)
           (when (fboundp 'vterm--get-margin-width)
             (setq width (- width (vterm--get-margin-width))))
           (cons (max width vterm-min-window-width) height))
         ;; Display updater: call vterm--set-size
         (lambda (width height)
           (when-let* (((boundp 'vterm--term))
                       (term (symbol-value 'vterm--term))
                       ((fboundp 'vterm--set-size)))
             (funcall (symbol-function 'vterm--set-size)
                      term height width))))))
   ;; Not our process, call original
   (t (tramp-run-real-handler
       'vterm--window-adjust-process-window-size (list process windows)))))

(defun tramp-rpc-handle-eat--adjust-process-window-size (process windows)
  "Handler for eat's window adjust function to handle TRAMP-RPC PTY processes.
For tramp-rpc processes, resize the remote PTY and update eat's display.
For direct SSH PTY, let the original function handle it (SSH handles resize).
PROCESS is the process being handled.
WINDOWS is the list of windows displaying the process buffer."
  (cond
   ;; Direct SSH PTY - let original function handle it
   ((and (processp process)
         (process-get process :tramp-rpc-direct-ssh))
    (tramp-run-real-handler
     'eat--adjust-process-window-size (list process windows)))
   ;; RPC-based PTY - resize via RPC
   ((and (processp process)
         (process-get process :tramp-rpc-pty))
    (tramp-rpc--handle-pty-resize
       process windows
       ;; Size adjuster: ensure minimum of 1
       (lambda (width height)
         (cons (max width 1) (max height 1)))
       ;; Display updater: resize eat terminal and run hooks
       (lambda (width height)
         (when (and (boundp 'eat-terminal) eat-terminal
                    (fboundp 'eat-term-resize)
                    (fboundp 'eat-term-redisplay))
           (eat-term-resize eat-terminal width height)
           (eat-term-redisplay eat-terminal))
         (pcase major-mode
           ('eat-mode (run-hooks 'eat-update-hook))
           ('eshell-mode (run-hooks 'eat-eshell-update-hook))))))
   ;; Not our process, call original
   (t (tramp-run-real-handler
       'eat--adjust-process-window-size (list process windows)))))

;; ============================================================================
;; Process cleanup
;; ============================================================================

(defun tramp-rpc--terminate-pty-processes (vec connection-process connection)
  "Terminate remote PTYs for VEC and CONNECTION-PROCESS using CONNECTION.
Collect targets before issuing RPCs because processing a response may run
callbacks that mutate the process registry."
  (let ((reason (tramp-rpc--signal-reason "connection cleanup"))
        targets)
    (maphash
     (lambda (_local-process info)
       (when (and (plist-get info :rpc-pty)
                  (equal (tramp-rpc--connection-key (plist-get info :vec))
                         (tramp-rpc--connection-key vec))
                  (eq connection-process (plist-get info :connection-process)))
         (push (cons (plist-get info :vec) (plist-get info :pid)) targets)))
     tramp-rpc--pty-processes)
    (dolist (target targets)
      (tramp-rpc--best-effort
        (tramp-rpc--call (car target) "process.kill_pty"
                         `((pid . ,(cdr target)) (signal . 9) (reason . ,reason))
                         connection)))))

(defun tramp-rpc--cleanup-pty-processes (&optional vec connection-process remote-cleanup)
  "Clean up PTY processes for VEC and CONNECTION-PROCESS.
When REMOTE-CLEANUP is non-nil, request remote PTY termination before local
state is removed.  Independent direct SSH PTYs survive unexpected RPC
transport loss; explicit disconnect and global cleanup still remove them."
  (when (and remote-cleanup vec connection-process
             (process-live-p connection-process))
    (when-let* ((connection (tramp-rpc--get-connection vec)))
      (when (eq connection-process (tramp-rpc-connection-process connection))
        (tramp-rpc--terminate-pty-processes vec connection-process connection))))
  (maphash
   (lambda (local-process info)
     (when (and (or (null vec)
                    (equal (tramp-rpc--connection-key (plist-get info :vec))
                           (tramp-rpc--connection-key vec)))
                (or (null connection-process)
                    (eq connection-process (plist-get info :connection-process))))
       (let* ((connection
               (and connection-process
                    (tramp-rpc--process-connection connection-process)))
              (reason
               (and connection
                    (tramp-rpc-connection-cleanup-reason connection)))
              (preserve-direct
               (and (plist-get info :direct-ssh)
                    (memq reason
                          '(:transport-death :timeout :protocol-error)))))
         (unless preserve-direct
           ;; Keep tracking through delete-process so the wrapped sentinel and
           ;; user's sentinel are not suppressed.  The final remhash is
           ;; idempotent.
           (process-put local-process :tramp-rpc-transport-cleanup t)
           (process-put local-process :tramp-rpc-transport-dead t)
           (when (process-live-p local-process)
             (delete-process local-process))
           (remhash local-process tramp-rpc--pty-processes)))))
   tramp-rpc--pty-processes))

(defun tramp-rpc--cleanup-process-write-queues (&optional vec connection-process)
  "Remove write queues for VEC and CONNECTION-PROCESS.
When CONNECTION-PROCESS is non-nil, remove only that exact connection
generation.  With VEC nil, remove all queues."
  (let (stale)
    (maphash
     (lambda (key queue)
       (when (and (or (null vec)
                      (equal (tramp-rpc--connection-key (plist-get queue :vec))
                             (tramp-rpc--connection-key vec)))
                  (or (null connection-process)
                      (eq (plist-get queue :connection-process)
                          connection-process)))
         (push key stale)))
     tramp-rpc--process-write-queues)
    (dolist (key stale)
      (remhash key tramp-rpc--process-write-queues))))

(defun tramp-rpc--terminate-async-processes (vec connection-process connection)
  "Terminate remote pipe processes for VEC and CONNECTION-PROCESS.
CONNECTION is the captured transport generation and remains usable after that
generation has been detached from global connection lookup."
  (let ((reason (tramp-rpc--signal-reason "connection cleanup"))
        targets)
    (maphash
     (lambda (_local-process info)
       (when (and (equal (tramp-rpc--connection-key (plist-get info :vec))
                         (tramp-rpc--connection-key vec))
                  (eq connection-process (plist-get info :connection-process)))
         (push (cons (plist-get info :vec) (plist-get info :pid)) targets)))
     tramp-rpc--async-processes)
    (dolist (target targets)
      (tramp-rpc--best-effort
        (tramp-rpc--kill-remote-process
         (car target) (cdr target) 9 connection reason)))))

(defun tramp-rpc--relay-exiting-p (local-process info)
  "Return non-nil when pipe relay LOCAL-PROCESS already has its remote exit."
  (or (process-get local-process :tramp-rpc-remote-exited)
      (plist-get info :pending-exit)))

(defun tramp-rpc--cleanup-async-processes (&optional vec connection-process remote-cleanup)
  "Clean up async processes for VEC and CONNECTION-PROCESS.
When REMOTE-CLEANUP is non-nil, request remote process termination while the
transport is live.  When a persistent transport died unexpectedly, live
relays are suspended instead: their remote processes keep running and are
reattached by the next connection."
  (when (and remote-cleanup vec connection-process
             (process-live-p connection-process))
    (when-let* ((connection (tramp-rpc--get-connection vec)))
      (when (eq connection-process (tramp-rpc-connection-process connection))
        (tramp-rpc--terminate-async-processes vec connection-process connection))))
  (let ((suspend (and vec (tramp-rpc--suspend-on-loss-p connection-process)))
        suspended)
    (maphash
     (lambda (local-process info)
       (when (and (or (null vec)
                      (equal (tramp-rpc--connection-key (plist-get info :vec))
                             (tramp-rpc--connection-key vec)))
                  (or (null connection-process)
                      (eq (plist-get info :connection-process)
                          connection-process)))
         (cond
          ;; A relay whose remote exit was already received only needs its
          ;; local cat to finish draining; suspending and reattaching it would
          ;; overwrite the real exit status with unknown when the daemon has
          ;; already forgotten the acked exit.
          ((and suspend (tramp-rpc--relay-exiting-p local-process info))
           (tramp-rpc--forget-write-queue local-process info)
           (puthash local-process (plist-put info :connection-process nil)
                    tramp-rpc--async-processes))
          ((and suspend (process-live-p local-process))
           (tramp-rpc--suspend-relay local-process info)
           (setq suspended t))
          (t
           (tramp-rpc--teardown-async-relay local-process info)))))
     tramp-rpc--async-processes)
    (when suspended
      (tramp-rpc--persist-schedule-reconnect vec)))
  (tramp-rpc--cleanup-process-write-queues vec connection-process))

(defun tramp-rpc--teardown-async-relay (local-process info)
  "Delete pipe relay LOCAL-PROCESS with tracking INFO after transport loss."
  (tramp-rpc--cancel-process-timers tramp-rpc--async-processes local-process)
  (when-let* ((stderr-process (plist-get info :stderr-process)))
    (when (process-live-p stderr-process)
      (tramp-rpc--best-effort (delete-process stderr-process))))
  ;; Keep tracking while delete-process dispatches the wrapped sentinel.
  (process-put local-process :tramp-rpc-transport-cleanup t)
  (process-put local-process :tramp-rpc-transport-dead t)
  (when (process-live-p local-process)
    (delete-process local-process))
  (remhash local-process tramp-rpc--async-processes))

;; ============================================================================
;; Persistent processes
;; ============================================================================

;; With `tramp-rpc-persist-processes' the server is a daemon that keeps pipe
;; processes running when the transport dies unexpectedly.  Their relays are
;; then suspended: the local process objects, buffers, stderr relays and
;; queued output stay as they are, only the transport link is cleared.  Every
;; new persistent connection sends one `process.reattach' listing all
;; suspended relays with the last output sequence each received; the daemon
;; resumes delivery after it and terminates processes it no longer hears
;; about, such as those whose relay was deleted while suspended.

(defvar tramp-rpc--persist-reconnects (make-hash-table :test 'equal)
  "Automatic reconnection state per connection key.
Value is a plist with :vec, :attempt, :timer and :probe.")

(defvar tramp-rpc--persist-discarded (make-hash-table :test 'equal)
  "Remote processes whose relay ended while its connection was lost.
Keys are connection keys, values lists of (PID . REASON).  The next
reattach hands them to the daemon, which logs REASON when it terminates
the process.")

(defun tramp-rpc--persist-record-discard (relay vec pid)
  "Remember why RELAY, remote PID on VEC, ended while disconnected.
The reason names the Lisp code that deleted RELAY; it is shown now and
logged by the daemon when the next connection terminates the process."
  (let ((reason (tramp-rpc--signal-reason
                 "relay ended in Emacs while disconnected" relay)))
    (push (cons pid reason)
          (gethash (tramp-rpc--connection-key vec) tramp-rpc--persist-discarded))
    (message "tramp-rpc: %s ended while %s is unreachable; its remote process is terminated on reconnect (%s)"
             (process-name relay) (tramp-file-name-host vec) reason)))

(defun tramp-rpc--suspend-on-loss-p (connection-process)
  "Non-nil when relays of CONNECTION-PROCESS are suspended, not deleted.
That is the case when a persistent transport died without an explicit
disconnect."
  (and (tramp-rpc--persistent-transport-p connection-process)
       (when-let* ((conn (tramp-rpc--process-connection connection-process)))
         (memq (tramp-rpc-connection-cleanup-reason conn)
               '(:transport-death :timeout :protocol-error)))))

(defun tramp-rpc--suspend-relay (local-process info)
  "Detach pipe relay LOCAL-PROCESS with tracking INFO from its dead transport.
Any pending stdin writes are preserved on the relay so they are re-sent
after reattach rather than silently dropped."
  (when-let* ((transport (plist-get info :connection-process))
              (binary (process-get transport :tramp-rpc-binary-path)))
    (process-put local-process :tramp-rpc-binary-path binary))
  ;; Preserve any queued or in-flight stdin writes (with their seq numbers so
  ;; the daemon deduplicates an in-flight write that already arrived).
  (when-let* ((pid (plist-get info :pid))
              (vec (plist-get info :vec))
              (qkey (or (process-get local-process :tramp-rpc-write-queue-key)
                        (tramp-rpc--process-write-queue-key
                         vec pid (plist-get info :connection-process))))
              (queue (gethash qkey tramp-rpc--process-write-queues)))
    (let ((unsent (append (when-let* ((cur (plist-get queue :current)))
                            (list (list :vec vec :pid pid :data cur
                                        :seq (plist-get queue :current-seq))))
                          (plist-get queue :pending))))
      (when unsent
        (process-put local-process :tramp-rpc-suspended-writes
                     (append (process-get local-process :tramp-rpc-suspended-writes)
                             unsent))))
    (remhash qkey tramp-rpc--process-write-queues))
  (process-put local-process :tramp-rpc-suspended t)
  (process-put local-process :tramp-rpc-write-queue-key nil)
  (puthash local-process (plist-put info :connection-process nil)
           tramp-rpc--async-processes))

(defun tramp-rpc--attach-relay (local-process connection)
  "Route suspended pipe relay LOCAL-PROCESS through CONNECTION."
  (let ((transport (tramp-rpc-connection-process connection)))
    (process-put local-process :tramp-rpc-suspended nil)
    (process-put local-process :tramp-rpc-binary-path
                 (process-get transport :tramp-rpc-binary-path))
    (process-put local-process :tramp-rpc-connection connection)
    (process-put local-process :tramp-rpc-connection-process transport)
    (process-put local-process :tramp-rpc-write-queue-key nil)
    (when-let* ((info (gethash local-process tramp-rpc--async-processes)))
      (puthash local-process (plist-put info :connection-process transport)
               tramp-rpc--async-processes))))

(defun tramp-rpc--flush-suspended-writes (local-process)
  "Replay stdin writes saved when LOCAL-PROCESS was suspended."
  (when-let* ((saved (process-get local-process :tramp-rpc-suspended-writes)))
    (process-put local-process :tramp-rpc-suspended-writes nil)
    (when (process-live-p local-process)
      (dolist (item saved)
        (tramp-rpc--write-remote-process
         (plist-get item :vec)
         (plist-get item :pid)
         (plist-get item :data)
         local-process
         (plist-get item :seq))))))

(defconst tramp-rpc--persist-ack-delay 0.5
  "Seconds to batch output acknowledgements before sending them.")

(defvar tramp-rpc--persist-acks (make-hash-table :test 'eq)
  "Acknowledgements to send, per persistent transport process.
Each value maps a remote PID to (SEQ . EXITED).")

(defvar tramp-rpc--persist-ack-timer nil
  "Timer sending `tramp-rpc--persist-acks', or nil.")

(defun tramp-rpc--persist-note-received (local-process seq exited)
  "Record that relay LOCAL-PROCESS received output SEQ, or its exit if EXITED.
The daemon keeps output until it is acknowledged: bytes it wrote into a
connection that then died are replayed on reattach instead of lost."
  (when-let* ((info (gethash local-process tramp-rpc--async-processes))
              (transport (plist-get info :connection-process))
              ((tramp-rpc--persistent-transport-p transport))
              (pid (plist-get info :pid)))
    (let* ((acks (or (gethash transport tramp-rpc--persist-acks)
                     (puthash transport (make-hash-table)
                              tramp-rpc--persist-acks)))
           (entry (or (gethash pid acks)
                      (puthash pid (cons 0 nil) acks))))
      (when seq
        (setcar entry (max seq (car entry))))
      (when exited
        (setcdr entry t)))
    (unless tramp-rpc--persist-ack-timer
      (setq tramp-rpc--persist-ack-timer
            (run-at-time tramp-rpc--persist-ack-delay nil
                         #'tramp-rpc--persist-send-acks)))))

(defun tramp-rpc--persist-send-acks ()
  "Send batched acknowledgements to their transports that are still live.
Acknowledgements for a dead transport are dropped: the next reattach
reports the same sequences."
  (let ((pending tramp-rpc--persist-acks))
    (setq tramp-rpc--persist-ack-timer nil
          tramp-rpc--persist-acks (make-hash-table :test 'eq))
    (maphash
     (lambda (transport acks)
       (when-let* (((process-live-p transport))
                   ((not (tramp-rpc--transport-dead-p transport)))
                   (conn (tramp-rpc--process-connection transport)))
         (let (entries)
           (maphash (lambda (pid entry)
                      (push (append `((pid . ,pid) (seq . ,(car entry)))
                                    (when (cdr entry) '((exit . t))))
                            entries))
                    acks)
           (condition-case err
               (tramp-rpc--call-async (tramp-rpc-connection-vec conn)
                                      "process.ack"
                                      `((processes . ,(vconcat entries)))
                                      #'ignore conn)
             (error (tramp-rpc--debug "process.ack failed: %S" err))))))
     pending)))

(defun tramp-rpc--suspended-relays (vec)
  "Return the live suspended pipe relays of VEC's connection."
  (let ((key (tramp-rpc--connection-key vec))
        relays)
    (maphash
     (lambda (local-process info)
       (when (and (process-get local-process :tramp-rpc-suspended)
                  (process-live-p local-process)
                  (equal (tramp-rpc--connection-key (plist-get info :vec)) key))
         (push local-process relays)))
     tramp-rpc--async-processes)
    relays))

(defun tramp-rpc--relays-to-reattach (vec transport)
  "Return VEC's live pipe relays the daemon behind TRANSPORT must keep.
Besides suspended relays these are relays still routed through an earlier
persistent transport, whose loss may not have been noticed yet.  A new
client replaces that transport in the daemon, and the daemon terminates
every process the reattach does not list."
  (let ((key (tramp-rpc--connection-key vec))
        relays)
    (maphash
     (lambda (local-process info)
       (let ((current (plist-get info :connection-process)))
         (when (and (process-live-p local-process)
                    (not (tramp-rpc--relay-exiting-p local-process info))
                    (equal (tramp-rpc--connection-key (plist-get info :vec)) key)
                    (not (eq current transport))
                    (or (process-get local-process :tramp-rpc-suspended)
                        (tramp-rpc--persistent-transport-p current)))
           (push local-process relays))))
     tramp-rpc--async-processes)
    relays))

(defun tramp-rpc--relay-binary-path (relay)
  "Return the server binary whose daemon runs RELAY's process, or nil."
  (let ((transport (plist-get (gethash relay tramp-rpc--async-processes)
                              :connection-process)))
    (or (and transport (process-get transport :tramp-rpc-binary-path))
        (process-get relay :tramp-rpc-binary-path))))

(defun tramp-rpc--persist-pinned-binary (vec)
  "Return the server binary VEC must reconnect through, or nil.
This is the binary of the daemon running VEC's suspended relays.  Only
that daemon knows their processes, so VEC keeps using it until they are
gone, even when a newer binary has been deployed meanwhile."
  (let ((key (tramp-rpc--connection-key vec)))
    (catch 'found
      (maphash
       (lambda (relay info)
         (when-let* (((process-live-p relay))
                     ((equal (tramp-rpc--connection-key (plist-get info :vec)) key))
                     ((or (process-get relay :tramp-rpc-suspended)
                          (tramp-rpc--persistent-transport-p
                           (plist-get info :connection-process))))
                     (binary (tramp-rpc--relay-binary-path relay)))
           (throw 'found binary)))
       tramp-rpc--async-processes)
      nil)))

(defun tramp-rpc--report-missing-relay (vec relay binary fresh superseded)
  "Report that the daemon behind VEC does not know RELAY's process.
BINARY is the server binary of the daemon that ran it.  FRESH means the
daemon started after the process; SUPERSEDED lists the session IDs of
daemons it terminated."
  (message
   (cond ((and binary
               (member (tramp-rpc--persist-session-id vec binary) superseded))
          "tramp-rpc: %s was terminated with its superseded remote daemon; its exit status is unknown")
         (fresh
          "tramp-rpc: %s is unknown to a newly started remote daemon; its exit status is unknown")
         (t
          "tramp-rpc: %s is no longer known to the remote daemon; its exit status is unknown"))
   (process-name relay)))

(defun tramp-rpc--reattach-persisted-processes (vec connection)
  "Reconcile the daemon behind new CONNECTION with VEC's pipe relays.
Run from `tramp-rpc-connection-established-functions'.  Relays whose
process the daemon does not know get an unknown exit status.  Other
daemons of VEC in this Emacs, such as one of an older server build, are
superseded: nothing reaches their processes any more, so the daemon
terminates them.  When the request fails the relays stay suspended and
reconnection is retried."
  (when (tramp-rpc--persistent-transport-p
         (tramp-rpc-connection-process connection))
    (let* ((relays (tramp-rpc--relays-to-reattach
                    vec (tramp-rpc-connection-process connection)))
           (binaries (mapcar (lambda (relay)
                               (cons relay (tramp-rpc--relay-binary-path relay)))
                             relays))
           (key (tramp-rpc--connection-key vec))
           (discarded (gethash key tramp-rpc--persist-discarded)))
      ;; Replayed output follows the response; route it to the relays first.
      (dolist (relay relays)
        (tramp-rpc--attach-relay relay connection))
      (condition-case err
          (let* ((entries
                  (mapcar (lambda (relay)
                            `((pid . ,(process-get relay :tramp-rpc-pid))
                              (since . ,(or (plist-get
                                             (gethash relay tramp-rpc--async-processes)
                                             :last-seq)
                                            0))))
                          relays))
                 (result (tramp-rpc--call
                          vec "process.reattach"
                          `((processes . ,(vconcat entries))
                            ,@(when discarded
                                `((discarded
                                   . ,(vconcat
                                       (mapcar (lambda (entry)
                                                 `((pid . ,(car entry))
                                                   (reason . ,(cdr entry))))
                                               (reverse discarded))))))
                            (supersedes . ,(tramp-rpc--persist-session-prefix vec)))
                          connection))
                 (missing (append (alist-get 'missing result) nil))
                 (fresh (eq (alist-get 'fresh result) t))
                 (superseded (append (alist-get 'superseded result) nil)))
            ;; Relays may have ended while the request was pending.
            (let ((remaining (seq-difference
                              (gethash key tramp-rpc--persist-discarded)
                              discarded #'eq)))
              (if remaining
                  (puthash key remaining tramp-rpc--persist-discarded)
                (remhash key tramp-rpc--persist-discarded)))
            ;; A new persistent transport replaces any earlier transport in the
            ;; daemon, which terminates non-persistent RPC PTYs on the server.
            ;; Tear down local RPC PTY relays still bound to an earlier
            ;; transport so vterm/shell buffers do not appear live after takeover.
            (let ((transport (tramp-rpc-connection-process connection))
                  stale-ptys)
              (maphash
               (lambda (pty-proc pty-info)
                 (let ((pty-transport (plist-get pty-info :connection-process)))
                   (when (and (plist-get pty-info :rpc-pty)
                              (process-live-p pty-proc)
                              (equal (tramp-rpc--connection-key (plist-get pty-info :vec))
                                     key)
                              (not (eq pty-transport transport)))
                     (push pty-proc stale-ptys))))
               tramp-rpc--pty-processes)
              (dolist (pty-proc stale-ptys)
                (process-put pty-proc :tramp-rpc-transport-cleanup t)
                (process-put pty-proc :tramp-rpc-transport-dead t)
                (when (process-live-p pty-proc)
                  (delete-process pty-proc))
                (remhash pty-proc tramp-rpc--pty-processes)))
            (tramp-rpc--persist-cancel-reconnect vec)
            (when superseded
              (message "tramp-rpc: terminated %d superseded daemon(s) on %s and their processes"
                       (length superseded) (tramp-file-name-host vec)))
            (dolist (relay relays)
              (let ((pid (process-get relay :tramp-rpc-pid)))
                (if (memql pid missing)
                    (progn
                      (process-put relay :tramp-rpc-suspended-writes nil)
                      (tramp-rpc--report-missing-relay
                       vec relay (alist-get relay binaries) fresh superseded)
                      (tramp-rpc--queue-process-exit relay nil))
                  (tramp-rpc--flush-suspended-writes relay)))))
        ((error quit)
         (dolist (relay relays)
           (when-let* ((info (gethash relay tramp-rpc--async-processes)))
             (tramp-rpc--suspend-relay relay info)))
         (when relays
           (tramp-rpc--persist-schedule-reconnect vec))
         (signal (car err) (cdr err)))))))

(defun tramp-rpc--persist-reconcile (vec)
  "Connect to VEC and reattach its suspended relays.
A new connection reattaches through its established hook; a live one whose
earlier reattach failed is retried directly.  When `non-essential' is
non-nil and no live connection exists, do not block: schedule a background
reconnect probe instead."
  (let* ((existing (tramp-rpc--get-connection vec))
         (had-live (and existing
                        (process-live-p (tramp-rpc-connection-process existing))))
         (connection
          (catch 'non-essential
            (if (and non-essential (not had-live))
                (progn
                  (tramp-rpc--persist-schedule-reconnect vec)
                  nil)
              (tramp-rpc--ensure-connection vec)))))
    ;; Only call reattach directly when reusing a connection that was already
    ;; live (a newly opened connection already ran its established hook).
    (when (and had-live
               (tramp-rpc-connection-p connection)
               (tramp-rpc--suspended-relays vec))
      (tramp-rpc--reattach-persisted-processes vec connection))))

(defconst tramp-rpc--persist-resume-cooldown 5.0
  "Minimum seconds between failed synchronous resume attempts for one host.")

(defvar tramp-rpc--persist-resume-failed-at (make-hash-table :test 'equal)
  "Monotonic timestamp of the last failed synchronous resume per connection key.")

(defun tramp-rpc--persist-resume (process)
  "Make sure pipe relay PROCESS is attached before using its connection.
Reconnects when PROCESS is suspended and signals `remote-file-error' when
that is not possible."
  ;; The transport can be dead before its sentinel has run.  Retire it now
  ;; so the relay is suspended rather than written to a dead connection.
  (let ((transport (process-get process :tramp-rpc-connection-process)))
    (when (and (not (process-get process :tramp-rpc-suspended))
               (tramp-rpc--persistent-transport-p transport)
               (not (process-live-p transport)))
      (tramp-rpc--connection-transport-death
       transport (process-get process :tramp-rpc-vec) "transport died\n")))
  (when (process-get process :tramp-rpc-suspended)
    (let* ((vec (process-get process :tramp-rpc-vec))
           (key (tramp-rpc--connection-key vec))
           (now (float-time))
           (last-fail (gethash key tramp-rpc--persist-resume-failed-at))
           (cooling-down (and last-fail
                              (< (- now last-fail)
                                 tramp-rpc--persist-resume-cooldown)))
           (reconnect-pending (gethash key tramp-rpc--persist-reconnects))
           resume-error)
      (cond
       ;; Avoid blocking Emacs when a background reconnect probe is already
       ;; scheduled/running (unless the user explicitly invoked a command),
       ;; when `non-essential' is set, or while cooling down from a recent
       ;; failed synchronous attempt.
       ((or non-essential
            cooling-down
            (and reconnect-pending (null this-command)))
        (tramp-rpc--persist-schedule-reconnect vec))
       (t
        (condition-case err
            (progn
              (tramp-rpc--persist-reconcile vec)
              (remhash key tramp-rpc--persist-resume-failed-at))
          (error
           (setq resume-error err)
           (puthash key (float-time) tramp-rpc--persist-resume-failed-at)
           (tramp-rpc--debug "resume of %s failed: %S" process err)))))
      (when (process-get process :tramp-rpc-suspended)
        (signal 'remote-file-error
                (list (if resume-error
                          (format "Process %s is suspended: connection to %s is lost (%s)"
                                  (process-name process)
                                  (tramp-file-name-host vec)
                                  (error-message-string resume-error))
                        (format "Process %s is suspended: connection to %s is lost"
                                (process-name process)
                                (tramp-file-name-host vec)))))))))

(defun tramp-rpc--discard-suspended-processes (vec)
  "Delete VEC's suspended pipe relays for an explicit cleanup.
Their remote processes cannot be reached now; the daemon terminates them
when Emacs next connects to the host, or after its idle timeout."
  (tramp-rpc--persist-cancel-reconnect vec)
  (remhash (tramp-rpc--connection-key vec) tramp-rpc--persist-discarded)
  (dolist (relay (tramp-rpc--suspended-relays vec))
    (when-let* ((info (gethash relay tramp-rpc--async-processes)))
      (tramp-rpc--teardown-async-relay relay info))))

(defun tramp-rpc--persist-cancel-reconnect (vec)
  "Stop automatic reconnection for VEC."
  (let ((key (tramp-rpc--connection-key vec)))
    (when-let* ((state (gethash key tramp-rpc--persist-reconnects)))
      (when-let* ((timer (plist-get state :timer)))
        (cancel-timer timer))
      (when-let* ((probe (plist-get state :probe)))
        (process-put probe :tramp-rpc-cancelled t)
        (when (process-live-p probe)
          (delete-process probe)))
      (remhash key tramp-rpc--persist-reconnects))))

(defun tramp-rpc--persist-schedule-reconnect (vec &optional attempt)
  "Try to reconnect VEC after the delay for ATTEMPT (zero-based).
Does nothing when an attempt is already pending."
  (let* ((key (tramp-rpc--connection-key vec))
         (state (gethash key tramp-rpc--persist-reconnects)))
    (unless (or (plist-get state :timer) (plist-get state :probe))
      (let* ((attempt (or attempt 0))
             (delays (or tramp-rpc-persist-reconnect-delays '(30)))
             (delay (nth (min attempt (1- (length delays))) delays)))
        (puthash key
                 (list :vec vec :attempt attempt
                       :timer (run-at-time delay nil
                                           #'tramp-rpc--persist-reconnect-tick
                                           key))
                 tramp-rpc--persist-reconnects)))))

(defun tramp-rpc--persist-reconnect-tick (key)
  "Run one automatic reconnection attempt for connection KEY.
A background SSH probe runs first, so an unreachable host never blocks
Emacs; the blocking reconnect starts only once the host answers."
  (when-let* ((state (gethash key tramp-rpc--persist-reconnects))
              (vec (plist-get state :vec)))
    (let ((attempt (plist-get state :attempt)))
      (remhash key tramp-rpc--persist-reconnects)
      (cond
       ((null (tramp-rpc--suspended-relays vec)))
       ((when-let* ((conn (tramp-rpc--get-connection vec)))
          (process-live-p (tramp-rpc-connection-process conn)))
        (condition-case err
            (tramp-rpc--persist-reconcile vec)
          (error
           (tramp-rpc--debug "reattach to %s failed: %S" key err)
           (tramp-rpc--persist-schedule-reconnect vec (1+ attempt)))))
       (t
        (let (probe)
          (setq probe
                (tramp-rpc--start-reachability-probe
                 vec (lambda (reachable)
                       (unless (and probe (process-get probe :tramp-rpc-cancelled))
                         (tramp-rpc--persist-probe-finished vec attempt reachable)))))
          (when probe
            (puthash key (list :vec vec :attempt attempt :probe probe)
                     tramp-rpc--persist-reconnects))))))))

(defun tramp-rpc--persist-probe-finished (vec attempt reachable)
  "Continue automatic reconnection of VEC after probe ATTEMPT.
REACHABLE is non-nil when the host answered."
  (let ((key (tramp-rpc--connection-key vec)))
    (remhash key tramp-rpc--persist-reconnects)
    (if (not reachable)
        (tramp-rpc--persist-schedule-reconnect vec (1+ attempt))
      ;; Leave the sentinel before running the reconnect, and record the timer
      ;; in `tramp-rpc--persist-reconnects' so `persist-cancel-reconnect' can
      ;; cancel it.  Avoid triggering a blocking deploy/prompt from a timer.
      (let ((timer
             (run-at-time
              0 nil
              (lambda ()
                (remhash key tramp-rpc--persist-reconnects)
                (when (tramp-rpc--suspended-relays vec)
                  (condition-case err
                      (let ((tramp-rpc-deploy-auto-deploy nil))
                        (tramp-rpc--persist-reconcile vec))
                    (error
                     (tramp-rpc--debug "reconnect to %s failed: %S" key err)))
                  (when (tramp-rpc--suspended-relays vec)
                    (tramp-rpc--persist-schedule-reconnect vec (1+ attempt))))))))
        (puthash key (list :vec vec :attempt attempt :timer timer)
                 tramp-rpc--persist-reconnects)))))

;; Install optional terminal emulator handlers after their packages load.
(defun tramp-rpc-process-install-optional-handlers ()
  "Install handlers for loaded optional terminal packages."
  (when (featurep 'vterm)
    (tramp-rpc--add-external-operation
     'vterm--window-adjust-process-window-size
     #'tramp-rpc-handle-vterm--window-adjust-process-window-size
     'tramp-rpc 'process))
  (when (featurep 'eat)
    (tramp-rpc--add-external-operation
     'eat--adjust-process-window-size
     #'tramp-rpc-handle-eat--adjust-process-window-size
     'tramp-rpc 'process)))

(defun tramp-rpc--process-handler-remove ()
  "Remove handlers."
  (tramp-rpc--remove-external-operation
   'vterm--window-adjust-process-window-size 'tramp-rpc)
  (tramp-rpc--remove-external-operation
   'eat--adjust-process-window-size 'tramp-rpc))

;; ============================================================================
;; Unload support
;; ============================================================================

(defun tramp-rpc-process-unload-function ()
  "Unload function for tramp-rpc-process.
Removes handlers and cleans up async processes."
  ;; Remove all handlers
  (tramp-rpc--process-handler-remove)
  (remove-hook 'tramp-rpc-connection-established-functions
               #'tramp-rpc--reattach-persisted-processes)
  (maphash (lambda (_key state)
             (tramp-rpc--persist-cancel-reconnect (plist-get state :vec)))
           tramp-rpc--persist-reconnects)
  (when tramp-rpc--persist-ack-timer
    (cancel-timer tramp-rpc--persist-ack-timer)
    (setq tramp-rpc--persist-ack-timer nil))
  ;; Clean up all async processes.  Without a VEC nothing is suspended.
  (tramp-rpc--cleanup-async-processes)
  ;; Clean up PTY processes.
  (tramp-rpc--cleanup-pty-processes)
  ;; Return nil to allow normal unload to proceed
  nil)

(defun tramp-rpc--dispatch-process-notification (local-process method params)
  "Apply process notification METHOD with PARAMS to relay LOCAL-PROCESS."
  (let ((pty (gethash local-process tramp-rpc--pty-processes)))
    (pcase method
      ("process.output"
       (if pty
           (when-let* ((output (alist-get 'stdout params)))
             (tramp-rpc--queue-pty-delivery
              local-process (tramp-rpc--binary-bytes output)))
         (tramp-rpc--handle-process-output-notification local-process params)))
      ("process.exit"
       (if pty
           (tramp-rpc--queue-pty-delivery
            local-process nil (alist-get 'exit_code params) t
            (alist-get 'signal params))
         (tramp-rpc--persist-note-received local-process nil t)
         (tramp-rpc--queue-process-exit
          local-process (alist-get 'exit_code params)
          (alist-get 'signal params)))))))

(defun tramp-rpc--handle-process-notification (process method params)
  "Dispatch process notification METHOD with PARAMS received on PROCESS.
Notifications for a PID whose start is still being registered are kept for
`tramp-rpc--register-managed-process'; others for unknown PIDs belong to
processes that are already gone."
  (when (member method '("process.output" "process.exit"))
    (let* ((pid (alist-get 'pid params))
           (local-process
            (or (tramp-rpc--find-notification-process
                 tramp-rpc--async-processes process pid)
                (tramp-rpc--find-notification-process
                 tramp-rpc--pty-processes process pid))))
      (cond
       (local-process
        (tramp-rpc--dispatch-process-notification local-process method params))
       ((> tramp-rpc--process-starts 0)
        (setq tramp-rpc--early-process-notifications
              (append tramp-rpc--early-process-notifications
                      (list (cl-list* process pid method params)))))))))

;; Relay teardown runs from the transport's generation cleanup: remote
;; children are signalled while the transport is still live, local relays
;; are removed once it is dead.  Register these internal callbacks even when
;; this module is loaded standalone, so relays cannot outlive the transport.
(add-hook 'tramp-rpc-transport-terminate-functions
          #'tramp-rpc--terminate-async-processes t)
(add-hook 'tramp-rpc-transport-terminate-functions
          #'tramp-rpc--terminate-pty-processes t)
(add-hook 'tramp-rpc-transport-cleanup-functions
          #'tramp-rpc--cleanup-async-processes t)
(add-hook 'tramp-rpc-transport-cleanup-functions
          #'tramp-rpc--cleanup-pty-processes t)
(add-hook 'tramp-rpc-notification-functions
          #'tramp-rpc--handle-process-notification t)
(add-hook 'tramp-rpc-connection-established-functions
          #'tramp-rpc--reattach-persisted-processes)

(provide 'tramp-rpc-process)
;;; tramp-rpc-process.el ends here
