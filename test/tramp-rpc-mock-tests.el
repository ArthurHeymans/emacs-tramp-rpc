;;; tramp-rpc-mock-tests.el --- Mock tests for TRAMP RPC (CI-compatible)  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Arthur Heymans <arthur@aheymans.xyz>

;; Author: Arthur Heymans <arthur@aheymans.xyz>
;; Assisted-by: various LLMs

;; This file is part of tramp-rpc.

;;; Commentary:

;; This file provides mock tests that can run in CI without SSH access.
;; It tests the RPC server directly via a local pipe connection.
;;
;; These tests focus on:
;; - Protocol correctness (MessagePack encoding/decoding)
;; - Server response handling
;; - Error handling
;;
;; Run with:
;;   emacs -Q --batch -l test/tramp-rpc-mock-tests.el -f tramp-rpc-mock-test-all

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'jsonrpc)

(defvar tramp-rpc-mock-test--network-guard nil
  "Non-nil while mock selectors must not create network processes.")

(defvar tramp-rpc-mock-test--isolate-tests nil
  "Non-nil while a TRAMP-RPC mock selector is running.")

(defun tramp-rpc-mock-test--guard-network (orig &rest args)
  "Reject network APIs while a mock selector is running."
  (if tramp-rpc-mock-test--network-guard
      (error "mock test attempted network creation: %S" args)
    (apply orig args)))

(defun tramp-rpc-mock-test--network-program-p (program)
  "Return non-nil when PROGRAM is an SSH-family network launcher."
  (member (downcase (file-name-nondirectory (format "%s" program)))
          '("ssh" "ssh.exe" "scp" "scp.exe")))

(defun tramp-rpc-mock-test--ssh-or-scp-remote-p ()
  "Return non-nil when `default-directory' uses an SSH or scp method."
  (when (and (fboundp 'tramp-tramp-file-p)
             (tramp-tramp-file-p default-directory))
    (member (tramp-file-name-method
             (tramp-dissect-file-name default-directory))
            '("ssh" "scp"))))

(defun tramp-rpc-mock-test--guard-process-program (program)
  "Reject guarded SSH/scp execution, without affecting local commands."
  (when (and tramp-rpc-mock-test--network-guard
             (or (tramp-rpc-mock-test--network-program-p program)
                 (tramp-rpc-mock-test--ssh-or-scp-remote-p)))
    (error "mock test attempted SSH/scp execution: %S" program)))

(defun tramp-rpc-mock-test--guard-ssh-process (orig name buffer program &rest args)
  "Reject SSH/scp process creation while a mock selector is running."
  (tramp-rpc-mock-test--guard-process-program program)
  (apply orig name buffer program args))

(defun tramp-rpc-mock-test--guard-make-process (orig &rest args)
  "Reject SSH/scp commands passed to `make-process' in mock selectors."
  (let ((command (plist-get args :command)))
    (when (consp command)
      (tramp-rpc-mock-test--guard-process-program (car command)))
    (apply orig args)))

(defun tramp-rpc-mock-test--guard-call-process (orig program &rest args)
  "Reject synchronous SSH/scp process execution in mock selectors."
  (tramp-rpc-mock-test--guard-process-program program)
  (apply orig program args))

(defun tramp-rpc-mock-test--guard-call-process-region
    (orig start end program &optional delete buffer display &rest args)
  "Reject synchronous SSH/scp region process execution in mock selectors."
  (tramp-rpc-mock-test--guard-process-program program)
  (apply orig start end program delete buffer display args))

(defun tramp-rpc-mock-test--guard-process-file
    (orig program &optional infile destination display &rest args)
  "Reject synchronous SSH/scp file process execution in mock selectors."
  (tramp-rpc-mock-test--guard-process-program program)
  (apply orig program infile destination display args))

(advice-add 'open-network-stream :around #'tramp-rpc-mock-test--guard-network)
(advice-add 'make-network-process :around #'tramp-rpc-mock-test--guard-network)
(advice-add 'start-process :around #'tramp-rpc-mock-test--guard-ssh-process)
(advice-add 'make-process :around #'tramp-rpc-mock-test--guard-make-process)
(advice-add 'call-process :around #'tramp-rpc-mock-test--guard-call-process)
(advice-add 'call-process-region :around #'tramp-rpc-mock-test--guard-call-process-region)
(advice-add 'process-file :around #'tramp-rpc-mock-test--guard-process-file)

;; Compute project root at load time
(defvar tramp-rpc-mock-test--project-root
  (expand-file-name "../" (file-name-directory
                           (or load-file-name buffer-file-name
                               (expand-file-name "test/tramp-rpc-mock-tests.el"))))
  "Project root directory, computed at load time.")

(defconst tramp-rpc-mock-test--minimum-tramp-version
  (string-trim
   (with-temp-buffer
     (insert-file-contents
      (expand-file-name "test/min-tramp-version"
                        tramp-rpc-mock-test--project-root))
     (buffer-string)))
  "Minimum supported TRAMP version for the test suite.")

;; Load tramp-rpc modules and the configured TRAMP checkout when available.
(let ((lisp-dir (expand-file-name "lisp" tramp-rpc-mock-test--project-root))
      (source (getenv "TRAMP_SOURCE")))
  (add-to-list 'load-path lisp-dir)
  (when (and (not (string-empty-p (or source "")))
             (file-directory-p (expand-file-name "lisp" source)))
    (add-to-list 'load-path (expand-file-name "lisp" source))))

;; Mock tests use the installed msgpack dependency; they never install or
;; refresh packages, which could turn a local test run into network I/O.
(unless (or (require 'msgpack nil t)
            (progn
              (require 'package)
              (package-initialize)
              (require 'msgpack nil t)))
  (error "tramp-rpc mock tests require an installed msgpack.el"))

(require 'tramp-rpc-protocol)


(defun tramp-rpc-mock-test--bytes-string (data)
  "Return DATA as a plain byte string, unwrapping MessagePack bin."
  (if (msgpack-bin-p data)
      (msgpack-bin-string data)
    data))

(defun tramp-rpc-mock-test--run-guarded (selector)
  "Run SELECTOR with ERT, failing when it selects or executes nothing.
CI uses this instead of a bare `ert-run-tests-batch-and-exit' so a renamed
tag, a load error, or a broken environment cannot turn a job green while
it exercised no tests.  Skipped tests count as expected results in ERT, so
the executed count excludes them."
  (let* ((tramp-rpc-mock-test--isolate-tests t)
         (tests (ert-select-tests selector t))
         (selected (length tests)))
    (unless (> selected 0)
      (error "ERT selector %S selected zero tests" selector))
    (let* ((stats (ert-run-tests-batch selector))
           (skipped (ert-stats-skipped stats))
           (executed (- (ert-stats-completed stats) skipped)))
      (message "ERT counts: selected=%d executed=%d skipped=%d"
               selected executed skipped)
      (when (= executed 0)
        (error "ERT selector %S executed zero tests (all %d selected tests skipped)"
               selector skipped))
      (kill-emacs (if (> (ert-stats-completed-unexpected stats) 0) 1 0)))))

(defun tramp-rpc-mock-test--wait-for (predicate description &optional process)
  "Run the event loop until PREDICATE succeeds or report DESCRIPTION."
  (let ((deadline (+ (float-time) 1.0)))
    (while (and (< (float-time) deadline) (not (funcall predicate)))
      (accept-process-output process 0.01))
    (unless (funcall predicate)
      (error "Timed out waiting for %s (process status: %S)"
             description (and (processp process) (process-status process))))))

;;; ============================================================================
;;; Protocol Tests (No server required)
;;; ============================================================================

(ert-deftest tramp-rpc-mock-test-protocol-encode-request ()
  "Test MessagePack-RPC request encoding."
  (let* ((result (tramp-rpc-protocol-encode-request-with-id "file.stat" '((path . "/test"))))
         (id (car result))
         (bytes (cdr result)))
    ;; Should be a unibyte string with length prefix
    (should (stringp bytes))
    (should (not (multibyte-string-p bytes)))
    (should (>= (length bytes) 4))
    ;; Read length prefix
    (let* ((len (msgpack-bytes-to-unsigned (substring bytes 0 4)))
           (payload (substring bytes 4))
           ;; Decode the MessagePack payload
           (msgpack-map-type 'alist)
           (msgpack-key-type 'symbol)
           (parsed (msgpack-read-from-string payload)))
      ;; Length should match payload
      (should (= len (length payload)))
      ;; Check structure
      (should (assoc 'version parsed))
      (should (equal (cdr (assoc 'version parsed)) "2.0"))
      (should (assoc 'method parsed))
      (should (equal (cdr (assoc 'method parsed)) "file.stat"))
      (should (assoc 'params parsed))
      (should (equal (cdr (assoc 'path (cdr (assoc 'params parsed)))) "/test"))
      (should (assoc 'id parsed))
      ;; ID should match returned ID
      (should (equal (cdr (assoc 'id parsed)) id)))))

(ert-deftest tramp-rpc-mock-test-protocol-decode-success ()
  "Test MessagePack-RPC success response decoding."
  (let* ((response-data '((version . "2.0") (id . 1) (result . ((exists . t)))))
         (response-bytes (msgpack-encode response-data)))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert response-bytes)
      (let ((response (tramp-rpc-protocol-decode-response (current-buffer) (point-min))))
        (should (plist-get response :id))
        (should (equal (plist-get response :id) 1))
        (should (plist-get response :result))
        (should-not (tramp-rpc-protocol-error-p response))))))

(ert-deftest tramp-rpc-mock-test-protocol-decode-error ()
  "Test MessagePack-RPC error response decoding."
  (let* ((response-data '((version . "2.0")
                          (id . 1)
                          (error . ((code . -32001) (message . "File not found")))))
         (response-bytes (msgpack-encode response-data)))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert response-bytes)
      (let ((response (tramp-rpc-protocol-decode-response (current-buffer) (point-min))))
        (should (tramp-rpc-protocol-error-p response))
        (should (= (tramp-rpc-protocol-error-code response) -32001))
        (should (equal (tramp-rpc-protocol-error-message response) "File not found"))))))


(ert-deftest tramp-rpc-mock-test-protocol-batch-encode ()
  "Test MessagePack-RPC batch request encoding."
  (let* ((requests '(("file.stat" . ((path . "/a")))
                     ("file.stat" . ((path . "/b")))))
         (result (tramp-rpc-protocol-encode-request-with-id
                  "batch" (tramp-rpc-protocol-batch-params requests)))
         (bytes (cdr result)))
    ;; Skip length prefix and decode
    (let* ((payload (substring bytes 4))
           (msgpack-map-type 'alist)
           (msgpack-key-type 'symbol)
           (msgpack-array-type 'list)
           (parsed (msgpack-read-from-string payload)))
      ;; Should be a single request with batch method
      (should (assoc 'method parsed))
      (should (equal (cdr (assoc 'method parsed)) "batch"))
      (should (assoc 'params parsed))
      (let ((params (cdr (assoc 'params parsed))))
        (should (assoc 'requests params))
        (let ((reqs (cdr (assoc 'requests params))))
          (should (= (length reqs) 2)))))))

(ert-deftest tramp-rpc-mock-test-protocol-batch-decode ()
  "Test MessagePack-RPC batch response decoding."
  (let* ((response-plist '(:id 1
                           :result ((results . (((result . t))
                                                ((error (code . -32003)
                                                        (message . "Error")
                                                        (data (os_errno . 20)))))))))
         (decoded (tramp-rpc-protocol-decode-batch-response response-plist)))
    (should (listp decoded))
    (should (= (length decoded) 2))
    ;; First result is success
    (should (eq (car decoded) t))
    ;; Second is error, including structured errno data.
    (should (plist-get (cadr decoded) :error))
    (should (= 20 (alist-get 'os_errno (plist-get (cadr decoded) :data))))))

(ert-deftest tramp-rpc-mock-test-protocol-length-framing ()
  "Test length-prefixed framing functions."
  (let* ((test-data '((foo . "bar")))
         (payload (msgpack-encode test-data))
         (framed (tramp-rpc-protocol--length-prefix payload)))
    ;; Length should be encoded in first 4 bytes
    (should (= (length framed) (+ 4 (length payload))))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert framed)
      (set-marker (mark-marker) (point-min))
      (should (= (tramp-rpc-protocol-read-length (current-buffer)) (length payload))))
    ;; Try reading a complete message
    (let* ((response '((version . "2.0") (id . 42) (result . t)))
           (response-payload (msgpack-encode response))
           (response-framed (tramp-rpc-protocol--length-prefix response-payload)))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert response-framed)
        (set-marker (mark-marker) (point-min))
        (let ((read-result (tramp-rpc-protocol-try-read-message (current-buffer))))
          (should read-result)
          (should (= (plist-get read-result :id) 42)))))))

(ert-deftest tramp-rpc-mock-test-protocol-incomplete-message ()
  "Test handling of incomplete messages."
  (let* ((response '((version . "2.0") (id . 1) (result . t)))
         (payload (msgpack-encode response))
         (framed (tramp-rpc-protocol--length-prefix payload)))
    ;; Truncate the message - too short for length header
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert (substring framed 0 3))
      (set-marker (mark-marker) (point-min))
      (should-not (tramp-rpc-protocol-try-read-message (current-buffer))))
    ;; Truncate the message - has length header but incomplete payload
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert (substring framed 0 5))
      (set-marker (mark-marker) (point-min))
      (should-not (tramp-rpc-protocol-try-read-message (current-buffer))))))

(ert-deftest tramp-rpc-mock-test-protocol-rejects-trailing-frame-data ()
  "A declared frame must contain exactly one MessagePack object."
  (let* ((response '((version . "2.0") (id . 1) (result . t)))
         (payload (concat (msgpack-encode response) (unibyte-string 0)))
         (framed (tramp-rpc-protocol--length-prefix payload)))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert framed)
      (set-marker (mark-marker) (point-min))
      (should-error
       (tramp-rpc-protocol-try-read-message (current-buffer)))
      (should (= (mark-marker) (point-min))))))

(ert-deftest tramp-rpc-mock-test-protocol-rejects-oversized-frame ()
  "Reject oversized declared frames before buffering their payload."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (msgpack-unsigned-to-bytes
             (1+ tramp-rpc-protocol-max-frame-size) 4))
    (set-marker (mark-marker) (point-min))
    (should-error
     (tramp-rpc-protocol-try-read-message (current-buffer)))))

(ert-deftest tramp-rpc-mock-test-protocol-rejects-oversized-request ()
  "Reject an oversized request before it reaches the transport."
  (let ((tramp-rpc-protocol-max-frame-size 32)
        (tramp-rpc-protocol--request-id 0))
    (should-error
     (tramp-rpc-protocol-encode-request-with-id
      "file.stat" `((padding . ,(make-string 64 ?x))))
     :type 'tramp-rpc-protocol-frame-too-large)))

(ert-deftest tramp-rpc-mock-test-protocol-filter-fails-malformed-connection ()
  "Malformed input is contained by the filter and retires the transport."
  (let* ((buffer (generate-new-buffer " *tramp-rpc-malformed-filter*"))
         (process (make-process :name "tramp-rpc-malformed-filter"
                                :buffer buffer
                                :command '("cat")
                                :connection-type 'pipe
                                :coding 'binary
                                :noquery t))
         (vec (tramp-dissect-file-name "/rpc:mock:/"))
         cleaned)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (set-buffer-multibyte nil)
            (set-marker (mark-marker) (point-min)))
          (process-put process :tramp-rpc-vec vec)
          (cl-letf (((symbol-function 'tramp-rpc--cleanup-connection-generation)
                     (lambda (clean-process clean-vec event reason &rest _)
                       (setq cleaned (list clean-process clean-vec event reason)))))
            (tramp-rpc--connection-filter
             process
             (msgpack-unsigned-to-bytes
              (1+ tramp-rpc-protocol-max-frame-size) 4)))
          (should (eq (nth 0 cleaned) process))
          (should (equal (nth 1 cleaned) vec))
          (should (eq (nth 3 cleaned) :protocol-error))
          (should-not (process-live-p process)))
      (when (process-live-p process) (delete-process process))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

;;; ============================================================================
;;; MessagePack-RPC ID Generation Tests
;;; ============================================================================

(ert-deftest tramp-rpc-mock-test-protocol-id-uniqueness ()
  "Test that request IDs are unique."
  (let ((ids (make-hash-table :test 'equal)))
    (dotimes (_ 100)
      (let* ((result (tramp-rpc-protocol-encode-request-with-id "test" nil))
             (id (car result)))
        (should-not (gethash id ids))
        (puthash id t ids)))))

;;; ============================================================================
;;; Mode String Conversion Tests
;;; ============================================================================

(ert-deftest tramp-rpc-mock-test-mode-to-string ()
  "Test mode integer to string conversion using `tramp-file-mode-from-int'.
The server sends the full st_mode value including file type bits."
  ;; Regular file with 644 permissions (S_IFREG = #o100000)
  (let ((mode-str (tramp-file-mode-from-int (logior #o100000 #o644))))
    (should (equal mode-str "-rw-r--r--")))
  ;; Directory with 755 permissions (S_IFDIR = #o040000)
  (let ((mode-str (tramp-file-mode-from-int (logior #o040000 #o755))))
    (should (equal mode-str "drwxr-xr-x")))
  ;; Symlink (S_IFLNK = #o120000)
  (let ((mode-str (tramp-file-mode-from-int (logior #o120000 #o777))))
    (should (string-prefix-p "l" mode-str))))

;;; ============================================================================
;;; File Attributes Conversion Tests
;;; ============================================================================

(ert-deftest tramp-rpc-mock-test-convert-file-attributes ()
  "Test conversion of stat result to Emacs attributes."
  (when (fboundp 'tramp-rpc--convert-file-attributes)
    (let* ((stat-result `((type . "file")
                          (size . 1234)
                          (mode . ,(logior #o100000 #o644))  ; S_IFREG | 0644
                          (nlinks . 1)
                          (uid . 1000)
                          (gid . 1000)
                          (atime . 1700000000)
                          (mtime . 1700000001)
                          (ctime . 1700000002)
                          (inode . 12345)
                          (dev . 1)))
           (attrs (tramp-rpc--convert-file-attributes stat-result 'integer)))
      ;; Type should be nil for regular file
      (should (null (file-attribute-type attrs)))
      ;; Size
      (should (= (file-attribute-size attrs) 1234))
      ;; UIDs
      (should (= (file-attribute-user-id attrs) 1000))
      (should (= (file-attribute-group-id attrs) 1000))
      ;; Link count
      (should (= (file-attribute-link-number attrs) 1)))))

(ert-deftest tramp-rpc-mock-test-quote-remote-looking-symlink-targets ()
  "Remote-looking symlink targets are quoted before they reach TRAMP."
  (let* ((target "/ssh:$SENSITIVE_DATA@remote-host:")
         (encoded-target (encode-coding-string target 'utf-8-unix))
         (stat-result `((type . "symlink")
                        (link_target . ,encoded-target)
                        (mode . ,(logior #o120000 #o777))
                        (nlinks . 1)
                        (uid . 1000)
                        (gid . 1000)
                        (atime . 1700000000)
                        (mtime . 1700000001)
                        (ctime . 1700000002)
                        (inode . 12345)
                        (dev . 1)))
         (attribute-target
          (file-attribute-type
           (tramp-rpc--convert-file-attributes stat-result 'integer))))
    (cl-letf (((symbol-function 'tramp-rpc--call-file-stat)
               (lambda (_vec _localname &optional _lstat) stat-result)))
      (let ((symlink-target
             (tramp-rpc-handle-file-symlink-p "/rpc:mockhost:/tmp/link")))
        (should (file-name-quoted-p symlink-target))
        (should (equal (file-name-unquote symlink-target) target))))
    (should (file-name-quoted-p attribute-target))
    (should (equal (file-name-unquote attribute-target) target))))

;;; ============================================================================
;;; Local Server Tests (runs actual server)
;;; ============================================================================

(defvar tramp-rpc-mock-test-server-process nil
  "Process for the local test server.")

(defvar tramp-rpc-mock-test-server-buffer nil
  "Buffer for server output.")

(defvar tramp-rpc-mock-test-temp-dir nil
  "Temporary directory for tests.")

(defun tramp-rpc-mock-test--find-server ()
  "Find the RPC server executable or Python script."
  (let* ((rust-binary (expand-file-name "target/release/tramp-rpc-server"
                                         tramp-rpc-mock-test--project-root))
         (rust-binary-server (expand-file-name "server/target/release/tramp-rpc-server"
                                                tramp-rpc-mock-test--project-root))
         ;; Cross-compiled binaries (CI uses target triple in path)
         (rust-binary-musl (expand-file-name "target/x86_64-unknown-linux-musl/release/tramp-rpc-server"
                                              tramp-rpc-mock-test--project-root))
         (rust-debug (expand-file-name "target/debug/tramp-rpc-server"
                                        tramp-rpc-mock-test--project-root))
         (rust-debug-server (expand-file-name "server/target/debug/tramp-rpc-server"
                                               tramp-rpc-mock-test--project-root)))
    (cond
     ((file-executable-p rust-binary) rust-binary)
     ((file-executable-p rust-binary-server) rust-binary-server)
     ((file-executable-p rust-binary-musl) rust-binary-musl)
     ((file-executable-p rust-debug) rust-debug)
     ((file-executable-p rust-debug-server) rust-debug-server)
     (t nil))))

(defun tramp-rpc-mock-test--start-server ()
  "Start a local RPC server for testing."
  (let ((server (tramp-rpc-mock-test--find-server)))
    (unless server
      (error "No RPC server found. Build with 'cargo build --release'"))
    (setq tramp-rpc-mock-test-temp-dir (make-temp-file "tramp-rpc-test" t))
    (setq tramp-rpc-mock-test-server-buffer (generate-new-buffer "*tramp-rpc-test-server*"))
    ;; Set buffer to unibyte for binary protocol and init mark for framing
    (with-current-buffer tramp-rpc-mock-test-server-buffer
      (set-buffer-multibyte nil)
      (set-marker (mark-marker) (point-min)))
    (setq tramp-rpc-mock-test-server-process
          (let ((process-connection-type nil))  ; Use pipes
            (start-process "test-server" tramp-rpc-mock-test-server-buffer server)))
    (set-process-query-on-exit-flag tramp-rpc-mock-test-server-process nil)
    ;; Use binary coding for MessagePack protocol
    (set-process-coding-system tramp-rpc-mock-test-server-process 'binary 'binary)
    ;; Use an explicit filter to append output with regular `insert'.
    ;; The default process filter uses `insert-before-markers' which
    ;; moves ALL markers (including mark-marker) past the inserted text,
    ;; breaking the mark-based framing used by the protocol functions.
    (set-process-filter
     tramp-rpc-mock-test-server-process
     (lambda (process output)
       (when (buffer-live-p (process-buffer process))
         (with-current-buffer (process-buffer process)
           (goto-char (point-max))
           (insert output)))))
    ;; Wait for server to be ready
    (sleep-for 0.1)
    tramp-rpc-mock-test-server-process))

(defun tramp-rpc-mock-test--stop-server ()
  "Stop the local RPC server."
  (when (and tramp-rpc-mock-test-server-process
             (process-live-p tramp-rpc-mock-test-server-process))
    (delete-process tramp-rpc-mock-test-server-process))
  (when (buffer-live-p tramp-rpc-mock-test-server-buffer)
    (kill-buffer tramp-rpc-mock-test-server-buffer))
  (when (and tramp-rpc-mock-test-temp-dir
             (file-directory-p tramp-rpc-mock-test-temp-dir))
    (delete-directory tramp-rpc-mock-test-temp-dir t))
  (setq tramp-rpc-mock-test-server-process nil
        tramp-rpc-mock-test-server-buffer nil
        tramp-rpc-mock-test-temp-dir nil))

(defun tramp-rpc-mock-test--rpc-call (method params)
  "Send an RPC call to the local test server.
Returns the result or signals an error."
  (unless (and tramp-rpc-mock-test-server-process
               (process-live-p tramp-rpc-mock-test-server-process))
    (error "Server not running"))
  (let* ((id-and-request (tramp-rpc-protocol-encode-request-with-id method params))
         (expected-id (car id-and-request))
         (request (cdr id-and-request)))
    ;; Send request (binary with length prefix, no newline)
    (process-send-string tramp-rpc-mock-test-server-process request)
    ;; Read response using length-prefixed framing
    (with-current-buffer tramp-rpc-mock-test-server-buffer
      (let ((timeout 5.0)
            response)
        (while (and (not response) (> timeout 0))
          (accept-process-output tramp-rpc-mock-test-server-process 0.1)
          ;; Try to read a complete message
          (let ((result (tramp-rpc-protocol-try-read-message (current-buffer))))
            (when result
              (setq response result)
              ;; Remove consumed data
              (delete-region (point-min) (mark-marker))
              (set-marker (mark-marker) (point-min))))
          (cl-decf timeout 0.1))
        (unless response
          (error "Timeout waiting for RPC response"))
        (if (tramp-rpc-protocol-error-p response)
            (list :error (tramp-rpc-protocol-error-message response)
                  :code (tramp-rpc-protocol-error-code response)
                  :data (tramp-rpc-protocol-error-data response))
          (plist-get response :result))))))

;;; Server tests (require server to be available)

(ert-deftest tramp-rpc-mock-test-server-system-info ()
  "Test system.info RPC call."
  :tags '(:server)
  (skip-unless (tramp-rpc-mock-test--find-server))
  (unwind-protect
      (progn
        (tramp-rpc-mock-test--start-server)
        (let ((result (tramp-rpc-mock-test--rpc-call "system.info" nil)))
          (should result)
          (should-not (plist-get result :error))
          ;; Check expected fields
          (should (= (alist-get 'protocol_revision result)
                     tramp-rpc-protocol-revision))
          (should (assoc 'uid result))
          (should (assoc 'gid result))
          (should (assoc 'home result))
          (should (= (alist-get 'max_read_chunk_bytes result)
                     (* 16 1024 1024)))
          (should (member (alist-get 'watcher result)
                          '("inotify" "fsevent" "kqueue" "poll"
                            "windows" "null" "unknown")))
          ;; shell field should be present and be a string
          (should (assoc 'shell result))
          (let ((shell (alist-get 'shell result)))
            (when shell
              (should (stringp shell))
              (should (string-prefix-p "/" shell))))))
    (tramp-rpc-mock-test--stop-server)))

(ert-deftest tramp-rpc-mock-test-server-file-operations ()
  "Test basic file operations via RPC."
  :tags '(:server)
  (skip-unless (tramp-rpc-mock-test--find-server))
  (unwind-protect
      (progn
        (tramp-rpc-mock-test--start-server)
        (let ((test-file (expand-file-name "test.txt" tramp-rpc-mock-test-temp-dir)))
          ;; File shouldn't exist yet (stat returns nil)
          (let ((result (tramp-rpc-mock-test--rpc-call
                         "file.stat" `((path . ,(encode-coding-string test-file 'utf-8))))))
            (should (not result)))

          ;; Write a file - content is now raw binary, not base64
          (tramp-rpc-mock-test--rpc-call
           "file.write" `((path . ,(encode-coding-string test-file 'utf-8))
                          (content . "hello world")
                          (append . :msgpack-false)))

          ;; File should exist now (stat returns attributes)
          (let ((result (tramp-rpc-mock-test--rpc-call
                         "file.stat" `((path . ,(encode-coding-string test-file 'utf-8))))))
            (should result))

          ;; Read the file - content comes back as raw binary
          (let ((result (tramp-rpc-mock-test--rpc-call
                         "file.read" `((path . ,(encode-coding-string test-file 'utf-8))))))
            (should result)
            (let ((content (alist-get 'content result)))
              (should (msgpack-bin-p content))
              (should (equal (msgpack-bin-string content) "hello world"))))

          ;; Get file stats
          (let ((result (tramp-rpc-mock-test--rpc-call
                         "file.stat" `((path . ,(encode-coding-string test-file 'utf-8))))))
            (should result)
            (should (equal (alist-get 'type result) "file"))
            (should (= (alist-get 'size result) 11)))  ; "hello world" = 11 bytes

          ;; Delete the file
          (tramp-rpc-mock-test--rpc-call "file.delete"
                                          `((path . ,(encode-coding-string test-file 'utf-8))))
          (let ((result (tramp-rpc-mock-test--rpc-call
                         "file.stat" `((path . ,(encode-coding-string test-file 'utf-8))))))
            (should (not result)))))
    (tramp-rpc-mock-test--stop-server)))

(ert-deftest tramp-rpc-mock-test-server-write-offset-preserves-suffix ()
  "The file.write offset field replaces bytes without truncating the suffix."
  :tags '(:server)
  (skip-unless (tramp-rpc-mock-test--find-server))
  (unwind-protect
      (progn
        (tramp-rpc-mock-test--start-server)
        (let ((path (expand-file-name "offset" tramp-rpc-mock-test-temp-dir)))
          (tramp-rpc-mock-test--rpc-call
           "file.write" `((path . ,(encode-coding-string path 'utf-8))
                          (content . "abcdef")))
          (tramp-rpc-mock-test--rpc-call
           "file.write" `((path . ,(encode-coding-string path 'utf-8))
                          (content . "XY")
                          (offset . 2)))
          (let* ((result (tramp-rpc-mock-test--rpc-call
                          "file.read" `((path . ,(encode-coding-string path 'utf-8)))))
                 (content (alist-get 'content result)))
            (should (equal (msgpack-bin-string content) "abXYef")))))
    (tramp-rpc-mock-test--stop-server)))

(ert-deftest tramp-rpc-mock-test-server-write-offset-creates-zero-filled-file ()
  "An offset write creates a missing file with its leading hole zero-filled."
  :tags '(:server)
  (skip-unless (tramp-rpc-mock-test--find-server))
  (unwind-protect
      (progn
        (tramp-rpc-mock-test--start-server)
        (let ((path (expand-file-name "offset-missing" tramp-rpc-mock-test-temp-dir)))
          (tramp-rpc-mock-test--rpc-call
           "file.write" `((path . ,(encode-coding-string path 'utf-8))
                          (content . "XY")
                          (offset . 4)))
          (let* ((result (tramp-rpc-mock-test--rpc-call
                          "file.read" `((path . ,(encode-coding-string path 'utf-8)))))
                 (content (alist-get 'content result)))
            (should (equal (msgpack-bin-string content) "\0\0\0\0XY")))))
    (tramp-rpc-mock-test--stop-server)))

(ert-deftest tramp-rpc-mock-test-file-read-chunks-past-rpc-limit ()
  "File reads pipeline chunks using the first response's size snapshot."
  (let* ((source "abcdefghij")
         (tramp-rpc--file-read-chunk-size 4)
         (tramp-rpc-compress-file-read nil)
         (reported-size (length source))
         calls batch-sizes)
    (cl-labels ((read-result
                 (params)
                 (let* ((offset (or (alist-get 'offset params) 0))
                        (requested (alist-get 'length params))
                        (end (min (length source) (+ offset requested))))
                   (push (cons offset requested) calls)
                   `((content . ,(substring source offset end))
                     (file_size . ,reported-size)))))
      (cl-letf (((symbol-function 'tramp-rpc--cached-system-info)
                 (lambda (_vec) '((max_read_chunk_bytes . 16))))
                ((symbol-function 'tramp-rpc--call-file-stat)
                 (lambda (&rest _)
                   (ert-fail "File reads must use their own size snapshot")))
                ((symbol-function 'tramp-rpc--call)
                 (lambda (_vec method params &rest _)
                   (should (equal method "file.read"))
                   (read-result params)))
                ((symbol-function 'tramp-rpc--call-batch)
                 (lambda (_vec requests)
                   (push (length requests) batch-sizes)
                   (mapcar (lambda (request) (read-result (cdr request))) requests))))
        (should (equal (tramp-rpc--read-file-bytes 'vec "/tmp/file") source))
        (should (equal (nreverse calls) '((0 . 4) (4 . 4) (8 . 2))))
        (should (equal (nreverse batch-sizes) '(2)))
        (setq calls nil batch-sizes nil)
        (should (equal (tramp-rpc--read-file-bytes 'vec "/tmp/file" 2 9)
                       "cdefghi"))
        (should (equal (nreverse calls) '((2 . 4) (6 . 3))))
        (should (equal (nreverse batch-sizes) '(1)))
        (dolist (invalid-size '(nil -1 "10"))
          (setq calls nil batch-sizes nil reported-size invalid-size)
          (should-error (tramp-rpc--read-file-bytes 'vec "/tmp/file")
                        :type 'remote-file-error)
          (should (= (length calls) 1))
          (should-not batch-sizes))))))

(ert-deftest tramp-rpc-mock-test-server-rename-dangling-symlink-no-overwrite ()
  "No-overwrite rename treats a dangling symlink as an existing destination."
  :tags '(:server)
  (skip-unless (tramp-rpc-mock-test--find-server))
  (unwind-protect
      (progn
        (tramp-rpc-mock-test--start-server)
        (let ((src (expand-file-name "rename-src" tramp-rpc-mock-test-temp-dir))
              (dest (expand-file-name "rename-dest" tramp-rpc-mock-test-temp-dir)))
          (with-temp-file src (insert "source"))
          (make-symbolic-link "missing-target" dest)
          (let ((result (tramp-rpc-mock-test--rpc-call
                         "file.rename"
                         `((src . ,(encode-coding-string src 'utf-8))
                           (dest . ,(encode-coding-string dest 'utf-8))))))
            (should (= (plist-get result :code) -32003))
            (should (= (alist-get 'os_errno (plist-get result :data)) 17))
            (should (file-symlink-p dest))
            (should (file-exists-p src)))))
    (tramp-rpc-mock-test--stop-server)))

;; `tramp-rpc--call' is the transport boundary: route it to the local server
;; and count, so the handlers and the server's `dir.list' run for real.
(defmacro tramp-rpc-mock-test--with-counted-server (calls &rest body)
  "Run BODY with RPCs sent to a local server, pushing methods onto CALLS."
  (declare (indent 1) (debug (symbolp body)))
  `(let ((tramp-cache-data (make-hash-table :test 'equal))
         ,calls)
     (tramp-rpc--clear-file-metadata-caches)
     (unwind-protect
         (progn
           (tramp-rpc-mock-test--start-server)
           (cl-letf (((symbol-function 'tramp-rpc--ensure-connection) #'ignore)
                     ((symbol-function 'tramp-rpc--call)
                      (lambda (_vec method params &optional _connection)
                        (push method ,calls)
                        (tramp-rpc-mock-test--rpc-call method params))))
             ,@body))
       (tramp-rpc-mock-test--stop-server)
       (tramp-rpc--clear-file-metadata-caches))))

(ert-deftest tramp-rpc-mock-test-server-directory-files-answers-type-predicates ()
  "Type predicates on the entries of a plain listing need no further RPC.
Treemacs expands a directory this way (issue #405)."
  :tags '(:server)
  (skip-unless (tramp-rpc-mock-test--find-server))
  (tramp-rpc-mock-test--with-counted-server calls
    (let* ((local (file-name-as-directory tramp-rpc-mock-test-temp-dir))
           (remote (concat "/rpc:mockhost:" local))
           (default-directory temporary-file-directory)
           (probe (lambda (directory)
                    (mapcar (lambda (file)
                              (list (file-name-nondirectory file)
                                    (file-directory-p file)
                                    (file-symlink-p file)))
                            (cl-remove-if
                             (lambda (file)
                               (member (file-name-nondirectory file) '("." "..")))
                             (directory-files directory t nil 'nosort))))))
      (make-directory (concat local "dir"))
      (write-region "" nil (concat local ".hidden") nil 'silent)
      (write-region "" nil (concat local "~root") nil 'silent)
      (dolist (link '(("dir" . "to-dir") (".hidden" . "to-file")
                      ("to-dir" . "to-link") ("missing" . "dangling")
                      ("loop" . "loop")))
        (make-symbolic-link (car link) (concat local (cdr link))))
      (cl-flet ((sorted (entries) (sort entries :key #'car)))
        (should (equal (sorted (funcall probe remote))
                       (sorted (funcall probe local)))))
      (should (equal calls '("dir.list")))
      ;; Other spellings of the arguments share the listing.
      (should (equal (directory-files (directory-file-name remote) nil "dir")
                     (directory-files local nil "dir")))
      ;; Native COUNT depends on the order on disk; this one is sorted first.
      (should (equal (directory-files remote nil "dir" nil 1) '("dir")))
      (should (equal calls '("dir.list"))))))

(ert-deftest tramp-rpc-mock-test-server-directory-files-types-stay-fresh ()
  "Listed entry types follow changes made or reported after the listing."
  :tags '(:server)
  (skip-unless (tramp-rpc-mock-test--find-server))
  (tramp-rpc-mock-test--with-counted-server calls
    (let* ((local (file-name-as-directory tramp-rpc-mock-test-temp-dir))
           (remote (concat "/rpc:mockhost:" local "list/"))
           (elsewhere (concat "/rpc:mockhost:" local "elsewhere"))
           (default-directory temporary-file-directory))
      (make-directory (concat local "list"))
      (make-symbolic-link "../elsewhere" (concat local "list/link"))
      (write-region "" nil (concat local "list/entry") nil 'silent)
      (directory-files remote)
      ;; Creating the link's target, outside the listed directory.
      (make-directory elsewhere)
      (should (file-directory-p (concat remote "link")))
      (should (equal (file-symlink-p (concat remote "link")) "../elsewhere"))
      ;; A change to an entry, as a watch reports it.
      (directory-files remote)
      (delete-file (concat local "list/entry"))
      (make-symbolic-link "link" (concat local "list/entry"))
      (tramp-rpc--invalidate-event-path (concat remote "entry"))
      (should (file-directory-p (concat remote "entry")))
      (should (equal (file-symlink-p (concat remote "entry")) "link"))
      ;; A change nothing reported, with caching inhibited.
      (directory-files remote)
      (delete-file (concat local "list/entry"))
      (make-directory (concat local "list/entry"))
      (let ((remote-file-name-inhibit-cache t))
        (should-not (file-symlink-p (concat remote "entry"))))
      ;; A change reported while the listing is on its way.
      (tramp-rpc-clear-all-caches)
      (let ((call (symbol-function 'tramp-rpc--call)))
        (cl-letf (((symbol-function 'tramp-rpc--call)
                   (lambda (vec method &rest args)
                     (prog1 (apply call vec method args)
                       (when (equal method "dir.list")
                         (delete-directory (concat local "list/entry"))
                         (make-symbolic-link "gone" (concat local "list/entry"))
                         (tramp-rpc--invalidate-event-path
                          (concat remote "entry")))))))
          (directory-files remote)))
      (should-not (file-directory-p (concat remote "entry")))
      (should (equal (file-symlink-p (concat remote "entry")) "gone"))
      ;; The no-dot-files match always lists afresh; later calls see that.
      (write-region "" nil (concat local "list/new") nil 'silent)
      (should (member "new" (directory-files
                             remote nil directory-files-no-dot-files-regexp)))
      (should (member "new" (directory-files remote))))))

(ert-deftest tramp-rpc-mock-test-server-directory-operations ()
  "Test directory operations via RPC."
  :tags '(:server)
  (skip-unless (tramp-rpc-mock-test--find-server))
  (unwind-protect
      (progn
        (tramp-rpc-mock-test--start-server)
        (let ((test-dir (expand-file-name "subdir" tramp-rpc-mock-test-temp-dir)))
          ;; Create directory
          (tramp-rpc-mock-test--rpc-call
           "dir.create" `((path . ,(encode-coding-string test-dir 'utf-8))
                          (parents . :msgpack-false)))

          ;; Check it exists
          (let ((result (tramp-rpc-mock-test--rpc-call
                         "file.stat" `((path . ,(encode-coding-string test-dir 'utf-8))))))
            (should result)
            (should (equal (alist-get 'type result) "directory")))

          ;; Create files in directory - content is raw binary
          (tramp-rpc-mock-test--rpc-call
           "file.write" `((path . ,(encode-coding-string (expand-file-name "file1.txt" test-dir) 'utf-8))
                          (content . "a")
                          (append . :msgpack-false)))
          (tramp-rpc-mock-test--rpc-call
           "file.write" `((path . ,(encode-coding-string (expand-file-name "file2.txt" test-dir) 'utf-8))
                          (content . "b")
                          (append . :msgpack-false)))

          ;; List directory
          (let ((result (tramp-rpc-mock-test--rpc-call
                         "dir.list" `((path . ,(encode-coding-string test-dir 'utf-8))
                                      (include_attrs . :msgpack-false)
                                      (include_hidden . t)))))
            (should result)
            (let ((names (mapcar (lambda (e)
                                    (tramp-rpc-mock-test--bytes-string
                                     (alist-get 'name e)))
                                  result)))
              (should (member "file1.txt" names))
              (should (member "file2.txt" names))))

          ;; Remove directory recursively
          (tramp-rpc-mock-test--rpc-call
           "dir.remove" `((path . ,(encode-coding-string test-dir 'utf-8))
                          (recursive . t)))

          ;; Should be gone (stat returns nil)
          (let ((result (tramp-rpc-mock-test--rpc-call
                         "file.stat" `((path . ,(encode-coding-string test-dir 'utf-8))))))
            (should (not result)))))
    (tramp-rpc-mock-test--stop-server)))

(ert-deftest tramp-rpc-mock-test-server-highlevel-locate-dominating-file ()
  "Test high-level locate-dominating-file RPC helper."
  :tags '(:server)
  (skip-unless (tramp-rpc-mock-test--find-server))
  (unwind-protect
      (progn
        (tramp-rpc-mock-test--start-server)
        (let* ((root (expand-file-name "highlevel-root" tramp-rpc-mock-test-temp-dir))
               (deep (expand-file-name "a/b/c/d" root))
               (file (expand-file-name "file.txt" deep)))
          (make-directory deep t)
          (make-directory (expand-file-name ".git" root) t)
          (with-temp-file file (insert "x"))
          (let* ((result (tramp-rpc-mock-test--rpc-call
                          "highlevel.locate_dominating_file_multi"
                          `((file . ,(encode-coding-string file 'utf-8))
                            (names . [".git" ".dir-locals.el"]))))
                 (first (car result)))
            (should (stringp first))
            (should (string-match-p "/highlevel-root/\\.git\\'" first)))))
    (tramp-rpc-mock-test--stop-server)))

(ert-deftest tramp-rpc-mock-test-server-highlevel-locate-dominating-file-expands-tilde ()
  "Test high-level locate-dominating-file RPC expands a leading tilde.
A tilde is a shell convention rather than a directory, so walking it
literally finds nothing."
  :tags '(:server)
  (skip-unless (tramp-rpc-mock-test--find-server))
  (let ((home (make-temp-file "tramp-rpc-home" t))
        ;; Overriding HOME below also changes how Emacs expands a tilde, so
        ;; resolve `default-directory' while the real one is still in effect;
        ;; the server is started with it as its working directory.
        (default-directory (expand-file-name default-directory)))
    (unwind-protect
        (let ((process-environment (cons (concat "HOME=" home) process-environment)))
          (tramp-rpc-mock-test--start-server)
          (let ((deep (expand-file-name "project/a/b" home)))
            (make-directory deep t)
            (make-directory (expand-file-name "project/.git" home) t)
            (with-temp-file (expand-file-name "file.txt" deep) (insert "x"))
            (let* ((result (tramp-rpc-mock-test--rpc-call
                            "highlevel.locate_dominating_file_multi"
                            `((file . ,(encode-coding-string
                                        "~/project/a/b/file.txt" 'utf-8))
                              (names . [".git"]))))
                   (first (car result)))
              (should (stringp first))
              (should (string= first (expand-file-name "project/.git" home))))))
      (tramp-rpc-mock-test--stop-server)
      (delete-directory home t))))

(ert-deftest tramp-rpc-mock-test-server-highlevel-locate-dominating-file-preserves-symlink-path ()
  "Test locate-dominating-file keeps lexical symlink path."
  :tags '(:server)
  (skip-unless (tramp-rpc-mock-test--find-server))
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (unwind-protect
      (progn
        (tramp-rpc-mock-test--start-server)
        (let* ((real-root (expand-file-name "highlevel-real-root" tramp-rpc-mock-test-temp-dir))
               (link-root (expand-file-name "highlevel-link-root" tramp-rpc-mock-test-temp-dir))
               (deep (expand-file-name "a/b/c/d" link-root))
               (file (expand-file-name "file.txt" deep)))
          (make-directory (expand-file-name "a/b/c/d" real-root) t)
          (make-directory (expand-file-name ".git" real-root) t)
          (ignore-errors (delete-file link-root))
          (make-symbolic-link real-root link-root)
          (with-temp-file file (insert "x"))
          (let* ((result (tramp-rpc-mock-test--rpc-call
                          "highlevel.locate_dominating_file_multi"
                          `((file . ,(encode-coding-string file 'utf-8))
                            (names . [".git"]))))
                 (first (car result)))
            (should (stringp first))
            (should (string-prefix-p link-root first))
            (should (string-match-p "/\\.git\\'" first)))))
    (tramp-rpc-mock-test--stop-server)))

(ert-deftest tramp-rpc-mock-test-server-highlevel-locate-dominating-file-depth-limit ()
  "Ensure dominating-file helper reports not-found after 100 ancestor levels."
  :tags '(:server)
  (skip-unless (tramp-rpc-mock-test--find-server))
  (unwind-protect
      (progn
        (tramp-rpc-mock-test--start-server)
        (let* ((root (expand-file-name "highlevel-depth-limit" tramp-rpc-mock-test-temp-dir))
               (deep-rel (mapconcat (lambda (n) (format "d%03d" n))
                                    (number-sequence 1 110) "/"))
               (deep (expand-file-name deep-rel root))
               (file (expand-file-name "file.txt" deep)))
          (make-directory deep t)
          (make-directory (expand-file-name ".git" root) t)
          (with-temp-file file (insert "x"))
          (let ((result (tramp-rpc-mock-test--rpc-call
                         "highlevel.locate_dominating_file_multi"
                         `((file . ,(encode-coding-string file 'utf-8))
                           (names . [".git"])))))
            ;; Hitting the bound is "not found", not a remote error.
            (should (zerop (length result))))))
    (tramp-rpc-mock-test--stop-server)))

(ert-deftest tramp-rpc-mock-test-server-highlevel-test-files-in-dir ()
  "Test high-level dir-locals file listing RPC helper."
  :tags '(:server)
  (skip-unless (tramp-rpc-mock-test--find-server))
  (unwind-protect
      (progn
        (tramp-rpc-mock-test--start-server)
        (let ((dir (expand-file-name "highlevel-locals" tramp-rpc-mock-test-temp-dir)))
          (make-directory dir t)
          (with-temp-file (expand-file-name ".dir-locals.el" dir) (insert "x"))
          (with-temp-file (expand-file-name ".dir-locals-2.el" dir) (insert "y"))
          (let ((result (tramp-rpc-mock-test--rpc-call
                         "highlevel.test_files_in_dir"
                         `((directory . ,(encode-coding-string dir 'utf-8))
                           (names . [".dir-locals.el" ".dir-locals-2.el" "missing.el"])))))
            (should (= 2 (length result)))
            (should (seq-some (lambda (p) (string-match-p "\\.dir-locals\\.el\\'" p)) result))
            (should (seq-some (lambda (p) (string-match-p "\\.dir-locals-2\\.el\\'" p)) result)))))
    (tramp-rpc-mock-test--stop-server)))

(ert-deftest tramp-rpc-mock-test-server-highlevel-dir-locals-cache-update ()
  "Test high-level dir-locals cache update RPC helper."
  :tags '(:server)
  (skip-unless (tramp-rpc-mock-test--find-server))
  (unwind-protect
      (progn
        (tramp-rpc-mock-test--start-server)
        (let* ((root (expand-file-name "highlevel-cache" tramp-rpc-mock-test-temp-dir))
               (deep (expand-file-name "x/y/z" root))
               (file (expand-file-name "new-file.txt" deep)))
          (make-directory deep t)
          (with-temp-file (expand-file-name ".dir-locals.el" root) (insert "((nil . nil))"))
          (let* ((result (tramp-rpc-mock-test--rpc-call
                          "highlevel.dir_locals_find_file_cache_update"
                          `((file . ,(encode-coding-string file 'utf-8))
                            (names . [".dir-locals.el" ".dir-locals-2.el"])
                            (cache_dirs . [,(encode-coding-string root 'utf-8)]))))
                 (locals (alist-get 'locals result)))
            (should (alist-get 'file result))
            (should locals)
            (should (string-match-p "/highlevel-cache\\'" (alist-get 'dir locals)))
            (should (alist-get 'files locals)))))
    (tramp-rpc-mock-test--stop-server)))

(ert-deftest tramp-rpc-mock-test-server-highlevel-dir-locals-cache-update-preserves-symlink-path ()
  "Ensure dir-locals cache update keeps lexical symlink paths."
  :tags '(:server)
  (skip-unless (tramp-rpc-mock-test--find-server))
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (unwind-protect
      (progn
        (tramp-rpc-mock-test--start-server)
        (let* ((real-root (expand-file-name "highlevel-cache-real" tramp-rpc-mock-test-temp-dir))
               (link-root (expand-file-name "highlevel-cache-link" tramp-rpc-mock-test-temp-dir))
               (deep (expand-file-name "a/b/c" link-root))
               (file (expand-file-name "new-file.txt" deep)))
          (make-directory (expand-file-name "a/b/c" real-root) t)
          (with-temp-file (expand-file-name ".dir-locals.el" real-root) (insert "((nil . nil))"))
          (ignore-errors (delete-file link-root))
          (make-symbolic-link real-root link-root)
          (let* ((result (tramp-rpc-mock-test--rpc-call
                          "highlevel.dir_locals_find_file_cache_update"
                          `((file . ,(encode-coding-string file 'utf-8))
                            (names . [".dir-locals.el"])
                            (cache_dirs . [,(encode-coding-string link-root 'utf-8)]))))
                 (locals (alist-get 'locals result))
                 (cache (alist-get 'cache result)))
            (should (alist-get 'file result))
            (should (string-match-p "/highlevel-cache-link/" (alist-get 'file result)))
            (should locals)
            (should (string-match-p "/highlevel-cache-link\\'" (alist-get 'dir locals)))
            (should cache)
            (should (string-match-p "/highlevel-cache-link\\'" (alist-get 'dir cache))))))
    (tramp-rpc-mock-test--stop-server)))

(ert-deftest tramp-rpc-mock-test-server-highlevel-dir-locals-cache-update-depth-limit ()
  "Ensure dir-locals cache helper reports not-found after 100 ancestor levels."
  :tags '(:server)
  (skip-unless (tramp-rpc-mock-test--find-server))
  (unwind-protect
      (progn
        (tramp-rpc-mock-test--start-server)
        (let* ((root (expand-file-name "highlevel-cache-depth-limit" tramp-rpc-mock-test-temp-dir))
               (deep-rel (mapconcat (lambda (n) (format "d%03d" n))
                                    (number-sequence 1 110) "/"))
               (deep (expand-file-name deep-rel root))
               (file (expand-file-name "new-file.txt" deep)))
          (make-directory deep t)
          (with-temp-file (expand-file-name ".dir-locals.el" root) (insert "((nil . nil))"))
          (let ((result (tramp-rpc-mock-test--rpc-call
                         "highlevel.dir_locals_find_file_cache_update"
                         `((file . ,(encode-coding-string file 'utf-8))
                           (names . [".dir-locals.el"])
                           (cache_dirs . [])))))
            ;; Hitting the bound is "not found", not a remote error.
            (should-not (plist-get result :error))
            (should (alist-get 'file result))
            (should-not (alist-get 'locals result))
            (should-not (alist-get 'cache result)))))
    (tramp-rpc-mock-test--stop-server)))

(ert-deftest tramp-rpc-mock-test-server-process-run ()
  "Test process.run RPC call."
  :tags '(:server :process)
  (skip-unless (tramp-rpc-mock-test--find-server))
  (unwind-protect
      (progn
        (tramp-rpc-mock-test--start-server)
        ;; Run a simple command
        (let ((result (tramp-rpc-mock-test--rpc-call
                       "process.run" `((cmd . "echo")
                                       (args . ["hello" "world"])
                                       (cwd . "/tmp")))))
          (should result)
          (should (= (alist-get 'exit_code result) 0))
          ;; stdout is now raw binary
          (let ((stdout (alist-get 'stdout result)))
            (should (msgpack-bin-p stdout))
            (should (string-match-p "hello world" (msgpack-bin-string stdout)))))
        ;; Combined destinations require the server to preserve cross-stream
        ;; emission order rather than concatenating independently captured data.
        (let* ((result (tramp-rpc-mock-test--rpc-call
                        "process.run"
                        '((cmd . "/bin/sh")
                          (args . ["-c" "printf stderr >&2; printf stdout"])
                          (merge_stderr . t))))
               (stdout (alist-get 'stdout result))
               (stderr (alist-get 'stderr result)))
          (should (equal (msgpack-bin-string stdout) "stderrstdout"))
          (should (equal (msgpack-bin-string stderr) ""))))
    (tramp-rpc-mock-test--stop-server)))

(ert-deftest tramp-rpc-mock-test-server-process-spawn-enoent-is-classified ()
  "Local process.run distinguishes a missing executable from a missing cwd."
  :tags '(:server :process)
  (skip-unless (tramp-rpc-mock-test--find-server))
  (unwind-protect
      (progn
        (tramp-rpc-mock-test--start-server)
        (let ((missing-command
               (tramp-rpc-mock-test--rpc-call
                "process.run" `((cmd . "/definitely/not/tramp-rpc-command"))))
              (missing-cwd
               (tramp-rpc-mock-test--rpc-call
                "process.run" `((cmd . "/bin/true")
                                 (cwd . ,(expand-file-name "missing-cwd"
                                                            tramp-rpc-mock-test-temp-dir))))))
          (should (= (plist-get missing-command :code) -32004))
          (should (= (alist-get 'os_errno (plist-get missing-command :data)) 2))
          (should (alist-get 'spawn_not_found (plist-get missing-command :data)))
          (should (= (plist-get missing-cwd :code) -32004))
          (should (= (alist-get 'os_errno (plist-get missing-cwd :data)) 2))
          (should-not (alist-get 'spawn_not_found (plist-get missing-cwd :data)))))
    (tramp-rpc-mock-test--stop-server)))

(ert-deftest tramp-rpc-mock-test-server-process-signal-exit ()
  "Test process.run returns 128+signal for signal-killed processes.
This matches the behavior expected by `tramp-test28-process-file'."
  :tags '(:server :process)
  (skip-unless (tramp-rpc-mock-test--find-server))
  (unwind-protect
      (progn
        (tramp-rpc-mock-test--start-server)
        ;; Normal exit code
        (let ((result (tramp-rpc-mock-test--rpc-call
                       "process.run" `((cmd . "/bin/sh")
                                       (args . ["-c" "exit 42"])
                                       (cwd . "/tmp")))))
          (should result)
          (should (= (alist-get 'exit_code result) 42)))

        ;; SIGINT (signal 2) -> exit code 130
        (let ((result (tramp-rpc-mock-test--rpc-call
                       "process.run" `((cmd . "/bin/sh")
                                       (args . ["-c" "kill -2 $$"])
                                       (cwd . "/tmp")))))
          (should result)
          (should (= (alist-get 'exit_code result) (+ 128 2))))

        ;; SIGKILL (signal 9) -> exit code 137
        (let ((result (tramp-rpc-mock-test--rpc-call
                       "process.run" `((cmd . "/bin/sh")
                                       (args . ["-c" "kill -9 $$"])
                                       (cwd . "/tmp")))))
          (should result)
          (should (= (alist-get 'exit_code result) (+ 128 9))))

        ;; SIGTERM (signal 15) -> exit code 143
        (let ((result (tramp-rpc-mock-test--rpc-call
                       "process.run" `((cmd . "/bin/sh")
                                       (args . ["-c" "kill -15 $$"])
                                       (cwd . "/tmp")))))
          (should result)
          (should (= (alist-get 'exit_code result) (+ 128 15)))))
    (tramp-rpc-mock-test--stop-server)))

;;; ============================================================================
;;; Multi-Hop Tests (No server or SSH required)
;;; ============================================================================

;; Load the full backend.  Do not turn an unsupported TRAMP into skipped
;; tests: the runner must fail before it can claim a mock-test success.
(require 'tramp)
(unless (version<= tramp-rpc-mock-test--minimum-tramp-version tramp-version)
  (error "tramp-rpc mock tests require Tramp >= %s, but %s is loaded; set TRAMP_SOURCE to a supported checkout"
         tramp-rpc-mock-test--minimum-tramp-version tramp-version))
(require 'tramp-rpc)
;; Never claim daemon session IDs in the user's Emacs directory.
(setq tramp-rpc-persist-session-directory
      (make-temp-file "tramp-rpc-mock-sessions-" t))
(declare-function tramp-rpc--handle-pty-exit "tramp-rpc-process" (local-process exit-code))
(declare-function tramp-rpc--process-directory "tramp-rpc-transport" (localname))
(declare-function tramp-rpc--ssh-config-user "tramp-rpc-transport" (vec))
(declare-function tramp-rpc--sudo-ssh-user "tramp-rpc-transport" (vec))
(declare-function tramp-rpc--queue-pty-delivery
                  "tramp-rpc-process"
                  (local-process &optional output exit-code exit-p))
(declare-function tramp-rpc--queue-process-output
                  "tramp-rpc-process"
                  (local-process stdout stderr stderr-buffer))
(declare-function tramp-rpc-handle-signal-process
                  "tramp-rpc-advice" (process sigcode &optional remote))
(declare-function tramp-rpc-deploy--download-file
                  "tramp-rpc-deploy" (url dest))
(declare-function tramp-rpc-deploy--default-source-directory
                  "tramp-rpc-deploy" ())
(ert-deftest tramp-rpc-mock-test-expand-file-name-relative-remote-directory ()
  "Relative remote directories resolve under home, like explicit names."
  (cl-letf (((symbol-function 'tramp-connectable-p) #'always)
            ((symbol-function 'tramp-get-home-directory)
             (lambda (&rest _) "/home/user")))
    (dolist (directory '("/rpc:host:tmp" "/rpc:host:tmp/"))
      (let ((default-directory directory))
        (dolist (name '("file" "./file" "a/../file"))
          (should (equal (expand-file-name name directory)
                         "/rpc:host:/home/user/tmp/file"))
          (should (equal (expand-file-name name)
                         "/rpc:host:/home/user/tmp/file")))
        (should (equal (expand-file-name "" directory)
                       (expand-file-name "" (expand-file-name directory))))))))

(defun tramp-rpc-mock-test--remote-state (process &rest fields)
  "Attach remote-process state with FIELDS to PROCESS and return it.
FIELDS is a plist keyed by slot name, plus :connection-process, whose
value (a transport process) is wrapped in a connection generation.
Slots are set through
`cl-struct-slot-value' so callers can pass slot names as data.  This
helper must stay below the `require' of tramp-rpc: on Emacs 30,
expanding its slot accesses before the struct type is defined signals
Unknown type at load time."
  (let ((remote (tramp-rpc--ensure-remote-process process)))
    (while fields
      (let ((key (pop fields))
            (value (pop fields)))
        (pcase key
          (:connection-process
           (let ((existing (cl-struct-slot-value
                            'tramp-rpc-remote-process 'connection remote)))
             (unless (and existing
                          (tramp-rpc-connection-p existing)
                          (eq (tramp-rpc-connection-process existing) value))
               (setf (cl-struct-slot-value 'tramp-rpc-remote-process
                                           'connection remote)
                     (tramp-rpc--make-connection
                      :process value
                      :vec (cl-struct-slot-value
                            'tramp-rpc-remote-process 'vec remote))))))
          ((or :poll-timer :timer)
           (setf (cl-struct-slot-value 'tramp-rpc-remote-process
                                       'delivery-timer remote)
                 value))
          (:pending-output
           (let (fifo)
             (dolist (item value)
               (setq fifo (tramp-rpc--fifo-push fifo item)))
             (setf (cl-struct-slot-value 'tramp-rpc-remote-process
                                         'pending-output remote)
                   fifo)))
          (_
           (setf (cl-struct-slot-value 'tramp-rpc-remote-process
                                       (intern (substring (symbol-name key) 1))
                                       remote)
                 value)))))
    (when-let* ((connection (cl-struct-slot-value
                             'tramp-rpc-remote-process 'connection remote))
                ((tramp-rpc-connection-p connection)))
      (unless (cl-struct-slot-value 'tramp-rpc-connection 'vec connection)
        (setf (cl-struct-slot-value 'tramp-rpc-connection 'vec connection)
              (cl-struct-slot-value 'tramp-rpc-remote-process 'vec remote))))
    remote))

(defun tramp-rpc-mock-test--track-process (process &rest fields)
  "Attach remote-process state with FIELDS to PROCESS and index it as live."
  (let ((remote (apply #'tramp-rpc-mock-test--remote-state process fields)))
    (puthash process remote tramp-rpc--managed-processes)
    (when-let* ((key (tramp-rpc--pid-index-key remote)))
      (puthash key process tramp-rpc--pid-index))
    remote))

(ert-deftest tramp-rpc-mock-test-sanitize-native-comp-load-history ()
  "Malformed native-comp entries are removed only from TRAMP-RPC modules."
  (let* ((anonymous '(defun . --anonymous-lambda))
         (rpc-entries
          (mapcar (lambda (extension)
                    (list (concat "/tmp/tramp-rpc-test" extension)
                          '(defun . retained-function)
                          anonymous anonymous))
                  '(".el" ".elc" ".eln")))
         (other-entry (list "/tmp/tramp-rpc/other-package.eln" anonymous))
         (similar-entry (list "/tmp/tramp-rpcx.el" anonymous))
         (load-history (append (list other-entry similar-entry) rpc-entries)))
    (tramp-rpc--sanitize-native-comp-load-history)
    (dolist (entry rpc-entries)
      (should (equal (cdr entry) '((defun . retained-function)))))
    (should (equal other-entry
                   '("/tmp/tramp-rpc/other-package.eln"
                     (defun . --anonymous-lambda))))
    (should (equal similar-entry
                   '("/tmp/tramp-rpcx.el"
                     (defun . --anonymous-lambda))))))

(ert-deftest tramp-rpc-mock-test-unload-sanitizes-before-cleanup ()
  "Unload sanitizes native-comp history before using helper modules."
  (let (sanitized cleanup-started helper-unloaded)
    (cl-letf (((symbol-function 'tramp-rpc--sanitize-native-comp-load-history)
               (lambda () (setq sanitized t)))
              ((symbol-function 'tramp-rpc--remove-external-operation)
               (lambda (&rest _args)
                 (should sanitized)
                 (setq cleanup-started t)))
              ((symbol-function 'featurep)
               (lambda (feature)
                 (eq feature 'tramp-rpc-advice)))
              ((symbol-function 'unload-feature)
               (lambda (feature &optional _force)
                 (should sanitized)
                 (should cleanup-started)
                 (setq helper-unloaded feature)
                 (throw 'helper-unloaded nil))))
      (catch 'helper-unloaded (tramp-rpc-unload-function)))
    (should sanitized)
    (should cleanup-started)
    (should (eq helper-unloaded 'tramp-rpc-advice))))

(load (expand-file-name "tramp-rpc-request-tests.el"
                        (file-name-directory (or load-file-name buffer-file-name))))

(ert-deftest tramp-rpc-mock-test-directory-count-semantics ()
  "Both directory handlers share Emacs COUNT semantics."
  (let ((entries '("a" "b" "c")))
    (should (equal (tramp-rpc--apply-directory-count entries nil) entries))
    (should (equal (tramp-rpc--apply-directory-count entries 2) '("a" "b")))
    (should-not (tramp-rpc--apply-directory-count entries 0))
    (dolist (count '(-1 "invalid"))
      (should-error (tramp-rpc--apply-directory-count entries count)
                    :type 'wrong-type-argument))))

(ert-deftest tramp-rpc-mock-test-call-uses-configured-timeout ()
  "Synchronous RPC calls honor `tramp-rpc-call-timeout'."
  (let ((tramp-rpc-call-timeout 75))
    (cl-letf (((symbol-function 'tramp-rpc--call-with-timeout)
               (lambda (_vec _method _params timeout poll-interval
                             &optional _connection)
                 (should (= timeout 75))
                 (should (= poll-interval 0.1))
                 'result)))
      (should (eq (tramp-rpc--call 'vec "test" nil) 'result)))))

(ert-deftest tramp-rpc-mock-test-call-rejects-invalid-configured-timeout ()
  "Synchronous RPC calls reject invalid configured timeouts before sending."
  (dolist (timeout '(0 -1 invalid))
    (let ((tramp-rpc-call-timeout timeout))
      (cl-letf (((symbol-function 'tramp-rpc--call-with-timeout)
                 (lambda (&rest _)
                   (ert-fail "RPC call started with an invalid timeout"))))
        (should-error (tramp-rpc--call 'vec "test" nil)
                      :type 'user-error)))))

(ert-deftest tramp-rpc-mock-test-pipelined-call-uses-configured-timeout ()
  "Pipelined RPC calls pass `tramp-rpc-call-timeout' to their receiver."
  (let ((tramp-rpc-call-timeout 75)
        (connection '(:process test-process :buffer test-buffer)))
    (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
               (lambda (_vec) connection))
              ((symbol-function 'tramp-rpc--send-requests)
               (lambda (_vec _requests passed-connection)
                 (should (eq passed-connection connection))
                 '(1)))
              ((symbol-function 'tramp-rpc--receive-responses)
               (lambda (_vec ids timeout passed-connection)
                 (should (equal ids '(1)))
                 (should (= timeout 75))
                 (should (eq passed-connection connection))
                 (list (cons 1 '(:id 1 :result result))))))
      (should (equal '(result)
                     (tramp-rpc--call-pipelined
                      'vec '(("test" . nil))))))))

(ert-deftest tramp-rpc-mock-test-pipelined-timeout-preserves-connection ()
  "A live connection remains reusable after a pipeline response timeout."
  (let* ((buffer (generate-new-buffer " *tramp-rpc-pipeline-test*"))
         (process (make-pipe-process :name "tramp-rpc-pipeline-test"
                                     :buffer buffer :noquery t))
         (vec (tramp-dissect-file-name "/rpc:mock:/tmp/"))
         (conn (tramp-rpc--attach-connection
                (tramp-rpc--make-connection :process process :buffer buffer
                                            :vec vec)))
         (calls 0))
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                   (lambda (_vec) conn))
                  ;; The frozen timeout clock cannot drive a real probe.  A
                  ;; successful probe leaves this captured generation alive.
                  ((symbol-function 'tramp-rpc--probe-live-connection)
                   (lambda (_vec passed-conn _process _method)
                     (should (eq passed-conn conn))))
                  ((symbol-function 'float-time)
                   (lambda (&rest _)
                     (setq calls (1+ calls))
                     (if (<= calls 2) 0 1))))
          (should (process-live-p process))
          (condition-case err
              (progn
                (tramp-rpc--receive-responses vec '(1) 0.15)
                (error "Expected pipelined response timeout"))
            (remote-file-error
             (should (string-match-p "Timeout" (error-message-string err)))))
          (should (process-live-p process))
          (should (zerop (hash-table-count
                          (tramp-rpc-connection-pending-responses conn)))))
      (when (process-live-p process) (delete-process process))
      (kill-buffer buffer))))

(declare-function tramp-rpc-magit--ancestor-scan-cache-key
                  "tramp-rpc-magit" (directory))
(declare-function tramp-rpc-magit--prune-prefetch-directories
                  "tramp-rpc-magit" ())
(declare-function tramp-rpc-magit--file-exists-in-ancestor-scan
                  "tramp-rpc-magit" (filename scan))
(declare-function tramp-rpc-magit--file-exists-p
                  "tramp-rpc-magit" (filename))
(declare-function tramp-rpc-magit--get-cache-key "tramp-rpc-magit" (vec directory))
(declare-function tramp-rpc-magit--prefetch-git-commands
                  "tramp-rpc-magit" (directory &optional vec))
(declare-function tramp-rpc-magit--git-command-entry
                  "tramp-rpc-magit" (directory args &optional vec))
(declare-function tramp-rpc-magit--run-parallel
                  "tramp-rpc-magit" (vec directory commands))
(declare-function tramp-rpc-magit--store-command-results
                  "tramp-rpc-magit" (vec directory results &optional replace))
(declare-function tramp-rpc-magit--process-cache-key "tramp-rpc-magit" (&rest args))
(declare-function tramp-rpc-magit--process-cache-lookup "tramp-rpc-magit" (program args))
(declare-function tramp-rpc-magit--process-cache-store "tramp-rpc-magit" (program args exit-code stdout))
(declare-function tramp-rpc-magit--cache-file-truename "tramp-rpc-magit" (vec localname result))
(declare-function tramp-rpc-magit--status-setup-buffer "tramp-rpc-magit" (orig-fun directory))
(declare-function tramp-rpc-magit--status-refresh-buffer "tramp-rpc-magit" (orig-fun args))
(declare-function tramp-rpc-magit--section-show-advice
                  "tramp-rpc-magit" (orig section))
(declare-function tramp-rpc--file-notify-dispatch-rescan
                  "tramp-rpc" (connection-process))
(declare-function tramp-rpc--acl-enabled-p "tramp-rpc" (vec))
(declare-function tramp-rpc--selinux-enabled-p "tramp-rpc" (vec))
(declare-function tramp-rpc-handle-file-regular-p "tramp-rpc" (filename))
(declare-function tramp-rpc--clear-file-caches-for-connection "tramp-rpc-cache" (vec))
(declare-function tramp-rpc--invalidate-cache-for-subtree "tramp-rpc-cache" (directory))
(declare-function tramp-rpc-magit--clear-status-cache-for-paths
                  "tramp-rpc-magit" (vec paths))
(declare-function tramp-rpc-magit--clear-status-cache-for-connection
                  "tramp-rpc-magit" (vec))
(defvar tramp-rpc-magit-disable-remote-diff-tab-width-detection)
(defvar tramp-rpc-magit--allow-process-cache)
(defvar tramp-rpc-magit--process-caches)
(defvar tramp-rpc-magit--git-index-event-regexp)
(defvar tramp-rpc--expected-fs-events)
(defvar tramp-rpc-magit--ancestor-scan-caches)
(defvar tramp-rpc-magit--prefetch-directories)

(require 'tramp-rpc-magit)

(defun tramp-rpc-mock-test--clear-hash-tables (&rest symbols)
  "Clear the hash tables stored in SYMBOLS."
  (dolist (symbol symbols)
    (when-let* ((value (and (boundp symbol) (symbol-value symbol))))
      (when (hash-table-p value)
        (clrhash value)))))

(defun tramp-rpc-mock-test--reset-state ()
  "Remove state left by an earlier mock test."
  (tramp-rpc-mock-test--stop-server)
  ;; Resource cleanup must run while its descriptor and watch tables still
  ;; identify those resources; clearing them first leaks synthetic watches.
  (tramp-rpc-cleanup-all-connections)
  (tramp-cleanup-all-connections)
  (tramp-rpc-mock-test--clear-hash-tables
   'tramp-rpc--process-write-queues
   'tramp-rpc-magit--process-caches
   'tramp-rpc-magit--ancestor-scan-caches
   'tramp-rpc-magit--prefetch-directories)
  (setq tramp-rpc-magit--allow-process-cache nil))

(ert-deftest tramp-rpc-mock-test-process-write-queues-isolate-connections ()
  "Queues with the same remote PID remain isolated by RPC connection."
  (let* ((vec-a (tramp-dissect-file-name "/rpc:queue-a:/tmp/"))
         (vec-b (tramp-dissect-file-name "/rpc:queue-b:/tmp/"))
         (buffer-a (generate-new-buffer " *tramp-rpc-queue-a*"))
         (buffer-b (generate-new-buffer " *tramp-rpc-queue-b*"))
         (connection-a (start-process "tramp-rpc-queue-a" buffer-a "sleep" "10"))
         (connection-b (start-process "tramp-rpc-queue-b" buffer-b "sleep" "10"))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (callbacks nil)
         (requests nil))
    (unwind-protect
        (progn
          (puthash (tramp-rpc--connection-key vec-a)
                   (tramp-rpc--make-connection :process connection-a) tramp-rpc--connections)
          (puthash (tramp-rpc--connection-key vec-b)
                   (tramp-rpc--make-connection :process connection-b) tramp-rpc--connections)
          (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                     (lambda (vec) (tramp-rpc--get-connection vec)))
                    ((symbol-function 'tramp-rpc--call-async)
                     (lambda (_vec _method params callback &optional _connection)
                       (push params requests)
                       (push callback callbacks))))
            (tramp-rpc--write-remote-process vec-a 1 "a1")
            (tramp-rpc--write-remote-process vec-b 1 "b1")
            (should (= (hash-table-count tramp-rpc--process-write-queues) 2))
            (should (= (length callbacks) 2))
            (should (equal (mapcar (lambda (params)
                                     (alist-get 'data params))
                                   (nreverse requests))
                           (list (msgpack-bin-make "a1")
                                 (msgpack-bin-make "b1"))))))
      (when (process-live-p connection-a) (delete-process connection-a))
      (when (process-live-p connection-b) (delete-process connection-b))
      (kill-buffer buffer-a)
      (kill-buffer buffer-b)
      (clrhash tramp-rpc--process-write-queues))))

(ert-deftest tramp-rpc-mock-test-process-write-queue-ordered-callbacks ()
  "A queue dispatches writes in order, one acknowledgement at a time."
  (let* ((vec (tramp-dissect-file-name "/rpc:queue-order:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-queue-order*"))
         (connection (start-process "tramp-rpc-queue-order" buffer "sleep" "10"))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         callbacks requests)
    (unwind-protect
        (progn
          (puthash (tramp-rpc--connection-key vec)
                   (tramp-rpc--make-connection :process connection) tramp-rpc--connections)
          (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                     (lambda (_vec) (tramp-rpc--make-connection :process connection)))
                    ((symbol-function 'tramp-rpc--call-async)
                     (lambda (_vec _method params callback &optional _connection)
                       (setq requests (append requests (list params)))
                       (setq callbacks (append callbacks (list callback))))))
            (tramp-rpc--write-remote-process vec 1 "one")
            (tramp-rpc--write-remote-process vec 1 "two")
            (should (= (length requests) 1))
            (funcall (pop callbacks) '(:result t))
            (should (= (length requests) 2))
            (should (equal (mapcar (lambda (params)
                                     (alist-get 'data params))
                                   requests)
                           (list (msgpack-bin-make "one")
                                 (msgpack-bin-make "two")))))
      (when (process-live-p connection) (delete-process connection))
      (kill-buffer buffer)
      (clrhash tramp-rpc--process-write-queues)))))

(ert-deftest tramp-rpc-mock-test-process-write-queue-resends-busy-rejection ()
  "A write rejected as busy is sent again, ahead of later writes."
  (let* ((vec (tramp-dissect-file-name "/rpc:queue-busy:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-queue-busy*"))
         (connection (start-process "tramp-rpc-queue-busy" buffer "sleep" "10"))
         (conn (tramp-rpc--make-connection :process connection))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (tramp-rpc--server-busy-retry-delay 0)
         callbacks requests)
    (unwind-protect
        (progn
          (puthash (tramp-rpc--connection-key vec) conn tramp-rpc--connections)
          (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                     (lambda (_vec) conn))
                    ((symbol-function 'tramp-rpc--call-async)
                     (lambda (_vec _method params callback &optional _connection)
                       (setq requests (append requests
                                              (list (alist-get 'data params))))
                       (setq callbacks (append callbacks (list callback))))))
            (tramp-rpc--write-remote-process vec 1 "one")
            (tramp-rpc--write-remote-process vec 1 "two")
            (funcall (pop callbacks)
                     `(:error (:code ,tramp-rpc-protocol-error-server-busy
                               :message "Server deferred request queue is full")))
            (should (= (length requests) 1))
            (with-timeout (5 (ert-fail "busy write was not sent again"))
              (while (< (length requests) 2)
                (accept-process-output nil 0.01)))
            (funcall (pop callbacks) '(:result t))
            (funcall (pop callbacks) '(:result t))
            (should (equal requests (mapcar #'msgpack-bin-make '("one" "one" "two"))))
            (let ((queue (gethash (tramp-rpc--process-write-queue-key
                                   vec 1 connection)
                                  tramp-rpc--process-write-queues)))
              (should (tramp-rpc-write-queue-p queue))
              (should-not (tramp-rpc-write-queue-failure queue))
              (should-not (tramp-rpc-write-queue-pending queue))
              (should-not (tramp-rpc-write-queue-writing queue)))))
      (when (process-live-p connection) (delete-process connection))
      (kill-buffer buffer)
      (clrhash tramp-rpc--process-write-queues))))

(ert-deftest tramp-rpc-mock-test-process-write-queue-callback-after-cleanup ()
  "A late write callback cannot recreate a cleaned queue."
  (let* ((vec (tramp-dissect-file-name "/rpc:queue-cleanup:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-queue-cleanup*"))
         (connection (start-process "tramp-rpc-queue-cleanup" buffer "sleep" "10"))
         (tramp-rpc--connections (make-hash-table :test 'equal)) callback)
    (unwind-protect
        (progn
          (puthash (tramp-rpc--connection-key vec)
                   (tramp-rpc--make-connection :process connection) tramp-rpc--connections)
          (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                     (lambda (_vec) (tramp-rpc--make-connection :process connection)))
                    ((symbol-function 'tramp-rpc--call-async)
                     (lambda (_vec _method _params cb &optional _connection) (setq callback cb))))
            (tramp-rpc--write-remote-process vec 1 "late")
            (let ((key (tramp-rpc--process-write-queue-key vec 1)))
              (remhash key tramp-rpc--process-write-queues)
              (funcall callback '(:result t))
              (should-not (gethash key tramp-rpc--process-write-queues)))))
      (when (process-live-p connection) (delete-process connection))
      (kill-buffer buffer)
      (clrhash tramp-rpc--process-write-queues))))

(ert-deftest tramp-rpc-mock-test-process-write-queue-timeout-preserves-pending-data ()
  "Queue drain timeout reports and retains bytes instead of closing stdin."
  (let* ((vec (tramp-dissect-file-name "/rpc:queue-timeout:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-queue-timeout*"))
         (connection (start-process "tramp-rpc-queue-timeout" buffer "sleep" "10"))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (tramp-rpc-write-queue-drain-timeout 0)
         (key nil)
         (close-called nil))
    (unwind-protect
        (progn
          (puthash (tramp-rpc--connection-key vec)
                   (tramp-rpc--make-connection :process connection) tramp-rpc--connections)
          (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                     (lambda (_vec) (tramp-rpc--make-connection :process connection)))
                    ((symbol-function 'tramp-rpc--call-async)
                     #'ignore)
                    ((symbol-function 'tramp-rpc--call)
                     (lambda (&rest _args) (setq close-called t)))
                    ((symbol-function 'accept-process-output)
                     #'ignore))
            (tramp-rpc--write-remote-process vec 1 "pending")
            (setq key (tramp-rpc--process-write-queue-key vec 1))
            (let ((error-message nil))
              (condition-case err
                  (tramp-rpc--close-remote-stdin vec 1)
                (error (setq error-message (error-message-string err))))
              (should (string-match-p "7 pending bytes" error-message)))
            (should-not close-called)
            (should (gethash key tramp-rpc--process-write-queues))))
      (when (process-live-p connection) (delete-process connection))
      (kill-buffer buffer)
      (clrhash tramp-rpc--process-write-queues))))

(ert-deftest tramp-rpc-mock-test-process-write-queue-reports-unavailable-connection ()
  "Queue processing and draining report a dead captured connection."
  (let* ((vec (tramp-dissect-file-name "/rpc:queue-unavailable:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-queue-unavailable*"))
         (connection (start-process "tramp-rpc-queue-unavailable"
                                    buffer "sleep" "10"))
         (connection-info (tramp-rpc--make-connection :process connection))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (key (tramp-rpc--process-write-queue-key vec 1 connection))
         (queue (tramp-rpc--make-write-queue
                 :vec vec :pid 1 :connection connection-info
                 :connection-process connection :owner-process nil
                 :pending (tramp-rpc--fifo-push
                           nil (list :vec vec :pid 1 :data "pending"))
                 :current nil :writing nil)))
    (unwind-protect
        (progn
          (puthash (tramp-rpc--connection-key vec)
                   connection-info tramp-rpc--connections)
          (delete-process connection)
          (puthash key queue tramp-rpc--process-write-queues)
          (tramp-rpc--process-write-queue key)
          (should (eq (plist-get
                       (tramp-rpc-write-queue-failure
                        (gethash key tramp-rpc--process-write-queues))
                       :reason)
                      :connection-unavailable))
          (puthash key queue tramp-rpc--process-write-queues)
          (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                     (lambda (_vec) connection-info)))
            (condition-case err
                (progn
                  (tramp-rpc--drain-write-queue vec 1)
                  (ert-fail "draining a dead connection should fail"))
              (tramp-rpc-process-write-error
               (should (eq (plist-get (nth 2 err) :reason)
                           :connection-unavailable))))))
      (when (process-live-p connection) (delete-process connection))
      (kill-buffer buffer)
      (clrhash tramp-rpc--process-write-queues))))

(ert-deftest tramp-rpc-mock-test-close-stdin-ignores-only-reaped-process-race ()
  "Closing stdin ignores only a structured remote-exit race."
  (let* ((vec (tramp-dissect-file-name "/rpc:close-race:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-close-race*"))
         (connection (start-process "tramp-rpc-close-race" buffer "sleep" "10"))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (tramp-rpc--process-write-queues (make-hash-table :test 'equal))
         (close-error nil)
         (close-calls 0))
    (unwind-protect
        (progn
          (puthash (tramp-rpc--connection-key vec)
                   (tramp-rpc--make-connection :process connection) tramp-rpc--connections)
          (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                     (lambda (_vec) (tramp-rpc--get-connection vec)))
                    ((symbol-function 'tramp-rpc--call-async)
                     (lambda (_vec method _params cb &optional _connection)
                       (should (equal method "process.close_stdin"))
                       (cl-incf close-calls)
                       (funcall cb (list :error close-error)))))
            (dolist (case '(((:message "Process not found: 1"
                              :data ((process_error . "not_found")))
                             . nil)
                            ((:message "Process not found: 1") . t)
                            ((:message "Process stdin is closed: 1"
                              :data ((process_error . "stdin_closed")))
                             . t)))
              (clrhash tramp-rpc--process-write-queues)
              (setq close-error (car case))
              (if (cdr case)
                  (should-error (tramp-rpc--close-remote-stdin vec 1)
                                :type 'tramp-rpc-process-write-error)
                (should-not (tramp-rpc--close-remote-stdin vec 1))))
            (should (= close-calls 3))
            ;; An earlier failed write is reported instead of closing.
            (should-error (tramp-rpc--close-remote-stdin vec 1)
                          :type 'tramp-rpc-process-write-error)
            (should (= close-calls 3))))
      (when (process-live-p connection) (delete-process connection))
      (kill-buffer buffer))))

(ert-deftest tramp-rpc-mock-test-process-write-queue-callback-error-preserves-bytes ()
  "An async write error keeps the failed and pending chunks in its queue."
  (let* ((vec (tramp-dissect-file-name "/rpc:queue-error:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-queue-error*"))
         (connection (start-process "tramp-rpc-queue-error" buffer "sleep" "10"))
         (owner (start-process "tramp-rpc-queue-error-owner" nil "sleep" "10"))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         callback)
    (unwind-protect
        (progn
          (puthash (tramp-rpc--connection-key vec) (tramp-rpc--make-connection :process connection)
                   tramp-rpc--connections)
          (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                     (lambda (_vec) (tramp-rpc--get-connection vec)))
                    ((symbol-function 'tramp-rpc--call-async)
                     (lambda (_vec _method _params cb &optional _connection)
                       (setq callback cb))))
            (tramp-rpc--write-remote-process vec 1 "abc" owner)
            (tramp-rpc--write-remote-process vec 1 "de" owner)
            (funcall callback '(:error (:message "closed stdin")))
            (let* ((key (tramp-rpc-remote-process-write-queue-key
                         (tramp-rpc--remote-process owner)))
                   (queue (gethash key tramp-rpc--process-write-queues))
                   (failure (tramp-rpc-write-queue-failure queue)))
              (should (equal (tramp-rpc-write-queue-current queue) "abc"))
              (should (equal (mapcar (lambda (item) (plist-get item :data))
                                     (tramp-rpc--fifo-items
                                      (tramp-rpc-write-queue-pending queue)))
                             '("de")))
              (should (eq (plist-get failure :reason) :rpc-error))
              (should (= (plist-get failure :pending-bytes) 5))
              (should-error (tramp-rpc--drain-write-queue vec 1 owner)
                            :type 'tramp-rpc-process-write-error))))
      (dolist (process (list owner connection))
        (when (process-live-p process) (delete-process process)))
      (kill-buffer buffer)
      (clrhash tramp-rpc--process-write-queues))))

(ert-deftest tramp-rpc-mock-test-process-send-string-write-policy ()
  "Pipe writes drain only when synchronous write mode is enabled."
  (let ((process (start-process "tramp-rpc-write-policy" nil "sleep" "10"))
        (writes 0)
        (drains 0))
    (unwind-protect
        (progn
          (tramp-rpc-mock-test--remote-state process :pid 1)
          (tramp-rpc-mock-test--remote-state process :vec 'vec)
          (cl-letf (((symbol-function 'tramp-rpc--encode-process-input)
                     (lambda (_process data) data))
                    ((symbol-function 'tramp-rpc--write-remote-process)
                     (lambda (&rest _args) (cl-incf writes)))
                    ((symbol-function 'tramp-rpc--drain-write-queue)
                     (lambda (&rest _args) (cl-incf drains))))
            (let ((tramp-rpc-synchronous-pipe-writes nil))
              (process-send-string process "async")
              (should (= writes 1))
              (should (= drains 0)))
            (let ((tramp-rpc-synchronous-pipe-writes t))
              (process-send-string process "sync")
              (should (= writes 2))
              (should (= drains 1)))))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest tramp-rpc-mock-test-process-write-queue-next-operation-signals-failure ()
  "The next `process-send-string' reports an earlier async write failure."
  (let* ((vec (tramp-dissect-file-name "/rpc:queue-next-error:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-queue-next-error*"))
         (connection (start-process "tramp-rpc-queue-next-error" buffer "sleep" "10"))
         (owner (start-process "tramp-rpc-queue-next-error-owner" nil "sleep" "10"))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         callback)
    (unwind-protect
        (progn
          (tramp-rpc-mock-test--remote-state owner :vec vec)
          (tramp-rpc-mock-test--remote-state owner :pid 1)
          (puthash (tramp-rpc--connection-key vec) (tramp-rpc--make-connection :process connection)
                   tramp-rpc--connections)
          (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                     (lambda (_vec) (tramp-rpc--get-connection vec)))
                    ((symbol-function 'tramp-rpc--call-async)
                     (lambda (_vec _method _params cb &optional _connection)
                       (setq callback cb))))
            (tramp-rpc--write-remote-process vec 1 "failed" owner)
            (funcall callback '(:error (:message "closed stdin")))
            (should-error (process-send-string owner "later")
                          :type 'tramp-rpc-process-write-error)
            (should-error (process-send-eof owner)
                          :type 'tramp-rpc-process-write-error)))
      (dolist (process (list owner connection))
        (when (process-live-p process) (delete-process process)))
      (kill-buffer buffer)
      (clrhash tramp-rpc--process-write-queues))))

(ert-deftest tramp-rpc-mock-test-process-write-queue-released-with-relay ()
  "A relay that dies locally releases its queue, and later writes fail."
  (let* ((vec (tramp-dissect-file-name "/rpc:queue-relay-death:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-queue-relay-death*"))
         (connection (start-process "tramp-rpc-queue-relay-death" buffer "sleep" "10"))
         (owner (start-process "tramp-rpc-queue-relay-death-owner" nil "cat"))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         (tramp-rpc--process-write-queues (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (tramp-rpc-mock-test--remote-state owner :vec vec)
          (tramp-rpc-mock-test--remote-state owner :pid 1)
          (puthash (tramp-rpc--connection-key vec)
                   (tramp-rpc--make-connection :process connection)
                   tramp-rpc--connections)
          (tramp-rpc-mock-test--track-process owner :vec vec :pid 1 :connection-process connection)
          (set-process-sentinel
           owner (lambda (process event)
                   (tramp-rpc--pipe-process-sentinel process event nil)))
          (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                     (lambda (_vec) (tramp-rpc--get-connection vec)))
                    ((symbol-function 'tramp-rpc--call-async) #'ignore)
                    ((symbol-function 'tramp-rpc--kill-remote-process) #'ignore))
            (tramp-rpc--write-remote-process vec 1 "pending" owner)
            (should (= (hash-table-count tramp-rpc--process-write-queues) 1))
            (tramp-rpc-mock-test--kill-relay-cat owner)
            (tramp-rpc-mock-test--wait-for
             (lambda () (not (gethash owner tramp-rpc--managed-processes)))
             "relay sentinel")
            (should (= (hash-table-count tramp-rpc--process-write-queues) 0))
            (should-error (tramp-rpc--write-remote-process vec 1 "late" owner))
            (should (= (hash-table-count tramp-rpc--process-write-queues) 0))))
      (dolist (process (list owner connection))
        (when (process-live-p process) (delete-process process)))
      (kill-buffer buffer))))

(ert-deftest tramp-rpc-mock-test-close-stdin-keeps-queue-removed-during-drain ()
  "A queue removed by cleanup while EOF waits fails the EOF and stays removed."
  (let* ((vec (tramp-dissect-file-name "/rpc:queue-drain-cleanup:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-queue-drain-cleanup*"))
         (connection (start-process "tramp-rpc-queue-drain-cleanup" buffer "sleep" "10"))
         (owner (start-process "tramp-rpc-queue-drain-cleanup-owner" nil "sleep" "10"))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (tramp-rpc--process-write-queues (make-hash-table :test 'equal))
         (cleaned nil))
    (unwind-protect
        (progn
          (puthash (tramp-rpc--connection-key vec)
                   (tramp-rpc--make-connection :process connection)
                   tramp-rpc--connections)
          (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                     (lambda (_vec) (tramp-rpc--get-connection vec)))
                    ((symbol-function 'tramp-rpc--call-async) #'ignore)
                    ((symbol-function 'accept-process-output)
                     ;; The connection dies and is replaced during the wait.
                     (lambda (&rest _args)
                       (unless cleaned
                         (setq cleaned t)
                         (tramp-rpc--cleanup-process-write-queues vec connection)
                         (remhash (tramp-rpc--connection-key vec)
                                  tramp-rpc--connections)))))
            (tramp-rpc--write-remote-process vec 1 "pending" owner)
            (should-error (tramp-rpc--close-remote-stdin vec 1 owner)
                          :type 'tramp-rpc-process-write-error)
            (should (= (hash-table-count tramp-rpc--process-write-queues) 0))))
      (dolist (process (list owner connection))
        (when (process-live-p process) (delete-process process)))
      (kill-buffer buffer))))

(ert-deftest tramp-rpc-mock-test-process-write-queue-reconnect-does-not-close-new-stdin ()
  "An old queue fails after reconnect instead of draining or closing the new one."
  (let* ((vec (tramp-dissect-file-name "/rpc:queue-reconnect:/tmp/"))
         (buffer-a (generate-new-buffer " *tramp-rpc-queue-reconnect-a*"))
         (buffer-b (generate-new-buffer " *tramp-rpc-queue-reconnect-b*"))
         (connection-a (start-process "tramp-rpc-queue-reconnect-a" buffer-a "sleep" "10"))
         (connection-b (start-process "tramp-rpc-queue-reconnect-b" buffer-b "sleep" "10"))
         (owner (start-process "tramp-rpc-queue-reconnect-owner" nil "sleep" "10"))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         close-connection)
    (unwind-protect
        (progn
          (puthash (tramp-rpc--connection-key vec) (tramp-rpc--make-connection :process connection-a)
                   tramp-rpc--connections)
          (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                     (lambda (_vec) (tramp-rpc--get-connection vec)))
                    ((symbol-function 'tramp-rpc--call-async)
                     #'ignore)
                    ((symbol-function 'tramp-rpc--call)
                     (lambda (_vec _method _params &optional connection)
                       (setq close-connection connection))))
            (tramp-rpc--write-remote-process vec 1 "old" owner)
            ;; The same TRAMP vector now names a newer connection generation.
            (puthash (tramp-rpc--connection-key vec) (tramp-rpc--make-connection :process connection-b)
                     tramp-rpc--connections)
            (should-error (tramp-rpc--drain-write-queue vec 1 owner)
                          :type 'tramp-rpc-process-write-error)
            (should-error (tramp-rpc--close-remote-stdin vec 1 owner)
                          :type 'tramp-rpc-process-write-error)
            (let ((queue (gethash (tramp-rpc-remote-process-write-queue-key
                                   (tramp-rpc--remote-process owner))
                                  tramp-rpc--process-write-queues)))
              (should (eq (plist-get (tramp-rpc-write-queue-failure queue) :reason)
                          :connection-replaced)))
            (should-not close-connection)))
      (dolist (process (list owner connection-a connection-b))
        (when (process-live-p process) (delete-process process)))
      (kill-buffer buffer-a)
      (kill-buffer buffer-b)
      (clrhash tramp-rpc--process-write-queues))))

(ert-deftest tramp-rpc-mock-test-rpc-pty-write-uses-creation-generation ()
  "An RPC PTY write after reconnect stays on its creation generation."
  (let* ((vec (tramp-dissect-file-name "/rpc:pty-reconnect:/tmp/"))
         (connection-a (tramp-rpc--make-connection :process 'connection-a))
         (connection-b (tramp-rpc--make-connection :process 'connection-b))
         (current-connection connection-a)
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         process write-connection)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--get-terminal-size)
                   (lambda (_buffer) '(80 . 24)))
                  ((symbol-function 'tramp-rpc--ensure-connection)
                   (lambda (_vec) current-connection))
                  ((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method _params &optional connection)
                     (if (equal method "process.start_pty")
                         '((pid . 42) (tty_name . "/dev/pts/mock"))
                       (setq write-connection connection)))))
          (setq process
                (tramp-rpc--make-rpc-pty-process
                 vec "tramp-rpc-pty-reconnect" nil '("cat") nil t
                 nil nil "/tmp/"))
          (setq current-connection connection-b)
          (process-send-string process "input")
          (should (eq write-connection connection-a)))
      (when (processp process)
        (tramp-rpc--unindex-managed-process process)
        (set-process-sentinel process nil)
        (when (process-live-p process)
          (delete-process process))))))

(ert-deftest tramp-rpc-mock-test-cleanup-async-processes-preserves-replacement-generation ()
  "Old cleanup for one vector must not remove its replacement generation."
  (let* ((vec (tramp-dissect-file-name "/rpc:cleanup-generation:/tmp/"))
         (connection-a (start-process "tramp-rpc-cleanup-connection-a" nil "cat"))
         (connection-b (start-process "tramp-rpc-cleanup-connection-b" nil "cat"))
         (relay-a (start-process "tramp-rpc-cleanup-relay-a" nil "cat"))
         (relay-b (start-process "tramp-rpc-cleanup-relay-b" nil "cat"))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         (tramp-rpc--process-write-queues (make-hash-table :test 'equal))
         (queue-a (tramp-rpc--process-write-queue-key vec 1 connection-a))
         (queue-b (tramp-rpc--process-write-queue-key vec 1 connection-b)))
    (unwind-protect
        (progn
          (puthash queue-a (tramp-rpc--make-write-queue
                            :vec vec :connection-process connection-a)
                   tramp-rpc--process-write-queues)
          (puthash queue-b (tramp-rpc--make-write-queue
                            :vec vec :connection-process connection-b)
                   tramp-rpc--process-write-queues)
          (tramp-rpc-mock-test--track-process relay-a :vec vec :pid 1 :connection-process connection-a)
          (tramp-rpc-mock-test--track-process relay-b :vec vec :pid 1 :connection-process connection-b)
          (tramp-rpc--cleanup-managed-processes vec connection-a)
          (should-not (gethash queue-a tramp-rpc--process-write-queues))
          (should (gethash queue-b tramp-rpc--process-write-queues))
          (should-not (gethash relay-a tramp-rpc--managed-processes))
          (should (gethash relay-b tramp-rpc--managed-processes)))
      (dolist (process (list relay-a relay-b connection-a connection-b))
        (when (process-live-p process)
          (delete-process process))))))

(ert-deftest tramp-rpc-mock-test-relay-delivery-keeps-reentrant-writes-remote ()
  "Nested string/region writes stay remote on every relay output path."
  (dolist (path '(stdout mixed-stderr separate-stderr pty))
    (dolist (operation '(string region))
      (let* ((process-connection-type nil)
             (relay (start-process "tramp-rpc-reentrant-relay" nil "cat"))
             (stderr-relay (and (eq path 'separate-stderr)
                                (start-process "tramp-rpc-reentrant-stderr" nil "cat")))
             (target (or stderr-relay relay))
             (vec (tramp-dissect-file-name "/rpc:mock:/path"))
             (reply "REENTRANT-WRITE\n")
             (payload (make-string 65536 ?x))
             (tramp-rpc--managed-processes (make-hash-table :test 'eq))
             (tramp-rpc--pid-index (make-hash-table :test 'equal))
             (output "") remote-writes replied)
        (unwind-protect
            (ert-info ((format "%s output, %s input" path operation))
              (tramp-rpc-mock-test--remote-state relay :pid 42)
              (tramp-rpc-mock-test--remote-state relay :vec vec)
              (process-put relay 'tramp-vector vec)
              (set-process-filter
               target
               (lambda (_process string)
                 (setq output (concat output string))
                 (unless replied
                   (setq replied t)
                   (if (eq operation 'string)
                       (process-send-string relay reply)
                     (with-temp-buffer
                       (insert reply)
                       (process-send-region relay (point-min) (point-max)))))))
              (tramp-rpc-mock-test--track-process relay :stderr-process stderr-relay)
              (cl-letf (((symbol-function 'tramp-rpc--write-remote-process)
                         (lambda (_vec _pid data &optional _owner)
                           (push data remote-writes)))
                        ((symbol-function 'tramp-rpc--call)
                         (lambda (_vec method params &optional _connection)
                           (should (equal method "process.write_pty"))
                           (push (msgpack-bin-string (alist-get 'data params))
                                 remote-writes)
                           '((written . 1)))))
                ;; More than a pipe buffer, forcing the filter to run inside
                ;; the write rather than only after delivery has returned.
                (dotimes (_ 2)
                  (pcase path
                    ('pty
                     (tramp-rpc-mock-test--track-process relay :kind 'pty :pending-output (list payload))
                     (tramp-rpc--deliver-pending-output relay))
                    (_ (tramp-rpc--deliver-process-output
                        relay (and (eq path 'stdout) payload)
                        (and (not (eq path 'stdout)) payload)
                        (and stderr-relay t)))))
                (tramp-rpc-mock-test--wait-for
                 (lambda () (>= (length output) (* 2 (length payload))))
                 "both relay payloads" target))
              (should replied)
              (should (equal remote-writes (list reply)))
              (should (equal output (concat payload payload))))
          (dolist (process (list relay stderr-relay))
            (when (process-live-p process) (delete-process process))))))))

(ert-deftest tramp-rpc-mock-test-process-input-routing-ignores-handler-inhibition ()
  "All process designators route RPC stdin even with file handlers inhibited."
  (let* ((buffer (generate-new-buffer " *tramp-rpc-inhibited-input*"))
         (process (make-pipe-process :name "tramp-rpc-inhibited-input"
                                     :buffer buffer :noquery t))
         (vec (tramp-dissect-file-name "/rpc:mock:/path"))
         writes)
    (unwind-protect
        (progn
          (tramp-rpc-mock-test--remote-state process :vec vec)
          (tramp-rpc-mock-test--remote-state process :pid 42)
          (cl-letf (((symbol-function 'tramp-rpc--write-remote-process)
                     (lambda (_vec _pid data owner)
                       (should (eq owner process))
                       (push data writes))))
            (with-current-buffer buffer
              (insert "INPUT")
              (dolist (target (list process buffer (process-name process)
                                   (buffer-name buffer) nil))
                (dolist (operation '(process-send-string process-send-region))
                  (let ((inhibit-file-name-handlers '(tramp-file-name-handler))
                        (inhibit-file-name-operation operation))
                    (pcase operation
                      ('process-send-string (process-send-string target "INPUT"))
                      ('process-send-region
                       (process-send-region target (point-min) (point-max)))))))))
          (should (equal writes (make-list 10 "INPUT"))))
      (when (process-live-p process) (delete-process process))
      (kill-buffer buffer))))

(ert-deftest tramp-rpc-mock-test-process-metadata-routes-by-ownership ()
  "Process metadata of RPC processes ignores Tramp handler dispatch."
  (let* ((buffer (generate-new-buffer " *tramp-rpc-owned-metadata*"))
         (process (make-pipe-process :name "tramp-rpc-owned-metadata"
                                     :buffer buffer :noquery t)))
    (unwind-protect
        (progn
          ;; No `tramp-vector': routing must not depend on file names.
          (tramp-rpc-mock-test--remote-state process :pid 42)
          (tramp-rpc-mock-test--remote-state process :exited t)
          (tramp-rpc-mock-test--remote-state process :exit-signal 9)
          (dolist (target (list process buffer (process-name process)))
            (should (eq (process-status target) 'signal)))
          (with-current-buffer buffer
            (should (eq (process-status nil) 'signal)))
          ;; `process-status' accepts process names, not buffer names.
          (should-not (process-status (buffer-name buffer)))
          (should (= (process-exit-status process) 9)))
      (when (process-live-p process) (delete-process process))
      (kill-buffer buffer))))

(ert-deftest tramp-rpc-mock-test-relay-eof-routes-by-caller ()
  "Public EOF closes remote stdin; closing the relay sends local EOF."
  (let* ((process (make-process :name "tramp-rpc-relay-eof" :command '("cat")
                                :connection-type 'pipe :noquery t))
         remote-closes)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--close-remote-stdin)
                   (lambda (_vec pid _owner) (push pid remote-closes))))
          (tramp-rpc-mock-test--remote-state process :pid 42)
          (tramp-rpc-mock-test--remote-state process :vec
                       (tramp-dissect-file-name "/rpc:mock:/path"))
          (process-send-eof process)
          (should (equal remote-closes '(42)))
          (should (process-live-p process))
          (tramp-rpc--close-local-relay process)
          (tramp-rpc-mock-test--wait-for
           (lambda () (not (process-live-p process))) "local relay EOF" process)
          (should (equal remote-closes '(42))))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest tramp-rpc-mock-test-transport-write-keeps-reentrant-input-remote ()
  "An LSP reply sent during a blocked transport write reaches remote stdin."
  (let* ((process-connection-type nil)
         (transport (start-process "tramp-rpc-reentrant-transport" nil "cat"))
         (relay (start-process "tramp-rpc-reentrant-client" nil "cat"))
         (vec (tramp-dissect-file-name "/rpc:mock:/path"))
         (conn (tramp-rpc--make-connection :process transport :vec vec))
         (client (make-instance 'jsonrpc-process-connection
                                :name "tramp-rpc-reentrant-client"
                                :process relay
                                :request-dispatcher (lambda (&rest _) nil)))
         (payload (make-string (* 1024 1024) ?x))
         (output "") remote-writes writing replied)
    (unwind-protect
        (progn
          ;; The real SSH transport is native but carries the RPC vector.
          (process-put transport 'tramp-vector vec)
          (process-put relay 'tramp-vector vec)
          (tramp-rpc-mock-test--remote-state relay :vec vec)
          (tramp-rpc-mock-test--remote-state relay :pid 42)
          (set-process-filter
           transport
           (lambda (_process string)
             (setq output (concat output string))
             (unless replied
               (setq replied t)
               ;; A full pipe runs filters before the write returns, just
               ;; as Windows can run the timer that replies to an LSP request.
               (should writing)
               (jsonrpc-connection-receive
                client '(:jsonrpc "2.0" :id 1
                         :method "window/workDoneProgress/create"
                         :params (:token "loading"))))))
          (cl-letf (((symbol-function 'tramp-rpc--write-remote-process)
                     (lambda (_vec _pid data &optional _owner)
                       (push data remote-writes))))
            (dotimes (_ 2)
              (setq writing t)
              (unwind-protect
                  (tramp-rpc--send-request-frame conn vec payload "test write")
                (setq writing nil)))
            (tramp-rpc-mock-test--wait-for
             (lambda () (>= (length output) (* 2 (length payload))))
             "both transport payloads" transport))
          (should replied)
          (should (= (length remote-writes) 1))
          (should (string-prefix-p "Content-Length: " (car remote-writes)))
          (should (string-match-p "\"result\":null" (car remote-writes)))
          (should (equal output (concat payload payload))))
      (dolist (process (list transport relay))
        (set-process-sentinel process #'ignore)
        (when (process-live-p process) (delete-process process)))
      (dolist (buffer (list (process-buffer relay)
                           (jsonrpc-stderr-buffer client)
                           (jsonrpc-events-buffer client)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest tramp-rpc-mock-test-call-async-send-failure-rolls-back-callback ()
  "A rejected async send must not leave callback state behind."
  (let ((conn (tramp-rpc--make-connection :process 'dead-transport)))
    (cl-letf (((symbol-function 'tramp-rpc-protocol-encode-request-with-id)
               (lambda (_method _params) (cons 77 "request")))
              ((symbol-function 'process-send-string)
               (lambda (_process _request)
                 (error "transport is dead"))))
      (should-error
       (tramp-rpc--call-async nil "test" nil #'ignore conn)
       :type 'error)
      (should (zerop (hash-table-count
                      (tramp-rpc-connection-async-callbacks conn)))))))

(ert-deftest tramp-rpc-mock-test-transport-death-cleans-one-generation ()
  "A dead RPC transport wakes waiters and removes only its generation."
  (let* ((vec (tramp-dissect-file-name "/rpc:death:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-death*"))
         (replacement-buffer (generate-new-buffer " *tramp-rpc-death-new*"))
         (connection (start-process "tramp-rpc-death" buffer "sleep" "10"))
         (replacement (start-process "tramp-rpc-death-new" replacement-buffer "sleep" "10"))
         (relay (start-process "tramp-rpc-death-relay" nil "cat"))
         (stderr (start-process "tramp-rpc-death-stderr" nil "cat"))
         (pty (make-pipe-process :name "tramp-rpc-death-pty" :noquery t))
         (timer (run-at-time 60 nil #'ignore))
         (conn (tramp-rpc--make-connection :process connection :buffer buffer
                                           :vec vec))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         (tramp-rpc--process-write-queues (make-hash-table :test 'equal))
         (callbacks 0))
    (unwind-protect
        (progn
          (puthash (tramp-rpc--connection-key vec) conn tramp-rpc--connections)
          (tramp-rpc--attach-connection conn)
          (tramp-rpc--track-pending-request conn 9)
          (puthash 10 (lambda (_response) (setq callbacks (1+ callbacks)))
                   (tramp-rpc-connection-async-callbacks conn))
          (tramp-rpc-mock-test--track-process relay :vec vec :pid 1 :connection-process connection :stderr-process stderr :timer timer)
          (tramp-rpc-mock-test--track-process pty :vec vec :pid 2 :kind 'pty :connection-process connection)
          (puthash (list connection 1)
                   (tramp-rpc--make-write-queue
                    :vec vec :pid 1 :connection-process connection
                    :pending (tramp-rpc--fifo-push nil (list :data "queued")))
                   tramp-rpc--process-write-queues)
          (puthash (tramp-rpc--connection-key vec)
                   (tramp-rpc--make-connection :process replacement :buffer replacement-buffer)
                   tramp-rpc--connections)
          (tramp-rpc--install-connection-sentinel connection vec)
          (delete-process connection)
          ;; A duplicate sentinel/event must not invoke callbacks or touch NEW.
          (tramp-rpc--connection-transport-death connection vec "again")
          (should (= callbacks 1))
          (should (gethash 9 (tramp-rpc-connection-pending-responses conn)))
          (should-not (gethash 10 (tramp-rpc-connection-async-callbacks conn)))
          (should-not (gethash relay tramp-rpc--managed-processes))
          (should-not (gethash pty tramp-rpc--managed-processes))
          (should-not (gethash (list connection 1)
                               tramp-rpc--process-write-queues))
          (should-not (process-live-p relay))
          (should-not (process-live-p stderr))
          (should-not (process-live-p pty))
          (should (gethash (tramp-rpc--connection-key vec)
                           tramp-rpc--connections)))
      (when (timerp timer) (cancel-timer timer))
      (dolist (process (list connection replacement relay stderr pty))
        (when (process-live-p process) (delete-process process)))
      (dolist (buf (list buffer replacement-buffer))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest tramp-rpc-mock-test-direct-ssh-pty-log-level-overrides-user-option ()
  "A direct SSH PTY keeps LogLevel=error although the user asks for INFO."
  (skip-unless (executable-find "ssh"))
  (let ((vec (tramp-dissect-file-name "/rpc:user@direct-pty-host:/"))
        (tramp-rpc-ssh-options '("LogLevel=INFO"))
        (tramp-rpc-use-controlmaster nil)
        argv)
    (cl-letf (((symbol-function 'start-process)
               (lambda (_name _buffer &rest args)
                 (setq argv args)
                 (make-pipe-process :name "direct-pty-argv" :noquery t))))
      (let ((process (tramp-rpc--make-direct-ssh-pty-process
                      vec "direct-pty" nil '("true") nil t nil nil "/")))
        (delete-process process)))
    ;; Evaluate the options with `ssh -G' instead of comparing the argv.
    (let* ((host-pos (cl-position "direct-pty-host" argv :test #'equal))
           (options (seq-remove (lambda (a) (equal a "-t"))
                                (cl-subseq argv 1 host-pos))))
      (with-temp-buffer
        ;; `ssh -G' only evaluates the configuration; it never connects.
        (should (zerop (let ((tramp-rpc-mock-test--network-guard nil))
                         (apply #'call-process "ssh" nil t nil
                                (append options '("-G" "direct-pty-host"))))))
        (goto-char (point-min))
        (should (re-search-forward "^loglevel ERROR$" nil t))))))

(ert-deftest tramp-rpc-mock-test-transport-death-preserves-direct-ssh-pty ()
  "RPC transport death must not delete an independent direct SSH PTY."
  (let* ((vec (tramp-dissect-file-name "/rpc:direct-survivor:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-direct-survivor*"))
         (transport (start-process "tramp-rpc-direct-survivor-transport"
                                   buffer "cat"))
         (direct-pty (start-process "tramp-rpc-direct-survivor-pty"
                                    nil "cat"))
         (connection
          (tramp-rpc--attach-connection
           (tramp-rpc--make-connection
            :process transport :buffer buffer :vec vec)))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (puthash (tramp-rpc--connection-key vec)
                   connection tramp-rpc--connections)
          (tramp-rpc-mock-test--track-process direct-pty :vec vec :kind 'direct-ssh-pty :connection-process transport)
          (tramp-rpc--cleanup-connection-generation
           transport vec "transport died\n" :transport-death)
          (should (process-live-p direct-pty))
          (should (gethash direct-pty tramp-rpc--managed-processes))
          ;; A later explicit cleanup still owns independent survivors.
          (cl-letf (((symbol-function 'tramp-rpc--clear-direnv-cache)
                     #'ignore)
                    ((symbol-function
                      'tramp-rpc--clear-file-caches-for-connection)
                     #'ignore)
                    ((symbol-function 'tramp-rpc--cleanup-controlmaster)
                     #'ignore)
                    ((symbol-function 'tramp-flush-directory-properties)
                     #'ignore)
                    ((symbol-function 'tramp-flush-connection-properties)
                     #'ignore))
            (tramp-rpc-cleanup-connection vec))
          (should-not (process-live-p direct-pty))
          (should-not (gethash direct-pty tramp-rpc--managed-processes)))
      (tramp-rpc--unindex-managed-process direct-pty)
      (dolist (process (list direct-pty transport))
        (when (process-live-p process)
          (delete-process process)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest tramp-rpc-mock-test-pty-read-error-exits-process ()
  "A PTY exit without a status terminates the process with exit code -1."
  (let ((process (make-pipe-process
                  :name "tramp-rpc-pty-sub-error-mock"
                  :noquery t))
        (tramp-rpc--managed-processes (make-hash-table :test 'eq))
        (tramp-rpc--pid-index (make-hash-table :test 'equal))
        exit-code)
    (unwind-protect
        (progn
          (tramp-rpc-mock-test--track-process process :vec 'mock :pid 42 :kind 'pty :pending-output nil :pending-exit nil :delivery-timer nil)
          (cl-letf (((symbol-function 'tramp-rpc--best-effort) #'ignore))
            (tramp-rpc--handle-pty-exit process -1))
          (should (= (tramp-rpc-remote-process-exit-code
                      (tramp-rpc--remote-process process)) -1)))
      (tramp-rpc--unindex-managed-process process)
      (when (process-live-p process) (delete-process process)))))

(ert-deftest tramp-rpc-mock-test-generation-cleanup-survives-failing-hooks ()
  "A failing terminate or cleanup hook must not strand a generation.
`cleanup-started' is claimed before the hooks run, so an error or quit in
them would otherwise leave the generation permanently un-cleanable with its
async callbacks and local relays leaked."
  (let* ((vec (tramp-dissect-file-name "/rpc:cleanup-hook:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-cleanup-hook*"))
         (connection (start-process "tramp-rpc-cleanup-hook" buffer "sleep" "10"))
         (conn (tramp-rpc--make-connection :process connection :buffer buffer
                                           :vec vec))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         (tramp-rpc--process-write-queues (make-hash-table :test 'equal))
         (tramp-rpc-transport-terminate-functions
          (list (lambda (&rest _) (error "terminate hook failed"))))
         (tramp-rpc-transport-cleanup-functions
          (list (lambda (&rest _) (error "cleanup hook failed"))))
         (callbacks 0))
    (unwind-protect
        (progn
          (puthash (tramp-rpc--connection-key vec) conn tramp-rpc--connections)
          (tramp-rpc--attach-connection conn)
          (puthash 7 (lambda (_response) (setq callbacks (1+ callbacks)))
                   (tramp-rpc-connection-async-callbacks conn))
          (tramp-rpc--cleanup-connection-generation
           connection vec "hook failure\n" :explicit-disconnect t)
          (should (tramp-rpc-connection-transport-dead conn))
          (should (tramp-rpc-connection-transport-cleaned conn))
          (should (= callbacks 1))
          (should-not (process-live-p connection)))
      (when (process-live-p connection) (delete-process connection))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))


(ert-deftest tramp-rpc-mock-test-pty-sigkill-status-reaches-sentinel-and-exit-status ()
  "A terminal SIGKILL result remains abnormal through the local PTY relay."
  (let* ((process (start-process "tramp-rpc-pty-sigkill-status" nil "cat"))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         events)
    (unwind-protect
        (progn
          (tramp-rpc-mock-test--remote-state process :pid 42)
          (tramp-rpc-mock-test--remote-state process :user-sentinel
                       (lambda (_process event) (push event events)))
          (tramp-rpc-mock-test--track-process process :kind 'pty :pending-output nil :pending-exit nil :delivery-timer nil)
          (set-process-sentinel process #'tramp-rpc--pty-sentinel)
          ;; Inject exit via the push notification delivery path.
          ;; The exit code 137 (SIGKILL) must not become local exit 0.
          (tramp-rpc--queue-pty-delivery process nil 137 t)
          (accept-process-output process 0.1)
          (should (= (process-exit-status process) 137))
          (should (equal events '("exited abnormally with code 137\n"))))
      (tramp-rpc--unindex-managed-process process)
      (when (process-live-p process) (delete-process process)))))

(ert-deftest tramp-rpc-mock-test-pty-delivery-reentered-during-write-keeps-order ()
  "Output queued while a relay write waits follows the older output.
A write to a full relay pipe runs timers, which can deliver again for the
same process before the older chunks are written."
  (let* ((buffer (generate-new-buffer " *tramp-rpc-pty-order*"))
         (process (let ((process-connection-type nil))
                    (start-process "tramp-rpc-pty-order" buffer "cat")))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         (send (symbol-function 'tramp-rpc--send-local-relay-string))
         (reentered nil))
    (unwind-protect
        (progn
          (tramp-rpc-mock-test--track-process process :kind 'pty :pending-output nil :pending-exit nil :delivery-timer nil)
          (set-process-sentinel process #'ignore)
          (tramp-rpc--queue-pty-delivery process "a")
          (tramp-rpc--queue-pty-delivery process "b")
          (cl-letf (((symbol-function 'tramp-rpc--send-local-relay-string)
                     (lambda (process string)
                       (unless reentered
                         (setq reentered t)
                         (tramp-rpc--queue-pty-delivery process "c" 0 t)
                         (tramp-rpc--deliver-pending-output process))
                       (funcall send process string))))
            (tramp-rpc--deliver-pending-output process))
          (tramp-rpc-mock-test--wait-for
           (lambda () (not (process-live-p process)))
           "relay exit after the final output" process)
          (should (equal (with-current-buffer buffer (buffer-string))
                         "abc")))
      (when (process-live-p process) (delete-process process))
      (kill-buffer buffer))))

(ert-deftest tramp-rpc-mock-test-pty-terminal-exit-calls-user-sentinel-once ()
  "A terminal PTY exit invokes the real user sentinel exactly once."
  (let* ((process (start-process "tramp-rpc-pty-terminal-exit" nil "cat"))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         (calls 0))
    (unwind-protect
        (progn
          (tramp-rpc-mock-test--remote-state process :user-sentinel
                       (lambda (_ _event) (cl-incf calls)))
          (tramp-rpc-mock-test--track-process process :kind 'pty :pending-output nil :pending-exit nil :delivery-timer nil)
          (set-process-sentinel process #'tramp-rpc--pty-sentinel)
          ;; First exit notification (e.g. from a server read error).
          (cl-letf (((symbol-function 'tramp-rpc--best-effort) #'ignore))
            (tramp-rpc--handle-pty-exit process -1))
          ;; `delete-process' queues the real sentinel callback.
          (accept-process-output process 0.1)
          (should (= calls 1))
          (should-not (gethash process tramp-rpc--managed-processes))
          ;; A duplicate exit cannot invoke it again.
          (cl-letf (((symbol-function 'tramp-rpc--best-effort) #'ignore))
            (tramp-rpc--handle-pty-exit process -1))
          (should (= calls 1)))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest tramp-rpc-mock-test-pty-sentinel-reentry-kills-once ()
  "Sentinel reentry during a kill wait must not send a second remote kill."
  (let* ((process (make-pipe-process :name "pty-sentinel-reentry" :noquery t))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         (vec (tramp-dissect-file-name "/rpc:mock:/tmp/"))
         (kills 0)
         (user-calls 0))
    (unwind-protect
        (progn
          (tramp-rpc-mock-test--remote-state process :user-sentinel
                       (lambda (_process _event) (cl-incf user-calls)))
          (tramp-rpc-mock-test--track-process process :vec vec :pid 42 :kind 'pty)
          (cl-letf (((symbol-function 'process-status) (lambda (_) 'signal))
                    ((symbol-function 'tramp-rpc--call)
                     (lambda (_vec method _params &optional _connection)
                       (should (equal method "process.kill_pty"))
                       (cl-incf kills)
                       (when (= kills 1)
                         (tramp-rpc--pty-sentinel process "killed\n"))
                       t)))
            (tramp-rpc--pty-sentinel process "killed\n"))
          (should (= kills 1))
          (should (= user-calls 1))
          (should-not (gethash process tramp-rpc--managed-processes)))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest tramp-rpc-mock-test-sentinel-error-still-cleans-relay-state ()
  "Pipe and PTY sentinels clean up relay state when a user sentinel errors."
  (let ((vec (tramp-dissect-file-name "/rpc:mock:/tmp/")))
    (dolist (kind '(pipe pty))
      (let* ((process (make-pipe-process :name "sentinel-error" :noquery t))
             (tramp-rpc--managed-processes (make-hash-table :test 'eq))
             (tramp-rpc--pid-index (make-hash-table :test 'equal))
             (sentinel (lambda (_proc _event) (error "boom"))))
        (unwind-protect
            (progn
              (tramp-rpc-mock-test--remote-state process :user-sentinel sentinel)
              (tramp-rpc-mock-test--track-process
               process :vec vec :pid 77 :kind kind)
              (cl-letf (((symbol-function 'process-status) (lambda (_) 'exit))
                        ((symbol-function 'tramp-rpc--kill-remote-process) #'ignore)
                        ((symbol-function 'tramp-rpc--call) #'ignore))
                (should-error
                 (if (eq kind 'pty)
                     (tramp-rpc--pty-sentinel process "finished\n")
                   (tramp-rpc--pipe-process-sentinel process "finished\n" sentinel))
                 :type 'error))
              (should-not (gethash process tramp-rpc--managed-processes))
              (should (= (hash-table-count tramp-rpc--pid-index) 0)))
          (when (process-live-p process) (delete-process process)))))))

(ert-deftest tramp-rpc-mock-test-transport-death-wakes-sync-call ()
  "A synchronous call reports transport death without waiting for timeout."
  (let* ((vec (tramp-dissect-file-name "/rpc:sync-death:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-sync-death*"))
         (process (start-process "tramp-rpc-sync-death" buffer "sh" "-c"
                                 "sleep 0.05"))
         (conn (tramp-rpc--make-connection :process process :buffer buffer
                                           :vec vec))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (started (float-time)))
    (unwind-protect
        (progn
          (puthash (tramp-rpc--connection-key vec) conn tramp-rpc--connections)
          (tramp-rpc--attach-connection conn)
          (tramp-rpc--install-connection-sentinel process vec)
          (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                     (lambda (_vec) conn)))
            (should-error (tramp-rpc--call-with-timeout
                           vec "noop" nil 1 0.01)
                          :type 'remote-file-error))
          (should (< (- (float-time) started) 0.8)))
      (when (process-live-p process) (delete-process process))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest tramp-rpc-mock-test-process-signal-status-and-exit-status ()
  "A signal-killed remote process reports `signal' and its signal number.
Local processes report `signal'/9 for SIGKILL; callers such as LSP and
compile branch on that, so the 128 + signal exit code alone is not enough."
  (let ((process (start-process "tramp-rpc-signal-status" nil "cat")))
    (unwind-protect
        (progn
          (tramp-rpc-mock-test--remote-state process :pid 42)
          (tramp-rpc-mock-test--remote-state process :exit-code 137)
          (tramp-rpc-mock-test--remote-state process :exit-signal 9)
          (tramp-rpc-mock-test--remote-state process :exited t)
          (should (eq (process-status process) 'signal))
          (should (= (process-exit-status process) 9)))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest tramp-rpc-mock-test-signal-description-matches-emacs ()
  "Signal descriptions match the strings local Emacs uses."
  (should (equal (tramp-rpc-protocol-signal-description 9) "Killed"))
  (should (equal (tramp-rpc-protocol-signal-description 15) "Terminated"))
  (should (equal (tramp-rpc-protocol-signal-description 11) "Segmentation fault"))
  (should (equal (tramp-rpc-protocol-signal-description 99) "Signal 99"))
  (dolist (case '((10 "linux" "User defined signal 1")
                  (10 "macos" "Bus error")
                  (12 "macos" "Bad system call")
                  (30 "linux" "Power failure")
                  (30 "macos" "User defined signal 1")
                  (31 "macos" "User defined signal 2")
                  (10 nil "Signal 10")
                  (30 "unknown" "Signal 30")
                  ("USR1" nil "User defined signal 1")
                  ("SIGBUS" nil "Bus error")))
    (should (equal (tramp-rpc-protocol-signal-description
                    (nth 0 case) (nth 1 case))
                   (nth 2 case)))))

(ert-deftest tramp-rpc-mock-test-signal-sentinel-retains-remote-os ()
  "Signal sentinels use the remote OS even after its cache is cleared."
  (let* ((vec (tramp-dissect-file-name "/rpc:signal-macos:/tmp/"))
         (process (start-process "tramp-rpc-signal-os" nil "cat"))
         (info '((os . "macos")))
         (tramp-rpc--early-process-notifications nil))
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--cached-system-info)
                   (lambda (_vec) info))
                  ((symbol-function 'tramp-rpc--call)
                   (lambda (&rest _) (ert-fail "signal handling issued an RPC"))))
          (tramp-rpc-mock-test--remote-state process :vec vec)
          (tramp-rpc--register-managed-process process)
          (setq info nil)
          (tramp-rpc-mock-test--remote-state process :exit-signal 10)
          (should (equal (tramp-rpc--remote-exit-event process "fallback")
                         "bus error\n"))
          (tramp-rpc-mock-test--remote-state process :exit-signal 30)
          (should (equal (tramp-rpc--remote-exit-event process "fallback")
                         "user defined signal 1\n")))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest tramp-rpc-mock-test-process-file-macos-signal-strings ()
  "Remote signal names and fallback numbers both use macOS descriptions."
  (let ((vec (tramp-dissect-file-name "/rpc:signal-strings-macos:/tmp/")))
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--cached-system-info)
                   (lambda (_vec) '((os . "macos"))))
                  ((symbol-function 'tramp-rpc--call)
                   (lambda (&rest _)
                     '((exit_code . 0)
                       (stdout . "HUP INT QUIT ILL TRAP ABRT EMT FPE KILL BUS SEGV SYS PIPE ALRM TERM URG STOP TSTP CONT CHLD TTIN TTOU IO XCPU XFSZ VTALRM PROF WINCH INFO USR1 USR2")))))
          (let ((strings (tramp-rpc--get-signal-strings vec)))
            (should (equal (aref strings 10) "Bus error"))
            (should (equal (aref strings 30) "User defined signal 1")))
          (tramp-rpc--flush-route-connection-property vec "rpc-signal-strings")
          (cl-letf (((symbol-function 'tramp-rpc--call)
                     (lambda (&rest _) '((exit_code . 1) (stdout . "")))))
            (should (equal (aref (tramp-rpc--get-signal-strings vec) 30)
                           "User defined signal 1"))))
      (tramp-rpc--flush-route-connection-property vec "rpc-signal-strings"))))

(ert-deftest tramp-rpc-mock-test-signal-exit-still-sends-relay-eof ()
  "A signal-killed process must still send EOF to its local relay.
The advised `process-status' must keep reporting the draining relay as live
after the remote signal is recorded; otherwise `process-live-p' turns false
and the relay (and its sentinel) stays alive forever.  The `tramp-vector'
property is required for the advised status to be consulted, which is why a
direct property test would miss it."
  (let* ((vec (tramp-dissect-file-name "/rpc:user@host:/tmp/"))
         (process (start-process "tramp-rpc-signal-eof" nil "cat"))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         (tramp-rpc--process-write-queues (make-hash-table :test 'equal))
         eof-sent)
    (unwind-protect
        (progn
          (process-put process 'tramp-vector vec)
          (tramp-rpc-mock-test--remote-state process :pid 42)
          (tramp-rpc-mock-test--track-process process :vec vec :pid 42 :connection-process nil)
          (cl-letf (((symbol-function 'process-send-eof)
                     (lambda (proc) (setq eof-sent proc))))
            (tramp-rpc--handle-process-exit process 137 9))
          (should (eq eof-sent process))
          (should (eq (tramp-rpc-remote-process-exit-signal
                       (tramp-rpc--remote-process process)) 9))
          (should (tramp-rpc-remote-process-remote-exited
                   (tramp-rpc--remote-process process))))
      (when (processp process) (ignore-errors (delete-process process))))))

(ert-deftest tramp-rpc-mock-test-pty-signal-exit-still-sends-relay-eof ()
  "A signal-killed PTY process must still send EOF to its local relay."
  (let* ((vec (tramp-dissect-file-name "/rpc:user@host:/tmp/"))
         (process (start-process "tramp-rpc-pty-signal-eof" nil "cat"))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         eof-sent)
    (unwind-protect
        (progn
          (process-put process 'tramp-vector vec)
          (tramp-rpc-mock-test--remote-state process :pid 42)
          (tramp-rpc-mock-test--track-process process :kind 'pty :poll-timer nil)
          (cl-letf (((symbol-function 'process-send-eof)
                     (lambda (proc) (setq eof-sent proc))))
            (tramp-rpc--handle-pty-exit process 137 9))
          (should (eq eof-sent process))
          (should (eq (tramp-rpc-remote-process-exit-signal
                       (tramp-rpc--remote-process process)) 9))
          (should (tramp-rpc-remote-process-remote-exited
                   (tramp-rpc--remote-process process))))
      (when (processp process) (ignore-errors (delete-process process))))))

(ert-deftest tramp-rpc-mock-test-pty-constructor-keeps-owning-generation ()
  "RPC PTY construction retains its generation; exit needs no further RPC."
  (let* ((connection-process
          (make-pipe-process :name "tramp-rpc-old-generation-mock" :noquery t))
         (connection (tramp-rpc--make-connection :process connection-process))
         (vec (tramp-dissect-file-name "/rpc:pty-generation:/tmp/"))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         local-process)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method _params &optional _captured)
                     (pcase method
                       ("process.start_pty" '((pid . 42) (tty_name . "/dev/pts/42")))
                       (_ (error "Unexpected RPC %s" method)))))
                  ((symbol-function 'tramp-rpc--ensure-connection)
                   (lambda (_vec) connection)))
          (setq local-process
                (tramp-rpc--make-rpc-pty-process
                 vec "tramp-rpc-pty-generation-mock" nil '("true") nil t
                 nil nil "/tmp/"))
          (should (eq (tramp-rpc-remote-process-connection
                       (tramp-rpc--remote-process local-process))
                      connection))
          ;; The server released the PTY when it reported the exit.
          (tramp-rpc--handle-pty-exit local-process 0)
          (should (tramp-rpc-remote-process-remote-exited
                   (tramp-rpc--remote-process local-process))))
      (when (and local-process (process-live-p local-process))
        (delete-process local-process))
      (when (process-live-p connection-process)
        (delete-process connection-process)))))

(ert-deftest tramp-rpc-mock-test-exit-sentinels-use-captured-connections ()
  "Relay exit cleanup cannot route remote kills through a replacement."
  (let* ((vec (tramp-dissect-file-name "/rpc:sentinel-generation:/tmp/"))
         (transport (make-pipe-process :name "tramp-rpc-sentinel-transport"
                                       :noquery t))
         (connection (tramp-rpc--make-connection :process transport))
         (pipe (make-pipe-process :name "tramp-rpc-sentinel-pipe" :noquery t))
         (pty (make-pipe-process :name "tramp-rpc-sentinel-pty" :noquery t))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         pipe-connection pty-connection)
    (unwind-protect
        (progn
          (tramp-rpc-mock-test--remote-state pipe :connection connection)
          (tramp-rpc-mock-test--remote-state pty :connection connection)
          (tramp-rpc-mock-test--track-process pipe :vec vec :pid 11 :connection-process transport)
          (tramp-rpc-mock-test--track-process pty :vec vec :pid 12 :kind 'pty :connection-process transport)
          (cl-letf (((symbol-function 'process-status)
                     (lambda (process)
                       (if (memq process (list pipe pty)) 'exit 'open)))
                    ((symbol-function 'tramp-rpc--kill-remote-process)
                     (lambda (_vec _pid &optional _signal captured _reason)
                       (setq pipe-connection captured)))
                    ((symbol-function 'tramp-rpc--call)
                     (lambda (_vec method _params &optional captured)
                       (when (equal method "process.kill_pty")
                         (setq pty-connection captured)))))
            (tramp-rpc--pipe-process-sentinel pipe "killed\n")
            (tramp-rpc--pty-sentinel pty "killed\n"))
          (should (eq pipe-connection connection))
          (should (eq pty-connection connection)))
      (dolist (process (list transport pipe pty))
        (when (process-live-p process) (delete-process process))))))

(ert-deftest tramp-rpc-mock-test-relay-death-kills-only-owned-remote-process ()
  "Unexpected relay death must not terminate a sibling managed process."
  (let* ((vec (tramp-dissect-file-name "/rpc:relay-isolation:/tmp/"))
         (transport (make-pipe-process
                     :name "tramp-rpc-relay-isolation-transport" :noquery t))
         (connection (tramp-rpc--make-connection :process transport))
         (failed (make-pipe-process
                  :name "tramp-rpc-relay-isolation-failed" :noquery t))
         (sibling (make-pipe-process
                   :name "tramp-rpc-relay-isolation-sibling" :noquery t))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         killed-pids)
    (unwind-protect
        (progn
          (dolist (entry `((,failed . 41) (,sibling . 42)))
            (tramp-rpc-mock-test--track-process
             (car entry) :vec vec :pid (cdr entry)
             :connection connection))
          (cl-letf (((symbol-function 'process-status)
                     (lambda (process)
                       (if (eq process failed) 'exit 'open)))
                    ((symbol-function 'tramp-rpc--kill-remote-process)
                     (lambda (_vec pid &optional _signal _connection _reason)
                       (push pid killed-pids))))
            (tramp-rpc--pipe-process-sentinel failed "killed\n"))
          (should (equal killed-pids '(41)))
          (should (process-live-p sibling))
          (should (gethash sibling tramp-rpc--managed-processes))
          (should (process-live-p transport)))
      (dolist (process (list failed sibling transport))
        (when (process-live-p process)
          (delete-process process))))))

(ert-deftest tramp-rpc-mock-test-explicit-disconnect-kills-owned-processes-once ()
  "Explicit disconnect requests remote termination before local cleanup."
  (let* ((vec (tramp-dissect-file-name "/rpc:disconnect:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-disconnect*"))
         (connection (start-process "tramp-rpc-disconnect" buffer "sleep" "10"))
         (relay (start-process "tramp-rpc-disconnect-relay" nil "cat"))
         (pty (make-pipe-process :name "tramp-rpc-disconnect-pty" :noquery t))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         (tramp-rpc--process-write-queues (make-hash-table :test 'equal))
         calls sentinel-connection)
    (unwind-protect
        (progn
          (puthash (tramp-rpc--connection-key vec)
                   (tramp-rpc--make-connection :process connection :buffer buffer)
                   tramp-rpc--connections)
          (tramp-rpc-mock-test--track-process relay :vec vec :pid 3 :connection-process connection)
          (tramp-rpc-mock-test--track-process pty :vec vec :pid 4 :connection-process connection :kind 'pty)
          (set-process-sentinel
           relay
           (lambda (_process _event)
             (setq sentinel-connection (tramp-rpc--get-connection vec))))
          (cl-letf (((symbol-function 'tramp-rpc--call)
                     (lambda (_vec method _params &optional captured-connection)
                       ;; Cleanup RPCs use the detached generation while its
                       ;; filter still accepts their acknowledgements.
                       (should-not (tramp-rpc--get-connection vec))
                       (should (eq connection (tramp-rpc-connection-process captured-connection)))
                       (should-not (tramp-rpc-connection-transport-dead captured-connection))
                       (should-not (tramp-rpc-connection-transport-cleaned captured-connection))
                       (push method calls) '((ok . t))))
                    ((symbol-function 'tramp-flush-directory-properties) #'ignore)
                    ((symbol-function 'tramp-flush-connection-properties) #'ignore))
            (tramp-rpc--disconnect vec)
            (tramp-rpc--disconnect vec))
          (should (equal (sort calls #'string<)
                         '("process.kill" "process.kill_pty")))
          (should-not (gethash relay tramp-rpc--managed-processes))
          (should-not (gethash pty tramp-rpc--managed-processes))
          (should-not (gethash (tramp-rpc--connection-key vec)
                               tramp-rpc--connections))
          (should-not sentinel-connection))
      (dolist (process (list connection relay pty))
        (when (process-live-p process) (delete-process process)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest tramp-rpc-mock-test-explicit-disconnect-fails-callbacks-and-wakes-waiters ()
  "Explicit disconnect uses the transport-closed failure path too."
  (let* ((vec (tramp-dissect-file-name "/rpc:disconnect-callback:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-disconnect-callback*"))
         (process (start-process "tramp-rpc-disconnect-callback" buffer "sleep" "10"))
         (conn (tramp-rpc--make-connection :process process :buffer buffer
                                           :vec vec))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         (callback-response nil))
    (unwind-protect
        (progn
          (puthash (tramp-rpc--connection-key vec) conn tramp-rpc--connections)
          (tramp-rpc--attach-connection conn)
          (tramp-rpc--track-pending-request conn 41)
          (puthash 42 (lambda (response) (setq callback-response response))
                   (tramp-rpc-connection-async-callbacks conn))
          (cl-letf (((symbol-function 'tramp-rpc--call) #'ignore)
                    ((symbol-function 'tramp-flush-directory-properties) #'ignore)
                    ((symbol-function 'tramp-flush-connection-properties) #'ignore))
            (tramp-rpc--disconnect vec))
          (should (plist-get (cadr callback-response) :message))
          (should (string-match-p "closed" (plist-get (cadr callback-response) :message)))
          (should (gethash 41 (tramp-rpc-connection-pending-responses conn)))
          (should-not (gethash 42 (tramp-rpc-connection-async-callbacks conn))))
      (when (process-live-p process) (delete-process process))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest tramp-rpc-mock-test-process-timers-cancelled-after-cleanup ()
  "Cleanup cancels the delivery timer without rescheduling."
  (let* ((vec (tramp-dissect-file-name "/rpc:timer-cleanup:/tmp/"))
         (process (start-process "tramp-rpc-timer-cleanup" nil "cat"))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         (tramp-rpc--process-write-queues (make-hash-table :test 'equal))
         (fired nil))
    (unwind-protect
        (progn
          (tramp-rpc-mock-test--track-process process :vec vec :pid 1 :delivery-timer nil)
          (tramp-rpc--schedule-process-timer
           process (lambda () (setq fired t)))
          (let ((info (gethash process tramp-rpc--managed-processes)))
            (should (timerp (tramp-rpc-remote-process-delivery-timer info))))
          (tramp-rpc--cleanup-managed-processes vec nil)
          (let ((barrier nil))
            (run-at-time 0 nil (lambda () (setq barrier t)))
            (tramp-rpc-mock-test--wait-for
             (lambda () barrier) "cancelled timer barrier"))
          (should-not fired)
          (should-not (gethash process tramp-rpc--managed-processes)))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest tramp-rpc-mock-test-forget-managed-process-drops-delivery-state ()
  "Forgetting a relay releases queued output but keeps its exit status."
  (let* ((vec (tramp-dissect-file-name "/rpc:forget-state:/tmp/"))
         (process (start-process "tramp-rpc-forget-state" nil "cat"))
         (stderr-buffer (generate-new-buffer " *tramp-rpc-forget-stderr*"))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal)))
    (unwind-protect
        (let ((remote (tramp-rpc-mock-test--track-process
                       process :vec vec :pid 1 :exit-code 7
                       :stderr-buffer stderr-buffer
                       :pending-output (list (make-string 4096 ?x))
                       :pending-exit '(exit 7))))
          (tramp-rpc--forget-managed-process process)
          (should-not (gethash process tramp-rpc--managed-processes))
          (should-not (tramp-rpc-remote-process-pending-output remote))
          (should-not (tramp-rpc-remote-process-pending-exit remote))
          (should-not (tramp-rpc-remote-process-stderr-buffer remote))
          (should (= (process-exit-status process) 7)))
      (when (process-live-p process) (delete-process process))
      (when (buffer-live-p stderr-buffer) (kill-buffer stderr-buffer)))))

(ert-deftest tramp-rpc-mock-test-terminate-pty-processes-skips-direct-ssh ()
  "Remote PTY termination only targets RPC PTYs, not direct SSH PTYs.
Both flavors have PTY set; only RPC PTYs have a PID in the server's
registry."
  (let* ((vec (tramp-dissect-file-name "/rpc:terminate-pty:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-terminate-pty*"))
         (transport (start-process "tramp-rpc-terminate-transport"
                                   buffer "cat"))
         (connection (tramp-rpc--make-connection :process transport
                                                 :vec vec))
         (rpc-pty (make-pipe-process :name "tramp-rpc-terminate-rpc-pty"
                                     :noquery t))
         (direct-pty (make-pipe-process
                      :name "tramp-rpc-terminate-direct-pty" :noquery t))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         calls)
    (unwind-protect
        (progn
          (tramp-rpc-mock-test--track-process
           rpc-pty :vec vec :pid 12 :kind 'pty :connection connection)
          (tramp-rpc-mock-test--track-process
           direct-pty :vec vec :kind 'direct-ssh-pty
           :connection connection)
          (cl-letf (((symbol-function 'tramp-rpc--call)
                     (lambda (_vec method params &optional _connection)
                       (push (cons method (alist-get 'pid params)) calls)
                       '((ok . t)))))
            (tramp-rpc--terminate-managed-processes vec transport connection))
          (should (equal calls '(("process.kill_pty" . 12)))))
      (dolist (process (list transport rpc-pty direct-pty))
        (when (process-live-p process) (delete-process process)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest tramp-rpc-mock-test-async-output-notification-delivers-in-order ()
  "Two consecutive output notifications are queued and delivered in order."
  (let* ((vec (tramp-dissect-file-name "/rpc:async-output:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-async-output*"))
         (process (let ((process-connection-type nil))
                    (start-process "tramp-rpc-async-output" buffer "cat")))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (set-process-filter
           process
           (lambda (_process output)
             (with-current-buffer buffer
               (goto-char (point-max))
               (insert output))))
          (tramp-rpc-mock-test--track-process process :vec vec :pid 1 :stderr-buffer nil :pending-output nil :pending-exit nil :delivery-timer nil)
          ;; Queue two output notifications before timers run.  The second
          ;; must append, not replace, the first queued chunk.
          (tramp-rpc--queue-process-output process "chunk-a" nil nil)
          (tramp-rpc--queue-process-output process "chunk-b" nil nil)
          (let ((deadline (+ (float-time) 1.0)))
            (while (and (< (float-time) deadline)
                        (with-current-buffer buffer
                          (not (equal (buffer-string) "chunk-achunk-b"))))
              (accept-process-output nil 0.01)))
          (with-current-buffer buffer
            (should (equal (buffer-string) "chunk-achunk-b"))))
      (when (process-live-p process) (delete-process process))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest tramp-rpc-mock-test-direct-pty-normal-exit-calls-sentinel-once ()
  "Direct SSH PTY normal exits remove tracking and preserve the sentinel."
  (let* ((process (start-process "tramp-rpc-direct-pty-test" nil "cat"))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         (calls 0))
    (unwind-protect
        (progn
          (tramp-rpc-mock-test--remote-state process :user-sentinel
                       (lambda (_ _event) (cl-incf calls)))
          (tramp-rpc-mock-test--track-process process :kind 'direct-ssh-pty)
          (set-process-sentinel process #'tramp-rpc--direct-ssh-pty-sentinel)
          (delete-process process)
          (tramp-rpc-mock-test--wait-for
           (lambda () (and (not (gethash process tramp-rpc--managed-processes))
                           (= calls 1)))
           "direct PTY sentinel")
          (should-not (gethash process tramp-rpc--managed-processes))
          (should (= calls 1)))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest tramp-rpc-mock-test-direct-pty-replaced-sentinel-is-called-once ()
  "A sentinel set after a direct PTY starts runs once and keeps tracking."
  (let* ((process (start-process "tramp-rpc-direct-pty-replaced" nil "cat"))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         (calls 0)
         (sentinel (lambda (_process _event) (cl-incf calls))))
    (unwind-protect
        (progn
          (tramp-rpc-mock-test--track-process process :kind 'direct-ssh-pty)
          (tramp-rpc--install-own-sentinel
           process #'tramp-rpc--direct-ssh-pty-sentinel)
          (set-process-sentinel process sentinel)
          (should (eq (process-sentinel process) sentinel))
          (delete-process process)
          (tramp-rpc-mock-test--wait-for
           (lambda () (and (not (gethash process tramp-rpc--managed-processes))
                           (= calls 1)))
           "replacement direct PTY sentinel")
          (should (= calls 1)))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest tramp-rpc-mock-test-global-cleanup-uses-live-generations ()
  "Global cleanup sends remote termination before deleting each transport."
  (let* ((vec (tramp-dissect-file-name "/rpc:global-cleanup:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-global-cleanup*"))
         (connection (start-process "tramp-rpc-global-cleanup" buffer "cat"))
         (relay (start-process "tramp-rpc-global-relay" nil "cat"))
         (pty (make-pipe-process :name "tramp-rpc-global-pty" :noquery t))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         (tramp-rpc--process-write-queues (make-hash-table :test 'equal))
         calls)
    (unwind-protect
        (progn
          (puthash (tramp-rpc--connection-key vec)
                   (tramp-rpc--make-connection :process connection :buffer buffer :vec vec)
                   tramp-rpc--connections)
          (tramp-rpc-mock-test--track-process relay :vec vec :pid 7 :connection-process connection)
          (tramp-rpc-mock-test--track-process pty :vec vec :pid 8 :connection-process connection :kind 'pty)
          (cl-letf (((symbol-function 'tramp-rpc--call)
                     (lambda (_vec method _params &optional _connection)
                       (push method calls) nil))
                    ((symbol-function 'tramp-flush-directory-properties) #'ignore)
                    ((symbol-function 'tramp-flush-connection-properties) #'ignore)
                    ((symbol-function 'tramp-rpc--cleanup-controlmaster) #'ignore))
            (tramp-rpc-cleanup-all-connections))
          (should (member "process.kill" calls))
          (should (member "process.kill_pty" calls))
          (should-not (gethash (tramp-rpc--connection-key vec)
                               tramp-rpc--connections)))
      (dolist (process (list connection relay pty))
        (when (process-live-p process) (delete-process process)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest tramp-rpc-mock-test-connection-setup-preserves-unrelated-magit-caches ()
  "Starting one connection invalidates only that connection's Magit state."
  (let* ((vec-a (tramp-dissect-file-name "/rpc:cache-a:/tmp/"))
         (vec-b (tramp-dissect-file-name "/rpc:cache-b:/tmp/"))
         (key-a (cons (tramp-rpc--connection-key-string vec-a) "/repo-a/"))
         (key-b (cons (tramp-rpc--connection-key-string vec-b) "/repo-b/"))
         (ancestor-a (cons (tramp-rpc--connection-key-string vec-a) "/repo-a/"))
         (ancestor-b (cons (tramp-rpc--connection-key-string vec-b) "/repo-b/"))
         (buffer (generate-new-buffer " *tramp-rpc-cache-connection*"))
         (process (start-process "tramp-rpc-cache-connection" buffer "cat"))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (tramp-rpc-magit--process-caches (make-hash-table :test 'equal))
         (tramp-rpc-magit--ancestor-scan-caches (make-hash-table :test 'equal))
         (prefetch-b (tramp-make-tramp-file-name vec-b "/repo-b/"))
         (tramp-rpc-magit--prefetch-directories (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (puthash key-a 'cache-a tramp-rpc-magit--process-caches)
          (puthash key-b 'cache-b tramp-rpc-magit--process-caches)
          (puthash ancestor-a 'scan-a tramp-rpc-magit--ancestor-scan-caches)
          (puthash ancestor-b 'scan-b tramp-rpc-magit--ancestor-scan-caches)
          (puthash prefetch-b (float-time) tramp-rpc-magit--prefetch-directories)
          (cl-letf (((symbol-function 'tramp-rpc--clear-direnv-cache) #'ignore))
            (tramp-rpc--set-connection vec-a process buffer))
          (should (equal (tramp-rpc-connection-vec (tramp-rpc--get-connection vec-a))
                         vec-a))
          (should (equal (process-get process :tramp-rpc-vec) vec-a))
          (should-not (gethash key-a tramp-rpc-magit--process-caches))
          (should-not (gethash ancestor-a tramp-rpc-magit--ancestor-scan-caches))
          (should (eq (gethash key-b tramp-rpc-magit--process-caches) 'cache-b))
          (should (eq (gethash ancestor-b tramp-rpc-magit--ancestor-scan-caches)
                      'scan-b))
          (should (gethash prefetch-b tramp-rpc-magit--prefetch-directories)))
      (when (process-live-p process) (delete-process process))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest tramp-rpc-mock-test-cache-clearing-does-not-hit-replacement ()
  "An old transport death cannot clear replacement-generation Magit state."
  (let* ((vec (tramp-dissect-file-name "/rpc:cache-generation:/tmp/"))
         (buffer-a (generate-new-buffer " *tramp-rpc-cache-a*"))
         (buffer-b (generate-new-buffer " *tramp-rpc-cache-b*"))
         (process-a (start-process "tramp-rpc-cache-a" buffer-a "cat"))
         (process-b (start-process "tramp-rpc-cache-b" buffer-b "cat"))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (tramp-rpc-magit--process-caches (make-hash-table :test 'equal))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         (tramp-rpc--process-write-queues (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (process-put process-a :tramp-rpc-vec vec)
          (process-put process-b :tramp-rpc-vec vec)
          (puthash (tramp-rpc--connection-key vec)
                   (tramp-rpc--make-connection :process process-b :buffer buffer-b)
                   tramp-rpc--connections)
          (puthash 'replacement 'present tramp-rpc-magit--process-caches)
          (tramp-rpc--connection-transport-death process-a vec "stale")
          (should (equal (gethash 'replacement tramp-rpc-magit--process-caches)
                         'present)))
      (dolist (process (list process-a process-b))
        (when (process-live-p process) (delete-process process)))
      (dolist (buffer (list buffer-a buffer-b))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest tramp-rpc-mock-test-cleanup-callback-reconnect-preserves-new-caches ()
  "Cache clearing precedes a cleanup callback that reconnects and repopulates."
  (let* ((vec (tramp-dissect-file-name "/rpc:cache-callback:/tmp/"))
         (buffer-a (generate-new-buffer " *tramp-rpc-cache-callback-a*"))
         (buffer-b (generate-new-buffer " *tramp-rpc-cache-callback-b*"))
         (process-a (start-process "tramp-rpc-cache-callback-a" buffer-a "cat"))
         (process-b (start-process "tramp-rpc-cache-callback-b" buffer-b "cat"))
         (filename (tramp-make-tramp-file-name vec "/new"))
         (stat-key (cons filename nil))
         (conn-a (tramp-rpc--make-connection :process process-a :buffer buffer-a
                                             :vec vec))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         (tramp-rpc--process-write-queues (make-hash-table :test 'equal))
         (tramp-rpc--file-exists-cache (make-hash-table :test 'equal))
         (tramp-rpc--file-truename-cache (make-hash-table :test 'equal))
         (tramp-rpc--file-stat-cache (make-hash-table :test 'equal))
         (tramp-rpc-magit--process-caches (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (tramp-rpc--attach-connection conn-a)
          (puthash (tramp-rpc--connection-key vec) conn-a tramp-rpc--connections)
          (puthash 1
                   (lambda (_response)
                     (tramp-rpc--set-connection vec process-b buffer-b)
                     (puthash filename 'new tramp-rpc--file-exists-cache)
                     (puthash filename 'new tramp-rpc--file-truename-cache)
                     (puthash stat-key 'new tramp-rpc--file-stat-cache)
                     (puthash 'new 'present tramp-rpc-magit--process-caches))
                   (tramp-rpc-connection-async-callbacks conn-a))
          (cl-letf (((symbol-function 'tramp-flush-directory-properties) #'ignore))
            (tramp-rpc--connection-transport-death process-a vec "dead"))
          (should (eq process-b
                      (tramp-rpc-connection-process (tramp-rpc--get-connection vec))))
          (should (eq (gethash filename tramp-rpc--file-exists-cache) 'new))
          (should (eq (gethash filename tramp-rpc--file-truename-cache) 'new))
          (should (eq (gethash stat-key tramp-rpc--file-stat-cache) 'new))
          (should (eq (gethash 'new tramp-rpc-magit--process-caches) 'present)))
      (dolist (process (list process-a process-b))
        (when (process-live-p process) (delete-process process)))
      (dolist (buffer (list buffer-a buffer-b))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(defun tramp-rpc-mock-test--run-isolated (run-test test)
  "Run a selected mock TEST with no state shared with other mock tests."
  (if (and tramp-rpc-mock-test--isolate-tests
           (string-prefix-p "tramp-rpc-mock-test"
                            (symbol-name (ert-test-name test))))
      (let ((tramp-rpc-mock-test--network-guard t))
        (unwind-protect
            (progn
              (tramp-rpc-mock-test--reset-state)
              (funcall run-test test))
          (tramp-rpc-mock-test--reset-state)))
    (funcall run-test test)))

(advice-add 'ert-run-test :around #'tramp-rpc-mock-test--run-isolated)

(ert-deftest tramp-rpc-mock-test-network-guard-rejects-all-network-creation ()
  "Mock selectors fail immediately instead of opening network transports."
  (let ((tramp-rpc-mock-test--network-guard t))
    (should-error (open-network-stream "mock" nil "127.0.0.1" 1))
    (should-error (make-network-process :name "mock" :host "127.0.0.1" :service 1))
    (should-error (start-process "mock-ssh" nil "ssh" "host"))
    (should-error (make-process :name "mock-scp" :command '("scp" "x" "host:y")))
    (should-error (call-process "ssh" nil nil nil "host"))
    (should-error (process-file "scp" nil nil nil "x" "host:y"))
    (with-temp-buffer
      (should-error (call-process-region (point-min) (point-max)
                                         "ssh" nil nil "host")))
    ;; A remote SSH method is network-backed even when the requested command
    ;; itself is ordinary; a local command remains available to mock tests.
    (let ((default-directory "/ssh:mock:/tmp/"))
      (should-error (process-file "true" nil nil nil)))
    (should (= 0 (call-process "true" nil nil nil)))))

(ert-deftest tramp-rpc-mock-test-reset-state-cleans-file-notify-resources ()
  "State reset removes descriptors before clearing their tracking tables."
  (require 'filenotify)
  (let* ((tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq))
         (tramp-rpc--watch-leases (make-hash-table :test 'equal))
         (file-notify-descriptors (make-hash-table :test 'eq))
         (vec (tramp-dissect-file-name "/rpc:mock:/tmp/"))
         (watch-key (format "%s:/tmp/" (tramp-rpc--connection-key-string vec)))
         (descriptor (tramp-rpc--make-file-notify-descriptor
                      vec "/rpc:mock:/tmp/" "/tmp/"))
         stopped)
    (unwind-protect
        (progn
          (puthash descriptor (list :watch-key watch-key :directory "/rpc:mock:/tmp/")
                   tramp-rpc--file-notify-descriptors)
          (puthash watch-key
                   (tramp-rpc--make-watch-lease
                    :directory "/rpc:mock:/tmp/" :notify-count 1 :notify-owned t)
                   tramp-rpc--watch-leases)
          (puthash descriptor
                   (file-notify--watch-make
                    "/rpc:mock:/tmp/" nil
                    (lambda (event) (push event stopped)))
                   file-notify-descriptors)
          ;; On Emacs 31, removing a descriptor queues its stopped event through
          ;; `insert-special-event'.  Deliver it synchronously so the callback
          ;; runs inside this test's dynamically bound descriptor tables.
          (cl-letf (((symbol-function 'insert-special-event)
                     #'file-notify-handle-event))
            (tramp-rpc-mock-test--reset-state))
          (should-not (process-live-p descriptor))
          (should-not (gethash descriptor file-notify-descriptors))
          (should (= (length stopped) 1))
          (should (eq (nth 0 (car stopped)) descriptor))
          (should (eq (nth 1 (car stopped)) 'stopped))
          ;; Emacs 32 strips the trailing slash when delivering `stopped'.
          (should (equal (directory-file-name (nth 2 (car stopped)))
                         "/rpc:mock:/tmp")))
      (tramp-rpc--delete-file-notify-descriptor-process descriptor))))

(ert-deftest tramp-rpc-mock-test-guarded-run-rejects-empty-and-skipped-selections ()
  "A guarded run fails on unsupported Tramp, zero selections, and all skips."
  (let* ((directory (make-temp-file "tramp-rpc-guard-test-" t))
         (skipped (expand-file-name "skipped.el" directory))
         (unsupported (expand-file-name "unsupported" directory))
         (suite (expand-file-name "test/tramp-rpc-mock-tests.el"
                                  tramp-rpc-mock-test--project-root))
         (emacs (expand-file-name invocation-name invocation-directory))
         (dependencies
          (mapcan (lambda (library)
                    (list "-L" (file-name-directory (locate-library library))))
                  '("tramp" "msgpack"))))
    (unwind-protect
        (progn
          (with-temp-file skipped
            (insert "(dotimes (n 2)\n"
                    "  (eval `(ert-deftest ,(intern (format \"tramp-rpc-guard-skip-%d\" n)) ()\n"
                    "           (ert-skip \"simulated\"))))\n"))
          (make-directory (expand-file-name "lisp" unsupported) t)
          (with-temp-file (expand-file-name "lisp/tramp.el" unsupported)
            (insert "(defvar tramp-version \"0\")\n(provide 'tramp)\n"))
          (cl-labels
              ((run (selector &optional tramp-source)
                 (with-temp-buffer
                   (let ((process-environment
                          (cons (concat "TRAMP_SOURCE=" tramp-source)
                                process-environment)))
                     (list (apply #'call-process emacs nil t nil
                                  `("-Q" "--batch" ,@dependencies
                                    "-l" ,suite "-l" ,skipped "--eval"
                                    ,(format "(tramp-rpc-mock-test--run-guarded %S)"
                                             selector)))
                           (buffer-string))))))
            (pcase-let ((`(,status ,output) (run "^tramp-rpc-guard-skip-")))
              (should (/= status 0))
              (should (string-match-p
                       "ERT counts: selected=2 executed=0 skipped=2" output)))
            (pcase-let ((`(,status ,output) (run "^tramp-rpc-guard-no-such-test")))
              (should (/= status 0))
              (should (string-match-p "selected zero tests" output)))
            (pcase-let ((`(,status ,output)
                         (run "^tramp-rpc-guard-skip-" unsupported)))
              (should (/= status 0))
              (should (string-match-p
                       (regexp-quote
                        (format "require Tramp >= %s"
                                tramp-rpc-mock-test--minimum-tramp-version))
                       output)))))
      (delete-directory directory t))))

(ert-deftest tramp-rpc-mock-test-compatible-path-value-prefers-text ()
  "Paths encode as MessagePack binary preserving UTF-8 and raw non-UTF-8 bytes."
  (let ((text (tramp-rpc--path-to-bin "/tmp/project"))
        (binary (tramp-rpc--path-to-bin
                 (concat "/tmp/" (unibyte-string #xff)))))
    (should (msgpack-bin-p text))
    (should (equal (msgpack-bin-string text) "/tmp/project"))
    (should (msgpack-bin-p binary))
    (should (equal (msgpack-bin-string binary)
                   (concat "/tmp/" (unibyte-string #xff))))))

(ert-deftest tramp-rpc-mock-test-ancestor-scan-honors-cache-inhibition ()
  "Ancestor marker scans honor numeric and timestamp invalidation."
  (let* ((tramp-rpc-magit--ancestor-scan-caches
          (make-hash-table :test 'equal))
         (tramp-rpc-magit--prefetch-directories
          (make-hash-table :test 'equal))
         (tramp-rpc--cache-ttl 300)
         (vec (tramp-dissect-file-name "/rpc:mock:/repo/sub/"))
         (key (cons (tramp-rpc--connection-key-string vec) "/repo/sub/"))
         (scan '((".git" . "/repo"))))
    (dolist (inhibition (list 1 (current-time)))
      (clrhash tramp-rpc-magit--ancestor-scan-caches)
      (puthash key (cons (- (float-time) 2) scan)
               tramp-rpc-magit--ancestor-scan-caches)
      (let ((remote-file-name-inhibit-cache inhibition))
        (should (eq (tramp-rpc-magit--file-exists-p
                     "/rpc:mock:/repo/.git")
                    'not-cached))))))

(ert-deftest tramp-rpc-mock-test-prefetch-ancestor-cache-isolates-connections ()
  "A prefetch scan must not answer for another connection."
  (let* ((tramp-rpc-magit--ancestor-scan-caches
          (make-hash-table :test 'equal))
         (tramp-rpc-magit--prefetch-directories
          (make-hash-table :test 'equal))
         (tramp-rpc--cache-ttl 300)
         (key-a (tramp-rpc-magit--ancestor-scan-cache-key
                 "/rpc:host-a:/repo/sub/")))
    (puthash key-a (cons (float-time) '((".git" . "/repo")))
             tramp-rpc-magit--ancestor-scan-caches)
    ;; A registered prefetch directory exercises the connection scoping in
    ;; the prefetch fallback branch as well.
    (puthash "/rpc:host-a:/repo/" (float-time)
             tramp-rpc-magit--prefetch-directories)
    (should (eq (tramp-rpc-magit--file-exists-p "/rpc:host-a:/repo/.git")
                t))
    (should (eq (tramp-rpc-magit--file-exists-p "/rpc:host-b:/repo/.git")
                'not-cached))))

(ert-deftest tramp-rpc-mock-test-prefetch-directories-prunes-expired-entries ()
  "Expired repository registrations do not accumulate indefinitely."
  (let ((tramp-rpc-magit--prefetch-directories
         (make-hash-table :test 'equal))
        (tramp-rpc--cache-ttl 10))
    (puthash "/rpc:mock:/stale/" (- (float-time) 20)
             tramp-rpc-magit--prefetch-directories)
    (puthash "/rpc:mock:/fresh/" (float-time)
             tramp-rpc-magit--prefetch-directories)
    (tramp-rpc-magit--prune-prefetch-directories)
    (should-not (gethash "/rpc:mock:/stale/"
                         tramp-rpc-magit--prefetch-directories))
    (should (gethash "/rpc:mock:/fresh/"
                     tramp-rpc-magit--prefetch-directories))))

(ert-deftest tramp-rpc-mock-test-prefetch-scan-may-invalidate-prefetch-table ()
  "A synchronous ancestor scan runs after prefetch-table iteration."
  (let ((tramp-rpc-magit--ancestor-scan-caches
         (make-hash-table :test 'equal))
        (tramp-rpc-magit--prefetch-directories
         (make-hash-table :test 'equal))
        (tramp-rpc--cache-ttl 300))
    (puthash "/rpc:mock:/repo/" (float-time)
             tramp-rpc-magit--prefetch-directories)
    (cl-letf (((symbol-function
                'tramp-rpc-magit--ancestor-scan-for-directory)
               (lambda (_directory)
                 ;; Model fs.events invalidation dispatched by the RPC filter.
                 (clrhash tramp-rpc-magit--prefetch-directories)
                 '((".git" . "/repo")))))
      (should (eq (tramp-rpc-magit--file-exists-p "/rpc:mock:/repo/.git") t))
      (should (= (hash-table-count
                  tramp-rpc-magit--prefetch-directories)
                 0)))))

(ert-deftest tramp-rpc-mock-test-ancestor-scan-parent-falls-through ()
  "Closest-only ancestor scan must not cache false negatives above the hit."
  (let ((scan '((".editorconfig" . "/repo/sub"))))
    (should (eq (tramp-rpc-magit--file-exists-in-ancestor-scan
                 "/ssh:mock:/repo/sub/.editorconfig" scan)
                t))
    ;; The closest hit proves that deeper descendants before /repo/sub do not
    ;; contain this marker.
    (should-not (tramp-rpc-magit--file-exists-in-ancestor-scan
                 "/ssh:mock:/repo/sub/nested/.editorconfig" scan))
    ;; It does not prove anything about ancestors above /repo/sub.  A parent
    ;; lookup must fall back to a real stat so a parent marker is not hidden by
    ;; the child marker cached from the closest-only scan.
    (should (eq (tramp-rpc-magit--file-exists-in-ancestor-scan
                 "/ssh:mock:/repo/.editorconfig" scan)
                'not-cached))))

(ert-deftest tramp-rpc-mock-test-ancestor-scan-compares-raw-path-bytes ()
  "Ancestor marker hits preserve non-UTF-8 localname bytes."
  (let* ((directory (concat "/repo/" (unibyte-string 255)))
         (filename (concat "/ssh:mock:" directory "/.git"))
         (scan (list (cons ".git" directory))))
    (should (eq (tramp-rpc-magit--file-exists-in-ancestor-scan filename scan)
                t))))

(defmacro tramp-rpc-mock-test--with-git-process-cache (&rest body)
  "Run BODY with an isolated Magit process cache."
  (declare (indent 0) (debug t))
  `(let* ((default-directory "/ssh:mock:/repo/")
          (vec (tramp-dissect-file-name default-directory))
          (cache (make-hash-table :test 'equal))
          (tramp-rpc-magit--process-caches (make-hash-table :test 'equal))
          (process-environment (default-toplevel-value 'process-environment)))
     (cl-letf (((symbol-function 'tramp-rpc--connection-key)
                (lambda (_vec) '("rpc" nil "mock" nil))))
       (puthash (tramp-rpc-magit--get-cache-key vec default-directory)
                (list :time (float-time) :cache cache)
                tramp-rpc-magit--process-caches)
       ,@body)))

(ert-deftest tramp-rpc-mock-test-magit-status-memo-before-snapshot ()
  "Before the snapshot exists, a status command reuses read-only git results."
  (let ((default-directory "/ssh:mock:/repo/")
        (tramp-rpc-magit--process-caches (make-hash-table :test 'equal))
        (tramp-rpc-magit--allow-process-cache t)
        (tramp-rpc-magit--status-memo (make-hash-table :test 'equal))
        (process-environment (default-toplevel-value 'process-environment)))
    (cl-letf (((symbol-function 'tramp-rpc--connection-key)
               (lambda (_vec) '("rpc" nil "mock" nil))))
      (should-not (tramp-rpc-magit--process-cache-lookup
                   "git" '("rev-parse" "--show-toplevel")))
      (tramp-rpc-magit--process-cache-store
       "git" '("rev-parse" "--show-toplevel") 0 "/repo\n")
      (should (equal (tramp-rpc-magit--process-cache-lookup
                      "git" '("rev-parse" "--show-toplevel"))
                     '(0 . "/repo\n")))
      ;; Another directory has its own answers.
      (let ((default-directory "/ssh:mock:/repo/sub/"))
        (should-not (tramp-rpc-magit--process-cache-lookup
                     "git" '("rev-parse" "--show-toplevel"))))
      ;; A command that may change the repository forgets everything.
      (tramp-rpc-magit--process-cache-store
       "git" '("update-index" "--refresh") 1 "")
      (should-not (tramp-rpc-magit--process-cache-lookup
                   "git" '("rev-parse" "--show-toplevel")))
      ;; Mutating commands must neither be cached nor keep a stale memo.
      (dolist (cmd '(("add" "foo")
                     ("commit" "-m" "msg")
                     ("switch" "main")
                     ("config" "edit")
                     ("config" "user.name" "Alice")
                     ("config" "--add" "k" "v")
                     ("config" "--unset" "user.name")
                     ("symbolic-ref" "-d" "HEAD")
                     ("symbolic-ref" "HEAD" "refs/heads/main")
                     ("remote" "add" "upstream" "https://example.invalid/repo")
                     ("remote" "set-url" "origin" "https://example.invalid/repo")
                     ("reflog" "expire" "--all")
                     ("reflog" "write" "HEAD" "a" "b" "msg")
                     ("diff" "--output=/tmp/patch")
                     ("diff" "--output" "/tmp/patch")
                     ("log" "--output=/tmp/patch")))
        (tramp-rpc-magit--process-cache-store
         "git" '("rev-parse" "--show-toplevel") 0 "/repo\n")
        (tramp-rpc-magit--process-cache-store "git" cmd 0 "")
        (should-not (tramp-rpc-magit--process-cache-lookup "git" cmd))
        (should-not (tramp-rpc-magit--process-cache-lookup
                     "git" '("rev-parse" "--show-toplevel"))))
      ;; Read-only config/symbolic-ref/remote/reflog forms remain cacheable.
      (dolist (cmd '(("config" "user.name")
                     ("config" "--bool" "--default" "false" "core.bare")
                     ("config" "--list" "-z")
                     ("config" "--get" "remote.origin.url")
                     ("symbolic-ref" "--short" "HEAD")
                     ("remote")
                     ("remote" "get-url" "origin")
                     ("reflog" "--format=%gd" "refs/stash")))
        (tramp-rpc-magit--process-cache-store "git" cmd 0 "ok\n")
        (should (equal (tramp-rpc-magit--process-cache-lookup "git" cmd)
                       '(0 . "ok\n"))))
      ;; Through `tramp-rpc-handle-process-file' with a non-cacheable
      ;; destination (as `magit-call-git' uses), read-only commands keep the
      ;; status memo while mutating commands clear it.
      (cl-letf (((symbol-function 'tramp-rpc--process-environment) #'ignore)
                ((symbol-function 'tramp-rpc--decode-output)
                 (lambda (output) output))
                ((symbol-function 'tramp-rpc--call)
                 (lambda (&rest _)
                   '((exit_code . 0) (stdout . "") (stderr . "")))))
        (with-temp-buffer
          (tramp-rpc-magit--process-cache-store
           "git" '("rev-parse" "--show-toplevel") 0 "/repo\n")
          (should (= 0 (tramp-rpc-handle-process-file
                        "git" nil t nil "rev-parse" "--show-toplevel")))
          (should (equal (tramp-rpc-magit--process-cache-lookup
                          "git" '("rev-parse" "--show-toplevel"))
                         '(0 . "/repo\n")))
          (should (= 0 (tramp-rpc-handle-process-file
                        "git" nil t nil "add" "foo")))
          (should-not (tramp-rpc-magit--process-cache-lookup
                       "git" '("rev-parse" "--show-toplevel")))
          (tramp-rpc-magit--process-cache-store
           "git" '("rev-parse" "--show-toplevel") 0 "/repo\n")
          (let ((process-environment
                 (cons "GIT_INDEX_FILE=/tmp/other-index" process-environment)))
            (should (= 0 (tramp-rpc-handle-process-file
                          "git" nil nil nil "add" "foo"))))
          (should-not (tramp-rpc-magit--process-cache-lookup
                       "git" '("rev-parse" "--show-toplevel"))))))))

(ert-deftest tramp-rpc-mock-test-magit-prefetched-commands-are-cacheable ()
  "Every git command queued by Magit prefetch passes the read-only allowlist."
  (let ((entries (tramp-rpc-magit--prefetch-git-commands "/repo")))
    (seq-doseq (entry entries)
      (when (equal (alist-get 'cmd entry) "git")
        (let* ((args (append (alist-get 'args entry) nil))
               (core-args (tramp-rpc-magit--strip-git-prefix-args args)))
          (should (tramp-rpc-magit--git-cacheable-args-p core-args)))))))

(ert-deftest tramp-rpc-mock-test-git-process-cache-skips-admission-failures ()
  "Transient parallel admission failures are not stored as git results."
  (tramp-rpc-mock-test--with-git-process-cache
    (let* ((cmd-key (tramp-rpc-magit--process-cache-key "status"))
           (results `(((key . ,cmd-key)
                       (result . ((exit_code . -1)
                                  (stdout . "")
                                  (stderr . "Parallel child admission timed out")
                                  (not_admitted . t)))))))
      (tramp-rpc-magit--store-command-results
       vec default-directory results)
      (should-not (gethash cmd-key cache)))))

(ert-deftest tramp-rpc-mock-test-run-parallel-decode-does-not-intern-keys ()
  "Decoding and storing `commands.run_parallel' results does not intern keys."
  (tramp-rpc-mock-test--with-git-process-cache
    (let* ((remote-path (format "/tmp/uninterned-%s" (random 1000000000)))
           (unique-key (concat "state_file:" remote-path))
           (tramp-rpc--file-exists-cache (make-hash-table :test 'equal))
           (encoded (msgpack-encode
                     `((id . 1)
                       (result . [((key . ,unique-key)
                                   (result . ((exit_code . 0)
                                              (stdout . ""))))])))))
      (should-not (intern-soft unique-key))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert encoded)
        (let* ((decoded (tramp-rpc-protocol-decode-response
                         (current-buffer) (point-min) (point-max)))
               (entries (plist-get decoded :result)))
          (tramp-rpc-magit--store-command-results vec default-directory entries)
          (should (eq (tramp-rpc--cache-get
                       tramp-rpc--file-exists-cache
                       (tramp-rpc--file-cache-key
                        vec (tramp-rpc-magit--remote-path vec remote-path)))
                      t))))
      (should-not (intern-soft unique-key)))))

(ert-deftest tramp-rpc-mock-test-git-process-cache-requires-opt-in ()
  "Prefetched git output is ignored outside Magit's cache window."
  (tramp-rpc-mock-test--with-git-process-cache
    (puthash (tramp-rpc-magit--process-cache-key "status" "--porcelain")
             '(0 . "cached") cache)
    (let ((tramp-rpc-magit--allow-process-cache nil))
      (should-not (tramp-rpc-magit--process-cache-lookup
                   "git" '("status" "--porcelain"))))))

(ert-deftest tramp-rpc-mock-test-git-process-cache-strips-safe-prefixes ()
  "Cache lookup ignores Magit's cache-neutral git prefixes."
  (tramp-rpc-mock-test--with-git-process-cache
    (puthash (tramp-rpc-magit--process-cache-key "status" "--porcelain")
             '(0 . "cached") cache)
    (let ((tramp-rpc-magit--allow-process-cache t))
      (should (equal (tramp-rpc-magit--process-cache-lookup
                      "git" '("--no-pager" "--literal-pathspecs"
                              "-c" "core.preloadIndex=true"
                              "status" "--porcelain"))
                     '(0 . "cached"))))))

(ert-deftest tramp-rpc-mock-test-git-process-cache-rejects-semantic-prefixes ()
  "Cache lookup misses when git prefixes change repository semantics."
  (tramp-rpc-mock-test--with-git-process-cache
    (puthash (tramp-rpc-magit--process-cache-key "status") '(0 . "cached") cache)
    (let ((tramp-rpc-magit--allow-process-cache t))
      (should-not (tramp-rpc-magit--process-cache-lookup
                   "git" '("-C" "/tmp" "status")))
      (should-not (tramp-rpc-magit--process-cache-lookup
                   "git" '("--glob-pathspecs" "status")))
      (should-not (tramp-rpc-magit--process-cache-lookup
                   "git" '("-c" "status.relativePaths=false" "status"))))))

(ert-deftest tramp-rpc-mock-test-git-process-cache-rejects-git-env ()
  "Cache lookup misses when dynamic GIT_* environment differs."
  (tramp-rpc-mock-test--with-git-process-cache
    (puthash (tramp-rpc-magit--process-cache-key "status") '(0 . "cached") cache)
    (let ((tramp-rpc-magit--allow-process-cache t)
          (process-environment (cons "GIT_INDEX_FILE=/tmp/other-index"
                                     process-environment)))
      (should-not (tramp-rpc-magit--process-cache-lookup "git" '("status"))))))

(ert-deftest tramp-rpc-mock-test-git-process-cache-does-not-store-mutators ()
  "Mutating git commands are never stored in the process cache."
  (tramp-rpc-mock-test--with-git-process-cache
    (let ((tramp-rpc-magit--allow-process-cache t))
      (tramp-rpc-magit--process-cache-store
       "git" '("update-index" "--refresh") 0 "")
      (should-not (gethash (tramp-rpc-magit--process-cache-key
                            "update-index" "--refresh")
                           cache)))))

(ert-deftest tramp-rpc-mock-test-magit-prefetch-after-stale-update-index ()
  "`update-index --refresh' exiting 1 (stale files) still builds the snapshot."
  (dolist (exit-code '(0 1 128))
    (let ((default-directory "/rpc:user@host:/repo/")
          (tramp-rpc-magit--allow-process-cache t)
          (prefetched nil))
      (cl-letf (((symbol-function 'tramp-rpc--process-environment)
                 #'ignore)
                ((symbol-function 'tramp-rpc-magit--process-cache-lookup)
                 #'ignore)
                ((symbol-function 'tramp-rpc--decode-output)
                 (lambda (output) output))
                ((symbol-function 'tramp-rpc--call)
                 (lambda (&rest _)
                   `((exit_code . ,exit-code) (stdout . "") (stderr . ""))))
                ((symbol-function 'tramp-rpc-magit--clear-status-cache-for-connection)
                 #'ignore)
                ((symbol-function 'tramp-rpc-magit--prefetch)
                 (lambda (directory) (setq prefetched directory))))
        (should (= exit-code
                   (tramp-rpc-handle-process-file
                    "git" nil nil nil "update-index" "--refresh")))
        (should (equal prefetched
                       (and (< exit-code 2) default-directory)))))))

(ert-deftest tramp-rpc-mock-test-git-process-cache-does-not-reuse-subdir ()
  "A repo-root process cache is not reused for a different cwd."
  (tramp-rpc-mock-test--with-git-process-cache
    (puthash (tramp-rpc-magit--process-cache-key "status") '(0 . "cached") cache)
    (let ((default-directory "/ssh:mock:/repo/sub/")
          (tramp-rpc-magit--allow-process-cache t))
      (should-not (tramp-rpc-magit--process-cache-lookup "git" '("status"))))))

(ert-deftest tramp-rpc-mock-test-file-regular-p-uses-stat ()
  "`file-regular-p' uses one following file.stat."
  (let (calls)
    (cl-letf (((symbol-function 'tramp-rpc--call-file-stat)
               (lambda (_vec localname &optional lstat)
                 (push (list localname lstat) calls)
                 '((type . "file"))))
              ((symbol-function 'tramp-handle-file-regular-p)
               (lambda (_filename) (ert-fail "generic handler called"))))
      (should (tramp-rpc-handle-file-regular-p "/rpc:mock:/tmp/file"))
      (should (equal (nreverse calls) '(("/tmp/file" nil)))))))

(ert-deftest tramp-rpc-mock-test-rename-preflight-preserves-destination-error ()
  "A destination stat error must not be reported as an existing file."
  (cl-letf (((symbol-function 'tramp-rpc--call-batch)
             (lambda (_vec _requests)
               (list '((type . "file"))
                     '(:error -32002 :message "Permission denied"
                       :data ((os_errno . 13))))))
            ((symbol-function 'tramp-rpc--call)
             (lambda (&rest _)
               (ert-fail "rename RPC must not run after failed preflight"))))
    (should-error
     (tramp-rpc--rename-file-same-remote
      "/rpc:mock:/source" "/rpc:mock:/destination" nil)
     :type 'permission-denied)))

(ert-deftest tramp-rpc-mock-test-connection-cache-clear-clears-ancestor-scans ()
  "Connection cache clearing drops only that connection's ancestor scans."
  (let* ((vec (tramp-dissect-file-name "/ssh:mock:/repo/"))
         (other-vec (tramp-dissect-file-name "/ssh:other:/repo/"))
         (key (cons (tramp-rpc--connection-key-string vec) "/repo/"))
         (other-key (cons (tramp-rpc--connection-key-string other-vec) "/repo/"))
         (directory (tramp-make-tramp-file-name vec "/repo/"))
         (other-directory (tramp-make-tramp-file-name other-vec "/repo/"))
         (tramp-rpc-magit--ancestor-scan-caches (make-hash-table :test 'equal))
         (tramp-rpc-magit--prefetch-directories (make-hash-table :test 'equal)))
    (puthash key '((".git" . "/repo"))
             tramp-rpc-magit--ancestor-scan-caches)
    (puthash other-key '((".git" . "/repo"))
             tramp-rpc-magit--ancestor-scan-caches)
    (puthash directory (float-time) tramp-rpc-magit--prefetch-directories)
    (puthash other-directory (float-time) tramp-rpc-magit--prefetch-directories)
    (cl-letf (((symbol-function 'tramp-flush-directory-properties) #'ignore))
      (tramp-rpc--clear-file-caches-for-connection vec))
    (should-not (gethash key tramp-rpc-magit--ancestor-scan-caches))
    (should (gethash other-key tramp-rpc-magit--ancestor-scan-caches))
    (should-not (gethash directory tramp-rpc-magit--prefetch-directories))
    (should (gethash other-directory tramp-rpc-magit--prefetch-directories))))

(ert-deftest tramp-rpc-mock-test-subtree-invalidation-flushes-tramp-properties ()
  "Subtree invalidation flushes descendant TRAMP file properties."
  (let* ((child "/ssh:mock:/repo/child")
         (tramp-rpc--file-exists-cache (make-hash-table :test 'equal))
         (tramp-rpc--file-truename-cache (make-hash-table :test 'equal))
         (tramp-rpc--file-stat-cache (make-hash-table :test 'equal))
         flushed)
    (puthash child (cons (float-time) t) tramp-rpc--file-exists-cache)
    (puthash (cons child nil) (cons (float-time) '((type . "file")))
             tramp-rpc--file-stat-cache)
    (cl-letf (((symbol-function 'tramp-flush-file-properties)
               (lambda (_vec localname) (push (list 'file localname) flushed)))
              ((symbol-function 'tramp-flush-directory-properties)
               (lambda (_vec localname) (push (list 'directory localname) flushed))))
      (tramp-rpc--invalidate-cache-for-subtree "/ssh:mock:/repo/"))
    (should-not (gethash child tramp-rpc--file-exists-cache))
    (should-not (gethash (cons child nil) tramp-rpc--file-stat-cache))
    (should (member '(file "/repo/child") flushed))
    (should (member '(directory "/repo/child") flushed))))

(ert-deftest tramp-rpc-mock-test-magit-status-setup-clears-requested-directory ()
  "`magit-status-setup-buffer' clears metadata for its DIRECTORY argument."
  (let ((default-directory "/ssh:other:/else/")
        (tramp-rpc-magit-disable-remote-diff-tab-width-detection nil)
        cleared side-effects)
    (cl-letf (((symbol-function 'tramp-rpc-magit--clear-caches-for-directory)
               (lambda (directory) (push directory cleared))))
      (tramp-rpc-magit--status-setup-buffer
       (lambda (_directory)
         (setq side-effects process-file-side-effects)
         'ok)
       "/ssh:mock:/repo"))
    (should (equal cleared '("/ssh:mock:/repo")))
    (should-not side-effects)))

(ert-deftest tramp-rpc-mock-test-magit-status-refresh-suppresses-side-effects ()
  "Magit status refresh preserves caches only within its dynamic scope."
  (let ((default-directory "/ssh:mock:/repo/")
        (process-file-side-effects t)
        (tramp-rpc-magit--status-setup-prefetch-active t)
        (tramp-rpc-magit-disable-remote-diff-tab-width-detection nil)
        captured)
    (tramp-rpc-magit--status-refresh-buffer
     (lambda ()
       (setq captured process-file-side-effects)
       'ok)
     nil)
    (should-not captured)
    (should process-file-side-effects)))

(ert-deftest tramp-rpc-mock-test-magit-section-show-suppresses-side-effects ()
  "Lazy section expansion preserves caches only within its dynamic scope."
  (let ((process-file-side-effects t)
        (tramp-rpc-magit-disable-remote-diff-tab-width-detection nil)
        prefetch-side-effects body-side-effects)
    (cl-letf (((symbol-function 'tramp-rpc-magit--maybe-prefetch-for-section)
               (lambda (_section)
                 (setq prefetch-side-effects process-file-side-effects))))
      (tramp-rpc-magit--section-show-advice
       (lambda (_section)
         (setq body-side-effects process-file-side-effects)
         'ok)
       'section))
    (should-not prefetch-side-effects)
    (should-not body-side-effects)
    (should process-file-side-effects)))

(ert-deftest tramp-rpc-mock-test-magit-cache-file-truename-accepts-bin-result ()
  "Magit metadata prefetch accepts bin file.truename results."
  (let ((tramp-rpc--file-truename-cache (make-hash-table :test 'equal))
        (vec (tramp-dissect-file-name "/rpc:mock:/repo/")))
    (cl-letf (((symbol-function 'tramp-rpc--decode-string)
               #'tramp-rpc-mock-test--bytes-string))
      (tramp-rpc-magit--cache-file-truename
       vec "/repo" (msgpack-bin-make "/home/arthur/src/doom")))
    (should (equal (tramp-rpc--cache-get
                    tramp-rpc--file-truename-cache "/rpc:mock:/repo")
                   "/rpc:mock:/home/arthur/src/doom"))))

(ert-deftest tramp-rpc-mock-test-magit-metadata-prefetch-bounds-batches ()
  "Large Magit metadata prefetches stay within the server batch limit."
  (let ((vec (tramp-dissect-file-name "/rpc:mock:/repo/"))
        (files (cl-loop for i below 40
                        collect (format "/repo/file-%02d" i)))
        batch-sizes
        (send-calls 0))
    (cl-letf (((symbol-function 'tramp-rpc--ensure-connection) (lambda (_vec) 'generation))
              ((symbol-function 'tramp-rpc--send-requests)
               (lambda (_vec requests _connection)
                 (cl-incf send-calls)
                 (dolist (req requests)
                   (should (equal (car req) "batch"))
                   (push (length (alist-get 'requests (cdr req))) batch-sizes))
                 (number-sequence 1 (length requests))))
              ((symbol-function 'tramp-rpc--receive-responses)
               (lambda (_vec ids _timeout _connection)
                 (cl-mapcar
                  (lambda (id size)
                    (cons id `(:id ,id
                               :result ((results . ,(make-list size '((error . ((code . -1) (message . "mock"))))))))))
                  ids (reverse batch-sizes)))))
      (tramp-rpc-magit--prefetch-file-metadata vec files))
    ;; Forty same-directory files produce two per-file requests plus one
    ;; shared directory stat: 81 requests, split at the server's 64-entry cap
    ;; and pipelined in a single round-trip.
    (should (= send-calls 1))
    (should (equal (nreverse batch-sizes) '(64 17)))))

(defun tramp-rpc-mock-test--sudo-helper-available-p ()
  "Return non-nil when the sudo path helpers needed by this test are available."
  (and (require 'tramp-cmds nil t)
       (fboundp 'tramp-file-name-with-sudo)))

(ert-deftest tramp-rpc-mock-test-file-notify-descriptor-monitor-name ()
  "File notification descriptors expose library and monitor names for tests."
  (let* ((vec (tramp-dissect-file-name "/rpc:mock:/tmp/"))
         descriptor)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--system-info)
                   (lambda (_vec) '((os . "linux") (watcher . "inotify")))))
          (setq descriptor
                (tramp-rpc--make-file-notify-descriptor
                 vec "/rpc:mock:/tmp/" "/tmp/"))
          (should (string-equal (process-name descriptor) "tramp-rpc"))
          (should (eq (tramp-get-connection-property
                       descriptor "file-monitor" nil)
                      'TrampRPCinotify)))
      (when descriptor
        (tramp-rpc--delete-file-notify-descriptor-process descriptor)))))

(ert-deftest tramp-rpc-mock-test-file-notify-symlink-requests-nofollow-watch ()
  "File notification watches on symlinks request nofollow_if_symlink server watches."
  (require 'filenotify)
  (let* ((tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq))
         (tramp-rpc--watch-leases (make-hash-table :test 'equal))
         (directory "/rpc:mock:/tmp/link")
         (vec (tramp-dissect-file-name directory))
         (watch-key (format "%s:%s" (tramp-rpc--connection-key-string vec)
                            "/tmp/link"))
         calls
         descriptor)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--system-info)
                   (lambda (_vec) '((os . "linux") (watcher . "inotify"))))
                  ((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method params)
                     (push (list method params) calls)
                     (if (equal method "watch.add")
                         '((path . "/tmp/link") (is_symlink . t) (nofollow . t))
                       '((removed . t))))))
          (setq descriptor
                (tramp-rpc-handle-file-notify-add-watch
                 directory '(change attribute-change) #'ignore))
          (let ((lease (gethash watch-key tramp-rpc--watch-leases)))
            (should lease)
            (should-not (tramp-rpc-watch-lease-notify-synthetic lease))
            (should (tramp-rpc-watch-lease-notify-owned lease))
            (should (tramp-rpc-watch-lease-notify-nofollow lease))
            (should (string= (tramp-rpc-watch-lease-notify-canonical-directory lease)
                             "/rpc:mock:/tmp/link")))
          (let ((watch-add (car (last calls))))
            (should (equal (car watch-add) "watch.add"))
            (should (eq (alist-get 'nofollow_if_symlink (cadr watch-add)) t))
            (should (eq (alist-get 'recursive (cadr watch-add))
                        :msgpack-false)))
          (tramp-rpc-handle-file-notify-rm-watch descriptor)
          (setq descriptor nil)
          (should (equal (caar calls) "watch.remove"))
          (should (eq (alist-get 'nofollow (cadar calls)) t)))
      (when descriptor
        (remhash descriptor tramp-rpc--file-notify-descriptors)
        (tramp-rpc--delete-file-notify-descriptor-process descriptor)))))

(defmacro tramp-rpc-mock-test--with-watch-stub (spec &rest body)
  "Run BODY with `watch.add' answered by REPLY, running NESTED once inside it.
SPEC is (REPLY NESTED CALLS): NESTED, when non-nil, is a function called
during the first `watch.add', as a second caller would; CALLS collects
the methods called."
  (declare (indent 1))
  `(let ((tramp-rpc--watch-leases (make-hash-table :test 'equal))
         (nested ,(nth 1 spec)))
     (cl-letf (((symbol-function 'tramp-rpc--call)
                (lambda (_vec method _params &optional _conn)
                  (push method ,(nth 2 spec))
                  (when (equal method "watch.add")
                    (when-let* ((f nested))
                      (setq nested nil)
                      (funcall f))
                    ,(nth 0 spec)))))
       ,@body)))

(ert-deftest tramp-rpc-mock-test-watch-registrations-during-wait-merge ()
  "Explicit and file-notify registrations racing one `watch.add' merge."
  (let* ((directory "/rpc:mock:/tmp/raced")
         (vec (tramp-dissect-file-name directory))
         (key (tramp-rpc--watch-key vec "/tmp/raced"))
         calls)
    ;; A file-notify owner registers while the explicit call waits.
    (tramp-rpc-mock-test--with-watch-stub
        ('((path . "/tmp/raced"))
         (lambda () (tramp-rpc--watch-acquire-notify vec directory "/tmp/raced"))
         calls)
      (tramp-rpc-watch-directory directory t)
      (let ((lease (gethash key tramp-rpc--watch-leases)))
        (should (tramp-rpc-watch-lease-explicit-p lease))
        (should (tramp-rpc-watch-lease-recursive-p lease))
        (should (= (tramp-rpc-watch-lease-notify-count lease) 1))))
    ;; An explicit owner registers while the file-notify call waits.
    (tramp-rpc-mock-test--with-watch-stub
        ('((path . "/tmp/raced"))
         (lambda () (tramp-rpc-watch-directory directory t))
         calls)
      (tramp-rpc--watch-acquire-notify vec directory "/tmp/raced")
      (let ((lease (gethash key tramp-rpc--watch-leases)))
        (should (tramp-rpc-watch-lease-explicit-p lease))
        (should (tramp-rpc-watch-lease-recursive-p lease))
        (should (= (tramp-rpc-watch-lease-notify-count lease) 1))
        (should (tramp-rpc-watch-lease-notify-owned lease))))
    ;; Two file-notify owners: a shared follow watch is not removed.
    (setq calls nil)
    (tramp-rpc-mock-test--with-watch-stub
        ('((path . "/tmp/raced"))
         (lambda () (tramp-rpc--watch-acquire-notify vec directory "/tmp/raced"))
         calls)
      (tramp-rpc--watch-acquire-notify vec directory "/tmp/raced")
      (should (= (tramp-rpc-watch-lease-notify-count
                  (gethash key tramp-rpc--watch-leases))
                 2))
      (should-not (member "watch.remove" calls)))))

(ert-deftest tramp-rpc-mock-test-explicit-watch-updates-symlink-flag ()
  "A `watch.add' reply that reports `is_symlink' replaces the recorded flag."
  (let* ((directory "/rpc:mock:/tmp/was-link")
         (vec (tramp-dissect-file-name directory))
         (key (tramp-rpc--watch-key vec "/tmp/was-link"))
         (reply '((path . "/tmp/was-link") (is_symlink . t)))
         calls)
    (tramp-rpc-mock-test--with-watch-stub (reply nil calls)
      (tramp-rpc-watch-directory directory)
      (should (tramp-rpc-watch-lease-is-symlink (gethash key tramp-rpc--watch-leases)))
      ;; The link was replaced by a directory.
      (setq reply '((path . "/tmp/was-link") (is_symlink . :msgpack-false)))
      (tramp-rpc-watch-directory directory)
      (should-not (tramp-rpc-watch-lease-is-symlink
                   (gethash key tramp-rpc--watch-leases)))
      ;; A reply without the field keeps the recorded flag.
      (setf (tramp-rpc-watch-lease-is-symlink (gethash key tramp-rpc--watch-leases)) t)
      (setq reply '((path . "/tmp/was-link")))
      (tramp-rpc-watch-directory directory)
      (should (tramp-rpc-watch-lease-is-symlink (gethash key tramp-rpc--watch-leases))))))

(ert-deftest tramp-rpc-mock-test-file-notify-symlink-falls-back-to-synthetic ()
  "Symlink file notification watches stay synthetic without server support."
  (require 'filenotify)
  (let* ((tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq))
         (tramp-rpc--watch-leases (make-hash-table :test 'equal))
         (directory "/rpc:mock:/tmp/link")
         (vec (tramp-dissect-file-name directory))
         (watch-key (format "%s:%s" (tramp-rpc--connection-key-string vec)
                            "/tmp/link"))
         calls
         descriptor)
    (unwind-protect
        (cl-letf (((symbol-function 'file-symlink-p)
                   (lambda (_filename) "/tmp/real"))
                  ((symbol-function 'tramp-rpc--system-info)
                   (lambda (_vec) '((os . "linux") (watcher . "inotify"))))
                  ((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method _params)
                     (push method calls)
                     (signal 'remote-file-error '("nofollow unsupported")))))
          (setq descriptor
                (tramp-rpc-handle-file-notify-add-watch
                 directory '(change attribute-change) #'ignore))
          (let ((lease (gethash watch-key tramp-rpc--watch-leases)))
            (should lease)
            (should (tramp-rpc-watch-lease-notify-synthetic lease))
            (should-not (tramp-rpc-watch-lease-notify-owned lease))
            (should-not (tramp-rpc-watch-lease-canonical-directory lease)))
          (should (equal calls '("watch.add")))
          (tramp-rpc-handle-file-notify-rm-watch descriptor)
          (setq descriptor nil)
          (should (equal calls '("watch.add"))))
      (when descriptor
        (remhash descriptor tramp-rpc--file-notify-descriptors)
        (tramp-rpc--delete-file-notify-descriptor-process descriptor)))))

(ert-deftest tramp-rpc-mock-test-synthetic-symlink-descriptor-ignores-explicit-target ()
  "A synthetic symlink descriptor does not match an explicit watch's target."
  (require 'filenotify)
  (let* ((tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq))
         (tramp-rpc--watch-leases (make-hash-table :test 'equal))
         (directory "/rpc:mock:/tmp/link")
         descriptor)
    (unwind-protect
        (cl-letf (((symbol-function 'file-symlink-p)
                   (lambda (_filename) "/tmp/real"))
                  ((symbol-function 'tramp-rpc--system-info)
                   (lambda (_vec) '((os . "linux") (watcher . "inotify"))))
                  ((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method params &optional _conn)
                     (when (equal method "watch.add")
                       (if (alist-get 'nofollow_if_symlink params)
                           (signal 'remote-file-error '("nofollow unsupported"))
                         '((path . "/tmp/real") (is_symlink . t)))))))
          (setq descriptor
                (tramp-rpc-handle-file-notify-add-watch
                 directory '(change) #'ignore))
          ;; An explicit watch on the same link follows it to /tmp/real.
          (tramp-rpc-watch-directory directory)
          (let ((data (gethash descriptor tramp-rpc--file-notify-descriptors)))
            (should-not (tramp-rpc--file-notify-path-matches-p
                         data "/rpc:mock:/tmp/real/child"))
            (should (tramp-rpc--file-notify-path-matches-p
                     data "/rpc:mock:/tmp/link/child"))))
      (when descriptor
        (remhash descriptor tramp-rpc--file-notify-descriptors)
        (tramp-rpc--delete-file-notify-descriptor-process descriptor)))))

(ert-deftest tramp-rpc-mock-test-file-notify-expected-events-skip-only-cache-work ()
  "Expected events still dispatch; any other event keeps its full effect."
  (let* ((vec (tramp-dissect-file-name "/rpc:mock:/tmp/"))
         (proc (make-process :name "tramp-rpc-fs-events-test"
                             :buffer nil
                             :command '("cat")
                             :connection-type 'pipe
                             :noquery t))
         (status-clears 0)
         (cleared-paths nil)
         (invalidations nil)
         (dispatches nil)
         (tramp-rpc--expected-fs-events
          (list (cons "other-connection" ".")
                (cons (tramp-rpc--connection-key-string vec)
                      tramp-rpc-magit--git-index-event-regexp))))
    (unwind-protect
        (progn
          (process-put proc :tramp-rpc-vec vec)
          (puthash (tramp-rpc--connection-key vec) (tramp-rpc--make-connection :process proc)
                   tramp-rpc--connections)
          (cl-letf (((symbol-function 'tramp-rpc-magit--clear-status-cache-for-paths)
                     (lambda (_vec paths) (cl-incf status-clears) (push paths cleared-paths)))
                    ((symbol-function 'tramp-rpc--invalidate-cache-for-path)
                     (lambda (path) (push path invalidations)))
                    ((symbol-function 'tramp-rpc--file-notify-dispatch)
                     (lambda (action path &optional _path1 _cookie)
                       (push (list action path) dispatches))))
            ;; Only index churn: dispatched, but no cache or status work.
            (tramp-rpc--handle-notification
             proc "fs.events"
             '((events . (((action . "renamed")
                            (path . "/tmp/repo/.git/index.lock")
                            (path1 . "/tmp/repo/.git/index"))))))
            (should (= status-clears 0))
            (should-not invalidations)
            (should (equal dispatches
                           '(("renamed" "/rpc:mock:/tmp/repo/.git/index.lock"))))
            ;; Another path in the same batch still invalidates.
            (tramp-rpc--handle-notification
             proc "fs.events"
             '((events . (((action . "changed")
                            (path . "/tmp/repo/.git/index"))
                           ((action . "changed")
                            (path . "/tmp/repo/file"))))))
            (should (= status-clears 1))
            ;; Status caches only learn about the unexpected path.
            (should (equal cleared-paths '(("/rpc:mock:/tmp/repo/file"))))
            (should (equal invalidations '("/rpc:mock:/tmp/repo/file")))
            (should (= (length dispatches) 3))))
      (when (process-live-p proc)
        (delete-process proc)))))

(ert-deftest tramp-rpc-mock-test-fs-event-deletes-sweep-each-cache-once ()
  "One event batch drops every deleted subtree with one sweep per cache."
  (let* ((vec (tramp-dissect-file-name "/rpc:mock:/tmp/"))
         (proc (make-process :name "tramp-rpc-fs-delete-sweep"
                             :buffer nil :command '("cat")
                             :connection-type 'pipe :noquery t))
         (tramp-rpc--file-exists-cache (make-hash-table :test 'equal))
         (tramp-rpc--file-truename-cache (make-hash-table :test 'equal))
         (tramp-rpc--file-stat-cache (make-hash-table :test 'equal))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (tramp-rpc--expected-fs-events nil)
         (orig-remove-if (symbol-function 'tramp-rpc--hash-remove-if))
         (sweeps 0)
         dispatches)
    (unwind-protect
        (progn
          (process-put proc :tramp-rpc-vec vec)
          (puthash (tramp-rpc--connection-key vec)
                   (tramp-rpc--make-connection :process proc)
                   tramp-rpc--connections)
          (dotimes (i 20)
            (tramp-rpc--cache-put tramp-rpc--file-exists-cache
                                  (format "/rpc:mock:/tmp/gone%d/child" i) t))
          (tramp-rpc--cache-put tramp-rpc--file-exists-cache
                                "/rpc:mock:/tmp/kept/child" t)
          (cl-letf (((symbol-function 'tramp-rpc--hash-remove-if)
                     (lambda (&rest args)
                       (when (memq (nth 1 args)
                                   (list tramp-rpc--file-exists-cache
                                         tramp-rpc--file-truename-cache
                                         tramp-rpc--file-stat-cache))
                         (cl-incf sweeps))
                       (apply orig-remove-if args)))
                    ((symbol-function 'tramp-rpc--file-notify-dispatch)
                     (lambda (action path &optional _path1 _cookie)
                       (push (list action path) dispatches))))
            (tramp-rpc--handle-notification
             proc "fs.events"
             `((events . ,(cl-loop for i below 20
                                   collect `((action . "deleted")
                                             (path . ,(format "/tmp/gone%d" i))))))))
          ;; Three caches, each scanned once for all twenty deletions.
          (should (= sweeps 3))
          (dotimes (i 20)
            (should (eq (tramp-rpc--cache-lookup
                         tramp-rpc--file-exists-cache
                         (format "/rpc:mock:/tmp/gone%d/child" i))
                        'not-cached)))
          (should (eq (tramp-rpc--cache-lookup tramp-rpc--file-exists-cache
                                               "/rpc:mock:/tmp/kept/child")
                      t))
          (should (equal (car (last dispatches))
                         '("deleted" "/rpc:mock:/tmp/gone0")))
          (should (= (length dispatches) 20)))
      (when (process-live-p proc)
        (delete-process proc)))))

(ert-deftest tramp-rpc-mock-test-magit-status-cache-cleared-by-repository ()
  "Status caches are cleared only for repositories containing a change."
  (let* ((tramp-rpc-magit--process-caches (make-hash-table :test 'equal))
         (vec (tramp-dissect-file-name "/rpc:mock:/"))
         (other (tramp-dissect-file-name "/rpc:other:/")))
    (cl-flet ((snapshot (vec directory toplevel gitdir)
                (let ((cache (make-hash-table :test 'equal)))
                  (when toplevel
                    (puthash (tramp-rpc-magit--process-cache-key
                              "rev-parse" "--show-toplevel")
                             (cons 0 (concat toplevel "\n")) cache)
                    (puthash (tramp-rpc-magit--process-cache-key
                              "rev-parse" "--git-dir")
                             (cons 0 (concat gitdir "\n")) cache))
                  (tramp-rpc-magit--set-process-cache
                   vec (tramp-make-tramp-file-name vec directory) cache)))
              (cached-p (vec directory)
                (gethash (tramp-rpc-magit--get-cache-key
                          vec (tramp-make-tramp-file-name vec directory))
                         tramp-rpc-magit--process-caches)))
      (snapshot vec "/a/" "/a" ".git")
      (snapshot vec "/a/sub/" "/a" "/a/.git")
      (snapshot vec "/main/" "/main" ".git")
      (snapshot vec "/linked/" "/linked" "/main/.git/worktrees/linked")
      (snapshot vec "/unknown/" nil nil)
      (snapshot other "/a/" "/a" ".git")
      (tramp-rpc-magit--clear-status-cache-for-paths
       vec '("/rpc:mock:/a/file" "/rpc:mock:/main/.git/refs/heads/x"))
      ;; The changed worktree, including its subdirectory snapshot.
      (should-not (cached-p vec "/a/"))
      (should-not (cached-p vec "/a/sub/"))
      ;; A linked worktree shares the changed refs of its main repository.
      (should-not (cached-p vec "/main/"))
      (should-not (cached-p vec "/linked/"))
      ;; A snapshot without its repository location is conservatively cleared.
      (should-not (cached-p vec "/unknown/"))
      (should (cached-p other "/a/"))
      (snapshot vec "/a/" "/a" ".git")
      (tramp-rpc-magit--clear-status-cache-for-paths
       vec '("/rpc:mock:/elsewhere/file"))
      (should (cached-p vec "/a/"))
      ;; Unknown changes clear the whole connection.
      (tramp-rpc-magit--clear-status-cache-for-paths vec nil)
      (should-not (cached-p vec "/a/"))
      (should (cached-p other "/a/")))))

(ert-deftest tramp-rpc-mock-test-file-notify-unexpected-events-invalidate-caches ()
  "Unexpected fs.events clear status/cache state and dispatch notifications."
  (let* ((vec (tramp-dissect-file-name "/rpc:mock:/tmp/"))
         (proc (make-process :name "tramp-rpc-fs-events-unsuppressed-test"
                             :buffer nil
                             :command '("cat")
                             :connection-type 'pipe
                             :noquery t))
         (status-clears 0)
         (cleared-paths nil)
         (invalidations nil)
         (connection-clears nil)
         (dispatches nil)
         (rescans nil))
    (unwind-protect
        (progn
          (process-put proc :tramp-rpc-vec vec)
          (puthash (tramp-rpc--connection-key vec) (tramp-rpc--make-connection :process proc)
                   tramp-rpc--connections)
          (cl-letf (((symbol-function 'tramp-rpc-magit--clear-status-cache-for-paths)
                     (lambda (_vec paths) (cl-incf status-clears) (push paths cleared-paths)))
                    ((symbol-function 'tramp-rpc--invalidate-cache-for-path)
                     (lambda (path) (push path invalidations)))
                    ((symbol-function 'tramp-rpc--clear-file-caches-for-connection)
                     (lambda (clear-vec) (push clear-vec connection-clears)))
                    ((symbol-function 'tramp-rpc--file-notify-dispatch)
                     (lambda (action path &optional path1 cookie)
                       (push (list action path path1 cookie) dispatches)))
                    ((symbol-function 'tramp-rpc--file-notify-dispatch-rescan)
                     (lambda (rescan-process) (push rescan-process rescans))))
            (tramp-rpc--handle-notification
             proc "fs.events"
             '((events . (((action . "changed")
                            (path . "/tmp/changed"))
                           ((action . "renamed")
                            (path . "/tmp/old")
                            (path1 . "/tmp/new"))
                           ((action . "rescan"))))))
            (should (= status-clears 1))
            ;; The batch contains a rescan, so the changed paths are unknown.
            (should (equal cleared-paths '(nil)))
            (should (member "/rpc:mock:/tmp/changed" invalidations))
            (should (member "/rpc:mock:/tmp/old" invalidations))
            (should (member "/rpc:mock:/tmp/new" invalidations))
            (should (equal connection-clears (list vec)))
            (should (equal rescans (list proc)))
            (should (equal (nreverse dispatches)
                           '(("changed" "/rpc:mock:/tmp/changed" nil nil)
                             ("renamed" "/rpc:mock:/tmp/old" "/rpc:mock:/tmp/new" nil))))))
      (when (process-live-p proc)
        (delete-process proc)))))

(ert-deftest tramp-rpc-mock-test-file-notify-rescan-dispatches-live-generation-only ()
  "Rescan events target only selected live descriptors on their generation."
  (let* ((connection (make-pipe-process :name "tramp-rpc-rescan-connection"
                                        :noquery t))
         (other (make-pipe-process :name "tramp-rpc-rescan-other" :noquery t))
         (descriptor-change
          (make-pipe-process :name "tramp-rpc-rescan-change" :noquery t))
         (descriptor-attribute
          (make-pipe-process :name "tramp-rpc-rescan-attribute" :noquery t))
         (descriptor-other
          (make-pipe-process :name "tramp-rpc-rescan-other-descriptor" :noquery t))
         (descriptor-dead
          (make-pipe-process :name "tramp-rpc-rescan-dead" :noquery t))
         (directory "/rpc:mock:/repo/")
         (tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq))
         events)
    (unwind-protect
        (progn
          (dolist (entry `((,descriptor-change (change) ,connection)
                           (,descriptor-attribute (attribute-change) ,connection)
                           (,descriptor-other (change) ,other)
                           (,descriptor-dead (change) ,connection)))
            (puthash (nth 0 entry)
                     (list :directory directory :flags (nth 1 entry)
                           :connection-process (nth 2 entry))
                     tramp-rpc--file-notify-descriptors))
          (delete-process descriptor-dead)
          ;; Exercise the real descriptor routing and event construction.  Only
          ;; capture the final special-event insertion boundary.
          (cl-letf (((symbol-function 'insert-special-event)
                     (lambda (event) (push event events))))
            (tramp-rpc--file-notify-dispatch-rescan connection))
          (should (= (length events) 2))
          (should
           (equal
            (sort
             (mapcar (lambda (event)
                       (let ((data (nth 1 event)))
                         (list (process-name (nth 0 data))
                               (nth 1 data) (nth 2 data))))
                     events)
             (lambda (left right) (string< (car left) (car right))))
            '(("tramp-rpc-rescan-attribute" (attribute-changed) ".")
              ("tramp-rpc-rescan-change" (changed) ".")))))
      (dolist (process (list connection other descriptor-change
                             descriptor-attribute descriptor-other descriptor-dead))
        (when (process-live-p process) (delete-process process))))))

(ert-deftest tramp-rpc-mock-test-retired-process-fs-events-are-ignored ()
  "Notifications from a replaced transport cannot invalidate current state."
  (let* ((vec (tramp-dissect-file-name "/rpc:retired-events:/tmp/"))
         (retired (make-pipe-process :name "tramp-rpc-retired-events" :noquery t))
         (current (make-pipe-process :name "tramp-rpc-current-events" :noquery t))
         (status-clears 0)
         (cleared-paths nil)
         (invalidations nil)
         (dispatches nil))
    (unwind-protect
        (progn
          (process-put retired :tramp-rpc-vec vec)
          (puthash (tramp-rpc--connection-key vec) (tramp-rpc--make-connection :process current)
                   tramp-rpc--connections)
          (cl-letf (((symbol-function 'tramp-rpc-magit--clear-status-cache-for-paths)
                     (lambda (_vec paths) (cl-incf status-clears) (push paths cleared-paths)))
                    ((symbol-function 'tramp-rpc--invalidate-cache-for-path)
                     (lambda (path) (push path invalidations)))
                    ((symbol-function 'tramp-rpc--file-notify-dispatch)
                     (lambda (&rest args) (push args dispatches))))
            (tramp-rpc--handle-notification
             retired "fs.events"
             '((events . (((action . "changed")
                            (path . "/tmp/stale"))))))
            (should (= status-clears 0))
            (should-not invalidations)
            (should-not dispatches)))
      (dolist (process (list retired current))
        (when (process-live-p process) (delete-process process))))))

(ert-deftest tramp-rpc-mock-test-fs-events-and-mutations-preserve-other-magit-connections ()
  "A connection's fs event and mutation do not evict another connection's caches."
  (let* ((vec-a (tramp-dissect-file-name "/rpc:cache-a:/repo-a/"))
         (vec-b (tramp-dissect-file-name "/rpc:cache-b:/repo-b/"))
         (connection-a (tramp-rpc--connection-key-string vec-a))
         (connection-b (tramp-rpc--connection-key-string vec-b))
         (process-key-a (cons connection-a "/repo-a/"))
         (process-key-b (cons connection-b "/repo-b/"))
         (ancestor-key-a (cons connection-a "/repo-a/"))
         (ancestor-key-b (cons connection-b "/repo-b/"))
         (proc (make-process :name "tramp-rpc-fs-events-isolation-test"
                             :buffer nil
                             :command '("cat")
                             :connection-type 'pipe
                             :noquery t))
         (tramp-rpc-magit--process-caches (make-hash-table :test 'equal))
         (tramp-rpc-magit--ancestor-scan-caches (make-hash-table :test 'equal))
         (tramp-rpc-magit--prefetch-directories (make-hash-table :test 'equal))
         (tramp-rpc--file-exists-cache (make-hash-table :test 'equal))
         (tramp-rpc--file-truename-cache (make-hash-table :test 'equal))
         (tramp-rpc--file-stat-cache (make-hash-table :test 'equal))
         (tramp-rpc--watch-leases (make-hash-table :test 'equal))
         (tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq)))
    (unwind-protect
        (progn
          (puthash process-key-a 'process-a tramp-rpc-magit--process-caches)
          (puthash process-key-b 'process-b tramp-rpc-magit--process-caches)
          (puthash ancestor-key-a 'ancestor-a tramp-rpc-magit--ancestor-scan-caches)
          (puthash ancestor-key-b 'ancestor-b tramp-rpc-magit--ancestor-scan-caches)
          (puthash "/rpc:cache-a:/repo-a/" (float-time)
                   tramp-rpc-magit--prefetch-directories)
          (puthash "/rpc:cache-b:/repo-b/" (float-time)
                   tramp-rpc-magit--prefetch-directories)
          (process-put proc :tramp-rpc-vec vec-a)
          (puthash (tramp-rpc--connection-key vec-a) (tramp-rpc--make-connection :process proc)
                   tramp-rpc--connections)
          (cl-letf (((symbol-function 'tramp-message) #'ignore)
                    ((symbol-function 'tramp-rpc--file-notify-dispatch) #'ignore)
                    ((symbol-function 'tramp-flush-file-properties) #'ignore)
                    ((symbol-function 'tramp-flush-directory-properties) #'ignore))
            (tramp-rpc--handle-notification
             proc "fs.events"
             '((events . (((action . "changed") (path . "/repo-a/file"))))))
            (should-not (gethash process-key-a tramp-rpc-magit--process-caches))
            (should-not (gethash ancestor-key-a tramp-rpc-magit--ancestor-scan-caches))
            (should (eq (gethash process-key-b tramp-rpc-magit--process-caches)
                        'process-b))
            (should (eq (gethash ancestor-key-b tramp-rpc-magit--ancestor-scan-caches)
                        'ancestor-b))
            (should-not (gethash "/rpc:cache-a:/repo-a/"
                                 tramp-rpc-magit--prefetch-directories))
            (should (gethash "/rpc:cache-b:/repo-b/"
                             tramp-rpc-magit--prefetch-directories))

            ;; Ordinary mutation invalidation uses the same connection scope.
            (puthash ancestor-key-a 'ancestor-a tramp-rpc-magit--ancestor-scan-caches)
            (tramp-rpc--invalidate-cache-for-path "/rpc:cache-a:/repo-a/file")
            (should-not (gethash ancestor-key-a tramp-rpc-magit--ancestor-scan-caches))
            (should (eq (gethash ancestor-key-b tramp-rpc-magit--ancestor-scan-caches)
                        'ancestor-b))))
      (when (process-live-p proc)
        (delete-process proc)))))

(ert-deftest tramp-rpc-mock-test-file-notify-canonical-event-invalidates-original-watch-spelling ()
  "Canonical fs.events paths also invalidate equivalent original watch paths."
  (let* ((tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq))
         (tramp-rpc--watch-leases (make-hash-table :test 'equal))
         (vec (tramp-dissect-file-name "/rpc:mock:/tmp/"))
         (proc (make-process :name "tramp-rpc-fs-events-canonical-test"
                             :buffer nil
                             :command '("cat")
                             :connection-type 'pipe
                             :noquery t))
         (watch-key (format "%s:%s" (tramp-rpc--connection-key-string vec) "/tmp/link/"))
         (descriptor (tramp-rpc--make-file-notify-descriptor
                      vec "/rpc:mock:/tmp/link/" "/tmp/link/"))
         (invalidations nil))
    (unwind-protect
        (progn
          (process-put proc :tramp-rpc-vec vec)
          (puthash (tramp-rpc--connection-key vec) (tramp-rpc--make-connection :process proc)
                   tramp-rpc--connections)
          (puthash descriptor
                   (list :watch-key watch-key
                         :directory "/rpc:mock:/tmp/link/"
                         :canonical-directory "/rpc:mock:/tmp/real/"
                         :flags '(change))
                   tramp-rpc--file-notify-descriptors)
          (puthash watch-key
                   (tramp-rpc--make-watch-lease
                    :directory "/rpc:mock:/tmp/link/"
                    :canonical-directory "/rpc:mock:/tmp/real/"
                    :notify-canonical-directory "/rpc:mock:/tmp/real/"
                    :notify-count 1
                    :notify-owned t)
                   tramp-rpc--watch-leases)
          (cl-letf (((symbol-function 'tramp-rpc-magit--clear-status-cache-for-paths)
                     #'ignore)
                    ((symbol-function 'tramp-rpc--invalidate-cache-for-path)
                     (lambda (path) (push path invalidations)))
                    ((symbol-function 'tramp-rpc--file-notify-dispatch) #'ignore))
            (tramp-rpc--handle-notification
             proc "fs.events"
             '((events . (((action . "changed")
                            (path . "/tmp/real/changed"))))))
            (should (member "/rpc:mock:/tmp/real/changed" invalidations))
            (should (member "/rpc:mock:/tmp/link/changed" invalidations))))
      (when (process-live-p proc)
        (delete-process proc))
      (tramp-rpc--delete-file-notify-descriptor-process descriptor))))

(ert-deftest tramp-rpc-mock-test-file-notify-watch-directory-canonical-event-invalidates-original-spelling ()
  "Explicit watch canonical fs.events paths invalidate original watched paths."
  (let* ((tramp-rpc--watch-leases (make-hash-table :test 'equal))
         (vec (tramp-dissect-file-name "/rpc:mock:/tmp/"))
         (proc (make-process :name "tramp-rpc-watch-canonical-test"
                             :buffer nil
                             :command '("cat")
                             :connection-type 'pipe
                             :noquery t))
         (directory "/rpc:mock:/tmp/link/")
         (watch-key (format "%s:%s" (tramp-rpc--connection-key-string vec)
                            "/tmp/link/"))
         (invalidations nil))
    (unwind-protect
        (progn
          (process-put proc :tramp-rpc-vec vec)
          (puthash (tramp-rpc--connection-key vec) (tramp-rpc--make-connection :process proc)
                   tramp-rpc--connections)
          (cl-letf (((symbol-function 'tramp-rpc--call)
                     (lambda (_vec method _params)
                       (when (equal method "watch.add")
                         '((path . "/tmp/real/")))))
                    ((symbol-function 'tramp-rpc-magit--clear-status-cache-for-paths)
                     #'ignore)
                    ((symbol-function 'tramp-rpc--invalidate-cache-for-path)
                     (lambda (path) (push path invalidations)))
                    ((symbol-function 'tramp-rpc--file-notify-dispatch) #'ignore))
            (tramp-rpc-watch-directory directory t)
            (should (equal (tramp-rpc-watch-lease-canonical-directory
                            (gethash watch-key tramp-rpc--watch-leases))
                           "/rpc:mock:/tmp/real/"))
            (tramp-rpc--handle-notification
             proc "fs.events"
             '((events . (((action . "changed")
                            (path . "/tmp/real/sub/file"))))))
            (should (member "/rpc:mock:/tmp/real/sub/file" invalidations))
            (should (member "/rpc:mock:/tmp/link/sub/file" invalidations))))
      (when (process-live-p proc)
        (delete-process proc)))))

(ert-deftest tramp-rpc-mock-test-watch-directory-canonical-aliases-share-server-watch ()
  "Explicit watches with the same canonical path do not remove each other."
  (let* ((tramp-rpc--watch-leases (make-hash-table :test 'equal))
         (link-directory "/rpc:mock:/tmp/link/")
         (real-directory "/rpc:mock:/tmp/real/")
         (calls nil))
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (_vec method params)
                 (push (list method params) calls)
                 (when (equal method "watch.add")
                   '((path . "/tmp/real/"))))))
      (tramp-rpc-watch-directory link-directory t)
      (tramp-rpc-watch-directory real-directory t)
      (setq calls nil)
      (tramp-rpc-unwatch-directory link-directory)
      (should (equal (mapcar #'car (nreverse (copy-sequence calls))) nil))
      (tramp-rpc-unwatch-directory real-directory)
      (should (equal (mapcar #'car (nreverse (copy-sequence calls)))
                     '("watch.remove"))))))

(ert-deftest tramp-rpc-mock-test-file-notify-canonical-aliases-share-server-watch ()
  "File notification watches with the same canonical path are refcounted."
  (require 'filenotify)
  (let* ((tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq))
         (tramp-rpc--watch-leases (make-hash-table :test 'equal))
         (link-directory "/rpc:mock:/tmp/link/")
         (real-directory "/rpc:mock:/tmp/real/")
         (calls nil)
         link-descriptor
         real-descriptor)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method params)
                     (push (list method params) calls)
                     (when (equal method "watch.add")
                       '((path . "/tmp/real/")))))
                  ((symbol-function 'tramp-rpc-handle-file-directory-p)
                   #'always))
          (setq link-descriptor
                (file-notify-add-watch link-directory '(change) #'ignore))
          (setq real-descriptor
                (file-notify-add-watch real-directory '(change) #'ignore))
          (setq calls nil)
          (file-notify-rm-watch link-descriptor)
          (should (equal (mapcar #'car (nreverse (copy-sequence calls))) nil))
          (should (file-notify-valid-p real-descriptor))
          (file-notify-rm-watch real-descriptor)
          (should (equal (mapcar #'car (nreverse (copy-sequence calls)))
                         '("watch.remove"))))
      (when (and link-descriptor (boundp 'file-notify-descriptors))
        (remhash link-descriptor file-notify-descriptors))
      (when (and real-descriptor (boundp 'file-notify-descriptors))
        (remhash real-descriptor file-notify-descriptors)))))

(ert-deftest tramp-rpc-mock-test-file-notify-cleanup-for-connection ()
  "Per-connection cleanup removes TRAMP-RPC and global file-notify descriptors."
  (require 'filenotify)
  (let* ((tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq))
         (tramp-rpc--watch-leases (make-hash-table :test 'equal))
         (vec (tramp-dissect-file-name "/rpc:mock:/tmp/"))
         (other-vec (tramp-dissect-file-name "/rpc:other:/tmp/"))
         (watch-key (format "%s:%s" (tramp-rpc--connection-key-string vec) "/tmp/"))
         (other-key (format "%s:%s" (tramp-rpc--connection-key-string other-vec) "/tmp/"))
         (descriptor (tramp-rpc--make-file-notify-descriptor
                      vec "/rpc:mock:/tmp/" "/tmp/"))
         (other-descriptor (tramp-rpc--make-file-notify-descriptor
                            other-vec "/rpc:other:/tmp/" "/tmp/"))
         (stopped-events nil)
         (other-stopped-events nil))
    (unwind-protect
        (progn
          (puthash descriptor (list :watch-key watch-key :directory "/rpc:mock:/tmp/")
                   tramp-rpc--file-notify-descriptors)
          (puthash other-descriptor (list :watch-key other-key :directory "/rpc:other:/tmp/")
                   tramp-rpc--file-notify-descriptors)
          (puthash watch-key
                   (tramp-rpc--make-watch-lease
                    :directory "/rpc:mock:/tmp/" :notify-count 1 :notify-owned t)
                   tramp-rpc--watch-leases)
          (puthash other-key
                   (tramp-rpc--make-watch-lease
                    :directory "/rpc:other:/tmp/" :notify-count 1 :notify-owned t)
                   tramp-rpc--watch-leases)
          (puthash descriptor
                   (file-notify--watch-make
                    "/rpc:mock:/tmp/" nil
                    (lambda (event) (push event stopped-events)))
                   file-notify-descriptors)
          (puthash other-descriptor
                   (file-notify--watch-make
                    "/rpc:other:/tmp/" nil
                    (lambda (event) (push event other-stopped-events)))
                   file-notify-descriptors)
          ;; Keep stopped-event delivery within the test's dynamic bindings;
          ;; the real event loop dispatches queued special events later.
          (cl-letf (((symbol-function 'insert-special-event)
                     #'file-notify-handle-event))
            (tramp-rpc--cleanup-file-notify-for-connection vec))
          (should-not (gethash descriptor tramp-rpc--file-notify-descriptors))
          (should-not (gethash watch-key tramp-rpc--watch-leases))
          (should-not (gethash descriptor file-notify-descriptors))
          (should-not (tramp-rpc-handle-file-notify-valid-p descriptor))
          (should-not (process-live-p descriptor))
          (should (= (length stopped-events) 1))
          (should (eq (nth 0 (car stopped-events)) descriptor))
          (should (eq (nth 1 (car stopped-events)) 'stopped))
          ;; Emacs 32 strips the trailing slash when delivering `stopped'.
          (should (equal (directory-file-name (nth 2 (car stopped-events)))
                         "/rpc:mock:/tmp"))
          (should-not other-stopped-events)
          (should (gethash other-descriptor tramp-rpc--file-notify-descriptors))
          (should (gethash other-key tramp-rpc--watch-leases))
          (should (process-live-p other-descriptor))
          (should (gethash other-descriptor file-notify-descriptors)))
      (remhash descriptor file-notify-descriptors)
      (remhash other-descriptor file-notify-descriptors)
      (tramp-rpc--delete-file-notify-descriptor-process descriptor)
      (tramp-rpc--delete-file-notify-descriptor-process other-descriptor))))

(ert-deftest tramp-rpc-mock-test-file-notify-failed-registration-does-not-leak ()
  "A rejected server watch leaves neither a descriptor nor watch state."
  (let ((tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq))
        (tramp-rpc--watch-leases (make-hash-table :test 'equal))
        (before (process-list)))
    (unwind-protect
        (cl-letf (((symbol-function 'file-symlink-p) #'ignore)
                  ((symbol-function 'tramp-rpc--system-info)
                   (lambda (_) '((os . "linux"))))
                  ((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method _params)
                     (should (equal method "watch.add"))
                     (signal 'remote-file-error '("Watch registration failed")))))
          (should-error
           (tramp-rpc-handle-file-notify-add-watch
            "/rpc:mock:/missing/" '(change) #'ignore)
           :type 'remote-file-error)
          (should-not (cl-set-difference (process-list) before))
          (should (zerop (hash-table-count tramp-rpc--file-notify-descriptors)))
          (should (zerop (hash-table-count tramp-rpc--watch-leases))))
      (dolist (process (cl-set-difference (process-list) before))
        (tramp-rpc--delete-file-notify-descriptor-process process)))))

(ert-deftest tramp-rpc-mock-test-file-notify-descriptor-creation-failure-keeps-counts ()
  "Failed local setup neither acquires a watch nor increments a shared one."
  (dolist (shared '(nil t))
    (let* ((tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq))
           (tramp-rpc--watch-leases (make-hash-table :test 'equal))
           (directory "/rpc:mock:/tmp/watch/")
           (before (process-list))
           calls descriptor)
      (unwind-protect
          (cl-letf (((symbol-function 'file-symlink-p) #'ignore)
                    ((symbol-function 'tramp-rpc--system-info)
                     (lambda (_) '((os . "linux"))))
                    ((symbol-function 'tramp-rpc--call)
                     (lambda (_vec method _params)
                       (push method calls)
                       '((path . "/tmp/watch/")))))
            (when shared
              (setq descriptor
                    (tramp-rpc-handle-file-notify-add-watch
                     directory '(change) #'ignore)))
            (let ((counts (mapcar #'tramp-rpc-watch-lease-notify-count
                                  (hash-table-values tramp-rpc--watch-leases)))
                  (saved-calls (copy-sequence calls)))
              (cl-letf (((symbol-function 'make-pipe-process)
                         (lambda (&rest _) (error "Descriptor creation failed"))))
                (should-error
                 (tramp-rpc-handle-file-notify-add-watch
                  directory '(change) #'ignore)))
              (should (equal calls saved-calls))
              (should (equal counts
                             (mapcar #'tramp-rpc-watch-lease-notify-count
                                     (hash-table-values tramp-rpc--watch-leases))))
              (should (= (hash-table-count tramp-rpc--file-notify-descriptors)
                         (if shared 1 0))))
            (when descriptor
              (tramp-rpc-handle-file-notify-rm-watch descriptor))
            (should (zerop (hash-table-count tramp-rpc--watch-leases)))
            (should (equal (nreverse calls)
                           (and shared '("watch.add" "watch.remove"))))
            (should-not (cl-set-difference (process-list) before)))
        (dolist (process (cl-set-difference (process-list) before))
          (tramp-rpc--delete-file-notify-descriptor-process process))))))

(ert-deftest tramp-rpc-mock-test-file-notify-descriptor-initialization-unwinds ()
  "Errors and quits after process creation close the partial descriptor."
  (dolist (failure '(error quit))
    (let ((tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq))
          (tramp-rpc--watch-leases (make-hash-table :test 'equal))
          (before (process-list)))
      (unwind-protect
          (cl-letf (((symbol-function 'file-symlink-p) #'ignore)
                    ((symbol-function 'tramp-rpc--system-info)
                     (lambda (_) '((os . "linux"))))
                    ((symbol-function 'tramp-set-connection-property)
                     (lambda (&rest _)
                       (signal failure '("Descriptor initialization failed"))))
                    ((symbol-function 'tramp-rpc--call)
                     (lambda (&rest _)
                       (ert-fail "Watch must not be acquired before local setup"))))
            (should
             (eq failure
                 (condition-case err
                     (tramp-rpc-handle-file-notify-add-watch
                      "/rpc:mock:/tmp/watch/" '(change) #'ignore)
                   ((error quit) (car err)))))
            (should-not (cl-set-difference (process-list) before))
            (should (zerop (hash-table-count tramp-rpc--file-notify-descriptors)))
            (should (zerop (hash-table-count tramp-rpc--watch-leases))))
        (dolist (process (cl-set-difference (process-list) before))
          (tramp-rpc--delete-file-notify-descriptor-process process))))))

(ert-deftest tramp-rpc-mock-test-file-notify-registration-quit-closes-descriptor ()
  "Quitting watch registration closes the provisional local descriptor."
  (let ((tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq))
        (tramp-rpc--watch-leases (make-hash-table :test 'equal))
        (before (process-list)))
    (unwind-protect
        (cl-letf (((symbol-function 'file-symlink-p) #'ignore)
                  ((symbol-function 'tramp-rpc--system-info)
                   (lambda (_) '((os . "linux"))))
                  ((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method _params)
                     (should (equal method "watch.add"))
                     (signal 'quit nil))))
          (should
           (eq 'quit
               (condition-case nil
                   (tramp-rpc-handle-file-notify-add-watch
                    "/rpc:mock:/tmp/watch/" '(change) #'ignore)
                 (quit 'quit))))
          (should-not (cl-set-difference (process-list) before))
          (should (zerop (hash-table-count tramp-rpc--file-notify-descriptors)))
          (should (zerop (hash-table-count tramp-rpc--watch-leases))))
      (dolist (process (cl-set-difference (process-list) before))
        (tramp-rpc--delete-file-notify-descriptor-process process)))))

(ert-deftest tramp-rpc-mock-test-file-notify-dispatch-matches-canonical-directory ()
  "Dispatch matches canonical watch paths returned by the server."
  (require 'filenotify)
  (let* ((tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq))
         (tramp-rpc--watch-leases (make-hash-table :test 'equal))
         (directory "/rpc:mock:/tmp/link/")
         (events nil)
         descriptor)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method _params)
                     (when (equal method "watch.add")
                       '((path . "/tmp/real/")))))
                  ((symbol-function 'insert-special-event)
                   (lambda (event) (push event events))))
          (setq descriptor
                (tramp-rpc-handle-file-notify-add-watch directory '(change) #'ignore))
          (should (processp descriptor))
          (should (process-get descriptor 'tramp-vector))
          (should (equal (process-get descriptor 'tramp-watch-name) "/tmp/link/"))
          (should (equal (plist-get (gethash descriptor
                                             tramp-rpc--file-notify-descriptors)
                                    :canonical-directory)
                         "/rpc:mock:/tmp/real/"))
          (tramp-rpc--file-notify-dispatch "changed" "/rpc:mock:/tmp/real/changed")
          (should (equal events
                         `((file-notify
                            (,descriptor (changed) "changed")
                            file-notify-callback))))
          (setq events nil)
          (tramp-rpc--file-notify-dispatch
           "renamed" "/rpc:mock:/tmp/real/old" "/rpc:mock:/tmp/real/new")
          (should (equal events
                         `((file-notify
                            (,descriptor (moved) "old" "new")
                            file-notify-callback))))
          ;; Dispatch uses the shared watch lease's canonical directory if it is
          ;; refreshed after the descriptor was created.
          (setq events nil)
          (let* ((data (gethash descriptor tramp-rpc--file-notify-descriptors))
                 (lease (gethash (plist-get data :watch-key)
                                 tramp-rpc--watch-leases)))
            (setf (tramp-rpc-watch-lease-notify-canonical-directory lease)
                  "/rpc:mock:/tmp/new-real/"))
          (tramp-rpc--file-notify-dispatch "changed" "/rpc:mock:/tmp/new-real/changed")
          (should (equal events
                         `((file-notify
                            (,descriptor (changed) "changed")
                            file-notify-callback)))))
      (when descriptor
        (remhash descriptor tramp-rpc--file-notify-descriptors)
        (tramp-rpc--delete-file-notify-descriptor-process descriptor)))))

(ert-deftest tramp-rpc-mock-test-file-notify-callback-expands-relative-event-name ()
  "Dispatched relative backend names become absolute TRAMP callback names."
  (require 'filenotify)
  (let* ((tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq))
         (tramp-rpc--watch-leases (make-hash-table :test 'equal))
         (directory "/rpc:mock:/tmp/link/")
         (events nil)
         descriptor)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method _params)
                     (when (equal method "watch.add")
                       '((path . "/tmp/real/")))))
                  ((symbol-function 'insert-special-event)
                   (lambda (event)
                     (funcall (lookup-key special-event-map [file-notify]) event))))
          (setq descriptor
                (tramp-rpc-handle-file-notify-add-watch directory '(change) #'ignore))
          (puthash descriptor
                   (file-notify--watch-make
                    (file-name-unquote (directory-file-name directory))
                    nil
                    (lambda (event) (push event events)))
                   file-notify-descriptors)
          (tramp-rpc--file-notify-dispatch "changed" "/rpc:mock:/tmp/real/changed")
          (should (equal events
                         `((,descriptor changed "/rpc:mock:/tmp/link/changed")))))
      (when descriptor
        (remhash descriptor file-notify-descriptors)
        (remhash descriptor tramp-rpc--file-notify-descriptors)
        (tramp-rpc--delete-file-notify-descriptor-process descriptor)))))

(ert-deftest tramp-rpc-mock-test-file-notify-dispatches-structured-actions ()
  "Structured server watch events dispatch the corresponding file-notify actions."
  (require 'filenotify)
  (let* ((tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq))
         (tramp-rpc--watch-leases (make-hash-table :test 'equal))
         (directory "/rpc:mock:/tmp/repo/")
         (events nil)
         descriptor)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method _params)
                     (when (equal method "watch.add")
                       '((path . "/tmp/repo/")))))
                  ((symbol-function 'insert-special-event)
                   (lambda (event) (push event events))))
          (setq descriptor
                (tramp-rpc-handle-file-notify-add-watch
                 directory '(change attribute-change) #'ignore))
          (should (processp descriptor))
          (tramp-rpc--file-notify-dispatch "created" "/rpc:mock:/tmp/repo/new")
          (tramp-rpc--file-notify-dispatch "attribute-changed" "/rpc:mock:/tmp/repo/new")
          (tramp-rpc--file-notify-dispatch
           "renamed" "/rpc:mock:/tmp/repo/old" "/rpc:mock:/tmp/repo/new")
          (tramp-rpc--file-notify-dispatch "deleted" "/rpc:mock:/tmp/repo/new")
          (should (equal (nreverse events)
                         `((file-notify
                            (,descriptor (created) "new")
                            file-notify-callback)
                           (file-notify
                            (,descriptor (attribute-changed) "new")
                            file-notify-callback)
                           (file-notify
                            (,descriptor (moved) "old" "new")
                            file-notify-callback)
                           (file-notify
                            (,descriptor (deleted) "new")
                            file-notify-callback)))))
      (when descriptor
        (remhash descriptor tramp-rpc--file-notify-descriptors)
        (tramp-rpc--delete-file-notify-descriptor-process descriptor)))))

(ert-deftest tramp-rpc-mock-test-file-notify-dispatch-honors-flags ()
  "TRAMP-RPC file notifications honor change vs attribute-change flags."
  (require 'filenotify)
  (let* ((tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq))
         (tramp-rpc--watch-leases (make-hash-table :test 'equal))
         (directory "/rpc:mock:/tmp/repo/")
         (events nil)
         change-descriptor
         attribute-descriptor)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method _params)
                     (when (equal method "watch.add")
                       '((path . "/tmp/repo/")))))
                  ((symbol-function 'insert-special-event)
                   (lambda (event) (push event events))))
          (setq change-descriptor
                (tramp-rpc-handle-file-notify-add-watch directory '(change) #'ignore))
          (setq attribute-descriptor
                (tramp-rpc-handle-file-notify-add-watch directory '(attribute-change) #'ignore))
          (should (processp change-descriptor))
          (should (processp attribute-descriptor))
          (tramp-rpc--file-notify-dispatch "changed" "/rpc:mock:/tmp/repo/file")
          (tramp-rpc--file-notify-dispatch "attribute-changed" "/rpc:mock:/tmp/repo/file")
          (should (equal (nreverse events)
                         `((file-notify
                            (,change-descriptor (changed) "file")
                            file-notify-callback)
                           (file-notify
                            (,attribute-descriptor (attribute-changed) "file")
                            file-notify-callback)))))
      (dolist (descriptor (list change-descriptor attribute-descriptor))
        (when descriptor
          (remhash descriptor tramp-rpc--file-notify-descriptors)
          (tramp-rpc--delete-file-notify-descriptor-process descriptor))))))

(ert-deftest tramp-rpc-mock-test-file-notify-public-rm-and-valid-route ()
  "Public file-notify APIs route TRAMP-RPC descriptors to private state."
  (require 'filenotify)
  (let* ((tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq))
         (tramp-rpc--watch-leases (make-hash-table :test 'equal))
         (directory "/rpc:mock:/tmp/repo/")
         (calls nil)
         descriptor)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method params)
                     (push (list method params) calls)
                     t))
                  ((symbol-function 'tramp-rpc-handle-file-directory-p)
                   #'always)
                  ((symbol-function 'file-symlink-p)
                   #'ignore))
          (setq descriptor
                (file-notify-add-watch directory '(change) #'ignore))
          (should (processp descriptor))
          (should (process-live-p descriptor))
          (should (equal (process-get descriptor 'tramp-watch-name) "/tmp/repo"))
          (should (gethash descriptor tramp-rpc--file-notify-descriptors))
          (should (gethash descriptor file-notify-descriptors))
          (should (file-notify-valid-p descriptor))
          (file-notify-rm-watch descriptor)
          (should-not (gethash descriptor tramp-rpc--file-notify-descriptors))
          (should-not (gethash descriptor file-notify-descriptors))
          (should-not (process-live-p descriptor))
          (should (= (hash-table-count tramp-rpc--watch-leases) 0))
          (should (equal (mapcar #'car
                                (cl-remove-if-not
                                 (lambda (call) (string-prefix-p "watch." (car call)))
                                 (nreverse (copy-sequence calls))))
                         '("watch.add" "watch.remove"))))
      (when (and descriptor (boundp 'file-notify-descriptors))
        (remhash descriptor file-notify-descriptors))
      (when descriptor
        (tramp-rpc--delete-file-notify-descriptor-process descriptor)))))

(ert-deftest tramp-rpc-mock-test-file-notify-watch-upgrade-does-not-mask-recursive ()
  "A direct file-notify watch does not mask or remove a recursive watch."
  (let* ((tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq))
         (tramp-rpc--watch-leases (make-hash-table :test 'equal))
         (directory "/rpc:mock:/tmp/repo/")
         (vec (tramp-dissect-file-name directory))
         (watch-key (format "%s:%s" (tramp-rpc--connection-key-string vec) "/tmp/repo/"))
         (calls nil)
         descriptor)
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (_vec method params)
                 (push (list method params) calls)
                 t))
              ((symbol-function 'file-symlink-p)
               #'ignore))
      (setq descriptor
            (tramp-rpc-handle-file-notify-add-watch directory '(change) #'ignore))
      (should (gethash descriptor tramp-rpc--file-notify-descriptors))
      (let ((lease (gethash watch-key tramp-rpc--watch-leases)))
        (should lease)
        (should-not (tramp-rpc-watch-lease-explicit-p lease)))
      (should (equal (mapcar #'car
                             (cl-remove-if-not
                              (lambda (call) (string-prefix-p "watch." (car call)))
                              (nreverse (copy-sequence calls))))
                     '("watch.add")))
      (setq calls nil)
      (tramp-rpc-watch-directory directory t)
      (let ((lease (gethash watch-key tramp-rpc--watch-leases)))
        (should (tramp-rpc-watch-lease-explicit-p lease))
        (should (tramp-rpc-watch-lease-recursive-p lease))
        (should-not (tramp-rpc-watch-lease-notify-owned lease)))
      (should (equal (mapcar #'car (nreverse (copy-sequence calls)))
                     '("watch.add")))
      (setq calls nil)
      (tramp-rpc-handle-file-notify-rm-watch descriptor)
      (should-not calls)
      (let ((lease (gethash watch-key tramp-rpc--watch-leases)))
        (should (tramp-rpc-watch-lease-explicit-p lease))
        (should (tramp-rpc-watch-lease-recursive-p lease))))))

(ert-deftest tramp-rpc-mock-test-file-notify-unwatch-restores-direct-watch ()
  "Explicit unwatch restores a direct watch needed by file-notify."
  (let* ((tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq))
         (tramp-rpc--watch-leases (make-hash-table :test 'equal))
         (directory "/rpc:mock:/tmp/repo/")
         (vec (tramp-dissect-file-name directory))
         (watch-key (format "%s:%s" (tramp-rpc--connection-key-string vec) "/tmp/repo/"))
         (calls nil)
         descriptor)
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (_vec method params)
                 (push (list method params) calls)
                 t))
              ((symbol-function 'file-symlink-p)
               #'ignore)
              ((symbol-function 'file-truename)
               (lambda (filename) filename)))
      (tramp-rpc-watch-directory directory nil)
      (setq descriptor
            (tramp-rpc-handle-file-notify-add-watch directory '(change) #'ignore))
      (should (gethash descriptor tramp-rpc--file-notify-descriptors))
      (let ((lease (gethash watch-key tramp-rpc--watch-leases)))
        (should (tramp-rpc-watch-lease-explicit-p lease))
        (should-not (tramp-rpc-watch-lease-notify-owned lease)))
      (tramp-rpc-unwatch-directory directory)
      (let ((lease (gethash watch-key tramp-rpc--watch-leases)))
        (should-not (tramp-rpc-watch-lease-explicit-p lease))
        (should (tramp-rpc-watch-lease-notify-owned lease)))
      (should (equal (mapcar #'car
                             (cl-remove-if-not
                              (lambda (call) (string-prefix-p "watch." (car call)))
                              (nreverse (copy-sequence calls))))
                     '("watch.add" "watch.add"))))))

(ert-deftest tramp-rpc-mock-test-file-notify-watch-upgrade-failure-keeps-direct ()
  "A failed recursive upgrade does not remove a direct file-notify watch."
  (let* ((tramp-rpc--file-notify-descriptors (make-hash-table :test 'eq))
         (tramp-rpc--watch-leases (make-hash-table :test 'equal))
         (directory "/rpc:mock:/tmp/repo/")
         (vec (tramp-dissect-file-name directory))
         (watch-key (format "%s:%s" (tramp-rpc--connection-key-string vec) "/tmp/repo/"))
         (calls nil)
         descriptor)
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (_vec method params)
                 (push (list method params) calls)
                 (when (and (equal method "watch.add")
                            (eq (alist-get 'recursive params) t))
                   (error "recursive add failed"))
                 t)))
      (setq descriptor
            (tramp-rpc-handle-file-notify-add-watch directory '(change) #'ignore))
      (setq calls nil)
      (should-error (tramp-rpc-watch-directory directory t)
                    :type 'error)
      (should (gethash descriptor tramp-rpc--file-notify-descriptors))
      (let ((lease (gethash watch-key tramp-rpc--watch-leases)))
        (should (tramp-rpc-watch-lease-notify-owned lease))
        (should-not (tramp-rpc-watch-lease-explicit-p lease)))
      (should (equal (mapcar #'car (nreverse (copy-sequence calls)))
                     '("watch.add"))))))

(ert-deftest tramp-rpc-mock-test-connection-stderr-drain-prevents-block ()
  "Test separated connection stderr is drained while waiting for stdout."
  :tags '(:connection)
  (skip-unless (executable-find "python3"))
  (let* ((stdout-buffer (generate-new-buffer " *tramp-rpc-stderr-stdout*"))
         (stderr-buffer (generate-new-buffer " *tramp-rpc-stderr-stderr*"))
         (process
          (make-process
           :name "tramp-rpc-stderr-drain-test"
           :buffer stdout-buffer
           :command
           (list "python3" "-c"
                 (concat
                  "import sys; "
                  "sys.stderr.buffer.write(b'E' * 200000); "
                  "sys.stderr.flush(); "
                  "sys.stdout.buffer.write(b'DONE'); "
                  "sys.stdout.flush()"))
           :connection-type 'pipe
           :coding 'binary
           :noquery t
           :stderr stderr-buffer))
         (conn (tramp-rpc--make-connection :process process
                     :buffer stdout-buffer
                     :stderr-buffer stderr-buffer)))
    (unwind-protect
        (let ((deadline (+ (float-time) 2.0)))
          (while (and (< (float-time) deadline)
                      (= (with-current-buffer stdout-buffer (buffer-size)) 0)
                      (process-live-p process))
            (tramp-rpc--drain-connection-stderr conn)
            (accept-process-output process 0.05 nil t)
            (tramp-rpc--drain-connection-stderr conn))
          (should (string-match-p
                   "DONE"
                   (with-current-buffer stdout-buffer (buffer-string))))
          ;; A full 200000-byte stderr stream must have been drained (or the
          ;; child would still be blocked on a full pipe), and the retained
          ;; buffer is bounded to its configured tail.
          (should (= (with-current-buffer stderr-buffer (buffer-size))
                     tramp-rpc-stderr-buffer-limit)))
      (when (process-live-p process)
        (delete-process process))
      (ignore-errors
        (when-let* ((stderr-process (get-buffer-process stderr-buffer)))
          (delete-process stderr-process)))
      (kill-buffer stdout-buffer)
      (kill-buffer stderr-buffer))))

(ert-deftest tramp-rpc-mock-test-system-info-cache-shared ()
  "system.info is cached and shared by uid, gid, and home handlers."
  (let ((vec (tramp-dissect-file-name "/rpc:mockhost:/tmp"))
        (count 0))
    (tramp-flush-connection-properties vec)
    (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
               (lambda (vec)
                 (let ((connection (tramp-rpc--make-connection :vec vec)))
                   (puthash (tramp-rpc--connection-key vec) connection
                            tramp-rpc--connections)
                   connection)))
              ((symbol-function 'tramp-rpc--call)
               (lambda (_vec method _params &optional _connection)
                 (should (equal method "system.info"))
                 (cl-incf count)
                 '((uid . 1234)
                   (gid . 5678)
                   (home . "/home/mock")
                   (user . "mock")
                   (os . "linux")
                   (shell . "/bin/zsh")))))
      (should (= (tramp-rpc-handle-get-remote-uid vec 'integer) 1234))
      (should (= (tramp-rpc-handle-get-remote-gid vec 'integer) 5678))
      (should (equal (tramp-rpc-handle-get-home-directory vec) "/home/mock"))
      (should (= count 1))
      (should (equal (tramp-get-connection-property vec "uname" nil) "Linux")))))

(ert-deftest tramp-rpc-mock-test-system-info-cache-seeding-reused ()
  "Seeded system.info properties are reused without another RPC."
  (let ((vec (tramp-dissect-file-name "/rpc:mock@mockhost:/tmp")))
    (tramp-flush-connection-properties vec)
    (tramp-rpc--cache-system-info
     vec '((uid . 1234)
           (gid . 5678)
           (home . "/home/mock")
           (user . "mock")
           (os . "linux")
           (shell . "/bin/zsh")))
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (&rest _)
                 (ert-fail "system.info cache seed should avoid RPC calls"))))
      (should (= (tramp-rpc-handle-get-remote-uid vec 'integer) 1234))
      (should (= (tramp-rpc-handle-get-remote-gid vec 'integer) 5678))
      (should (equal (tramp-rpc-handle-get-home-directory vec) "/home/mock"))
      (should (equal (tramp-get-connection-property vec "uid-string" nil) "1234"))
      (should (equal (tramp-get-connection-property vec "gid-string" nil) "5678"))
      (should (equal (tramp-get-connection-property vec "~mock" nil) "/home/mock")))))

(ert-deftest tramp-rpc-mock-test-system-info-cold-connection-reuses-startup-cache ()
  "A cold system.info lookup reuses the cache seeded by connection setup."
  (let ((vec (tramp-dissect-file-name "/rpc:mock@mockhost:/tmp"))
        (ensure-count 0))
    (tramp-flush-connection-properties vec)
    (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
               (lambda (connection-vec)
                 (cl-incf ensure-count)
                 (tramp-rpc--cache-system-info
                  connection-vec '((uid . 1234)
                                   (gid . 5678)
                                   (home . "/home/mock")
                                   (user . "mock")
                                   (os . "linux")
                                   (shell . "/bin/zsh")))
                 '(:process mock)))
              ((symbol-function 'tramp-rpc--call)
               (lambda (&rest _)
                 (ert-fail "cold system.info lookup should reuse startup cache"))))
      (should (= (tramp-rpc-handle-get-remote-uid vec 'integer) 1234))
      (should (= ensure-count 1)))))

(ert-deftest tramp-rpc-mock-test-file-directory-p-caches-nil ()
  "`file-directory-p' caches negative RPC stat results."
  (let* ((filename "/rpc:mockhost:/tmp/not-a-dir")
         (vec (tramp-dissect-file-name filename))
         (count 0))
    (tramp-flush-file-properties vec "/tmp/not-a-dir")
    (cl-letf (((symbol-function 'tramp-rpc--call-file-stat)
               (lambda (_vec _localname &optional _lstat)
                 (cl-incf count)
                 nil)))
      (should (equal (list (file-directory-p filename)
                           (file-directory-p filename))
                     '(nil nil)))
      (should (= count 1)))))

(ert-deftest tramp-rpc-mock-test-mkdir-parents-invalidates-prefix-caches ()
  "Parent mkdir invalidation clears stale caches for created prefixes."
  (let* ((vec (tramp-dissect-file-name "/rpc:mockhost:/tmp/a/b/c"))
         (prefix-file "/rpc:mockhost:/tmp/a")
         (prefix-key (expand-file-name prefix-file))
         (missing (make-symbol "missing")))
    (tramp-set-file-property vec "/tmp/a" "file-directory-p" nil)
    (tramp-rpc--cache-put tramp-rpc--file-exists-cache prefix-key t)
    (tramp-rpc--cache-put tramp-rpc--file-truename-cache prefix-key "/tmp/a")
    (should-not (tramp-get-file-property vec "/tmp/a" "file-directory-p" missing))
    (should (gethash prefix-key tramp-rpc--file-exists-cache))
    (should (gethash prefix-key tramp-rpc--file-truename-cache))
    (tramp-rpc--invalidate-mkdir-caches
     vec "/rpc:mockhost:/tmp/a/b/c" "/tmp/a/b/c" t)
    (should (eq (tramp-get-file-property
                 vec "/tmp/a" "file-directory-p" missing)
                missing))
    (should-not (gethash prefix-key tramp-rpc--file-exists-cache))
    (should-not (gethash prefix-key tramp-rpc--file-truename-cache))))

(ert-deftest tramp-rpc-mock-test-set-file-modes-no-preflight ()
  "`set-file-modes' calls only file.set_modes on the success path."
  (let ((calls nil))
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (_vec method _params)
                 (push method calls)
                 t)))
      (set-file-modes "/rpc:mockhost:/tmp/file" #o644)
      (should (equal (nreverse calls) '("file.set_modes"))))))

(ert-deftest tramp-rpc-mock-test-metadata-cache-honors-numeric-remote-ttl ()
  "Numeric `remote-file-name-inhibit-cache' caps custom metadata TTLs."
  (let ((cache (make-hash-table :test 'equal))
        (remote-file-name-inhibit-cache 1)
        (tramp-rpc--cache-ttl 300))
    (puthash 'key (cons (- (float-time) 2) 'stale) cache)
    (should (eq (tramp-rpc--cache-lookup cache 'key) 'not-cached))
    (should-not (gethash 'key cache))))

(ert-deftest tramp-rpc-mock-test-metadata-cache-honors-timestamp-invalidation ()
  "Timestamp cache inhibition rejects entries created before the threshold."
  (let ((cache (make-hash-table :test 'equal))
        (remote-file-name-inhibit-cache (current-time))
        (tramp-rpc--cache-ttl 300))
    (puthash 'old (cons (- (float-time) 1) 'stale) cache)
    (puthash 'new (cons (+ (float-time) 1) 'fresh) cache)
    (should (eq (tramp-rpc--cache-lookup cache 'old) 'not-cached))
    (should (eq (tramp-rpc--cache-lookup cache 'new) 'fresh))))

(ert-deftest tramp-rpc-mock-test-file-stat-honors-remote-cache-inhibition ()
  "A cache-inhibited stat must ignore stale custom metadata entries."
  (let* ((vec (tramp-dissect-file-name "/rpc:cache-inhibit:/tmp/file"))
         (localname "/tmp/file")
         (key (tramp-rpc--file-stat-cache-key vec localname nil))
         (tramp-rpc--file-stat-cache (make-hash-table :test 'equal))
         (remote-file-name-inhibit-cache t)
         (calls 0))
    (tramp-rpc--cache-put tramp-rpc--file-stat-cache key nil)
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (_vec method _params &optional _connection)
                 (should (equal method "file.stat"))
                 (setq calls (1+ calls))
                 '((type . "file")))))
      (should (equal (alist-get 'type
                                (tramp-rpc--call-file-stat vec localname))
                     "file"))
      (should (= calls 1)))))

(ert-deftest tramp-rpc-mock-test-set-file-modes-invalidates-metadata-caches ()
  "`set-file-modes' clears cached metadata that depends on file mode bits."
  (let* ((filename "/rpc:mockhost:/tmp/file")
         (vec (tramp-dissect-file-name filename))
         (localname "/tmp/file")
         (expanded (expand-file-name filename))
         (stat-key (tramp-rpc--file-stat-cache-key vec localname nil))
         (lstat-key (tramp-rpc--file-stat-cache-key vec localname t))
         (calls nil))
    (unwind-protect
        (progn
          (tramp-rpc--cache-put tramp-rpc--file-exists-cache expanded t)
          (tramp-rpc--cache-put tramp-rpc--file-truename-cache expanded expanded)
          (tramp-rpc--cache-put tramp-rpc--file-stat-cache stat-key '((mode . 420)))
          (tramp-rpc--cache-put tramp-rpc--file-stat-cache lstat-key '((mode . 420)))
          (cl-letf (((symbol-function 'tramp-rpc--call)
                     (lambda (_vec method _params)
                       (push method calls)
                       t)))
            (set-file-modes filename #o755))
          (should (equal (nreverse calls) '("file.set_modes")))
          (should-not (gethash expanded tramp-rpc--file-exists-cache))
          (should-not (gethash expanded tramp-rpc--file-truename-cache))
          (should-not (gethash stat-key tramp-rpc--file-stat-cache))
          (should-not (gethash lstat-key tramp-rpc--file-stat-cache)))
      (tramp-rpc--invalidate-cache-for-path filename))))

(ert-deftest tramp-rpc-mock-test-make-symlink-invalidates-negative-lstat-cache ()
  "`make-symbolic-link' clears stale negative lstat metadata for LINKNAME."
  (let* ((filename "/rpc:mockhost:/tmp/link")
         (vec (tramp-dissect-file-name filename))
         (localname "/tmp/link")
         (expanded (expand-file-name filename))
         (lstat-key (tramp-rpc--file-stat-cache-key vec localname t))
         (linked nil)
         calls)
    (unwind-protect
        (progn
          ;; Simulate an earlier `file-symlink-p' or `file-attributes' miss.
          (tramp-rpc--cache-put tramp-rpc--file-exists-cache expanded nil)
          (tramp-rpc--cache-put tramp-rpc--file-stat-cache lstat-key nil)
          (cl-letf (((symbol-function 'tramp-connectable-p) #'always)
                    ((symbol-function 'tramp-rpc--call)
                     (lambda (_vec method params)
                       (push method calls)
                       (pcase method
                         ("file.make_symlink"
                          (setq linked t)
                          t)
                         ("file.stat"
                          (if linked
                              (if (alist-get 'lstat params)
                                  `((type . "symlink")
                                    (link_target . ,(encode-coding-string
                                                     "target" 'utf-8-unix)))
                                '((type . "file")))
                            (signal 'file-missing
                                    (list "RPC" "No such file"
                                          (alist-get 'path params)))))
                         (_ (error "Unexpected RPC method: %s" method))))))
            (tramp-rpc-handle-make-symbolic-link "target" filename)
            (should linked)
            (should-not (gethash expanded tramp-rpc--file-exists-cache))
            (should-not (gethash lstat-key tramp-rpc--file-stat-cache))
            ;; A followed stat must not be cached as lstat, or
            ;; `file-symlink-p' will return nil.
            (should (tramp-rpc--call-file-stat vec localname))
            (should (equal (tramp-rpc-handle-file-symlink-p filename)
                           "target"))
            (should (member "file.make_symlink" calls))
            (should (member "file.stat" calls))))
      (tramp-rpc--invalidate-cache-for-path filename))))

(ert-deftest tramp-rpc-mock-test-follow-stat-does-not-seed-lstat-cache ()
  "A followed stat for a symlink must not pollute the lstat cache."
  (let* ((filename "/rpc:mockhost:/tmp/link")
         (vec (tramp-dissect-file-name filename))
         (follow-key (tramp-rpc--file-stat-cache-key vec "/tmp/link" nil))
         (lstat-key (tramp-rpc--file-stat-cache-key vec "/tmp/link" t)))
    (unwind-protect
        (progn
          (tramp-rpc--cache-file-stat-result
           vec "/tmp/link" '((type . "file") (mode . 33188)) nil)
          (should (gethash follow-key tramp-rpc--file-stat-cache))
          (should-not (gethash lstat-key tramp-rpc--file-stat-cache))
          (tramp-rpc--cache-file-stat-result
           vec "/tmp/link" '((type . "file") (mode . 33188)) t)
          (should (gethash follow-key tramp-rpc--file-stat-cache))
          (should (gethash lstat-key tramp-rpc--file-stat-cache)))
      (tramp-rpc--invalidate-cache-for-path filename))))

(ert-deftest tramp-rpc-mock-test-file-stat-structured-enotdir-cached ()
  "`file.stat' treats structured ENOTDIR and ELOOP errors as missing and caches nil."
  (let* ((filename "/rpc:mockhost:/tmp/file/.editorconfig")
         (vec (tramp-dissect-file-name filename))
         (key (tramp-rpc--file-stat-cache-key vec "/tmp/file/.editorconfig" nil)))
    (unwind-protect
        (dolist (spec '(("not_a_directory" . 20)
                        ("symlink_loop" . 40)))
          (tramp-rpc--invalidate-cache-for-path filename)
          (cl-letf (((symbol-function 'tramp-rpc--call)
                     (lambda (_vec _method _params)
                       (tramp-rpc--signal-rpc-error
                        "file.stat" (car spec) -32000 (cdr spec)
                        "/tmp/file/.editorconfig"
                        `((error_kind . ,(car spec)) (os_errno . ,(cdr spec)))))))
            ;; Bind `signal-hook-function' as `tramp-file-name-handler' does,
            ;; so we catch flattening of structured RPC error data.
            (let ((signal-hook-function #'tramp-signal-hook-function)
                  (tramp-current-connection (list vec)))
              (should-not (tramp-rpc--call-file-stat
                           vec "/tmp/file/.editorconfig")))
            (should (gethash key tramp-rpc--file-stat-cache))
            (should-not (cdr (gethash key tramp-rpc--file-stat-cache)))))
      (tramp-rpc--invalidate-cache-for-path filename))))

(ert-deftest tramp-rpc-mock-test-subtree-invalidation-clears-descendant-caches ()
  "Subtree invalidation clears stale metadata for cached descendants."
  (let* ((root "/rpc:mockhost:/tmp/dest")
         (child "/rpc:mockhost:/tmp/dest/source")
         (nested "/rpc:mockhost:/tmp/dest/source/file")
         (sibling "/rpc:mockhost:/tmp/dest-sibling/source")
         (vec (tramp-dissect-file-name child))
         (root-key (expand-file-name root))
         (child-key (expand-file-name child))
         (nested-key (expand-file-name nested))
         (sibling-key (expand-file-name sibling))
         (child-stat-key (tramp-rpc--file-stat-cache-key vec "/tmp/dest/source" nil))
         (nested-stat-key (tramp-rpc--file-stat-cache-key
                           vec "/tmp/dest/source/file" nil))
         (sibling-stat-key (tramp-rpc--file-stat-cache-key
                            vec "/tmp/dest-sibling/source" nil)))
    (unwind-protect
        (progn
          (dolist (key (list root-key child-key nested-key sibling-key))
            (tramp-rpc--cache-put tramp-rpc--file-exists-cache key t)
            (tramp-rpc--cache-put tramp-rpc--file-truename-cache key key))
          (tramp-rpc--cache-put tramp-rpc--file-stat-cache
                                child-stat-key '((type . "directory")))
          (tramp-rpc--cache-put tramp-rpc--file-stat-cache
                                nested-stat-key '((type . "file")))
          (tramp-rpc--cache-put tramp-rpc--file-stat-cache
                                sibling-stat-key '((type . "directory")))
          (tramp-rpc--invalidate-cache-for-subtree root)
          (dolist (key (list root-key child-key nested-key))
            (should-not (gethash key tramp-rpc--file-exists-cache))
            (should-not (gethash key tramp-rpc--file-truename-cache)))
          (should-not (gethash child-stat-key tramp-rpc--file-stat-cache))
          (should-not (gethash nested-stat-key tramp-rpc--file-stat-cache))
          ;; Prefix matching must not evict similarly named siblings.
          (should (gethash sibling-key tramp-rpc--file-exists-cache))
          (should (gethash sibling-key tramp-rpc--file-truename-cache))
          (should (gethash sibling-stat-key tramp-rpc--file-stat-cache)))
      (dolist (filename (list root child nested sibling))
        (tramp-rpc--invalidate-cache-for-path filename)))))

(ert-deftest tramp-rpc-mock-test-hardlink-invalidates-source-and-dest ()
  "`add-name-to-file' clears source and destination metadata caches."
  (let* ((source "/rpc:mockhost:/tmp/source")
         (dest "/rpc:mockhost:/tmp/dest")
         (vec (tramp-dissect-file-name source))
         (source-key (expand-file-name source))
         (dest-key (expand-file-name dest))
         (source-stat-key (tramp-rpc--file-stat-cache-key vec "/tmp/source" nil))
         (dest-stat-key (tramp-rpc--file-stat-cache-key vec "/tmp/dest" nil))
         calls)
    (unwind-protect
        (progn
          (dolist (key (list source-key dest-key))
            (tramp-rpc--cache-put tramp-rpc--file-exists-cache key t)
            (tramp-rpc--cache-put tramp-rpc--file-truename-cache key key))
          ;; Destination must look absent to the existence preflight.
          (tramp-rpc--cache-put tramp-rpc--file-exists-cache dest-key nil)
          (tramp-rpc--cache-put tramp-rpc--file-stat-cache
                                source-stat-key '((type . "file") (nlink . 1)))
          (tramp-rpc--cache-put tramp-rpc--file-stat-cache dest-stat-key nil)
          (cl-letf (((symbol-function 'file-exists-p) #'ignore)
                    ((symbol-function 'tramp-rpc--call)
                     (lambda (_vec method _params)
                       (push method calls)
                       (should (equal method "file.make_hardlink"))
                       t)))
            (tramp-rpc-handle-add-name-to-file source dest)
            (should (equal calls '("file.make_hardlink")))
            (dolist (key (list source-key dest-key))
              (should-not (gethash key tramp-rpc--file-exists-cache))
              (should-not (gethash key tramp-rpc--file-truename-cache)))
            (should-not (gethash source-stat-key tramp-rpc--file-stat-cache))
            (should-not (gethash dest-stat-key tramp-rpc--file-stat-cache))))
      (dolist (filename (list source dest))
        (tramp-rpc--invalidate-cache-for-path filename)))))

(ert-deftest tramp-rpc-mock-test-set-file-modes-no-preflight-missing ()
  "`set-file-modes' surfaces server-side missing-file errors directly."
  (let ((calls nil))
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (_vec method _params)
                 (push method calls)
                 (signal 'file-missing '("RPC" "No such file" "/tmp/file")))))
      (should-error (set-file-modes "/rpc:mockhost:/tmp/file" #o644)
                    :type 'file-missing)
      (should (equal (nreverse calls) '("file.set_modes"))))))

(ert-deftest tramp-rpc-mock-test-set-file-times-no-preflight-missing ()
  "`set-file-times' surfaces server-side missing-file errors directly."
  (let ((calls nil))
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (_vec method _params)
                 (push method calls)
                 (signal 'file-missing '("RPC" "No such file" "/tmp/file")))))
      (should-error (set-file-times "/rpc:mockhost:/tmp/file" (current-time))
                    :type 'file-missing)
      (should (equal (nreverse calls) '("file.set_times"))))))

(ert-deftest tramp-rpc-mock-test-hops-to-proxyjump-nil ()
  "Test that hops-to-proxyjump returns nil for no hops."
  :tags '(:multi-hop)
  (let ((vec (make-tramp-file-name :method "rpc" :host "target"
                                   :localname "/path")))
    (should-not (tramp-rpc--hops-to-proxyjump vec))))

(ert-deftest tramp-rpc-mock-test-hops-to-proxyjump-single ()
  "Test ProxyJump conversion with a single hop."
  :tags '(:multi-hop)
  (let ((vec (tramp-dissect-file-name "/rpc:gateway|rpc:user@target:/path")))
    (should (equal (tramp-rpc--hops-to-proxyjump vec) "gateway"))))

(ert-deftest tramp-rpc-mock-test-hops-to-proxyjump-single-with-user ()
  "Test ProxyJump conversion with a single hop that has a user."
  :tags '(:multi-hop)
  (let ((vec (tramp-dissect-file-name "/rpc:admin@gateway|rpc:user@target:/path")))
    (should (equal (tramp-rpc--hops-to-proxyjump vec) "admin@gateway"))))

(ert-deftest tramp-rpc-mock-test-hops-to-proxyjump-multiple ()
  "Test ProxyJump conversion with multiple hops."
  :tags '(:multi-hop)
  (let ((vec (tramp-dissect-file-name "/rpc:hop1|rpc:hop2|rpc:user@target:/path")))
    (should (equal (tramp-rpc--hops-to-proxyjump vec) "hop1,hop2"))))

(ert-deftest tramp-rpc-mock-test-hops-to-proxyjump-with-port ()
  "Test ProxyJump conversion with a hop that has a port."
  :tags '(:multi-hop)
  (let ((vec (tramp-dissect-file-name "/rpc:admin@gateway#2222|rpc:user@target:/path")))
    (should (equal (tramp-rpc--hops-to-proxyjump vec) "admin@gateway:2222"))))

(ert-deftest tramp-rpc-mock-test-hops-to-proxyjump-mixed-methods ()
  "Test ProxyJump conversion with mixed ssh/rpc hops."
  :tags '(:multi-hop)
  (let ((vec (tramp-dissect-file-name "/ssh:gateway|rpc:user@target:/path")))
    (should (equal (tramp-rpc--hops-to-proxyjump vec) "gateway"))))

(ert-deftest tramp-rpc-mock-test-connection-key-no-hop ()
  "Test connection key without hops."
  :tags '(:multi-hop)
  (let ((vec (make-tramp-file-name :method "rpc" :host "target"
                                   :user "user" :localname "/path")))
    (should (equal (tramp-rpc--connection-key vec)
                   '(:method "rpc" :host "target" :user "user"
                     :port "22" :route nil)))))

(ert-deftest tramp-rpc-mock-test-connection-key-with-hop ()
  "Test connection key includes hop for differentiation."
  :tags '(:multi-hop)
  (let* ((vec1 (tramp-dissect-file-name "/rpc:gateway|rpc:user@target:/path"))
         (vec2 (make-tramp-file-name :method "rpc" :host "target"
                                     :user "user" :localname "/path"))
         (key1 (tramp-rpc--connection-key vec1))
         (key2 (tramp-rpc--connection-key vec2)))
    ;; Keys should differ because one has a hop and the other doesn't
    (should-not (equal key1 key2))
    ;; Both should have the same target method/host/user/port.
    (should (equal (plist-get key1 :method) (plist-get key2 :method)))
    (should (equal (plist-get key1 :host) (plist-get key2 :host)))
    (should (equal (plist-get key1 :user) (plist-get key2 :user)))
    (should (equal (plist-get key1 :port) (plist-get key2 :port)))
    ;; Route should differ.
    (should (plist-get key1 :route))
    (should-not (plist-get key2 :route))))

(ert-deftest tramp-rpc-mock-test-connection-key-different-hops ()
  "Test that different hop routes produce different connection keys."
  :tags '(:multi-hop)
  (let* ((vec1 (tramp-dissect-file-name "/rpc:gateway1|rpc:user@target:/path"))
         (vec2 (tramp-dissect-file-name "/rpc:gateway2|rpc:user@target:/path"))
         (key1 (tramp-rpc--connection-key vec1))
         (key2 (tramp-rpc--connection-key vec2)))
    (should-not (equal key1 key2))))

(ert-deftest tramp-rpc-mock-test-connection-key-hidden-sudo-route ()
  "Hidden native sudo routes should not collide with direct root rpc."
  :tags '(:multi-hop :sudo)
  (skip-unless (tramp-rpc-mock-test--sudo-helper-available-p))
  (let* ((tramp-default-proxies-alist nil)
         (tramp-file-name-with-method "sudo")
         (hidden (tramp-dissect-file-name
                  (tramp-file-name-with-sudo "/rpc:alice@server:/root")))
         (explicit (tramp-dissect-file-name
                    "/rpc:alice@server|sudo:root@server:/root"))
         (direct-root (tramp-dissect-file-name "/rpc:root@server:/root")))
    (should (equal (tramp-rpc--connection-key hidden)
                   (tramp-rpc--connection-key explicit)))
    (should-not (equal (tramp-rpc--connection-key hidden)
                       (tramp-rpc--connection-key direct-root)))))

(ert-deftest tramp-rpc-mock-test-controlmaster-socket-different-hops ()
  "Test that different hop routes produce different ControlMaster socket paths."
  :tags '(:multi-hop)
  (let* ((vec1 (tramp-dissect-file-name "/rpc:gateway1|rpc:user@target:/path"))
         (vec2 (tramp-dissect-file-name "/rpc:gateway2|rpc:user@target:/path"))
         (vec3 (make-tramp-file-name :method "rpc" :host "target"
                                     :user "user" :localname "/path"))
         (path1 (tramp-rpc--controlmaster-socket-path vec1))
         (path2 (tramp-rpc--controlmaster-socket-path vec2))
         (path3 (tramp-rpc--controlmaster-socket-path vec3)))
    ;; All three should be different
    (should-not (equal path1 path2))
    (should-not (equal path1 path3))
    (should-not (equal path2 path3))))

(ert-deftest tramp-rpc-mock-test-controlmaster-socket-hidden-proxies ()
  "Hidden `tramp-default-proxies-alist' routes get distinct socket paths."
  :tags '(:multi-hop)
  (let* ((tramp-rpc-controlmaster-path "~/.ssh/tramp-rpc/%C")
         (vec (tramp-dissect-file-name "/rpc:user@target:/path"))
         (sudo-vec (tramp-dissect-file-name
                    "/rpc:user@target|sudo:root@target:/path"))
         (direct (let ((tramp-default-proxies-alist nil))
                   (tramp-rpc--controlmaster-socket-path vec)))
         (via-gw1 (let ((tramp-default-proxies-alist
                         '(("target" nil "/ssh:gw1:"))))
                    (tramp-rpc--controlmaster-socket-path vec)))
         (via-gw2 (let ((tramp-default-proxies-alist
                         '(("target" nil "/ssh:gw2:"))))
                    (tramp-rpc--controlmaster-socket-path vec)))
         (sudo-via-gw1 (let ((tramp-default-proxies-alist
                              '(("target" "root" "/rpc:user@target:")
                                ("target" "user" "/ssh:gw1:"))))
                         (tramp-rpc--controlmaster-socket-path
                          (make-tramp-file-name
                           :method "sudo" :user "root"
                           :host "target" :localname "/path")))))
    (should-not (equal direct via-gw1))
    (should-not (equal direct via-gw2))
    (should-not (equal via-gw1 via-gw2))
    (should (equal via-gw1 sudo-via-gw1))
    (should (equal (let ((tramp-default-proxies-alist nil))
                     (tramp-rpc--controlmaster-socket-path sudo-vec))
                   direct))))

(ert-deftest tramp-rpc-mock-test-controlmaster-shared-with-direct-ssh-pty ()
  "A live direct SSH PTY keeps its ControlMaster socket marked shared."
  (let* ((tramp-rpc-controlmaster-path "~/.ssh/tramp-rpc/%C")
         (tramp-default-proxies-alist
          '(("target" "root" "/rpc:user@target:")
            ("target" "user" "/ssh:gw1:")))
         (rpc-vec (tramp-dissect-file-name "/rpc:user@target:/path"))
         (other-vec (tramp-dissect-file-name "/rpc:user@other:/path"))
         (sudo-vec (make-tramp-file-name
                    :method "sudo" :user "root"
                    :host "target" :localname "/path"))
         (pty (make-process :name "tramp-rpc-test-direct-pty"
                            :command '("cat")
                            :connection-type 'pipe
                            :noquery t))
         (other-pty (make-process :name "tramp-rpc-test-other-pty"
                                  :command '("cat")
                                  :connection-type 'pipe
                                  :noquery t))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (tramp-rpc--track-managed-process
           other-pty other-vec nil nil 'direct-ssh-pty)
          (should-not (tramp-rpc--controlmaster-socket-shared-p sudo-vec))
          (tramp-rpc--track-managed-process pty rpc-vec nil nil 'direct-ssh-pty)
          (should (tramp-rpc--controlmaster-socket-shared-p sudo-vec))
          (delete-process pty)
          (accept-process-output nil 0.01)
          (should-not (tramp-rpc--controlmaster-socket-shared-p sudo-vec)))
      (dolist (proc (list pty other-pty))
        (when (process-live-p proc)
          (delete-process proc))))))

(ert-deftest tramp-rpc-mock-test-cleanup-all-reaps-orphan-pty-before-master ()
  "`tramp-rpc-cleanup-all-connections' retires orphan PTYs before the master."
  (let* ((tramp-rpc-controlmaster-path "~/.ssh/tramp-rpc/%C")
         (tramp-default-proxies-alist
          '(("target" "root" "/rpc:user@target:")
            ("target" "user" "/ssh:gw1:")))
         (rpc-vec (tramp-dissect-file-name "/rpc:user@target:/path"))
         (sudo-vec (make-tramp-file-name
                    :method "sudo" :user "root"
                    :host "target" :localname "/path"))
         (transport (make-process :name "tramp-rpc-test-transport"
                                  :command '("cat")
                                  :connection-type 'pipe
                                  :noquery t))
         (orphan (make-process :name "tramp-rpc-test-orphan-pty"
                               :command '("cat")
                               :connection-type 'pipe
                               :noquery t))
         (conn (tramp-rpc--make-connection :process transport :vec sudo-vec))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         (tramp-rpc--watch-leases (make-hash-table :test 'equal))
         (shared-at-cleanup 'not-called))
    (unwind-protect
        (progn
          ;; Only the sudo connection remains registered; the orphan PTY
          ;; belonged to a dead RPC connection sharing the same socket.
          (puthash (tramp-rpc--connection-key sudo-vec) conn
                   tramp-rpc--connections)
          (tramp-rpc--track-managed-process
           orphan rpc-vec nil nil 'direct-ssh-pty)
          (cl-letf (((symbol-function 'tramp-rpc--cleanup-controlmaster)
                     (lambda (target-vec)
                       (setq shared-at-cleanup
                             (tramp-rpc--controlmaster-socket-shared-p
                              target-vec))))
                    ((symbol-function 'tramp-rpc--cleanup-file-notify-for-connection)
                     #'ignore)
                    ((symbol-function 'tramp-rpc--clear-direnv-cache)
                     #'ignore)
                    ((symbol-function 'tramp-rpc--clear-file-metadata-caches)
                     #'ignore))
            (tramp-rpc-cleanup-all-connections))
          (should-not shared-at-cleanup))
      (dolist (proc (list transport orphan))
        (when (process-live-p proc)
          (delete-process proc))))))

(ert-deftest tramp-rpc-mock-test-controlmaster-socket-single-pass-escape ()
  "Socket path expands tokens in one pass and matches OpenSSH's controlpath."
  (let* ((tramp-rpc-controlmaster-path "/tmp/tramp-rpc-%%-%r-%p-%u-%H")
         (vec (make-tramp-file-name :method "rpc" :user "a%p"
                                    :host "target" :localname "/path"))
         (socket (tramp-rpc--controlmaster-socket-path vec))
         (args (tramp-rpc--build-ssh-args vec :controlmaster 'auto)))
    (should (equal socket "/tmp/tramp-rpc-%-a%p-22-%u-%H"))
    (when (executable-find "ssh")
      (with-temp-buffer
        ;; `ssh -G' only evaluates the configuration; it never connects.
        (should (zerop (let ((tramp-rpc-mock-test--network-guard nil))
                         (apply #'call-process
                                "ssh" nil t nil
                                "-G" "-F" "/dev/null"
                                (cdr args)))))
        (goto-char (point-min))
        (should (re-search-forward "^controlpath \\(.+\\)$" nil t))
        (should (equal (match-string 1) socket))))))

(ert-deftest tramp-rpc-mock-test-deploy-normalize-hops-nil ()
  "Test hop normalization with nil input."
  :tags '(:multi-hop)
  (should-not (tramp-rpc-deploy--normalize-hops nil)))

(ert-deftest tramp-rpc-mock-test-deploy-normalize-hops-rpc ()
  "Test hop normalization converts rpc: to ssh:."
  :tags '(:multi-hop)
  (should (equal (tramp-rpc-deploy--normalize-hops "rpc:gateway|")
                 "ssh:gateway|")))

(ert-deftest tramp-rpc-mock-test-deploy-normalize-hops-ssh ()
  "Test hop normalization leaves ssh: unchanged."
  :tags '(:multi-hop)
  (should (equal (tramp-rpc-deploy--normalize-hops "ssh:gateway|")
                 "ssh:gateway|")))

(ert-deftest tramp-rpc-mock-test-delete-file-trash-follows-tramp ()
  "Test `delete-file' trash handling matches TRAMP's skeleton."
  :tags '(:delete)
  (let ((delete-by-moving-to-trash t)
        (remote-file-name-inhibit-delete-by-moving-to-trash nil)
        moved rpc-called)
    (cl-letf (((symbol-function 'move-file-to-trash)
               (lambda (filename) (setq moved filename)))
              ((symbol-function 'tramp-rpc--call)
               (lambda (&rest _args) (setq rpc-called t))))
      (tramp-rpc-handle-delete-file "/rpc:mock:/tmp/file" 'trash)
      (should (equal moved "/rpc:mock:/tmp/file"))
      (should-not rpc-called))))

(ert-deftest tramp-rpc-mock-test-delete-file-missing-is-noop ()
  "Missing files are ignored like current Emacs `delete-file'."
  :tags '(:delete)
  (let (invalidated)
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (_vec method _params)
                 (should (equal method "file.delete"))
                 (signal 'file-missing '("RPC" "No such file" "/tmp/missing"))))
              ((symbol-function 'tramp-rpc--invalidate-cache-for-path)
               (lambda (filename) (setq invalidated filename))))
      (tramp-rpc-handle-delete-file "/rpc:mock:/tmp/missing" nil)
      (should (equal invalidated "/rpc:mock:/tmp/missing")))))

(ert-deftest tramp-rpc-mock-test-move-file-to-trash-fallback-bypasses-advice ()
  "The trash fallback must not re-enter TRAMP-RPC's `:around' advice."
  :tags '(:delete)
  (let* ((called nil)
         (tramp-rpc--fallback-move-file-to-trash-fn
          (lambda (filename)
            (setq called filename)
            'fallback)))
    (cl-letf (((symbol-function 'move-file-to-trash)
               (lambda (&rest _args)
                 (error "TRAMP-RPC advice was re-entered"))))
      (should (eq (tramp-rpc--fallback-move-file-to-trash
                   "/rpc:mock:/tmp/file")
                  'fallback))
      (should (equal called "/rpc:mock:/tmp/file"))))
  ;; Also verify the `:around' advice binds fallback to orig-fun cleanly.
  (let ((orig-called nil))
    (cl-letf (((symbol-function 'tramp-rpc-handle-move-file-to-trash)
               (lambda (filename)
                 (tramp-rpc--fallback-move-file-to-trash filename))))
      (should (eq (tramp-rpc--move-file-to-trash-advice
                   (lambda (fn) (setq orig-called fn) 'from-orig)
                   "/rpc:mock:/tmp/file")
                  'from-orig))
      (should (equal orig-called "/rpc:mock:/tmp/file")))))

(ert-deftest tramp-rpc-mock-test-move-file-to-trash-regular-file-local-trash ()
  "Test optimized `move-file-to-trash' copies a remote file to local trash."
  :tags '(:delete)
  (let* ((trash-root (make-temp-file "tramp-rpc-trash" t))
         (trash-directory trash-root)
         (stat `((type . "file")
                 (mode . ,(logior #o100000 #o640))
                 (mtime . 1700000000)))
         calls)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--call-file-stat)
                   (lambda (_vec localname &optional lstat)
                     (should (equal localname "/tmp/file"))
                     (should lstat)
                     stat))
                  ((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method _params)
                     (push method calls)
                     (pcase method
                       ("file.read" '((content . "payload")))
                       ("file.delete" t)
                       (_ (error "Unexpected RPC method: %s" method)))))
                  ((symbol-function 'tramp-rpc--invalidate-cache-for-path) #'ignore)
                  ((symbol-function 'tramp-flush-file-properties) #'ignore)
                  ((symbol-function 'tramp-flush-directory-properties) #'ignore))
          (tramp-rpc-handle-move-file-to-trash "/rpc:mock:/tmp/file")
          (should (equal (sort calls #'string<) '("file.delete" "file.read")))
          (should (file-exists-p (expand-file-name "file" trash-root)))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally (expand-file-name "file" trash-root))
            (should (equal (buffer-string) "payload"))))
      (delete-directory trash-root t))))

(ert-deftest tramp-rpc-mock-test-move-file-to-trash-symlink-local-trash ()
  "Test optimized `move-file-to-trash' recreates symlinks without file.read."
  :tags '(:delete)
  (let* ((trash-root (make-temp-file "tramp-rpc-trash" t))
         (trash-directory trash-root)
         (stat '((type . "symlink")
                 (link_target . "../target")
                 (mode . 41471)
                 (mtime . 1700000000)))
         calls)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--call-file-stat)
                   (lambda (&rest _args) stat))
                  ((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method _params)
                     (push method calls)
                     (pcase method
                       ("file.delete" t)
                       (_ (error "Unexpected RPC method: %s" method)))))
                  ((symbol-function 'tramp-rpc--invalidate-cache-for-path) #'ignore)
                  ((symbol-function 'tramp-flush-file-properties) #'ignore)
                  ((symbol-function 'tramp-flush-directory-properties) #'ignore))
          (tramp-rpc-handle-move-file-to-trash "/rpc:mock:/tmp/link")
          (should (equal calls '("file.delete")))
          (should (equal (file-symlink-p (expand-file-name "link" trash-root))
                         "../target")))
      (delete-directory trash-root t))))

(ert-deftest tramp-rpc-mock-test-move-file-to-trash-directory-local-trash ()
  "Test optimized `move-file-to-trash' recursively copies small directories."
  :tags '(:delete)
  (let* ((trash-root (make-temp-file "tramp-rpc-trash" t))
         (trash-directory trash-root)
         (dir-stat `((type . "directory")
                     (mode . ,(logior #o040000 #o755))
                     (mtime . 1700000000)))
         (file-stat `((type . "file")
                      (mode . ,(logior #o100000 #o644))
                      (mtime . 1700000000)))
         (link-stat '((type . "symlink")
                      (link_target . "a.txt")
                      (mode . 41471)
                      (mtime . 1700000000)))
         calls)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--call-file-stat)
                   (lambda (&rest _args) dir-stat))
                  ((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method params)
                     (push method calls)
                     (pcase method
                       ("dir.list"
                        (should (eq (alist-get 'include_attrs params) t))
                        (should (eq (alist-get 'include_hidden params) t))
                        (pcase (tramp-rpc-mock-test--bytes-string
                                (alist-get 'path params))
                          ("/tmp/dir"
                           `(((name . ".") (type . "directory") (attrs . ,dir-stat))
                             ((name . "..") (type . "directory") (attrs . ,dir-stat))
                             ((name . "a.txt") (type . "file") (attrs . ,file-stat))
                             ((name . "link") (type . "symlink") (attrs . ,link-stat))
                             ((name . "sub") (type . "directory") (attrs . ,dir-stat))))
                          ("/tmp/dir/sub"
                           `(((name . ".") (type . "directory") (attrs . ,dir-stat))
                             ((name . "..") (type . "directory") (attrs . ,dir-stat))
                             ((name . "b.txt") (type . "file") (attrs . ,file-stat))))
                          (_ (error "Unexpected dir.list path: %S" params))))
                       ("dir.remove" t)
                       (_ (error "Unexpected RPC method: %s" method)))))
                  ((symbol-function 'tramp-rpc--call-batch)
                   (lambda (_vec requests)
                     (mapcar (lambda (request)
                               (pcase (tramp-rpc-mock-test--bytes-string
                                       (alist-get 'path (cdr request)))
                                 ("/tmp/dir/a.txt" '((content . "root")))
                                 ("/tmp/dir/sub/b.txt" '((content . "child")))
                                 (_ (error "Unexpected batch request: %S" request))))
                             requests)))
                  ((symbol-function 'tramp-rpc--invalidate-cache-for-path) #'ignore)
                  ((symbol-function 'tramp-flush-file-properties) #'ignore)
                  ((symbol-function 'tramp-flush-directory-properties) #'ignore))
          (tramp-rpc-handle-move-file-to-trash "/rpc:mock:/tmp/dir")
          (let ((dest (expand-file-name "dir" trash-root)))
            (should (file-directory-p dest))
            (should (equal (file-symlink-p (expand-file-name "link" dest)) "a.txt"))
            (with-temp-buffer
              (insert-file-contents-literally (expand-file-name "a.txt" dest))
              (should (equal (buffer-string) "root")))
            (with-temp-buffer
              (insert-file-contents-literally (expand-file-name "sub/b.txt" dest))
              (should (equal (buffer-string) "child"))))
          (should (member "dir.remove" calls)))
      (delete-directory trash-root t))))

(ert-deftest tramp-rpc-mock-test-move-file-to-trash-unsupported-cleans-up ()
  "Test unsupported optimized trash removes partial copy before fallback."
  :tags '(:delete)
  (let* ((trash-root (make-temp-file "tramp-rpc-trash" t))
         (trash-directory trash-root)
         (dir-stat `((type . "directory")
                     (mode . ,(logior #o040000 #o755))
                     (mtime . 1700000000)))
         fallback-called)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--call-file-stat)
                   (lambda (&rest _args) dir-stat))
                  ((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method params)
                     (pcase method
                       ("dir.list"
                        (should (eq (alist-get 'include_attrs params) t))
                        (should (eq (alist-get 'include_hidden params) t))
                        '(((name . "socket")
                           (type . "socket")
                           (attrs . ((type . "socket"))))))
                       ((or "dir.remove" "file.delete")
                        (error "Remote source must not be deleted on fallback"))
                       (_ (error "Unexpected RPC method: %s" method)))))
                  ((symbol-function 'tramp-rpc--fallback-move-file-to-trash)
                   (lambda (filename)
                     (setq fallback-called filename)
                     (should-not (file-exists-p (expand-file-name "dir" trash-root)))
                     'fallback)))
          (should (eq (tramp-rpc-handle-move-file-to-trash "/rpc:mock:/tmp/dir")
                      'fallback))
          (should (equal fallback-called "/rpc:mock:/tmp/dir"))
          (should-not (file-exists-p (expand-file-name "dir" trash-root))))
      (delete-directory trash-root t))))

(ert-deftest tramp-rpc-mock-test-move-file-to-trash-copy-failure-cleans-up ()
  "Test ordinary optimized trash copy failures clean up and re-signal."
  :tags '(:delete)
  (let* ((trash-root (make-temp-file "tramp-rpc-trash" t))
         (trash-directory trash-root)
         (stat `((type . "file")
                 (mode . ,(logior #o100000 #o640))
                 (mtime . 1700000000)))
         remote-delete-called fallback-called)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--call-file-stat)
                   (lambda (&rest _args) stat))
                  ((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method _params)
                     (pcase method
                       ("file.read" '((content . "payload")))
                       ("file.delete" (setq remote-delete-called t))
                       (_ (error "Unexpected RPC method: %s" method)))))
                  ((symbol-function 'tramp-rpc--write-local-trash-file)
                   (lambda (filename _content _stat)
                     (with-temp-file filename
                       (insert "partial"))
                     (signal 'file-error '("local write failed"))))
                  ((symbol-function 'tramp-rpc--fallback-move-file-to-trash)
                   (lambda (&rest _args) (setq fallback-called t))))
          (should-error (tramp-rpc-handle-move-file-to-trash "/rpc:mock:/tmp/file")
                        :type 'file-error)
          (should-not (file-exists-p (expand-file-name "file" trash-root)))
          (should-not remote-delete-called)
          (should-not fallback-called))
      (delete-directory trash-root t))))

(ert-deftest tramp-rpc-mock-test-move-file-to-trash-delete-failure-cleans-up ()
  "Test remote delete failures clean up the local trash copy and re-signal."
  :tags '(:delete)
  (let* ((trash-root (make-temp-file "tramp-rpc-trash" t))
         (trash-directory trash-root)
         (stat `((type . "file")
                 (mode . ,(logior #o100000 #o640))
                 (mtime . 1700000000)))
         fallback-called)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--call-file-stat)
                   (lambda (&rest _args) stat))
                  ((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method _params)
                     (pcase method
                       ("file.read" '((content . "payload")))
                       ("file.delete" (signal 'file-error '("remote delete failed")))
                       (_ (error "Unexpected RPC method: %s" method)))))
                  ((symbol-function 'tramp-rpc--fallback-move-file-to-trash)
                   (lambda (&rest _args) (setq fallback-called t))))
          (should-error (tramp-rpc-handle-move-file-to-trash "/rpc:mock:/tmp/file")
                        :type 'file-error)
          (should-not (file-exists-p (expand-file-name "file" trash-root)))
          (should-not fallback-called))
      (delete-directory trash-root t))))

(ert-deftest tramp-rpc-mock-test-move-file-to-trash-directory-bounds-batches ()
  "Test optimized directory trash reads regular files in bounded batches."
  :tags '(:delete)
  (let* ((trash-root (make-temp-file "tramp-rpc-trash" t))
         (trash-directory trash-root)
         (dir-stat `((type . "directory")
                     (mode . ,(logior #o040000 #o755))
                     (mtime . 1700000000)))
         (file-stat `((type . "file")
                      (mode . ,(logior #o100000 #o644))
                      (mtime . 1700000000)))
         (file-count (1+ tramp-rpc--trash-read-batch-size))
         (names (cl-loop for i below file-count collect (format "file-%02d" i)))
         batch-sizes)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--call-file-stat)
                   (lambda (&rest _args) dir-stat))
                  ((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method params)
                     (pcase method
                       ("dir.list"
                        (should (eq (alist-get 'include_attrs params) t))
                        (should (eq (alist-get 'include_hidden params) t))
                        (append
                         `(((name . ".") (type . "directory") (attrs . ,dir-stat))
                           ((name . "..") (type . "directory") (attrs . ,dir-stat)))
                         (mapcar (lambda (name)
                                   `((name . ,name) (type . "file") (attrs . ,file-stat)))
                                 names)))
                       ("dir.remove" t)
                       (_ (error "Unexpected RPC method: %s" method)))))
                  ((symbol-function 'tramp-rpc--call-batch)
                   (lambda (_vec requests)
                     (push (length requests) batch-sizes)
                     (mapcar (lambda (request)
                               `((content . ,(format "content:%s"
                                              (file-name-nondirectory
                                               (tramp-rpc-mock-test--bytes-string
                                                (alist-get 'path (cdr request))))))))
                             requests)))
                  ((symbol-function 'tramp-rpc--invalidate-cache-for-path) #'ignore)
                  ((symbol-function 'tramp-flush-file-properties) #'ignore)
                  ((symbol-function 'tramp-flush-directory-properties) #'ignore))
          (tramp-rpc-handle-move-file-to-trash "/rpc:mock:/tmp/dir")
          (should (equal (nreverse batch-sizes)
                         (list tramp-rpc--trash-read-batch-size 1)))
          (dolist (name names)
            (should (file-exists-p (expand-file-name name
                                                     (expand-file-name "dir" trash-root))))))
      (delete-directory trash-root t))))

(ert-deftest tramp-rpc-mock-test-trash-small-file-growth-retries-chunked ()
  "A small trash file that grows past the RPC limit is retried chunked."
  :tags '(:delete)
  (let* ((dest (make-temp-file "tramp-rpc-trash-copy" t))
         (tramp-rpc--file-read-chunk-size 4)
         (dir-stat '((type . "directory") (mode . 16877)))
         (file-stat '((type . "file") (size . 1) (mode . 33188)))
         retry-called)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--cached-system-info)
                   (lambda (_vec) '((max_read_chunk_bytes . 4))))
                  ((symbol-function 'tramp-rpc--call-file-stat)
                   (lambda (&rest _)
                     (ert-fail "Chunked retry must use its read size snapshot")))
                  ((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method _params &rest _)
                     (pcase method
                       ("dir.list"
                        `(((name . "grown") (type . "file")
                           (attrs . ,file-stat))))
                       ("file.read"
                        (setq retry-called t)
                        '((content . "data") (file_size . 4)))
                       (_ (error "Unexpected RPC method: %s" method)))))
                  ((symbol-function 'tramp-rpc--call-batch)
                   (lambda (_vec _requests)
                     '((:error -32602 :message "file grew")))))
          (tramp-rpc--copy-remote-trash-directory-to-local
           'vec "/tmp/source" (expand-file-name "copied" dest) dir-stat)
          (should retry-called)
          (should (equal (with-temp-buffer
                           (insert-file-contents-literally
                            (expand-file-name "copied/grown" dest))
                           (buffer-string))
                         "data")))
      (delete-directory dest t))))

(ert-deftest tramp-rpc-mock-test-delete-file-trash-can-be-inhibited ()
  "Test `remote-file-name-inhibit-delete-by-moving-to-trash' forces unlink."
  :tags '(:delete)
  (let ((delete-by-moving-to-trash t)
        (remote-file-name-inhibit-delete-by-moving-to-trash t)
        moved method)
    (cl-letf (((symbol-function 'move-file-to-trash)
               (lambda (filename) (setq moved filename)))
              ((symbol-function 'tramp-rpc--call)
               (lambda (_vec m _params) (setq method m))))
      (tramp-rpc-handle-delete-file "/rpc:mock:/tmp/file" 'trash)
      (should-not moved)
      (should (equal method "file.delete")))))

(ert-deftest tramp-rpc-mock-test-delete-directory-trash-can-be-inhibited ()
  "Test inhibited trash makes `delete-directory' call remote remove."
  :tags '(:delete)
  (let ((delete-by-moving-to-trash t)
        (remote-file-name-inhibit-delete-by-moving-to-trash t)
        moved method)
    (cl-letf (((symbol-function 'move-file-to-trash)
               (lambda (filename) (setq moved filename)))
              ((symbol-function 'tramp-rpc--call)
               (lambda (_vec m _params) (setq method m))))
      (tramp-rpc-handle-delete-directory "/rpc:mock:/tmp/dir" 'recursive 'trash)
      (should-not moved)
      (should (equal method "dir.remove")))))

(ert-deftest tramp-rpc-mock-test-deploy-normalize-hops-mixed ()
  "Test hop normalization with mixed methods."
  :tags '(:multi-hop)
  (should (equal (tramp-rpc-deploy--normalize-hops "rpc:hop1|ssh:hop2|")
                 "ssh:hop1|ssh:hop2|")))

(ert-deftest tramp-rpc-mock-test-deploy-normalize-hops-with-user ()
  "Test hop normalization preserves user@host."
  :tags '(:multi-hop)
  (should (equal (tramp-rpc-deploy--normalize-hops "rpc:admin@gateway|")
                 "ssh:admin@gateway|")))

(ert-deftest tramp-rpc-mock-test-deploy-bootstrap-vec-preserves-hop ()
  "Test that bootstrap vec preserves and normalizes hops."
  :tags '(:multi-hop)
  (let* ((vec (tramp-dissect-file-name "/rpc:gateway|rpc:user@target:/path"))
         (bootstrap (tramp-rpc-deploy--bootstrap-vec vec)))
    ;; Method should be the bootstrap method (default: scp)
    (should (equal (tramp-file-name-method bootstrap)
                   tramp-rpc-deploy-bootstrap-method))
    ;; Host and user should be preserved
    (should (equal (tramp-file-name-host bootstrap) "target"))
    (should (equal (tramp-file-name-user bootstrap) "user"))
    ;; Hop should be present and normalized (rpc -> ssh)
    (let ((hop (tramp-file-name-hop bootstrap)))
      (should hop)
      (should (string-match-p "ssh:" hop))
      (should-not (string-match-p "rpc:" hop)))))

(ert-deftest tramp-rpc-mock-test-deploy-binary-id-release-default ()
  "Test that non-git installs keep using the release version as binary id."
  :tags '(:deploy)
  (let ((tramp-rpc-deploy-source-directory nil)
        (tramp-rpc-deploy-git-build-policy 'auto))
    (should (equal (tramp-rpc-deploy--binary-id)
                   tramp-rpc-deploy-version))
    (should (string-suffix-p
             (format "tramp-rpc-server-%s" tramp-rpc-deploy-version)
             (tramp-rpc-deploy-expected-binary-localname)))))

(ert-deftest tramp-rpc-mock-test-deploy-source-directory-warning ()
  "Test source directory warnings explain release-id fallback."
  :tags '(:deploy)
  (let ((dir (make-temp-file "tramp-rpc-build" t)))
    (unwind-protect
        (let ((tramp-rpc-deploy-source-directory dir)
              (tramp-rpc-deploy-git-build-policy 'auto))
          (should (string-match-p
                   "does not contain Cargo.toml and server/"
                   (tramp-rpc-deploy--source-directory-warning))))
      (delete-directory dir t))))

(ert-deftest tramp-rpc-mock-test-deploy-default-source-follows-elc-source-symlink ()
  "Test default source directory follows straight-style .el symlinks."
  :tags '(:deploy)
  (let* ((dir (make-temp-file "tramp-rpc-straight" t))
         (repo (expand-file-name "straight/repos/emacs-tramp-rpc" dir))
         (build (expand-file-name "straight/build/tramp-rpc" dir))
         (repo-lisp (expand-file-name "lisp" repo))
         (repo-file (expand-file-name "tramp-rpc-deploy.el" repo-lisp))
         (build-el (expand-file-name "tramp-rpc-deploy.el" build))
         (build-elc (expand-file-name "tramp-rpc-deploy.elc" build)))
    (unwind-protect
        (progn
          (make-directory repo-lisp t)
          (make-directory build t)
          (with-temp-file repo-file
            (insert ";; source\n"))
          (make-symbolic-link repo-file build-el)
          (with-temp-file build-elc
            (insert ";; compiled\n"))
          (let ((load-file-name build-elc))
            (should (equal (file-name-as-directory
                            (tramp-rpc-deploy--default-source-directory))
                           (file-name-as-directory repo)))))
      (delete-directory dir t))))

(ert-deftest tramp-rpc-mock-test-deploy-default-source-finds-flat-package ()
  "Test default source directory finds Rust sources in a flat package."
  :tags '(:deploy)
  (let* ((dir (make-temp-file "tramp-rpc-package" t))
         (source (expand-file-name "tramp-rpc-deploy.el" dir)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "server" dir))
          (with-temp-file (expand-file-name "Cargo.toml" dir))
          (with-temp-file source
            (insert ";; source\n"))
          (let ((load-file-name source))
            (should (equal (file-name-as-directory
                            (tramp-rpc-deploy--default-source-directory))
                           (file-name-as-directory dir)))))
      (delete-directory dir t))))

(ert-deftest tramp-rpc-mock-test-deploy-git-install-ask-without-cargo ()
  "Test the git install prompt offers download but not build without Cargo."
  :tags '(:deploy)
  (let ((tramp-rpc-deploy--plan (tramp-rpc-deploy--make-plan :prompt t))
        prompt choices)
    (cl-letf (((symbol-function 'tramp-rpc-deploy--cargo-available-p)
               #'ignore)
              ((symbol-function 'read-char-choice)
               (lambda (text allowed)
                 (setq prompt text
                       choices allowed)
                 ?d)))
      (should (eq (tramp-rpc-deploy--ask-git-install-action "x86_64-linux")
                  'download))
      (should (equal choices '(?d ?s)))
      (should (string-match-p "Cargo was not found" prompt))
      (should (string-match-p "may not exactly match" prompt)))))

(ert-deftest tramp-rpc-mock-test-deploy-git-install-ask-build-available ()
  "Test the git install prompt offers a source build when available."
  :tags '(:deploy)
  (let ((tramp-rpc-deploy--plan (tramp-rpc-deploy--make-plan :prompt t))
        choices)
    (cl-letf (((symbol-function 'tramp-rpc-deploy--cargo-available-p)
               #'always)
              ((symbol-function 'tramp-rpc-deploy--can-build-for-arch-p)
               #'always)
              ((symbol-function 'read-char-choice)
               (lambda (_text allowed)
                 (setq choices allowed)
                 ?b)))
      (should (eq (tramp-rpc-deploy--ask-git-install-action "x86_64-linux")
                  'build))
      (should (equal choices '(?d ?b ?s))))))

(ert-deftest tramp-rpc-mock-test-deploy-git-install-never-prompts-implicitly ()
  "Test automatic deployment reports the explicit install command."
  :tags '(:deploy)
  (let ((tramp-rpc-deploy--plan nil))
    (let ((err (should-error
                (tramp-rpc-deploy--ask-git-install-action "x86_64-linux")
                :type 'remote-file-error)))
      (should (string-match-p "tramp-rpc-deploy-install-binary"
                              (error-message-string err))))))

(defmacro tramp-rpc-mock-test--with-deploy-stubs (record &rest body)
  "Run BODY with deploy stubs recording per-deploy flags into RECORD.
Each entry is (HOST ALLOW-PROMPT FORCE-OBTAIN AUTO-DEPLOY)."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'tramp-rpc-deploy--bootstrap-vec)
              (lambda (vec) vec))
             ((symbol-function 'tramp-rpc-deploy--remote-binary-exists-p)
              #'always)
             ((symbol-function 'tramp-rpc-deploy--remote-binary-path)
              (lambda (vec)
                (tramp-make-tramp-file-name vec "/tmp/tramp-rpc-server")))
             ((symbol-function 'tramp-rpc-deploy--remote-binary-matches-p)
              (lambda (vec _binary)
                (push (list (tramp-file-name-host vec)
                            (tramp-rpc-deploy-plan-prompt tramp-rpc-deploy--plan)
                            (tramp-rpc-deploy-plan-force tramp-rpc-deploy--plan)
                            (eq 'auto (tramp-rpc-deploy-plan-mode tramp-rpc-deploy--plan)))
                      ,record)
                t))
             ((symbol-function 'tramp-rpc-deploy--detect-remote-arch)
              (lambda (_vec) "x86_64-linux"))
             ((symbol-function 'tramp-rpc-deploy--ensure-local-binary)
              (lambda (_arch) "/tmp/local-server"))
             ((symbol-function 'tramp-rpc-deploy--transfer-binary)
              (lambda (vec _binary)
                (push (list (tramp-file-name-host vec)
                            (tramp-rpc-deploy-plan-prompt tramp-rpc-deploy--plan)
                            (tramp-rpc-deploy-plan-force tramp-rpc-deploy--plan)
                            (eq 'auto (tramp-rpc-deploy-plan-mode tramp-rpc-deploy--plan)))
                      ,record)
                (tramp-make-tramp-file-name vec "/tmp/tramp-rpc-server"))))
     ,@body))

(ert-deftest tramp-rpc-mock-test-deploy-install-host-prompt-uses-initial-input ()
  "Read a host after `/rpc:', without inserting the local directory."
  :tags '(:deploy)
  (let ((tramp-rpc-deploy-never-deploy nil)
        (default-directory temporary-file-directory)
        (insert-default-directory t)
        (read-file-name-function nil)
        (minibuffer-setup-hook nil)
        target)
    ;; Use the real filename reader; only replace the minibuffer interaction.
    (cl-letf (((symbol-function 'read-from-minibuffer)
               (lambda (_prompt initial &rest _)
                 (with-temp-buffer
                   (insert (car initial))
                   (goto-char (cdr initial))
                   (run-hooks 'minibuffer-setup-hook)
                   (should (equal (buffer-string) "/rpc:"))
                   (should (= (point) (point-max)))
                   (insert "username@final-host:/")
                   (buffer-string))))
              ((symbol-function 'read-string)
               (lambda (&rest _)
                 (error "Host prompt lost TRAMP completion")))
              ((symbol-function 'tramp-rpc-deploy-ensure-binary)
               (lambda (vec _plan)
                 (setq target vec)
                 "/tmp/tramp-rpc-server")))
      (call-interactively #'tramp-rpc-deploy-install-binary))
    (should (equal (tramp-file-name-user target) "username"))
    (should (equal (tramp-file-name-host target) "final-host"))
    (should (equal (tramp-file-name-localname target) "/"))))

(ert-deftest tramp-rpc-mock-test-deploy-install-ssh-config-host-completion ()
  "TRAMP completes an SSH-config alias without contacting the remote."
  :tags '(:deploy)
  (let ((config (make-temp-file "tramp-rpc-ssh-config")))
    (unwind-protect
        (progn
          (with-temp-file config
            (insert "Host final-host\n  HostName final.invalid\n"
                    "  ProxyJump proxy-host\n"))
          (cl-letf (((symbol-function 'tramp-get-completion-function)
                     (lambda (_method)
                       (list (list #'tramp-parse-sconfig config)))))
            (should (member "rpc:final-host:"
                            (tramp-completion-handle-file-name-all-completions
                             "rpc:fin" "/")))))
      (delete-file config))))

(ert-deftest tramp-rpc-mock-test-deploy-install-command-overrides-auto-deploy ()
  "Test explicit installation enables prompts, forcing, and deployment."
  :tags '(:deploy)
  (let ((vec (tramp-dissect-file-name "/rpc:user@target:/"))
        (tramp-rpc-deploy-auto-deploy nil)
        (tramp-rpc-deploy-never-deploy nil)
        (deploys nil))
    (tramp-rpc-mock-test--with-deploy-stubs deploys
      (tramp-rpc-deploy-install-binary vec t))
    (should (equal deploys '(("target" t t t))))
    (should-not tramp-rpc-deploy--plan)
    (should-not tramp-rpc-deploy-auto-deploy)))

(ert-deftest tramp-rpc-mock-test-deploy-install-flags-scoped-to-target ()
  "Test reentrant deploys for other remotes stay automatic and unforced."
  :tags '(:deploy)
  (let ((vec (tramp-dissect-file-name "/rpc:user@target:/"))
        (other (tramp-dissect-file-name "/rpc:user@other:/"))
        (tramp-rpc-deploy-auto-deploy t)
        (tramp-rpc-deploy-never-deploy nil)
        (deploys nil))
    (let ((tramp-rpc-deploy--plan (tramp-rpc-deploy-plan vec t t)))
      (tramp-rpc-mock-test--with-deploy-stubs deploys
        (tramp-rpc-deploy-ensure-binary other)))
    (should (equal deploys '(("other" nil nil t))))))

(ert-deftest tramp-rpc-mock-test-deploy-install-auto-deploy-does-not-leak ()
  "Test the explicit auto-deploy override is invisible to other remotes."
  :tags '(:deploy)
  (let ((vec (tramp-dissect-file-name "/rpc:user@target:/"))
        (other (tramp-dissect-file-name "/rpc:user@other:/"))
        (tramp-rpc-deploy-never-deploy nil)
        (deploys nil))
    ;; Explicit permissions live in a target-scoped plan, leaving the user's
    ;; disabled auto-deploy setting intact for a reentrant operation.
    (let ((tramp-rpc-deploy-auto-deploy nil)
          (tramp-rpc-deploy--plan (tramp-rpc-deploy-plan vec t)))
      (tramp-rpc-mock-test--with-deploy-stubs deploys
        (tramp-rpc-deploy-ensure-binary other)))
    (should (equal deploys '(("other" nil nil nil))))))

(ert-deftest tramp-rpc-mock-test-deploy-install-command-rejects-never-deploy ()
  "Test explicit installation respects the absolute deployment prohibition."
  :tags '(:deploy)
  (let ((tramp-rpc-deploy-never-deploy t))
    (should-error (tramp-rpc-deploy-install-binary
                   (tramp-dissect-file-name "/rpc:user@target:/"))
                  :type 'user-error)))

(ert-deftest tramp-rpc-mock-test-deploy-force-replaces-cached-binary ()
  "Test a forced install obtains a new artifact instead of reusing cache."
  :tags '(:deploy)
  (let ((binary (make-temp-file "tramp-rpc-cached"))
        (replacement "replacement")
        (tramp-rpc-deploy--plan (tramp-rpc-deploy--make-plan :force t)))
    (unwind-protect
        (progn
          (set-file-modes binary #o755)
          (cl-letf (((symbol-function 'tramp-rpc-deploy--bundled-binary-path)
                     #'ignore)
                    ((symbol-function 'tramp-rpc-deploy--source-build-output-path)
                     #'ignore)
                    ((symbol-function 'tramp-rpc-deploy--local-cache-path)
                     (lambda (_arch) binary))
                    ((symbol-function 'tramp-rpc-deploy--obtain-methods)
                     (lambda (_arch) '(download)))
                    ((symbol-function 'tramp-rpc-deploy--download-binary)
                     (lambda (_arch) replacement)))
            (should (equal (tramp-rpc-deploy--ensure-local-binary
                            "x86_64-linux")
                           replacement))))
      (delete-file binary))))

(ert-deftest tramp-rpc-mock-test-deploy-git-obtain-method-follows-policy ()
  "Test strict build bypasses the prompt while auto uses its answer."
  :tags '(:deploy)
  (cl-letf (((symbol-function 'tramp-rpc-deploy--use-source-binary-id-p)
             #'always))
    (let ((tramp-rpc-deploy-git-build-policy 'auto))
      (cl-letf (((symbol-function 'tramp-rpc-deploy--git-install-action)
                 (lambda (_arch) 'download)))
        (should (equal (tramp-rpc-deploy--obtain-methods "x86_64-linux")
                       '(download)))))
    (let ((tramp-rpc-deploy-git-build-policy 'build))
      (cl-letf (((symbol-function 'tramp-rpc-deploy--git-install-action)
                 (lambda (_arch) (ert-fail "Strict build prompted"))))
        (should (equal (tramp-rpc-deploy--obtain-methods "x86_64-linux")
                       '(build)))))))

(ert-deftest tramp-rpc-mock-test-deploy-release-checksum-is-strict ()
  "Test checksum metadata contains exactly one matching sha256sum record."
  :tags '(:deploy)
  (let* ((asset "server.tar.gz")
         (digest (make-string 64 ?a)))
    (should (equal (tramp-rpc-deploy--release-checksum
                    (format "%s  %s\n" digest asset) asset)
                   digest))
    (should-error
     (tramp-rpc-deploy--release-checksum "abcd  server.tar.gz\n" asset)
     :type 'remote-file-error)
    (should-error
     (tramp-rpc-deploy--release-checksum
      (format "%s  other.tar.gz\n" digest) asset)
     :type 'remote-file-error)
    (should-error
     (tramp-rpc-deploy--release-checksum
      (format "%s  %s\n%s  other.tar.gz\n" digest asset digest) asset)
     :type 'remote-file-error)))

(ert-deftest tramp-rpc-mock-test-deploy-download-parses-lf-only-response ()
  "Test `tramp-rpc-deploy--download-file' parses LF-only HTTP responses.

GitHub's release-assets server (release-assets.githubusercontent.com)
returns headers terminated by bare LF (no CRLF).  The header/body
separator must be located without relying on a `^'-anchored regexp,
which fails to match an empty line in Emacs.  Regression test for
issue #268 (0.13 fails to download prebuilt binary)."
  :tags '(:deploy)
  (let* ((body "310a9545a07d9848d1125fda930ddba9f219def7bec9d94ab5965d072a8caa0c  server.tar.gz\n")
         (dest (make-temp-file "tramp-rpc-download"))
         (resp-buf (generate-new-buffer " *tramp-rpc-mock-http*")))
    (unwind-protect
        (cl-letf (((symbol-function 'url-retrieve-synchronously)
                   (lambda (&rest _args)
                     (with-current-buffer resp-buf
                       (erase-buffer)
                       (set-buffer-multibyte nil)
                       ;; LF-only headers, exactly as GitHub's release
                       ;; assets server emits them.
                       (insert "HTTP/1.1 200 OK\n"
                               "Content-Length: 123\n"
                               "Content-Type: application/octet-stream\n"
                               "\n"
                               body))
                     resp-buf)))
          (should (tramp-rpc-deploy--download-file
                   "https://example.invalid/server.tar.gz.sha256" dest))
          (should (equal (with-temp-buffer
                           (insert-file-contents-literally dest)
                           (buffer-string))
                         body)))
      (delete-file dest)
      (when (buffer-live-p resp-buf) (kill-buffer resp-buf)))))

(ert-deftest tramp-rpc-mock-test-deploy-download-requires-checksum ()
  "Test release artifacts are rejected when checksum retrieval fails."
  :tags '(:deploy)
  (let ((cache (make-temp-file "tramp-rpc-cache" t)))
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc-deploy--local-cache-path)
                   (lambda (_arch) (expand-file-name "server" cache)))
                  ((symbol-function 'tramp-rpc-deploy--download-file)
                   #'ignore)
                  ((symbol-function 'tramp-rpc-deploy--extract-tarball)
                   (lambda (&rest _args)
                     (ert-fail "Unverified artifact was extracted"))))
          (should-error
           (tramp-rpc-deploy--download-binary "x86_64-linux")
           :type 'remote-file-error))
      (delete-directory cache t))))

(ert-deftest tramp-rpc-mock-test-deploy-cached-binary-does-not-prompt ()
  "Test a usable cache is returned before resolving interactive policy."
  :tags '(:deploy)
  (let ((binary (make-temp-file "tramp-rpc-cached")))
    (unwind-protect
        (progn
          (set-file-modes binary #o755)
          (cl-letf (((symbol-function 'tramp-rpc-deploy--bundled-binary-path)
                     #'ignore)
                    ((symbol-function 'tramp-rpc-deploy--source-build-output-path)
                     #'ignore)
                    ((symbol-function 'tramp-rpc-deploy--local-cache-path)
                     (lambda (_arch) binary))
                    ((symbol-function 'tramp-rpc-deploy--use-source-binary-id-p)
                     #'always)
                    ((symbol-function 'tramp-rpc-deploy--cached-binary-trusted-p)
                     #'always)
                    ((symbol-function 'tramp-rpc-deploy--obtain-methods)
                     (lambda (_arch)
                       (ert-fail "Install policy was consulted for cached binary"))))
            (should (equal (tramp-rpc-deploy--ensure-local-binary
                            "x86_64-linux")
                           binary))))
      (delete-file binary))))

(ert-deftest tramp-rpc-mock-test-deploy-skips-stale-bundled-source-binary ()
  "Test source-id mode does not deploy stale bundled binaries."
  :tags '(:deploy)
  (let* ((dir (make-temp-file "tramp-rpc-source" t))
         (bundled-dir (expand-file-name "lisp/binaries" dir))
         (bundled (expand-file-name "x86_64-linux/tramp-rpc-server" bundled-dir))
         (built (expand-file-name "built-server" dir)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".git" dir))
          (make-directory (expand-file-name "server/src" dir) t)
          (make-directory (file-name-directory bundled) t)
          (with-temp-file (expand-file-name "Cargo.toml" dir)
            (insert "[workspace]\nmembers = [\"server\"]\n"))
          (with-temp-file (expand-file-name "server/src/main.rs" dir)
            (insert "fn main() {}\n"))
          (with-temp-file bundled
            (insert "stale bundled binary\n"))
          (set-file-modes bundled #o755)
          (set-file-times bundled (seconds-to-time 0))
          (let ((tramp-rpc-deploy-source-directory dir)
                (tramp-rpc-deploy-git-build-policy 'build)
                (tramp-rpc-deploy-bundled-binary-directory bundled-dir)
                (tramp-rpc-deploy-local-cache-directory
                 (expand-file-name "cache" dir)))
            (cl-letf (((symbol-function 'tramp-rpc-deploy--git-revision)
                       (lambda () "abcdef123456"))
                      ((symbol-function 'tramp-rpc-deploy--build-binary)
                       (lambda (_arch) built)))
              (should (equal (tramp-rpc-deploy--ensure-local-binary
                              "x86_64-linux")
                             built)))))
      (delete-directory dir t))))

(ert-deftest tramp-rpc-mock-test-deploy-binary-id-source-hash ()
  "Test that git checkouts key binary ids by server source content."
  :tags '(:deploy)
  (let ((dir (make-temp-file "tramp-rpc-source" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".git" dir))
          (make-directory (expand-file-name "server/src" dir) t)
          (with-temp-file (expand-file-name "Cargo.toml" dir)
            (insert "[package]\nname = \"tramp-rpc-server\"\n"))
          (let ((source (expand-file-name "server/src/main.rs" dir)))
            (with-temp-file source
              (insert "fn main() { 1; }\n"))
            (let ((tramp-rpc-deploy-source-directory dir)
                  (tramp-rpc-deploy-git-build-policy 'auto))
              (cl-letf (((symbol-function 'tramp-rpc-deploy--git-revision)
                         (lambda () "abcdef123456")))
                (let ((id1 (tramp-rpc-deploy--binary-id))
                      (mtime (file-attribute-modification-time
                              (file-attributes source))))
                  (should (string-prefix-p "git-abcdef123456-" id1))
                  (should-not (string-suffix-p "-build" id1))
                  (should (string-match-p
                           (concat "tramp-rpc-server-" (regexp-quote id1))
                           (tramp-rpc-deploy-expected-binary-localname)))
                  (let ((tramp-rpc-deploy-git-build-policy 'build))
                    (let ((build-id (tramp-rpc-deploy--binary-id)))
                      (should (string-suffix-p "-build" build-id))
                      (should-not (equal id1 build-id))))
                  ;; Equal-length content with the original timestamp must not
                  ;; reuse a metadata-only source identity.
                  (with-temp-file source
                    (insert "fn main() { 2; }\n"))
                  (set-file-times source mtime)
                  (should-not (equal id1 (tramp-rpc-deploy--binary-id))))))))
      (delete-directory dir t))))

(ert-deftest tramp-rpc-mock-test-deploy-source-hash-ignores-remote-default-directory ()
  "Source hashing must not reconnect through an inherited remote directory."
  :tags '(:deploy)
  (let ((dir (make-temp-file "tramp-rpc-source" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "server/src" dir) t)
          (with-temp-file (expand-file-name "Cargo.toml" dir)
            (insert "[workspace]\nmembers = [\"server\"]\n"))
          (with-temp-file (expand-file-name "server/src/main.rs" dir)
            (insert "fn main() {}\n"))
          (let ((tramp-rpc-deploy-source-directory dir)
                (default-directory "/rpc:must-not-connect:~/workspace/"))
            (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                       (lambda (&rest _args)
                         (ert-fail "Source hashing attempted a remote connection"))))
              (should (stringp (tramp-rpc-deploy--source-tree-hash))))))
      (delete-directory dir t))))

(ert-deftest tramp-rpc-mock-test-deploy-binary-id-release-policy ()
  "Test that release policy keeps version-keyed ids for git checkouts."
  :tags '(:deploy)
  (let ((dir (make-temp-file "tramp-rpc-source" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".git" dir))
          (make-directory (expand-file-name "server/src" dir) t)
          (with-temp-file (expand-file-name "Cargo.toml" dir)
            (insert "[workspace]\nmembers = [\"server\"]\n"))
          (with-temp-file (expand-file-name "server/src/main.rs" dir)
            (insert "fn main() {}\n"))
          (let ((tramp-rpc-deploy-source-directory dir)
                (tramp-rpc-deploy-git-build-policy 'release))
            (should (equal (tramp-rpc-deploy--binary-id)
                           tramp-rpc-deploy-version))))
      (delete-directory dir t))))

(ert-deftest tramp-rpc-mock-test-deploy-binary-id-ignores-lisp-files ()
  "Test that git binary ids only include files affecting the server build."
  :tags '(:deploy)
  (let ((dir (make-temp-file "tramp-rpc-source" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".git" dir))
          (make-directory (expand-file-name "server/src" dir) t)
          (make-directory (expand-file-name "lisp" dir) t)
          (with-temp-file (expand-file-name "Cargo.toml" dir)
            (insert "[workspace]\nmembers = [\"server\"]\n"))
          (with-temp-file (expand-file-name "server/src/main.rs" dir)
            (insert "fn main() {}\n"))
          (let ((tramp-rpc-deploy-source-directory dir)
                (tramp-rpc-deploy-git-build-policy 'auto))
            (cl-letf (((symbol-function 'tramp-rpc-deploy--git-revision)
                       (lambda () "abcdef123456")))
              (let ((id1 (tramp-rpc-deploy--binary-id)))
                (with-temp-file (expand-file-name "lisp/tramp-rpc.el" dir)
                  (insert ";; lisp-only change\n"))
                (should (equal id1 (tramp-rpc-deploy--binary-id)))))))
      (delete-directory dir t))))

(ert-deftest tramp-rpc-mock-test-deploy-extraction-rejects-links ()
  "Extracted symbolic and hard links cannot be promoted as the release binary."
  :tags '(:deploy)
  (let* ((dir (make-temp-file "tramp-rpc-extract" t))
         (dest (expand-file-name "dest" dir))
         (outside (expand-file-name "outside" dir))
         (binary (expand-file-name tramp-rpc-deploy-binary-name dest))
         process-args)
    (unwind-protect
        (progn
          (with-temp-file outside (insert "outside content"))
          (cl-letf (((symbol-function 'call-process)
                     (lambda (_program _infile _destination _display &rest args)
                       (setq process-args args)
                       (make-symbolic-link outside binary)
                       0)))
            (should-not (tramp-rpc-deploy--extract-tarball "archive.tar.gz" dest)))
          (delete-file binary)
          (cl-letf (((symbol-function 'call-process)
                     (lambda (&rest _args)
                       (add-name-to-file outside binary)
                       0)))
            (should-not (tramp-rpc-deploy--extract-tarball "archive.tar.gz" dest)))
          (should (equal process-args
                         (list "-xzf" "archive.tar.gz" "-C" dest "--"
                               tramp-rpc-deploy-binary-name)))
          (should (equal (with-temp-buffer
                           (insert-file-contents-literally outside)
                           (buffer-string))
                         "outside content")))
      (delete-directory dir t))))

(ert-deftest tramp-rpc-mock-test-deploy-remote-present-requires-regular-file ()
  "Remote presence rejects directories and symbolic links."
  :tags '(:deploy)
  (let ((vec (tramp-dissect-file-name "/scp:mock:/tmp/"))
        command)
    (cl-letf (((symbol-function 'tramp-rpc-deploy--remote-binary-path)
               (lambda (remote-vec)
                 (tramp-make-tramp-file-name remote-vec "/tmp/server")))
              ((symbol-function 'tramp-send-command-and-check)
               (lambda (_vec value) (setq command value) t)))
      (should (tramp-rpc-deploy--remote-binary-exists-p vec))
      (should (equal command
                     "test -f /tmp/server && ! test -L /tmp/server && test -x /tmp/server")))))

(ert-deftest tramp-rpc-mock-test-deploy-replaces-mismatched-existing-binary ()
  "An executable at the expected path is reused only after checksum verification."
  :tags '(:deploy)
  (let* ((vec (tramp-dissect-file-name "/ssh:host:/"))
         (tramp-rpc-deploy-never-deploy nil)
         (tramp-rpc-deploy-auto-deploy t)
         transferred)
    (cl-letf (((symbol-function 'tramp-rpc-deploy--bootstrap-vec)
               (lambda (_vec) vec))
              ((symbol-function 'tramp-rpc-deploy--remote-binary-path)
               (lambda (_vec) "/ssh:host:/tmp/tramp-rpc-server"))
              ((symbol-function 'tramp-rpc-deploy--remote-binary-exists-p)
               #'always)
              ((symbol-function 'tramp-rpc-deploy--detect-remote-arch)
               (lambda (_vec) "x86_64-linux"))
              ((symbol-function 'tramp-rpc-deploy--ensure-local-binary)
               (lambda (_arch) "/tmp/local-server"))
              ((symbol-function 'tramp-rpc-deploy--remote-binary-matches-p)
               #'ignore)
              ((symbol-function 'tramp-rpc-deploy--transfer-binary)
               (lambda (_vec local)
                 (setq transferred local)
                 "/ssh:host:/tmp/tramp-rpc-server")))
      (should (equal (tramp-rpc-deploy-ensure-binary vec)
                     "/tmp/tramp-rpc-server"))
      (should (equal transferred "/tmp/local-server")))))

(ert-deftest tramp-rpc-mock-test-deploy-reuses-existing-binary-without-local-artifact ()
  "An existing executable remains usable when local artifact acquisition fails."
  :tags '(:deploy)
  (let* ((vec (tramp-dissect-file-name "/ssh:host:/"))
         (tramp-rpc-deploy-never-deploy nil)
         (tramp-rpc-deploy-auto-deploy t)
         compared transferred)
    (cl-letf (((symbol-function 'tramp-rpc-deploy--bootstrap-vec)
               (lambda (_vec) vec))
              ((symbol-function 'tramp-rpc-deploy--remote-binary-path)
               (lambda (_vec) "/ssh:host:/tmp/tramp-rpc-server"))
              ((symbol-function 'tramp-rpc-deploy--remote-binary-exists-p)
               #'always)
              ((symbol-function 'tramp-rpc-deploy--detect-remote-arch)
               (lambda (_vec) "x86_64-linux"))
              ((symbol-function 'tramp-rpc-deploy--ensure-local-binary)
               (lambda (_arch) (signal 'remote-file-error '("artifact unavailable"))))
              ((symbol-function 'tramp-rpc-deploy--remote-binary-matches-p)
               (lambda (&rest _) (setq compared t)))
              ((symbol-function 'tramp-rpc-deploy--transfer-binary)
               (lambda (&rest _) (setq transferred t))))
      (should (equal (tramp-rpc-deploy-ensure-binary vec)
                     "/tmp/tramp-rpc-server"))
      (should-not compared)
      (should-not transferred))))

(ert-deftest tramp-rpc-mock-test-deploy-existing-binary-does-not-mask-programming-errors ()
  "Only artifact-availability failures permit unverified remote reuse."
  :tags '(:deploy)
  (let* ((vec (tramp-dissect-file-name "/ssh:host:/"))
         (tramp-rpc-deploy-never-deploy nil)
         (tramp-rpc-deploy-auto-deploy t))
    (cl-letf (((symbol-function 'tramp-rpc-deploy--bootstrap-vec)
               (lambda (_vec) vec))
              ((symbol-function 'tramp-rpc-deploy--remote-binary-path)
               (lambda (_vec) "/ssh:host:/tmp/tramp-rpc-server"))
              ((symbol-function 'tramp-rpc-deploy--remote-binary-exists-p)
               #'always)
              ((symbol-function 'tramp-rpc-deploy--detect-remote-arch)
               (lambda (_vec) "x86_64-linux"))
              ((symbol-function 'tramp-rpc-deploy--ensure-local-binary)
               (lambda (_arch) (error "unexpected implementation failure"))))
      (should-error (tramp-rpc-deploy-ensure-binary vec)
                    :type 'error))))

(ert-deftest tramp-rpc-mock-test-deploy-missing-binary-still-reports-local-artifact-failure ()
  "A missing remote binary never uses the existing-binary fallback."
  :tags '(:deploy)
  (let* ((vec (tramp-dissect-file-name "/ssh:host:/"))
         (tramp-rpc-deploy-never-deploy nil)
         (tramp-rpc-deploy-auto-deploy t))
    (cl-letf (((symbol-function 'tramp-rpc-deploy--bootstrap-vec)
               (lambda (_vec) vec))
              ((symbol-function 'tramp-rpc-deploy--remote-binary-path)
               (lambda (_vec) "/ssh:host:/tmp/tramp-rpc-server"))
              ((symbol-function 'tramp-rpc-deploy--remote-binary-exists-p)
               #'ignore)
              ((symbol-function 'tramp-rpc-deploy--detect-remote-arch)
               (lambda (_vec) "x86_64-linux"))
              ((symbol-function 'tramp-rpc-deploy--ensure-local-binary)
               (lambda (_arch) (signal 'remote-file-error '("artifact unavailable")))))
      (should-error (tramp-rpc-deploy-ensure-binary vec)
                    :type 'remote-file-error))))

(ert-deftest tramp-rpc-mock-test-deploy-checksum-required ()
  "A missing checksum prevents a release binary from reaching the cache."
  :tags '(:deploy)
  (let* ((dir (make-temp-file "tramp-rpc-checksum" t))
         (arch "x86_64-linux")
         (tramp-rpc-deploy-local-cache-directory dir)
         (tramp-rpc-deploy-source-directory nil)
         (cache (tramp-rpc-deploy--local-cache-path arch)))
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc-deploy--download-file)
                   (lambda (url dest)
                     (if (string-suffix-p ".sha256" url)
                         nil
                       (with-temp-file dest (insert "unverified release"))))))
          (should-error (tramp-rpc-deploy--download-binary arch)
                        :type 'remote-file-error)
          (should-not (file-exists-p cache)))
      (delete-directory dir t))))

(ert-deftest tramp-rpc-mock-test-deploy-malformed-or-mismatched-checksum ()
  "Malformed, wrong-artifact, and mismatched checksums fail closed."
  :tags '(:deploy)
  (let* ((jka-compr-inhibit t)
         (dir (make-temp-file "tramp-rpc-checksum" t))
         (arch "x86_64-linux")
         (tramp-rpc-deploy-local-cache-directory dir)
         (tramp-rpc-deploy-source-directory nil)
         (asset (tramp-rpc-deploy--release-asset-name arch)))
    (unwind-protect
        (dolist (metadata (list "not a checksum"
                                (format "%064x  different-artifact.tar.gz" 0)
                                (format "%064x  %s" 0 asset)))
          (cl-letf (((symbol-function 'tramp-rpc-deploy--download-file)
                     (lambda (url dest)
                       (with-temp-file dest
                         (insert (if (string-suffix-p ".sha256" url)
                                     metadata
                                   "release payload")))
                       t))
                    ((symbol-function 'tramp-rpc-deploy--extract-tarball)
                     (lambda (&rest _args)
                       (error "unverified archive was extracted"))))
            (should-error (tramp-rpc-deploy--download-binary arch)
                          :type 'remote-file-error)))
      (delete-directory dir t))))

(ert-deftest tramp-rpc-mock-test-deploy-verified-release-is-cached ()
  "Only a verified release archive is extracted and marked for cache reuse."
  :tags '(:deploy)
  (let* ((jka-compr-inhibit t)
         (dir (make-temp-file "tramp-rpc-checksum" t))
         (arch "x86_64-linux")
         (payload "verified release payload")
         (tramp-rpc-deploy-local-cache-directory dir)
         (tramp-rpc-deploy-source-directory nil)
         (asset (tramp-rpc-deploy--release-asset-name arch))
         (cache (tramp-rpc-deploy--local-cache-path arch)))
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc-deploy--download-file)
                   (lambda (url dest)
                     (with-temp-file dest
                       (insert (if (string-suffix-p ".sha256" url)
                                   (format "%s  %s"
                                           (secure-hash 'sha256 payload) asset)
                                 payload)))
                     t))
                  ((symbol-function 'tramp-rpc-deploy--extract-tarball)
                   (lambda (_tarball dest)
                     (make-directory dest t)
                     (let ((binary (expand-file-name tramp-rpc-deploy-binary-name dest)))
                       (with-temp-file binary (insert "server binary"))
                       binary))))
          (should (equal (tramp-rpc-deploy--download-binary arch) cache))
          (should (file-exists-p cache))
          (should (tramp-rpc-deploy--cached-binary-trusted-p cache)))
      (delete-directory dir t))))

(ert-deftest tramp-rpc-mock-test-deploy-source-cache-records-digest-and-reuses ()
  "A source build records a digest which authorizes an unchanged cache entry."
  :tags '(:deploy)
  (let* ((dir (make-temp-file "tramp-rpc-source-cache" t))
         (arch "x86_64-linux")
         (source (expand-file-name "source" dir))
         (cache-dir (expand-file-name "cache" dir))
         cache
         (output (expand-file-name
                  (format "target/%s/release/%s"
                          (tramp-rpc-deploy--arch-to-rust-target arch)
                          tramp-rpc-deploy-binary-name)
                  source)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory output) t)
          (with-temp-file output (insert "source build"))
          (let ((tramp-rpc-deploy-source-directory source)
                (tramp-rpc-deploy-local-cache-directory cache-dir))
            (setq cache (tramp-rpc-deploy--local-cache-path arch))
            (cl-letf (((symbol-function 'tramp-rpc-deploy--cargo-available-p) #'always)
                      ((symbol-function 'tramp-rpc-deploy--can-build-for-arch-p) #'always)
                      ((symbol-function 'call-process) (lambda (&rest _args) 0)))
              (should (equal (tramp-rpc-deploy--build-binary arch) cache)))
          (should (string-match-p
                   "\\`source-build-sha256:[[:xdigit:]]\\{64\\}\n\\'"
                   (with-temp-buffer
                     (insert-file-contents-literally
                      (tramp-rpc-deploy--cache-provenance-path cache))
                     (buffer-string))))
          (let ((tramp-rpc-deploy-source-directory nil)
                (tramp-rpc-deploy-bundled-binary-directory nil)
                (tramp-rpc-deploy-local-cache-directory cache-dir))
            (cl-letf (((symbol-function 'tramp-rpc-deploy--download-binary)
                       (lambda (&rest _args) (error "valid source cache was not reused")))
                      ((symbol-function 'tramp-rpc-deploy--build-binary)
                       (lambda (&rest _args) (error "valid source cache was not reused"))))
              (should (equal (tramp-rpc-deploy--ensure-local-binary arch) cache)))))
      (delete-directory dir t)))))

(ert-deftest tramp-rpc-mock-test-deploy-modified-source-cache-is-invalidated ()
  "A modified source-built cache binary is removed rather than reused."
  :tags '(:deploy)
  (let* ((dir (make-temp-file "tramp-rpc-source-cache" t))
         (cache (expand-file-name "server" dir)))
    (unwind-protect
        (progn
          (with-temp-file cache (insert "source build"))
          (set-file-modes cache #o755)
          (tramp-rpc-deploy--write-cache-provenance
           cache "source-build" (tramp-rpc-deploy--compute-checksum cache))
          (with-temp-file cache (insert "modified source build"))
          (should-not (tramp-rpc-deploy--cached-binary-trusted-p cache))
          (should-not (file-exists-p cache))
          (should-not (file-exists-p (tramp-rpc-deploy--cache-provenance-path cache))))
      (delete-directory dir t))))

(ert-deftest tramp-rpc-mock-test-deploy-corrupt-source-cache-is-invalidated ()
  "A corrupt source-built cache binary is removed rather than reused."
  :tags '(:deploy)
  (let* ((dir (make-temp-file "tramp-rpc-source-cache" t))
         (cache (expand-file-name "server" dir)))
    (unwind-protect
        (progn
          (with-temp-file cache (insert "source build"))
          (set-file-modes cache #o755)
          (tramp-rpc-deploy--write-cache-provenance
           cache "source-build" (tramp-rpc-deploy--compute-checksum cache))
          (let ((coding-system-for-write 'binary))
            (with-temp-file cache (insert "\0corrupt source build")))
          (should-not (tramp-rpc-deploy--cached-binary-trusted-p cache))
          (should-not (file-exists-p cache))
          (should-not (file-exists-p (tramp-rpc-deploy--cache-provenance-path cache))))
      (delete-directory dir t))))

(ert-deftest tramp-rpc-mock-test-deploy-source-cache-missing-or-malformed-digest-is-invalidated ()
  "Missing or malformed source-build digests cannot authorize cache reuse."
  :tags '(:deploy)
  (let* ((dir (make-temp-file "tramp-rpc-source-cache" t))
         (cache (expand-file-name "server" dir)))
    (unwind-protect
        (dolist (provenance '("source-build\n" "source-build-sha256:not-a-digest\n"))
          (with-temp-file cache (insert "source build"))
          (set-file-modes cache #o755)
          (with-temp-file (tramp-rpc-deploy--cache-provenance-path cache)
            (insert provenance))
          (should-not (tramp-rpc-deploy--cached-binary-trusted-p cache))
          (should-not (file-exists-p cache))
          (should-not (file-exists-p (tramp-rpc-deploy--cache-provenance-path cache))))
      (delete-directory dir t))))

(ert-deftest tramp-rpc-mock-test-deploy-invalid-source-cache-rebuilds ()
  "An invalid source cache falls through to the source-build fallback."
  :tags '(:deploy)
  (let* ((dir (make-temp-file "tramp-rpc-source-cache" t))
         (arch "x86_64-linux")
         (cache-dir (expand-file-name "cache" dir))
         cache
         (built (expand-file-name "rebuilt-server" dir))
         calls)
    (unwind-protect
        (progn
          (with-temp-file built (insert "rebuilt source build"))
          (let ((tramp-rpc-deploy-source-directory nil)
                (tramp-rpc-deploy-bundled-binary-directory nil)
                (tramp-rpc-deploy-local-cache-directory cache-dir)
                (tramp-rpc-deploy-git-build-policy 'release))
            (setq cache (tramp-rpc-deploy--local-cache-path arch))
            (make-directory (file-name-directory cache) t)
            (with-temp-file cache (insert "source build"))
            (set-file-modes cache #o755)
            (tramp-rpc-deploy--write-cache-provenance
             cache "source-build" (tramp-rpc-deploy--compute-checksum cache))
            (with-temp-file cache (insert "corrupt source build"))
            (cl-letf (((symbol-function 'tramp-rpc-deploy--download-binary)
                       (lambda (_arch)
                         (push 'download calls)
                         (signal 'remote-file-error '("release unavailable"))))
                      ((symbol-function 'tramp-rpc-deploy--build-binary)
                       (lambda (_arch)
                         (push 'build calls)
                         built)))
              (should (equal (tramp-rpc-deploy--ensure-local-binary arch) built))
              (should (equal (nreverse calls) '(download build)))))
          (should-not (file-exists-p cache)))
      (delete-directory dir t))))

(ert-deftest tramp-rpc-mock-test-deploy-checksum-failure-falls-back-to-source-build ()
  "A rejected release download tries the existing source-build fallback."
  :tags '(:deploy)
  (let* ((dir (make-temp-file "tramp-rpc-checksum" t))
         (built (expand-file-name "built-server" dir))
         (tramp-rpc-deploy-local-cache-directory (expand-file-name "cache" dir))
         (tramp-rpc-deploy-source-directory nil)
         (tramp-rpc-deploy-bundled-binary-directory nil)
         (tramp-rpc-deploy-git-build-policy 'release)
         calls)
    (unwind-protect
        (progn
          (with-temp-file built (insert "source build"))
          (cl-letf (((symbol-function 'tramp-rpc-deploy--download-binary)
                     (lambda (_arch)
                       (push 'download calls)
                       (signal 'remote-file-error '("bad checksum"))))
                    ((symbol-function 'tramp-rpc-deploy--build-binary)
                     (lambda (_arch)
                       (push 'build calls)
                       built)))
            (should (equal (tramp-rpc-deploy--ensure-local-binary "x86_64-linux") built))
            (should (equal (nreverse calls) '(download build)))))
      (delete-directory dir t))))

(ert-deftest tramp-rpc-mock-test-deploy-staging-expands-remote-home ()
  "Home-relative deployment directories accept mktemp's absolute result."
  :tags '(:deploy)
  (let* ((home (make-temp-file "tramp-rpc-remote-home" t))
         (parent (expand-file-name ".cache/emacs/tramp-rpc/" home))
         (remote-local (concat "~/.cache/emacs/tramp-rpc/"
                               tramp-rpc-deploy-binary-name))
         (vec (tramp-dissect-file-name "/scp:mock:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-staging*"))
         directory)
    (unwind-protect
        (progn
          (make-directory parent t)
          (cl-letf (((symbol-function 'tramp-send-command)
                     (lambda (_vec command)
                       (with-current-buffer buffer
                         (erase-buffer)
                         (let ((process-environment
                                (cons (concat "HOME=" home) process-environment))
                               (default-directory "/"))
                           (should (zerop (call-process "sh" nil buffer nil
                                                       "-c" command)))))))
                    ((symbol-function 'tramp-get-connection-buffer)
                     (lambda (_vec) buffer)))
            (setq directory
                  (tramp-rpc-deploy--make-remote-staging-directory
                   vec remote-local)))
          (should (file-name-absolute-p directory))
          (should (equal (file-name-directory directory) parent)))
      (when directory
        (delete-directory directory t))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-directory home t))))

(ert-deftest tramp-rpc-mock-test-deploy-final-verification-preserves-old-binary ()
  "A staging-file swap before activation fails without replacing the old binary."
  :tags '(:deploy)
  (let* ((dir (make-temp-file "tramp-rpc-transfer" t))
         (remote-dir (expand-file-name "remote-cache" dir))
         (local (expand-file-name "server" dir))
         (vec (tramp-dissect-file-name "/scp:mock:/tmp/"))
         (tramp-rpc-deploy-remote-directory remote-dir)
         (tramp-rpc-deploy-max-retries 1)
         (remote-local (tramp-file-local-name
                        (tramp-rpc-deploy--remote-binary-path vec)))
         (copy-file-function (symbol-function 'copy-file))
         staging-directory remote-tmp error-message)
    (unwind-protect
        (progn
          (make-directory remote-dir t)
          (with-temp-file local (insert "new binary"))
          (with-temp-file remote-local (insert "old binary"))
          (cl-letf (((symbol-function 'tramp-rpc-deploy--ensure-remote-directory) #'ignore)
                    ((symbol-function 'tramp-rpc-deploy--make-remote-staging-directory)
                     (lambda (_vec _remote-local)
                       (setq staging-directory
                             (make-temp-file
                              (expand-file-name ".tramp-rpc-transfer."
                                                remote-dir)
                              t))))
                    ((symbol-function 'tramp-rpc-deploy--remove-remote-staging-directory)
                     (lambda (_vec directory)
                       (delete-directory directory t)))
                    ((symbol-function 'copy-file)
                     (lambda (from to &optional ok-if-already-exists &rest _args)
                       (should-not ok-if-already-exists)
                       (setq remote-tmp (tramp-file-local-name to))
                       (funcall copy-file-function from remote-tmp nil)
                       ;; Swap the staged file after transfer, before atomic
                       ;; activation verifies the checksum and renames it.
                       (with-temp-file remote-tmp (insert "substituted binary"))))
                    ((symbol-function 'tramp-send-command-and-check)
                     (lambda (_vec command)
                       (zerop (call-process "sh" nil nil nil "-c" command)))))
            (condition-case err
                (tramp-rpc-deploy--transfer-binary vec local)
              (remote-file-error (setq error-message (error-message-string err))))
            (should (string-match-p "Remote activation failed" error-message))
            (should (string-prefix-p
                     (file-name-as-directory remote-dir)
                     (file-name-directory remote-tmp)))
            (should (equal (file-name-directory remote-tmp)
                           (file-name-as-directory staging-directory)))
            (should (equal (with-temp-buffer
                             (insert-file-contents-literally remote-local)
                             (buffer-string))
                           "old binary"))
            (should-not (file-exists-p remote-tmp))))
      (delete-directory dir t))))

;; With latest tramp, tramp-file-name-with-sudo natively produces
;; /rpc:user@host|sudo:root@host:/path for rpc paths since the rpc
;; method is now multi-hop capable (inherits ssh connection params).
(ert-deftest tramp-rpc-mock-test-zz-file-name-with-sudo-native ()
  "Test that tramp-file-name-with-sudo natively produces rpc+sudo path."
  :tags '(:multi-hop :sudo)
  (skip-unless (tramp-rpc-mock-test--sudo-helper-available-p))
  (let* ((tramp-default-proxies-alist nil)
         (tramp-file-name-with-method "sudo")
         (filename (tramp-file-name-with-sudo "/rpc:user@target:/etc/hosts"))
         (vec (tramp-dissect-file-name filename)))
    (should (tramp-tramp-file-p filename))
    (should (equal (tramp-file-name-localname vec) "/etc/hosts"))
    (should (string= (tramp-file-name-method vec) "sudo"))
    (should (string= (tramp-file-name-host vec) "target"))
    ;; Upstream TRAMP hides this ad-hoc hop in `tramp-default-proxies-alist'
    ;; when `tramp-show-ad-hoc-proxies' is nil; tramp-rpc must still claim it.
    (should-not (tramp-file-name-hop vec))
    (should (tramp-rpc--sudo-file-name-p filename))
    (should (equal (tramp-rpc--detect-sudo-elevation vec) "user")))
  ;; Also verify non-rpc paths still work and are not claimed by tramp-rpc.
  (let* ((tramp-default-proxies-alist nil)
         (tramp-file-name-with-method "sudo")
         (filename (tramp-file-name-with-sudo "/ssh:user@target:/etc/hosts"))
         (vec (tramp-dissect-file-name filename)))
    (should (tramp-tramp-file-p filename))
    (should (string= (tramp-file-name-method vec) "sudo"))
    (should (string= (tramp-file-name-host vec) "target"))
    (should-not (tramp-rpc--sudo-file-name-p filename))))

(ert-deftest tramp-rpc-mock-test-compute-multi-hops-rpc-sudo-chain ()
  "Test TRAMP's low-level multi-hop expansion for an rpc-to-sudo chain.
Normal rpc-to-sudo paths are claimed by the tramp-rpc foreign handler.
This test hides that handler to verify that rpc's inherited ssh parameters
also satisfy `tramp-compute-multi-hops'."
  :tags '(:multi-hop)
  ;; Manually install the proxy entry that tramp-add-hops would create
  ;; when processing /rpc:server|sudo:root@server:/path.  Disable the
  ;; tramp-rpc sudo foreign predicate for this low-level TRAMP check; otherwise
  ;; the hidden rpc+sudo path is intentionally claimed by tramp-rpc before
  ;; tramp-sh computes its multi-hop chain.
  (let* ((tramp-foreign-file-name-handler-alist
          (cl-remove-if
           (lambda (entry) (eq (car entry) 'tramp-rpc--sudo-file-name-p))
           tramp-foreign-file-name-handler-alist))
         (tramp-default-proxies-alist
          (list (list "^server$" "^root$"
                      (propertize "/rpc:server:" 'tramp-ad-hoc t))))
         (sudo-vec (make-tramp-file-name :method "sudo" :user "root"
                                         :host "server"
                                         :localname "/var/log/kern.log"))
         result)
    (should (setq result (tramp-compute-multi-hops sudo-vec)))
    ;; The chain should contain 2 elements: rpc proxy hop + sudo destination.
    (should (= (length result) 2))
    ;; The rpc hop keeps its method name; it works because the rpc
    ;; method entry has ssh's tramp-login-program and tramp-login-args.
    (should (string= (tramp-file-name-method (car result)) "rpc"))
    (should (string= (tramp-file-name-host (car result)) "server"))))

;;; ============================================================================
;;; Sudo-via-RPC tests (No server or SSH required)
;;; ============================================================================

(ert-deftest tramp-rpc-mock-test-detect-sudo-elevation-basic ()
  "Test sudo elevation detection for /rpc:user@host|sudo:root@host:/path."
  :tags '(:multi-hop :sudo)
  (let ((vec (tramp-dissect-file-name
              "/rpc:alice@server|sudo:root@server:/etc/shadow")))
    (should (equal (tramp-rpc--detect-sudo-elevation vec) "alice"))))

(ert-deftest tramp-rpc-mock-test-detect-sudo-elevation-no-hop ()
  "Test that normal rpc paths return nil for sudo detection."
  :tags '(:multi-hop :sudo)
  (let ((vec (make-tramp-file-name :method "rpc" :user "root"
                                   :host "server" :localname "/root")))
    (should-not (tramp-rpc--detect-sudo-elevation vec))))

(ert-deftest tramp-rpc-mock-test-detect-sudo-elevation-different-host ()
  "Test that proxy hops to different hosts don't trigger sudo detection."
  :tags '(:multi-hop :sudo)
  (let ((vec (tramp-dissect-file-name
              "/rpc:user@gateway|sudo:root@server:/root")))
    ;; gateway != server, so no sudo elevation
    (should-not (tramp-rpc--detect-sudo-elevation vec))))

(ert-deftest tramp-rpc-mock-test-clear-sudo-password ()
  "Clearing the sudo password cache removes the cached password.
A rejected sudo password must not be reused on the next attempt, otherwise
`tramp-revert-buffer-with-sudo' fails again without prompting (issue #274)."
  :tags '(:multi-hop :sudo)
  (let* ((vec (tramp-dissect-file-name
               "/rpc:alice@server|sudo:root@server:/etc/shadow"))
         (sudo-ssh-user (tramp-rpc--detect-sudo-elevation vec))
         (host (tramp-file-name-host vec))
         (port (tramp-rpc--port-to-string (tramp-rpc--ssh-detail-port vec)))
         (pw-spec (list :max 1 :user sudo-ssh-user :host host :port port
                        :method "sudo"
                        :require (cons :secret (and sudo-ssh-user '(:user)))
                        :create (and sudo-ssh-user t)))
         (key (auth-source-format-cache-entry pw-spec)))
    ;; Simulate the pw-spec that `tramp-read-passwd' stores on the vec, then
    ;; cache a (wrong) password the way `password-read' would.
    (tramp-set-connection-property vec " pw-spec" pw-spec)
    (password-cache-add key "wrongpass")
    (should (password-in-cache-p key))
    (tramp-rpc--clear-sudo-password vec)
    (should-not (password-in-cache-p key))))

(ert-deftest tramp-rpc-mock-test-sudo-file-name-predicate ()
  "Test the sudo+rpc handler predicate."
  :tags '(:multi-hop :sudo)
  ;; rpc+sudo should match
  (should (tramp-rpc--sudo-file-name-p
           (tramp-dissect-file-name
            "/rpc:user@server|sudo:root@server:/root")))
  ;; plain rpc should not match
  (should-not (tramp-rpc--sudo-file-name-p
               (tramp-dissect-file-name "/rpc:user@server:/home")))
  ;; ssh+sudo should not match (no rpc in hop)
  (should-not (tramp-rpc--sudo-file-name-p
               (tramp-dissect-file-name
                "/ssh:user@server|sudo:root@server:/root")))
  ;; rpc as a real proxy to a different host should not match either.
  (should-not (tramp-rpc--sudo-file-name-p
               (tramp-dissect-file-name
                "/rpc:user@gateway|sudo:root@server:/root"))))

(ert-deftest tramp-rpc-mock-test-doas-previous-hop-not-sudo-via-rpc ()
  "Non-sudo previous-hop methods must not be treated as sudo-via-RPC."
  :tags '(:multi-hop :sudo)
  (let ((vec (make-tramp-file-name :method "doas" :user "root"
                                   :host "server" :localname "/root"
                                   :hop "rpc:alice@server|")))
    (should (tramp-rpc--privilege-elevation-vec-p
             (make-tramp-file-name :method "sudo" :user "root"
                                   :host "server" :localname "/root"
                                   :hop "rpc:alice@server|")))
    (should (tramp-get-method-parameter vec 'tramp-password-previous-hop))
    (should-not (tramp-rpc--privilege-elevation-vec-p vec))
    (should-not (tramp-rpc--sudo-file-name-p vec))
    (should-not (tramp-rpc--detect-sudo-elevation vec))
    (should-not (tramp-rpc-multi-hop-p vec))))

(ert-deftest tramp-rpc-mock-test-proxy-hop-string-sudo ()
  "Test that same-host sudo hops are excluded from proxy hop string."
  :tags '(:multi-hop :sudo)
  ;; Simple sudo: /rpc:user@host|sudo:root@host:/path -> no proxy hops
  (let ((vec (tramp-dissect-file-name
              "/rpc:user@server|sudo:root@server:/root")))
    (should-not (tramp-rpc--proxy-hop-string vec)))
  ;; With gateway: /rpc:gw|rpc:user@host|sudo:root@host:/path -> "rpc:gw|"
  (let ((vec (tramp-dissect-file-name
              "/rpc:gw|rpc:user@server|sudo:root@server:/root")))
    (should (string-match-p "rpc:gw" (tramp-rpc--proxy-hop-string vec)))
    ;; The same-host hop should be excluded
    (should-not (string-match-p "rpc:user@server"
                                (tramp-rpc--proxy-hop-string vec)))))

(ert-deftest tramp-rpc-mock-test-hops-to-proxyjump-skips-sudo ()
  "Test that hops-to-proxyjump skips same-host sudo hops."
  :tags '(:multi-hop :sudo)
  ;; Simple sudo: no proxy jumps needed
  (let ((vec (tramp-dissect-file-name
              "/rpc:user@server|sudo:root@server:/root")))
    (should-not (tramp-rpc--hops-to-proxyjump vec)))
  ;; With gateway: only gateway in proxyjump
  (let ((vec (tramp-dissect-file-name
              "/rpc:gw|rpc:user@server|sudo:root@server:/root")))
    (let ((pj (tramp-rpc--hops-to-proxyjump vec)))
      (should pj)
      (should (string-match-p "gw" pj))
      (should-not (string-match-p "server" pj)))))

(ert-deftest tramp-rpc-mock-test-sudo-rpc-hop-must-be-final-hop ()
  "Only the final hop before sudo is the sudo-via-RPC SSH detail hop."
  :tags '(:multi-hop :sudo)
  (let ((vec (tramp-dissect-file-name
              "/rpc:alice@server|ssh:gateway|sudo:root@server:/root")))
    (should-not (tramp-rpc--detect-sudo-elevation vec))
    (should (equal (tramp-rpc--proxy-hop-string vec)
                   "rpc:alice@server|ssh:gateway|"))
    (should (equal (tramp-rpc--hops-to-proxyjump vec)
                   "alice@server,gateway"))))

(ert-deftest tramp-rpc-mock-test-hidden-sudo-proxies-from-native-tramp ()
  "TRAMP hidden ad-hoc proxies should still identify rpc+sudo paths."
  :tags '(:multi-hop :sudo)
  (skip-unless (tramp-rpc-mock-test--sudo-helper-available-p))
  (let* ((tramp-default-proxies-alist nil)
         (tramp-file-name-with-method "sudo")
         (filename (tramp-file-name-with-sudo
                    "/rpc:gw|rpc:alice@server:/root"))
         (vec (tramp-dissect-file-name filename)))
    (should-not (tramp-file-name-hop vec))
    (should (tramp-rpc--sudo-file-name-p filename))
    (should (equal (tramp-rpc--detect-sudo-elevation vec) "alice"))
    (should (equal (substring-no-properties (tramp-rpc--proxy-hop-string vec))
                   "rpc:gw|"))
    (should (equal (substring-no-properties (tramp-rpc--hops-to-proxyjump vec))
                   "gw"))))

(ert-deftest tramp-rpc-mock-test-hidden-sudo-handler-no-recursion ()
  "Hidden native rpc+sudo should be claimed without unregistering predicate."
  :tags '(:multi-hop :sudo)
  (skip-unless (tramp-rpc-mock-test--sudo-helper-available-p))
  (let* ((tramp-default-proxies-alist nil)
         (tramp-file-name-with-method "sudo")
         (filename (tramp-file-name-with-sudo "/rpc:alice@server:/root")))
    (should (eq (tramp-find-foreign-file-name-handler
                 (tramp-dissect-file-name filename))
                'tramp-rpc-file-name-handler))
    (should (assq 'tramp-rpc--sudo-file-name-p
                  tramp-foreign-file-name-handler-alist))))

(ert-deftest tramp-rpc-mock-test-hidden-different-host-sudo-not-claimed ()
  "Hidden rpc proxy to another host is not sudo-via-rpc for the target."
  :tags '(:multi-hop :sudo)
  (let* ((tramp-default-proxies-alist
          (list (list "^server$" "^root$"
                      (propertize "/rpc:alice@gateway:"
                                  'tramp-ad-hoc t))))
         (filename "/sudo:root@server:/root")
         (vec (tramp-dissect-file-name filename)))
    (should-not (tramp-rpc--sudo-file-name-p vec))
    (should-not (eq (tramp-find-foreign-file-name-handler vec)
                    'tramp-rpc-file-name-handler))))

(ert-deftest tramp-rpc-mock-test-different-host-sudo-probing-is-quiet ()
  "Non-matching rpc sudo probes should not emit TRAMP host-mismatch messages."
  :tags '(:multi-hop :sudo)
  (let ((messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest args)
                 (when format-string
                   (push (apply #'format-message format-string args)
                         messages)))))
      ;; Explicit rpc proxy to a different host.
      (should-not (tramp-rpc--sudo-file-name-p
                   (tramp-dissect-file-name
                    "/rpc:alice@gateway|sudo:root@server:/root")))
      ;; Hidden native ad-hoc proxy to a different host.
      (let* ((tramp-default-proxies-alist
              (list (list "^server$" "^root$"
                          (propertize "/rpc:alice@gateway:"
                                      'tramp-ad-hoc t))))
             (vec (tramp-dissect-file-name "/sudo:root@server:/root")))
        (should-not (tramp-rpc--sudo-file-name-p vec))))
    (should-not
     (cl-some (lambda (msg)
                (string-match-p "Host name .* does not match" msg))
              messages))))

(ert-deftest tramp-rpc-mock-test-eshell-sudo-uses-native-em-tramp ()
  "Eshell sudo should keep using em-tramp's TRAMP sudo rewrite."
  :tags '(:sudo :eshell)
  (require 'em-tramp)
  (let* ((default-directory "/rpc:alice@server:/tmp/")
         (form (catch 'eshell-replace-command
                 (eshell/sudo "id")))
         (binding (caadr form)))
    (should (eq (car-safe form) 'let))
    (should (eq (car binding) 'default-directory))
    (should (string-match-p "/rpc:alice@server|sudo:root@server:/tmp/"
                            (cadr binding)))))

(ert-deftest tramp-rpc-mock-test-exec-path-sudo-uses-native-sudo-rpc-server ()
  "Eshell command lookup in /rpc|sudo should use the sudo RPC backend."
  :tags '(:sudo :eshell)
  (let ((default-directory "/rpc:alice@server|sudo:root@server:/tmp/")
        captured)
    (cl-letf (((symbol-function 'tramp-rpc--cached-remote-path)
               (lambda (vec)
                 (setq captured vec)
                 '("/bin"))))
      (should (equal (tramp-rpc-handle-exec-path) '("/bin" "/tmp/")))
      (should (string= (tramp-file-name-method captured) "sudo"))
      (should (string= (tramp-file-name-user captured) "root")))))

(ert-deftest tramp-rpc-mock-test-process-file-sudo-uses-native-sudo-rpc-server ()
  "process-file in /rpc|sudo should run inside the sudo RPC connection."
  :tags '(:sudo)
  (let ((default-directory "/rpc:alice@server|sudo:root@server:/root/")
        captured)
    (cl-letf (((symbol-function 'tramp-rpc--remote-path-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--tramp-remote-process-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--get-direnv-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--caller-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--call)
               (lambda (vec _method params)
                 (setq captured (list vec params))
                 '((exit_code . 0) (stdout . "") (stderr . "")))))
      (should (= (tramp-rpc-handle-process-file "id" nil nil nil "-u") 0))
      (let ((vec (car captured))
            (params (cadr captured)))
        (should (string= (tramp-file-name-method vec) "sudo"))
        (should (string= (tramp-file-name-user vec) "root"))
        (should (equal (alist-get 'cmd params) "id"))
        (should (msgpack-bin-p (alist-get 'cwd params)))
        (should (equal (tramp-rpc--decode-string (alist-get 'cwd params)) "/root/"))
        (should (equal (append (alist-get 'args params) nil) '("-u")))))))

(ert-deftest tramp-rpc-mock-test-make-process-sudo-uses-native-sudo-rpc-server ()
  "make-process in /rpc|sudo should use the elevated RPC connection."
  :tags '(:sudo)
  (let ((default-directory "/rpc:alice@server|sudo:root@server:/root/")
        captured proc)
    (cl-letf (((symbol-function 'tramp-rpc--sudo-password-required-p)
               #'ignore)
              ((symbol-function 'tramp-rpc--remote-path-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--tramp-remote-process-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--get-direnv-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--caller-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--ensure-connection)
               (lambda (_vec) (tramp-rpc--make-connection)))
              ((symbol-function 'tramp-rpc--start-remote-process)
               (lambda (vec program args cwd _env &optional _connection)
                 (setq captured (list vec program args cwd))
                 4242))
              ((symbol-function 'tramp-rpc--write-remote-process)
               #'ignore))
      (unwind-protect
          (progn
            (setq proc (tramp-rpc-handle-make-process
                        :name "tramp-rpc-sudo-process-test"
                        :buffer nil
                        :command '("id" "-u")
                        :connection-type nil
                        :noquery t))
            (should (processp proc))
            (let ((vec (nth 0 captured)))
              (should (string= (tramp-file-name-method vec) "sudo"))
              (should (string= (tramp-file-name-user vec) "root")))
            (should (equal (nth 1 captured) "id"))
            (should (equal (nth 3 captured) "/root/"))
            (should (equal (nth 2 captured) '("-u"))))
        (when (processp proc)
          (delete-process proc))))))

(ert-deftest tramp-rpc-mock-test-cleanup-connection-hidden-sudo-via-rpc ()
  "Cleanup should remove RPC state for hidden native rpc+sudo paths."
  :tags '(:sudo)
  (skip-unless (tramp-rpc-mock-test--sudo-helper-available-p))
  (let* ((tramp-default-proxies-alist nil)
         (tramp-file-name-with-method "sudo")
         (vec (tramp-dissect-file-name
               (tramp-file-name-with-sudo "/rpc:alice@server:/root")))
         (buffer (generate-new-buffer " *tramp-rpc-cleanup-sudo-test*"))
         (proc (make-process :name "tramp-rpc-cleanup-sudo-test"
                             :buffer buffer
                             :command '("cat")
                             :connection-type 'pipe
                             :noquery t))
         (key (tramp-rpc--connection-key vec)))
    (unwind-protect
        (progn
          (puthash key (tramp-rpc--make-connection :process proc :buffer buffer)
                   tramp-rpc--connections)
          (cl-letf (((symbol-function 'tramp-rpc--cleanup-managed-processes)
                     #'ignore)
                    ((symbol-function 'tramp-rpc--cleanup-watches-for-connection)
                     #'ignore)
                    ((symbol-function 'tramp-rpc--cleanup-file-notify-for-connection)
                     #'ignore)
                    ((symbol-function 'tramp-rpc--clear-direnv-cache)
                     #'ignore)
                    ((symbol-function 'tramp-rpc--clear-file-caches-for-connection)
                     #'ignore)
                    ((symbol-function 'tramp-rpc--cleanup-controlmaster)
                     #'ignore)
                    ((symbol-function 'tramp-flush-directory-properties)
                     #'ignore)
                    ((symbol-function 'tramp-flush-connection-properties)
                     #'ignore))
            (tramp-rpc-cleanup-connection vec))
          (should-not (gethash key tramp-rpc--connections)))
      (remhash key tramp-rpc--connections)
      (when (process-live-p proc)
        (delete-process proc))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest tramp-rpc-mock-test-cleanup-keep-processes-preserves-rpc-generation ()
  "TRAMP KEEP-PROCESSES cleanup must preserve the shared RPC generation."
  (let* ((vec (tramp-dissect-file-name "/rpc:keep-processes:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-keep-processes*"))
         (transport (start-process "tramp-rpc-keep-processes-transport"
                                   buffer "cat"))
         (relay (start-process "tramp-rpc-keep-processes-relay" nil "cat"))
         (connection
          (tramp-rpc--attach-connection
           (tramp-rpc--make-connection
            :process transport :buffer buffer :vec vec)))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         original-called)
    (unwind-protect
        (progn
          (puthash (tramp-rpc--connection-key vec)
                   connection tramp-rpc--connections)
          (tramp-rpc-mock-test--track-process relay :vec vec :pid 71 :connection-process transport)
          (cl-letf (((symbol-function 'tramp-clear-passwd) #'ignore)
                    ((symbol-function 'tramp-flush-directory-properties)
                     #'ignore)
                    ((symbol-function
                      'tramp-rpc--clear-file-caches-for-connection)
                     #'ignore))
            (tramp-rpc--tramp-cleanup-connection-advice
             (lambda (&rest _) (setq original-called t))
             vec 'keep-debug 'keep-password 'keep-processes))
          (should-not original-called)
          (should (process-live-p transport))
          (should (process-live-p relay))
          (should (eq connection (tramp-rpc--get-connection vec)))
          (should (gethash relay tramp-rpc--managed-processes)))
      (tramp-rpc--unindex-managed-process relay)
      (dolist (process (list relay transport))
        (when (process-live-p process)
          (delete-process process)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest tramp-rpc-mock-test-cleanup-bootstrap-clears-cached-state ()
  "Bootstrap cleanup should remove live and cached TRAMP connection state."
  :tags '(:connection-cleanup)
  (let ((vec (tramp-dissect-file-name "/rpc:bootstrap-host:/")))
    (dolist (state '(live-process private-process-buffer connected))
      (let ((proc (when (eq state 'live-process)
                    (make-process :name "tramp-rpc-bootstrap-cleanup-test"
                                  :command '("cat")
                                  :connection-type 'pipe
                                  :noquery t)))
            cleanup-args)
        (unwind-protect
            (cl-letf (((symbol-function 'tramp-rpc-deploy--bootstrap-vec)
                       (lambda (_vec) vec))
                      ((symbol-function 'tramp-get-connection-process)
                       (lambda (_vec) proc))
                      ((symbol-function 'tramp-connection-property-p)
                       (lambda (_vec property)
                         (pcase state
                           ('private-process-buffer
                            (equal property " process-buffer"))
                           ('connected (equal property " connected")))))
                      ((symbol-function 'tramp-cleanup-connection)
                       (lambda (&rest args) (setq cleanup-args args))))
              (tramp-rpc--cleanup-bootstrap-connection vec)
              (should (equal cleanup-args
                             (list vec 'keep-debug 'keep-password
                                   'keep-processes))))
          (when (process-live-p proc)
            (delete-process proc)))))))

(ert-deftest tramp-rpc-mock-test-cleanup-bootstrap-ignores-empty-state ()
  "Bootstrap cleanup should do nothing when TRAMP has no bootstrap state."
  :tags '(:connection-cleanup)
  (let ((vec (tramp-dissect-file-name "/rpc:bootstrap-host:/"))
        cleanup-called)
    (cl-letf (((symbol-function 'tramp-rpc-deploy--bootstrap-vec)
               (lambda (_vec) vec))
              ((symbol-function 'tramp-get-connection-process)
               #'ignore)
              ((symbol-function 'tramp-connection-property-p)
               #'ignore)
              ((symbol-function 'tramp-cleanup-connection)
               (lambda (&rest _) (setq cleanup-called t))))
      (tramp-rpc--cleanup-bootstrap-connection vec)
      (should-not cleanup-called))))

(ert-deftest tramp-rpc-mock-test-connect-cleans-bootstrap-around-deployment ()
  "RPC startup should not overlap with stale or newly-created bootstrap state."
  :tags '(:connection-cleanup)
  (let ((vec (tramp-dissect-file-name "/rpc:bootstrap-host:/"))
        (tramp-rpc-use-controlmaster nil)
        (tramp-rpc-deploy-never-deploy nil)
        events)
    (cl-letf (((symbol-function 'tramp-rpc--ensure-controlmaster-directory)
               #'ignore)
              ((symbol-function 'tramp-rpc--detect-sudo-elevation)
               #'ignore)
              ((symbol-function 'tramp-rpc-deploy-expected-binary-localname)
               (lambda () "/expected/tramp-rpc-server"))
              ((symbol-function 'tramp-rpc-deploy-ensure-binary)
               (lambda (_vec)
                 (push 'deploy events)
                 "/deployed/tramp-rpc-server"))
              ((symbol-function 'tramp-rpc--cleanup-bootstrap-connection)
               (lambda (_vec) (push 'cleanup-bootstrap events)))
              ((symbol-function 'tramp-rpc--cleanup-failed-connection)
               (lambda (_vec) (push 'cleanup-failed events)))
              ((symbol-function 'tramp-rpc--start-server-process)
               (lambda (_vec binary-path &optional _sudo-password)
                 (if (equal binary-path "/expected/tramp-rpc-server")
                     (progn
                       (push 'start-expected events)
                       (signal 'tramp-rpc-server-unavailable
                               '("mock missing binary")))
                   (push 'start-deployed events)
                   'connection))))
      (should (eq (tramp-rpc--connect vec) 'connection))
      (should (equal (nreverse events)
                     '(cleanup-bootstrap start-expected cleanup-failed deploy
                       cleanup-bootstrap start-deployed cleanup-bootstrap))))))

(ert-deftest tramp-rpc-mock-test-start-server-sudo-password-uses-stdin ()
  "When sudo needs a password, start the elevated RPC server with sudo -S."
  :tags '(:sudo)
  (let ((vec (tramp-dissect-file-name
              "/rpc:alice@server|sudo:root@server:/root/"))
        (orig-make-process (symbol-function 'make-process))
        command sent proc)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest plist)
                 (setq command (plist-get plist :command))
                 (setq proc (funcall orig-make-process
                                      :name "tramp-rpc-mock-cat"
                                      :buffer nil
                                      :command '("cat")
                                      :connection-type 'pipe
                                      :noquery t))))
              ((symbol-function 'process-send-string)
               (lambda (_process string)
                 (setq sent string)))
              ((symbol-function 'tramp-rpc--call)
               (lambda (_vec method _params &optional _connection)
                 (should (equal method "system.info"))
                 `((protocol_revision . ,tramp-rpc-protocol-revision)
                   (uid . 0) (gid . 0) (home . "/root") (shell . "/bin/sh"))))
              ((symbol-function 'tramp-set-connection-local-variables)
               #'ignore))
      (unwind-protect
          (progn
            (should (tramp-rpc--start-server-process
                     vec "/tmp/tramp-rpc-server" "secret"))
            (should (member "sudo" command))
            (should (member "-k" command))
            (should (member "-S" command))
            (should-not (member "-n" command))
            (should (member "-p" command))
            (should (member "Password:" command))
            (should (member "-H" command))
            (should-not (member "" command))
            (should (equal sent "secret\n")))
        (when (processp proc)
          (delete-process proc))
        (tramp-rpc--remove-connection vec)))))

(ert-deftest tramp-rpc-mock-test-start-server-sudo-hop-without-user ()
  "An rpc hop without a user leaves the SSH user to ssh's configuration.
The local login name must not be passed as \"-l\" (issue #351)."
  :tags '(:sudo)
  (let ((vec (tramp-dissect-file-name "/rpc:server|sudo:root@server:/etc/"))
        (orig-make-process (symbol-function 'make-process))
        command proc)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest plist)
                 (setq command (plist-get plist :command))
                 (setq proc (funcall orig-make-process
                                     :name "tramp-rpc-mock-cat"
                                     :buffer nil
                                     :command '("cat")
                                     :connection-type 'pipe
                                     :noquery t))))
              ((symbol-function 'tramp-rpc--call)
               (lambda (_vec method _params &optional _connection)
                 (should (equal method "system.info"))
                 `((protocol_revision . ,tramp-rpc-protocol-revision)
                   (uid . 0) (gid . 0) (home . "/root") (shell . "/bin/sh"))))
              ((symbol-function 'tramp-set-connection-local-variables)
               #'ignore))
      (unwind-protect
          (progn
            (should (eq (tramp-rpc--detect-sudo-elevation vec) t))
            (should (tramp-rpc--start-server-process
                     vec "/tmp/tramp-rpc-server"))
            (should (member "sudo" command))
            (should-not (member "-l" command))
            (should-not (member (user-login-name) command)))
        (when (processp proc)
          (delete-process proc))
        (tramp-rpc--remove-connection vec)))))

(ert-deftest tramp-rpc-mock-test-sudo-hop-without-user-login-vecs ()
  "Sudo checks and deployment log in with the rpc hop's user, if any.
Without one, they name no user, so ssh's configuration applies."
  :tags '(:sudo)
  (let ((vec (tramp-dissect-file-name "/rpc:server|sudo:root@server:/etc/")))
    (should-not (tramp-file-name-user (tramp-rpc--sudo-auth-vec vec)))
    (should-not (tramp-file-name-user (tramp-rpc-deploy--bootstrap-vec vec))))
  (let ((vec (tramp-dissect-file-name
              "/rpc:alice@server|sudo:root@server:/etc/")))
    (should (equal (tramp-file-name-user (tramp-rpc--sudo-auth-vec vec))
                   "alice"))
    (should (equal (tramp-file-name-user (tramp-rpc-deploy--bootstrap-vec vec))
                   "alice"))))

(ert-deftest tramp-rpc-mock-test-sudo-ssh-user-from-ssh-config ()
  "The sudo password user falls back to the user \"ssh -G\" selects."
  :tags '(:sudo)
  (let ((tramp-rpc-ssh-args '("-F" "/tmp/ssh_config"))
        (tramp-rpc-ssh-options nil)
        ssh-args)
    (cl-letf (((symbol-function 'call-process)
               (lambda (program _infile destination _display &rest args)
                 (should (equal program "ssh"))
                 (should (equal destination '(t nil)))
                 (setq ssh-args args)
                 (insert "hostname server.example\nuser remoteuser\nport 2222\n")
                 0)))
      (should (equal (tramp-rpc--sudo-ssh-user
                      (tramp-dissect-file-name
                       "/rpc:server#2222|sudo:root@server:/etc/"))
                     "remoteuser"))
      (should (equal (seq-take ssh-args 2) '("-F" "/tmp/ssh_config")))
      (should (equal (last ssh-args 4) '("-p" "2222" "-G" "server")))
      (setq ssh-args nil)
      (should (equal (tramp-rpc--sudo-ssh-user
                      (tramp-dissect-file-name
                       "/rpc:alice@server|sudo:root@server:/etc/"))
                     "alice"))
      (should-not ssh-args))
    (cl-letf (((symbol-function 'call-process) (lambda (&rest _) 255)))
      (should-not (tramp-rpc--ssh-config-user
                   (tramp-dissect-file-name "/rpc:server:/"))))))

(ert-deftest tramp-rpc-mock-test-sudo-hop-without-user-shares-controlmaster ()
  "Unnamed plain and sudo RPC routes share the same ControlMaster key."
  :tags '(:sudo)
  (let ((plain (tramp-dissect-file-name "/rpc:server#2222:/"))
        (sudo (tramp-dissect-file-name
               "/rpc:server#2222|sudo:root@server:/etc/")))
    (should (equal (tramp-rpc--controlmaster-socket-path plain)
                   (tramp-rpc--controlmaster-socket-path sudo)))))

;; TRAMP looks up a connection's process through `tramp-buffer-name'.
(ert-deftest tramp-rpc-mock-test-start-server-takes-over-unowned-tramp-buffer ()
  "The transport uses TRAMP's connection buffer unless another process owns it."
  (let* ((vec (tramp-dissect-file-name "/rpc:user@unowned-buffer:/"))
         (buffer-name (tramp-buffer-name vec))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         processes)
    (unwind-protect
        (cl-letf (((symbol-function 'make-process)
                   (lambda (&rest args)
                     (car (push (make-pipe-process
                                 :name "unowned-buffer"
                                 :buffer (plist-get args :buffer)
                                 :noquery t)
                                processes))))
                  ((symbol-function 'tramp-rpc--call)
                   (lambda (&rest _)
                     `((protocol_revision . ,tramp-rpc-protocol-revision)))))
          ;; TRAMP created the buffer without a process, as it does while
          ;; establishing the ControlMaster.
          (get-buffer-create buffer-name)
          (tramp-rpc--start-server-process vec "/unused/server")
          (let ((transport (tramp-rpc-connection-process
                            (tramp-rpc--get-connection vec))))
            (should (eq (tramp-get-process vec) transport))
            ;; A buffer another live process still owns is left alone.
            (tramp-rpc--remove-connection vec)
            (tramp-rpc--start-server-process vec "/unused/server")
            (let ((successor (tramp-rpc-connection-process
                              (tramp-rpc--get-connection vec))))
              (should-not (eq successor transport))
              (should (eq (get-buffer-process buffer-name) transport))
              (should-not (eq (process-buffer successor)
                              (get-buffer buffer-name))))))
      (tramp-rpc--disconnect vec)
      (dolist (process processes)
        (when (process-live-p process)
          (delete-process process)))
      (dolist (buffer (buffer-list))
        (when (string-prefix-p buffer-name (buffer-name buffer))
          (kill-buffer buffer))))))

(ert-deftest tramp-rpc-mock-test-start-server-sudo-password-send-failure-cleans-up ()
  "A failed sudo password write tears down the unregistered transport."
  :tags '(:sudo)
  (let* ((vec (tramp-dissect-file-name
               "/rpc:alice@send-failure|sudo:root@send-failure:/root/"))
         (buffer-name (tramp-buffer-name vec))
         (stderr-buffer-name (concat buffer-name " stderr"))
         (orig-make-process (symbol-function 'make-process))
         proc)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest _)
                 (setq proc (funcall orig-make-process
                                     :name "tramp-rpc-mock-cat"
                                     :buffer nil
                                     :command '("cat")
                                     :connection-type 'pipe
                                     :noquery t))))
              ((symbol-function 'process-send-string)
               (lambda (&rest _)
                 (signal 'file-error '("password write failed")))))
      (unwind-protect
          (progn
            (should-error
             (tramp-rpc--start-server-process
              vec "/tmp/tramp-rpc-server" "secret")
             :type 'file-error)
            (should-not (tramp-rpc--get-connection vec))
            (should-not (process-live-p proc))
            (should-not (get-buffer buffer-name))
            (should-not (get-buffer stderr-buffer-name)))
        (when (process-live-p proc)
          (delete-process proc))
        (tramp-rpc--remove-connection vec)))))

(ert-deftest tramp-rpc-mock-test-sudo-auth-rejection-detection ()
  "Recognize explicit sudo password rejection diagnostics only."
  :tags '(:sudo)
  (let ((buffer (generate-new-buffer " *tramp-rpc-sudo-stderr-test*")))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert "sudo: /missing/server: command not found"))
          (should-not (tramp-rpc--sudo-auth-rejected-p buffer))
          (with-current-buffer buffer
            (erase-buffer)
            (insert "Sorry, try again.\nsudo: 1 incorrect password attempt\n"))
          (should (tramp-rpc--sudo-auth-rejected-p buffer)))
      (kill-buffer buffer))))

(ert-deftest tramp-rpc-mock-test-start-server-sudo-failure-clears-password ()
  "A rejected sudo password is forgotten and its transport is terminated."
  :tags '(:sudo)
  (let ((vec (tramp-dissect-file-name
              "/rpc:alice@server|sudo:root@server:/root/"))
        (orig-make-process (symbol-function 'make-process))
        cleared proc)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest _)
                 (setq proc (funcall orig-make-process
                                     :name "tramp-rpc-mock-cat"
                                     :buffer nil
                                     :command '("cat")
                                     :connection-type 'pipe
                                     :noquery t))))
              ((symbol-function 'tramp-rpc--call)
               (lambda (_vec method _params)
                 (should (equal method "system.info"))
                 (signal 'remote-file-error '("RPC transport disconnected"))))
              ((symbol-function 'tramp-rpc--sudo-auth-rejected-p)
               #'always)
              ((symbol-function 'tramp-rpc--clear-sudo-password)
               (lambda (actual-vec)
                 (setq cleared actual-vec))))
      (unwind-protect
          (progn
            (should-error
             (tramp-rpc--start-server-process
              vec "/tmp/tramp-rpc-server" "wrong-password")
             :type 'tramp-rpc-sudo-auth-rejected)
            (should (eq cleared vec))
            (should-not (process-live-p proc))
            (should-not (tramp-rpc--get-connection vec)))
        (when (process-live-p proc)
          (delete-process proc))
        (tramp-rpc--remove-connection vec)))))

(ert-deftest tramp-rpc-mock-test-start-server-generic-failure-keeps-sudo-password ()
  "A non-authentication failure cleans up without discarding sudo credentials."
  :tags '(:sudo)
  (let ((vec (tramp-dissect-file-name
              "/rpc:alice@server|sudo:root@server:/root/"))
        (orig-make-process (symbol-function 'make-process))
        cleared proc)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest _)
                 (setq proc (funcall orig-make-process
                                     :name "tramp-rpc-mock-cat"
                                     :buffer nil
                                     :command '("cat")
                                     :connection-type 'pipe
                                     :noquery t))))
              ((symbol-function 'tramp-rpc--call)
               (lambda (_vec _method _params &optional _connection)
                 (signal 'remote-file-error '("Remote binary not found"))))
              ((symbol-function 'tramp-rpc--sudo-auth-rejected-p)
               #'ignore)
              ((symbol-function 'tramp-rpc--clear-sudo-password)
               (lambda (_actual-vec)
                 (setq cleared t))))
      (unwind-protect
          (progn
            (should-error
             (tramp-rpc--start-server-process
              vec "/tmp/missing-tramp-rpc-server" "valid-password")
             :type 'remote-file-error)
            (should-not cleared)
            (should-not (process-live-p proc))
            (should-not (tramp-rpc--get-connection vec)))
        (when (process-live-p proc)
          (delete-process proc))
        (tramp-rpc--remove-connection vec)))))

(ert-deftest tramp-rpc-mock-test-connect-resignals-sudo-auth-error-without-sudo ()
  "A sudo auth error is not swallowed in normal or never-deploy mode."
  :tags '(:sudo)
  (let ((vec (tramp-dissect-file-name "/rpc:alice@server:/"))
        (tramp-rpc-use-controlmaster nil))
    (dolist (never-deploy '(nil t))
      (let ((tramp-rpc-deploy-never-deploy never-deploy))
        (cl-letf (((symbol-function 'tramp-rpc-deploy-ensure-binary)
                   (lambda (_vec) "/tmp/tramp-rpc-server"))
                  ((symbol-function 'tramp-rpc--cleanup-bootstrap-connection)
                   #'ignore)
                  ((symbol-function 'tramp-rpc--sudo-read-password)
                   (lambda (&rest _)
                     (ert-fail "unexpected sudo password prompt")))
                  ((symbol-function 'tramp-rpc--start-server-process)
                   (lambda (&rest _)
                     (signal 'tramp-rpc-sudo-auth-rejected '("rejected")))))
          (should-error (tramp-rpc--connect vec)
                        :type 'tramp-rpc-sudo-auth-rejected))))))

(ert-deftest tramp-rpc-mock-test-start-server-quit-cleans-partial-connection ()
  "Interrupting the readiness probe removes the partial connection."
  (let ((vec (tramp-dissect-file-name "/rpc:mock:/"))
        (orig-make-process (symbol-function 'make-process))
        proc)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest _)
                 (setq proc (funcall orig-make-process
                                     :name "tramp-rpc-mock-cat"
                                     :buffer nil
                                     :command '("cat")
                                     :connection-type 'pipe
                                     :noquery t))))
              ((symbol-function 'tramp-rpc--call)
               (lambda (&rest _)
                 (signal 'quit nil))))
      (unwind-protect
          (progn
            (should
             (eq (condition-case nil
                     (progn
                       (tramp-rpc--start-server-process
                        vec "/tmp/tramp-rpc-server")
                       nil)
                   (quit 'quit))
                 'quit))
            (should-not (tramp-rpc--get-connection vec))
            (should-not (process-live-p proc)))
        (when (process-live-p proc)
          (delete-process proc))
        (tramp-rpc--remove-connection vec)))))

(ert-deftest tramp-rpc-mock-test-start-server-sudo-noninteractive-uses-n-H ()
  "When sudo has a cached ticket, start the elevated RPC server with sudo -n -H."
  :tags '(:sudo)
  (let ((vec (tramp-dissect-file-name
              "/rpc:alice@server|sudo:root@server:/root/"))
        (orig-make-process (symbol-function 'make-process))
        command sent proc)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest plist)
                 (setq command (plist-get plist :command))
                 (setq proc (funcall orig-make-process
                                      :name "tramp-rpc-mock-cat"
                                      :buffer nil
                                      :command '("cat")
                                      :connection-type 'pipe
                                      :noquery t))))
              ((symbol-function 'process-send-string)
               (lambda (_process string)
                 (setq sent string)))
              ((symbol-function 'tramp-rpc--call)
               (lambda (_vec method _params &optional _connection)
                 (should (equal method "system.info"))
                 `((protocol_revision . ,tramp-rpc-protocol-revision)
                   (uid . 0) (gid . 0) (home . "/root") (shell . "/bin/sh"))))
              ((symbol-function 'tramp-set-connection-local-variables)
               #'ignore))
      (unwind-protect
          (progn
            (should (tramp-rpc--start-server-process
                     vec "/tmp/tramp-rpc-server" nil))
            (should (member "sudo" command))
            (should (member "-n" command))
            (should (member "-H" command))
            (should-not (member "-S" command))
            (should-not (member "-p" command))
            (should-not (member "Password:" command))
            (should-not sent))
        (when (processp proc)
          (delete-process proc))
        (tramp-rpc--remove-connection vec)))))

(ert-deftest tramp-rpc-mock-test-server-binary-unavailable-detection ()
  "Only remote exec failures classify as a deployable missing binary."
  (let ((run-case
         (lambda (exit-status stderr-text)
           (let* ((stderr-buffer (generate-new-buffer " *tramp-rpc-stderr*"))
                  (process (make-process :name "tramp-rpc-mock-sh"
                                        :buffer nil
                                        :command
                                        (list "sh" "-c"
                                              (format "exit %d" exit-status))
                                        :connection-type 'pipe
                                        :coding 'binary
                                        :noquery t
                                        :stderr stderr-buffer)))
             (unwind-protect
                 (progn
                   (with-current-buffer stderr-buffer
                     (insert stderr-text))
                   (while (process-live-p process)
                     (accept-process-output process 0.1))
                   (tramp-rpc--server-binary-unavailable-p process))
               (when (process-live-p process) (delete-process process))
               (when (buffer-live-p stderr-buffer)
                 (kill-buffer stderr-buffer)))))))
    ;; Remote shell: missing binary -> deploy and retry.
    (should (funcall run-case 127
                     "sh: /tmp/tramp-rpc-server: not found\n"))
    ;; Remote shell: non-executable binary -> deploy and retry.
    (should (funcall run-case 126
                     "sh: /tmp/tramp-rpc-server: Permission denied\n"))
    ;; Free-form diagnostics from wrappers or dynamic loaders are not enough.
    (should-not (funcall run-case 1
                         "error while loading shared libraries: No such file or directory\n"))
    (should-not (funcall run-case 125 "Permission denied\n"))
    ;; OpenSSH's own authentication failure (exit 255) must not deploy.
    (should-not (funcall run-case 255
                         "Permission denied (publickey,password).\r\n"))
    ;; A lost ControlMaster socket also matches the text patterns but is
    ;; OpenSSH's own failure (exit 255), not a missing binary.
    (should-not (funcall run-case 255
                         "Control socket connect: No such file or directory\r\n"))))

(ert-deftest tramp-rpc-mock-test-connect-retries-establish-without-active-master ()
  "A failed ControlMaster establish is retried when no live master remains.
The first ssh attempt can die transiently before creating a socket; the
retry must still happen in that case."
  (let* ((vec (tramp-dissect-file-name "/rpc:mock:/"))
         (controlmaster-dir (make-temp-file "tramp-rpc-controlmaster" t))
         (tramp-rpc-controlmaster-path
          (expand-file-name "%C" controlmaster-dir))
         (establish-calls 0))
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--establish-controlmaster)
                   (lambda (_vec)
                     (setq establish-calls (1+ establish-calls))
                     (when (= establish-calls 1)
                       ;; `tramp-process-actions' reports process death and
                       ;; timeout as `file-error' on supported Emacs versions.
                       (signal 'file-error '("process died")))
                     t))
                  ((symbol-function 'tramp-rpc--controlmaster-active-p)
                   #'ignore)
                  ((symbol-function 'tramp-rpc--controlmaster-socket-path)
                   (lambda (_vec) "/nonexistent/tramp-rpc-test-socket"))
                  ((symbol-function 'sleep-for) #'ignore)
                  ((symbol-function 'tramp-rpc--detect-sudo-elevation)
                   #'ignore)
                  ((symbol-function 'tramp-rpc-deploy-expected-binary-localname)
                   (lambda () "/tmp/tramp-rpc-server"))
                  ((symbol-function 'tramp-rpc--start-server-process)
                   #'always))
          (should (tramp-rpc--connect vec))
          (should (= establish-calls 2)))
      (delete-directory controlmaster-dir t))))

(ert-deftest tramp-rpc-mock-test-establish-controlmaster-argv-and-connection-type ()
"The establish command must keep a local PTY but never ask for a remote tty.
OpenSSH prompts on the controlling terminal, so the establish process needs
`process-connection-type' t; the ControlMaster itself must run without a
session terminal (`-N' plus a leading explicit RequestTTY=no) so user SSH
options can not reintroduce one (see #213)."
  (let ((controlmaster-dir (make-temp-file "tramp-rpc-controlmaster" t))
        (tramp-rpc--owned-controlmasters (make-hash-table :test 'equal))
        ssh-args program connection-type process-buffer establish-process
        owned-socket)
    (unwind-protect
        (progn
          (let ((vec (tramp-dissect-file-name "/rpc:mock:/"))
                (tramp-rpc-controlmaster-path
                 (expand-file-name "%C" controlmaster-dir))
                ;; Adversarial: user-supplied args must not win over the
                ;; trailing no-terminal request.
                (tramp-rpc-ssh-args '("-o" "RequestTTY=yes")))
            (setq owned-socket
                  (tramp-rpc--controlmaster-socket-path vec))
            (cl-letf (((symbol-function 'start-process)
                       (lambda (name buffer prog &rest args)
                         (setq program prog
                               ssh-args args
                               process-buffer buffer
                               ;; Establish must have bound t locally around
                               ;; the process start; with a pipe there is no
                               ;; terminal for ssh to prompt on.
                               connection-type process-connection-type)
                         ;; Run a real, harmless child so the process
                         ;; bookkeeping in the caller works.
                         (setq establish-process
                               (make-process
                                :name name
                                :buffer " *tramp-rpc-establish-argv-mock*"
                                :command (list "sleep" "60")
                                :noquery t))))
                      ((symbol-function 'tramp-process-actions) #'ignore)
                      ((symbol-function 'sleep-for) #'ignore))
              ;; Poison the outer value; establish must locally bind t
              ;; around the process start, and a regression to a pipe
              ;; would capture this sentinel and fail the check below.
              (let ((process-connection-type :pipe-regression-sentinel))
                (should (tramp-rpc--establish-controlmaster vec)))))
          ;; The local PTY is what carries password prompts to and from ssh.
          (should (eq connection-type t))
          ;; The session-less master must never request a remote terminal.
          ;; OpenSSH applies the first value of a repeated option, so the
          ;; enforce request must precede the user-supplied one.
          (should (< (seq-position ssh-args "RequestTTY=no")
                     (seq-position ssh-args "RequestTTY=yes")))
          (should (member "ControlMaster=yes" ssh-args))
          (should (member "ControlPersist=no" ssh-args))
          (should (member "-N" ssh-args))
          (should (eq (car (gethash owned-socket
                                   tramp-rpc--owned-controlmasters))
                      establish-process)))
      ;; Resource cleanup runs even when an assertion in the body fails.
      ;; Delete the mock master process before killing its buffers, so
      ;; `kill-buffer' is not asked about a running process.
      (dolist (proc (process-list))
        (when (string-prefix-p "*tramp-rpc-auth" (process-name proc))
          (ignore-errors (delete-process proc))))
      (when (buffer-live-p process-buffer)
        (kill-buffer process-buffer))
      (when (buffer-live-p (get-buffer " *tramp-rpc-establish-argv-mock*"))
        (kill-buffer " *tramp-rpc-establish-argv-mock*"))
      (ignore-errors (delete-directory controlmaster-dir t)))))

(ert-deftest tramp-rpc-mock-test-establish-controlmaster-replaces-lingering-process ()
  "Re-establishing terminates any lingering owned foreground master process."
  (let* ((controlmaster-dir (make-temp-file "tramp-rpc-controlmaster" t))
         (tramp-rpc--owned-controlmasters (make-hash-table :test 'equal))
         (vec (tramp-dissect-file-name "/rpc:mock:/"))
         (tramp-rpc-controlmaster-path
          (expand-file-name "%C" controlmaster-dir))
         (owned-socket (tramp-rpc--controlmaster-socket-path vec))
         (stale-buf (generate-new-buffer " *tramp-rpc-stale-master*"))
         (stale-proc (make-process :name "tramp-rpc-stale-master"
                                   :buffer stale-buf
                                   :command '("sleep" "60")
                                   :noquery t))
         new-proc process-buffer)
    (unwind-protect
        (progn
          (puthash owned-socket (cons stale-proc 12345)
                   tramp-rpc--owned-controlmasters)
          (cl-letf (((symbol-function 'start-process)
                     (lambda (name buffer _prog &rest _args)
                       (setq process-buffer buffer
                             new-proc (make-process
                                       :name name
                                       :buffer " *tramp-rpc-new-master*"
                                       :command '("sleep" "60")
                                       :noquery t))))
                    ((symbol-function 'tramp-process-actions) #'ignore))
            (should (tramp-rpc--establish-controlmaster vec)))
          (should-not (process-live-p stale-proc))
          (should (process-live-p new-proc))
          (should (eq (car (gethash owned-socket tramp-rpc--owned-controlmasters))
                      new-proc)))
      (when (process-live-p stale-proc) (delete-process stale-proc))
      (when (and new-proc (process-live-p new-proc)) (delete-process new-proc))
      (when (buffer-live-p stale-buf) (kill-buffer stale-buf))
      (when (buffer-live-p process-buffer) (kill-buffer process-buffer))
      (when (buffer-live-p (get-buffer " *tramp-rpc-new-master*"))
        (kill-buffer " *tramp-rpc-new-master*"))
      (ignore-errors (delete-directory controlmaster-dir t)))))

(ert-deftest tramp-rpc-mock-test-controlmaster-cleanup-uses-exact-owned-socket ()
  "Cleanup targets the exact owned socket after its auth process exits."
  (let* ((vec-a (tramp-dissect-file-name "/rpc:user-a@same-host:/"))
         (vec-b (tramp-dissect-file-name "/rpc:user-b@same-host:/"))
         (socket-a (make-temp-file "tramp-rpc-owned-a"))
         (socket-b (make-temp-file "tramp-rpc-owned-b"))
         (buffer-a (generate-new-buffer " *tramp-rpc-owned-a*"))
         (buffer-b (generate-new-buffer " *tramp-rpc-owned-b*"))
         (process-a (make-pipe-process :name "tramp-rpc-owned-a"
                                       :buffer buffer-a :noquery t))
         (process-b (make-pipe-process :name "tramp-rpc-owned-b"
                                       :buffer buffer-b :noquery t))
         (tramp-rpc--owned-controlmasters (make-hash-table :test 'equal))
         exit-args)
    (unwind-protect
        (progn
          (puthash socket-a
                   (cons process-a
                         (nth 10 (file-attributes socket-a 'integer)))
                   tramp-rpc--owned-controlmasters)
          (puthash socket-b
                   (cons process-b
                         (nth 10 (file-attributes socket-b 'integer)))
                   tramp-rpc--owned-controlmasters)
          ;; ControlPersist can outlive this establishing process.
          (delete-process process-a)
          (cl-letf (((symbol-function 'tramp-rpc--controlmaster-socket-path)
                     (lambda (vec)
                       (if (equal (tramp-file-name-user vec) "user-a")
                           socket-a
                         socket-b)))
                    ((symbol-function 'call-process)
                     (lambda (_program _infile _destination _display &rest args)
                       (setq exit-args args)
                       0)))
            (tramp-rpc--cleanup-controlmaster-unlocked vec-a))
          (should (member (format "ControlPath=%s" socket-a) exit-args))
          (should-not (member (format "ControlPath=%s" socket-b) exit-args))
          (should-not (gethash socket-a tramp-rpc--owned-controlmasters))
          (should (eq (car (gethash socket-b tramp-rpc--owned-controlmasters))
                      process-b))
          (should (process-live-p process-b)))
      (when (process-live-p process-a) (delete-process process-a))
      (when (process-live-p process-b) (delete-process process-b))
      (when (buffer-live-p buffer-a) (kill-buffer buffer-a))
      (when (buffer-live-p buffer-b) (kill-buffer buffer-b))
      (when (file-exists-p socket-a) (delete-file socket-a))
      (when (file-exists-p socket-b) (delete-file socket-b)))))

(ert-deftest tramp-rpc-mock-test-controlmaster-cleanup-skips-replaced-socket ()
  "Cleanup does not send ssh -O exit when the socket was replaced by another Emacs.
After our ControlMaster expires, another Emacs may create a new socket at the
same path.  The stored inode no longer matches, so we must not close it."
  (let* ((vec (tramp-dissect-file-name "/rpc:user@same-host:/"))
         (original-socket (make-temp-file "tramp-rpc-orig-sock"))
         (original-inode (nth 10 (file-attributes original-socket 'integer)))
         (proc-buf (generate-new-buffer " *tramp-rpc-sock-test*"))
         (proc (make-pipe-process :name "tramp-rpc-sock-test"
                                  :buffer proc-buf :noquery t))
         (tramp-rpc--owned-controlmasters (make-hash-table :test 'equal))
         exit-called)
    (unwind-protect
        (progn
          ;; Record the original socket inode.
          (puthash original-socket (cons proc original-inode)
                   tramp-rpc--owned-controlmasters)
          ;; Simulate our master expiring and another Emacs creating a
          ;; replacement at the same path (different inode).
          (delete-file original-socket)
          (write-region "" nil original-socket nil 'silent)
          ;; The replacement socket has a different inode.
          (should-not (equal original-inode
                             (nth 10 (file-attributes original-socket 'integer))))
          (cl-letf (((symbol-function 'tramp-rpc--controlmaster-socket-path)
                     (lambda (_vec) original-socket))
                    ((symbol-function 'call-process)
                     (lambda (_program _infile _destination _display &rest args)
                       (when (member "-O" args)
                         (setq exit-called t))
                       0)))
            (tramp-rpc--cleanup-controlmaster-unlocked vec))
          ;; Must not have issued ssh -O exit to the replacement socket.
          (should-not exit-called))
      (when (process-live-p proc) (delete-process proc))
      (when (buffer-live-p proc-buf) (kill-buffer proc-buf))
      (when (file-exists-p original-socket) (delete-file original-socket)))))

(ert-deftest tramp-rpc-mock-test-controlmaster-action-tolerates-late-socket ()
  "A dead establish process still succeeds when its socket appears late.
With ControlPersist the ssh parent exits as soon as the master forks to the
background, which can precede the socket becoming visible."
  (let* ((dir (make-temp-file "tramp-rpc-sock" t))
         (sock (expand-file-name "sock" dir))
         (proc-buf (generate-new-buffer " *tramp-rpc-mock-dead*"))
         (proc (make-process :name "tramp-rpc-mock-dead"
                             :buffer proc-buf
                             :command '("true")
                             :connection-type 'pipe
                             :noquery t))
         (tramp-rpc--controlmaster-socket-path sock)
         (tramp-rpc--controlmaster-socket-grace-retries 2)
         (tramp-rpc--controlmaster-socket-grace-delay 0))
    (unwind-protect
        (progn
          (while (process-live-p proc)
            (accept-process-output proc 0.1))
          ;; Create the socket between the two deterministic grace checks.
          (cl-letf (((symbol-function 'sleep-for)
                     (lambda (&rest _)
                       (write-region "" nil sock nil 'silent))))
            (should (eq (catch 'tramp-action
                          (tramp-rpc--action-controlmaster-established proc nil))
                        'ok))))
      (ignore-errors (delete-process proc))
      (when (buffer-live-p proc-buf)
        (kill-buffer proc-buf))
      (ignore-errors (delete-directory dir t)))))

(ert-deftest tramp-rpc-mock-test-controlmaster-action-dead-without-socket ()
  "A dead establish process without a socket reports process-died."
  (let* ((dir (make-temp-file "tramp-rpc-sock" t))
         (sock (expand-file-name "sock" dir))
         (proc-buf (generate-new-buffer " *tramp-rpc-mock-dead*"))
         (proc (make-process :name "tramp-rpc-mock-dead"
                             :buffer proc-buf
                             :command '("true")
                             :connection-type 'pipe
                             :noquery t))
         (tramp-rpc--controlmaster-socket-path sock)
         (tramp-rpc--controlmaster-socket-grace-retries 1)
         (tramp-rpc--controlmaster-socket-grace-delay 0))
    (unwind-protect
        (progn
          (while (process-live-p proc)
            (accept-process-output proc 0.1))
          (cl-letf (((symbol-function 'sleep-for) #'ignore))
            (should (eq (catch 'tramp-action
                          (tramp-rpc--action-controlmaster-established proc nil))
                        'process-died))))
      (ignore-errors (delete-process proc))
      (when (buffer-live-p proc-buf)
        (kill-buffer proc-buf))
      (ignore-errors (delete-directory dir t)))))

(ert-deftest tramp-rpc-mock-test-connect-keeps-active-master-on-establish-failure ()
  "A failed establish must not retry over a still-active ControlMaster."
  (let* ((vec (tramp-dissect-file-name "/rpc:mock:/"))
         (controlmaster-dir (make-temp-file "tramp-rpc-controlmaster" t))
         (tramp-rpc-controlmaster-path
          (expand-file-name "%C" controlmaster-dir))
         (establish-calls 0))
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--establish-controlmaster)
                   (lambda (_vec)
                     (setq establish-calls (1+ establish-calls))
                     (signal 'file-error '("process died"))))
                  ((symbol-function 'tramp-rpc--controlmaster-active-p)
                   #'always)
                  ((symbol-function 'tramp-rpc--controlmaster-socket-path)
                   (lambda (_vec) "/nonexistent/tramp-rpc-test-socket"))
                  ((symbol-function 'sleep-for) #'ignore)
                  ((symbol-function 'tramp-rpc--detect-sudo-elevation)
                   #'ignore))
          (should-error (tramp-rpc--connect vec) :type 'file-error)
          (should (= establish-calls 1)))
      (delete-directory controlmaster-dir t))))

(ert-deftest tramp-rpc-mock-test-capability-probes-retry-only-transient-errors ()
  "Capability probes retry RPC errors but cache successful negative results."
  (let ((vec (tramp-dissect-file-name "/rpc:capabilities:/"))
        (acl-calls 0)
        (selinux-calls 0))
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method params)
                     (should (equal method "process.run"))
                     (pcase (alist-get 'cmd params)
                       ("getfacl"
                        (setq acl-calls (1+ acl-calls))
                        (if (= acl-calls 1)
                            (signal 'remote-file-error '("temporary failure"))
                          '((exit_code . 0))))
                       ("selinuxenabled"
                        (setq selinux-calls (1+ selinux-calls))
                        '((exit_code . 1)))
                       (command
                        (ert-fail (format "Unexpected capability probe: %S"
                                          command)))))))
          (should-not (tramp-rpc--acl-enabled-p vec))
          (should (tramp-rpc--acl-enabled-p vec))
          (should (tramp-rpc--acl-enabled-p vec))
          (should (= acl-calls 2))
          (should (tramp-rpc--get-route-connection-property
                   vec " rpc-acl-enabled" nil))
          (should-not (tramp-get-connection-property
                       vec " rpc-acl-enabled" nil))
          (should-not (tramp-rpc--selinux-enabled-p vec))
          (should-not (tramp-rpc--selinux-enabled-p vec))
          (should (= selinux-calls 1))
          (should (eq (tramp-rpc--get-route-connection-property
                       vec " rpc-selinux-enabled" t)
                      nil)))
      (tramp-flush-connection-properties vec))))

(ert-deftest tramp-rpc-mock-test-password-string-unwraps-auth-source-entry ()
  "Normalize auth-source plist secrets before sending them to sudo -S."
  :tags '(:sudo)
  (should (equal (tramp-rpc--password-string
                  '(:host "x220-nixos" :user "arthur" :port "sudo"
                    :secret (lambda () "secret")))
                 "secret")))

(ert-deftest tramp-rpc-mock-test-controlmaster-socket-shared ()
  "Test that sudo and normal connections share the ControlMaster socket."
  :tags '(:multi-hop :sudo)
  (let ((normal-vec (make-tramp-file-name :method "rpc" :user "alice"
                                          :host "server" :localname "/home"))
        (sudo-vec (tramp-dissect-file-name
                   "/rpc:alice@server|sudo:root@server:/root")))
    ;; Both should produce the same ControlMaster socket path
    (should (equal (tramp-rpc--controlmaster-socket-path normal-vec)
                   (tramp-rpc--controlmaster-socket-path sudo-vec)))))

;;; ============================================================================
;;; VC handler tests (No server or SSH required)
;;; ============================================================================

(defun tramp-rpc-mock-test--reject-real-vc-exec-after (&rest _args)
  "Stand in for the stock `vc-exec-after', which must not be reached."
  (error "Unexpected process state"))

(ert-deftest tramp-rpc-mock-test-vc-exec-after-logical-exit-runs-code ()
  "Test `vc-exec-after' handler treats exited TRAMP-RPC relays as done."
  :tags '(:vc-handler)
  (let* ((buffer (generate-new-buffer " *tramp-rpc-vc-exec-after-test*"))
         (proc (make-process :name "tramp-rpc-vc-exec-after-test"
                             :buffer buffer
                             :command '("sh" "-c" "sleep 60")
                             :noquery t))
         (ran nil))
    (unwind-protect
        (with-current-buffer buffer
          (tramp-rpc-mock-test--remote-state proc :pid 123)
          (tramp-rpc-mock-test--remote-state proc :exited t)
          ;; Pass PROC explicitly so the check does not depend on
          ;; `get-buffer-process' picking the relay out of the buffer.
          (tramp-rpc--vc-exec-after-advice
           #'tramp-rpc-mock-test--reject-real-vc-exec-after
           (lambda () (setq ran t)) nil proc)
          (should ran))
      (set-process-sentinel proc #'ignore)
      (when (process-live-p proc)
        (delete-process proc))
      (kill-buffer buffer))))

(ert-deftest tramp-rpc-mock-test-vc-exec-after-raw-closed-state-runs-code ()
  "Test `vc-exec-after' handler handles raw non-run relay states."
  :tags '(:vc-handler)
  (let* ((buffer (generate-new-buffer " *tramp-rpc-vc-exec-after-test*"))
         (proc (make-process :name "tramp-rpc-vc-exec-after-test"
                             :buffer buffer
                             :command '("sh" "-c" "sleep 60")
                             :noquery t))
         (ran nil))
    (unwind-protect
        (with-current-buffer buffer
          (tramp-rpc-mock-test--remote-state proc :pid 123)
          ;; Simulate native-compiled VC observing a raw relay state such as
          ;; `closed' rather than the logical state from TRAMP-RPC handler.
          (cl-letf (((symbol-function 'process-status)
                     (let ((original (symbol-function 'process-status)))
                       (lambda (p) (if (eq p proc) 'closed (funcall original p))))))
            (tramp-rpc--vc-exec-after-advice
             #'tramp-rpc-mock-test--reject-real-vc-exec-after
             (lambda () (setq ran t))))
          (should ran))
      (set-process-sentinel proc #'ignore)
      (when (process-live-p proc)
        (delete-process proc))
      (kill-buffer buffer))))

(ert-deftest tramp-rpc-mock-test-vc-exec-after-running-process-no-private-vc-sentinel ()
  "Test run-state handler doesn't call removed `vc--process-sentinel'."
  :tags '(:vc-handler)
  (require 'vc-dispatcher)
  (let* ((buffer (generate-new-buffer " *tramp-rpc-vc-exec-after-test*"))
         (proc (make-process :name "tramp-rpc-vc-exec-after-test"
                             :buffer buffer
                             :command '("sh" "-c" "sleep 60")
                             :noquery t))
         (ran nil))
    (unwind-protect
        (with-current-buffer buffer
          (tramp-rpc-mock-test--remote-state proc :pid 123)
          (cl-letf (((symbol-function 'vc--process-sentinel)
                     (lambda (&rest _) (error "vc--process-sentinel called"))))
            (tramp-rpc--vc-exec-after-advice
             #'tramp-rpc-mock-test--reject-real-vc-exec-after
             (lambda () (setq ran t)))
            (cl-letf (((symbol-function 'process-status)
                       (let ((original (symbol-function 'process-status)))
                         (lambda (p) (if (eq p proc) 'exit (funcall original p)))))
                      ((symbol-function 'process-exit-status)
                       (let ((original (symbol-function 'process-exit-status)))
                         (lambda (p) (if (eq p proc) 0 (funcall original p))))))
              (funcall (process-sentinel proc) proc "finished")))
          (should ran))
      (set-process-sentinel proc #'ignore)
      (when (process-live-p proc)
        (delete-process proc))
      (kill-buffer buffer))))

(ert-deftest tramp-rpc-mock-test-vc-exec-after-nested-in-immediate-code ()
  "CODE run at once for a missing process still routes nested relays."
  :tags '(:vc-handler)
  (require 'vc-dispatcher)
  (let* ((default-directory "/rpc:mock:/tmp/")
         (proc (make-process :name "tramp-rpc-vc-exec-after-nested"
                             :command '("sh" "-c" "sleep 60")
                             :noquery t))
         (ran nil))
    (unwind-protect
        (with-temp-buffer
          (tramp-rpc-mock-test--remote-state proc :pid 123)
          (tramp-rpc-mock-test--remote-state proc :exited t)
          ;; Native-compiled VC may observe the raw relay state.
          (cl-letf (((symbol-function 'process-status)
                     (let ((original (symbol-function 'process-status)))
                       (lambda (p)
                         (if (eq p proc) 'closed (funcall original p))))))
            ;; No buffer process, so the stock code runs CODE immediately.
            (vc-exec-after
             (lambda ()
               (apply #'vc-exec-after (lambda () (setq ran t))
                      (list nil proc)))))
          (should ran))
      (set-process-sentinel proc #'ignore)
      (when (process-live-p proc)
        (delete-process proc)))))

(ert-deftest tramp-rpc-mock-test-dir-locals-cache-covers-uses-containment ()
  "Ensure cache coverage check uses containment, not string length."
  :tags '(:dir-locals)
  (let ((locals "/tmp/a/b/")
        (cache "/tmp/a/b/c/d/")
        (sibling "/tmp/a/very-long-dirname/"))
    ;; These directories need not exist; this is a lexical containment check.
    (should (tramp-rpc--dir-locals-cache-covers-p locals locals))
    (should (tramp-rpc--dir-locals-cache-covers-p locals cache))
    ;; A sibling with a longer string must not be treated as contained.
    (should-not (tramp-rpc--dir-locals-cache-covers-p locals sibling))))

(ert-deftest tramp-rpc-mock-test-locate-dominating-file-unquotes-and-requotes-paths ()
  "Ensure locate-dominating handler unquotes RPC paths for transport.
Quoted RPC localnames (/: prefix) must be unquoted for server filesystem
operations and re-quoted on the way back."
  :tags '(:dir-locals)
  (let (captured-file)
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (_vec method params)
                 (should (string= method "highlevel.locate_dominating_file_multi"))
                 (should (msgpack-bin-p (alist-get 'file params)))
                 (setq captured-file
                       (tramp-rpc--decode-string (alist-get 'file params)))
                 (list (encode-coding-string "/tmp/tramp-rpc-root/.git" 'utf-8 t)))))
      (let* ((default-directory "/rpc:host:/:/tmp/tramp-rpc-root/subdir/")
             (result (tramp-rpc-handle-locate-dominating-file "foo" ".git")))
        (should (equal captured-file "/tmp/tramp-rpc-root/subdir/foo"))
        (should (equal result "/rpc:host:/:/tmp/tramp-rpc-root/"))))))

(ert-deftest tramp-rpc-mock-test-locate-dominating-file-expands-tilde ()
  "Ensure the locate-dominating handler expands a tilde before the RPC call.
`find-file' abbreviates the remote home directory, so buffer paths reach
this handler in tilde form.  Expanding here also keeps the search path and
the returned directory in the one form
`tramp-rpc--locate-dominating-before-stop-p' compares."
  :tags '(:dir-locals)
  (let (captured-file)
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (_vec method params)
                 (should (string= method "highlevel.locate_dominating_file_multi"))
                 (should (msgpack-bin-p (alist-get 'file params)))
                 (setq captured-file
                       (tramp-rpc--decode-string (alist-get 'file params)))
                 (list (encode-coding-string "/home/user/project/.git" 'utf-8 t))))
              ((symbol-function 'tramp-get-home-directory)
               (lambda (&rest _) "/home/user")))
      (let ((result (tramp-rpc-handle-locate-dominating-file
                     "/rpc:host:~/project/src/" ".git")))
        (should (equal captured-file "/home/user/project/src/"))
        (should (equal result "/rpc:host:/home/user/project/"))))))

(ert-deftest tramp-rpc-mock-test-locate-dominating-file-respects-stop-regexp ()
  "Ensure locate-dominating handler filters results above stop regexp."
  :tags '(:dir-locals)
  (cl-letf (((symbol-function 'tramp-rpc--call)
             (lambda (_vec method _params)
               (should (string= method "highlevel.locate_dominating_file_multi"))
               (list (encode-coding-string "/tmp/tramp-rpc-root/.git" 'utf-8 t)))))
    (let* ((default-directory "/rpc:host:/tmp/tramp-rpc-root/a/b/c/")
           (locate-dominating-stop-dir-regexp
            (regexp-quote "/tmp/tramp-rpc-root/a/b/")))
      (should-not (tramp-rpc-handle-locate-dominating-file "foo" ".git")))))

(ert-deftest tramp-rpc-mock-test-dir-locals-all-files-unquotes-and-requotes-paths ()
  "Ensure dir-locals-all-files handler preserves quoted RPC localnames."
  :tags '(:dir-locals)
  (let (captured-directory)
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (_vec method params)
                 (should (string= method "highlevel.test_files_in_dir"))
                 (should (msgpack-bin-p (alist-get 'directory params)))
                 (setq captured-directory
                       (tramp-rpc--decode-string (alist-get 'directory params)))
                 (list (encode-coding-string "/tmp/tramp-rpc-root/.dir-locals.el"
                                             'utf-8 t)))))
      (let ((result (tramp-rpc-handle-dir-locals--all-files
                     "/rpc:host:/:/tmp/tramp-rpc-root/" nil)))
        (should (equal captured-directory "/tmp/tramp-rpc-root"))
        (should (equal result
                       '("/rpc:host:/:/tmp/tramp-rpc-root/.dir-locals.el")))))))

;;; ============================================================================
;;; Non-essential / recentf Tests (No server or SSH required)
;;; ============================================================================

(ert-deftest tramp-rpc-mock-test-ensure-connection-throws-non-essential ()
  "Test that `tramp-rpc--ensure-connection' throws when non-essential is t.
With no live connection and `non-essential' bound to t,
`tramp-connectable-p' returns nil and the function must throw
`non-essential' rather than attempting a 60s SSH handshake."
  :tags '(:non-essential)
  (let* ((vec (make-tramp-file-name :method "rpc" :host "unreachable-test-host"
                                    :localname "/tmp"))
         (non-essential t)
         (result (catch 'non-essential
                   (tramp-rpc--ensure-connection vec)
                   'did-not-throw)))
    (should (eq result 'non-essential))))

(ert-deftest tramp-rpc-mock-test-ensure-connection-allows-when-essential ()
  "Test that `tramp-rpc--ensure-connection' does NOT throw when non-essential is nil.
It should attempt to connect (and fail), not silently bail."
  :tags '(:non-essential)
  (let* ((vec (make-tramp-file-name :method "rpc" :host "unreachable-test-host"
                                    :localname "/tmp"))
         (non-essential nil))
    ;; With non-essential nil, it should try to connect and signal an error
    ;; (not throw 'non-essential).  Keep this deterministic and local.
    (cl-letf (((symbol-function 'tramp-rpc--connect)
               (lambda (_vec)
                 (signal 'remote-file-error '("mock connection failure")))))
      (should-error
       (tramp-rpc--ensure-connection vec)
       :type 'remote-file-error))))

(ert-deftest tramp-rpc-mock-test-ensure-connection-refuses-reentrant-connect ()
  "A nested connect to a host being connected to must not start.
Timers can run while `tramp-rpc--connect' waits for ssh or deploy output.
When such a timer needs the same host, the nested attempt must fail before
it touches the outer attempt's state, while other hosts still connect."
  :tags '(:non-essential)
  (skip-unless tramp-rpc-mock-test--tramp-rpc-loaded)
  (let* ((vec (make-tramp-file-name :method "rpc" :host "reentrant-test-host"
                                    :localname "/tmp"))
         (other (make-tramp-file-name :method "rpc" :host "other-test-host"
                                      :localname "/tmp"))
         (non-essential nil)
         connected nested-error)
    (cl-letf (((symbol-function 'tramp-rpc--connect)
               (lambda (v)
                 (push (tramp-file-name-host v) connected)
                 (when (equal v vec)
                   ;; What a timer firing during connection setup does.
                   (setq nested-error
                         (condition-case err
                             (progn (tramp-rpc--ensure-connection vec) nil)
                           (remote-file-error err)))
                   (tramp-rpc--ensure-connection other))
                 'connected)))
      (should (eq (tramp-rpc--ensure-connection vec) 'connected))
      (should (equal connected '("other-test-host" "reentrant-test-host")))
      (should (equal (cadr nested-error) "Forbidden reentrant call of Tramp"))
      ;; Once the outer attempt has finished, the host is connectable again.
      (setq connected nil)
      (should (eq (tramp-rpc--ensure-connection vec) 'connected))
      (should (member "reentrant-test-host" connected)))))

(ert-deftest tramp-rpc-mock-test-handler-catches-non-essential ()
  "Test that `tramp-rpc-file-name-handler' falls back for non-essential ops.
When `non-essential' is t and no connection exists, file-exists-p on
a remote path should return nil (local fallback) instead of signaling."
  :tags '(:non-essential)
  (let ((non-essential t))
    ;; file-exists-p should return nil (local handler), not signal an error
    (should-not (file-exists-p "/rpc:unreachable-test-host:/no/such/path"))))

(ert-deftest tramp-rpc-mock-test-handler-file-remote-p-non-essential ()
  "Test that `file-remote-p' never triggers a connection attempt.
The handler should bind non-essential to t for file-remote-p,
so it works even when non-essential was nil."
  :tags '(:non-essential)
  (let ((non-essential nil))
    ;; file-remote-p should return the remote part without connecting
    (should (file-remote-p "/rpc:somehost:/path"))))

(ert-deftest tramp-rpc-mock-test-recentf-cleanup ()
  "Test that upstream `tramp-recentf-cleanup' removes matching entries.
tramp-rpc delegates recentf cleanup to the upstream function from
tramp-integration.el, registered on `tramp-cleanup-connection-hook'.
Uses an existing local path so `recentf-cleanup' does not also
discard it for being unreadable."
  :tags '(:non-essential :recentf)
  (require 'recentf)
  (let* ((vec (make-tramp-file-name :method "rpc" :host "myhost"
                                    :localname "/dummy"))
         (local-file (expand-file-name "test/tramp-rpc-mock-tests.el"
                                       tramp-rpc-mock-test--project-root))
         (recentf-list (list "/rpc:myhost:/foo/bar"
                              "/rpc:myhost:/baz"
                              "/rpc:otherhost:/keep"
                              local-file)))
    (tramp-recentf-cleanup vec)
    ;; Only myhost entries should be removed; other remote and local kept.
    ;; recentf-cleanup abbreviates paths (~ for home), so compare
    ;; with abbreviate-file-name.
    (should (equal recentf-list
                   (list "/rpc:otherhost:/keep"
                         (abbreviate-file-name local-file))))))

(ert-deftest tramp-rpc-mock-test-recentf-cleanup-all ()
  "Test that upstream `tramp-recentf-cleanup-all' removes all remote entries.
tramp-rpc delegates recentf cleanup to the upstream function from
tramp-integration.el, registered on `tramp-cleanup-all-connections-hook'.
Uses an existing local path so `recentf-cleanup' does not also
discard it for being unreadable."
  :tags '(:non-essential :recentf)
  (require 'recentf)
  ;; Use a path that actually exists so recentf-cleanup keeps it.
  ;; recentf-cleanup removes entries that match recentf-exclude OR
  ;; that fail the readability check.
  (let* ((local-file (expand-file-name "test/tramp-rpc-mock-tests.el"
                                       tramp-rpc-mock-test--project-root))
         (recentf-list (list "/rpc:host1:/foo"
                              "/ssh:host2:/bar"
                              local-file
                              "/rpc:host3:/baz")))
    (tramp-recentf-cleanup-all)
    ;; All remote entries should be removed, existing local file kept.
    ;; recentf-cleanup abbreviates paths (~ for home), so compare
    ;; with abbreviate-file-name.
    (should (equal recentf-list (list (abbreviate-file-name local-file))))))

;;; ============================================================================
;;; Tilde Quoting Tests
;;; ============================================================================

;; Verify that paths passed to shell commands use `tramp-shell-quote-argument'
;; (which preserves tilde expansion) rather than raw `shell-quote-argument'
;; (which escapes the tilde and breaks cd ~/... on the remote).

(ert-deftest tramp-rpc-mock-test-shell-quote-preserves-tilde ()
  "Test that `tramp-shell-quote-argument' preserves leading tilde."
  ;; tramp-shell-quote-argument is defined in tramp.el, always available.
  (should (string-prefix-p "~/" (tramp-shell-quote-argument "~/projects")))
  (should (equal "~" (tramp-shell-quote-argument "~")))
  (should (string-prefix-p "~user/" (tramp-shell-quote-argument "~user/dir"))))

(ert-deftest tramp-rpc-mock-test-shell-quote-tilde-vs-raw ()
  "Demonstrate the bug: raw `shell-quote-argument' escapes tilde."
  ;; raw shell-quote-argument escapes tilde (the bug this fix addresses)
  (should (string-prefix-p "\\~" (shell-quote-argument "~/projects")))
  ;; tramp-shell-quote-argument does not
  (should-not (string-prefix-p "\\~" (tramp-shell-quote-argument "~/projects"))))

(ert-deftest tramp-rpc-mock-test-shell-quote-absolute-path ()
  "Test that absolute paths are quoted normally by both functions."
  (should (equal (shell-quote-argument "/home/user/projects")
                 (tramp-shell-quote-argument "/home/user/projects"))))

(ert-deftest tramp-rpc-mock-test-shell-quote-path-with-spaces ()
  "Test that paths with spaces after tilde are properly quoted."
  (let ((quoted (tramp-shell-quote-argument "~/my projects")))
    ;; Tilde should be preserved
    (should (string-prefix-p "~/" quoted))
    ;; The space should be escaped (backslash-space on Unix)
    (should (string-match-p "\\\\ " quoted))))

;;; ============================================================================
;;; Remote Process Environment Tests (No server or SSH required)
;;; ============================================================================

(defmacro tramp-rpc-mock-test--with-environment-connection (vec &rest body)
  "Run BODY with a live local transport registered for VEC, without SSH."
  (declare (indent 1) (debug t))
  (let ((buffer (make-symbol "buffer"))
        (process (make-symbol "process")))
    `(let* ((tramp-rpc--connections (make-hash-table :test 'equal))
            (,buffer (generate-new-buffer " *tramp-rpc-environment-test*"))
            (,process (make-pipe-process :name "tramp-rpc-environment-test"
                                         :buffer ,buffer :noquery t)))
       (unwind-protect
           (progn
             (tramp-rpc--set-connection ,vec ,process ,buffer)
             ,@body)
         (delete-process ,process)
         (kill-buffer ,buffer)
         (tramp-flush-connection-properties ,vec)))))

(ert-deftest tramp-rpc-mock-test-remote-path-environment-uses-tramp-remote-path ()
  "Test that `tramp-remote-path' becomes a PATH environment entry."
  (let ((tramp-rpc-remote-path nil)
        (tramp-remote-path '(tramp-default-remote-path
                             "~/.cargo/bin"
                             tramp-own-remote-path
                             "/usr/bin"
                             unsupported-entry))
        (vec (make-tramp-file-name :method "rpc" :host "host" :user "user"
                                   :localname "/")))
    (tramp-rpc-mock-test--with-environment-connection vec
      (cl-letf (((symbol-function 'tramp-rpc--call-batch)
                 (lambda (_vec requests)
                   (make-list (length requests) '((type . "directory")))))
                ((symbol-function 'tramp-rpc--fetch-default-remote-path)
                 (lambda (_vec) '("/bin" "/usr/bin")))
                ((symbol-function 'tramp-rpc--server-exec-path) #'ignore)
                ((symbol-function 'tramp-rpc--fetch-remote-exec-path)
                 (lambda (_vec) '("/home/user/.local/bin" "/usr/bin")))
                ((symbol-function 'tramp-get-home-directory)
                 (lambda (_vec &optional _user) "/home/user")))
        (should (equal (tramp-rpc--remote-path-environment vec)
                       '(("PATH" . "/bin:/usr/bin:/home/user/.cargo/bin:/home/user/.local/bin"))))))))

(ert-deftest tramp-rpc-mock-test-remote-path-drops-missing-dirs-in-one-batch ()
  "Candidate PATH directories are checked with a single batch request."
  (let ((tramp-rpc-remote-path nil)
        (tramp-remote-path '("/bin" "/missing" "/file" "/usr/bin"))
        (vec (make-tramp-file-name :method "rpc" :host "host" :localname "/"))
        (batches 0))
    (cl-letf (((symbol-function 'tramp-rpc--call-batch)
               (lambda (_vec requests)
                 (cl-incf batches)
                 (mapcar (lambda (request)
                           (pcase (tramp-rpc--decode-string
                                   (alist-get 'path (cdr request)))
                             ("/missing" '(:error (:code -32001)))
                             ("/file" '((type . "file")))
                             (_ '((type . "directory")))))
                         requests))))
      (should (equal (tramp-rpc--compute-remote-path vec)
                     '(("/bin" "/usr/bin") . t)))
      (should (= batches 1)))))

(ert-deftest tramp-rpc-mock-test-remote-path-keeps-dirs-when-check-fails ()
  "A failed directory check keeps every candidate and is not cached."
  (let ((tramp-rpc-remote-path nil)
        (tramp-remote-path '("/bin" "/missing"))
        (vec (make-tramp-file-name :method "rpc" :host "host" :localname "/"))
        (batches 0))
    (tramp-rpc-mock-test--with-environment-connection vec
      (cl-letf (((symbol-function 'tramp-rpc--call-batch)
                 (lambda (&rest _)
                   (cl-incf batches)
                   (signal 'remote-file-error '("RPC transport closed")))))
        (dotimes (_ 2)
          (should (equal (tramp-rpc--cached-remote-path vec) '("/bin" "/missing"))))
        (should (= batches 2))))))

(ert-deftest tramp-rpc-mock-test-remote-path-environment-compat-override ()
  "Test deprecated `tramp-rpc-remote-path' still overrides `tramp-remote-path'."
  (let ((tramp-rpc-remote-path '(tramp-rpc-own-remote-path "/custom/bin"))
        (tramp-remote-path '("/ignored/bin"))
        (vec (make-tramp-file-name :method "rpc" :host "host" :user "user"
                                   :localname "/")))
    (tramp-rpc-mock-test--with-environment-connection vec
      (cl-letf (((symbol-function 'tramp-rpc--call-batch)
                 (lambda (_vec requests)
                   (make-list (length requests) '((type . "directory")))))
                ((symbol-function 'tramp-rpc--server-exec-path) #'ignore)
                ((symbol-function 'tramp-rpc--fetch-remote-exec-path)
                 (lambda (_vec) '("/login/bin"))))
        (should (equal (tramp-rpc--remote-path-environment vec)
                       '(("PATH" . "/login/bin:/custom/bin"))))))))

(ert-deftest tramp-rpc-mock-test-own-remote-path-prefers-server-path ()
  "`tramp-own-remote-path' uses the server's PATH without a login shell."
  (let ((tramp-rpc-remote-path nil)
        (tramp-remote-path '(tramp-own-remote-path "/usr/bin"))
        (tramp-rpc-own-remote-path-from-server t)
        (vec (make-tramp-file-name :method "rpc" :host "host" :user "user"
                                   :localname "/")))
    (cl-letf (((symbol-function 'tramp-rpc--call-batch)
               (lambda (_vec requests)
                 (make-list (length requests) '((type . "directory")))))
              ((symbol-function 'tramp-rpc--system-info)
               (lambda (_vec) '((path . "/srv/bin:/usr/bin"))))
              ((symbol-function 'tramp-rpc--fetch-remote-exec-path)
               (lambda (_vec) (error "Login shell must not run"))))
      (should (equal (tramp-rpc--compute-remote-path vec)
                     '(("/srv/bin" "/usr/bin") . t))))
    (let ((tramp-rpc-own-remote-path-from-server nil))
      (cl-letf (((symbol-function 'tramp-rpc--call-batch)
                 (lambda (_vec requests)
                   (make-list (length requests) '((type . "directory")))))
                ((symbol-function 'tramp-rpc--system-info)
                 (lambda (_vec) '((path . "/srv/bin"))))
                ((symbol-function 'tramp-rpc--fetch-remote-exec-path)
                 (lambda (_vec) '("/login/bin"))))
        (should (equal (tramp-rpc--compute-remote-path vec)
                       '(("/login/bin" "/usr/bin") . t)))))))

(ert-deftest tramp-rpc-mock-test-file-executable-p-uses-server-access ()
  "The server's access(X_OK) result decides without uid/gid/groups lookups."
  (dolist (case '((0 . t) (13 . nil)))
    (cl-letf (((symbol-function 'tramp-rpc--call-file-access)
               (lambda (_vec _path mode &optional _parent)
                 (should (equal mode "x"))
                 `((errno . ,(car case)) (message . ""))))
              ((symbol-function 'tramp-get-remote-uid)
               (lambda (&rest _) (error "uid must not be fetched")))
              ((symbol-function 'tramp-get-remote-gid)
               (lambda (&rest _) (error "gid must not be fetched")))
              ((symbol-function 'tramp-get-remote-groups)
               (lambda (&rest _) (error "groups must not be fetched"))))
      (let ((file (format "/rpc:host:/bin/exec-errno-%s" (car case))))
        (tramp-flush-file-properties (tramp-dissect-file-name file) "/bin/")
        (should (eq (cdr case)
                    (and (tramp-rpc-handle-file-executable-p file) t)))))))

(ert-deftest tramp-rpc-mock-test-compute-remote-path-reports-failed-fetch ()
  "A failed login-shell PATH fetch leaves the result incomplete."
  (let ((tramp-rpc-remote-path nil)
        (tramp-remote-path '(tramp-own-remote-path "/usr/bin"))
        (vec (make-tramp-file-name :method "rpc" :host "host" :user "user"
                                   :localname "/")))
    (cl-letf (((symbol-function 'tramp-rpc--call-batch)
               (lambda (_vec requests)
                 (make-list (length requests) '((type . "directory")))))
              ((symbol-function 'tramp-rpc--get-remote-login-shell)
               (lambda (_vec) "/bin/sh"))
              ((symbol-function 'tramp-rpc--call)
               (lambda (&rest _)
                 (signal 'remote-file-error '("Timeout waiting for RPC response")))))
      (should (equal (tramp-rpc--compute-remote-path vec) '(("/usr/bin")))))))

(ert-deftest tramp-rpc-mock-test-remote-path-not-cached-after-failure ()
  "Recompute a degraded remote PATH instead of caching it."
  (let ((vec (make-tramp-file-name :method "rpc" :host "host" :user "user"
                                   :localname "/"))
        (tramp-rpc-remote-path '("/usr/bin"))
        (batches 0))
    (tramp-rpc-mock-test--with-environment-connection vec
      (cl-letf (((symbol-function 'tramp-rpc--call-batch)
                 (lambda (&rest _)
                   (if (= (cl-incf batches) 1)
                       (signal 'remote-file-error '("RPC transport closed"))
                     '(((type . "directory")))))))
        (dotimes (_ 3)
          (should (equal (tramp-rpc--cached-remote-path vec) '("/usr/bin"))))
        (should (= batches 2))))))

(ert-deftest tramp-rpc-mock-test-login-path-not-cached-after-failure ()
  "Do not cache a failed login-shell PATH fetch as an empty PATH."
  (let ((vec (make-tramp-file-name :method "rpc" :host "host" :user "user"
                                   :localname "/"))
        (fetched nil))
    (tramp-rpc-mock-test--with-environment-connection vec
      (cl-letf (((symbol-function 'tramp-rpc--fetch-remote-exec-path)
                 (lambda (_vec)
                   (if fetched
                       '("/home/user/bin")
                     (setq fetched t)
                     (signal 'remote-file-error '("RPC transport disconnected"))))))
        (should-not (tramp-rpc--cached-login-path vec))
        (should (equal (tramp-rpc--cached-login-path vec)
                       '("/home/user/bin")))))))

(ert-deftest tramp-rpc-mock-test-login-path-cache-survives-connection-start ()
  "Login PATH is reused within a live connection generation."
  (let ((vec (make-tramp-file-name :method "rpc" :host "host" :user "user"
                                   :localname "/"))
        (fetches 0))
    (tramp-rpc-mock-test--with-environment-connection vec
      (cl-letf (((symbol-function 'tramp-rpc--fetch-remote-exec-path)
                 (lambda (_vec)
                   (cl-incf fetches)
                   '("/home/user/.local/bin" "/usr/bin"))))
        (should (equal (tramp-rpc--cached-login-path vec)
                       '("/home/user/.local/bin" "/usr/bin")))
        (should (equal (tramp-rpc--cached-login-path vec)
                       '("/home/user/.local/bin" "/usr/bin")))
        (should (= fetches 1))))))

(ert-deftest tramp-rpc-mock-test-shell-process-appends-login-path ()
  "Shell commands must retain login PATH entries like `tramp-sh'."
  (let ((default-directory "/rpc:user@host:/work/")
        (shell-file-name "/bin/bash")
        captured-params)
    (cl-letf (((symbol-function 'tramp-rpc--cached-remote-path)
               (lambda (_vec) '("/usr/bin" "/bin")))
              ((symbol-function 'tramp-rpc--cached-login-path)
               (lambda (_vec) '("/home/user/.local/bin" "/usr/bin")))
              ((symbol-function 'tramp-rpc--get-direnv-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--caller-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc-magit--process-cache-lookup)
               #'ignore)
              ((symbol-function 'tramp-rpc--decode-output)
               (lambda (output) output))
              ((symbol-function 'tramp-rpc--call)
               (lambda (_vec method params)
                 (should (equal method "process.run"))
                 (setq captured-params params)
                 '((exit_code . 0) (stdout . "") (stderr . "")))))
      (should (= (tramp-rpc-handle-process-file
                  shell-file-name nil nil nil "-c" "docker ps")
                 0))
      (should (equal (alist-get 'cmd captured-params) "/bin/bash"))
      (should (equal (assoc "PATH" (alist-get 'env captured-params))
                     '("PATH" . "/usr/bin:/bin:/home/user/.local/bin"))))))

(ert-deftest tramp-rpc-mock-test-magit-prefetch-uses-process-environment ()
  "Magit prefetch must use the same effective environment as `process-file'."
  (let* ((directory "/rpc:user@host:/home/user/repo/")
         (vec (tramp-dissect-file-name directory))
         (expected-env '(("PATH" . "/direnv/bin:/usr/bin")
                         ("INSIDE_EMACS" . "test")))
         captured)
    ;; Commands remain relative so the batch's environment determines which
    ;; git is run, including directory-specific direnv PATH overrides.
    (let ((entries (append (tramp-rpc-magit--prefetch-git-commands
                            "/home/user/repo/" vec)
                           nil)))
      (should entries)
      (dolist (entry entries)
        (unless (string-prefix-p "state_file:" (alist-get 'key entry))
          (should (equal (alist-get 'cmd entry) "git")))))
    (should (equal (alist-get 'cmd (tramp-rpc-magit--git-command-entry
                                    "/home/user/repo/" '("rev-parse" "HEAD")
                                    vec))
                   "git"))
    (cl-letf (((symbol-function 'tramp-rpc--process-environment)
               (lambda (actual-vec localname)
                 (should (equal actual-vec vec))
                 (should (equal localname "/home/user/repo/"))
                 expected-env))
              ((symbol-function 'tramp-rpc--call)
               (lambda (actual-vec method params)
                 (should (equal actual-vec vec))
                 (should (equal method "commands.run_parallel"))
                 (setq captured params)
                 '(((key . "command") (result . ((exit_code . 0))))))))
      (tramp-rpc-magit--run-parallel
       vec directory
       [( (key . "command") (cmd . "git") (args . ["status"]))])
      (should (equal (alist-get 'env captured) expected-env)))))

(ert-deftest tramp-rpc-mock-test-fetch-remote-exec-path-ignores-banner ()
  "Test login shell PATH parsing ignores startup output before the marker."
  (let ((vec (make-tramp-file-name :method "rpc" :host "host" :user "user"
                                   :localname "/")))
    (cl-letf (((symbol-function 'tramp-rpc--get-remote-login-shell)
               (lambda (_vec) "/bin/zsh"))
              ((symbol-function 'tramp-rpc--decode-output)
               (lambda (output) output))
              ((symbol-function 'tramp-rpc--call)
               (lambda (_vec method params)
                 (should (equal method "process.run"))
                 (let* ((args (alist-get 'args params))
                        (command (aref args 2)))
                   (should (equal (alist-get 'cmd params) "/bin/zsh"))
                   (should (equal (aref args 0) "-l"))
                   (should (equal (aref args 1) "-c"))
                   (should (string-match "echo \\([0-9a-f]+\\);" command))
                   `((exit_code . 0)
                     (stdout . ,(concat "banner text\n"
                                        (match-string 1 command)
                                        "\n/home/user/bin:/usr/bin\n")))))))
      (should (equal (tramp-rpc--fetch-remote-exec-path vec)
                     '("/home/user/bin" "/usr/bin"))))))

(ert-deftest tramp-rpc-mock-test-merge-environments-keeps-overrides ()
  "Test env merging preserves direnv/caller override semantics."
  (should (equal (tramp-rpc--merge-environments
                  '(("PATH" . "/remote/bin") ("A" . "remote"))
                  '(("PATH" . "/direnv/bin") ("B" . "direnv"))
                  '(("GIT_INDEX_FILE" . "/tmp/index") ("A" . "caller")))
                 '(("PATH" . "/direnv/bin")
                   ("A" . "caller")
                   ("B" . "direnv")
                   ("GIT_INDEX_FILE" . "/tmp/index")))))

(ert-deftest tramp-rpc-mock-test-tramp-remote-process-environment-to-alist ()
  "Test conversion of dynamic `tramp-remote-process-environment' entries."
  (let ((tramp-remote-process-environment
         (append '("TERM=dumb" "PYTHONUNBUFFERED=1" "UNSET_ME" "EMPTY=")
                 (default-toplevel-value 'tramp-remote-process-environment))))
    (should (equal (tramp-rpc--tramp-remote-process-environment)
                   '(("TERM" . "dumb")
                     ("PYTHONUNBUFFERED" . "1")
                     ("EMPTY" . ""))))))

(ert-deftest tramp-rpc-mock-test-tramp-remote-process-environment-skips-baseline ()
  "Test TRAMP shell setup defaults are not passed as RPC child env vars."
  (let ((tramp-remote-process-environment
         (default-toplevel-value 'tramp-remote-process-environment)))
    (should-not (tramp-rpc--tramp-remote-process-environment))))

(ert-deftest tramp-rpc-mock-test-python-tramp-environment-handler ()
  "Test python.el TRAMP environment handler avoids shell refresh for RPC."
  (let ((body-env nil)
        (vec (make-tramp-file-name :method "rpc" :host "host" :user "user"
                                   :localname "/work/"))
        (tramp-remote-process-environment '("EXISTING=yes")))
    (tramp-rpc-handle-python-shell--tramp-with-environment
     vec
     '("TERM=dumb" "PYTHONUNBUFFERED=1")
     (lambda ()
       (setq body-env tramp-remote-process-environment)))
    (should (equal body-env
                   '("TERM=dumb" "PYTHONUNBUFFERED=1" "EXISTING=yes")))))

(ert-deftest tramp-rpc-mock-test-interrupt-process-signals-remote-process ()
  "`interrupt-process' sends SIGINT remotely and leaves the relay running."
  (let ((process (start-process "tramp-rpc-interrupt-relay" nil "cat"))
        (other (start-process "tramp-rpc-interrupt-local" nil "cat"))
        captured)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--kill-remote-process)
                   (lambda (_vec pid signal &optional _connection _reason)
                     (push (list pid signal) captured))))
          (tramp-rpc-mock-test--remote-state process :vec
                       (tramp-dissect-file-name "/rpc:host:/"))
          (tramp-rpc-mock-test--remote-state process :pid 4242)
          (should (tramp-rpc-handle-interrupt-process process))
          (should (equal captured '((4242 2))))
          (should (process-live-p process))
          ;; Other processes are left to the next interrupt function.
          (should-not (tramp-rpc-handle-interrupt-process other)))
      (dolist (proc (list process other))
        (when (process-live-p proc) (delete-process proc))))))

(ert-deftest tramp-rpc-mock-test-signal-process-routes-remote-pid ()
  "Remote PID signals use RPC and relays retain their owning connection."
  (let ((vec (tramp-dissect-file-name "/rpc:user@host:/"))
        (old-connection 'old-connection)
        (replacement-connection 'replacement-connection)
        process captured)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--get-connection)
                   (lambda (_vec) replacement-connection))
                  ((symbol-function 'tramp-rpc--persist-resume) #'ignore)
                  ((symbol-function 'tramp-rpc--kill-remote-process)
                   (lambda (vec pid signal &optional connection _reason)
                     (setq captured (list 'pipe vec pid signal connection))))
                  ((symbol-function 'tramp-rpc--call)
                   (lambda (vec method params &optional connection)
                     (setq captured (list 'rpc vec method params connection)))))
          (should (= 0 (tramp-rpc-handle-signal-process
                        12345 'SIGINT "/rpc:user@host:/")))
          (should (equal (list (car captured) (nth 2 captured)
                               (alist-get 'pid (nth 3 captured))
                               (alist-get 'signal (nth 3 captured))
                               (nth 4 captured))
                         '(rpc "process.signal" 12345 SIGINT nil)))
          (should (string= (tramp-file-name-method (nth 1 captured)) "rpc"))
          (should-not (tramp-rpc-handle-signal-process
                       12345 2 "/ssh:user@host:/"))

          (setq process (start-process "tramp-rpc-signal-owner" nil "cat"))
          (tramp-rpc-mock-test--remote-state process :vec vec)
          (tramp-rpc-mock-test--remote-state process :pid 54321)
          (tramp-rpc-mock-test--remote-state process :connection old-connection)
          (should (= 0 (tramp-rpc-handle-signal-process process 15)))
          (should (equal (list (car captured) (nth 2 captured)
                               (nth 3 captured) (nth 4 captured))
                         `(pipe 54321 15 ,old-connection)))

          (tramp-rpc-mock-test--remote-state process :kind 'pty)
          (should (= 0 (tramp-rpc-handle-signal-process process 'SIGINT)))
          (should (equal (list (car captured) (nth 2 captured)
                               (alist-get 'pid (nth 3 captured))
                               (alist-get 'signal (nth 3 captured))
                               (nth 4 captured))
                         `(rpc "process.kill_pty" 54321 SIGINT
                               ,old-connection))))
      (when (processp process)
        (ignore-errors (delete-process process))))))

(ert-deftest tramp-rpc-mock-test-process-file-passes-path-and-unresolved-command ()
  "Test `process-file' searches commands with `tramp-remote-path' PATH."
  (let ((default-directory "/rpc:user@host:/work/")
        (captured-params nil))
    (cl-letf (((symbol-function 'tramp-rpc--cached-remote-path)
               (lambda (_vec) '("/home/user/.cargo/bin" "/usr/bin" "/bin")))
              ((symbol-function 'tramp-rpc--get-direnv-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--caller-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc-magit--process-cache-lookup)
               #'ignore)
              ((symbol-function 'tramp-rpc--decode-output)
               (lambda (output) output))
              ((symbol-function 'tramp-rpc--call)
               (lambda (_vec method params)
                 (should (equal method "process.run"))
                 (setq captured-params params)
                 '((exit_code . 0) (stdout . "") (stderr . "")))))
      (should (= (tramp-rpc-handle-process-file "rg" nil nil nil "pattern") 0))
      (should (equal (alist-get 'cmd captured-params) "rg"))
      (should (equal (alist-get 'args captured-params) ["pattern"]))
      ;; Discarded output does not need an ordered merged stream.
      (should-not (alist-get 'merge_stderr captured-params))
      (should-not
       (tramp-rpc--process-file-merge-output-p '(nil "/tmp/stderr")))
      (should (tramp-rpc--process-file-merge-output-p '(t t)))
      (should (tramp-rpc--process-file-merge-output-p '(:file "/tmp/output")))
      (should (equal (assoc "PATH" (alist-get 'env captured-params))
                     '("PATH" . "/home/user/.cargo/bin:/usr/bin:/bin"))))))

(ert-deftest tramp-rpc-mock-test-process-directory ()
  "Process working directories unquote names and map empty ones to home."
  (should (equal (tramp-rpc--process-directory "") "~"))
  (should (equal (tramp-rpc--process-directory "/work/") "/work/"))
  (should (equal (tramp-rpc--process-directory "/:/work/") "/work/"))
  (should (equal (tramp-rpc--process-directory "~/src") "~/src")))

(ert-deftest tramp-rpc-mock-test-process-file-empty-localname-uses-home ()
  "`process-file' from \"/rpc:host:\" runs in the remote home directory.
An empty localname used to be sent as cwd \"\", which fails to spawn.
TRAMP's container completion runs commands from such a directory."
  (let ((default-directory "/rpc:user@host:")
        (captured-params nil))
    (cl-letf (((symbol-function 'tramp-rpc--process-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc-magit--process-cache-lookup)
               #'ignore)
              ((symbol-function 'tramp-rpc--decode-output)
               (lambda (output) output))
              ((symbol-function 'tramp-rpc--call)
               (lambda (_vec method params)
                 (should (equal method "process.run"))
                 (setq captured-params params)
                 '((exit_code . 0) (stdout . "") (stderr . "")))))
      (should (= (tramp-rpc-handle-process-file "pwd" nil nil nil) 0))
      (should (msgpack-bin-p (alist-get 'cwd captured-params)))
      (should (equal (tramp-rpc--decode-string (alist-get 'cwd captured-params)) "~")))))

(ert-deftest tramp-rpc-mock-test-make-process-empty-localname-uses-home ()
  "Pipe and RPC PTY processes use home for an empty remote localname."
  (let ((default-directory "/rpc:user@host:")
        (tramp-rpc-use-direct-ssh-pty nil)
        started proc)
    ;; Keep the raw localname at the skeleton boundary; resolving it here
    ;; would hide the case under test behind a remote home-directory lookup.
    (cl-letf (((symbol-function 'tramp-rpc-handle-expand-file-name)
               (lambda (name &optional _dir) name))
              ((symbol-function 'tramp-rpc--process-environment)
               (lambda (_vec localname &optional _login-path)
                 (should (equal localname "~"))
                 nil))
              ((symbol-function 'tramp-rpc--ensure-connection)
               (lambda (_vec) (tramp-rpc--make-connection)))
              ((symbol-function 'tramp-rpc--start-remote-process)
               (lambda (_vec _program _args cwd _env &optional _connection)
                 (setq started (list 'pipe cwd))
                 4242))
              ((symbol-function 'tramp-rpc--make-rpc-pty-process)
               (lambda (_vec _name _buffer _command _coding _noquery
                        _filter _sentinel cwd &optional _env)
                 (setq started (list 'pty cwd))
                 'pty-process)))
      (dolist (connection-type '(pipe pty))
        (unwind-protect
            (progn
              (setq proc (tramp-rpc-handle-make-process
                          :name "empty-directory" :buffer nil
                          :command '("pwd" "-P") :connection-type connection-type
                          :noquery t))
              (should (equal started (list connection-type "~"))))
          (when (processp proc) (delete-process proc)))))))

(ert-deftest tramp-rpc-mock-test-direct-ssh-pty-home-directory-quoting ()
  "Direct SSH PTYs expand home without evaluating special path characters."
  (let* ((home (file-truename (make-temp-file "tramp-rpc-pty-home-" t)))
         (subdirectory "src with spaces;$HOME")
         (process-environment (cons (concat "HOME=" home) process-environment))
         (tramp-rpc-use-direct-ssh-pty t)
         remote-command proc)
    (unwind-protect
        (progn
          (make-directory (expand-file-name subdirectory home))
          (cl-letf (((symbol-function 'tramp-rpc-handle-expand-file-name)
                     (lambda (name &optional _dir) name))
                    ((symbol-function 'tramp-rpc--process-environment) #'ignore)
                    ((symbol-function 'start-process)
                     (lambda (name buffer _program &rest args)
                       (setq remote-command (car (last args)))
                       (make-pipe-process :name name :buffer buffer :noquery t))))
            (dolist (localname (list "" (concat "~/" subdirectory "/")))
              (unwind-protect
                  (progn
                    (let ((default-directory (concat "/rpc:user@host:" localname)))
                      (setq proc (tramp-rpc-handle-make-process
                                  :name "home-directory-pty" :buffer nil
                                  :command '("pwd" "-P") :connection-type 'pty
                                  :noquery t)))
                    ;; Execute the captured remote shell command locally with
                    ;; a synthetic HOME, never opening an SSH connection.
                    (with-temp-buffer
                      (let ((default-directory temporary-file-directory))
                        (should (= 0 (call-process
                                      (executable-find "sh") nil t nil
                                      "-c" remote-command))))
                      (should (equal
                               (string-trim-right (buffer-string))
                               (if (string-empty-p localname)
                                   home
                                 (expand-file-name subdirectory home))))))
                (when (processp proc)
                  (tramp-rpc--unindex-managed-process proc)
                  (delete-process proc))))))
      (delete-directory home t))))

(ert-deftest tramp-rpc-mock-test-process-file-invalidates-mutators-after-dispatch ()
  "Unwatched mutating commands invalidate connection caches afterwards."
  (let ((default-directory "/rpc:user@host:/work/")
        calls)
    (cl-letf (((symbol-function 'tramp-rpc--cached-remote-path)
               (lambda (_vec) '("/usr/bin")))
              ((symbol-function 'tramp-rpc--get-direnv-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--caller-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc-magit--process-cache-lookup)
               #'ignore)
              ((symbol-function 'tramp-rpc--decode-output)
               (lambda (output) output))
              ((symbol-function 'tramp-rpc--clear-file-caches-for-connection)
               (lambda (vec) (push (list 'invalidate vec) calls)))
              ((symbol-function 'tramp-rpc--call)
               (lambda (_vec method _params)
                 (should (equal method "process.run"))
                 (push '(dispatch) calls)
                 '((exit_code . 0) (stdout . "") (stderr . "")))))
      (dolist (command '(("grep" "pattern" "file")
                         ("touch" "new")
                         ("git" "checkout" "other")
                         ("find" "." "-delete")
                         ("sed" "-i" "s/a/b/" "file")
                         ("tee" "output")
                         ("rg" "--pre" "mutator")
                         ("uniq" "input" "output")
                         ("file" "-C" "-m" "magic")))
        (setq calls nil)
        (should (= (apply #'tramp-rpc-handle-process-file
                          (car command) nil nil nil (cdr command))
                   0))
        (should (equal (nreverse calls)
                       `((dispatch)
                         (invalidate
                          ,(tramp-dissect-file-name default-directory)))))))))

(ert-deftest tramp-rpc-mock-test-process-file-clears-on-post-dispatch-failure ()
  "Decoding/output failures still clear connection caches exactly once."
  (let ((default-directory "/rpc:user@host:/work/")
        (clear-count 0))
    (cl-letf (((symbol-function 'tramp-rpc--cached-remote-path)
               (lambda (_vec) '("/usr/bin")))
              ((symbol-function 'tramp-rpc--get-direnv-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--caller-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc-magit--process-cache-lookup)
               #'ignore)
              ((symbol-function 'tramp-rpc--call)
               (lambda (&rest _)
                 '((exit_code . 0) (stdout . "bad") (stderr . ""))))
              ((symbol-function 'tramp-rpc--decode-output)
               (lambda (&rest _) (error "decode failed")))
              ((symbol-function 'tramp-rpc--clear-file-caches-for-connection)
               (lambda (&rest _) (cl-incf clear-count))))
      (should-error (tramp-rpc-handle-process-file "tool" nil nil nil))
      (should (= clear-count 1)))))

(ert-deftest tramp-rpc-mock-test-process-file-honors-cache-invalidation-contract ()
  "Dispatched commands clear once unless side effects are explicitly disabled."
  (let ((default-directory "/rpc:user@host:/work/")
        invalidated)
    (cl-letf (((symbol-function 'tramp-rpc--cached-remote-path)
               (lambda (_vec) '("/usr/bin")))
              ((symbol-function 'tramp-rpc--get-direnv-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--caller-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc-magit--process-cache-lookup)
               #'ignore)
              ((symbol-function 'tramp-rpc--decode-output)
               (lambda (output) output))
              ((symbol-function 'tramp-rpc--clear-file-caches-for-connection)
               (lambda (&rest _) (setq invalidated t)))
              ((symbol-function 'tramp-rpc--call)
               (lambda (&rest _)
                 '((exit_code . 0) (stdout . "") (stderr . "")))))
      (setq invalidated nil)
      (should (= (tramp-rpc-handle-process-file "touch" nil nil nil "new") 0))
      (should invalidated)
      (setq invalidated nil)
      (let ((process-file-side-effects nil))
        (should (= (tramp-rpc-handle-process-file
                    "git" nil nil nil "status" "--porcelain")
                   0)))
      (should-not invalidated))))

(ert-deftest tramp-rpc-mock-test-process-file-not-found-returns-127 ()
  "A structured spawn ENOENT becomes status 127 with captured stderr."
  (let ((default-directory "/rpc:user@host:/work/")
        (stderr-file (make-temp-file "tramp-rpc-process-stderr")))
    (unwind-protect
        (progn
          ;; `process-file' output files need not exist before the call.
          (delete-file stderr-file)
          (cl-letf (((symbol-function 'tramp-rpc--cached-remote-path)
                     (lambda (_vec) '("/usr/bin")))
                    ((symbol-function 'tramp-rpc--get-direnv-environment)
                     #'ignore)
                    ((symbol-function 'tramp-rpc--caller-environment)
                     #'ignore)
                    ((symbol-function 'tramp-rpc-magit--process-cache-lookup)
                     #'ignore)
                    ((symbol-function 'tramp-rpc--call)
                     (lambda (&rest _)
                       (tramp-rpc--signal-rpc-error
                        "RPC" "missing executable"
                        tramp-rpc-protocol-error-process 2
                        nil '((spawn_not_found . t))))))
            (should (= (tramp-rpc-handle-process-file
                        "missing" nil (list nil stderr-file) nil)
                       127))
            (should (file-exists-p stderr-file))
            (with-temp-buffer
              (insert-file-contents stderr-file)
              (should (string-match-p "missing executable" (buffer-string))))))
      (ignore-errors (delete-file stderr-file)))))

(ert-deftest tramp-rpc-mock-test-process-file-signal-and-exit-codes ()
  "`process-file' returns the raw exit code unless signal strings are opted in.
This matches tramp-sh and upstream `tramp-test28-process-file', which requires
128 + signal by default and a description only when
`process-file-return-signal-string' is set."
  (let ((default-directory "/rpc:user@host:/work/")
        (process-file-side-effects nil)
        (result '((exit_code . 0) (stdout . "") (stderr . ""))))
    (cl-letf (((symbol-function 'tramp-rpc--cached-remote-path)
               (lambda (_vec) '("/usr/bin")))
              ((symbol-function 'tramp-rpc--get-direnv-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--caller-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc-magit--process-cache-lookup)
               #'ignore)
              ((symbol-function 'tramp-rpc-magit--process-cache-store)
               #'ignore)
              ((symbol-function 'tramp-rpc--get-signal-strings)
               (lambda (_vec)
                 (vector 0 "Hangup" "Interrupt" nil nil nil nil nil nil
                         "Killed" nil "Segmentation fault" nil nil nil
                         "Terminated")))
              ((symbol-function 'tramp-rpc--call)
               (lambda (&rest _) (copy-tree result))))
      ;; A real signal stays an integer by default, exactly as tramp-sh does.
      (setq result '((exit_code . 137) (signal . 9)
                     (stdout . "") (stderr . "")))
      (should (= (tramp-rpc-handle-process-file "cmd" nil nil nil) 137))
      ;; Opting in produces the description from the real signal.
      (let ((process-file-return-signal-string t))
        (should (equal (tramp-rpc-handle-process-file "cmd" nil nil nil)
                       "Killed")))
      ;; A plain exit above 128 stays an integer by default and is described
      ;; under the legacy interpretation only when opted in.
      (setq result '((exit_code . 137) (stdout . "") (stderr . "")))
      (should (= (tramp-rpc-handle-process-file "cmd" nil nil nil) 137))
      (let ((process-file-return-signal-string t))
        (should (equal (tramp-rpc-handle-process-file "cmd" nil nil nil)
                       "Killed")))
      ;; Exit 128 is not a signal, even when opted in.
      (setq result '((exit_code . 128) (stdout . "") (stderr . "")))
      (let ((process-file-return-signal-string t))
        (should (= (tramp-rpc-handle-process-file "cmd" nil nil nil) 128))))))

(ert-deftest tramp-rpc-mock-test-process-file-preserves-other-rpc-errors ()
  "A process cwd ENOENT remains a remote-file-error, not status 127."
  (let ((default-directory "/rpc:user@host:/work/")
        invalidated-directory)
    (cl-letf (((symbol-function 'tramp-rpc--cached-remote-path)
               (lambda (_vec) '("/usr/bin")))
              ((symbol-function 'tramp-rpc--get-direnv-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--caller-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc-magit--process-cache-lookup)
               #'ignore)
              ((symbol-function 'tramp-rpc--clear-file-caches-for-connection)
               (lambda (vec) (setq invalidated-directory vec)))
              ((symbol-function 'tramp-rpc--call)
               (lambda (&rest _)
                 (tramp-rpc--signal-rpc-error
                  "RPC" "missing cwd" tramp-rpc-protocol-error-process 2 nil
                  '((os_errno . 2) (spawn_not_found . :msgpack-false))))))
      (should-error (tramp-rpc-handle-process-file "broken" nil nil nil)
                    :type 'remote-file-error)
      (should (equal invalidated-directory
                     (tramp-dissect-file-name default-directory))))))

(ert-deftest tramp-rpc-mock-test-process-file-passes-tramp-remote-environment ()
  "Test `process-file' forwards dynamic TRAMP remote process env vars."
  (let ((default-directory "/rpc:user@host:/work/")
        (captured-env nil)
        (tramp-remote-process-environment '("TERM=dumb" "PYTHONUNBUFFERED=1")))
    (cl-letf (((symbol-function 'tramp-rpc--cached-remote-path)
               (lambda (_vec) '("/usr/bin")))
              ((symbol-function 'tramp-rpc--get-direnv-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--caller-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc-magit--process-cache-lookup)
               #'ignore)
              ((symbol-function 'tramp-rpc--decode-output)
               (lambda (output) output))
              ((symbol-function 'tramp-rpc--call)
               (lambda (_vec method params)
                 (should (equal method "process.run"))
                 (setq captured-env (alist-get 'env params))
                 '((exit_code . 0) (stdout . "") (stderr . "")))))
      (should (= (tramp-rpc-handle-process-file "python3" nil nil nil "-c" "pass") 0))
      (should (equal (assoc "TERM" captured-env) '("TERM" . "dumb")))
      (should (equal (assoc "PYTHONUNBUFFERED" captured-env)
                     '("PYTHONUNBUFFERED" . "1"))))))

(ert-deftest tramp-rpc-mock-test-async-process-rejects-invalid-program ()
  "Invalid programs fail before connecting, in both pipe and PTY modes."
  (let ((default-directory "/rpc:invalid-program:/tmp/"))
    (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
               (lambda (&rest _) (ert-fail "Invalid program attempted a connection"))))
      (dolist (process-connection-type '(nil t))
        (dolist (program '(nil 42 ["cat"]))
          (with-temp-buffer
            (should-error
             (start-file-process "invalid-program" (current-buffer) program)
             :type 'wrong-type-argument)
            (should-error
             (make-process :name "invalid-program" :buffer (current-buffer)
                           :command (list program) :file-handler t
                           :connection-type process-connection-type)
             :type 'wrong-type-argument)))))))

(defun tramp-rpc-mock-test--fake-sudo-call (vec method params)
  "Answer a sudo password probe on VEC like a sudoers file would.
METHOD and PARAMS are the RPC request.  The SSH user alice may run
commands as root without a password but needs one for any other
target user, and `sudo -v' needs one too (the default `verifypw=all')."
  (should (equal method "process.run"))
  (should (equal (alist-get 'cmd params) "sudo"))
  (let* ((args (append (alist-get 'args params) nil))
         (target (or (cadr (member "-u" args)) "root"))
         (ok (and (equal (tramp-file-name-method vec) "rpc")
                  (equal (tramp-file-name-user vec) "alice")
                  (member "-n" args)
                  (not (member "-v" args))
                  (equal target "root"))))
    `((exit_code . ,(if ok 0 1))
      (stdout . "")
      (stderr . ,(if ok "" "sudo: a password is required\n")))))

(ert-deftest tramp-rpc-mock-test-sudo-password-probe-runs-command ()
  "The sudo password probe runs a command instead of `sudo -v'.
With sudo's default `verifypw=all', `sudo -n -v' fails unless every
matching sudoers entry is NOPASSWD, although `sudo -n COMMAND' works."
  :tags '(:sudo)
  (cl-letf (((symbol-function 'tramp-rpc--call)
             #'tramp-rpc-mock-test--fake-sudo-call))
    (should-not (tramp-rpc--sudo-password-required-p
                 (tramp-dissect-file-name
                  "/rpc:alice@server|sudo:root@server:/root/")))
    ;; A literal sudo on an ordinary RPC connection has no target user.
    ;; Its SSH user must not be taken for one.
    (should-not (tramp-rpc--sudo-password-required-p
                 (tramp-dissect-file-name "/rpc:alice@server:/home/alice/")))))

(ert-deftest tramp-rpc-mock-test-sudo-password-probe-uses-target-user ()
  "The sudo password probe checks the target user the server runs as.
Becoming root needs no password here, but becoming deploy does."
  :tags '(:sudo)
  (cl-letf (((symbol-function 'tramp-rpc--call)
             #'tramp-rpc-mock-test--fake-sudo-call))
    (should (tramp-rpc--sudo-password-required-p
             (tramp-dissect-file-name
              "/rpc:alice@server|sudo:deploy@server:/srv/")))))

(ert-deftest tramp-rpc-mock-test-make-process-connection-type-nil-is-pipe ()
  "An explicit `:connection-type nil' must not fall back to global PTY mode."
  (let ((default-directory "/rpc:user@host:/work/")
        (process-connection-type t)
        (started nil)
        (password-probed nil)
        (pty-called nil)
        proc)
    (cl-letf (((symbol-function 'tramp-rpc--sudo-password-required-p)
               (lambda (_vec)
                 (setq password-probed t)
                 nil))
              ((symbol-function 'tramp-rpc--sudo-read-password)
               (lambda (&rest _)
                 (error "Password should not be read when sudo -n succeeds")))
              ((symbol-function 'tramp-rpc--remote-path-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--tramp-remote-process-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--get-direnv-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--caller-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--ensure-connection)
               (lambda (_vec) (tramp-rpc--make-connection)))
              ((symbol-function 'tramp-rpc--start-remote-process)
               (lambda (_vec program args _cwd _env &optional _connection)
                 (setq started (list program args))
                 4242))
              ((symbol-function 'tramp-rpc--write-remote-process)
               #'ignore)
              ((symbol-function 'tramp-rpc--make-pty-process)
               (lambda (&rest _)
                 (setq pty-called t)
                 'pty-process)))
      (unwind-protect
          (progn
            (setq proc (tramp-rpc-handle-make-process
                        :name "tramp-rpc-connection-type-nil-test"
                        :buffer nil
                        :command '("sudo" "id")
                        :connection-type nil
                        :noquery t))
            (should (processp proc))
            (should-not pty-called)
            (should password-probed)
            (should (equal (car started) "sudo"))
            (should (equal (cadr started) '("-n" "id"))))
        (when (processp proc)
          (delete-process proc))))))

(ert-deftest tramp-rpc-mock-test-make-process-remote-stderr-file-pipe ()
  "Pipe-mode remote string stderr is wrapped as a remote file redirect."
  (let ((default-directory "/rpc:user@host:/work/") started proc)
    (cl-letf (((symbol-function 'tramp-rpc--remote-path-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--tramp-remote-process-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--get-direnv-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--caller-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--ensure-connection)
               (lambda (_vec) (tramp-rpc--make-connection)))
              ((symbol-function 'tramp-rpc--start-remote-process)
               (lambda (_vec program args _cwd _env &optional _connection)
                 (setq started (cons program args))
                 51)))
      (unwind-protect
          (progn
            (setq proc (tramp-rpc-handle-make-process
                        :name "remote-stderr-pipe" :buffer nil
                        :command '("printf" "error")
                        :connection-type 'pipe
                        :stderr "/rpc:user@host:/tmp/stderr file"
                        :noquery t))
            (should (equal (seq-take started 2) '("/bin/sh" "-c")))
            (should (string-match-p "2>/tmp/stderr\\\\ file" (nth 2 started))))
        (when (processp proc) (delete-process proc))))))

(ert-deftest tramp-rpc-mock-test-make-process-remote-stderr-file-pty ()
  "PTY-mode remote string stderr uses the same remote redirect wrapper."
  (let ((default-directory "/rpc:user@host:/work/") captured)
    (cl-letf (((symbol-function 'tramp-rpc--remote-path-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--tramp-remote-process-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--get-direnv-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--caller-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--make-pty-process)
               (lambda (_vec _name _buffer command &rest _)
                 (setq captured command)
                 'pty-process)))
      (should
       (eq (tramp-rpc-handle-make-process
            :name "remote-stderr-pty" :buffer nil
            :command '("printf" "error") :connection-type 'pty
            :stderr "/rpc:user@host:/tmp/stderr file" :noquery t)
           'pty-process))
      (should (equal (seq-take captured 2) '("/bin/sh" "-c")))
      (should (string-match-p "2>/tmp/stderr\\\\ file" (nth 2 captured))))))

(ert-deftest tramp-rpc-mock-test-make-process-pty-sudo-rejects-stderr-file ()
  "PTY sudo must not hide an interactive password prompt in a stderr file."
  (let ((default-directory "/rpc:user@host:/work/"))
    (should-error
     (tramp-rpc-handle-make-process
      :name "sudo-stderr-pty" :buffer nil
      :command '("sudo" "id") :connection-type 'pty
      :stderr "/rpc:user@host:/tmp/stderr" :noquery t)
     :type 'file-error)))

(ert-deftest tramp-rpc-mock-test-make-process-sudo-pipe-uses-stdin-password ()
  "Pipe-mode literal sudo should authenticate in the same stdin context."
  (let ((default-directory "/rpc:user@host:/work/")
        (started nil)
        (written nil)
        proc)
    (cl-letf (((symbol-function 'tramp-rpc--sudo-password-required-p)
               #'always)
              ((symbol-function 'tramp-rpc--sudo-read-password)
               (lambda (_vec user)
                 (should (equal user "user"))
                 "secret"))
              ((symbol-function 'tramp-rpc--remote-path-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--tramp-remote-process-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--get-direnv-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--caller-environment)
               #'ignore)
              ((symbol-function 'tramp-rpc--ensure-connection)
               (lambda (_vec) (tramp-rpc--make-connection)))
              ((symbol-function 'tramp-rpc--start-remote-process)
               (lambda (_vec program args _cwd _env &optional _connection)
                 (setq started (list program args))
                 4242))
              ((symbol-function 'tramp-rpc--write-remote-process)
               (lambda (_vec pid data &optional _owner)
                 (setq written (list pid data)))))
      (unwind-protect
          (progn
            (setq proc (tramp-rpc-handle-make-process
                        :name "tramp-rpc-sudo-stdin-test"
                        :buffer nil
                        :command '("sudo" "id")
                        :connection-type nil
                        :noquery t))
            (should (processp proc))
            (should (equal (car started) "sudo"))
            (should (equal (cadr started)
                           '("-k" "-S" "-p" "" "id")))
            (should-not (member "-n" (cadr started)))
            (should (equal written '(4242 "secret\n"))))
        (when (processp proc)
          (delete-process proc))))))

(ert-deftest tramp-rpc-mock-test-pipe-relay-sentinel-deletes-exited-relay ()
  "An exited pipe relay is untracked and no longer its buffer's process."
  (let* ((buffer (generate-new-buffer " *tramp-rpc-relay-delete-test*"))
         (proc (let ((process-connection-type nil))
                 (start-process "tramp-rpc-relay-delete-test" buffer "cat"))))
    (unwind-protect
        (progn
          (tramp-rpc-mock-test--track-process proc :pid 4242)
          (tramp-rpc-mock-test--remote-state proc :exited t)
          (tramp-rpc--install-own-sentinel proc #'tramp-rpc--pipe-relay-sentinel)
          (process-send-eof proc)
          (tramp-rpc-mock-test--wait-for
           (lambda () (null (get-buffer-process buffer)))
           "relay deletion")
          (should-not (gethash proc tramp-rpc--managed-processes)))
      (when (processp proc)
        (ignore-errors (delete-process proc)))
      (tramp-rpc--unindex-managed-process proc)
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest tramp-rpc-mock-test-replaced-pipe-sentinel-gets-remote-exit ()
  "A sentinel set after start gets the remote exit, not the relay's."
  (let* ((proc (let ((process-connection-type nil))
                 (start-process "tramp-rpc-replaced-sentinel-test" nil "cat")))
         (events nil)
         (sentinel (lambda (_process event) (push event events))))
    (unwind-protect
        (progn
          (tramp-rpc-mock-test--track-process proc :pid 4242)
          (tramp-rpc--install-own-sentinel proc #'tramp-rpc--pipe-relay-sentinel)
          (set-process-sentinel proc sentinel)
          (should (eq (process-sentinel proc) sentinel))
          (tramp-rpc-mock-test--remote-state proc :remote-exited t)
          (tramp-rpc-mock-test--remote-state proc :exit-code 3)
          (process-send-eof proc)
          (tramp-rpc-mock-test--wait-for (lambda () events) "user sentinel")
          (should (equal events '("exited abnormally with code 3\n"))))
      (when (processp proc)
        (ignore-errors (delete-process proc)))
      (tramp-rpc--unindex-managed-process proc))))

(ert-deftest tramp-rpc-mock-test-replaced-pipe-sentinel-relay-kill-kills-remote ()
  "Killing a relay whose sentinel was replaced still kills the remote process."
  (let* ((proc (let ((process-connection-type nil))
                 (start-process "tramp-rpc-replaced-kill-test" nil "cat")))
         (vec (tramp-dissect-file-name "/rpc:replaced-kill:/tmp/"))
         (events nil)
         (kills nil))
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--kill-remote-process)
                   (lambda (_vec pid signal &optional _connection _reason)
                     (push (list pid signal) kills))))
          (tramp-rpc-mock-test--track-process proc :vec vec :pid 4242)
          (tramp-rpc--install-own-sentinel proc #'tramp-rpc--pipe-relay-sentinel)
          (set-process-sentinel
           proc (lambda (_process event) (push event events)))
          (tramp-rpc-mock-test--kill-relay-cat proc)
          (tramp-rpc-mock-test--wait-for (lambda () events) "user sentinel")
          (should (equal kills '((4242 9))))
          ;; Emacs adds the signal number on some platforms: "killed: 9".
          (should (string-prefix-p "killed" (car events))))
      (when (processp proc)
        (ignore-errors (delete-process proc)))
      (tramp-rpc--unindex-managed-process proc))))

(ert-deftest tramp-rpc-mock-test-pipe-relay-sentinel-does-not-count-stop-as-exit ()
  "A relay stop event must not consume its user's exit notification."
  (let* ((proc (let ((process-connection-type nil))
                 (start-process "tramp-rpc-relay-stop-test" nil "cat")))
         (user-events nil))
    (unwind-protect
        (progn
          (tramp-rpc-mock-test--track-process proc :pid 4242)
          (tramp-rpc-mock-test--remote-state proc :user-sentinel
                       (lambda (_process event) (push event user-events)))
          (tramp-rpc--install-own-sentinel proc #'tramp-rpc--pipe-relay-sentinel)
          ;; Emacs can report stop/continue events for subprocesses, but
          ;; job-control signals in batch tests are platform-dependent.
          (tramp-rpc--pipe-relay-sentinel proc "stopped\n")
          (should-not (tramp-rpc-remote-process-user-sentinel-called
                       (tramp-rpc--remote-process proc)))
          (tramp-rpc-mock-test--remote-state proc :exit-code 0)
          (tramp-rpc-mock-test--remote-state proc :exited t)
          (process-send-eof proc)
          (tramp-rpc-mock-test--wait-for (lambda () user-events) "user sentinel")
          (should (equal user-events '("finished\n"))))
      (when (processp proc)
        (ignore-errors (delete-process proc)))
      (tramp-rpc--unindex-managed-process proc))))

(ert-deftest tramp-rpc-mock-test-sudo-via-rpc-pty-uses-rpc-backend ()
  "PTYs for sudo-via-RPC must not use direct SSH as the sudo target user."
  (let ((vec (tramp-dissect-file-name "/rpc:alice@server|sudo:root@server:/root/"))
        (tramp-rpc-use-direct-ssh-pty t)
        (rpc-called nil))
    (cl-letf (((symbol-function 'tramp-rpc--make-direct-ssh-pty-process)
               (lambda (&rest _)
                 (error "sudo-via-RPC PTY must not use direct SSH")))
              ((symbol-function 'tramp-rpc--make-rpc-pty-process)
               (lambda (got-vec name buffer command coding noquery
                         filter sentinel localname &optional direnv-env)
                 (setq rpc-called t)
                 (should (eq got-vec vec))
                 (should (equal name "sudo-pty"))
                 (should-not buffer)
                 (should (equal command '("id")))
                 (should-not coding)
                 (should noquery)
                 (should-not filter)
                 (should-not sentinel)
                 (should (equal localname "/root/"))
                 (should-not direnv-env)
                 'rpc-pty)))
      (should (eq (tramp-rpc--make-pty-process
                   vec "sudo-pty" nil '("id") nil t nil nil "/root/" nil)
                  'rpc-pty))
      (should rpc-called))))

;;; ============================================================================
;;; Direnv Cache Path Normalization Tests (No server or SSH required)
;;; ============================================================================

(ert-deftest tramp-rpc-mock-test-direnv-cache-key-deduplicates-tilde ()
  "Test that ~/project and /home/user/project produce the same cache key."
  :tags '(:direnv)
  (let ((vec (make-tramp-file-name :method "rpc" :host "host" :user "user"
                                   :localname "/")))
    (cl-letf (((symbol-function 'tramp-get-home-directory)
               (lambda (_vec &optional _user) "/home/user")))
      (should (equal (tramp-rpc--direnv-cache-key vec "~/project")
                     (tramp-rpc--direnv-cache-key vec "/home/user/project"))))))

(ert-deftest tramp-rpc-mock-test-direnv-cache-no-duplicate-entries ()
  "Test that accessing ~/project and /home/user/project shares one cache entry."
  :tags '(:direnv)
  (let* ((vec (make-tramp-file-name :method "rpc" :host "host" :user "user"
                                    :localname "/"))
         (fetch-count 0))
    (tramp-rpc-mock-test--with-environment-connection vec
      (cl-letf (((symbol-function 'tramp-get-home-directory)
                 (lambda (_vec &optional _user) "/home/user"))
                ((symbol-function 'tramp-rpc--call)
                 (lambda (_vec _method _params &optional _connection)
                   (cl-incf fetch-count)
                   '((exit_code . 0) (stdout . "{\"PATH\":\"/usr/bin\"}")))))
        (should (equal (tramp-rpc--get-direnv-environment vec "~/project")
                       '(("PATH" . "/usr/bin"))))
        (should (equal (tramp-rpc--get-direnv-environment vec "/home/user/project")
                       '(("PATH" . "/usr/bin"))))
        (should (= fetch-count 1))))))

(ert-deftest tramp-rpc-mock-test-clear-all-caches-clears-route-owned-state ()
  "The public all-cache command clears route properties without an RPC."
  (let* ((vec (tramp-dissect-file-name "/rpc:user@cache-host:/"))
         (tramp-rpc--connections (make-hash-table :test 'equal)))
    (puthash (tramp-rpc--connection-key vec)
             (tramp-rpc--make-connection :vec vec) tramp-rpc--connections)
    (tramp-set-connection-property vec "~" "/home/user")
    (tramp-set-connection-property vec "~user" "/home/user")
    (tramp-rpc--set-route-connection-property vec "rpc-signal-strings" ["HUP"])
    (cl-letf (((symbol-function 'tramp-rpc--clear-file-metadata-caches) #'ignore)
              ((symbol-function 'tramp-rpc--call)
               (lambda (&rest _) (ert-fail "Cache clearing must not issue RPCs")))
              ((symbol-function 'tramp-flush-directory-properties) #'ignore))
      (tramp-rpc-clear-all-caches))
    (should-not (tramp-get-connection-property vec "~" nil))
    (should-not (tramp-get-connection-property vec "~user" nil))
    (should-not
     (tramp-rpc--get-route-connection-property vec "rpc-signal-strings" nil))))

(ert-deftest tramp-rpc-mock-test-clear-file-metadata-caches-drops-derived-magit-caches ()
  "A connection-less metadata clear reaches every Magit cache through the hook."
  (let ((tramp-rpc--file-exists-cache (make-hash-table :test 'equal))
        (tramp-rpc--file-truename-cache (make-hash-table :test 'equal))
        (tramp-rpc--file-stat-cache (make-hash-table :test 'equal))
        (tramp-rpc-magit--process-caches (make-hash-table :test 'equal))
        (tramp-rpc-magit--ancestor-scan-caches (make-hash-table :test 'equal))
        (tramp-rpc-magit--prefetch-directories (make-hash-table :test 'equal)))
    (puthash '("rpc:a" . "/repo/") 'status tramp-rpc-magit--process-caches)
    (puthash '("rpc:a" . "/repo/") 'scan tramp-rpc-magit--ancestor-scan-caches)
    (puthash "/rpc:a:/repo/" (float-time) tramp-rpc-magit--prefetch-directories)
    (tramp-rpc--clear-file-metadata-caches)
    (should (= (hash-table-count tramp-rpc-magit--process-caches) 0))
    (should (= (hash-table-count tramp-rpc-magit--ancestor-scan-caches) 0))
    (should (= (hash-table-count tramp-rpc-magit--prefetch-directories) 0))))

(ert-deftest tramp-rpc-mock-test-process-file-output-routing ()
  "Process-file output destinations follow upstream buffer/file semantics."
  (let ((stdout-buffer (generate-new-buffer " *tramp-rpc-stdout*"))
        (named-buffer " *tramp-rpc-named-stdout*")
        (stderr-file (make-temp-file "tramp-rpc-stderr"))
        (output-file (make-temp-file "tramp-rpc-output")))
    (unwind-protect
        (with-temp-buffer
          (tramp-rpc--route-process-file-output t "current" "-error")
          (should (equal (buffer-string) "current-error"))
          (tramp-rpc--route-process-file-output named-buffer "named" "-error")
          (should (equal (with-current-buffer named-buffer (buffer-string))
                         "named-error"))
          (tramp-rpc--route-process-file-output
           (list stdout-buffer t) "stdout" "stderr")
          (should (equal (buffer-string) "current-error"))
          (should (equal (with-current-buffer stdout-buffer (buffer-string))
                         "stdoutstderr"))
          (tramp-rpc--route-process-file-output
           (list nil stderr-file) "" "file-error")
          (with-temp-buffer
            (insert-file-contents stderr-file)
            (should (equal (buffer-string) "file-error")))
          (tramp-rpc--route-process-file-output
           (list :file output-file) "file-output" "-error")
          (with-temp-buffer
            (insert-file-contents output-file)
            (should (equal (buffer-string) "file-output-error"))))
      (kill-buffer stdout-buffer)
      (when (get-buffer named-buffer) (kill-buffer named-buffer))
      (delete-file stderr-file)
      (delete-file output-file))))

(ert-deftest tramp-rpc-mock-test-process-send-region-managed-and-native ()
  "Send-region shares RPC delivery but preserves native fallback semantics."
  (let ((process (make-pipe-process :name "tramp-rpc-send-region" :noquery t))
        written native)
    (unwind-protect
        (with-temp-buffer
          (insert "prefix-PAYLOAD-suffix")
          (tramp-rpc-mock-test--remote-state process :pid 42)
          (tramp-rpc-mock-test--remote-state process :vec 'vec)
          (cl-letf (((symbol-function 'tramp-rpc--encode-process-input)
                     (lambda (_process string) string))
                    ((symbol-function 'tramp-rpc--write-remote-process)
                     (lambda (_vec _pid data _owner) (setq written data))))
            (process-send-region process 8 15))
          (should (equal written "PAYLOAD"))
          (tramp-rpc-mock-test--remote-state process :kind 'direct-ssh-pty)
          (tramp-rpc--process-send-region-advice
           (lambda (&rest args) (setq native args)) process 8 15)
          (should (equal native (list process 8 15))))
      (when (process-live-p process) (delete-process process)))))

(ert-deftest tramp-rpc-mock-test-route-aware-property-names-do-not-collide ()
  "Project and generic TRAMP properties distinguish routes to one target."
  (let* ((direct (tramp-dissect-file-name "/rpc:user@target:/"))
         (hopped (tramp-dissect-file-name "/ssh:gateway|rpc:user@target:/")))
    (dolist (property '("rpc-signal-strings" " rpc-acl-enabled"
                        " rpc-selinux-enabled" "uid-integer" "~user"))
      (should-not
       (equal (tramp-rpc--route-property-name direct property)
              (tramp-rpc--route-property-name hopped property))))
    (unwind-protect
        (progn
          (tramp-rpc--set-route-connection-property
           direct " rpc-acl-enabled" t)
          (tramp-rpc--set-route-connection-property
           hopped " rpc-acl-enabled" nil)
          (tramp-set-connection-property direct "uid-integer" 1000)
          (tramp-set-connection-property hopped "uid-integer" 2000)
          (tramp-set-connection-property direct "~user" "/direct/home")
          (tramp-set-connection-property hopped "~user" "/hopped/home")
          (should (tramp-rpc--get-route-connection-property
                   direct " rpc-acl-enabled" 'missing))
          (should-not (tramp-rpc--get-route-connection-property
                       hopped " rpc-acl-enabled" 'missing))
          (should (= (tramp-get-connection-property
                      direct "uid-integer" 'missing)
                     1000))
          (should (= (tramp-get-connection-property
                      hopped "uid-integer" 'missing)
                     2000))
          (should (equal (tramp-get-connection-property direct "~user" nil)
                         "/direct/home"))
          (should (equal (tramp-get-connection-property hopped "~user" nil)
                         "/hopped/home"))
          ;; Explicit route-aware cleanup must not pass an already-qualified
          ;; tilde property through the generic property advice a second time.
          (tramp-rpc--flush-route-connection-property direct "~user")
          (should-not (tramp-get-connection-property direct "~user" nil))
          (should (equal (tramp-get-connection-property hopped "~user" nil)
                         "/hopped/home")))
      (tramp-flush-connection-properties direct)
      (tramp-flush-connection-properties hopped))))

(ert-deftest tramp-rpc-mock-test-route-property-cache-qualifies-nested-writes ()
  "Route-aware cache bodies still qualify nested generic property writes."
  (let ((vec (tramp-dissect-file-name "/rpc:user@target:/"))
        (evaluations 0))
    (unwind-protect
        (progn
          (should
           (eq (tramp-rpc--with-route-connection-property vec "test-property"
                 (setq evaluations (1+ evaluations))
                 (tramp-set-connection-property vec "uid-integer" 1000)
                 'cached)
               'cached))
          (should
           (eq (tramp-rpc--with-route-connection-property vec "test-property"
                 (setq evaluations (1+ evaluations))
                 'recomputed)
               'cached))
          (should (= evaluations 1))
          (should (= (tramp-get-connection-property vec "uid-integer" nil) 1000))
          (let ((tramp-rpc--route-property-access t))
            (should-not
             (tramp-get-connection-property vec "uid-integer" nil))))
      (tramp-flush-connection-properties vec))))

(ert-deftest tramp-rpc-mock-test-sudo-route-properties-do-not-collide ()
  "Generic TRAMP properties distinguish separate sudo-via-RPC routes."
  (let* ((first (make-tramp-file-name
                 :method "sudo" :user "root" :host "target" :localname "/"
                 :hop "rpc:u@gateway1|rpc:u@target|"))
         (second (make-tramp-file-name
                  :method "sudo" :user "root" :host "target" :localname "/"
                  :hop "rpc:u@gateway2|rpc:u@target|")))
    (should (tramp-rpc--sudo-file-name-p first))
    (should (tramp-rpc--sudo-file-name-p second))
    (unwind-protect
        (progn
          (tramp-set-connection-property first "uid-integer" 1001)
          (tramp-set-connection-property second "uid-integer" 2002)
          (tramp-set-connection-property first "~root" "/first/root")
          (tramp-set-connection-property second "~root" "/second/root")
          (should (= (tramp-get-connection-property
                      first "uid-integer" 'missing)
                     1001))
          (should (= (tramp-get-connection-property
                      second "uid-integer" 'missing)
                     2002))
          (should (equal (tramp-get-connection-property first "~root" nil)
                         "/first/root"))
          (should (equal (tramp-get-connection-property second "~root" nil)
                         "/second/root"))
          (tramp-rpc--flush-owned-route-connection-properties first)
          (should-not (tramp-get-connection-property first "~root" nil))
          (should (equal (tramp-get-connection-property second "~root" nil)
                         "/second/root")))
      (tramp-flush-connection-properties first)
      (tramp-flush-connection-properties second))))

(ert-deftest tramp-rpc-mock-test-file-ownership-preserved-p-route-isolated ()
  "Cached `file-ownership-preserved-p' does not bleed across proxy routes."
  (let* ((direct-file "/rpc:user@target:/shared")
         (hopped-file "/ssh:gateway|rpc:user@target:/shared")
         (direct (tramp-dissect-file-name direct-file))
         (hopped (tramp-dissect-file-name hopped-file))
         (tramp-cache-inhibit-cache nil)
         (remote-file-name-inhibit-cache nil)
         (stat-calls 0))
    (unwind-protect
        (cl-letf (((symbol-function 'file-attributes)
                   (lambda (filename &optional _id-format)
                     (setq stat-calls (1+ stat-calls))
                     (let ((uid (if (string-prefix-p "/ssh:" filename) 2000 1000)))
                       (list nil 1 uid 100 '(0 0) '(0 0) '(0 0) 0 "-rw-r--r--" t 1 1))))
                  ((symbol-function 'tramp-get-remote-uid)
                   (lambda (_vec _id-format) 1000))
                  ((symbol-function 'tramp-get-remote-gid)
                   (lambda (_vec _id-format) 100)))
          (should (tramp-rpc-handle-file-ownership-preserved-p direct-file))
          (should-not (tramp-rpc-handle-file-ownership-preserved-p hopped-file))
          (should (= stat-calls 2)))
      (tramp-flush-connection-properties direct)
      (tramp-flush-connection-properties hopped))))

(ert-deftest tramp-rpc-mock-test-system-info-seeds-route-aware-tramp-properties ()
  "system.info seeds generic TRAMP caches independently for each route."
  (let* ((direct (tramp-dissect-file-name "/rpc:user@target:/"))
         (hopped (tramp-dissect-file-name "/ssh:gateway|rpc:user@target:/")))
    (unwind-protect
        (progn
          (tramp-rpc--cache-system-info
           direct '((uid . 1000) (gid . 100) (home . "/direct") (os . "linux")))
          (tramp-rpc--cache-system-info
           hopped '((uid . 2000) (gid . 200) (home . "/hopped") (os . "macos")))
          (should (= (tramp-get-connection-property direct "uid-integer" nil)
                     1000))
          (should (= (tramp-get-connection-property hopped "uid-integer" nil)
                     2000))
          (should (equal (tramp-get-connection-property direct "uname" nil)
                         "Linux"))
          (should (equal (tramp-get-connection-property hopped "uname" nil)
                         "Darwin"))
          (should (equal (tramp-get-connection-property direct "~user" nil)
                         "/direct"))
          (should (equal (tramp-get-connection-property hopped "~user" nil)
                         "/hopped")))
      (tramp-flush-connection-properties direct)
      (tramp-flush-connection-properties hopped))))

(ert-deftest tramp-rpc-mock-test-call-file-stat-ignores-filename-text ()
  "Stat error classification uses structured RPC data, never filenames or messages."
  (let* ((vec (tramp-dissect-file-name "/rpc:user@target:/"))
         (local "/tmp/Not a directory")
         (key (tramp-rpc--file-stat-cache-key vec local nil))
         (remote-file-name-inhibit-cache nil))
    (unwind-protect
        (progn
          ;; `permission-denied' is a subtype of `file-error'; filename text
          ;; must not turn it into a cached nonexistent entry.
          (dolist (case `((,tramp-rpc-protocol-error-permission-denied
                           13 ((error_kind . "permission_denied") (os_errno . 13))
                           permission-denied)
                          (,tramp-rpc-protocol-error-permission-denied
                           13 nil permission-denied)
                          (-32000 16 ((error_kind . "resource_busy") (os_errno . 16))
                           remote-file-error)))
            (cl-letf (((symbol-function 'tramp-rpc--call)
                       (lambda (&rest _)
                         (tramp-rpc--signal-rpc-error
                          "file.stat" "Not a directory"
                          (nth 0 case) (nth 1 case) local (nth 2 case)))))
              (should-error (tramp-rpc--call-file-stat vec local)
                            :type (nth 3 case)))
            (should-not (gethash key tramp-rpc--file-stat-cache)))
          ;; Batched follow-stats propagates non-ELOOP/ENOTDIR errors too.
          (cl-letf (((symbol-function 'tramp-rpc--call-batch)
                     (lambda (&rest _)
                       (list (list :error -32000 :message "busy"
                                   :data '((error_kind . "resource_busy")
                                           (os_errno . 16)))
                             nil))))
            (should-error (tramp-rpc--batch-follow-stats vec local "/tmp/other")
                          :type 'remote-file-error))
          ;; Batched structured ELOOP returns nil and caches the miss.
          (cl-letf (((symbol-function 'tramp-rpc--call-batch)
                     (lambda (&rest _)
                       (list (list :error -32000 :message "symlink loop"
                                   :data '((error_kind . "symlink_loop")
                                           (os_errno . 40)))
                             nil))))
            (let ((signal-hook-function #'tramp-signal-hook-function)
                  (tramp-current-connection (list vec)))
              (should-not (car (tramp-rpc--batch-follow-stats
                                vec local "/tmp/other"))))
            (should (gethash key tramp-rpc--file-stat-cache))
            (should-not (cdr (gethash key tramp-rpc--file-stat-cache)))))
      (tramp-rpc--invalidate-cache-for-path
       "/rpc:user@target:/tmp/Not a directory")
      (tramp-rpc--invalidate-cache-for-path
       "/rpc:user@target:/tmp/other"))))

(ert-deftest tramp-rpc-mock-test-bounded-magit-caches-prune-expired-and-overflow ()
  "Ancestor, prefetch, and process cache tables remain bounded."
  (let ((remote-file-name-inhibit-cache nil))
    (dolist (spec
             `((ancestor ,(lambda (time) (cons time 'value)) ,#'car)
               (prefetch ,#'identity ,#'identity)
               (process ,(lambda (time) (list :time time :cache 'value))
                        ,(lambda (entry) (plist-get entry :time)))))
      (let ((table (make-hash-table :test 'equal))
            (make-entry (nth 1 spec))
            (timestamp (nth 2 spec)))
        (puthash 'expired (funcall make-entry 0) table)
        (dotimes (i 5)
          (puthash i (funcall make-entry (float-time)) table))
        (tramp-rpc-magit--bound-table table 3 timestamp)
        (should-not (gethash 'expired table))
        (should (<= (hash-table-count table) 3))))))

(ert-deftest tramp-rpc-mock-test-process-cache-pruning-uses-process-ttl ()
  "Process cache admission uses its TTL, independent of metadata inhibition."
  (let* ((tramp-rpc-magit--process-caches (make-hash-table :test 'equal))
         (tramp-rpc-magit-process-cache-ttl 120)
         (tramp-rpc-magit--process-cache-max-size 10)
         (remote-file-name-inhibit-cache t)
         (vec (tramp-dissect-file-name "/rpc:cache-host:/")))
    (puthash 'stale (list :time 850 :cache 'stale)
             tramp-rpc-magit--process-caches)
    (puthash 'fresh (list :time 950 :cache 'fresh)
             tramp-rpc-magit--process-caches)
    (cl-letf (((symbol-function 'float-time) (lambda (&optional _) 1000)))
      (tramp-rpc-magit--set-process-cache
       vec "/rpc:cache-host:/work/" (make-hash-table :test 'equal)))
    (should-not (gethash 'stale tramp-rpc-magit--process-caches))
    (should (gethash 'fresh tramp-rpc-magit--process-caches))
    (should (= (hash-table-count tramp-rpc-magit--process-caches) 2))))

(ert-deftest tramp-rpc-mock-test-file-exists-inhibition-preserves-entry ()
  "Full cache inhibition bypasses but does not purge file-exists entries."
  (let* ((tramp-rpc--file-exists-cache (make-hash-table :test 'equal))
         (filename "/rpc:mock:/tmp/entry")
         (expanded (expand-file-name filename)))
    (puthash expanded (cons (float-time) t) tramp-rpc--file-exists-cache)
    (let ((remote-file-name-inhibit-cache t))
      (should (eq (tramp-rpc--file-exists-cache-lookup filename) 'not-cached)))
    (should (gethash expanded tramp-rpc--file-exists-cache))))

(ert-deftest tramp-rpc-mock-test-copy-directory-fallback-invalidates-targets ()
  "Generic directory copies invalidate their explicit source and destination."
  (let (paths subtrees)
    (cl-letf (((symbol-function 'tramp-handle-copy-directory)
               (lambda (&rest _) 'copied))
              ((symbol-function 'tramp-rpc--invalidate-cache-for-path)
               (lambda (path) (push path paths)))
              ((symbol-function 'tramp-rpc--invalidate-cache-for-subtree)
               (lambda (path) (push path subtrees))))
      (should
       (eq (tramp-rpc--copy-directory-fallback
            "/rpc:one:/source" "/rpc:two:/dest" t t nil)
           'copied)))
    (should (equal paths '("/rpc:one:/source")))
    (should (equal subtrees '("/rpc:two:/dest")))))

(ert-deftest tramp-rpc-mock-test-copy-file-preserve-uid-gid-uses-upstream-cross-boundary ()
  "Ownership-preserving copies crossing the RPC boundary use upstream TRAMP."
  (should (fboundp 'tramp-sh-handle-copy-file))
  (dolist (files '(("/rpc:mock:/source" "/tmp/dest")
                   ("/tmp/source" "/rpc:mock:/dest")
                   ("/rpc:one:/source" "/rpc:two:/dest")))
    (let (arguments)
      (cl-letf (((symbol-function 'tramp-sh-handle-copy-file)
                 (lambda (&rest args) (setq arguments args) 'upstream)))
        (should
         (eq (tramp-rpc-handle-copy-file
              (car files) (cadr files) t t t t)
             'upstream)))
      (should (equal (nth 4 arguments) t)))))

(ert-deftest tramp-rpc-mock-test-copy-file-preserve-uid-gid-same-remote-uses-rpc ()
  "Same-remote ownership preservation copies and changes ownership via RPC."
  (let (calls)
    (cl-letf (((symbol-function 'tramp-rpc--call-batch)
               (lambda (&rest _args)
                 '(((type . "file") (uid . 42) (gid . 84)) nil)))
              ((symbol-function 'tramp-rpc--call)
               (lambda (_vec method params)
                 (push (cons method params) calls)
                 t))
              ((symbol-function 'tramp-flush-file-properties) #'ignore)
              ((symbol-function 'tramp-flush-directory-properties) #'ignore)
              ((symbol-function 'tramp-rpc--invalidate-cache-for-path) #'ignore))
      (tramp-rpc--copy-file-same-remote
       "/rpc:mock:/source" "/rpc:mock:/dest" t t t t))
    (setq calls (nreverse calls))
    (should (equal (mapcar #'car calls) '("file.copy" "file.chown")))
    (should (eq (alist-get 'preserve_permissions (cdr (car calls))) t))
    (should (eq (alist-get 'preserve_times (cdr (car calls))) t))
    (should-not (assq 'preserve (cdr (car calls))))
    (should (= (alist-get 'uid (cdr (cadr calls))) 42))
    (should (= (alist-get 'gid (cdr (cadr calls))) 84))))

(ert-deftest tramp-rpc-mock-test-copy-file-preserve-flags-independent ()
  "Same-remote `file.copy' passes keep-time and preserve-permissions separately."
  (dolist (spec '((t nil nil t :msgpack-false)
                  (nil nil t :msgpack-false t)
                  (nil t nil :msgpack-false :msgpack-false)))
    (let (params)
      (cl-letf (((symbol-function 'tramp-rpc--call-batch)
                 (lambda (&rest _args)
                   '(((type . "file") (uid . 42) (gid . 84)) nil)))
                ((symbol-function 'tramp-rpc--call)
                 (lambda (_vec method call-params)
                   (when (equal method "file.copy")
                     (setq params call-params))
                   t))
                ((symbol-function 'tramp-flush-file-properties) #'ignore)
                ((symbol-function 'tramp-flush-directory-properties) #'ignore)
                ((symbol-function 'tramp-rpc--invalidate-cache-for-path) #'ignore))
        (tramp-rpc--copy-file-same-remote
         "/rpc:mock:/source" "/rpc:mock:/dest"
         t (nth 0 spec) (nth 1 spec) (nth 2 spec)))
      (should-not (assq 'preserve params))
      (should (eq (alist-get 'preserve_times params) (nth 3 spec)))
      (should (eq (alist-get 'preserve_permissions params) (nth 4 spec))))))

(ert-deftest tramp-rpc-mock-test-remote-stderr-command-wrapper-is-argv-safe ()
  "Redirection preserves literal argv, stderr paths and the exit status."
  (let* ((directory (make-temp-file "tramp-rpc-stderr" t))
         (stderr-file (expand-file-name "error 'file; $HOME" directory))
         (argument "a b; 'quoted' \"double\" $HOME $(echo expanded)")
         (command (tramp-rpc--redirect-command-stderr
                   (list "sh" "-c"
                         "printf '%s' \"$1\"; printf '%s' \"$2\" >&2; exit 7"
                         "test" argument "error output")
                   stderr-file)))
    (unwind-protect
        (progn
          (with-temp-buffer
            (should (= 7 (apply #'call-process (car command) nil t nil
                                (cdr command))))
            (should (equal (buffer-string) argument)))
          (with-temp-buffer
            (insert-file-contents-literally stderr-file)
            (should (equal (buffer-string) "error output"))))
      (delete-directory directory t))))

(ert-deftest tramp-rpc-mock-test-deploy-target-normalization ()
  "Deployment maps machine names to supported Rust targets."
  (should (equal (tramp-rpc-deploy--arch-to-rust-target "armv7-linux")
                 "armv7-unknown-linux-musleabihf"))
  (should (equal (tramp-rpc-deploy--normalize-machine "armv6l") "arm")))

(ert-deftest tramp-rpc-mock-test-deploy-activation-installs-verified-binary ()
  "Activation installs or replaces a regular file and makes it executable."
  :tags '(:deploy)
  (dolist (existing '(nil t))
    (let* ((directory (make-temp-file "tramp-rpc-activation" t))
           (temporary (expand-file-name "stage 'file; $HOME" directory))
           (destination (expand-file-name "installed 'file; $HOME" directory)))
      (unwind-protect
          (progn
            (with-temp-file temporary (insert "new binary"))
            (set-file-modes temporary #o600)
            (when existing
              (with-temp-file destination (insert "old binary")))
            (should
             (zerop (call-process
                     "sh" nil nil nil "-c"
                     (tramp-rpc-deploy--activation-command
                      temporary destination
                      (tramp-rpc-deploy--compute-checksum temporary)))))
            (should-not (file-exists-p temporary))
            (should (file-executable-p destination))
            (with-temp-buffer
              (insert-file-contents-literally destination)
              (should (equal (buffer-string) "new binary"))))
        (delete-directory directory t)))))

(ert-deftest tramp-rpc-mock-test-deploy-activation-rejects-symlinks ()
  "Activation never follows a staging or destination symlink."
  :tags '(:deploy)
  (dolist (link '(temporary destination))
    (let* ((directory (make-temp-file "tramp-rpc-activation" t))
           (temporary (expand-file-name "stage" directory))
           (destination (expand-file-name "installed" directory))
           (target (expand-file-name "untouched" directory)))
      (unwind-protect
          (progn
            (with-temp-file target (insert "old binary"))
            (set-file-modes target #o600)
            (if (eq link 'temporary)
                (make-symbolic-link target temporary)
              (with-temp-file temporary (insert "new binary"))
              (make-symbolic-link target destination))
            (should-not
             (zerop (call-process
                     "sh" nil nil nil "-c"
                     (tramp-rpc-deploy--activation-command
                      temporary destination
                      (tramp-rpc-deploy--compute-checksum temporary)))))
            (should (file-symlink-p
                     (if (eq link 'temporary) temporary destination)))
            (should (file-exists-p temporary))
            (should (= (file-modes target) #o600))
            (with-temp-buffer
              (insert-file-contents-literally target)
              (should (equal (buffer-string) "old binary"))))
        (delete-directory directory t)))))

(ert-deftest tramp-rpc-mock-test-deploy-debug-log-supports-relative-path ()
  "Deployment debug logging accepts a file in `default-directory'."
  (let ((directory (make-temp-file "tramp-rpc-deploy-log" t))
        (old-log-file (getenv "TRAMP_RPC_DEPLOY_DEBUG_LOG")))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory))
              (tramp-rpc-deploy-debug t))
          (setenv "TRAMP_RPC_DEPLOY_DEBUG_LOG" "deploy.log")
          (tramp-rpc-deploy--log "relative log")
          (with-temp-buffer
            (insert-file-contents (expand-file-name "deploy.log" directory))
            (should (string-match-p "relative log" (buffer-string)))))
      (setenv "TRAMP_RPC_DEPLOY_DEBUG_LOG" old-log-file)
      (delete-directory directory t))))

(ert-deftest tramp-rpc-mock-test-deploy-diagnose-ssh-returns-status-and-output ()
  "The deploy diagnostic SSH helper keeps argv separate and returns status."
  (let (program args)
    (cl-letf (((symbol-function 'call-process)
               (lambda (called-program _infile destination _display &rest called-args)
                 (setq program called-program args called-args)
                 (when destination (insert "failure"))
                 17)))
      (should (equal (tramp-rpc-deploy--diagnose-ssh
                      "-host" "user name" "echo ok" t)
                     '(17 . "failure"))))
    (should (equal program "ssh"))
    (should (equal args
                   '("-o" "BatchMode=yes" "-o" "ConnectTimeout=10"
                     "-l" "user name" "--" "-host" "echo ok")))))

(ert-deftest tramp-rpc-mock-test-deploy-diagnose-ssh-handles-missing-program ()
  "A missing SSH executable is returned as a failed diagnostic result."
  (cl-letf (((symbol-function 'call-process)
             (lambda (&rest _args)
               (signal 'file-missing '("Searching for program" "ssh")))))
    (let ((result (tramp-rpc-deploy--diagnose-ssh "host" nil "true")))
      (should (= (car result) 127))
      (should (string-match-p "ssh" (cdr result))))))

(ert-deftest tramp-rpc-mock-test-deploy-diagnose-ssh-handles-file-errors ()
  "SSH launch errors such as permission failures are diagnostic results."
  (cl-letf (((symbol-function 'call-process)
             (lambda (&rest _args)
               (signal 'file-error '("Opening process" "Permission denied")))))
    (let ((result (tramp-rpc-deploy--diagnose-ssh "host" nil "true")))
      (should (= (car result) 127))
      (should (string-match-p "Permission denied" (cdr result))))))

(ert-deftest tramp-rpc-mock-test-deploy-diagnose-ssh-normalizes-signal-status ()
  "A signal-terminated SSH process returns numeric failure and its message."
  (cl-letf (((symbol-function 'call-process)
             (lambda (_program _infile destination _display &rest _args)
               (when destination (insert "partial output"))
               "killed by signal 15")))
    (let ((result (tramp-rpc-deploy--diagnose-ssh "host" nil "true")))
      (should (= (car result) 128))
      (should (equal (cdr result)
                     "partial output\nkilled by signal 15")))))

(ert-deftest tramp-rpc-mock-test-deploy-diagnose-includes-failure-output ()
  "Deployment diagnostics retain output from every failed remote check."
  (let ((tramp-rpc-deploy-bootstrap-method "rsync")
        (buffer-name "*tramp-rpc-diagnose*"))
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc-deploy--diagnose-ssh)
                   (lambda (_host _user command &optional _timeout)
                     (cond
                      ((string-match-p "SSH_OK" command) '(0 . "SSH_OK"))
                      ((string-match-p "uname" command) '(1 . "arch failure"))
                      ((string-match-p "mkdir" command) '(1 . "directory failure"))
                      ((string-match-p "sha256sum" command) '(0 . "checksum failure NONE"))
                      ((string-match-p "rsync" command) '(0 . "rsync failure NONE")))))
                  ((symbol-function 'display-buffer) #'ignore))
          (tramp-rpc-deploy-diagnose "host" "")
          (with-current-buffer buffer-name
            (dolist (message '("arch failure" "directory failure"
                               "checksum failure NONE" "rsync failure NONE"))
              (should (string-match-p message (buffer-string))))))
      (when-let* ((buffer (get-buffer buffer-name)))
        (kill-buffer buffer)))))

(defmacro tramp-rpc-mock-test--with-push-relay (spec &rest body)
  "Run BODY with a pipe relay registered for PID on a transport generation.
SPEC is (RELAY BUFFER TRANSPORT CONNECTION PID).  RELAY is not yet in
`tramp-rpc--managed-processes'; BODY registers it."
  (declare (indent 1))
  (let ((relay (nth 0 spec)) (buffer (nth 1 spec))
        (transport (nth 2 spec)) (connection (nth 3 spec)) (pid (nth 4 spec)))
    `(let* ((,buffer (generate-new-buffer " *tramp-rpc-push-output*"))
            (,relay (let ((process-connection-type nil))
                      (start-process "tramp-rpc-push-relay" ,buffer "cat")))
            (,transport (let ((process-connection-type nil))
                          (start-process "tramp-rpc-push-transport" nil "cat")))
            (,connection (tramp-rpc--make-connection :process ,transport))
            (,pid 42)
            (tramp-rpc--managed-processes (make-hash-table :test 'eq))
            (tramp-rpc--pid-index (make-hash-table :test 'equal))
            (tramp-rpc--process-starts 0)
            (tramp-rpc--early-process-notifications nil))
       (unwind-protect
           (progn
             (tramp-rpc--attach-connection ,connection)
             (set-process-filter
              ,relay (lambda (_process output)
                       (with-current-buffer ,buffer
                         (goto-char (point-max))
                         (insert output))))
             ,@body)
         (dolist (proc (list ,relay ,transport))
           (when (process-live-p proc)
             (delete-process proc)))
         (kill-buffer ,buffer)))))

(defun tramp-rpc-mock-test--register-push-relay (relay transport pid)
  "Register RELAY for PID on TRANSPORT like `make-process' does."
  (tramp-rpc-mock-test--track-process relay :pid pid :connection-process transport :pending-output nil :pending-exit nil :delivery-timer nil)
  (tramp-rpc--register-managed-process relay))

(ert-deftest tramp-rpc-mock-test-late-registration-keeps-draining-pty ()
  "A late registration on a dead transport tears down only itself.
A PTY whose remote exit is recorded keeps draining its final output."
  (tramp-rpc-mock-test--with-push-relay (relay buffer transport connection pid)
    (ignore buffer)
    (let ((pty (let ((process-connection-type nil))
                 (start-process "tramp-rpc-draining-pty" nil "cat"))))
      (unwind-protect
          (progn
            ;; `process-live-p' reports the recorded remote exit for a
            ;; managed relay, so check the local process list instead.
            (tramp-rpc-mock-test--track-process
             pty :pid 7 :kind 'pty :connection-process transport
             :exited t :remote-exited t)
            (setf (tramp-rpc-connection-transport-dead connection) t)
            (tramp-rpc-mock-test--register-push-relay relay transport pid)
            (should-not (memq relay (process-list)))
            (should-not (gethash relay tramp-rpc--managed-processes))
            (should (memq pty (process-list)))
            (should (gethash pty tramp-rpc--managed-processes)))
        (tramp-rpc--unindex-managed-process pty)
        (when (memq pty (process-list)) (delete-process pty))))))

(ert-deftest tramp-rpc-mock-test-push-output-before-registration-is-kept ()
  "Output pushed before its start is registered reaches the relay in order."
  (tramp-rpc-mock-test--with-push-relay (relay buffer transport connection pid)
    (ignore connection)
    (setq tramp-rpc--process-starts 1)
    (tramp-rpc--handle-process-notification
     transport "process.output" `((pid . ,pid) (stdout . "early-")))
    (should tramp-rpc--early-process-notifications)
    (tramp-rpc-mock-test--register-push-relay relay transport pid)
    (should-not tramp-rpc--early-process-notifications)
    (tramp-rpc--handle-process-notification
     transport "process.output" `((pid . ,pid) (stdout . "late")))
    (tramp-rpc-mock-test--wait-for
     (lambda ()
       (with-current-buffer buffer (equal (buffer-string) "early-late")))
     "early and late push output")))

(ert-deftest tramp-rpc-mock-test-push-output-for-unknown-pid-is-dropped ()
  "Without a pending start, notifications for unknown PIDs are discarded."
  (tramp-rpc-mock-test--with-push-relay (_relay _buffer transport _connection pid)
    (tramp-rpc--handle-process-notification
     transport "process.output" `((pid . ,pid) (stdout . "stale")))
    (should-not tramp-rpc--early-process-notifications)))

(ert-deftest tramp-rpc-mock-test-push-notifications-deliver-ordered-output ()
  "Push notifications deliver each output chunk once and in order."
  (let* ((buffer (generate-new-buffer " *tramp-rpc-async-output*"))
         (process (let ((process-connection-type nil))
                    (start-process "tramp-rpc-async-output" buffer "cat")))
         (connection (let ((process-connection-type nil))
                       (start-process "tramp-rpc-push-connection" nil "cat")))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (set-process-filter
           process
           (lambda (_process output)
             (with-current-buffer buffer
               (goto-char (point-max))
               (insert output))))
          (tramp-rpc-mock-test--track-process process :pid 1 :connection-process connection :pending-output nil :pending-exit nil :delivery-timer nil)
          (tramp-rpc--handle-process-notification
           connection "process.output" '((pid . 1) (stdout . "chunk-a")))
          (tramp-rpc--handle-process-notification
           connection "process.output" '((pid . 1) (stdout . "chunk-b")))
          (tramp-rpc-mock-test--wait-for
           (lambda ()
             (with-current-buffer buffer
               (equal (buffer-string) "chunk-achunk-b")))
           "ordered push output")
          (with-current-buffer buffer
            (should (equal (buffer-string) "chunk-achunk-b"))))
      (dolist (proc (list process connection))
        (when (process-live-p proc)
          (delete-process proc)))
      (kill-buffer buffer))))

(load (expand-file-name "tramp-rpc-access-tests.el"
                        (file-name-directory (or load-file-name buffer-file-name))))

(ert-deftest tramp-rpc-mock-test-remote-groups-are-unavailable ()
  "Group introspection returns nil without a connection or RPC."
  (let ((vec (tramp-dissect-file-name "/rpc:mockhost:/")))
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (&rest _) (ert-fail "Group introspection must not call RPC"))))
      (should-not (tramp-get-remote-groups vec 'integer))
      (should-not (tramp-get-remote-groups vec 'string)))))

(ert-deftest tramp-rpc-mock-test-file-modes-uses-single-stat ()
  "file-modes uses a single file.stat RPC for both follow and nofollow."
  (let ((calls nil))
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (_vec method params &optional _conn)
                 (push (cons method params) calls)
                 (if (alist-get 'lstat params)
                     '((mode . #o120777))
                   '((mode . #o100640))))))
      (should (eql (file-modes "/rpc:mock:/tmp/modes-target") #o640))
      ;; Second call hits stat cache (0 additional RPCs).
      (should (eql (file-modes "/rpc:mock:/tmp/modes-target") #o640))
      (should (eql (length calls) 1))
      (should (equal (caar calls) "file.stat"))
      (should-not (alist-get 'lstat (cdar calls)))
      ;; nofollow uses lstat=t and caches separately.
      (should (eql (file-modes "/rpc:mock:/tmp/modes-target" 'nofollow) #o777))
      (should (eql (length calls) 2))
      (should (eq (alist-get 'lstat (cdar calls)) t)))))

(ert-deftest tramp-rpc-mock-test-file-newer-and-equal-use-batch-stat ()
  "file-newer-than-file-p and file-equal-p batch same-remote stat calls in 1 RTT."
  (let ((batch-calls 0))
    (cl-letf (((symbol-function 'tramp-rpc--call-batch)
               (lambda (_vec requests &optional _conn)
                 (cl-incf batch-calls)
                 (should (eql (length requests) 2))
                 (should (equal (caar requests) "file.stat"))
                 (should (equal (caadr requests) "file.stat"))
                 '(((mtime . 1000) (mtime_nsec . 500) (dev . 7) (inode . 42))
                   ((mtime . 1000) (mtime_nsec . 200) (dev . 7) (inode . 42))))))
      ;; First check populates stat cache in 1 batch RTT and compares nsec.
      (should (file-newer-than-file-p "/rpc:mock:/tmp/a" "/rpc:mock:/tmp/b"))
      (should-not (file-newer-than-file-p "/rpc:mock:/tmp/b" "/rpc:mock:/tmp/a"))
      ;; file-equal-p reuses the cached stats with 0 extra RPCs.
      (should (file-equal-p "/rpc:mock:/tmp/a" "/rpc:mock:/tmp/b"))
      (should (eql batch-calls 1)))))

(ert-deftest tramp-rpc-mock-test-file-newer-ignores-second-when-first-missing ()
  "A missing first file makes `file-newer-than-file-p' nil without the second."
  (let ((tramp-rpc--file-stat-cache (make-hash-table :test 'equal))
        (remote-file-name-inhibit-cache nil)
        (batch-calls 0))
    (cl-letf (((symbol-function 'tramp-rpc--call-batch)
               (lambda (_vec _requests &optional _conn)
                 (cl-incf batch-calls)
                 '((:error -32001 :message "No such file")
                   (:error -32002 :message "Permission denied")))))
      ;; The second file's permission error does not matter.
      (should-not (file-newer-than-file-p "/rpc:mock:/tmp/missing"
                                          "/rpc:mock:/locked/b"))
      ;; With the first file cached as missing, nothing is requested.
      (should-not (file-newer-than-file-p "/rpc:mock:/tmp/missing"
                                          "/rpc:mock:/locked/c"))
      (should (= batch-calls 1))
      ;; The second file's error still surfaces when the first exists.
      (cl-letf (((symbol-function 'tramp-rpc--call-batch)
                 (lambda (&rest _)
                   '(((mtime . 1000) (mtime_nsec . 0))
                     (:error -32002 :message "Permission denied")))))
        (should-error (file-newer-than-file-p "/rpc:mock:/tmp/present"
                                              "/rpc:mock:/locked/d")
                      :type 'permission-denied)))))

(ert-deftest tramp-rpc-mock-test-write-region-unlocks-when-hook-fails ()
  "A lock the buffer already held is released when the write hook signals."
  (let ((file "/rpc:mock:/tmp/locked-write.txt")
        (create-lockfiles t)
        (tramp-handle-write-region-hook
         (list (lambda () (error "Hook failed"))))
        unlocked)
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (_vec method _params &optional _conn)
                 (when (equal method "file.write") '((written . 3)))))
              ((symbol-function 'file-truename) #'identity)
              ((symbol-function 'file-locked-p) (lambda (_file) t))
              ((symbol-function 'lock-file)
               (lambda (_file) (ert-fail "the lock is already held")))
              ((symbol-function 'unlock-file)
               (lambda (file) (push file unlocked))))
      (with-temp-buffer
        (insert "abc")
        (should-error (write-region nil nil file nil 'no-message)
                      :type 'error)))
    (should (equal unlocked (list file)))))

(ert-deftest tramp-rpc-mock-test-magit-integration-installs-after-late-enable ()
  "Magit integration installs on a later load once the option is enabled."
  (let ((tramp-rpc--initialized-integrations nil)
        (tramp-rpc-magit--magit-enabled nil)
        (tramp-rpc-magit-optimize nil)
        (orig-featurep (symbol-function 'featurep))
        (enabled 0))
    (cl-letf (((symbol-function 'featurep)
               (lambda (feature &rest args)
                 (or (eq feature 'magit) (apply orig-featurep feature args))))
              ((symbol-function 'tramp-rpc-magit-enable)
               (lambda ()
                 (cl-incf enabled)
                 (setq tramp-rpc-magit--magit-enabled t))))
      (tramp-rpc--after-load-integrations)
      (should (= enabled 0))
      (should-not (memq 'magit tramp-rpc--initialized-integrations))
      (setq tramp-rpc-magit-optimize t)
      (tramp-rpc--after-load-integrations)
      (tramp-rpc--after-load-integrations)
      (should (= enabled 1))
      (should (memq 'magit tramp-rpc--initialized-integrations)))))

(ert-deftest tramp-rpc-mock-test-file-in-directory-p-uses-batch ()
  "file-in-directory-p batches stat + truenames and preserves trailing slashes in cache."
  (let ((batch-calls 0))
    (cl-letf (((symbol-function 'tramp-rpc--call-batch)
               (lambda (_vec requests &optional _conn)
                 (cl-incf batch-calls)
                 (should (equal (mapcar #'car requests)
                                '("file.stat" "file.truename" "file.truename")))
                 '(((type . "directory") (mode . #o40755))
                   ((path . "/real/dir/sub/file.txt"))
                   ((path . "/real/dir")))))
              ((symbol-function 'tramp-rpc--call)
               (lambda (&rest _) (ert-fail "Unexpected unbatched RPC"))))
      (should (file-in-directory-p "/rpc:mock:/link/sub/file.txt"
                                   "/rpc:mock:/link/"))
      (should (eql batch-calls 1))
      ;; Cached truename for trailing-slash directory preserves trailing slash.
      (should (equal (tramp-rpc--cache-get tramp-rpc--file-truename-cache
                                           "/rpc:mock:/link/"
                                           (tramp-dissect-file-name "/rpc:mock:/link/"))
                     "/rpc:mock:/real/dir/")))))

(ert-deftest tramp-rpc-mock-test-get-home-directory-uses-system-user-home ()
  "Non-connection user home lookup uses system.user_home RPC natively."
  (let ((vec (tramp-dissect-file-name "/rpc:alice@mock:/"))
        (calls nil))
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (_v method params &optional _conn)
                 (push (cons method params) calls)
                 "/home/bob")))
      (should (equal (tramp-rpc-handle-get-home-directory vec "bob")
                     "/home/bob"))
      (should (equal calls '(("system.user_home" (user . "bob"))))))))

(ert-deftest tramp-rpc-mock-test-tramp-flush-hooks-sync-rpc-caches ()
  "TRAMP flush hooks clear corresponding TRAMP-RPC caches without recursion."
  (let* ((vec (tramp-dissect-file-name "/rpc:mock:/tmp/a"))
         (file-a "/rpc:mock:/tmp/a")
         (file-b "/rpc:mock:/tmp/sub/b")
         (other "/rpc:mock:/var/other"))
    (dolist (f (list file-a file-b other))
      (let ((local (tramp-file-name-localname (tramp-dissect-file-name f))))
        (tramp-rpc--cache-put tramp-rpc--file-exists-cache f t)
        (tramp-rpc--cache-put tramp-rpc--file-truename-cache f f)
        (tramp-rpc--cache-file-stat-result vec local '((type . "file")) nil)))
    ;; Single-file TRAMP flush clears only file-a.
    (tramp-flush-file-properties vec "/tmp/a")
    (should (eq (tramp-rpc--cache-lookup tramp-rpc--file-exists-cache file-a vec)
                'not-cached))
    (should (eq (tramp-rpc--cache-lookup tramp-rpc--file-exists-cache file-b vec)
                t))
    ;; Directory TRAMP flush clears subtree under /tmp/sub but keeps /var/other.
    (tramp-flush-directory-properties vec "/tmp/sub")
    (should (eq (tramp-rpc--cache-lookup tramp-rpc--file-exists-cache file-b vec)
                'not-cached))
    (should (eq (tramp-rpc--cache-lookup tramp-rpc--file-exists-cache other vec)
                t))
    ;; Connection TRAMP flush clears remaining entries for vec.
    (tramp-flush-connection-properties vec)
    (should (eq (tramp-rpc--cache-lookup tramp-rpc--file-exists-cache other vec)
                'not-cached))))

(ert-deftest tramp-rpc-mock-test-direnv-parses-json-without-interning ()
  "direnv JSON parsing filters essential vars via hash-table without interning."
  (let* ((vec (tramp-dissect-file-name "/rpc:mock:/proj"))
         (conn (tramp-rpc--make-connection :vec vec))
         (env (tramp-rpc--environment-state conn))
         (uninterned-name "TRAMP_RPC_TEST_UNINTERNED_DIRENV_KEY_987654")
         (json (format "{\"PATH\":\"/nix/bin\",\"%s\":\"secret\",\"VIRTUAL_ENV\":null}"
                       uninterned-name)))
    (should-not (intern-soft uninterned-name))
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (_v method _params &optional _c)
                 (should (equal method "process.run"))
                 `((exit_code . 0) (stdout . ,json)))))
      (let ((parsed (tramp-rpc--fetch-direnv-environment vec "/proj" conn env)))
        (should (equal (assoc "PATH" parsed) '("PATH" . "/nix/bin")))
        (should-not (assoc "VIRTUAL_ENV" parsed))
        (should-not (intern-soft uninterned-name))))))

(ert-deftest tramp-rpc-mock-test-direnv-runs-in-directory-after-login-cd ()
  "direnv runs in the project although a login profile changed directory."
  (let* ((project (file-name-as-directory (make-temp-file "direnv proj" t)))
         (bin (make-temp-file "direnv-bin" t))
         (direnv (expand-file-name "direnv" bin))
         (vec (tramp-dissect-file-name (concat "/rpc:mock:" project)))
         (conn (tramp-rpc--make-connection :vec vec))
         (env (tramp-rpc--environment-state conn)))
    (unwind-protect
        (progn
          (with-temp-file direnv
            (insert "#!/bin/sh\nprintf '{\"VIRTUAL_ENV\":\"%s\"}' \"$PWD\"\n"))
          (set-file-modes direnv #o755)
          (cl-letf (((symbol-function 'tramp-rpc--call)
                     (lambda (_v _method params &optional _c)
                       ;; Run from / as a profile's `cd' would, ignoring `cwd'.
                       (with-temp-buffer
                         (let* ((default-directory "/")
                                (process-environment
                                 (cons (concat "PATH=" bin ":/usr/bin:/bin")
                                       process-environment))
                                (args (append (alist-get 'args params) nil))
                                (status (apply #'call-process "/bin/sh" nil t nil
                                               (cdr args))))
                           `((exit_code . ,status) (stdout . ,(buffer-string))))))))
            (should (equal (tramp-rpc--fetch-direnv-environment
                            vec project conn env)
                           `(("VIRTUAL_ENV" . ,(directory-file-name
                                                (file-truename project))))))))
      (delete-directory project t)
      (delete-directory bin t))))

(ert-deftest tramp-rpc-mock-test-same-remote-distinguishes-proxy-hops ()
  "Single-host fast paths must not conflate distinct proxy routes."
  (let ((tramp-default-proxies-alist nil)
        (f1 "/ssh:hop-a|rpc:user@target:/tmp/src")
        (f2 "/ssh:hop-b|rpc:user@target:/tmp/dst")
        (d2 "/ssh:hop-b|rpc:user@target:/tmp/")
        called-routes)
    (should-not (tramp-rpc--same-remote-p f1 f2))
    (should-not (tramp-rpc-handle-file-equal-p f1 f2))
    (should-not (tramp-rpc-handle-file-in-directory-p f1 d2))
    ;; Hard link across different proxy routes must be rejected.
    (should-error (tramp-rpc-handle-add-name-to-file f1 f2)
                  :type 'remote-file-error)
    ;; `file-newer-than-file-p' must query both routes independently.
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (vec method _params &optional _conn)
                 (push (cons (tramp-rpc--connection-key vec) method) called-routes)
                 (if (equal (plist-get (tramp-rpc--connection-key vec) :route)
                            '(("ssh" "" "" "hop-a" "22")))
                     '((type . "file") (nlinks . 1) (uid . 0) (gid . 0)
                       (atime . 100) (mtime . 200) (ctime . 100)
                       (size . 1) (mode . #o644) (inode . 1) (dev . 1))
                   '((type . "file") (nlinks . 1) (uid . 0) (gid . 0)
                     (atime . 100) (mtime . 100) (ctime . 100)
                     (size . 1) (mode . #o644) (inode . 1) (dev . 1))))))
      (should (tramp-rpc-handle-file-newer-than-file-p f1 f2))
      (should (= (length (delete-dups (mapcar #'car called-routes))) 2)))
    ;; `rename-file' across different proxy routes must never issue `file.rename'.
    (let (rename-rpc-called copy-args deleted-src)
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (_vec method _params &optional _conn)
                   (when (equal method "file.rename")
                     (setq rename-rpc-called t))
                   nil))
                ((symbol-function 'file-directory-p) #'ignore)
                ((symbol-function 'file-exists-p) #'ignore)
                ((symbol-function 'copy-file)
                 (lambda (src dst &rest _)
                   (setq copy-args (list src dst))))
                ((symbol-function 'delete-file)
                 (lambda (src &optional _)
                   (setq deleted-src src))))
        (tramp-rpc-handle-rename-file f1 f2 t)
        (should-not rename-rpc-called)
        (should (equal copy-args (list f1 f2)))
        (should (equal deleted-src f1))))
    (should-not tramp-default-proxies-alist)))

(ert-deftest tramp-rpc-mock-test-reentrant-call-does-not-inherit-pinned-connection ()
  "A nested RPC for host B while host A's pinned call waits uses host B."
  (let* ((vec-a (tramp-dissect-file-name "/rpc:host-a:/"))
         (vec-b (tramp-dissect-file-name "/rpc:host-b:/"))
         (buf-a (generate-new-buffer " *reentrant-a*"))
         (buf-b (generate-new-buffer " *reentrant-b*"))
         (proc-a (make-pipe-process :name "reentrant-a" :buffer buf-a :noquery t))
         (proc-b (make-pipe-process :name "reentrant-b" :buffer buf-b :noquery t))
         (conn-a (tramp-rpc--make-connection :process proc-a :buffer buf-a :vec vec-a))
         (conn-b (tramp-rpc--make-connection :process proc-b :buffer buf-b :vec vec-b))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         seen-procs)
    (unwind-protect
        (progn
          (tramp-rpc--attach-connection conn-a)
          (tramp-rpc--attach-connection conn-b)
          (puthash (tramp-rpc--connection-key vec-a) conn-a tramp-rpc--connections)
          (puthash (tramp-rpc--connection-key vec-b) conn-b tramp-rpc--connections)
          (let ((nested-ran nil))
            (cl-letf (((symbol-function 'process-send-string)
                       (lambda (proc _payload)
                         (push proc seen-procs)
                         (let* ((conn (tramp-rpc--process-connection proc))
                                (table (tramp-rpc-connection-pending-responses conn)))
                           ;; On first send (host A), trigger a nested call for host B
                           ;; while host A's pinned call is still pending.
                           (when (and (eq proc proc-a) (not nested-ran))
                             (setq nested-ran t)
                             (should (equal (tramp-rpc--call vec-b "system.ping" nil)
                                            '((pong . "b")))))
                           ;; Complete pending requests on this transport.
                           (maphash
                            (lambda (id val)
                              (when (eq val 'pending)
                                (puthash id (list :result
                                                  (if (eq proc proc-a)
                                                      '((pong . "a"))
                                                    '((pong . "b"))))
                                         table)))
                            table)))))
              (should (equal (tramp-rpc--call vec-a "system.ping" nil conn-a)
                             '((pong . "a"))))
              (should (equal (nreverse seen-procs) (list proc-a proc-b))))))
      (dolist (p (list proc-a proc-b))
        (when (process-live-p p) (delete-process p)))
      (dolist (b (list buf-a buf-b))
        (when (buffer-live-p b) (kill-buffer b))))))

(ert-deftest tramp-rpc-mock-test-write-region-unlocks-existing-lock-on-success-only ()
  "Saving unlocks an already-held lock on success, but preserves it on error."
  (let ((filename "/rpc:mock:/tmp/locked.txt")
        (create-lockfiles t)
        locked unlocked)
    ;; Case 1: already locked by us -> must unlock on successful write.
    (cl-letf (((symbol-function 'file-truename) (lambda (f) f))
              ((symbol-function 'file-locked-p) (lambda (_) t))
              ((symbol-function 'lock-file) (lambda (f) (push f locked)))
              ((symbol-function 'unlock-file) (lambda (f) (push f unlocked)))
              ((symbol-function 'tramp-rpc--call)
               (lambda (_vec method _params &optional _conn)
                 (should (equal method "file.write"))
                 '((stat . ((type . "file") (nlinks . 1) (uid . 0) (gid . 0)
                            (atime . 10) (mtime . 20) (ctime . 20)
                            (size . 3) (mode . #o644) (inode . 1) (dev . 1)))))))
      (tramp-rpc-handle-write-region "abc" nil filename nil 'nomsg)
      (should-not locked)
      (should (equal unlocked (list filename))))
    ;; Case 2: already locked by us -> must NOT unlock if write errors.
    (setq locked nil unlocked nil)
    (cl-letf (((symbol-function 'file-truename) (lambda (f) f))
              ((symbol-function 'file-locked-p) (lambda (_) t))
              ((symbol-function 'lock-file) (lambda (f) (push f locked)))
              ((symbol-function 'unlock-file) (lambda (f) (push f unlocked)))
              ((symbol-function 'tramp-rpc--call)
               (lambda (&rest _)
                 (signal 'file-error '("Write failed")))))
      (should-error
       (tramp-rpc-handle-write-region "abc" nil filename nil 'nomsg)
       :type 'file-error)
      (should-not locked)
      (should-not unlocked))))

(ert-deftest tramp-rpc-mock-test-insert-file-contents-visit-failure-and-empty-range ()
  "Failed visit leaves modified buffer dirty; empty-range replace validates source."
  (let ((filename "/rpc:mock:/tmp/sample.txt"))
    ;; 1. Visiting into a non-empty modified buffer must fail without marking clean
    ;;    or setting `buffer-file-name'.
    (with-temp-buffer
      (insert "unsaved edits")
      (set-buffer-modified-p t)
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (&rest _)
                   (ert-fail "Should reject non-empty visit before RPC"))))
        (should-error (tramp-rpc-handle-insert-file-contents filename t))
        (should (buffer-modified-p))
        (should-not buffer-file-name)
        (should (equal (buffer-string) "unsaved edits"))))
    ;; 2. Remote permission-denied while visiting sets `buffer-file-name'
    ;;    (matching C `insert-file-contents') so `find-file-noselect-1' cleans up.
    (with-temp-buffer
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (&rest _)
                   (signal 'permission-denied (list "Opening input file" filename))))
                ((symbol-function 'file-writable-p) #'ignore))
        (should-error (tramp-rpc-handle-insert-file-contents filename t)
                      :type 'permission-denied)
        (should (equal buffer-file-name filename))))
    ;; 3. Empty range (BEG = END) with REPLACE still issues zero-length `file.read'
    ;;    and propagates `file-missing' without erasing buffer contents.
    (let (seen-params)
      (with-temp-buffer
        (insert "keep me")
        (cl-letf (((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method params &optional _conn)
                     (should (equal method "file.read"))
                     (setq seen-params params)
                     (signal 'file-missing (list "No such file" filename)))))
          (should-error
           (tramp-rpc-handle-insert-file-contents filename nil 0 0 t)
           :type 'file-missing)
          (should (eql (alist-get 'length seen-params) 0))
          (should (equal (buffer-string) "keep me")))))))

(ert-deftest tramp-rpc-mock-test-directory-files-literal-tilde-basename ()
  "Directory entries named `~root' must be joined literally without poisoning `/root'."
  (let ((tramp-rpc--file-stat-cache (make-hash-table :test 'equal))
        (vec (tramp-dissect-file-name "/rpc:mock:/tmp/listing/"))
        (entry-attrs '((type . "file") (nlinks . 1) (uid . 1000) (gid . 1000)
                       (atime . 1) (mtime . 2) (ctime . 3)
                       (size . 42) (mode . #o644) (inode . 99) (dev . 1))))
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (_vec method _params &optional _conn)
                 (should (equal method "dir.list"))
                 (list `((name . "~root") (attrs . ,entry-attrs))))))
      (let ((res (tramp-rpc-handle-directory-files-and-attributes
                  "/rpc:mock:/tmp/listing/" t)))
        (should (equal (caar res) "/rpc:mock:/tmp/listing/~root"))
        (should (gethash (tramp-rpc--file-stat-cache-key
                          vec "/tmp/listing/~root" t)
                         tramp-rpc--file-stat-cache))
        (should-not (gethash (tramp-rpc--file-stat-cache-key vec "/root" t)
                             tramp-rpc--file-stat-cache))))))

(ert-deftest tramp-rpc-mock-test-non-utf8-cwd-encodes-as-msgpack-bin ()
  "Non-UTF-8 cwd bytes round-trip through MessagePack encoding as bin."
  (let* ((bad-cwd (concat "/tmp/dir-" (unibyte-string #xff) "/sub"))
         (default-directory (concat "/rpc:mock:" bad-cwd))
         captured-params)
    (cl-letf (((symbol-function 'tramp-rpc--process-environment) #'ignore)
              ((symbol-function 'tramp-rpc-magit--process-cache-lookup) #'ignore)
              ((symbol-function 'tramp-rpc--decode-output) #'identity)
              ((symbol-function 'tramp-rpc--call)
               (lambda (_vec method params &optional _conn)
                 (should (equal method "process.run"))
                 (setq captured-params params)
                 '((exit_code . 0) (stdout . "") (stderr . "")))))
      (should (= (tramp-rpc-handle-process-file "true" nil nil nil) 0))
      (let ((cwd-val (alist-get 'cwd captured-params)))
        (should (msgpack-bin-p cwd-val))
        ;; Encode full RPC frame with msgpack-encode and decode back cleanly.
        (let* ((encoded (tramp-rpc-protocol-encode-request-with-id
                         "process.run" captured-params))
               (frame (cdr encoded))
               (payload (substring frame 4))
               (expected-bytes (encode-coding-string bad-cwd 'raw-text))
               (decoded (let ((msgpack-map-type 'alist)
                              (msgpack-key-type 'symbol))
                          (msgpack-read-from-string payload)))
               (decoded-cwd (alist-get 'cwd (alist-get 'params decoded))))
          ;; Wire payload must carry a MessagePack bin8 header (0xc4 + len) before the bytes.
          (should (string-search (concat (unibyte-string #xc4 (length expected-bytes))
                                         expected-bytes)
                                 payload))
          (should-not (multibyte-string-p decoded-cwd))
          (should (equal decoded-cwd expected-bytes)))))))

(ert-deftest tramp-rpc-mock-test-after-load-hook-is-cleanly-removable ()
  "Optional package integration uses a removable `after-load-functions' hook."
  (should (memq #'tramp-rpc--after-load-integrations after-load-functions))
  (dolist (feat '(python magit projectile majutsu-log))
    (let ((entries (cdr (assoc feat after-load-alist))))
      (should-not (cl-some (lambda (fn)
                             (and (symbolp fn)
                                  (string-prefix-p "tramp-rpc--" (symbol-name fn))))
                           entries)))))

(ert-deftest tramp-rpc-mock-test-pty-resize-coalesces-in-flight ()
  "Rapid async PTY resizes keep at most one RPC in flight and apply the latest size."
  (let* ((vec (tramp-dissect-file-name "/rpc:mock:/"))
         (transport (make-pipe-process :name "pty-resize-transport" :buffer nil :noquery t))
         (relay (make-pipe-process :name "pty-resize-relay" :buffer nil :noquery t))
         (conn (tramp-rpc--make-connection :process transport :vec vec))
         (remote (tramp-rpc--make-remote-process
                  :vec vec :pid 42 :connection conn :kind 'pty))
         sent-sizes callbacks)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--call-async)
                   (lambda (_vec method params cb _conn)
                     (should (equal method "process.resize_pty"))
                     (push (cons (alist-get 'cols params)
                                 (alist-get 'rows params))
                           sent-sizes)
                     (push cb callbacks))))
          ;; First resize goes out immediately.
          (tramp-rpc--resize-pty-async relay remote 80 24)
          (should (equal sent-sizes '((80 . 24))))
          ;; Intermediate resizes while in flight coalesce to the newest size.
          (tramp-rpc--resize-pty-async relay remote 90 30)
          (tramp-rpc--resize-pty-async relay remote 100 35)
          (tramp-rpc--resize-pty-async relay remote 120 40)
          (should (equal sent-sizes '((80 . 24))))
          ;; Completing first resize dispatches only the latest coalesced size (120x40).
          (funcall (pop callbacks) '(:result t))
          (should (equal (nreverse sent-sizes) '((80 . 24) (120 . 40))))
          (funcall (pop callbacks) '(:result t))
          (should-not (tramp-rpc-remote-process-resize-in-flight remote))
          (should-not (tramp-rpc-remote-process-pending-resize remote)))
      (when (process-live-p relay) (delete-process relay))
      (when (process-live-p transport) (delete-process transport)))))

(ert-deftest tramp-rpc-mock-test-pty-resize-retries-newest-size-when-busy ()
  "A resize rejected as busy is sent again with the newest size."
  (let* ((vec (tramp-dissect-file-name "/rpc:mock:/"))
         (transport (make-pipe-process :name "pty-resize-busy" :buffer nil :noquery t))
         (relay (make-pipe-process :name "pty-resize-busy-relay" :buffer nil :noquery t))
         (conn (tramp-rpc--make-connection :process transport :vec vec))
         (remote (tramp-rpc--make-remote-process
                  :vec vec :pid 42 :connection conn :kind 'pty))
         (tramp-rpc--server-busy-retry-delay 0)
         sent-sizes callbacks)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--call-async)
                   (lambda (_vec _method params cb _conn)
                     (setq sent-sizes (append sent-sizes
                                              (list (cons (alist-get 'cols params)
                                                          (alist-get 'rows params)))))
                     (setq callbacks (append callbacks (list cb))))))
          (cl-flet ((busy ()
                      (funcall (pop callbacks)
                               `(:error (:code ,tramp-rpc-protocol-error-server-busy
                                         :message "busy"))))
                    (wait-for (n)
                      (with-timeout (5 (ert-fail "busy resize was not sent again"))
                        (while (< (length sent-sizes) n)
                          (accept-process-output nil 0.01)))))
            ;; A rejected size is sent again although nothing newer arrives.
            (tramp-rpc--resize-pty-async relay remote 80 24)
            (busy)
            (wait-for 2)
            (should (equal sent-sizes '((80 . 24) (80 . 24))))
            ;; A newer size arriving before the retry waits for it and
            ;; replaces the rejected one.
            (busy)
            (tramp-rpc--resize-pty-async relay remote 120 40)
            (should (= (length sent-sizes) 2))
            (wait-for 3)
            (should (equal (car (last sent-sizes)) '(120 . 40))))
          (funcall (pop callbacks) '(:result t))
          (should-not (tramp-rpc-remote-process-resize-in-flight remote))
          (should-not (tramp-rpc-remote-process-pending-resize remote)))
      (when (process-live-p relay) (delete-process relay))
      (when (process-live-p transport) (delete-process transport)))))

(ert-deftest tramp-rpc-mock-test-file-truename-isolated-across-proxy-routes ()
  "Two proxy routes to the same endpoint must not share `file-truename' caches."
  (let ((tramp-default-proxies-alist nil)
        (tramp-rpc--file-truename-cache (make-hash-table :test 'equal))
        (f1 "/ssh:hop-a|rpc:user@target:/tmp/link")
        (f2 "/ssh:hop-b|rpc:user@target:/tmp/link")
        calls)
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (vec method _params &optional _conn)
                 (should (equal method "file.truename"))
                 (let ((route (plist-get (tramp-rpc--connection-key vec) :route)))
                   (push route calls)
                   (if (equal route '(("ssh" "" "" "hop-a" "22")))
                       '((path . "/real-a"))
                     '((path . "/real-b")))))))
      (let ((t1 (tramp-rpc-handle-file-truename f1))
            (t2 (tramp-rpc-handle-file-truename f2)))
        (should (string-suffix-p ":/real-a" t1))
        (should (string-suffix-p ":/real-b" t2))
        (should (= (length calls) 2))))))

(ert-deftest tramp-rpc-mock-test-flush-connection-resets-system-info-without-mutating-proxies ()
  "`tramp-flush-connection-properties' clears connection metadata and keeps proxies pure."
  (let* ((tramp-default-proxies-alist nil)
         (vec (make-tramp-file-name :method "rpc" :user "u" :host "target"
                                    :hop "ssh:hop-a|"))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (conn (tramp-rpc--make-connection
                :vec vec
                :system-info '((home . "/old"))
                :watcher-available nil
                :environment (tramp-rpc--make-environment))))
    (puthash (tramp-rpc--connection-key vec) conn tramp-rpc--connections)
    (tramp-flush-connection-properties vec)
    (should-not (tramp-rpc-connection-system-info conn))
    ;; `watcher-available' is a live server capability; do not flip it back to t.
    (should-not (tramp-rpc-connection-watcher-available conn))
    (should-not (tramp-rpc-connection-environment conn))
    (should (> (tramp-rpc-connection-metadata-epoch conn) 0))
    (should-not tramp-default-proxies-alist)))

(ert-deftest tramp-rpc-mock-test-successor-takes-tramp-buffer-from-retired-generation ()
  "A successor started before its predecessor was retired becomes findable.
TRAMP looks a connection's process up by `tramp-buffer-name'; once the
retired generation releases that name, the live successor takes it."
  (let* ((vec (tramp-dissect-file-name "/rpc:user@successor-buffer:/"))
         (name (tramp-buffer-name vec))
         (old-buf (get-buffer-create name))
         ;; Created while the old generation still owned the name.
         (new-buf (generate-new-buffer name))
         (old-proc (make-pipe-process :name "old-gen" :buffer old-buf :noquery t))
         (new-proc (make-pipe-process :name "new-gen" :buffer new-buf :noquery t))
         (old-conn (tramp-rpc--make-connection :vec vec :process old-proc :buffer old-buf))
         (new-conn (tramp-rpc--make-connection :vec vec :process new-proc :buffer new-buf))
         (tramp-rpc--connections (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (tramp-rpc--attach-connection old-conn)
          (tramp-rpc--attach-connection new-conn)
          (puthash (tramp-rpc--connection-key vec) new-conn tramp-rpc--connections)
          (should-not (eq (tramp-get-process vec) new-proc))
          (tramp-rpc--finish-connection-generation-cleanup
           old-proc vec "finished\n" old-conn)
          (should-not (buffer-live-p old-buf))
          (should (eq (tramp-get-process vec) new-proc))
          (should (equal (buffer-name new-buf) name)))
      (dolist (p (list old-proc new-proc))
        (when (process-live-p p) (delete-process p)))
      (dolist (b (list old-buf new-buf))
        (when (buffer-live-p b) (kill-buffer b))))))

(ert-deftest tramp-rpc-mock-test-retired-generation-does-not-kill-successor-stderr ()
  "Cleaning up a retired generation kills its main/stderr buffers without touching a successor."
  (let* ((vec (tramp-dissect-file-name "/rpc:mock:/"))
         (old-main-buf (generate-new-buffer " *tramp-rpc-main-old*"))
         (new-main-buf (generate-new-buffer " *tramp-rpc-main-new*"))
         (old-proc (make-pipe-process :name "old-transport" :buffer old-main-buf :noquery t))
         (new-proc (make-pipe-process :name "new-transport" :buffer new-main-buf :noquery t))
         (old-buf (generate-new-buffer " *tramp-rpc-stderr-old*"))
         (new-buf (generate-new-buffer " *tramp-rpc-stderr-new*"))
         (old-stderr (make-pipe-process :name "old-stderr" :buffer old-buf :noquery t))
         (new-stderr (make-pipe-process :name "new-stderr" :buffer new-buf :noquery t))
         (old-conn (tramp-rpc--make-connection
                    :vec vec :process old-proc :buffer old-main-buf
                    :stderr-buffer old-buf :stderr-process old-stderr))
         (new-conn (tramp-rpc--make-connection
                    :vec vec :process new-proc :buffer new-main-buf
                    :stderr-buffer new-buf :stderr-process new-stderr))
         (tramp-rpc--connections (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (tramp-rpc--attach-connection old-conn)
          (tramp-rpc--attach-connection new-conn)
          (puthash (tramp-rpc--connection-key vec) new-conn tramp-rpc--connections)
          (tramp-rpc--finish-connection-generation-cleanup
           old-proc vec "finished\n" old-conn)
          (should-not (buffer-live-p old-main-buf))
          (should-not (buffer-live-p old-buf))
          (should-not (process-live-p old-stderr))
          (should (buffer-live-p new-main-buf))
          (should (buffer-live-p new-buf))
          (should (process-live-p new-stderr))
          ;; Even if an old stderr-process references a buffer now owned by a
          ;; newer process, killing the old process must preserve the buffer.
          (tramp-rpc--kill-stderr-buffer new-buf old-stderr)
          (should (buffer-live-p new-buf))
          (should (process-live-p new-stderr)))
      (dolist (p (list old-proc new-proc old-stderr new-stderr))
        (when (process-live-p p) (delete-process p)))
      (dolist (b (list old-main-buf new-main-buf old-buf new-buf))
        (when (buffer-live-p b) (kill-buffer b))))))

(defun tramp-rpc-mock-test--start-failing-sudo (vec exit-status stderr probe
                                                     &optional startup-error)
  "Start a server for VEC whose SSH command exits with EXIT-STATUS.
STDERR is written to its stderr buffer.  PROBE is the result returned by
`tramp-rpc--sudo-probe'.  STARTUP-ERROR, default a `remote-file-error',
is signaled by the readiness RPC.  Return (SIGNALED-CONDITION . PROBED)."
  (let ((orig-make-process (symbol-function 'make-process))
        probed proc)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest plist)
                 (let ((stderr-buf (plist-get plist :stderr)))
                   (when (buffer-live-p stderr-buf)
                     (with-current-buffer stderr-buf
                       (insert stderr))))
                 (setq proc (funcall orig-make-process
                                     :name "tramp-rpc-mock-sudo-start"
                                     :buffer (plist-get plist :buffer)
                                     :command (list "sh" "-c"
                                                    (format "exit %d" exit-status))
                                     :connection-type 'pipe
                                     :noquery t))))
              ((symbol-function 'tramp-rpc--call)
               (lambda (&rest _)
                 (while (and proc (process-live-p proc))
                   (accept-process-output proc 0.05))
                 (signal (car (or startup-error '(remote-file-error)))
                         (or (cdr startup-error) '("EOF during startup")))))
              ((symbol-function 'tramp-rpc--sudo-probe)
               (lambda (_v &optional cmd)
                 (setq probed cmd)
                 probe)))
      (unwind-protect
          (cons (condition-case err
                    (progn (tramp-rpc--start-server-process
                            vec "/tmp/tramp-rpc-server" nil)
                           nil)
                  ((error quit) (car err)))
                probed)
        (when (and proc (process-live-p proc))
          (delete-process proc))
        (tramp-rpc--remove-connection vec)))))

(ert-deftest tramp-rpc-mock-test-sudo-non-english-stderr-falls-back-to-probe ()
  "Localized sudo -n stderr falls back to probe only on exit status 1, not SSH 255."
  :tags '(:sudo)
  (let ((vec (tramp-dissect-file-name
              "/rpc:alice@server|sudo:root@server:/root/")))
    ;; Exit status 1 with localized stderr triggers the C-locale probe.
    (should (equal (tramp-rpc-mock-test--start-failing-sudo
                    vec 1 "sudo: Ein Passwort ist notwendig\n"
                    '(:exit-code 1 :stderr "sudo: a password is required"))
                   '(tramp-rpc-sudo-password-required . "/tmp/tramp-rpc-server")))
    ;; Exit status 255 (SSH failure) must NOT trigger the sudo password probe.
    (should (equal (tramp-rpc-mock-test--start-failing-sudo
                    vec 255 "ssh: Could not resolve hostname\n" '(:exit-code 0))
                   '(remote-file-error)))))

(ert-deftest tramp-rpc-mock-test-sudo-start-retries-when-probe-runs-command ()
  "Status 1 from a command sudo can now run is reported as a missing binary.
On a fresh host sudo exits 1 for the absent binary; the probe's unprivileged
connection deploys it, so the caller must ensure the binary and retry."
  :tags '(:sudo)
  (let ((vec (tramp-dissect-file-name
              "/rpc:alice@server|sudo:root@server:/root/")))
    (should (equal (tramp-rpc-mock-test--start-failing-sudo
                    vec 1 "sudo: /tmp/tramp-rpc-server: command not found\n"
                    '(:exit-code 0 :stderr ""))
                   '(tramp-rpc-server-unavailable . "/tmp/tramp-rpc-server")))
    ;; A policy refusal is not retried.
    (should (equal (car (tramp-rpc-mock-test--start-failing-sudo
                         vec 1 "sudo: no\n"
                         '(:exit-code 1 :stderr "alice is not allowed to execute")))
                   'remote-file-error))))

(ert-deftest tramp-rpc-mock-test-sudo-start-quit-is-not-a-password-prompt ()
  "C-g during startup stays a quit although sudo asked for a password."
  :tags '(:sudo)
  (let ((vec (tramp-dissect-file-name
              "/rpc:alice@server|sudo:root@server:/root/")))
    (should (equal (tramp-rpc-mock-test--start-failing-sudo
                    vec 1 "sudo: a password is required\n" '(:exit-code 1)
                    '(quit))
                   '(quit)))))

(ert-deftest tramp-rpc-mock-test-hidden-proxy-route-isolates-file-caches ()
  "Explicit and hidden proxy routes isolate exists, truename, and stat caches."
  (let* ((tramp-cache-data (make-hash-table :test 'equal))
         (tramp-rpc--file-stat-cache (make-hash-table :test 'equal))
         (tramp-rpc--file-truename-cache (make-hash-table :test 'equal))
         (tramp-rpc--dir-completions-cache (make-hash-table :test 'equal))
         (tramp-default-proxies-alist '(("\\`target\\'" nil "/ssh:hop-a:")))
         (hopless "/rpc:user@target:/tmp/x")
         (explicit-a "/ssh:hop-a|rpc:user@target:/tmp/y")
         (explicit-b "/ssh:hop-b|rpc:user@target:/tmp/y")
         stat-calls truename-calls)
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (vec method _params &optional _conn)
                 (let ((route (plist-get (tramp-rpc--connection-key vec) :route)))
                   (pcase method
                     ("file.stat"
                      (push route stat-calls)
                      (if (equal route '(("ssh" "" "" "hop-a" "22")))
                          nil
                        '((type . "file") (nlinks . 1) (uid . 0) (gid . 0)
                          (atime . 0) (mtime . 0) (ctime . 0)
                          (size . 20) (mode . 420) (inode . 2) (dev . 1))))
                     ("file.truename"
                      (push route truename-calls)
                      (if (equal route '(("ssh" "" "" "hop-a" "22")))
                          '((path . "/real-a"))
                        '((path . "/real-b")))))))))
      ;; Route A via hidden proxy: missing, truename /real-a.
      (should-not (tramp-rpc-handle-file-exists-p hopless))
      (should (string-suffix-p ":/real-a" (tramp-rpc-handle-file-truename hopless)))
      ;; Switch hidden proxy to hop-b for the same hopless filename.
      (setq tramp-default-proxies-alist '(("\\`target\\'" nil "/ssh:hop-b:")))
      (should (tramp-rpc-handle-file-exists-p hopless))
      (should (= (file-attribute-size (tramp-rpc-handle-file-attributes hopless)) 20))
      (should (string-suffix-p ":/real-b" (tramp-rpc-handle-file-truename hopless)))
      (should (= (length truename-calls) 2))
      ;; Explicit proxy routes also isolate `file-exists-p'.
      (should-not (tramp-rpc-handle-file-exists-p explicit-a))
      (should (tramp-rpc-handle-file-exists-p explicit-b))
      (should (>= (length stat-calls) 4)))))

(ert-deftest tramp-rpc-mock-test-insert-file-contents-visit-failure-preserves-buffer-state ()
  "Transport disconnect or hook error during VISIT leaves buffer filename and modified state intact."
  ;; 1. Disconnect (`remote-file-error') during read must not complete visit.
  (with-temp-buffer
    (insert "unsaved edits")
    (set-buffer-modified-p t)
    (setq buffer-file-name "/tmp/original-file")
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (_vec method _params &optional _conn)
                 (should (equal method "file.read"))
                 (signal 'remote-file-error '("Connection lost")))))
      (should-error
       (tramp-rpc-handle-insert-file-contents "/rpc:mock:/tmp/remote" t nil nil t)
       :type 'remote-file-error))
    (should (equal buffer-file-name "/tmp/original-file"))
    (should (buffer-modified-p))
    (should (equal (buffer-string) "unsaved edits")))
  ;; 2. Error thrown by `after-insert-file-functions' inside native insert
  ;;    after replacing text in a clean buffer must restore filename AND mark
  ;;    the buffer modified (never clean with different text).
  (with-temp-buffer
    (insert "original text")
    (set-buffer-modified-p nil)
    (setq buffer-file-name "/tmp/original-file")
    (let ((after-insert-file-functions
           (list (lambda (_len) (error "boom in hook")))))
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (_vec method _params &optional _conn)
                   (pcase method
                     ("file.read" `((content . ,(base64-encode-string "remote data" t))
                                    (encoding . "base64")))
                     ("file.stat" '((type . "file") (nlinks . 1) (uid . 0) (gid . 0)
                                    (atime . 0) (mtime . 100) (ctime . 100)
                                    (size . 11) (mode . 420) (inode . 1) (dev . 1)))))))
        (should-error
         (tramp-rpc-handle-insert-file-contents "/rpc:mock:/tmp/remote" t nil nil t))))
    (should (equal buffer-file-name "/tmp/original-file"))
    (should (buffer-modified-p))))

(ert-deftest tramp-rpc-mock-test-copy-directory-literal-tilde-basename ()
  "`tramp-rpc-handle-copy-directory' joins `~root' literally instead of expanding it."
  (let (copied-dst)
    (cl-letf (((symbol-function 'tramp-rpc--call-batch)
               (lambda (_vec requests &optional _conn)
                 (should (= (length requests) 5))
                 '(((type . "directory") (mode . 493))
                   ((type . "directory") (mode . 493))
                   nil
                   nil
                   ((type . "directory") (mode . 493)))))
              ((symbol-function 'tramp-rpc--call)
               (lambda (_vec method params &optional _conn)
                 (should (equal method "file.copy"))
                 (setq copied-dst
                       (tramp-rpc--decode-string (alist-get 'dest params)))
                 '((success . t)))))
      (tramp-rpc-handle-copy-directory "/rpc:mock:/src/~root" "/rpc:mock:/dest/" nil nil nil)
      (should (equal copied-dst "/dest/~root")))))

(ert-deftest tramp-rpc-mock-test-disabled-integration-stays-disabled-on-subsequent-loads ()
  "Manually disabling Magit integration is not undone by later `after-load-functions' runs."
  (let ((tramp-rpc--initialized-integrations nil)
        (tramp-rpc-magit-optimize t)
        (orig-magit-enabled tramp-rpc-magit--magit-enabled)
        (orig-features features))
    (unwind-protect
        (progn
          (setq tramp-rpc-magit--magit-enabled nil)
          (unless (featurep 'magit)
            (push 'magit features))
          (tramp-rpc--after-load-integrations "magit.el")
          (should tramp-rpc-magit--magit-enabled)
          (tramp-rpc-magit-disable)
          (should-not tramp-rpc-magit--magit-enabled)
          ;; Subsequent unrelated file loads must not re-enable Magit.
          (tramp-rpc--after-load-integrations "unrelated.el")
          (should-not tramp-rpc-magit--magit-enabled))
      (setq features orig-features)
      (if orig-magit-enabled
          (tramp-rpc-magit-enable)
        (tramp-rpc-magit-disable)))))

(ert-deftest tramp-rpc-mock-test-call-batch-bounds-pipelined-waves ()
  "`tramp-rpc--call-batch' limits in-flight batch chunks per wave."
  (let* ((vec (tramp-dissect-file-name "/rpc:mock:/"))
         (conn (tramp-rpc--make-connection :vec vec))
         (total (* tramp-rpc--batch-max-entries 70))
         (requests (cl-loop for i below total
                            collect (cons "file.exists" `((path . ,(format "/f%d" i))))))
         (next-id 0)
         wave-sizes
         sent-chunks)
    (cl-letf (((symbol-function 'tramp-rpc--send-requests)
               (lambda (_v batch-reqs passed-conn)
                 (should (eq passed-conn conn))
                 (push (length batch-reqs) wave-sizes)
                 (should (<= (length batch-reqs) tramp-rpc--batch-max-pipelined-chunks))
                 (mapcar (lambda (req)
                           (let ((id (cl-incf next-id)))
                             (push (cons id (alist-get 'requests (cdr req))) sent-chunks)
                             id))
                         batch-reqs)))
              ((symbol-function 'tramp-rpc--receive-responses)
               (lambda (_v ids _timeout passed-conn)
                 (should (eq passed-conn conn))
                 (mapcar (lambda (id)
                           (let ((subreqs (cdr (assq id sent-chunks))))
                             (cons id
                                   (list :result
                                         `((results . ,(vconcat
                                                        (mapcar (lambda (sr)
                                                                  `((result . ,(alist-get 'path (alist-get 'params sr)))))
                                                                subreqs))))))))
                         ids))))
      (let ((results (tramp-rpc--call-batch vec requests conn)))
        (should (= (length results) total))
        (should (equal (car results) "/f0"))
        (should (equal (car (last results)) (format "/f%d" (1- total))))
        (should (equal (nreverse wave-sizes) '(16 16 16 16 6)))))))

(ert-deftest tramp-rpc-mock-test-call-batch-resends-only-busy-chunks ()
  "A wave resends only the chunk the server rejected as busy, in order."
  (let* ((vec (tramp-dissect-file-name "/rpc:mock:/"))
         (conn (tramp-rpc--make-connection :vec vec))
         (total (* tramp-rpc--batch-max-entries 3))
         (requests (cl-loop for i below total
                            collect (cons "file.exists" `((path . ,(format "/f%d" i))))))
         (results-for (lambda (subreqs)
                        `((results . ,(vconcat
                                       (mapcar (lambda (sr)
                                                 `((result . ,(alist-get 'path (alist-get 'params sr)))))
                                               subreqs))))))
         (next-id 0)
         sent-chunks resent)
    (cl-letf (((symbol-function 'tramp-rpc--send-requests)
               (lambda (_v batch-reqs _conn)
                 (mapcar (lambda (req)
                           (let ((id (cl-incf next-id)))
                             (push (cons id (alist-get 'requests (cdr req))) sent-chunks)
                             id))
                         batch-reqs)))
              ((symbol-function 'tramp-rpc--receive-responses)
               (lambda (_v ids _timeout _conn)
                 (mapcar (lambda (id)
                           (cons id
                                 (if (= id 2)
                                     `(:error (:code ,tramp-rpc-protocol-error-server-busy
                                               :message "busy"))
                                   (list :result
                                         (funcall results-for
                                                  (cdr (assq id sent-chunks)))))))
                         ids)))
              ((symbol-function 'tramp-rpc--call)
               (lambda (_v method params &optional passed-conn)
                 (should (equal method "batch"))
                 (should (eq passed-conn conn))
                 (push (alist-get 'requests params) resent)
                 (funcall results-for (alist-get 'requests params)))))
      (let ((results (tramp-rpc--call-batch vec requests conn)))
        (should (equal results (mapcar (lambda (r) (alist-get 'path (cdr r)))
                                       requests)))
        (should (= next-id 3))
        (should (= (length resent) 1))
        (should (equal (alist-get 'path (alist-get 'params (aref (car resent) 0)))
                       (format "/f%d" tramp-rpc--batch-max-entries)))))))

(ert-deftest tramp-rpc-mock-test-call-batch-validates-settings-before-sending ()
  "An invalid timeout fails a pipelined batch before any chunk is sent."
  (let* ((vec (tramp-dissect-file-name "/rpc:mock:/"))
         (conn (tramp-rpc--make-connection :vec vec))
         (requests (cl-loop for i below (1+ tramp-rpc--batch-max-entries)
                            collect (cons "file.exists" `((path . ,(format "/f%d" i))))))
         sent)
    (cl-letf (((symbol-function 'tramp-rpc--send-requests)
               (lambda (&rest _) (setq sent t) '(1 2))))
      (dolist (setting '((tramp-rpc-call-timeout . 0)
                         (tramp-rpc-poll-interval . 0)))
        (let ((tramp-rpc-call-timeout 30)
              (tramp-rpc-poll-interval 0.01))
          (set (car setting) (cdr setting))
          (should-error (tramp-rpc--call-batch vec requests conn))
          (should-not sent))))))

(ert-deftest tramp-rpc-mock-test-hopless-flush-clears-explicit-hop-caches ()
  "Flushing a hopless TRAMP vec also clears explicit multi-hop file caches for that endpoint."
  (let* ((tramp-cache-data (make-hash-table :test 'equal))
         (tramp-rpc--file-exists-cache (make-hash-table :test 'equal))
         (tramp-rpc--file-truename-cache (make-hash-table :test 'equal))
         (tramp-rpc--file-stat-cache (make-hash-table :test 'equal))
         (vec-a (tramp-dissect-file-name "/ssh:hop-a|rpc:user@target:/tmp/x"))
         (vec-b (tramp-dissect-file-name "/ssh:hop-b|rpc:user@target:/tmp/x"))
         (vec-other (tramp-dissect-file-name "/rpc:user@other:/tmp/x"))
         (vec-hopless (tramp-dissect-file-name "/rpc:user@target:/")))
    (tramp-rpc--cache-put tramp-rpc--file-truename-cache
                          (tramp-rpc--file-cache-key vec-a "/ssh:hop-a|rpc:user@target:/tmp/x")
                          "/ssh:hop-a|rpc:user@target:/real-a")
    (tramp-rpc--cache-put tramp-rpc--file-truename-cache
                          (tramp-rpc--file-cache-key vec-b "/ssh:hop-b|rpc:user@target:/tmp/x")
                          "/ssh:hop-b|rpc:user@target:/real-b")
    (tramp-rpc--cache-put tramp-rpc--file-truename-cache
                          (tramp-rpc--file-cache-key vec-other "/rpc:user@other:/tmp/x")
                          "/rpc:user@other:/real-other")
    (tramp-flush-connection-properties vec-hopless)
    (should-not (gethash (tramp-rpc--file-cache-key vec-a "/ssh:hop-a|rpc:user@target:/tmp/x")
                         tramp-rpc--file-truename-cache))
    (should-not (gethash (tramp-rpc--file-cache-key vec-b "/ssh:hop-b|rpc:user@target:/tmp/x")
                         tramp-rpc--file-truename-cache))
    (should (gethash (tramp-rpc--file-cache-key vec-other "/rpc:user@other:/tmp/x")
                     tramp-rpc--file-truename-cache))))

(ert-deftest tramp-rpc-mock-test-magit-and-in-dir-caches-are-route-qualified ()
  "Magit state_file/truename writers and `file-in-directory-p' qualify hidden proxy keys."
  (let* ((tramp-cache-data (make-hash-table :test 'equal))
         (tramp-rpc--file-exists-cache (make-hash-table :test 'equal))
         (tramp-rpc--file-truename-cache (make-hash-table :test 'equal))
         (tramp-rpc--file-stat-cache (make-hash-table :test 'equal))
         (tramp-rpc-magit--process-caches (make-hash-table :test 'equal))
         (tramp-default-proxies-alist '(("\\`target\\'" nil "/ssh:hop-a:")))
         (hopless-dir "/rpc:user@target:/repo/")
         (hopless-file "/rpc:user@target:/repo/a")
         (vec-proxy (tramp-dissect-file-name hopless-dir)))
    ;; Seed state_file and truename under hidden proxy hop-a.
    (tramp-rpc-magit--store-command-results
     vec-proxy hopless-dir
     '(((key . "state_file:/repo/.git/MERGE_HEAD")
        (result . ((exit_code . 0))))) t)
    (tramp-rpc-magit--cache-file-truename vec-proxy "/repo/a" '((path . "/proxy-a/a")))
    ;; Seed file-in-directory-p truename under hidden proxy hop-a.
    (cl-letf (((symbol-function 'tramp-rpc--call-batch)
               (lambda (_vec _reqs &optional _conn)
                 '(((type . "directory") (mode . 493))
                   ((path . "/proxy-a/a"))
                   ((path . "/proxy-a"))))))
      (should (tramp-rpc-handle-file-in-directory-p hopless-file hopless-dir)))
    ;; Confirm hidden-proxy route sees the seeded entries.
    (should (tramp-rpc--cache-get
             tramp-rpc--file-exists-cache
             (tramp-rpc--file-cache-key vec-proxy "/rpc:user@target:/repo/.git/MERGE_HEAD")
             vec-proxy))
    (should (tramp-rpc--cache-get
             tramp-rpc--file-truename-cache
             (tramp-rpc--file-cache-key vec-proxy hopless-file)
             vec-proxy))
    ;; Now remove proxy rule -> direct route must NOT read hidden-proxy cache.
    (setq tramp-default-proxies-alist nil)
    (let ((direct-vec (tramp-dissect-file-name hopless-dir)))
      (should-not (tramp-rpc--cache-get
                   tramp-rpc--file-exists-cache
                   (tramp-rpc--file-cache-key direct-vec "/rpc:user@target:/repo/.git/MERGE_HEAD")
                   direct-vec))
      (should-not (tramp-rpc--cache-get
                   tramp-rpc--file-truename-cache
                   (tramp-rpc--file-cache-key direct-vec hopless-file)
                   direct-vec))
      (should-not (tramp-rpc--cache-get
                   tramp-rpc--file-truename-cache
                   (tramp-rpc--file-cache-key direct-vec hopless-dir)
                   direct-vec)))))

(ert-deftest tramp-rpc-mock-test-sudo-fallback-probes-server-command ()
  "Localized sudo fallback probes the server command directly so command-scoped rules work."
  :tags '(:sudo)
  (let ((vec (tramp-dissect-file-name
              "/rpc:alice@server|sudo:root@server:/root/"))
        seen-args)
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (_v method params &optional _conn)
                 (should (equal method "process.run"))
                 (setq seen-args (alist-get 'args params))
                 (if (equal (aref seen-args (1- (length seen-args)))
                            "/opt/tramp-rpc-server")
                     '((exit_code . 1)
                       (stderr . "sudo: a password is required\n"))
                   '((exit_code . 1)
                     (stderr . "Sorry, user alice is not allowed to execute '/usr/bin/true'\n"))))))
      ;; Probing `true' sees denial, while probing the permitted server command
      ;; sees password-required and prompts properly.
      (should-not (tramp-rpc--sudo-password-required-p vec))
      (should (tramp-rpc--sudo-password-required-p vec "/opt/tramp-rpc-server"))
      (should (equal seen-args ["-n" "-u" "root" "-H" "/opt/tramp-rpc-server"])))))

(ert-deftest tramp-rpc-mock-test-route-path-helpers-preserve-proxies-alist ()
  "Building route-qualified cache paths does not mutate `tramp-default-proxies-alist'."
  :tags '(:cache)
  (let* ((initial-proxies '(("\\`target\\'" "\\`user\\'" "/ssh:hop-a:")))
         (tramp-default-proxies-alist (copy-tree initial-proxies))
         (tramp-rpc--file-truename-cache (make-hash-table :test 'equal))
         (hop-b-file "/ssh:hop-b|rpc:user@target:/repo/a")
         (hop-b-dir "/ssh:hop-b|rpc:user@target:/repo")
         (hopless-file "/rpc:user@target:/repo/a")
         (expected-hop-a-key
          (tramp-rpc--connection-key (tramp-dissect-file-name hopless-file)))
         (vec-hop-b (tramp-dissect-file-name hop-b-file)))
    ;; 1. `tramp-rpc-magit--remote-path' with explicit hop-b must not rewrite
    ;; `tramp-default-proxies-alist' for later hopless lookups.
    (should (equal (tramp-rpc-magit--remote-path vec-hop-b "/repo/a")
                   hop-b-file))
    (should (equal tramp-default-proxies-alist initial-proxies))
    (should (equal (tramp-rpc--connection-key (tramp-dissect-file-name hopless-file))
                   expected-hop-a-key))
    ;; 2. `tramp-rpc-handle-file-in-directory-p' cache write with explicit hop-b
    ;; must likewise preserve `tramp-default-proxies-alist'.
    (cl-letf (((symbol-function 'tramp-rpc--call-batch)
               (lambda (_vec _reqs)
                 '(((type . "directory"))
                   ((path . "/repo/a"))
                   ((path . "/repo"))))))
      (should (tramp-rpc-handle-file-in-directory-p hop-b-file hop-b-dir)))
    (should (equal tramp-default-proxies-alist initial-proxies))
    (should (equal (tramp-rpc--connection-key (tramp-dissect-file-name hopless-file))
                   expected-hop-a-key))))

(ert-deftest tramp-rpc-mock-test-hopless-connection-flush-clears-explicit-hop-magit-ancestors ()
  "Hopless `tramp-flush-connection-properties' clears explicit-hop Magit ancestor caches."
  :tags '(:cache :magit)
  (let* ((tramp-default-proxies-alist nil)
         (tramp-rpc-magit--ancestor-scan-caches (make-hash-table :test 'equal))
         (tramp-rpc-magit--prefetch-directories (make-hash-table :test 'equal))
         (tramp-rpc--file-exists-cache (make-hash-table :test 'equal))
         (tramp-rpc--file-truename-cache (make-hash-table :test 'equal))
         (tramp-rpc--file-stat-cache (make-hash-table :test 'equal))
         (target-dir "/ssh:hop-b|rpc:user@target:/repo/")
         (target-git "/ssh:hop-b|rpc:user@target:/repo/.git")
         (other-dir "/ssh:hop-b|rpc:user@other:/repo/")
         (other-git "/ssh:hop-b|rpc:user@other:/repo/.git")
         (target-key (tramp-rpc-magit--ancestor-scan-cache-key target-dir))
         (other-key (tramp-rpc-magit--ancestor-scan-cache-key other-dir)))
    (puthash target-key (cons (float-time) '((".git" . "/repo")))
             tramp-rpc-magit--ancestor-scan-caches)
    (puthash other-key (cons (float-time) '((".git" . "/repo")))
             tramp-rpc-magit--ancestor-scan-caches)
    (puthash (directory-file-name target-dir) (float-time)
             tramp-rpc-magit--prefetch-directories)
    (puthash (directory-file-name other-dir) (float-time)
             tramp-rpc-magit--prefetch-directories)
    ;; Precondition: both explicit-hop entries are live.
    (should (eq t (tramp-rpc-magit--file-exists-p target-git)))
    (should (eq t (tramp-rpc-magit--file-exists-p other-git)))
    ;; Hopless connection flush for user@target must clear explicit-hop target
    ;; entries while leaving other host's entries intact.
    (tramp-flush-connection-properties
     (tramp-dissect-file-name "/rpc:user@target:/"))
    (should-not (gethash target-key tramp-rpc-magit--ancestor-scan-caches))
    (should-not (gethash (directory-file-name target-dir)
                         tramp-rpc-magit--prefetch-directories))
    (should (eq 'not-cached (tramp-rpc-magit--file-exists-p target-git)))
    (should (gethash other-key tramp-rpc-magit--ancestor-scan-caches))
    (should (gethash (directory-file-name other-dir)
                     tramp-rpc-magit--prefetch-directories))
    (should (eq t (tramp-rpc-magit--file-exists-p other-git)))))

(ert-deftest tramp-rpc-mock-test-cross-route-copy-preserves-destination-proxy ()
  "Cross-route copies never hijack the destination proxy or mutate proxies alist."
  :tags '(:cache :multi-hop)
  (let* ((hop-a-route '(("ssh" "" "" "hop-a" "22")))
         (hop-b-route '(("ssh" "" "" "hop-b" "22")))
         (run-copy
          (lambda (initial-proxies copy-fn src dst expected-dest-route)
            (let ((tramp-default-proxies-alist (copy-tree initial-proxies))
                  (tramp-show-ad-hoc-proxies nil)
                  (remote-file-name-inhibit-cache t)
                  calls)
              (cl-letf (((symbol-function 'tramp-rpc--call)
                         (lambda (vec method params &optional _conn)
                           (let ((route (plist-get (tramp-rpc--connection-key vec) :route))
                                 (path (tramp-rpc--decode-string (alist-get 'path params))))
                             (push (list route method path) calls)
                             (pcase method
                               ("file.stat"
                                (if (equal path "/src")
                                    '((type . "file") (nlinks . 1) (uid . 0) (gid . 0)
                                      (atime . 100) (mtime . 100) (ctime . 100)
                                      (size . 5) (mode . #o644) (inode . 1) (dev . 1))
                                  nil))
                               ("file.access"
                                '((errno . 2) (message . "No such file or directory")))
                               ("file.truename"
                                `((path . ,(or path "/src"))))
                               ("file.read"
                                `((content . ,(msgpack-bin-make "hello"))
                                  (size . 5)))
                               ("file.write"
                                '((written . 5)))
                               (_ nil))))))
                (funcall copy-fn src dst t))
              (should (equal tramp-default-proxies-alist initial-proxies))
              (should-not (cl-some (lambda (c) (equal (nth 1 c) "file.copy")) calls))
              (should (cl-some (lambda (c)
                                 (and (equal (nth 0 c) hop-b-route)
                                      (equal (nth 1 c) "file.read")))
                               calls))
              (should (cl-some (lambda (c)
                                 (and (equal (nth 0 c) expected-dest-route)
                                      (equal (nth 1 c) "file.write")))
                               calls))))))
    ;; 1. Direct handler call: explicit hop-b source -> hopless hop-a destination.
    (funcall run-copy
             '(("\\`target\\'" "\\`user\\'" "/ssh:hop-a:"))
             #'tramp-rpc-handle-copy-file
             "/ssh:hop-b|rpc:user@target:/src"
             "/rpc:user@target:/dst"
             hop-a-route)
    ;; 2. Public `copy-file': explicit hop-b source -> hopless hop-a destination.
    (funcall run-copy
             '(("\\`target\\'" "\\`user\\'" "/ssh:hop-a:"))
             #'copy-file
             "/ssh:hop-b|rpc:user@target:/src"
             "/rpc:user@target:/dst"
             hop-a-route)
    ;; 3. Public `copy-file': two distinct explicit hops with default settings.
    (funcall run-copy
             nil
             #'copy-file
             "/ssh:hop-b|rpc:user@target:/src"
             "/ssh:hop-a|rpc:user@target:/dst"
             hop-a-route)
    ;; 4. Public `copy-file': explicit hop-b source -> direct hopless destination.
    (funcall run-copy
             nil
             #'copy-file
             "/ssh:hop-b|rpc:user@target:/src"
             "/rpc:user@target:/dst"
             nil)))

(ert-deftest tramp-rpc-mock-test-hopless-flush-clears-magit-ancestors-under-cyclic-proxy ()
  "All-route Magit ancestor flush succeeds even when a cyclic proxy rule is installed."
  :tags '(:cache :magit)
  (let* ((tramp-default-proxies-alist nil)
         (tramp-rpc-magit--ancestor-scan-caches (make-hash-table :test 'equal))
         (tramp-rpc-magit--prefetch-directories (make-hash-table :test 'equal))
         (tramp-rpc--file-exists-cache (make-hash-table :test 'equal))
         (tramp-rpc--file-truename-cache (make-hash-table :test 'equal))
         (tramp-rpc--file-stat-cache (make-hash-table :test 'equal))
         (target-dir "/ssh:hop-b|rpc:user@target:/repo/")
         (target-key (tramp-rpc-magit--ancestor-scan-cache-key target-dir)))
    (puthash target-key (cons (float-time) '((".git" . "/repo")))
             tramp-rpc-magit--ancestor-scan-caches)
    (puthash (directory-file-name target-dir) (float-time)
             tramp-rpc-magit--prefetch-directories)
    ;; Install a cyclic hidden proxy rule for `target' before flushing.
    (let ((tramp-default-proxies-alist
           '(("\\`target\\'" "\\`user\\'" "/ssh:user@target:"))))
      (tramp-flush-connection-properties
       (tramp-dissect-file-name "/rpc:user@target:/")))
    (should-not (gethash target-key tramp-rpc-magit--ancestor-scan-caches))
    (should-not (gethash (directory-file-name target-dir)
                         tramp-rpc-magit--prefetch-directories))))

(ert-deftest tramp-rpc-mock-test-cross-route-copy-preserves-native-tramp-hops ()
  "Native TRAMP `tramp-compute-multi-hops' preserves jump hosts during RPC copies."
  :tags '(:multi-hop)
  (let ((tramp-default-proxies-alist nil)
        (tramp-show-ad-hoc-proxies nil)
        (remote-file-name-inhibit-cache t))
    ;; 1. Native `ssh' and `scpx' explicit jump hosts resolve full hop chains
    ;; even while `tramp-rpc--inhibit-add-hops' is active, including when a
    ;; conflicting rule sits ahead of the requested hop, without leaking
    ;; entries into `tramp-default-proxies-alist'.
    (let ((tramp-rpc--inhibit-add-hops t))
      (dolist (spec '(("/ssh:gateway|ssh:user@native-target:/dst"
                       ("gateway" "native-target"))
                      ("/ssh:gateway|scpx:user@target:/tmp/server"
                       ("gateway" "target"))))
        (let ((hops (tramp-compute-multi-hops
                     (tramp-dissect-file-name (car spec)))))
          (should (equal (mapcar #'tramp-file-name-host hops) (cadr spec))))
        (should-not tramp-default-proxies-alist)))
    ;; 2. Public `copy-file' and direct `tramp-rpc-handle-copy-file' from RPC
    ;; to multi-hop native `ssh' keep `gateway -> native-target' intact, even
    ;; when `other-gateway' precedes `gateway' in `tramp-default-proxies-alist'.
    (let ((conflicting-proxies nil))
      (let ((tramp-default-proxies-alist nil)
            (tramp-show-ad-hoc-proxies nil))
        (tramp-add-hops
         (tramp-dissect-file-name "/ssh:gateway|ssh:user@native-target:/dst"))
        (tramp-add-hops
         (tramp-dissect-file-name "/ssh:other-gateway|ssh:user@native-target:/dst"))
        (setq conflicting-proxies (copy-tree tramp-default-proxies-alist)))
      (dolist (initial-proxies (list nil conflicting-proxies))
        (dolist (copy-fn (list #'copy-file #'tramp-rpc-handle-copy-file))
          (let ((tramp-default-proxies-alist (copy-tree initial-proxies))
                (orig-sh (symbol-function 'tramp-sh-file-name-handler))
                native-hops)
            (cl-letf (((symbol-function 'tramp-sh-file-name-handler)
                       (lambda (op &rest args)
                         (pcase op
                           ('file-directory-p nil)
                           ('file-exists-p nil)
                           ('write-region
                            (let ((vec (tramp-dissect-file-name (nth 2 args))))
                              (setq native-hops
                                    (mapcar #'tramp-file-name-host
                                            (tramp-compute-multi-hops vec))))
                            nil)
                           (_ (apply orig-sh op args)))))
                      ((symbol-function 'tramp-rpc--call)
                       (lambda (_vec method params &optional _conn)
                         (let ((path (tramp-rpc--decode-string (alist-get 'path params))))
                           (pcase method
                             ("file.stat"
                              '((type . "file") (nlinks . 1) (uid . 0) (gid . 0)
                                (atime . 100) (mtime . 100) (ctime . 100)
                                (size . 5) (mode . #o644) (inode . 1) (dev . 1)))
                             ("file.truename" `((path . ,(or path "/src"))))
                             ("file.read"
                              `((content . ,(msgpack-bin-make "hello")) (size . 5)))
                             (_ nil))))))
              (funcall copy-fn
                       "/rpc:user@rpc-source:/src"
                       "/ssh:gateway|ssh:user@native-target:/dst"
                       t))
            (should (equal native-hops '("gateway" "native-target")))
            (should (equal tramp-default-proxies-alist initial-proxies))))))
    ;; 3. A live direct native session (and cached `~' / file properties) for
    ;; `/ssh:user@native-target:' must not hijack
    ;; `/ssh:gateway|ssh:user@native-target:/dst' or `~/dst'.
    (dolist (dest-path '("/ssh:gateway|ssh:user@native-target:/dst"
                         "/ssh:gateway|ssh:user@native-target:~/dst"))
      (dolist (copy-fn (list #'copy-file #'tramp-rpc-handle-copy-file))
        (let* ((tramp-default-proxies-alist nil)
               (tramp-show-ad-hoc-proxies nil)
               (remote-file-name-inhibit-cache nil)
               (direct-vec (tramp-dissect-file-name "/ssh:user@native-target:/dst"))
               (pipe (make-pipe-process
                      :name (tramp-get-connection-name direct-vec)
                      :buffer (tramp-get-connection-buffer direct-vec)
                      :noquery t))
               (orig-compute (symbol-function 'tramp-compute-multi-hops))
               sent-to-direct computed-hops)
          (tramp-set-connection-property pipe "last-cmd-time" (current-time))
          (tramp-set-connection-property direct-vec "~" "/stale-direct-home")
          (tramp-set-file-property direct-vec "/dst" "file-directory-p" t)
          (unwind-protect
              (cl-letf (((symbol-function 'tramp-send-string)
                         (lambda (_vec str)
                           (push str sent-to-direct)
                           (throw 'native-route-stop 'sent-direct)))
                        ((symbol-function 'tramp-compute-multi-hops)
                         (lambda (vec)
                           (let ((hops (funcall orig-compute vec)))
                             (when (and (equal (tramp-file-name-method vec) "ssh")
                                        (equal (tramp-file-name-host vec) "native-target"))
                               (setq computed-hops
                                     (mapcar #'tramp-file-name-host hops))
                               (throw 'native-route-stop 'computed-hops))
                             hops)))
                        ((symbol-function 'tramp-rpc--call)
                         (lambda (_vec method params &optional _conn)
                           (let ((path (tramp-rpc--decode-string (alist-get 'path params))))
                             (pcase method
                               ("file.stat"
                                '((type . "file") (nlinks . 1) (uid . 0) (gid . 0)
                                  (atime . 100) (mtime . 100) (ctime . 100)
                                  (size . 5) (mode . #o644) (inode . 1) (dev . 1)))
                               ("file.truename" `((path . ,(or path "/src"))))
                               ("file.read"
                                `((content . ,(msgpack-bin-make "hello")) (size . 5)))
                               (_ nil))))))
                (should (eq (catch 'native-route-stop
                              (funcall copy-fn
                                       "/rpc:user@rpc-source:/src"
                                       dest-path
                                       t))
                            'computed-hops))
                ;; Check before the cleanup below deletes a surviving pipe.
                (should-not (process-live-p pipe)))
            (when (process-live-p pipe) (delete-process pipe))
            (when-let* ((buf (get-buffer (tramp-buffer-name direct-vec))))
              (kill-buffer buf))
            (tramp-flush-connection-properties direct-vec)
            (tramp-flush-directory-properties direct-vec "/"))
          (should-not sent-to-direct)
          (should (equal computed-hops '("gateway" "native-target")))
          (should-not tramp-default-proxies-alist))))
    ;; 4. Repeated preserved copies reuse the live `gateway' session even with
    ;; empty global `tramp-default-proxies-alist', whereas a subsequent hopless
    ;; copy (or cached file predicate) tears down that `gateway' session and
    ;; flushes its caches before computing a direct route.
    (let* ((tramp-default-proxies-alist nil)
           (tramp-show-ad-hoc-proxies nil)
           (remote-file-name-inhibit-cache nil)
           (gw-vec (tramp-dissect-file-name "/ssh:user@native-target:/dst"))
           (orig-compute (symbol-function 'tramp-compute-multi-hops))
           (gw-pipe nil)
           (compute-log nil)
           (sent-log nil))
      (unwind-protect
          (cl-letf (((symbol-function 'tramp-compute-multi-hops)
                     (lambda (vec)
                       (let ((hops (funcall orig-compute vec)))
                         (when (and (equal (tramp-file-name-method vec) "ssh")
                                    (equal (tramp-file-name-host vec) "native-target"))
                           (push (mapcar #'tramp-file-name-host hops) compute-log))
                         hops)))
                    ((symbol-function 'tramp-start-process)
                     (lambda (vec name buffer &rest _args)
                       (let ((p (make-pipe-process :name name :buffer buffer :noquery t)))
                         (process-put p 'tramp-vector vec)
                         (tramp-set-connection-property p "last-cmd-time" (current-time))
                         (setq gw-pipe p)
                         (throw 'native-opened p))))
                    ((symbol-function 'tramp-send-string)
                     (lambda (_vec str)
                       (push str sent-log)
                       (throw 'native-reused 'reused)))
                    ((symbol-function 'tramp-rpc--call)
                     (lambda (_vec method params &optional _conn)
                       (let ((path (tramp-rpc--decode-string (alist-get 'path params))))
                         (pcase method
                           ("file.stat"
                            '((type . "file") (nlinks . 1) (uid . 0) (gid . 0)
                              (atime . 100) (mtime . 100) (ctime . 100)
                              (size . 5) (mode . #o644) (inode . 1) (dev . 1)))
                           ("file.truename" `((path . ,(or path "/src"))))
                           ("file.read"
                            `((content . ,(msgpack-bin-make "hello")) (size . 5)))
                           (_ nil))))))
            ;; First copy opens a `gateway -> native-target' session.
            (let ((opened (catch 'native-opened
                            (copy-file "/rpc:user@rpc-source:/src"
                                       "/ssh:gateway|ssh:user@native-target:/dst1"
                                       t))))
              (should (processp opened))
              (should (process-live-p opened))
              (should (equal compute-log '(("gateway" "native-target"))))
              (should-not tramp-default-proxies-alist)
              ;; Seed a cached file property on the live `gateway' session.
              (tramp-set-file-property gw-vec "/dst3" "file-directory-p" t)
              ;; Second preserved copy on the same `gateway' route reuses `opened'.
              (setq compute-log nil sent-log nil)
              (should (eq (catch 'native-reused
                            (copy-file "/rpc:user@rpc-source:/src"
                                       "/ssh:gateway|ssh:user@native-target:/dst2"
                                       t))
                          'reused))
              (should (process-live-p opened))
              (should-not compute-log)
              (should sent-log)
              ;; Third (hopless) copy must NOT reuse the `gateway' session or its
              ;; cached `file-directory-p' for `/dst3'; it cleans up `opened' and
              ;; computes a direct route.
              (setq compute-log nil sent-log nil)
              (let ((reopened (catch 'native-opened
                                (copy-file "/rpc:user@rpc-source:/src"
                                           "/ssh:user@native-target:/dst3"
                                           t))))
                (should (processp reopened))
                (should-not (eq reopened opened))
                (should-not (process-live-p opened))
                (should-not sent-log)
                (should (equal compute-log '(("native-target")))))))
        (when (process-live-p gw-pipe) (delete-process gw-pipe))
        (when-let* ((buf (get-buffer (tramp-buffer-name gw-vec))))
          (kill-buffer buf))
        (tramp-flush-connection-properties gw-vec)
        (tramp-flush-directory-properties gw-vec "/")))
    ;; 5. A broad `gateway' rule ahead of a buried exact `other-gateway' rule
    ;; preserves a live session recorded on the `gateway' route instead of
    ;; tearing it down.  An untracked session (for example, one opened before
    ;; TRAMP-RPC loaded) is never inferred to match the current rules: it may
    ;; be a direct session, so the copy reopens the requested route.
    (dolist (case '((tracked . reused) (untracked . recomputed)))
     (dolist (copy-fn (list #'copy-file #'tramp-rpc-handle-copy-file))
      (let* ((initial-proxies
              (list (list "native-target" nil "/ssh:gateway:")
                    (list (rx bol "native-target" eol)
                          (rx bol "user" eol)
                          "/ssh:other-gateway:")))
             (tramp-default-proxies-alist (copy-tree initial-proxies))
             (tramp-show-ad-hoc-proxies nil)
             (gw-vec (tramp-dissect-file-name "/ssh:user@native-target:/dst"))
             (pipe (make-pipe-process
                    :name (tramp-get-connection-name gw-vec)
                    :buffer (tramp-get-connection-buffer gw-vec)
                    :noquery t))
             (orig-compute (symbol-function 'tramp-compute-multi-hops))
             (recomputed nil)
             (still-live nil))
        (tramp-set-connection-property pipe "last-cmd-time" (current-time))
        (when (eq (car case) 'tracked)
          (process-put pipe 'tramp-rpc-native-route
                       (mapcar #'tramp-file-name-unify
                               (list (tramp-dissect-file-name "/ssh:gateway:")
                                     gw-vec))))
        (unwind-protect
            (cl-letf (((symbol-function 'tramp-send-string)
                       (lambda (_vec _str)
                         (throw 'broad-rule-stop 'reused)))
                      ((symbol-function 'tramp-compute-multi-hops)
                       (lambda (vec)
                         (when (and (equal (tramp-file-name-method vec) "ssh")
                                    (equal (tramp-file-name-host vec) "native-target"))
                           (setq recomputed t)
                           (throw 'broad-rule-stop 'recomputed))
                         (funcall orig-compute vec)))
                      ((symbol-function 'tramp-rpc--call)
                       (lambda (_vec method params &optional _conn)
                         (let ((path (tramp-rpc--decode-string (alist-get 'path params))))
                           (pcase method
                             ("file.stat"
                              '((type . "file") (nlinks . 1) (uid . 0) (gid . 0)
                                (atime . 100) (mtime . 100) (ctime . 100)
                                (size . 5) (mode . #o644) (inode . 1) (dev . 1)))
                             ("file.truename" `((path . ,(or path "/src"))))
                             ("file.read"
                              `((content . ,(msgpack-bin-make "hello")) (size . 5)))
                             (_ nil))))))
              (should (eq (catch 'broad-rule-stop
                            (funcall copy-fn
                                     "/rpc:user@rpc-source:/src"
                                     "/ssh:gateway|ssh:user@native-target:/dst"
                                     t))
                          (cdr case)))
              (setq still-live (and (process-live-p pipe) t)))
          (when (process-live-p pipe) (delete-process pipe))
          (when-let* ((buf (get-buffer (tramp-buffer-name gw-vec))))
            (kill-buffer buf))
          (tramp-flush-connection-properties gw-vec))
        (should (eq still-live (eq (car case) 'tracked)))
        (should (eq recomputed (eq (car case) 'untracked)))
        (should (equal tramp-default-proxies-alist initial-proxies)))))
    ;; 6. Copying from multi-hop native `ssh' to direct hopless `rpc' on the
    ;; same user@target preserves `gateway' for ssh without redirecting rpc.
    (let ((orig-sh (symbol-function 'tramp-sh-file-name-handler))
          native-hops
          ;; Sentinel: stays `unwritten' unless `file.write' runs.
          (rpc-write-route 'unwritten))
      (cl-letf (((symbol-function 'tramp-sh-file-name-handler)
                 (lambda (op &rest args)
                   (pcase op
                     ('file-directory-p nil)
                     ('file-symlink-p nil)
                     ('file-truename (car args))
                     ('file-attributes
                      (list nil 1 0 0 '(0 0) '(0 0) '(0 0) 5 "-rw-r--r--" t 1 1))
                     ('insert-file-contents
                      (let ((vec (tramp-dissect-file-name (car args))))
                        (setq native-hops
                              (mapcar #'tramp-file-name-host
                                      (tramp-compute-multi-hops vec))))
                      (insert "hello")
                      (list (car args) 5))
                     (_ (apply orig-sh op args)))))
                ((symbol-function 'tramp-rpc--call)
                 (lambda (vec method _params &optional _conn)
                   (pcase method
                     ("file.stat" nil)
                     ("file.access"
                      '((errno . 2) (message . "No such file or directory")))
                     ("file.write"
                      (setq rpc-write-route
                            (plist-get (tramp-rpc--connection-key vec) :route))
                      '((written . 5)))
                     (_ nil)))))
        (copy-file "/ssh:gateway|ssh:user@target:/src"
                   "/rpc:user@target:/dst"
                   t))
      (should (equal native-hops '("gateway" "target")))
      (should-not rpc-write-route)
      (should-not tramp-default-proxies-alist))))

(ert-deftest tramp-rpc-mock-test-native-route-tracking-edge-cases ()
  "Regression tests for native route tracking across cache, lifecycle, and cycles."
  :tags '(:multi-hop :cache)
  (let ((rpc-stub
         (lambda (_vec method params &optional _conn)
           (let ((path (tramp-rpc--decode-string (alist-get 'path params))))
             (pcase method
               ("file.stat"
                '((type . "file") (nlinks . 1) (uid . 0) (gid . 0)
                  (atime . 100) (mtime . 100) (ctime . 100)
                  (size . 5) (mode . #o644) (inode . 1) (dev . 1)))
               ("file.truename" `((path . ,(or path "/src"))))
               ("file.read"
                `((content . ,(msgpack-bin-make "hello")) (size . 5)))
               (_ nil))))))
    ;; 1. A fresh preserved copy with empty or `tramp-connection-properties'-only
    ;; cache tables must not call `tramp-cleanup-connection' or wipe `recentf-list'.
    (dolist (copy-fn (list #'copy-file #'tramp-rpc-handle-copy-file))
      (let* ((tramp-default-proxies-alist nil)
             (tramp-show-ad-hoc-proxies nil)
             (tramp-connection-properties
              '(("/ssh:user@native-fresh:" "remote-shell" "/bin/sh")))
             (tramp-cleanup-connection-hook tramp-cleanup-connection-hook)
             (fresh-vec (tramp-dissect-file-name "/ssh:user@native-fresh:/dst"))
             (recentf-entries '("/ssh:user@native-fresh:/notes.org" "/tmp/local.txt"))
             (cleanup-count 0)
             (orig-cleanup (symbol-function 'tramp-cleanup-connection)))
        (add-hook 'tramp-cleanup-connection-hook
                  (lambda (_vec) (setq recentf-entries nil)))
        (tramp-flush-connection-properties fresh-vec)
        (tramp-flush-directory-properties fresh-vec "/")
        (unwind-protect
            (cl-letf (((symbol-function 'tramp-cleanup-connection)
                       (lambda (&rest args)
                         (setq cleanup-count (1+ cleanup-count))
                         (apply orig-cleanup args)))
                      ((symbol-function 'tramp-start-process)
                       (lambda (&rest _args) (throw 'fresh-stop 'connecting)))
                      ((symbol-function 'tramp-rpc--call) rpc-stub))
              (should (eq (catch 'fresh-stop
                            (funcall copy-fn
                                     "/rpc:user@rpc-source:/src"
                                     "/ssh:gateway|ssh:user@native-fresh:/dst"
                                     t))
                          'connecting)))
          (tramp-flush-connection-properties fresh-vec)
          (tramp-flush-directory-properties fresh-vec "/")
          (remhash (tramp-file-name-unify fresh-vec)
                   tramp-rpc--tracked-native-routes))
        (should (= cleanup-count 0))
        (should (equal recentf-entries
                       '("/ssh:user@native-fresh:/notes.org" "/tmp/local.txt")))))

    ;; 2. Opening a direct session, registering an ad-hoc `gateway' rule via
    ;; `expand-file-name' (without closing the direct session), then running a
    ;; preserved copy must tear down the direct session and connect via `gateway'.
    (dolist (copy-fn (list #'copy-file #'tramp-rpc-handle-copy-file))
      (let* ((tramp-default-proxies-alist nil)
             (tramp-show-ad-hoc-proxies nil)
             (direct-vec (tramp-dissect-file-name "/ssh:user@native-direct:/dst"))
             (orig-compute (symbol-function 'tramp-compute-multi-hops))
             (direct-pipe nil)
             (sent-to-direct nil)
             (computed-hops nil))
        (unwind-protect
            (cl-letf (((symbol-function 'tramp-compute-multi-hops)
                       (lambda (vec)
                         (let ((hops (funcall orig-compute vec)))
                           (when (and (equal (tramp-file-name-method vec) "ssh")
                                      (equal (tramp-file-name-host vec) "native-direct"))
                             (setq computed-hops
                                   (mapcar #'tramp-file-name-host hops)))
                           hops)))
                      ((symbol-function 'tramp-start-process)
                       (lambda (vec name buffer &rest _args)
                         (let ((p (make-pipe-process :name name :buffer buffer :noquery t)))
                           (process-put p 'tramp-vector vec)
                           (tramp-set-connection-property p "last-cmd-time" (current-time))
                           (throw 'open-step p))))
                      ((symbol-function 'tramp-send-string)
                       (lambda (_vec str)
                         (push str sent-to-direct)
                         (throw 'copy-step 'sent-direct)))
                      ((symbol-function 'tramp-rpc--call) rpc-stub))
              ;; Step A: Open direct session through `tramp-maybe-open-connection'.
              (setq direct-pipe
                    (catch 'open-step
                      (tramp-maybe-open-connection direct-vec)))
              (should (processp direct-pipe))
              (should (process-live-p direct-pipe))
              (should (equal computed-hops '("native-direct")))
              ;; Step B: Native `expand-file-name' registers `gateway' without
              ;; closing `direct-pipe'.
              (expand-file-name "/ssh:gateway|ssh:user@native-direct:/dst")
              (should tramp-default-proxies-alist)
              (should (process-live-p direct-pipe))
              ;; Step C: Preserved copy must tear down `direct-pipe' and open `gateway'.
              (setq computed-hops nil)
              (let ((gw-pipe
                     (catch 'open-step
                       (catch 'copy-step
                         (funcall copy-fn
                                  "/rpc:user@rpc-source:/src"
                                  "/ssh:gateway|ssh:user@native-direct:/dst"
                                  t)))))
                (should (processp gw-pipe))
                (should-not (eq gw-pipe direct-pipe))
                (should-not (process-live-p direct-pipe))
                (should-not sent-to-direct)
                (should (equal computed-hops '("gateway" "native-direct")))
                (when (process-live-p gw-pipe) (delete-process gw-pipe))))
          (when (process-live-p direct-pipe) (delete-process direct-pipe))
          (when-let* ((buf (get-buffer (tramp-buffer-name direct-vec))))
            (kill-buffer buf))
          (tramp-flush-connection-properties direct-vec)
          (tramp-flush-directory-properties direct-vec "/")
          (remhash (tramp-file-name-unify direct-vec)
                   tramp-rpc--tracked-native-routes))))

    ;; 3, 4, 5. Full completed RPC-to-native copies preserve the live `gateway'
    ;; session past post-copy cache invalidation; hopless `file-user-uid' and
    ;; `exec-path' tear it down instead of returning jump-host connection cache;
    ;; cyclic proxy rules tear it down and signal a cycle error on `process-file'.
    (dolist (copy-fn (list #'copy-file #'tramp-rpc-handle-copy-file))
      (let* ((tramp-default-proxies-alist nil)
             (tramp-show-ad-hoc-proxies nil)
             (remote-file-name-inhibit-cache nil)
             (base-vec (tramp-dissect-file-name "/ssh:user@native-full:/dst"))
             (orig-compute (symbol-function 'tramp-compute-multi-hops))
             (active-pipe nil)
             (compute-log nil)
             (write-procs nil))
        (unwind-protect
            (cl-letf (((symbol-function 'tramp-compute-multi-hops)
                       (lambda (vec)
                         (let ((hops (funcall orig-compute vec)))
                           (when (and (equal (tramp-file-name-method vec) "ssh")
                                      (equal (tramp-file-name-host vec) "native-full"))
                             (push (mapcar #'tramp-file-name-host hops) compute-log))
                           hops)))
                      ((symbol-function 'tramp-start-process)
                       (lambda (vec name buffer &rest _args)
                         (let ((p (make-pipe-process :name name :buffer buffer :noquery t)))
                           (process-put p 'tramp-vector vec)
                           (tramp-set-connection-property p "last-cmd-time" (current-time))
                           (setq active-pipe p)
                           p)))
                      ((symbol-function 'tramp-barf-if-no-shell-prompt) #'ignore)
                      ((symbol-function 'tramp-send-string) #'ignore)
                      ((symbol-function 'tramp-process-actions) #'ignore)
                      ((symbol-function 'tramp-open-connection-setup-interactive-shell) #'ignore)
                      ((symbol-function 'tramp-sh-handle-file-directory-p)
                       (lambda (_filename) nil))
                      ((symbol-function 'tramp-sh-handle-file-exists-p)
                       (lambda (_filename) nil))
                      ((symbol-function 'tramp-sh-handle-write-region)
                       (lambda (_start _end filename &rest _args)
                         (with-parsed-tramp-file-name filename v
                           (tramp-maybe-open-connection v)
                           (push (tramp-get-connection-process v) write-procs))
                         nil))
                      ((symbol-function 'tramp-rpc--call) rpc-stub))
              ;; Complete two full copies (including post-copy invalidation).
              (funcall copy-fn
                       "/rpc:user@rpc-source:/src"
                       "/ssh:gateway|ssh:user@native-full:/dst"
                       t)
              (let ((first-pipe active-pipe))
                (should (processp first-pipe))
                (should (process-live-p first-pipe))
                (should (equal compute-log '(("gateway" "native-full"))))
                (should-not tramp-default-proxies-alist)
                ;; Second completed copy reuses `first-pipe' without reconnecting.
                (setq compute-log nil)
                (funcall copy-fn
                         "/rpc:user@rpc-source:/src"
                         "/ssh:gateway|ssh:user@native-full:/dst"
                         t)
                (should (eq active-pipe first-pipe))
                (should (process-live-p first-pipe))
                (should-not compute-log)
                (should (equal write-procs (list first-pipe first-pipe)))

                ;; Hopless `file-user-uid' must not return jump-host cached uid.
                (tramp-set-connection-property base-vec "uid-integer" 9999)
                (cl-letf (((symbol-function 'tramp-sh-handle-get-remote-uid)
                           (lambda (vec _id-format)
                             (tramp-maybe-open-connection vec)
                             1000)))
                  (let ((default-directory "/ssh:user@native-full:/"))
                    (should (= (file-user-uid) 1000))))
                (should-not (process-live-p first-pipe))
                (should (equal compute-log '(("native-full"))))

                ;; Re-establish live `gateway' session, then test hopless `exec-path'.
                (setq compute-log nil)
                (funcall copy-fn
                         "/rpc:user@rpc-source:/src"
                         "/ssh:gateway|ssh:user@native-full:/dst"
                         t)
                (let ((gw-pipe-2 active-pipe))
                  (should (process-live-p gw-pipe-2))
                  (tramp-set-connection-property gw-pipe-2 "remote-path" '("/gw-bin"))
                  (setq compute-log nil)
                  (let ((tramp-remote-path '(tramp-default-remote-path)))
                    (cl-letf (((symbol-function 'tramp-send-command-and-read)
                               (lambda (vec _cmd &rest _args)
                                 (tramp-maybe-open-connection vec)
                                 "/direct-bin"))
                              ((symbol-function 'tramp-bundle-read-file-names)
                               ;; Newer Tramp passes an optional EXPAND
                               ;; argument and uses the returned names.
                               (lambda (vec files &rest _)
                                 (dolist (f files)
                                   (tramp-set-file-property
                                    vec f "file-directory-p" t))
                                 files)))
                      (let* ((default-directory "/ssh:user@native-full:/")
                             (result (exec-path)))
                        (should-not (member "/gw-bin" result))
                        (should (member "/direct-bin" result)))))
                  (should-not (process-live-p gw-pipe-2))
                  (should (equal compute-log '(("native-full")))))

                ;; Re-establish live `gateway' session, then install a cyclic
                ;; proxy rule: hopless `process-file' must tear down the session
                ;; and hit `tramp-compute-multi-hops' cycle rejection.
                (setq compute-log nil)
                (funcall copy-fn
                         "/rpc:user@rpc-source:/src"
                         "/ssh:gateway|ssh:user@native-full:/dst"
                         t)
                (let ((gw-pipe-3 active-pipe)
                      (cycle-err nil))
                  (should (process-live-p gw-pipe-3))
                  (let ((tramp-default-proxies-alist
                         '(("\\`native-full\\'" nil "/ssh:other:")
                           ("\\`other\\'" nil "/ssh:user@native-full:")))
                        (default-directory "/ssh:user@native-full:/"))
                    (cl-letf (((symbol-function 'tramp-start-process)
                               (lambda (&rest _args)
                                 (ert-fail "cyclic route must not start a process")))
                              ((symbol-function 'tramp-compute-multi-hops)
                               (lambda (vec)
                                 (condition-case err
                                     (funcall orig-compute vec)
                                   (error
                                    (setq cycle-err (error-message-string err))
                                    (signal (car err) (cdr err)))))))
                      (let* ((tramp-rpc-mock-test--network-guard nil)
                             (status (process-file "sh" nil nil nil "-c" "echo hi")))
                        (should-not (equal status 0)))))
                  (should (stringp cycle-err))
                  (should (string-match-p "Cycle proxy definition" cycle-err))
                  (should-not (process-live-p gw-pipe-3)))))
          (when (process-live-p active-pipe) (delete-process active-pipe))
          (when-let* ((buf (get-buffer (tramp-buffer-name base-vec))))
            (kill-buffer buf))
          (tramp-flush-connection-properties base-vec)
          (tramp-flush-directory-properties base-vec "/")
          (remhash (tramp-file-name-unify base-vec)
                   tramp-rpc--tracked-native-routes))))))

(defmacro tramp-rpc-mock-test--with-gateway-session (spec &rest body)
  "Run BODY with a live native session recorded on a gateway route.
SPEC is (VEC PIPE FILE): VEC and FILE name the hopless target, and PIPE is
the session process, which BODY sees while it is live."
  (declare (indent 1))
  (let ((vec (nth 0 spec)) (pipe (nth 1 spec)) (file (nth 2 spec)))
    `(let* ((tramp-default-proxies-alist nil)
            (tramp-show-ad-hoc-proxies nil)
            (remote-file-name-inhibit-cache nil)
            (,file "/ssh:user@native-gateway-session:/probe")
            (,vec (tramp-dissect-file-name ,file))
            (key (tramp-file-name-unify ,vec))
            (gateway-route
             (mapcar #'tramp-file-name-unify
                     (list (tramp-dissect-file-name "/ssh:gateway:") ,vec)))
            (,pipe (make-pipe-process
                    :name (tramp-get-connection-name ,vec)
                    :buffer (tramp-get-connection-buffer ,vec)
                    :noquery t)))
       (tramp-set-connection-property ,pipe "last-cmd-time" (current-time))
       (process-put ,pipe 'tramp-rpc-native-route gateway-route)
       (puthash key gateway-route tramp-rpc--tracked-native-routes)
       (unwind-protect
           (cl-letf (((symbol-function 'tramp-send-string)
                      (lambda (&rest _) (ert-fail "the gateway session was used")))
                     ((symbol-function 'tramp-start-process)
                      (lambda (&rest _) (ert-fail "a connection was opened"))))
             ,@body)
         (when (process-live-p ,pipe) (delete-process ,pipe))
         (when-let* ((buf (get-buffer (tramp-buffer-name ,vec))))
           (kill-buffer buf))
         (tramp-flush-connection-properties ,vec)
         (remhash key tramp-rpc--tracked-native-routes)))))

(ert-deftest tramp-rpc-mock-test-cross-host-comparison-keeps-route-session ()
  "Comparing files on different hosts does not disconnect a session."
  :tags '(:multi-hop)
  (tramp-rpc-mock-test--with-gateway-session (vec pipe file)
    (ignore vec)
    (should-not (file-equal-p file "/ssh:user@native-other-host:/probe"))
    (should (process-live-p pipe))))

(ert-deftest tramp-rpc-mock-test-non-essential-home-lookup-keeps-route-session ()
  "A non-essential home lookup on another route returns nil instead of throwing."
  :tags '(:multi-hop)
  (tramp-rpc-mock-test--with-gateway-session (vec pipe file)
    (ignore file)
    (tramp-set-connection-property vec "~" "/gateway-home")
    (let ((non-essential t))
      (should-not (tramp-get-home-directory vec)))
    (should (process-live-p pipe))
    (should (equal (tramp-get-connection-property vec "~") "/gateway-home"))))

(ert-deftest tramp-rpc-mock-test-non-essential-probe-keeps-other-route-session ()
  "A non-essential probe keeps a live session on another route.
The probe must not answer from that route's cache either; an essential
call still switches routes."
  :tags '(:multi-hop)
  (let* ((tramp-default-proxies-alist nil)
         (tramp-show-ad-hoc-proxies nil)
         (remote-file-name-inhibit-cache nil)
         (file "/ssh:user@native-probe:/probe")
         (vec (tramp-dissect-file-name file))
         (key (tramp-file-name-unify vec))
         (gateway-route
          (mapcar #'tramp-file-name-unify
                  (list (tramp-dissect-file-name "/ssh:gateway:") vec)))
         (pipe (make-pipe-process
                :name (tramp-get-connection-name vec)
                :buffer (tramp-get-connection-buffer vec)
                :noquery t)))
    (tramp-set-connection-property pipe "last-cmd-time" (current-time))
    (process-put pipe 'tramp-rpc-native-route gateway-route)
    (puthash key gateway-route tramp-rpc--tracked-native-routes)
    (tramp-set-file-property vec "/probe" "file-exists-p" t)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-send-string)
                   (lambda (_vec _str) (throw 'probe-stop 'sent)))
                  ((symbol-function 'tramp-start-process)
                   (lambda (&rest _args) (throw 'probe-stop 'reopened))))
          (let ((non-essential t))
            (should-not (catch 'probe-stop (file-exists-p file))))
          (should (process-live-p pipe))
          (should (tramp-get-file-property vec "/probe" "file-exists-p"))
          (should (eq (catch 'probe-stop (file-exists-p file)) 'reopened))
          (should-not (process-live-p pipe)))
      (when (process-live-p pipe) (delete-process pipe))
      (when-let* ((buf (get-buffer (tramp-buffer-name vec))))
        (kill-buffer buf))
      (tramp-flush-connection-properties vec)
      (tramp-flush-directory-properties vec "/")
      (remhash key tramp-rpc--tracked-native-routes))))

(ert-deftest tramp-rpc-mock-test-native-route-tracking-round10-edge-cases ()
  "Regression tests for Round 10 native route-tracking edge cases."
  :tags '(:multi-hop :cache)
  ;; 1. `file-name-case-insensitive-p' and `abbreviate-file-name' must not
  ;; return cached data from a mismatched tracked `gateway' session.
  (let* ((tramp-default-proxies-alist nil)
         (tramp-show-ad-hoc-proxies nil)
         (base-vec (tramp-dissect-file-name "/ssh:user@native-ci:/file"))
         (gw-vec (tramp-dissect-file-name "/ssh:gateway|ssh:user@native-ci:/file"))
         (gw-pipe nil))
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-start-process)
                   (lambda (vec name buffer &rest _args)
                     (let ((p (make-pipe-process :name name :buffer buffer :noquery t)))
                       (process-put p 'tramp-vector vec)
                       (tramp-set-connection-property p "last-cmd-time" (current-time))
                       (setq gw-pipe p)
                       p)))
                  ((symbol-function 'tramp-barf-if-no-shell-prompt) #'ignore)
                  ((symbol-function 'tramp-send-string) #'ignore)
                  ((symbol-function 'tramp-process-actions) #'ignore)
                  ((symbol-function 'tramp-open-connection-setup-interactive-shell) #'ignore))
          ;; Open a tracked gateway session under preserved mode.
          (let ((tramp-rpc--inhibit-add-hops t))
            (tramp-maybe-open-connection gw-vec))
          (should (process-live-p gw-pipe))
          (tramp-set-connection-property base-vec "case-insensitive" t)
          (tramp-set-connection-property base-vec "~" "/gw-home")
          ;; Hopless `file-name-case-insensitive-p' must flush gateway cache
          ;; and tear down `gw-pipe' rather than returning `t'.
          (cl-letf (((symbol-function 'tramp-handle-file-name-case-insensitive-p)
                     (lambda (filename)
                       (let ((v (tramp-dissect-file-name filename)))
                         (tramp-get-connection-property v "case-insensitive" nil)))))
            (should-not (file-name-case-insensitive-p "/ssh:user@native-ci:/file")))
          (should-not (process-live-p gw-pipe))
          ;; Re-open tracked gateway session and check `abbreviate-file-name'
          ;; with disconnected cache (so `tramp-handle-abbreviate-file-name'
          ;; reads `"~"' directly from connection properties).
          (let ((tramp-rpc--inhibit-add-hops t))
            (tramp-maybe-open-connection gw-vec))
          (should (process-live-p gw-pipe))
          (tramp-set-connection-property base-vec "~" "/gw-home")
          (delete-process gw-pipe)
          (should (equal (abbreviate-file-name "/ssh:user@native-ci:/gw-home/work")
                         "/ssh:user@native-ci:/gw-home/work")))
      (when (process-live-p gw-pipe) (delete-process gw-pipe))
      (when-let* ((buf (get-buffer (tramp-buffer-name base-vec))))
        (kill-buffer buf))
      (tramp-flush-connection-properties base-vec)
      (remhash (tramp-file-name-unify base-vec) tramp-rpc--tracked-native-routes)))

  ;; 2. A direct session's cached UID remains tracked after the process exits,
  ;; so a later preserved explicit-gateway lookup flushes the stale cache.
  (let* ((tramp-default-proxies-alist nil)
         (tramp-show-ad-hoc-proxies nil)
         (direct-vec (tramp-dissect-file-name "/ssh:user@native-exited:/"))
         (direct-pipe nil)
         (remote-uid-called nil))
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-start-process)
                   (lambda (vec name buffer &rest _args)
                     (let ((p (make-pipe-process :name name :buffer buffer :noquery t)))
                       (process-put p 'tramp-vector vec)
                       (tramp-set-connection-property p "last-cmd-time" (current-time))
                       (setq direct-pipe p)
                       p)))
                  ((symbol-function 'tramp-barf-if-no-shell-prompt) #'ignore)
                  ((symbol-function 'tramp-send-string) #'ignore)
                  ((symbol-function 'tramp-process-actions) #'ignore)
                  ((symbol-function 'tramp-open-connection-setup-interactive-shell) #'ignore)
                  ((symbol-function 'tramp-sh-handle-get-remote-uid)
                   (lambda (_vec _id-format)
                     (setq remote-uid-called t)
                     2000)))
          (tramp-maybe-open-connection direct-vec)
          (should (process-live-p direct-pipe))
          (tramp-set-connection-property direct-vec "uid-integer" 1000)
          (expand-file-name "/ssh:gateway|ssh:user@native-exited:/dst")
          (should tramp-default-proxies-alist)
          (delete-process direct-pipe)
          (should-not (process-live-p direct-pipe))
          ;; Preserved explicit-gateway `file-user-uid' must NOT return 1000.
          (let ((tramp-rpc--inhibit-add-hops t)
                (default-directory "/ssh:gateway|ssh:user@native-exited:/"))
            (should (= (file-user-uid) 2000)))
          (should remote-uid-called))
      (when (process-live-p direct-pipe) (delete-process direct-pipe))
      (when-let* ((buf (get-buffer (tramp-buffer-name direct-vec))))
        (kill-buffer buf))
      (tramp-flush-connection-properties direct-vec)
      (remhash (tramp-file-name-unify direct-vec) tramp-rpc--tracked-native-routes)))

  ;; 3. An overwritten `tramp-connection-properties' default still counts as
  ;; live cached state (even though `puthash' retains the `tramp-default' key)
  ;; and is invalidated on route switch to restore the configured default.
  (let* ((tramp-default-proxies-alist nil)
         (tramp-show-ad-hoc-proxies nil)
         (tramp-connection-properties
          '(("/ssh:user@native-defover:" "uid-integer" 1000)))
         (base-vec (tramp-dissect-file-name "/ssh:user@native-defover:/"))
         (gw-vec (tramp-dissect-file-name "/ssh:gateway|ssh:user@native-defover:/"))
         (key (tramp-file-name-unify base-vec)))
    (tramp-flush-connection-properties base-vec)
    (unwind-protect
        (progn
          ;; Seed default from `tramp-connection-properties'.
          (should (= (tramp-get-connection-property base-vec "uid-integer") 1000))
          ;; Untouched default is not treated as session cache.
          (should-not (tramp-rpc--native-connection-has-cache-p key))
          ;; Overwrite with gateway value and track gateway route with no live proc.
          (tramp-set-connection-property base-vec "uid-integer" 9999)
          (should (tramp-rpc--native-connection-has-cache-p key))
          (puthash key (tramp-rpc--native-effective-route gw-vec)
                   tramp-rpc--tracked-native-routes)
          ;; Hopless `file-user-uid' must flush the overwritten cache and
          ;; return the configured default (1000), not 9999.
          (let ((default-directory "/ssh:user@native-defover:/"))
            (should (= (file-user-uid) 1000))))
      (tramp-flush-connection-properties base-vec)
      (remhash key tramp-rpc--tracked-native-routes)))

  ;; 4. `make-symbolic-link' treats TARGET as literal link text when on another
  ;; host — even with `~' or an explicit hop in TARGET, where
  ;; `tramp-skeleton-make-symbolic-link' calls `expand-file-name' on TARGET —
  ;; and must not mutate `tramp-default-proxies-alist' or tear down an
  ;; unrelated session for TARGET's host.
  (dolist (case '((nil "/ssh:user@review-native:~/target" t nil)
                  (t "/ssh:alternate|ssh:user@review-native:~/target" t t)
                  (t "/ftp:alternate|ssh:user@review-native:~/target" t t)
                  (t "/ssh:alternate|ssh:user@review-native:~/target" nil nil)))
    (let* ((tramp-default-proxies-alist nil)
           (tramp-show-ad-hoc-proxies (nth 0 case))
           (link-target (nth 1 case))
           (open-gw (nth 2 case))
           (register-gw (nth 3 case))
           (native-vec (tramp-dissect-file-name "/ssh:user@review-native:/target"))
           (gw-vec (tramp-dissect-file-name "/ssh:gateway|ssh:user@review-native:/target"))
           (other-vec (tramp-dissect-file-name "/ssh:user@review-other:/link"))
           (native-pipe nil)
           (ln-cmds nil)
           (saved-proxies nil))
      (unwind-protect
          (cl-letf (((symbol-function 'tramp-start-process)
                     (lambda (vec name buffer &rest _args)
                       (let ((p (make-pipe-process :name name :buffer buffer :noquery t)))
                         (process-put p 'tramp-vector vec)
                         (tramp-set-connection-property p "last-cmd-time" (current-time))
                         (when (equal (tramp-file-name-host vec) "review-native")
                           (setq native-pipe p))
                         p)))
                    ((symbol-function 'tramp-barf-if-no-shell-prompt) #'ignore)
                    ((symbol-function 'tramp-send-string) #'ignore)
                    ((symbol-function 'tramp-process-actions) #'ignore)
                    ((symbol-function 'tramp-open-connection-setup-interactive-shell) #'ignore)
                    ((symbol-function 'tramp-get-remote-ln) (lambda (_vec) "ln"))
                    ((symbol-function 'tramp-sh-handle-file-exists-p) (lambda (_f) nil))
                    ((symbol-function 'tramp-send-command-and-check)
                     (lambda (vec cmd &rest _args)
                       (push (cons (tramp-file-name-host vec) cmd) ln-cmds)
                       t)))
            (if open-gw
                (progn
                  (let ((tramp-rpc--inhibit-add-hops t))
                    (tramp-maybe-open-connection gw-vec))
                  (when register-gw
                    (tramp-add-hops gw-vec))
                  (should (process-live-p native-pipe)))
              (clrhash tramp-rpc--tracked-native-routes))
            (setq saved-proxies (copy-tree tramp-default-proxies-alist))
            (tramp-set-connection-property native-vec "~" "/gw-home")
            (make-symbolic-link link-target "/ssh:user@review-other:/link" t)
            (should (= (length ln-cmds) 1))
            (should (equal (caar ln-cmds) "review-other"))
            (should (string-search
                     (tramp-shell-quote-argument link-target)
                     (cdar ln-cmds)))
            (when open-gw
              (should (process-live-p native-pipe)))
            (should (equal tramp-default-proxies-alist saved-proxies)))
        (when (process-live-p native-pipe) (delete-process native-pipe))
        (when-let* ((buf (get-buffer (tramp-buffer-name native-vec))))
          (kill-buffer buf))
        (when-let* ((buf (get-buffer (tramp-buffer-name other-vec))))
          (kill-buffer buf))
        (tramp-flush-connection-properties native-vec)
        (tramp-flush-connection-properties other-vec)
        (remhash (tramp-file-name-unify native-vec) tramp-rpc--tracked-native-routes)
        (remhash (tramp-file-name-unify other-vec) tramp-rpc--tracked-native-routes))))

  ;; 5. Native `tramp-show-ad-hoc-proxies' t with an identical explicit-hop
  ;; entry (seeded via native `tramp-add-hops') buried behind a broader rule
  ;; leaves the live session and cached UID intact without reconnecting.
  (let* ((tramp-show-ad-hoc-proxies t)
         (tramp-default-proxies-alist nil)
         (target-dir "/ssh:explicit|ssh:user@route-dst:/")
         (base-vec (tramp-dissect-file-name target-dir))
         (orig-compute (symbol-function 'tramp-compute-multi-hops))
         (computed-route nil)
         (start-count 0)
         (live-pipe nil))
    ;; Seed the exact entry spelling produced by native `tramp-add-hops',
    ;; then bury it behind a broader rule matching `route-dst'.
    (tramp-add-hops base-vec)
    (push (list "route-dst" nil "/ssh:broad:") tramp-default-proxies-alist)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-compute-multi-hops)
                   (lambda (vec)
                     (let ((hops (funcall orig-compute vec)))
                       (when (equal (tramp-file-name-host vec) "route-dst")
                         (setq computed-route (mapcar #'tramp-file-name-host hops)))
                       hops)))
                  ((symbol-function 'tramp-start-process)
                   (lambda (vec name buffer &rest _args)
                     (setq start-count (1+ start-count))
                     (when (> start-count 2)
                       (ert-fail (format "Unexpected reconnect loop (starts=%d)" start-count)))
                     (let ((p (make-pipe-process :name name :buffer buffer :noquery t)))
                       (process-put p 'tramp-vector vec)
                       (tramp-set-connection-property p "last-cmd-time" (current-time))
                       (setq live-pipe p)
                       p)))
                  ((symbol-function 'tramp-barf-if-no-shell-prompt) #'ignore)
                  ((symbol-function 'tramp-send-string) #'ignore)
                  ((symbol-function 'tramp-process-actions) #'ignore)
                  ((symbol-function 'tramp-open-connection-setup-interactive-shell) #'ignore)
                  ((symbol-function 'tramp-sh-handle-file-exists-p)
                   (lambda (filename)
                     (with-parsed-tramp-file-name filename v
                       (tramp-maybe-open-connection v)
                       t))))
          (should (file-exists-p (concat target-dir "x")))
          (should (= start-count 1))
          ;; Confirm native TRAMP really took the broader rule rather than
          ;; prepending a duplicate explicit entry.
          (should (equal computed-route '("broad" "route-dst")))
          (should (process-live-p live-pipe))
          (let ((first-pipe live-pipe))
            (tramp-set-connection-property base-vec "uid-integer" 1000)
            (dotimes (_ 5)
              (should (file-exists-p (concat target-dir "x")))
              (should (= start-count 1))
              (let ((default-directory target-dir))
                (should (= (file-user-uid) 1000)))
              (should (= start-count 1)))
            (should (eq live-pipe first-pipe))
            (should (process-live-p first-pipe))))
      (when (process-live-p live-pipe) (delete-process live-pipe))
      (when-let* ((buf (get-buffer (tramp-buffer-name base-vec))))
        (kill-buffer buf))
      (tramp-flush-connection-properties base-vec)
      (remhash (tramp-file-name-unify base-vec) tramp-rpc--tracked-native-routes))))

(ert-deftest tramp-rpc-mock-test-file-in-directory-p-fallback-preserves-proxies-alist ()
  "Direct `tramp-rpc-handle-file-in-directory-p' fallbacks preserve routes and proxies."
  :tags '(:cache :multi-hop)
  ;; Test both the batch-error fallback and the macOS case-insensitive fallback
  ;; with: (a) empty proxies + explicit hops on both args, and (b) hidden proxy
  ;; rule on directory matching explicit hop on filename.
  (dolist (mode '(batch-error macos-case))
    (dolist (route-case
             '((nil "/ssh:hop-a|rpc:user@target:/repo/a"
                    "/ssh:hop-a|rpc:user@target:/repo/")
               ((("\\`target\\'" "\\`user\\'" "/ssh:hop-a:"))
                "/ssh:hop-a|rpc:user@target:/repo/a"
                "/rpc:user@target:/repo/")))
      (let* ((initial-proxies (copy-tree (nth 0 route-case)))
             (tramp-default-proxies-alist (copy-tree initial-proxies))
             (tramp-show-ad-hoc-proxies nil)
             (remote-file-name-inhibit-cache t)
             (file-arg (nth 1 route-case))
             (dir-arg (nth 2 route-case))
             (orig-fallback (symbol-function 'tramp-handle-file-in-directory-p))
             (fallback-calls 0))
        (cl-letf (((symbol-function 'tramp-handle-file-in-directory-p)
                   (lambda (f d)
                     (setq fallback-calls (1+ fallback-calls))
                     (funcall orig-fallback f d)))
                  ((symbol-function 'tramp-rpc--cached-system-info)
                   (lambda (_vec)
                     (if (eq mode 'macos-case)
                         '((os . "macos"))
                       '((os . "linux")))))
                  ((symbol-function 'tramp-rpc--call-batch)
                   (lambda (_vec reqs)
                     (if (= (length reqs) 2)
                         ;; Called by `file-equal-p' inside the fallback.
                         (mapcar
                          (lambda (req)
                            (let ((path (tramp-rpc--decode-string
                                         (alist-get 'path (cdr req)))))
                              (if (member path '("/repo" "/repo/" "/Repo" "/Repo/"))
                                  '((type . "directory") (nlinks . 2) (uid . 0) (gid . 0)
                                    (atime . 100) (mtime . 100) (ctime . 100)
                                    (size . 4096) (mode . #o755) (inode . 1) (dev . 1))
                                '((type . "file") (nlinks . 1) (uid . 0) (gid . 0)
                                  (atime . 100) (mtime . 100) (ctime . 100)
                                  (size . 1) (mode . #o644) (inode . 2) (dev . 1)))))
                          reqs)
                       (if (eq mode 'batch-error)
                           '(((type . "directory"))
                             (:error -32001 :message "truename error")
                             ((path . "/repo")))
                         ;; macOS case-insensitive mismatch: `/Repo/a' vs `/repo'
                         '(((type . "directory"))
                           ((path . "/Repo/a"))
                           ((path . "/repo")))))))
                  ((symbol-function 'tramp-rpc--call)
                   (lambda (_vec method params &optional _conn)
                     (let ((path (tramp-rpc--decode-string (alist-get 'path params))))
                       (pcase method
                         ("file.stat"
                          (if (member path '("/repo" "/repo/" "/Repo" "/Repo/"))
                              '((type . "directory") (nlinks . 2) (uid . 0) (gid . 0)
                                (atime . 100) (mtime . 100) (ctime . 100)
                                (size . 4096) (mode . #o755) (inode . 1) (dev . 1))
                            '((type . "file") (nlinks . 1) (uid . 0) (gid . 0)
                              (atime . 100) (mtime . 100) (ctime . 100)
                              (size . 1) (mode . #o644) (inode . 2) (dev . 1))))
                         ("file.truename"
                          ;; On macOS, component-wise check compares normalized
                          ;; truenames; return canonical `/repo' or `/repo/a'.
                          `((path . ,(if (eq mode 'macos-case)
                                         (downcase path)
                                       path))))
                         (_ nil))))))
          (should (tramp-rpc-handle-file-in-directory-p file-arg dir-arg))
          (should (= fallback-calls 1))
          (should (equal tramp-default-proxies-alist initial-proxies)))))))

;;; ============================================================================
;;; Test Runner
;;; ============================================================================

(load (expand-file-name "test/tramp-rpc-lifecycle-tests.el"
                        tramp-rpc-mock-test--project-root) nil nil t)
(load (expand-file-name "test/tramp-rpc-environment-tests.el"
                        tramp-rpc-mock-test--project-root) nil nil t)

;;;###autoload
(defun tramp-rpc-mock-test-all ()
  "Run all mock tests."
  (interactive)
  (ert-run-tests-batch-and-exit "^tramp-rpc-mock-test"))

;;;###autoload
(defun tramp-rpc-mock-test-protocol ()
  "Run only protocol tests (no server needed)."
  (interactive)
  (ert-run-tests-interactively
   '(and (tag tramp-rpc-mock-test) (not (tag :server)))))

;;;###autoload
(defun tramp-rpc-mock-test-server ()
  "Run server tests."
  (interactive)
  (ert-run-tests-interactively '(tag :server)))

(ert-deftest tramp-rpc-mock-test-dead-generation-releases-connection-buffer ()
  "A dead transport's buffer is killed, not left for its replacement."
  (let* ((vec (tramp-dissect-file-name "/rpc:detach:/tmp/"))
         (buffer (generate-new-buffer " *tramp-rpc-detach*"))
         (process (start-process "tramp-rpc-detach" buffer "sleep" "10"))
         (conn (tramp-rpc--make-connection :process process :buffer buffer :vec vec))
         (tramp-rpc--connections (make-hash-table :test 'equal))
         (tramp-rpc-transport-cleanup-functions nil))
    (unwind-protect
        (progn
          (puthash (tramp-rpc--connection-key vec) conn tramp-rpc--connections)
          (tramp-rpc--attach-connection conn)
          (tramp-rpc--install-connection-sentinel process vec)
          (tramp-rpc--connection-transport-death process vec "lost\n")
          ;; The retired generation's buffer is killed, so a replacement
          ;; starts with a fresh one the dead transport cannot write into.
          (should-not (buffer-live-p buffer))
          (should-not (buffer-live-p (process-buffer process))))
      (when (process-live-p process) (delete-process process))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

;;; Persistent processes

(defmacro tramp-rpc-mock-test--with-persist (bindings &rest body)
  "Run BODY with isolated process tables and BINDINGS of live `cat' processes.
Each binding is (VAR NAME).  All processes are deleted afterwards."
  (declare (indent 1))
  `(let* ((tramp-rpc--managed-processes (make-hash-table :test 'eq))
          (tramp-rpc--pid-index (make-hash-table :test 'equal))
          (tramp-rpc--process-write-queues (make-hash-table :test 'equal))
          (tramp-rpc--persist-reconnects (make-hash-table :test 'equal))
          (tramp-rpc--persist-discarded (make-hash-table :test 'equal))
          (process-connection-type nil)
          ,@(mapcar (lambda (binding)
                      `(,(car binding) (start-process ,(cadr binding) nil "cat")))
                    bindings))
     (unwind-protect
         (progn ,@body)
       (dolist (process (list ,@(mapcar #'car bindings)))
         (when (process-live-p process)
           (set-process-sentinel process #'ignore)
           (delete-process process))))))

(defun tramp-rpc-mock-test--transport (process vec reason &optional persistent)
  "Make PROCESS a transport generation for VEC that ended for REASON.
PERSISTENT marks it as talking to a daemon."
  (let ((conn (tramp-rpc--make-connection :process process :vec vec)))
    (setf (tramp-rpc-connection-cleanup-reason conn) reason)
    (when persistent
      (process-put process :tramp-rpc-persistent t))
    (tramp-rpc--attach-connection conn)))

(defun tramp-rpc-mock-test--track-relay (relay vec pid transport &rest props)
  "Track RELAY as remote PID on VEC through TRANSPORT with extra PROPS."
  (let* ((conn (and transport (tramp-rpc--process-connection transport)))
         (stderr-proc (plist-get props :stderr-process))
         (last-seq (plist-get props :last-seq)))
    (tramp-rpc--track-managed-process
     relay vec pid conn 'pipe nil stderr-proc)
    (when last-seq
      (setf (tramp-rpc-remote-process-last-seq
             (gethash relay tramp-rpc--managed-processes))
            last-seq))))

(ert-deftest tramp-rpc-mock-test-persist-transport-death-suspends-relays ()
  "An unexpected loss of a persistent transport suspends relays intact."
  (tramp-rpc-mock-test--with-persist ((transport "persist-transport")
                                      (relay "persist-relay")
                                      (stderr "persist-stderr"))
    (let ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/"))
          scheduled)
      (tramp-rpc-mock-test--transport transport vec :transport-death t)
      (tramp-rpc-mock-test--track-relay relay vec 7 transport
                                        :stderr-process stderr :last-seq 3)
      (cl-letf (((symbol-function 'tramp-rpc--persist-schedule-reconnect)
                 (lambda (v &optional _attempt) (push v scheduled))))
        (tramp-rpc--cleanup-managed-processes vec transport))
      (should (process-live-p relay))
      (should (process-live-p stderr))
      (should (process-get relay :tramp-rpc-suspended))
      (let ((info (gethash relay tramp-rpc--managed-processes)))
        (should info)
        (should-not (tramp-rpc--connection-transport (tramp-rpc-remote-process-connection info)))
        (should (eq (tramp-rpc-remote-process-stderr-process info) stderr))
        (should (= (tramp-rpc-remote-process-last-seq info) 3)))
      (should (equal scheduled (list vec))))))

(ert-deftest tramp-rpc-mock-test-persist-explicit-disconnect-deletes-relays ()
  "Explicit cleanup and non-persistent transports still delete relays."
  (dolist (case '((:explicit-disconnect t) (:transport-death nil)))
    (tramp-rpc-mock-test--with-persist ((transport "persist-transport")
                                        (relay "persist-relay"))
      (let ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/")))
        (ert-info ((format "%S" case))
          (tramp-rpc-mock-test--transport transport vec (car case) (cadr case))
          (tramp-rpc-mock-test--track-relay relay vec 7 transport)
          (cl-letf (((symbol-function 'tramp-rpc--persist-schedule-reconnect)
                     (lambda (&rest _) (error "Must not reconnect"))))
            (tramp-rpc--cleanup-managed-processes vec transport))
          (should-not (process-live-p relay))
          (should-not (gethash relay tramp-rpc--managed-processes)))))))

(ert-deftest tramp-rpc-mock-test-persist-reattach-resumes-after-last-seq ()
  "Reattach lists every suspended relay with its last sequence."
  (tramp-rpc-mock-test--with-persist ((old "persist-old")
                                      (new "persist-new")
                                      (relay "persist-relay")
                                      (other "persist-other-host"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/"))
           (other-vec (tramp-dissect-file-name "/rpc:elsewhere:/tmp/"))
           (conn (tramp-rpc-mock-test--transport new vec nil t))
           calls)
      (tramp-rpc-mock-test--track-relay relay vec 7 old :last-seq 5)
      (tramp-rpc-mock-test--track-relay other other-vec 8 old)
      (tramp-rpc--suspend-relay relay (gethash relay tramp-rpc--managed-processes))
      (tramp-rpc--suspend-relay other (gethash other tramp-rpc--managed-processes))
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (_vec method params connection)
                   ;; Replayed output must already find the relay.
                   (should (eq (tramp-rpc--connection-transport (tramp-rpc-remote-process-connection (gethash relay tramp-rpc--managed-processes)))
                               new))
                   (push (list method params connection) calls)
                   '((missing . [])))))
        (tramp-rpc--reattach-persisted-processes vec conn))
      (should (equal calls
                     `(("process.reattach"
                        ((processes . [((pid . 7) (since . 5))])
                         (supersedes . ,(tramp-rpc--persist-session-prefix vec)))
                        ,conn))))
      (should-not (process-get relay :tramp-rpc-suspended))
      (should (eq (tramp-rpc-remote-process-connection (tramp-rpc--remote-process relay)) conn))
      (should (eq (tramp-rpc--connection-transport (tramp-rpc-remote-process-connection (tramp-rpc--remote-process relay))) new))
      (should (process-get other :tramp-rpc-suspended)))))

(ert-deftest tramp-rpc-mock-test-persist-reattach-claims-relays-of-replaced-transport ()
  "Relays still routed through an earlier persistent transport are listed.
A new client replaces that transport in the daemon, which terminates every
process the reattach leaves out.  Relays on the new transport itself or on a
non-persistent transport are not the daemon's to keep."
  (tramp-rpc-mock-test--with-persist ((old "persist-old")
                                      (plain "persist-plain")
                                      (new "persist-new")
                                      (relay "persist-relay")
                                      (fresh "persist-fresh")
                                      (unpersisted "persist-unpersisted"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/"))
           (_old-conn (tramp-rpc-mock-test--transport old vec nil t))
           (_plain-conn (tramp-rpc-mock-test--transport plain vec nil))
           (conn (tramp-rpc-mock-test--transport new vec nil t))
           params)
      (tramp-rpc-mock-test--track-relay relay vec 7 old :last-seq 4)
      (tramp-rpc-mock-test--track-relay fresh vec 8 new)
      (tramp-rpc-mock-test--track-relay unpersisted vec 9 plain)
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (_vec _method p _connection)
                   (setq params p)
                   '((missing . [])))))
        (tramp-rpc--reattach-persisted-processes vec conn))
      (should (equal (alist-get 'processes params) [((pid . 7) (since . 4))]))
      (should (eq (tramp-rpc--connection-transport (tramp-rpc-remote-process-connection (gethash relay tramp-rpc--managed-processes)))
                  new))
      (should (eq (tramp-rpc--connection-transport (tramp-rpc-remote-process-connection (gethash unpersisted tramp-rpc--managed-processes)))
                  plain))
      ;; The replaced transport's late death leaves the claimed relay alone.
      (setf (tramp-rpc-connection-cleanup-reason (tramp-rpc--process-connection old))
            :transport-death)
      (cl-letf (((symbol-function 'tramp-rpc--persist-schedule-reconnect)
                 (lambda (&rest _) (error "Must not reconnect"))))
        (tramp-rpc--cleanup-managed-processes vec old))
      (should (process-live-p relay))
      (should-not (process-get relay :tramp-rpc-suspended))
      (should (eq (tramp-rpc--connection-transport (tramp-rpc-remote-process-connection (gethash relay tramp-rpc--managed-processes)))
                  new)))))

(ert-deftest tramp-rpc-mock-test-persist-reattach-always-reconciles ()
  "A persistent connection reconciles the daemon even with nothing suspended."
  (tramp-rpc-mock-test--with-persist ((new "persist-new"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/"))
           (conn (tramp-rpc-mock-test--transport new vec nil t))
           params)
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (_vec _method p _connection)
                   (setq params p)
                   '((missing . [])))))
        (tramp-rpc--reattach-persisted-processes vec conn))
      (should (equal params
                     `((processes . [])
                       (supersedes . ,(tramp-rpc--persist-session-prefix vec)))))
      (process-put new :tramp-rpc-persistent nil)
      (setq params nil)
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (&rest _) (error "Must not call"))))
        (tramp-rpc--reattach-persisted-processes vec conn))
      (should-not params))))

(ert-deftest tramp-rpc-mock-test-persist-reattach-missing-process-exits ()
  "A process the daemon no longer knows gets an unknown exit after its output."
  (tramp-rpc-mock-test--with-persist ((new "persist-new")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/"))
           (conn (tramp-rpc-mock-test--transport new vec nil t)))
      (tramp-rpc-mock-test--track-relay relay vec 7 nil)
      (process-put relay :tramp-rpc-suspended t)
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (&rest _) '((missing . [7]))))
                ((symbol-function 'tramp-rpc--schedule-process-timer) #'ignore)
                ((symbol-function 'message) #'ignore))
        (tramp-rpc--reattach-persisted-processes vec conn))
      (should (equal (tramp-rpc-remote-process-pending-exit (gethash relay tramp-rpc--managed-processes))
                     '(exit -1 nil))))))

;; A relay remembers the server binary of its daemon across suspension, and
;; reconnection goes through that binary while relays depend on it.

(ert-deftest tramp-rpc-mock-test-persist-relay-remembers-daemon-binary ()
  "Suspension keeps the daemon's binary; reattaching adopts the new one."
  (tramp-rpc-mock-test--with-persist ((old "persist-old")
                                      (new "persist-new")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/"))
           (_old-conn (tramp-rpc-mock-test--transport old vec nil t))
           (conn (tramp-rpc-mock-test--transport new vec nil t)))
      (process-put old :tramp-rpc-binary-path "~/bin/server-old")
      (process-put new :tramp-rpc-binary-path "~/bin/server-new")
      (tramp-rpc-mock-test--track-relay relay vec 7 old)
      (should (equal (tramp-rpc--persist-pinned-binary vec) "~/bin/server-old"))
      (tramp-rpc--suspend-relay relay (gethash relay tramp-rpc--managed-processes))
      (should-not (tramp-rpc--connection-transport (tramp-rpc-remote-process-connection (gethash relay tramp-rpc--managed-processes))))
      (should (equal (tramp-rpc--persist-pinned-binary vec) "~/bin/server-old"))
      (tramp-rpc--attach-relay relay conn)
      (should (equal (tramp-rpc--relay-binary-path relay) "~/bin/server-new"))
      (should (equal (tramp-rpc--persist-pinned-binary vec) "~/bin/server-new")))))

(ert-deftest tramp-rpc-mock-test-persist-reconnect-prefers-pinned-binary ()
  "Reconnection starts the binary whose daemon runs the suspended relays."
  (tramp-rpc-mock-test--with-persist ((relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/"))
           (tramp-rpc-persist-processes t)
           (start (lambda (binary)
                    (tramp-rpc--start-server-process vec binary nil)))
           started cleaned)
      (tramp-rpc-mock-test--track-relay relay vec 7 nil)
      (process-put relay :tramp-rpc-suspended t)
      (process-put relay :tramp-rpc-binary-path "~/bin/server-old")
      (cl-letf (((symbol-function 'tramp-rpc-deploy-expected-binary-localname)
                 (lambda () "~/bin/server-new"))
                ((symbol-function 'tramp-rpc--cleanup-bootstrap-connection) #'ignore)
                ((symbol-function 'tramp-rpc--cleanup-failed-connection)
                 (lambda (_vec) (setq cleaned t))))
        (ert-info ("The pinned binary answers")
          (cl-letf (((symbol-function 'tramp-rpc--start-server-process)
                     (lambda (_vec binary _password) (push binary started) 'conn)))
            (should (eq (tramp-rpc--start-pinned-server-process vec start) 'conn))
            (should (equal started '("~/bin/server-old")))))
        (dolist (failure '(tramp-rpc-server-unavailable tramp-rpc-incompatible-server))
          (ert-info ((format "The pinned binary fails with %s" failure))
            (setq cleaned nil)
            (cl-letf (((symbol-function 'tramp-rpc--start-server-process)
                       (lambda (&rest _) (signal failure '("gone")))))
              (should-not (tramp-rpc--start-pinned-server-process vec start))
              (should cleaned))))
        (ert-info ("Other failures propagate for the reconnect retry")
          (cl-letf (((symbol-function 'tramp-rpc--start-server-process)
                     (lambda (&rest _) (error "Network down"))))
            (should-error (tramp-rpc--start-pinned-server-process vec start))))
        (ert-info ("Nothing to pin when the relay already uses the expected binary")
          (process-put relay :tramp-rpc-binary-path "~/bin/server-new")
          (cl-letf (((symbol-function 'tramp-rpc--start-server-process)
                     (lambda (&rest _) (error "Must not start"))))
            (should-not (tramp-rpc--start-pinned-server-process vec start))))))))

(ert-deftest tramp-rpc-mock-test-persist-pinned-binary-asks-for-sudo-password ()
  "Reconnecting through a pinned binary asks for an expired sudo password."
  :tags '(:sudo)
  (tramp-rpc-mock-test--with-persist ((relay "persist-relay"))
    (let ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/"))
          (tramp-rpc-persist-processes t)
          (tramp-rpc-use-controlmaster nil)
          started)
      (tramp-rpc-mock-test--track-relay relay vec 7 nil)
      (process-put relay :tramp-rpc-suspended t)
      (process-put relay :tramp-rpc-binary-path "~/bin/server-old")
      (cl-letf (((symbol-function 'tramp-rpc-deploy-expected-binary-localname)
                 (lambda () "~/bin/server-new"))
                ((symbol-function 'tramp-rpc--cleanup-bootstrap-connection) #'ignore)
                ((symbol-function 'tramp-rpc--sudo-read-password)
                 (lambda (&rest _) "secret"))
                ((symbol-function 'tramp-rpc--start-server-process)
                 (lambda (_vec binary password)
                   (unless password
                     (signal 'tramp-rpc-sudo-password-required '("password")))
                   (push (list binary password) started)
                   'conn)))
        (should (eq (tramp-rpc--connect vec) 'conn))
        (should (equal started '(("~/bin/server-old" "secret"))))))))

(ert-deftest tramp-rpc-mock-test-persist-reattach-reports-why-a-process-is-unknown ()
  "Missing processes are reported by cause, and superseded daemons are named."
  (let ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/")))
    (dolist (case `((((missing . [7]) (fresh . t)
                      (superseded . [,(tramp-rpc--persist-session-id
                                       vec "~/bin/server-old")]))
                     "was terminated with its superseded remote daemon")
                    (((missing . [7]) (fresh . t) (superseded . []))
                     "is unknown to a newly started remote daemon")
                    (((missing . [7]) (fresh . nil) (superseded . []))
                     "is no longer known to the remote daemon")))
      (ert-info ((cadr case))
        (tramp-rpc-mock-test--with-persist ((new "persist-new")
                                            (relay "persist-relay"))
          (let ((conn (tramp-rpc-mock-test--transport new vec nil t))
                messages)
            (tramp-rpc-mock-test--track-relay relay vec 7 nil)
            (process-put relay :tramp-rpc-suspended t)
            (process-put relay :tramp-rpc-binary-path "~/bin/server-old")
            (cl-letf (((symbol-function 'tramp-rpc--call)
                       (lambda (&rest _) (car case)))
                      ((symbol-function 'tramp-rpc--schedule-process-timer) #'ignore)
                      ((symbol-function 'message)
                       (lambda (format &rest args)
                         (push (apply #'format-message format args) messages))))
              (tramp-rpc--reattach-persisted-processes vec conn))
            (should (cl-some (lambda (m) (string-match-p (regexp-quote (cadr case)) m))
                             messages))
            (should (eq (seq-empty-p (alist-get 'superseded (car case)))
                        (not (cl-some (lambda (m) (string-match-p "superseded daemon(s)" m))
                                      messages))))
            (should (equal (tramp-rpc-remote-process-pending-exit
                            (gethash relay tramp-rpc--managed-processes))
                           '(exit -1 nil)))))))))

;; Kill and signal requests carry a reason for the remote daemon log.

(ert-deftest tramp-rpc-mock-test-signal-reason-names-relay-callers-and-command ()
  "The reason names the trigger, the relay, non-TRAMP callers and the command."
  (tramp-rpc-mock-test--with-persist ((relay "reason-relay"))
    (cl-letf (((symbol-function 'rpc-mock-reason-outer)
               (lambda () (rpc-mock-reason-inner)))
              ((symbol-function 'rpc-mock-reason-inner)
               (lambda () (tramp-rpc--signal-reason "relay ended in Emacs" relay))))
      (let ((this-command 'kill-buffer))
        (should (string-match-p
                 (concat "\\`relay ended in Emacs; relay reason-relay; "
                         "callers rpc-mock-reason-inner < rpc-mock-reason-outer\\b.*"
                         "; command kill-buffer\\'")
                 (rpc-mock-reason-outer))))
      (let ((this-command nil))
        (should-not (string-match-p "; command " (rpc-mock-reason-outer)))
        (should (string-prefix-p "connection cleanup"
                                 (tramp-rpc--signal-reason "connection cleanup")))))))

(ert-deftest tramp-rpc-mock-test-deleting-relay-logs-who-deleted-it ()
  "Deleting a relay sends SIGKILL with the Lisp code that deleted it."
  (tramp-rpc-mock-test--with-persist ((transport "reason-transport")
                                      (relay "reason-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:reason:/tmp/"))
           (conn (tramp-rpc-mock-test--transport transport vec nil t))
           calls)
      (tramp-rpc-mock-test--track-relay relay vec 7 transport)
      (process-put relay :tramp-rpc-connection conn)
      (set-process-sentinel relay #'tramp-rpc--pipe-process-sentinel)
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (_vec method params &optional _connection)
                   (push (cons method params) calls)
                   t))
                ((symbol-function 'rpc-mock-agent-shutdown)
                 (lambda (process) (delete-process process))))
        (let ((this-command 'kill-buffer))
          (rpc-mock-agent-shutdown relay)))
      (let ((kill (assoc "process.kill" calls)))
        (should kill)
        (should (equal (alist-get 'pid (cdr kill)) 7))
        (should (equal (alist-get 'signal (cdr kill)) 9))
        (should (string-match-p
                 (concat "\\`relay ended in Emacs; relay reason-relay; "
                         "deleted by delete-process; "
                         "callers delete-process < rpc-mock-agent-shutdown\\b.*"
                         "; command kill-buffer\\'")
                 (alist-get 'reason (cdr kill))))))))

(ert-deftest tramp-rpc-mock-test-persist-reattach-failure-stays-suspended ()
  "A failed reattach leaves relays suspended and retries later."
  (tramp-rpc-mock-test--with-persist ((new "persist-new")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/"))
           (conn (tramp-rpc-mock-test--transport new vec nil t))
           scheduled)
      (tramp-rpc-mock-test--track-relay relay vec 7 nil)
      (process-put relay :tramp-rpc-suspended t)
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (&rest _) (signal 'remote-file-error '("timeout"))))
                ((symbol-function 'tramp-rpc--persist-schedule-reconnect)
                 (lambda (v &optional _attempt) (push v scheduled))))
        (should-error (tramp-rpc--reattach-persisted-processes vec conn)
                      :type 'remote-file-error))
      (should (process-get relay :tramp-rpc-suspended))
      (should-not (tramp-rpc--connection-transport (tramp-rpc-remote-process-connection (gethash relay tramp-rpc--managed-processes))))
      (should (equal scheduled (list vec))))))

(ert-deftest tramp-rpc-mock-test-persist-output-seq-drops-replays ()
  "Output at or before the last sequence is a duplicate replay."
  (tramp-rpc-mock-test--with-persist ((relay "persist-relay"))
    (let ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/"))
          queued)
      (tramp-rpc-mock-test--track-relay relay vec 7 nil)
      (cl-letf (((symbol-function 'tramp-rpc--queue-process-output)
                 (lambda (_process stdout _stderr _buffer) (push stdout queued))))
        (dolist (params '(((seq . 1) (stdout . "a"))
                          ((seq . 1) (stdout . "a"))
                          ((seq . 2) (stdout . "b"))
                          ((stdout . "unnumbered"))))
          (tramp-rpc--handle-process-output-notification relay params)))
      (should (equal (nreverse queued) '("a" "b" "unnumbered")))
      (should (= (tramp-rpc-remote-process-last-seq (gethash relay tramp-rpc--managed-processes))
                 2)))))

(ert-deftest tramp-rpc-mock-test-persist-deleting-suspended-relay-sends-nothing ()
  "Deleting a suspended relay must not use its dead connection."
  (tramp-rpc-mock-test--with-persist ((relay "persist-relay"))
    (let ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/"))
          killed)
      (tramp-rpc-mock-test--track-relay relay vec 7 nil)
      (process-put relay :tramp-rpc-suspended t)
      (set-process-sentinel relay #'tramp-rpc--pipe-process-sentinel)
      (cl-letf (((symbol-function 'tramp-rpc--kill-remote-process)
                 (lambda (&rest _) (setq killed t)))
                ((symbol-function 'message) #'ignore))
        (delete-process relay)
        (tramp-rpc-mock-test--wait-for
         (lambda () (not (gethash relay tramp-rpc--managed-processes)))
         "suspended relay sentinel" relay))
      (should-not killed))))

(ert-deftest tramp-rpc-mock-test-persist-deleted-suspended-relay-keeps-reason ()
  "Deleting a suspended relay records and shows who deleted it."
  (tramp-rpc-mock-test--with-persist ((relay "persist-relay"))
    (let ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/"))
          messages)
      (tramp-rpc-mock-test--track-relay relay vec 7 nil)
      (process-put relay :tramp-rpc-suspended t)
      (set-process-sentinel relay #'tramp-rpc--pipe-process-sentinel)
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format-message format args) messages)))
                ((symbol-function 'rpc-mock-agent-shutdown)
                 (lambda (process) (delete-process process))))
        (let ((this-command 'kill-buffer))
          (rpc-mock-agent-shutdown relay)))
      (let ((discarded (gethash (tramp-rpc--connection-key vec)
                                tramp-rpc--persist-discarded))
            (reason-re (concat "relay ended in Emacs while disconnected; "
                               "relay persist-relay; deleted by delete-process; "
                               "callers delete-process "
                               "< rpc-mock-agent-shutdown\\b.*; command kill-buffer")))
        (should (= (length discarded) 1))
        (should (= (caar discarded) 7))
        (should (string-match-p (concat "\\`" reason-re "\\'") (cdar discarded)))
        (should (seq-find (lambda (m)
                            (string-match-p
                             (concat "\\`tramp-rpc: persist-relay ended while persist "
                                     "is unreachable.*(" reason-re ")\\'")
                             m))
                          messages))))))

;; A relay sentinel runs wherever Emacs next notices the exit: often inside an
;; unrelated `delete-process' or wait.  Its reason must not blame that code.

(defun tramp-rpc-mock-test--kill-relay-cat (relay)
  "Kill RELAY's local cat outside Emacs and wait without reading its status."
  (call-process "kill" nil nil nil "-9" (number-to-string (process-id relay)))
  (let ((deadline (+ (float-time) 5)))
    (while (and (< (float-time) deadline)
                (process-attributes (process-id relay))))))

(ert-deftest tramp-rpc-mock-test-relay-exiting-by-itself-logs-its-exit ()
  "A relay cat that dies by itself is logged with its exit, not as deleted."
  (tramp-rpc-mock-test--with-persist ((transport "reason-transport")
                                      (relay "reason-relay")
                                      (other "reason-other"))
    (let* ((vec (tramp-dissect-file-name "/rpc:reason:/tmp/"))
           (conn (tramp-rpc-mock-test--transport transport vec nil t))
           calls)
      (tramp-rpc-mock-test--track-relay relay vec 7 transport)
      (process-put relay :tramp-rpc-connection conn)
      (set-process-sentinel relay #'tramp-rpc--pipe-process-sentinel)
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (_vec method params &optional _connection)
                   (push (cons method params) calls)
                   t))
                ((symbol-function 'rpc-mock-unrelated-cleanup)
                 (lambda (process) (delete-process process))))
        (tramp-rpc-mock-test--kill-relay-cat relay)
        (let ((this-command nil))
          (rpc-mock-unrelated-cleanup other)))
      (let ((reason (alist-get 'reason (cdr (assoc "process.kill" calls)))))
        (should (string-match-p
                 (concat "\\`relay ended in Emacs; relay reason-relay; "
                         "local relay exited by itself: killed\\(?:: 9\\)?; "
                         "noticed in callers delete-process < rpc-mock-unrelated-cleanup\\b")
                 reason))
        (should-not (string-match-p "deleted by" reason))))))

(ert-deftest tramp-rpc-mock-test-persist-suspended-relay-exiting-by-itself-keeps-exit ()
  "A suspended relay that dies by itself records its exit for the daemon."
  (tramp-rpc-mock-test--with-persist ((relay "persist-relay")
                                      (other "persist-other"))
    (let ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/")))
      (tramp-rpc-mock-test--track-relay relay vec 7 nil)
      (process-put relay :tramp-rpc-suspended t)
      (set-process-sentinel relay #'tramp-rpc--pipe-process-sentinel)
      (cl-letf (((symbol-function 'message) #'ignore))
        (tramp-rpc-mock-test--kill-relay-cat relay)
        (delete-process other))
      (let ((discarded (gethash (tramp-rpc--connection-key vec)
                                tramp-rpc--persist-discarded)))
        (should (= (caar discarded) 7))
        (should (string-match-p
                 (concat "\\`relay ended in Emacs while disconnected; "
                         "relay persist-relay; "
                         "local relay exited by itself: killed\\(?:: 9\\)?")
                 (cdar discarded)))
        (should-not (string-match-p "deleted by" (cdar discarded)))))))

(ert-deftest tramp-rpc-mock-test-killing-relay-buffer-logs-the-kill ()
  "Killing a relay's buffer names the buffer and the code that killed it."
  (tramp-rpc-mock-test--with-persist ((transport "reason-transport")
                                      (relay "reason-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:reason:/tmp/"))
           (conn (tramp-rpc-mock-test--transport transport vec nil t))
           (buffer (generate-new-buffer "reason-relay-buffer"))
           calls)
      (set-process-buffer relay buffer)
      (tramp-rpc-mock-test--track-relay relay vec 7 transport)
      (process-put relay :tramp-rpc-connection conn)
      (set-process-sentinel relay #'tramp-rpc--pipe-process-sentinel)
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (_vec method params &optional _connection)
                   (push (cons method params) calls)
                   t))
                ((symbol-function 'rpc-mock-close-agent)
                 (lambda (buf)
                   (let ((kill-buffer-query-functions nil))
                     (kill-buffer buf)))))
        (rpc-mock-close-agent buffer)
        (tramp-rpc-mock-test--wait-for
         (lambda () (assoc "process.kill" calls)) "relay kill" relay))
      (should (string-match-p
               (concat "\\`relay ended in Emacs; relay reason-relay; "
                       "deleted by kill-buffer reason-relay-buffer; "
                       "callers kill-buffer < rpc-mock-close-agent\\b")
               (alist-get 'reason (cdr (assoc "process.kill" calls))))))))

;; Process control primitives act on the remote process, not the local relay.

(defmacro tramp-rpc-mock-test--with-signalled-relay (calls &rest body)
  "Run BODY with `relay' tracked as remote pid 7 and RPC calls pushed to CALLS."
  (declare (indent 1))
  `(tramp-rpc-mock-test--with-persist ((transport "control-transport")
                                       (relay "control-relay"))
     (let* ((vec (tramp-dissect-file-name "/rpc:control:/tmp/"))
            (conn (tramp-rpc-mock-test--transport transport vec nil t)))
       (tramp-rpc-mock-test--track-relay relay vec 7 transport)
       (process-put relay :tramp-rpc-connection conn)
       (set-process-sentinel relay #'tramp-rpc--pipe-process-sentinel)
       (cl-letf (((symbol-function 'tramp-rpc--call)
                  (lambda (_vec method params &optional _connection)
                    (push (cons method params) ,calls)
                    t)))
         ,@body))))

(ert-deftest tramp-rpc-mock-test-kill-process-kills-remote-and-logs-caller ()
  "`kill-process' on a relay kills its remote process and names the caller."
  (let (calls)
    (tramp-rpc-mock-test--with-signalled-relay calls
      (cl-letf (((symbol-function 'rpc-mock-agent-kill)
                 (lambda (process) (kill-process process))))
        (should (eq (rpc-mock-agent-kill relay) relay)))
      (let ((kill (cdr (assoc "process.kill" calls))))
        (should (equal (alist-get 'pid kill) 7))
        (should (equal (alist-get 'signal kill) "SIGKILL"))
        (should (string-match-p
                 "\\`kill-process; relay control-relay; callers kill-process < rpc-mock-agent-kill\\b"
                 (alist-get 'reason kill))))
      ;; The relay ends when the remote exit arrives, not now.
      (should (process-live-p relay))
      (should (eq (process-status relay) 'run)))))

(ert-deftest tramp-rpc-mock-test-stop-and-continue-process-signal-remote ()
  "`stop-process' and `continue-process' leave the relay running."
  (let (calls)
    (tramp-rpc-mock-test--with-signalled-relay calls
      (stop-process relay)
      (continue-process relay)
      (quit-process relay)
      (should (equal (mapcar (lambda (call) (alist-get 'signal (cdr call)))
                             (nreverse calls))
                     '("SIGTSTP" "SIGCONT" "SIGQUIT")))
      (should (process-live-p relay)))))

(ert-deftest tramp-rpc-mock-test-kill-process-of-local-process-is-native ()
  "`kill-process' on a process tramp-rpc does not manage signals it locally."
  (tramp-rpc-mock-test--with-persist ((local "control-local"))
    (cl-letf (((symbol-function 'tramp-rpc--call)
               (lambda (&rest _) (error "No RPC expected"))))
      (kill-process local)
      (tramp-rpc-mock-test--wait-for
       (lambda () (not (process-live-p local))) "local kill" local)
      (should (eq (process-status local) 'signal)))))

(ert-deftest tramp-rpc-mock-test-persist-failed-signal-names-its-caller ()
  "A signal that fails on a suspended relay is named when the relay ends.
Shutdown code signals first and deletes the relay later from a timer,
which alone would hide what shut the process down."
  (tramp-rpc-mock-test--with-persist ((relay "persist-relay"))
    (let ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/"))
          (non-essential t)
          messages)
      (tramp-rpc-mock-test--track-relay relay vec 7 nil)
      (process-put relay :tramp-rpc-suspended t)
      (set-process-sentinel relay #'tramp-rpc--pipe-process-sentinel)
      (cl-letf (((symbol-function 'tramp-rpc--persist-schedule-reconnect) #'ignore)
                ((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format-message format args) messages)))
                ((symbol-function 'rpc-mock-agent-shutdown)
                 (lambda (process) (signal-process process 'SIGTERM))))
        (should (eq (rpc-mock-agent-shutdown relay) -1))
        (should (process-live-p relay))
        (should (seq-find (lambda (m)
                            (string-match-p
                             (concat "\\`tramp-rpc: Error signaling process: .*suspended.*"
                                     "(SIGTERM signal-process; relay persist-relay; "
                                     "callers signal-process < rpc-mock-agent-shutdown\\b")
                             m))
                          messages))
        (let ((timer (run-at-time 0 nil (lambda () (delete-process relay)))))
          (tramp-rpc-mock-test--wait-for
           (lambda () (not (gethash relay tramp-rpc--managed-processes)))
           "timer deletion" relay)
          (cancel-timer timer)))
      (let ((reason (cdar (gethash (tramp-rpc--connection-key vec)
                                   tramp-rpc--persist-discarded))))
        (should (string-match-p
                 (concat "\\`relay ended in Emacs while disconnected; relay persist-relay; "
                         "deleted by delete-process; callers delete-process < timer-event-handler\\b.*; "
                         "after SIGTERM failed: signal-process; relay persist-relay; "
                         "callers signal-process < rpc-mock-agent-shutdown\\b")
                 reason))))))

(ert-deftest tramp-rpc-mock-test-persist-reattach-sends-discard-reasons ()
  "Reattach hands recorded discard reasons to the daemon once."
  (tramp-rpc-mock-test--with-persist ((new "persist-new"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/"))
           (key (tramp-rpc--connection-key vec))
           (conn (tramp-rpc-mock-test--transport new vec nil t))
           calls)
      (puthash key (list (cons 9 "second") (cons 8 "first"))
               tramp-rpc--persist-discarded)
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (_vec _method params _connection)
                   (push params calls)
                   ;; A relay ending during the request is kept for next time.
                   (push (cons 10 "late") (gethash key tramp-rpc--persist-discarded))
                   '((missing . [])))))
        (tramp-rpc--reattach-persisted-processes vec conn))
      (should (equal (alist-get 'discarded (car calls))
                     [((pid . 8) (reason . "first"))
                      ((pid . 9) (reason . "second"))]))
      (should (equal (gethash key tramp-rpc--persist-discarded)
                     '((10 . "late")))))))

(ert-deftest tramp-rpc-mock-test-persist-resume-fails-clearly ()
  "Using a suspended process that cannot reconnect signals a clear error."
  (tramp-rpc-mock-test--with-persist ((relay "persist-relay"))
    (let ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/"))
          attempted)
      (tramp-rpc-mock-test--track-relay relay vec 7 nil)
      (process-put relay :tramp-rpc-suspended t)
      (cl-letf (((symbol-function 'tramp-rpc--persist-reconcile)
                 (lambda (v) (setq attempted v))))
        (let ((err (should-error (tramp-rpc--persist-resume relay)
                                 :type 'remote-file-error)))
          (should (string-match-p "suspended" (cadr err)))))
      (should (equal attempted vec))
      (cl-letf (((symbol-function 'tramp-rpc--persist-reconcile)
                 (lambda (_v) (process-put relay :tramp-rpc-suspended nil))))
        (should-not (tramp-rpc--persist-resume relay))))))

(ert-deftest tramp-rpc-mock-test-persist-discard-suspended-processes ()
  "Explicit cleanup deletes suspended relays and stops reconnecting."
  (tramp-rpc-mock-test--with-persist ((relay "persist-relay"))
    (let ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/"))
          (timer (run-at-time 600 nil #'ignore)))
      (tramp-rpc-mock-test--track-relay relay vec 7 nil)
      (process-put relay :tramp-rpc-suspended t)
      (puthash (tramp-rpc--connection-key vec) (list :vec vec :timer timer)
               tramp-rpc--persist-reconnects)
      (tramp-rpc--discard-suspended-processes vec)
      (should-not (process-live-p relay))
      (should-not (gethash relay tramp-rpc--managed-processes))
      (should-not (memq timer timer-list))
      (should (zerop (hash-table-count tramp-rpc--persist-reconnects))))))

(ert-deftest tramp-rpc-mock-test-persist-reconnect-tick-stops-without-relays ()
  "Reconnection ends once no suspended relay remains."
  (let ((tramp-rpc--managed-processes (make-hash-table :test 'eq))
        (tramp-rpc--persist-reconnects (make-hash-table :test 'equal))
        (vec (tramp-dissect-file-name "/rpc:persist:/tmp/")))
    (puthash (tramp-rpc--connection-key vec) (list :vec vec :attempt 0)
             tramp-rpc--persist-reconnects)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest _) (error "Must not probe"))))
      (tramp-rpc--persist-reconnect-tick (tramp-rpc--connection-key vec)))
    (should (zerop (hash-table-count tramp-rpc--persist-reconnects)))))

(ert-deftest tramp-rpc-mock-test-persist-schedule-backs-off ()
  "Reconnect delays follow `tramp-rpc-persist-reconnect-delays'."
  (let ((tramp-rpc--persist-reconnects (make-hash-table :test 'equal))
        (tramp-rpc-persist-reconnect-delays '(1 2 3))
        (vec (tramp-dissect-file-name "/rpc:persist:/tmp/"))
        delays)
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (delay &rest _) (push delay delays) 'timer)))
      (dolist (attempt '(0 1 2 5))
        (clrhash tramp-rpc--persist-reconnects)
        (tramp-rpc--persist-schedule-reconnect vec attempt))
      ;; A pending attempt is not scheduled twice.
      (tramp-rpc--persist-schedule-reconnect vec 0))
    (should (equal (nreverse delays) '(1 2 3 3)))))

(ert-deftest tramp-rpc-mock-test-persist-server-args ()
  "Persistent servers get a short session ID per Emacs, host and build."
  (let ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/"))
        (tramp-rpc-persist-idle-timeout 3600))
    (let ((tramp-rpc-persist-processes nil))
      (should-not (tramp-rpc--persist-server-args vec "/bin/a")))
    (let* ((tramp-rpc-persist-processes t)
           (args (tramp-rpc--persist-server-args vec "/bin/a"))
           (sid (nth 1 args)))
      (should (equal (car args) "--connect"))
      (should (equal (nthcdr 2 args) '("--idle-timeout" "3600")))
      (should (string-match-p "\\`[0-9a-f]\\{12\\}-[0-9a-f]\\{6\\}-[0-9a-f]\\{6\\}\\'" sid))
      (should-not (equal sid (nth 1 (tramp-rpc--persist-server-args vec "/bin/b"))))
      (should-not (equal sid (nth 1 (tramp-rpc--persist-server-args
                                     (tramp-dissect-file-name "/rpc:other:/tmp/")
                                     "/bin/a")))))))

(defmacro tramp-rpc-mock-test--with-session-dir (dir &rest body)
  "Run BODY with an empty session directory bound to DIR and no session ID."
  (declare (indent 1))
  `(let* ((,dir (file-name-as-directory
                 (make-temp-file "tramp-rpc-sessions-" t)))
          (tramp-rpc-persist-session-directory ,dir)
          (tramp-rpc--session-uuid nil))
     (unwind-protect (progn ,@body)
       (delete-directory ,dir t))))

(ert-deftest tramp-rpc-mock-test-persist-session-id-is-recorded ()
  "The session ID is claimed once and recorded with this Emacs as owner."
  (tramp-rpc-mock-test--with-session-dir dir
    (let ((uuid (tramp-rpc--session-uuid)))
      (should (string-match-p "\\`[0-9a-f]\\{12\\}\\'" uuid))
      (should (equal (tramp-rpc--session-uuid) uuid))
      (should (equal (directory-files dir nil "\\`[^.]") (list uuid)))
      (should (equal (with-temp-buffer
                       (insert-file-contents (expand-file-name uuid dir))
                       (buffer-string))
                     (format "%d %s\n" (emacs-pid) (tramp-rpc--local-host-id)))))))

(ert-deftest tramp-rpc-mock-test-persist-session-id-of-exited-emacs-is-reused ()
  "A new Emacs takes over the session ID of an Emacs that is gone."
  (tramp-rpc-mock-test--with-session-dir dir
    (let ((file (expand-file-name "0123456789ab" dir))
          (dead (let ((p (start-process "tramp-rpc-dead" nil "true")))
                  (while (process-live-p p) (accept-process-output p 0.05))
                  (process-id p))))
      (write-region (format "%d %s\n" dead (tramp-rpc--local-host-id)) nil file nil 'silent)
      (should (equal (tramp-rpc--session-uuid) "0123456789ab"))
      (should (equal (directory-files dir nil "\\`[^.]") '("0123456789ab")))
      (should (string-prefix-p (format "%d " (emacs-pid))
                               (with-temp-buffer
                                 (insert-file-contents file)
                                 (buffer-string))))
      (should (string-prefix-p "0123456789ab-"
                               (tramp-rpc--persist-session-prefix
                                (tramp-dissect-file-name "/rpc:persist:/tmp/")))))))

(ert-deftest tramp-rpc-mock-test-persist-session-id-of-running-emacs-is-kept ()
  "The session ID of a running Emacs, or of another host, is never taken."
  (tramp-rpc-mock-test--with-session-dir dir
    (write-region (format "%d %s\n" (emacs-pid) (tramp-rpc--local-host-id))
                  nil (expand-file-name "aaaaaaaaaaaa" dir) nil 'silent)
    (write-region "1 some-other-host\n"
                  nil (expand-file-name "bbbbbbbbbbbb" dir) nil 'silent)
    (let ((uuid (tramp-rpc--session-uuid)))
      (should-not (member uuid '("aaaaaaaaaaaa" "bbbbbbbbbbbb")))
      (should (equal (directory-files dir nil "\\`[^.]")
                     (sort (list "aaaaaaaaaaaa" "bbbbbbbbbbbb" uuid) #'string<))))))

(ert-deftest tramp-rpc-mock-test-persist-session-id-from-remote-buffer ()
  "Claiming from a remote `default-directory' checks owners locally."
  (tramp-rpc-mock-test--with-session-dir dir
    (write-region (format "%d %s\n" (emacs-pid) (tramp-rpc--local-host-id))
                  nil (expand-file-name "aaaaaaaaaaaa" dir) nil 'silent)
    (let ((default-directory "/rpc:persist:/tmp/"))
      (cl-letf (((symbol-function 'tramp-rpc-file-name-handler)
                 (lambda (operation &rest _)
                   (error "Remote %s while claiming a session" operation))))
        (should-not (equal (tramp-rpc--session-uuid) "aaaaaaaaaaaa"))))))

(ert-deftest tramp-rpc-mock-test-persist-session-id-includes-protocol-revision ()
  "Bumping `tramp-rpc-protocol-revision' changes the daemon session ID for the same path."
  (let* ((vec (tramp-dissect-file-name "/rpc:persist-rev:/tmp/"))
         (tramp-rpc--session-uuid "0123456789ab")
         (id1 (let ((tramp-rpc-protocol-revision 1))
                (tramp-rpc--persist-session-id vec "/usr/local/bin/tramp-rpc-server")))
         (id2 (let ((tramp-rpc-protocol-revision 2))
                (tramp-rpc--persist-session-id vec "/usr/local/bin/tramp-rpc-server"))))
    (should-not (equal id1 id2))
    (should (string-prefix-p (tramp-rpc--persist-session-prefix vec) id1))
    (should (string-prefix-p (tramp-rpc--persist-session-prefix vec) id2))))

(ert-deftest tramp-rpc-mock-test-persist-session-id-without-directory ()
  "An unwritable session directory still yields a fresh session ID."
  (let ((tramp-rpc-persist-session-directory "/dev/null/sessions/")
        (tramp-rpc--session-uuid nil)
        (inhibit-message t))
    (should (string-match-p "\\`[0-9a-f]\\{12\\}\\'" (tramp-rpc--session-uuid)))))

(ert-deftest tramp-rpc-mock-test-persist-explicit-disconnect-shuts-down-daemon ()
  "An explicit disconnect of a persistent transport stops its daemon."
  (tramp-rpc-mock-test--with-persist ((transport "persist-transport"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist:/tmp/"))
           (conn (tramp-rpc-mock-test--transport transport vec nil t))
           (tramp-rpc--connections (make-hash-table :test 'equal))
           (tramp-rpc-transport-terminate-functions nil)
           (tramp-rpc-transport-cleanup-functions nil)
           methods)
      (puthash (tramp-rpc--connection-key vec) conn tramp-rpc--connections)
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (_vec method &rest _) (push method methods) t)))
        (tramp-rpc--cleanup-connection-generation
         transport vec "explicit disconnect\n" :explicit-disconnect t))
      (should (equal methods '("daemon.shutdown"))))))

;; Output acknowledgements

(ert-deftest tramp-rpc-mock-test-persist-acks-are-batched ()
  "Received output and exits are acknowledged in one batched request."
  (let* ((vec (tramp-dissect-file-name "/rpc:ack-host:/tmp/"))
         (transport (make-pipe-process :name "tramp-rpc-ack-transport" :noquery t))
         (relay (make-pipe-process :name "tramp-rpc-ack-relay" :noquery t))
         (conn (tramp-rpc--make-connection :process transport :vec vec))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--persist-acks (make-hash-table :test 'eq))
         (tramp-rpc--persist-ack-timer nil)
         calls)
    (unwind-protect
        (progn
          (process-put transport :tramp-rpc-persistent t)
          (tramp-rpc--attach-connection conn)
          (tramp-rpc--track-managed-process relay vec 4 conn 'pipe)
          (cl-letf (((symbol-function 'tramp-rpc--call-async)
                     (lambda (_vec method params _callback &optional connection)
                       (push (list method params connection) calls))))
            (tramp-rpc--persist-note-received relay 3 nil)
            (tramp-rpc--persist-note-received relay 5 nil)
            (tramp-rpc--persist-note-received relay nil t)
            (should (timerp tramp-rpc--persist-ack-timer))
            (cancel-timer tramp-rpc--persist-ack-timer)
            (tramp-rpc--persist-send-acks))
          (should (equal calls
                         `(("process.ack"
                            ((processes . [((pid . 4) (seq . 5) (exit . t))]))
                            ,conn))))
          (should-not tramp-rpc--persist-ack-timer))
      (when (timerp tramp-rpc--persist-ack-timer)
        (cancel-timer tramp-rpc--persist-ack-timer))
      (dolist (process (list relay transport))
        (delete-process process)))))

(ert-deftest tramp-rpc-mock-test-persist-rejected-acks-are-retried ()
  "Acknowledgements the daemon rejects as busy or that fail to send are retried."
  (let* ((vec (tramp-dissect-file-name "/rpc:ack-host:/tmp/"))
         (transport (make-pipe-process :name "tramp-rpc-ack-transport" :noquery t))
         (relay (make-pipe-process :name "tramp-rpc-ack-relay" :noquery t))
         (conn (tramp-rpc--make-connection :process transport :vec vec))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--persist-acks (make-hash-table :test 'eq))
         (tramp-rpc--persist-ack-timer nil)
         (respond nil)
         calls)
    (cl-flet ((send ()
                (cancel-timer tramp-rpc--persist-ack-timer)
                (setq tramp-rpc--persist-ack-timer nil)
                (tramp-rpc--persist-send-acks)))
      (unwind-protect
          (progn
            (process-put transport :tramp-rpc-persistent t)
            (tramp-rpc--attach-connection conn)
            (tramp-rpc--track-managed-process relay vec 4 conn 'pipe)
            (cl-letf (((symbol-function 'tramp-rpc--call-async)
                       (lambda (_vec _method params callback &optional _connection)
                         (push (alist-get 'processes params) calls)
                         (pcase respond
                           ('busy
                            ;; Newer output arrives while the request is out.
                            (tramp-rpc--persist-note-received relay 7 nil)
                            (funcall callback
                                     `(:error (:code ,tramp-rpc-protocol-error-server-busy
                                                     :message "busy"))))
                           ('send-error (error "Broken pipe"))
                           ('other-error
                            (funcall callback '(:error (:code -32603
                                                        :message "internal"))))
                           (_ (funcall callback '(:result t)))))))
              (tramp-rpc--persist-note-received relay 5 t)
              (setq respond 'busy)
              (send)
              (should (timerp tramp-rpc--persist-ack-timer))
              (setq respond 'send-error)
              (send)
              (should (timerp tramp-rpc--persist-ack-timer))
              (setq respond nil)
              (send)
              (should-not tramp-rpc--persist-ack-timer)
              (tramp-rpc--persist-note-received relay 8 nil)
              (setq respond 'other-error)
              (send)
              (should-not tramp-rpc--persist-ack-timer))
            (should (equal (nreverse calls)
                           '([((pid . 4) (seq . 5) (exit . t))]
                             [((pid . 4) (seq . 7) (exit . t))]
                             [((pid . 4) (seq . 7) (exit . t))]
                             [((pid . 4) (seq . 8))]))))
        (when (timerp tramp-rpc--persist-ack-timer)
          (cancel-timer tramp-rpc--persist-ack-timer))
        (dolist (process (list relay transport))
          (delete-process process))))))

(ert-deftest tramp-rpc-mock-test-timers-survive-suspended-rpc-waits ()
  "Timers scheduled inside RPC waits, even nested ones, still run later."
  (let ((ran nil) timer)
    (tramp-rpc--with-suspended-timers-preserving-process-timers
      (tramp-rpc--with-suspended-timers-preserving-process-timers
        (setq timer (tramp-rpc--run-at-time 0 (lambda () (push 'inner ran)))))
      (tramp-rpc--run-at-time 0 (lambda () (push 'outer ran)))
      (tramp-rpc--run-at-time 0 (lambda () (push 'unwanted ran)) #'ignore))
    (should (memq timer timer-list))
    (let ((deadline (+ (float-time) 2)))
      (while (and (< (length ran) 2) (< (float-time) deadline))
        (accept-process-output nil 0.05)))
    (should (equal (sort (copy-sequence ran) #'string<) '(inner outer)))))

(ert-deftest tramp-rpc-mock-test-persist-ack-timer-survives-rpc-wait ()
  "Output received during an RPC wait is still acknowledged afterwards."
  (let* ((vec (tramp-dissect-file-name "/rpc:ack-host:/tmp/"))
         (transport (make-pipe-process :name "tramp-rpc-ack-transport" :noquery t))
         (relay (make-pipe-process :name "tramp-rpc-ack-relay" :noquery t))
         (conn (tramp-rpc--make-connection :process transport :vec vec))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--persist-acks (make-hash-table :test 'eq))
         (tramp-rpc--persist-ack-timer nil)
         (tramp-rpc--persist-ack-delay 0)
         calls)
    (unwind-protect
        (progn
          (process-put transport :tramp-rpc-persistent t)
          (tramp-rpc--attach-connection conn)
          (tramp-rpc--track-managed-process relay vec 4 conn 'pipe)
          (cl-letf (((symbol-function 'tramp-rpc--call-async)
                     (lambda (_vec method params _callback &optional _connection)
                       (push (list method params) calls))))
            (tramp-rpc--with-suspended-timers-preserving-process-timers
              (tramp-rpc--persist-note-received relay 3 nil))
            (let ((deadline (+ (float-time) 2)))
              (while (and (not calls) (< (float-time) deadline))
                (accept-process-output nil 0.05)))
            (should (equal calls
                           '(("process.ack"
                              ((processes . [((pid . 4) (seq . 3))]))))))
            (should-not tramp-rpc--persist-ack-timer)))
      (when (timerp tramp-rpc--persist-ack-timer)
        (cancel-timer tramp-rpc--persist-ack-timer))
      (dolist (process (list relay transport))
        (delete-process process)))))

(ert-deftest tramp-rpc-mock-test-persist-reconnect-timer-survives-rpc-wait ()
  "A reconnect scheduled during an RPC wait still fires after it."
  (let* ((vec (tramp-dissect-file-name "/rpc:reconnect-wait:/tmp/"))
         (key (tramp-rpc--connection-key vec))
         (tramp-rpc--persist-reconnects (make-hash-table :test 'equal))
         (tramp-rpc-persist-reconnect-delays '(0))
         ticked)
    (cl-letf (((symbol-function 'tramp-rpc--persist-reconnect-tick)
               (lambda (k) (setq ticked k))))
      (unwind-protect
          (progn
            (tramp-rpc--with-suspended-timers-preserving-process-timers
              (tramp-rpc--persist-schedule-reconnect vec))
            (let ((deadline (+ (float-time) 2)))
              (while (and (not ticked) (< (float-time) deadline))
                (accept-process-output nil 0.05)))
            (should (equal ticked key)))
        (tramp-rpc--persist-cancel-reconnect vec)))))

(ert-deftest tramp-rpc-mock-test-persist-no-acks-for-suspended-or-plain ()
  "Nothing is acknowledged without a live persistent transport."
  (let* ((vec (tramp-dissect-file-name "/rpc:ack-host:/tmp/"))
         (plain (make-pipe-process :name "tramp-rpc-ack-plain" :noquery t))
         (suspended (make-pipe-process :name "tramp-rpc-ack-suspended" :noquery t))
         (direct (make-pipe-process :name "tramp-rpc-ack-direct" :noquery t))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--persist-acks (make-hash-table :test 'eq))
         (tramp-rpc--persist-ack-timer nil))
    (unwind-protect
        (progn
          (let ((plain-conn (tramp-rpc--make-connection :process plain :vec vec)))
            (tramp-rpc--attach-connection plain-conn)
            (tramp-rpc--track-managed-process suspended vec 1 nil 'pipe)
            (tramp-rpc--track-managed-process direct vec 2 plain-conn 'pipe))
          (tramp-rpc--persist-note-received suspended 1 t)
          (tramp-rpc--persist-note-received direct 1 t)
          (should (zerop (hash-table-count tramp-rpc--persist-acks)))
          (should-not tramp-rpc--persist-ack-timer))
      (dolist (process (list plain suspended direct))
        (delete-process process)))))

(ert-deftest tramp-rpc-mock-test-persist-acks-skip-dead-transport ()
  "Acknowledgements for a transport that died meanwhile are dropped."
  (let* ((vec (tramp-dissect-file-name "/rpc:ack-host:/tmp/"))
         (transport (make-pipe-process :name "tramp-rpc-ack-dead" :noquery t))
         (relay (make-pipe-process :name "tramp-rpc-ack-dead-relay" :noquery t))
         (conn (tramp-rpc--make-connection :process transport :vec vec))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--persist-acks (make-hash-table :test 'eq))
         (tramp-rpc--persist-ack-timer nil)
         calls)
    (unwind-protect
        (progn
          (process-put transport :tramp-rpc-persistent t)
          (tramp-rpc--attach-connection conn)
          (tramp-rpc--track-managed-process relay vec 4 conn 'pipe)
          (tramp-rpc--persist-note-received relay 2 nil)
          (cancel-timer tramp-rpc--persist-ack-timer)
          (setf (tramp-rpc-connection-transport-dead conn) t)
          (cl-letf (((symbol-function 'tramp-rpc--call-async)
                     (lambda (&rest args) (push args calls))))
            (tramp-rpc--persist-send-acks))
          (should-not calls)
          (should (zerop (hash-table-count tramp-rpc--persist-acks))))
      (dolist (process (list relay transport))
        (delete-process process)))))

;; Reconnecting after a network blip

(ert-deftest tramp-rpc-mock-test-transport-loss-keeps-host-identity ()
  "Losing a transport keeps home and system.info; explicit cleanup drops them."
  (dolist (case '((:transport-death . t) (:timeout . t) (:protocol-error . t)
                  (:explicit-disconnect . nil)))
    (ert-info ((format "reason %S" (car case)))
      (let* ((vec (tramp-dissect-file-name "/rpc:thinckley@identity-host:/tmp/"))
             (transport (make-pipe-process :name "tramp-rpc-identity" :noquery t))
             (conn (tramp-rpc--make-connection :process transport :vec vec))
             (tramp-rpc--connections (make-hash-table :test 'equal)))
        (unwind-protect
            (progn
              (puthash (tramp-rpc--connection-key vec) conn tramp-rpc--connections)
              (tramp-rpc--attach-connection conn)
              (tramp-rpc--cache-system-info
               vec '((uid . 1000) (gid . 100) (home . "/home/thinckley") (os . "linux")))
              (tramp-rpc--claim-connection-generation transport vec "gone\n" (car case))
              (should-not (tramp-rpc--get-connection vec))
              (should (equal (and (tramp-get-connection-property vec "~" nil) t)
                             (cdr case)))
              (should (equal (and (tramp-rpc--cached-system-info vec) t) (cdr case)))
              (should (equal (and (tramp-get-connection-property vec "~thinckley" nil) t)
                             (cdr case))))
          (delete-process transport)
          (tramp-flush-connection-properties vec))))))

(ert-deftest tramp-rpc-mock-test-controlmaster-wait-has-a-working-deadline ()
  "The ControlMaster wait gives up on its own; ssh output pushes it back."
  (let* ((buffer (generate-new-buffer " *tramp-rpc-cm-deadline*"))
         (proc (make-pipe-process :name "tramp-rpc-cm-deadline" :buffer buffer
                                  :noquery t))
         (tramp-rpc--controlmaster-socket-path
          (make-temp-name (expand-file-name "trpc-no-socket-" temporary-file-directory)))
         (tramp-rpc--controlmaster-output-size nil)
         (tramp-rpc--controlmaster-deadline nil))
    (unwind-protect
        (progn
          ;; First pass: arms the deadline and waits briefly, no spin.
          (let ((start (float-time)))
            (should-not (catch 'tramp-action
                          (tramp-rpc--action-controlmaster-established proc nil)))
            (should (>= (- (float-time) start) 0.04)))
          (should (> tramp-rpc--controlmaster-deadline (+ (float-time) 50)))
          ;; Quiet past the deadline: give up.
          (setq tramp-rpc--controlmaster-deadline (- (float-time) 1))
          (should (eq (catch 'tramp-action
                        (tramp-rpc--action-controlmaster-established proc nil))
                      'timeout))
          ;; Output (a prompt being answered) pushes the deadline back.
          (setq tramp-rpc--controlmaster-deadline (- (float-time) 1))
          (with-current-buffer buffer (insert "Password: "))
          (should-not (catch 'tramp-action
                        (tramp-rpc--action-controlmaster-established proc nil)))
          ;; The socket appearing still wins.
          (with-temp-file tramp-rpc--controlmaster-socket-path)
          (should (eq (catch 'tramp-action
                        (tramp-rpc--action-controlmaster-established proc nil))
                      'ok)))
      (delete-process proc)
      (kill-buffer buffer)
      (ignore-errors (delete-file tramp-rpc--controlmaster-socket-path)))))

(ert-deftest tramp-rpc-mock-test-ssh-attempts-are-bounded ()
  "Every SSH connection tramp-rpc starts carries a connect timeout."
  (let ((tramp-rpc-ssh-options nil))
    (should (member "ConnectTimeout=10" (tramp-rpc--ssh-option-args))))
  (let ((tramp-rpc-ssh-options '("ConnectTimeout=30")))
    ;; SSH uses the first value: the user's wins.
    (let ((args (tramp-rpc--ssh-option-args)))
      (should (< (cl-position "ConnectTimeout=30" args :test #'equal)
                 (cl-position "ConnectTimeout=10" args :test #'equal))))))

(defun tramp-rpc-mock-test--run-probe (master-pid-fn)
  "Probe a host whose ssh creates the socket and keeps running.
MASTER-PID-FN is called with the probe process and returns the PID of the
master answering on the socket.  Return (RESULT PROBE OWNED-ENTRY), and
leave the probe process for the caller to delete."
  (let* ((vec (tramp-dissect-file-name "/rpc:probe-foreground:/tmp/"))
         (dir (make-temp-file "tramp-rpc-probe" t))
         (socket (expand-file-name "socket" dir))
         (tramp-rpc-use-controlmaster t)
         (tramp-rpc--owned-controlmasters (make-hash-table :test 'equal))
         (tramp-rpc--probe-timeout 10)
         (tramp-rpc--probe-foreign-master-grace 0.5)
         (result 'pending)
         probe)
    (unwind-protect
        (cl-letf (((symbol-function 'tramp-rpc--controlmaster-socket-path)
                   (lambda (_vec) socket))
                  ((symbol-function 'tramp-rpc--ensure-controlmaster-directory) #'ignore)
                  ((symbol-function 'tramp-rpc--controlmaster-active-p)
                   (lambda (_vec) (file-exists-p socket)))
                  ((symbol-function 'tramp-rpc--controlmaster-master-pid)
                   (lambda (_vec)
                     (and (file-exists-p socket) (funcall master-pid-fn probe))))
                  ;; Like `ssh -N' with ControlPersist no, or one that lost the
                  ;; socket to another master: keeps running in the foreground.
                  ((symbol-function 'tramp-rpc--ssh-probe-command)
                   (lambda (_vec _socket-path)
                     (list "sh" "-c" (format "sleep 0.3; : > %s; exec sleep 30"
                                             (shell-quote-argument socket))))))
          (setq probe (tramp-rpc--start-reachability-probe
                       vec (lambda (reachable) (setq result reachable))))
          (let ((deadline (+ (float-time) 5)))
            (while (and (eq result 'pending) (< (float-time) deadline))
              (accept-process-output nil 0.1)))
          (list result probe (gethash socket tramp-rpc--owned-controlmasters)))
      (delete-directory dir t))))

(ert-deftest tramp-rpc-mock-test-persist-probe-succeeds-with-foreground-master ()
  "With ControlPersist no the probe reports success while its master runs on."
  (pcase-let ((`(,result ,probe ,owned)
               (tramp-rpc-mock-test--run-probe #'process-id)))
    (unwind-protect
        (progn
          (should (eq result t))
          (should (process-live-p probe))
          (should (eq (car owned) probe)))
      (when (process-live-p probe) (delete-process probe)))))

(ert-deftest tramp-rpc-mock-test-persist-probe-uses-foreign-master-unowned ()
  "A probe that lost the socket to another master uses it without owning it."
  (pcase-let ((`(,result ,probe ,owned)
               (tramp-rpc-mock-test--run-probe
                (lambda (probe) (1+ (process-id probe))))))
    (unwind-protect
        (progn
          (should (eq result t))
          (should-not (process-live-p probe))
          (should-not owned))
      (when (process-live-p probe) (delete-process probe)))))

(ert-deftest tramp-rpc-mock-test-persist-probe-honors-user-ssh-options ()
  "Probe SSH command places user `tramp-rpc-ssh-options' before defaults."
  (let* ((vec (tramp-dissect-file-name "/rpc:probe-opts:/tmp/"))
         (tramp-rpc-ssh-options '("ConnectTimeout=30"))
         (cmd (tramp-rpc--ssh-probe-command vec)))
    (should (< (cl-position "ConnectTimeout=30" cmd :test #'equal)
               (cl-position "ConnectTimeout=10" cmd :test #'equal)))))

(ert-deftest tramp-rpc-mock-test-persist-suspend-preserves-queued-stdin ()
  "Queued stdin writes survive transport loss and replay after reattach."
  (tramp-rpc-mock-test--with-persist ((old "persist-old")
                                      (new "persist-new")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist-stdin:/tmp/"))
           (old-conn (tramp-rpc-mock-test--transport old vec :transport-death t))
           (new-conn (tramp-rpc-mock-test--transport new vec nil t))
           (sent nil))
      (tramp-rpc-mock-test--track-relay relay vec 7 old)
      (setf (tramp-rpc-remote-process-connection (tramp-rpc--remote-process relay)) old-conn)
      (let ((qkey (tramp-rpc--process-write-queue-key vec 7 old)))
        (setf (tramp-rpc-remote-process-write-queue-key (tramp-rpc--remote-process relay)) qkey)
        (puthash qkey
                 (tramp-rpc--make-write-queue
                  :vec vec :pid 7 :connection old-conn
                  :connection-process old :owner-process relay
                  :current "first\n" :current-seq 1
                  :pending (tramp-rpc--fifo-push
                            nil (list :vec vec :pid 7 :data "second\n" :seq 2))
                  :writing t)
                 tramp-rpc--process-write-queues))
      (cl-letf (((symbol-function 'tramp-rpc--persist-schedule-reconnect) #'ignore))
        (tramp-rpc--cleanup-managed-processes vec old))
      (should (process-get relay :tramp-rpc-suspended))
      (should (= 2 (length (process-get relay :tramp-rpc-suspended-writes))))
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (_vec _method _params _conn) '((missing . []))))
                ((symbol-function 'tramp-rpc--get-connection)
                 (lambda (_vec) new-conn))
                ((symbol-function 'tramp-rpc--call-async)
                 (lambda (_vec method params cb _conn)
                   (when (equal method "process.write")
                     (push (cons (alist-get 'seq params)
                                 (tramp-rpc--binary-bytes (alist-get 'data params)))
                           sent))
                   (funcall cb '(:result t)))))
        (tramp-rpc--reattach-persisted-processes vec new-conn))
      (should-not (process-get relay :tramp-rpc-suspended-writes))
      (should (equal (nreverse sent) '((1 . "first\n") (2 . "second\n")))))))

(ert-deftest tramp-rpc-mock-test-persist-failed-replay-keeps-every-write ()
  "A replay that fails part way keeps all saved writes, in order, once each."
  (tramp-rpc-mock-test--with-persist ((old "persist-old")
                                      (new "persist-new")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist-replay:/tmp/"))
           (old-conn (tramp-rpc-mock-test--transport old vec :transport-death t))
           (new-conn (tramp-rpc-mock-test--transport new vec nil t))
           (fail t)
           sent)
      (tramp-rpc-mock-test--track-relay relay vec 7 old)
      (setf (tramp-rpc-remote-process-connection (tramp-rpc--remote-process relay))
            old-conn)
      (cl-letf (((symbol-function 'tramp-rpc--persist-schedule-reconnect) #'ignore))
        (tramp-rpc--cleanup-managed-processes vec old))
      (process-put relay :tramp-rpc-suspended-writes
                   (list (list :vec vec :pid 7 :data "AAA" :seq 1)
                         (list :vec vec :pid 7 :data "BBB" :seq 2)))
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (_vec _method _params _conn) '((missing . []))))
                ((symbol-function 'tramp-rpc--get-connection)
                 (lambda (_vec) new-conn))
                ((symbol-function 'tramp-rpc--persist-schedule-reconnect) #'ignore)
                ((symbol-function 'tramp-rpc--call-async)
                 (lambda (_vec method params cb _conn)
                   (when (equal method "process.write")
                     (when fail
                       (signal 'remote-file-error '("Connection lost")))
                     (push (cons (alist-get 'seq params)
                                 (tramp-rpc--binary-bytes (alist-get 'data params)))
                           sent))
                   (funcall cb '(:result t)))))
        (should-error (tramp-rpc--reattach-persisted-processes vec new-conn)
                      :type 'remote-file-error)
        (should (process-get relay :tramp-rpc-suspended))
        (should (equal (mapcar (lambda (item)
                                 (cons (plist-get item :seq) (plist-get item :data)))
                               (process-get relay :tramp-rpc-suspended-writes))
                       '((1 . "AAA") (2 . "BBB"))))
        (setq fail nil)
        (tramp-rpc--reattach-persisted-processes vec new-conn))
      (should-not (process-get relay :tramp-rpc-suspended-writes))
      (should (equal (nreverse sent) '((1 . "AAA") (2 . "BBB")))))))

(ert-deftest tramp-rpc-mock-test-persist-reattach-thrown-out-is-retried ()
  "A throw out of the reattach call, as from `while-no-input', retries it.
The relays are suspended again with their saved writes, and a reconnect
is scheduled."
  (tramp-rpc-mock-test--with-persist ((old "persist-old")
                                      (new "persist-new")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist-throw:/tmp/"))
           (old-conn (tramp-rpc-mock-test--transport old vec :transport-death t))
           (new-conn (tramp-rpc-mock-test--transport new vec nil t))
           scheduled)
      (tramp-rpc-mock-test--track-relay relay vec 7 old)
      (setf (tramp-rpc-remote-process-connection (tramp-rpc--remote-process relay))
            old-conn)
      (cl-letf (((symbol-function 'tramp-rpc--persist-schedule-reconnect) #'ignore))
        (tramp-rpc--cleanup-managed-processes vec old))
      (process-put relay :tramp-rpc-suspended-writes
                   (list (list :vec vec :pid 7 :data "AAA" :seq 1)))
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (&rest _) (throw 'input-arrived t)))
                ((symbol-function 'tramp-rpc--persist-schedule-reconnect)
                 (lambda (v &rest _) (setq scheduled v))))
        (should (eq (catch 'input-arrived
                      (tramp-rpc--reattach-persisted-processes vec new-conn)
                      nil)
                    t)))
      (should (process-get relay :tramp-rpc-suspended))
      (should (equal (process-get relay :tramp-rpc-suspended-writes)
                     (list (list :vec vec :pid 7 :data "AAA" :seq 1))))
      (should (eq scheduled vec)))))

(ert-deftest tramp-rpc-mock-test-persist-failed-reattach-keeps-newer-attachment ()
  "A failing reattach leaves alone a relay a nested one moved to a newer connection."
  (tramp-rpc-mock-test--with-persist ((old "persist-old")
                                      (new "persist-new")
                                      (newer "persist-newer")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist-nested:/tmp/"))
           (old-conn (tramp-rpc-mock-test--transport old vec :transport-death t))
           (new-conn (tramp-rpc-mock-test--transport new vec nil t))
           (newer-conn (tramp-rpc-mock-test--transport newer vec nil t)))
      (tramp-rpc-mock-test--track-relay relay vec 7 old)
      (setf (tramp-rpc-remote-process-connection (tramp-rpc--remote-process relay))
            old-conn)
      (cl-letf (((symbol-function 'tramp-rpc--persist-schedule-reconnect) #'ignore))
        (tramp-rpc--cleanup-managed-processes vec old))
      (cl-letf (((symbol-function 'tramp-rpc--persist-schedule-reconnect) #'ignore)
                ((symbol-function 'tramp-rpc--call)
                 (lambda (_vec _method _params conn)
                   (when (eq conn new-conn)
                     ;; A sentinel inside the wait reattaches to a newer
                     ;; connection before this request fails.
                     (tramp-rpc--attach-relay relay newer-conn)
                     (error "Request timed out"))
                   '((missing . [])))))
        (should-error (tramp-rpc--reattach-persisted-processes vec new-conn)))
      (should-not (process-get relay :tramp-rpc-suspended))
      (should (eq (tramp-rpc-remote-process-connection (tramp-rpc--remote-process relay))
                  newer-conn)))))

(ert-deftest tramp-rpc-mock-test-persist-stale-write-callback-ignores-new-queue ()
  "A response for a replaced queue does not advance its same-key successor.
Otherwise two writes are in flight at once and one can be lost or
overtaken."
  (tramp-rpc-mock-test--with-persist ((transport "persist-transport")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist-stale:/tmp/"))
           (conn (tramp-rpc-mock-test--transport transport vec nil t))
           callbacks)
      (tramp-rpc-mock-test--track-relay relay vec 7 transport)
      (cl-letf (((symbol-function 'tramp-rpc--get-connection)
                 (lambda (_vec) conn))
                ((symbol-function 'tramp-rpc--call-async)
                 (lambda (_vec method params cb _conn)
                   (when (equal method "process.write")
                     (push (cons (alist-get 'seq params) cb) callbacks)))))
        (tramp-rpc--write-remote-process vec 7 "A" relay)
        (let ((stale (cdr (assq 1 callbacks))))
          ;; A failed reattach on the same live connection suspends and
          ;; reattaches the relay, giving it a new queue with the same key.
          (tramp-rpc--suspend-relay relay (gethash relay tramp-rpc--managed-processes))
          (tramp-rpc--attach-relay relay conn)
          (tramp-rpc--flush-suspended-writes relay)
          (tramp-rpc--write-remote-process vec 7 "B" relay)
          (should (equal (mapcar #'car callbacks) '(1 1)))
          (funcall stale '(:result t))
          (funcall stale '(:error (:code -32005 :message "busy")))
          (let ((deadline (+ (float-time) 0.3)))
            (while (< (float-time) deadline) (accept-process-output nil 0.02)))
          ;; B still waits behind the replayed A.
          (should (equal (mapcar #'car callbacks) '(1 1)))
          (funcall (cdr (car callbacks)) '(:result t))
          (should (equal (mapcar #'car callbacks) '(2 1 1))))))))

(ert-deftest tramp-rpc-mock-test-throw-during-request-send-retires-transport ()
  "A throw out of a blocked request write retires the transport.
The frame may be half written and its callback is gone, so the connection
must not be reused, and its write queue must not wait forever."
  (let* ((vec (tramp-dissect-file-name "/rpc:throw-send:/tmp/"))
         (process (make-pipe-process :name "tramp-rpc-throw-send" :noquery t))
         (conn (tramp-rpc--make-connection :process process :vec vec))
         retired)
    (unwind-protect
        (cl-letf (((symbol-function 'process-send-string)
                   (lambda (&rest _) (throw 'input-arrived t)))
                  ((symbol-function 'tramp-rpc--invalidate-interrupted-connection)
                   (lambda (proc _vec _event) (setq retired proc))))
          (should (eq (catch 'input-arrived
                        (tramp-rpc--send-request-frame conn vec "frame" "send\n")
                        nil)
                      t))
          (should (eq retired process))
          (setq retired nil)
          (cl-letf (((symbol-function 'process-send-string)
                     (lambda (&rest _) (error "Broken pipe"))))
            (should-error (tramp-rpc--send-request-frame conn vec "frame" "send\n")))
          (should-not retired))
      (delete-process process))))

(ert-deftest tramp-rpc-mock-test-persist-resuspended-during-replay-keeps-write ()
  "A relay suspended again while replaying a write keeps that write saved."
  (tramp-rpc-mock-test--with-persist ((old "persist-old")
                                      (new "persist-new")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist-resuspend:/tmp/"))
           (old-conn (tramp-rpc-mock-test--transport old vec :transport-death t))
           (new-conn (tramp-rpc-mock-test--transport new vec nil t))
           (suspended-once nil))
      (tramp-rpc-mock-test--track-relay relay vec 7 old)
      (setf (tramp-rpc-remote-process-connection (tramp-rpc--remote-process relay))
            old-conn)
      (cl-letf (((symbol-function 'tramp-rpc--persist-schedule-reconnect) #'ignore))
        (tramp-rpc--cleanup-managed-processes vec old))
      (process-put relay :tramp-rpc-suspended-writes
                   (list (list :vec vec :pid 7 :data "AAA" :seq 1)
                         (list :vec vec :pid 7 :data "BBB" :seq 2)))
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (_vec _method _params _conn) '((missing . []))))
                ((symbol-function 'tramp-rpc--get-connection)
                 (lambda (_vec) new-conn))
                ((symbol-function 'tramp-rpc--persist-schedule-reconnect) #'ignore)
                ((symbol-function 'tramp-rpc--call-async)
                 (lambda (_vec method _params _cb _conn)
                   ;; The transport dies while the replayed write is sent: the
                   ;; relay is suspended again and the send returns normally.
                   (when (and (equal method "process.write") (not suspended-once))
                     (setq suspended-once t)
                     (tramp-rpc--suspend-relay
                      relay (gethash relay tramp-rpc--managed-processes))))))
        (tramp-rpc--reattach-persisted-processes vec new-conn))
      (should (process-get relay :tramp-rpc-suspended))
      (should (equal (mapcar (lambda (item) (plist-get item :data))
                             (process-get relay :tramp-rpc-suspended-writes))
                     '("AAA" "BBB"))))))

(ert-deftest tramp-rpc-mock-test-persist-failed-send-is-not-replayed ()
  "A write whose send signaled is reported failed and not replayed later.
A caller that retries it would otherwise deliver it twice."
  (tramp-rpc-mock-test--with-persist ((transport "persist-transport")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist-send-error:/tmp/"))
           (conn (tramp-rpc-mock-test--transport transport vec :transport-death t)))
      (tramp-rpc-mock-test--track-relay relay vec 7 transport)
      (cl-letf (((symbol-function 'tramp-rpc--get-connection)
                 (lambda (_vec) conn))
                ((symbol-function 'tramp-rpc--call-async)
                 (lambda (&rest _)
                   (signal 'file-error '("Process no longer connected to pipe")))))
        (should-error (tramp-rpc--write-remote-process vec 7 "AAA" relay)))
      (cl-letf (((symbol-function 'tramp-rpc--persist-schedule-reconnect) #'ignore))
        (tramp-rpc--cleanup-managed-processes vec transport))
      (should (process-get relay :tramp-rpc-suspended))
      (should-not (process-get relay :tramp-rpc-suspended-writes)))))

(ert-deftest tramp-rpc-mock-test-persist-eof-during-replay-goes-last ()
  "EOF sent while saved writes are replayed closes stdin after all of them."
  (tramp-rpc-mock-test--with-persist ((old "persist-old")
                                      (new "persist-new")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist-eof-replay:/tmp/"))
           (old-conn (tramp-rpc-mock-test--transport old vec :transport-death t))
           (new-conn (tramp-rpc-mock-test--transport new vec nil t))
           eof-sent sent)
      (tramp-rpc-mock-test--track-relay relay vec 7 old)
      (setf (tramp-rpc-remote-process-connection (tramp-rpc--remote-process relay))
            old-conn)
      (cl-letf (((symbol-function 'tramp-rpc--persist-schedule-reconnect) #'ignore))
        (tramp-rpc--cleanup-managed-processes vec old))
      (process-put relay :tramp-rpc-write-seq 2)
      (process-put relay :tramp-rpc-suspended-writes
                   (list (list :vec vec :pid 7 :data "AAA" :seq 1)
                         (list :vec vec :pid 7 :data "BBB" :seq 2)))
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (_vec _method _params _conn) '((missing . []))))
                ((symbol-function 'tramp-rpc--get-connection)
                 (lambda (_vec) new-conn))
                ((symbol-function 'tramp-rpc--call-async)
                 (lambda (_vec method params cb _conn)
                   ;; A timer sends EOF while the first saved write is sent.
                   (unless eof-sent
                     (setq eof-sent t)
                     (tramp-rpc--close-remote-stdin vec 7 relay))
                   (push (cons method (alist-get 'seq params)) sent)
                   (funcall cb '(:result t)))))
        (tramp-rpc--reattach-persisted-processes vec new-conn))
      (should-not (process-get relay :tramp-rpc-suspended-writes))
      (should (equal (nreverse sent)
                     '(("process.write" . 1) ("process.write" . 2)
                       ("process.close_stdin" . 3)))))))

(ert-deftest tramp-rpc-mock-test-persist-eof-survives-transport-loss ()
  "EOF waiting on a persistent transport that dies is replayed after the writes."
  (tramp-rpc-mock-test--with-persist ((transport "persist-transport")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist-eof-loss:/tmp/"))
           (conn (tramp-rpc-mock-test--transport transport vec :transport-death t))
           (died nil))
      (tramp-rpc-mock-test--track-relay relay vec 7 transport)
      (cl-letf (((symbol-function 'tramp-rpc--get-connection)
                 (lambda (_vec) (unless died conn)))
                ((symbol-function 'tramp-rpc--call-async) #'ignore)
                ((symbol-function 'tramp-rpc--persist-schedule-reconnect) #'ignore)
                ((symbol-function 'accept-process-output)
                 (lambda (&rest _)
                   (unless died
                     (setq died t)
                     (tramp-rpc--cleanup-managed-processes vec transport)))))
        (tramp-rpc--write-remote-process vec 7 "AAA" relay)
        (should-not (tramp-rpc--close-remote-stdin vec 7 relay)))
      (should (process-get relay :tramp-rpc-suspended))
      (should (equal (mapcar (lambda (item)
                               (list (plist-get item :seq) (plist-get item :data)
                                     (plist-get item :eof)))
                             (process-get relay :tramp-rpc-suspended-writes))
                     '((1 "AAA" nil) (2 nil t)))))))

(ert-deftest tramp-rpc-mock-test-eof-succeeds-when-process-exit-forgets-queue ()
  "EOF succeeds when the process exits and its finished queue is removed.
Closing stdin often ends the process, and its exit removes the queue
while `process-send-eof' still waits."
  (tramp-rpc-mock-test--with-persist ((transport "persist-transport")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:eof-exit:/tmp/"))
           (conn (tramp-rpc-mock-test--transport transport vec nil))
           callback)
      (tramp-rpc-mock-test--track-relay relay vec 7 transport)
      (cl-letf (((symbol-function 'tramp-rpc--get-connection)
                 (lambda (_vec) conn))
                ((symbol-function 'tramp-rpc--call-async)
                 (lambda (_vec _method _params cb _conn) (setq callback cb)))
                ((symbol-function 'accept-process-output)
                 (lambda (&rest _)
                   (when callback
                     (funcall (prog1 callback (setq callback nil)) '(:result t))
                     ;; The child exits on EOF and its relay is released.
                     (tramp-rpc--forget-write-queue
                      relay (gethash relay tramp-rpc--managed-processes))))))
        (should-not (tramp-rpc--close-remote-stdin vec 7 relay))))))

(ert-deftest tramp-rpc-mock-test-eof-timeout-keeps-queue-draining ()
  "An EOF that times out behind a slow write is still sent once it finishes."
  (tramp-rpc-mock-test--with-persist ((transport "persist-transport")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:eof-timeout:/tmp/"))
           (conn (tramp-rpc-mock-test--transport transport vec nil))
           (tramp-rpc-write-queue-drain-timeout 0)
           callbacks)
      (tramp-rpc-mock-test--track-relay relay vec 7 transport)
      (cl-letf (((symbol-function 'tramp-rpc--get-connection)
                 (lambda (_vec) conn))
                ((symbol-function 'tramp-rpc--call-async)
                 (lambda (_vec method _params cb _conn)
                   (push (cons method cb) callbacks))))
        (tramp-rpc--write-remote-process vec 7 "AAA" relay)
        (should-error (tramp-rpc--close-remote-stdin vec 7 relay)
                      :type 'tramp-rpc-process-write-error)
        (funcall (cdr (assoc "process.write" callbacks)) '(:result t))
        (should (assoc "process.close_stdin" callbacks))
        (tramp-rpc--write-remote-process vec 7 "more" relay)))))

(ert-deftest tramp-rpc-mock-test-persist-output-gap-and-early-exit-wait-for-replay ()
  "Output past a missed chunk, and an exit before it, wait for the replay.
Accepting them would move the resume point past the missed chunk, and
the exit would close the relay before it arrives."
  (tramp-rpc-mock-test--with-persist ((transport "persist-transport")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist-gap:/tmp/"))
           (_conn (tramp-rpc-mock-test--transport transport vec nil t))
           (info nil)
           exits)
      (tramp-rpc-mock-test--track-relay relay vec 7 transport :last-seq 1)
      (setq info (gethash relay tramp-rpc--managed-processes))
      (cl-letf (((symbol-function 'tramp-rpc--persist-note-received) #'ignore)
                ((symbol-function 'tramp-rpc--queue-process-output) #'ignore)
                ((symbol-function 'tramp-rpc--queue-process-exit)
                 (lambda (_proc code &rest _) (push code exits))))
        (cl-flet ((output (seq)
                    (tramp-rpc--dispatch-process-notification
                     relay "process.output"
                     `((pid . 7) (seq . ,seq) (stdout . "x"))))
                  (exit (seq)
                    (tramp-rpc--dispatch-process-notification
                     relay "process.exit"
                     `((pid . 7) (seq . ,seq) (exit_code . 0)))))
          (output 3)
          (exit 3)
          (should (= (tramp-rpc-remote-process-last-seq info) 1))
          (should-not exits)
          ;; The reattach replays from the resume point.
          (output 2)
          (output 3)
          (exit 3)
          (should (= (tramp-rpc-remote-process-last-seq info) 3))
          (should (equal exits '(0))))))))

(ert-deftest tramp-rpc-mock-test-persist-late-registration-on-dead-transport-suspends ()
  "A process registered after its persistent transport died is kept for reattach."
  (tramp-rpc-mock-test--with-persist ((transport "persist-transport")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist-late:/tmp/"))
           (conn (tramp-rpc-mock-test--transport transport vec :transport-death t))
           scheduled)
      (tramp-rpc-mock-test--track-relay relay vec 7 transport)
      (setf (tramp-rpc-connection-transport-dead conn) t)
      (cl-letf (((symbol-function 'tramp-rpc--persist-schedule-reconnect)
                 (lambda (v &rest _) (setq scheduled v))))
        (tramp-rpc--register-managed-process relay))
      (should (process-live-p relay))
      (should (process-get relay :tramp-rpc-suspended))
      (should (gethash relay tramp-rpc--managed-processes))
      (should (eq scheduled vec)))))

(ert-deftest tramp-rpc-mock-test-failed-output-chunk-does-not-strand-the-rest ()
  "A chunk that cannot be written does not stop later output and the exit."
  (tramp-rpc-mock-test--with-persist ((transport "persist-transport")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:deliver-error:/tmp/"))
           (_conn (tramp-rpc-mock-test--transport transport vec nil))
           delivered exited)
      (tramp-rpc-mock-test--track-relay relay vec 7 transport)
      (cl-letf (((symbol-function 'tramp-rpc--schedule-process-timer) #'ignore)
                ((symbol-function 'tramp-rpc--deliver-process-output)
                 (lambda (_proc stdout &rest _)
                   (if (equal stdout "bad")
                       (error "Process not running")
                     (push stdout delivered))))
                ((symbol-function 'tramp-rpc--handle-process-exit)
                 (lambda (&rest _) (setq exited t))))
        (tramp-rpc--queue-process-output relay "bad" nil nil)
        (tramp-rpc--queue-process-output relay "good" nil nil)
        (tramp-rpc--queue-process-exit relay 0)
        (tramp-rpc--deliver-pending-output relay))
      (should (equal delivered '("good")))
      (should exited))))

(ert-deftest tramp-rpc-mock-test-persist-write-during-replay-goes-last ()
  "A write made while saved writes are replayed is sent after all of them.
Sending a saved write can run timers.  The daemon skips a sequence number
below one it already wrote, so a timer's write must not overtake the
saved writes still to be replayed."
  (tramp-rpc-mock-test--with-persist ((old "persist-old")
                                      (new "persist-new")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist-replay-timer:/tmp/"))
           (old-conn (tramp-rpc-mock-test--transport old vec :transport-death t))
           (new-conn (tramp-rpc-mock-test--transport new vec nil t))
           (last-seq 0)
           timer-wrote received)
      (tramp-rpc-mock-test--track-relay relay vec 7 old)
      (setf (tramp-rpc-remote-process-connection (tramp-rpc--remote-process relay))
            old-conn)
      (cl-letf (((symbol-function 'tramp-rpc--persist-schedule-reconnect) #'ignore))
        (tramp-rpc--cleanup-managed-processes vec old))
      (process-put relay :tramp-rpc-write-seq 2)
      (process-put relay :tramp-rpc-suspended-writes
                   (list (list :vec vec :pid 7 :data "AAA" :seq 1)
                         (list :vec vec :pid 7 :data "BBB" :seq 2)))
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (_vec _method _params _conn) '((missing . []))))
                ((symbol-function 'tramp-rpc--get-connection)
                 (lambda (_vec) new-conn))
                ((symbol-function 'tramp-rpc--call-async)
                 (lambda (_vec method params cb _conn)
                   (when (equal method "process.write")
                     ;; A timer runs while the first saved write is sent.
                     (unless timer-wrote
                       (setq timer-wrote t)
                       (tramp-rpc--write-remote-process vec 7 "CCC" relay))
                     ;; Like the daemon: a sequence at or below the last one
                     ;; written was already applied.
                     (let ((seq (alist-get 'seq params)))
                       (when (> seq last-seq)
                         (setq last-seq seq)
                         (push (tramp-rpc--binary-bytes (alist-get 'data params))
                               received))))
                   (funcall cb '(:result t)))))
        (tramp-rpc--reattach-persisted-processes vec new-conn))
      (should-not (process-get relay :tramp-rpc-suspended-writes))
      (should (equal (nreverse received) '("AAA" "BBB" "CCC"))))))

(ert-deftest tramp-rpc-mock-test-persist-takeover-replays-queued-stdin ()
  "Writes queued on a replaced live transport are replayed on the new one."
  (tramp-rpc-mock-test--with-persist ((old "persist-old")
                                      (new "persist-new")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist-takeover:/tmp/"))
           (old-conn (tramp-rpc-mock-test--transport old vec nil t))
           (new-conn (tramp-rpc-mock-test--transport new vec nil t))
           (old-key (tramp-rpc--process-write-queue-key vec 7 old))
           sent)
      (tramp-rpc-mock-test--track-relay relay vec 7 old)
      (setf (tramp-rpc-remote-process-connection (tramp-rpc--remote-process relay))
            old-conn
            (tramp-rpc-remote-process-write-queue-key (tramp-rpc--remote-process relay))
            old-key)
      (puthash old-key
               (tramp-rpc--make-write-queue
                :vec vec :pid 7 :connection old-conn
                :connection-process old :owner-process relay
                :current "first\n" :current-seq 1
                :pending (tramp-rpc--fifo-push
                          nil (list :vec vec :pid 7 :data "second\n" :seq 2))
                :writing t)
               tramp-rpc--process-write-queues)
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (_vec _method _params _conn) '((missing . []))))
                ((symbol-function 'tramp-rpc--get-connection)
                 (lambda (_vec) new-conn))
                ((symbol-function 'tramp-rpc--call-async)
                 (lambda (_vec method params cb _conn)
                   (when (equal method "process.write")
                     (push (cons (alist-get 'seq params)
                                 (tramp-rpc--binary-bytes (alist-get 'data params)))
                           sent))
                   (funcall cb '(:result t)))))
        (tramp-rpc--reattach-persisted-processes vec new-conn))
      (should-not (process-get relay :tramp-rpc-suspended))
      (should-not (gethash old-key tramp-rpc--process-write-queues))
      (should (equal (nreverse sent) '((1 . "first\n") (2 . "second\n")))))))

(ert-deftest tramp-rpc-mock-test-persist-exiting-relay-keeps-real-exit-status ()
  "A relay with a pending/received remote exit is not suspended or clobbered to -1."
  (tramp-rpc-mock-test--with-persist ((old "persist-old")
                                      (new "persist-new")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist-exit:/tmp/"))
           (_old-conn (tramp-rpc-mock-test--transport old vec :transport-death t))
           (new-conn (tramp-rpc-mock-test--transport new vec nil t))
           (listed nil))
      (tramp-rpc-mock-test--track-relay relay vec 7 old)
      (setf (tramp-rpc-remote-process-exit-code (tramp-rpc--remote-process relay)) 42)
      (setf (tramp-rpc-remote-process-remote-exited (tramp-rpc--remote-process relay)) t)
      (cl-letf (((symbol-function 'tramp-rpc--persist-schedule-reconnect)
                 (lambda (&rest _) (error "Must not schedule reconnect"))))
        (tramp-rpc--cleanup-managed-processes vec old))
      (should-not (process-get relay :tramp-rpc-suspended))
      (should (equal (tramp-rpc-remote-process-exit-code (tramp-rpc--remote-process relay)) 42))
      (cl-letf (((symbol-function 'tramp-rpc--call)
                 (lambda (_vec _method params _conn)
                   (setq listed (alist-get 'processes params))
                   '((missing . [])))))
        (tramp-rpc--reattach-persisted-processes vec new-conn))
      (should (equal listed []))
      (should (equal (tramp-rpc-remote-process-exit-code (tramp-rpc--remote-process relay)) 42)))))

(ert-deftest tramp-rpc-mock-test-persist-takeover-race-rechecks-claim ()
  "Concurrent session takeover does not steal a file recreated by another Emacs."
  (let* ((dir (make-temp-file "tramp-rpc-session-race" t))
         (file (expand-file-name "deadbeef1234" dir))
         (other-owner (format "%d %s\n" (emacs-pid) (system-name)))
         (orig-rename (symbol-function 'rename-file)))
    (unwind-protect
        (progn
          (with-temp-file file (insert "999999999 other-dead\n"))
          (cl-letf (((symbol-function 'tramp-rpc--session-owner-live-p)
                     (lambda (content) (equal content other-owner)))
                    ((symbol-function 'rename-file)
                     (lambda (src dst &optional ok)
                       ;; Simulate Emacs A finishing takeover before B's rename runs.
                       (when (equal src file)
                         (with-temp-file file (insert other-owner)))
                       (funcall orig-rename src dst ok))))
            (should-not (tramp-rpc--take-over-session file "12345 host\n")))
          ;; Emacs A's owner file must be restored intact.
          (should (equal (with-temp-buffer
                           (insert-file-contents file)
                           (buffer-string))
                         other-owner)))
      (delete-directory dir t))))

(ert-deftest tramp-rpc-mock-test-persist-resume-non-essential-does-not-block ()
  "Writing to a suspended relay under `non-essential' schedules reconnect without blocking."
  (tramp-rpc-mock-test--with-persist ((old "persist-old")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist-noness:/tmp/"))
           (_old-conn (tramp-rpc-mock-test--transport old vec :transport-death t))
           (scheduled nil))
      (tramp-rpc-mock-test--track-relay relay vec 7 old)
      (tramp-rpc--suspend-relay relay (gethash relay tramp-rpc--managed-processes))
      (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                 (lambda (&rest _) (error "Must not block in non-essential")))
                ((symbol-function 'tramp-rpc--persist-schedule-reconnect)
                 (lambda (_v &optional _a) (setq scheduled t))))
        (let ((non-essential t))
          (should-error (tramp-rpc--persist-resume relay)
                        :type 'remote-file-error)))
      (should scheduled))))

(ert-deftest tramp-rpc-mock-test-persist-resume-from-timer-fails-fast ()
  "Calling `tramp-rpc--persist-resume' from a timer with a pending reconnect does not block."
  (tramp-rpc-mock-test--with-persist ((old "persist-old")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist-timer:/tmp/"))
           (key (tramp-rpc--connection-key vec))
           (_old-conn (tramp-rpc-mock-test--transport old vec :transport-death t))
           (ran nil)
           (errored nil)
           (connected nil)
           (dummy-timer (run-at-time 600 nil #'ignore)))
      (unwind-protect
          (progn
            (tramp-rpc-mock-test--track-relay relay vec 7 old)
            (tramp-rpc--suspend-relay relay (gethash relay tramp-rpc--managed-processes))
            (puthash key (list :vec vec :attempt 0 :timer dummy-timer)
                     tramp-rpc--persist-reconnects)
            (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                       (lambda (&rest _)
                         (setq connected t)
                         (error "Must not block from timer"))))
              ;; Emacs clears `this-command' once a command finishes, so an
              ;; idle timer sees nil; a timer inside a running command may
              ;; reconnect synchronously by design.
              (let ((this-command nil))
                (run-at-time
                 0 nil
                 (lambda ()
                   (setq ran t)
                   (condition-case err
                       (tramp-rpc--persist-resume relay)
                     (remote-file-error (setq errored err)))))
                (let ((deadline (+ (float-time) 1.0)))
                  (while (and (not ran) (< (float-time) deadline))
                    (accept-process-output nil 0.01)))))
            (should ran)
            ;; `persist-resume' turns a connect error into the same
            ;; `remote-file-error', so check the connect itself never ran.
            (should-not connected)
            (should errored))
        (cancel-timer dummy-timer)))))

(ert-deftest tramp-rpc-mock-test-persist-kill-suspended-relay-offline-deletes-it ()
  "`signal-process' with SIGKILL on a suspended relay deletes it when offline."
  (tramp-rpc-mock-test--with-persist ((old "persist-old")
                                      (relay "persist-relay"))
    (let* ((vec (tramp-dissect-file-name "/rpc:persist-kill-off:/tmp/"))
           (_old-conn (tramp-rpc-mock-test--transport old vec :transport-death t)))
      (tramp-rpc-mock-test--track-relay relay vec 7 old)
      (tramp-rpc--suspend-relay relay (gethash relay tramp-rpc--managed-processes))
      (cl-letf (((symbol-function 'tramp-rpc--persist-resume)
                 (lambda (_p) (signal 'remote-file-error '("offline")))))
        (should (eql 0 (tramp-rpc-handle-signal-process relay 9))))
      (should-not (process-live-p relay)))))

(provide 'tramp-rpc-mock-tests)
;;; tramp-rpc-mock-tests.el ends here
