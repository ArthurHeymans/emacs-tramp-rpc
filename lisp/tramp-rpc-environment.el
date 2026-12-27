;;; tramp-rpc-environment.el --- Remote process environment for TRAMP-RPC -*- lexical-binding: t; -*-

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

;; This file computes the effective environment for processes run on a
;; remote host: the remote PATH (from `tramp-remote-path' and the login
;; shell), TRAMP's remote process environment, the caller's environment,
;; and direnv variables for the process directory.  `tramp-rpc--process-environment'
;; merges these layers into the alist sent with process-running RPCs.
;;
;; Cached probes belong to a replaceable environment object on each
;; connection generation.  Retirement needs no invalidation callback, and
;; explicit cache clearing swaps the object so late probes cannot refill
;; freshly cleared state.  Each accessor captures its owner before probing.
;; system.info and its TRAMP mirror remain route properties in the transport.

;;; Code:

(require 'cl-lib)
(require 'tramp)
(require 'tramp-rpc-protocol)
(require 'tramp-rpc-connection)
(require 'tramp-rpc-transport)

(defconst tramp-rpc-own-remote-path 'tramp-rpc-own-remote-path
  "Deprecated placeholder in `tramp-rpc-remote-path'.
Use TRAMP's `tramp-own-remote-path' in `tramp-remote-path' instead.
This symbol is still accepted for backward compatibility and is treated
like `tramp-own-remote-path'.")
(make-obsolete-variable 'tramp-rpc-own-remote-path
                        'tramp-own-remote-path "0.2.0")

(defcustom tramp-rpc-remote-path nil
  "Deprecated tramp-rpc-specific remote executable search path.
When nil, tramp-rpc uses TRAMP's standard `tramp-remote-path'.  When
non-nil, this value overrides `tramp-remote-path' for compatibility with
older tramp-rpc configurations.

Prefer customizing `tramp-remote-path'.  This compatibility variable
accepts directory strings plus the standard TRAMP placeholders
`tramp-default-remote-path' and `tramp-own-remote-path'.  The old
tramp-rpc placeholder `tramp-rpc-own-remote-path' is also accepted and is
treated like `tramp-own-remote-path'."
  :type '(choice
          (const :tag "Use `tramp-remote-path'" nil)
          (repeat :tag "Compatibility override"
                  (choice (string :tag "Directory")
                          (const :tag "Default Directories" tramp-default-remote-path)
                          (const :tag "Private Directories" tramp-own-remote-path)
                          (const :tag "Deprecated tramp-rpc private directories"
                                 tramp-rpc-own-remote-path))))
  :group 'tramp-rpc)
(make-obsolete-variable 'tramp-rpc-remote-path 'tramp-remote-path "0.2.0")

(defcustom tramp-rpc-own-remote-path-from-server nil
  "Whether `tramp-own-remote-path' uses the RPC server's inherited PATH.
When non-nil, `tramp-own-remote-path' expands to the PATH the server
process received from the remote shell over SSH, which comes for free
with the connection.  When nil, or when the server does not report its
PATH, run the remote login shell to read PATH instead.  Leave this nil
if PATH entries are only added by login-shell files such as
~/.bash_profile, which a non-login SSH session does not read.
Shell commands run via `shell-file-name' always append the login-shell
PATH, fetched the first time such a command runs."
  :type 'boolean
  :group 'tramp-rpc)

(defun tramp-rpc--server-exec-path (vec)
  "Return the remote PATH inherited by VEC's RPC server, or nil.
Returns nil when `tramp-rpc-own-remote-path-from-server' is nil or when
`system.info' did not report a non-empty PATH."
  (when-let* ((tramp-rpc-own-remote-path-from-server)
              (info (condition-case nil
                        (tramp-rpc--system-info vec)
                      (error nil)))
              (path (and (listp info)
                         (tramp-rpc--decode-string (alist-get 'path info))))
              ((stringp path))
              ((not (string-empty-p path))))
    (split-string path ":" t)))

;; ============================================================================
;; Direnv environment caching for process execution
;; ============================================================================

(cl-defstruct (tramp-rpc-environment
               (:constructor tramp-rpc--make-environment)
               (:copier nil))
  "Cached remote environment probes owned by one connection generation."
  ;; Nil is uncomputed; cons wrappers also represent successfully empty paths.
  exec-path login-shell login-path
  ;; Nil is unknown; :unavailable suppresses further direnv probes.
  direnv-available
  ;; Expanded directory -> (TIMESTAMP . ENV), including cached nil results.
  (direnv-env (make-hash-table :test 'equal)))

(defun tramp-rpc--environment-state (connection)
  "Return CONNECTION's environment cache, creating it lazily."
  (or (tramp-rpc-connection-environment connection)
      (setf (tramp-rpc-connection-environment connection)
            (tramp-rpc--make-environment))))

(defcustom tramp-rpc-use-direnv t
  "Whether to load direnv environment for remote processes.
When enabled, runs `direnv export json` to get project-specific
environment variables.  Set to nil to disable for better performance."
  :type 'boolean
  :group 'tramp-rpc)

(defcustom tramp-rpc-direnv-cache-timeout 300
  "Seconds to cache direnv environment before re-fetching.
Set to 0 to disable caching (not recommended)."
  :type 'integer
  :group 'tramp-rpc)

(defun tramp-rpc--direnv-cache-key (vec directory)
  "Generate cache key for direnv environment on VEC in DIRECTORY.
Normalizes DIRECTORY via `expand-file-name' so that ~ and the expanded
home path map to the same cache key."
  (tramp-file-local-name
   (expand-file-name (tramp-make-tramp-file-name vec directory))))

(defun tramp-rpc--get-direnv-environment (vec directory)
  "Get direnv environment for DIRECTORY on VEC.
Returns alist of (VAR . VALUE) pairs, or nil if direnv unavailable/disabled.
Results are cached for `tramp-rpc-direnv-cache-timeout' seconds."
  (when tramp-rpc-use-direnv
    (let* ((connection (tramp-rpc--ensure-connection vec))
           (environment (tramp-rpc--environment-state connection))
           (direnv-status (tramp-rpc-environment-direnv-available environment)))
      ;; Skip if we already know direnv is unavailable on this host
      (unless (eq direnv-status :unavailable)
        (let* ((cache-key (tramp-rpc--direnv-cache-key vec directory))
               (cache (tramp-rpc-environment-direnv-env environment))
               (cached (gethash cache-key cache))
               (now (float-time)))
          ;; Check if cache is valid
          (if (and cached
                   (< (- now (car cached)) tramp-rpc-direnv-cache-timeout))
              (cdr cached)
            ;; Need to fetch fresh
            (let ((env (tramp-rpc--fetch-direnv-environment
                        vec directory connection environment)))
              ;; Even a failed probe is cached, but only in its captured owner.
              (puthash cache-key (cons now env) cache)
              env)))))))

(defcustom tramp-rpc-direnv-essential-vars
  '("PATH" "LD_LIBRARY_PATH" "LIBRARY_PATH"
    "CARGO_HOME" "RUSTUP_HOME" "RUST_SRC_PATH"
    "CC" "CXX" "PKG_CONFIG_PATH"
    "NIX_CC" "NIX_CFLAGS_COMPILE" "NIX_LDFLAGS"
    "GOPATH" "GOROOT"
    "PYTHONPATH" "VIRTUAL_ENV"
    "NODE_PATH" "NPM_CONFIG_PREFIX")
  "Environment variables to extract from direnv.
Only these variables are passed to remote processes to avoid
performance issues with large environments."
  :type '(repeat string)
  :group 'tramp-rpc)

(defun tramp-rpc--fetch-direnv-environment
    (vec directory &optional connection environment)
  "Fetch direnv environment for DIRECTORY on VEC.
Returns essential (VAR . VALUE) pairs.  CONNECTION and ENVIRONMENT, when
supplied, are the captured owners of this probe, never a later successor.
See `tramp-rpc-direnv-essential-vars' for the list of variables."
  (condition-case err
      (let* ((connection (or connection (tramp-rpc--ensure-connection vec)))
             (environment (or environment
                              (tramp-rpc--environment-state connection)))
             (cwd (tramp-rpc--direnv-cache-key vec directory))
             (result (tramp-rpc--call vec "process.run"
                                       `((cmd . "/bin/sh")
                                         ;; A login profile may change
                                         ;; directory before the command
                                         ;; runs, so `cwd' alone is not
                                         ;; enough: change into it again.
                                         (args . ["-l" "-c"
                                                  ,(concat
                                                    (when cwd
                                                      (concat
                                                       "cd "
                                                       (tramp-shell-quote-argument cwd)
                                                       " && "))
                                                    "direnv export json 2>/dev/null")])
                                         (cwd . ,(when cwd
                                                   (tramp-rpc--path-to-bin cwd))))
                                       connection))
             (exit-code (alist-get 'exit_code result))
             (stdout (tramp-rpc--decode-output
                      (alist-get 'stdout result))))
        (if (and (eq exit-code 0)
                 (> (length stdout) 0))
            ;; Parse JSON output with C json-parse-string into a string-keyed
            ;; hash table (avoids interning arbitrary remote env var names).
            (condition-case err
                (let ((full-env (json-parse-string stdout
                                                   :object-type 'hash-table
                                                   :null-object nil
                                                   :false-object :false)))
                  (when (hash-table-p full-env)
                    ;; Filter to only essential variables with string values.
                    (cl-loop for var in tramp-rpc-direnv-essential-vars
                             for val = (gethash var full-env)
                             when (stringp val)
                             collect (cons var val))))
              (error
               (tramp-rpc--debug "direnv JSON parse failed: %S" err)
               nil))
          ;; If exit code is 127 (command not found), mark direnv as unavailable
          (when (eq exit-code 127)
            (setf (tramp-rpc-environment-direnv-available environment)
                  :unavailable))
          nil))
    (error
     (tramp-rpc--debug "direnv fetch failed: %S" err)
     nil)))

(defun tramp-rpc--reset-connection-environment (connection &optional direnv-only)
  "Replace CONNECTION's cached environment without opening a connection.
DIRENV-ONLY retains the existing PATH and login shell probes."
  (let ((old (tramp-rpc-connection-environment connection)))
    (setf (tramp-rpc-connection-environment connection)
          (when (and direnv-only old)
            (tramp-rpc--make-environment
             :exec-path (tramp-rpc-environment-exec-path old)
             :login-shell (tramp-rpc-environment-login-shell old)
             :login-path (tramp-rpc-environment-login-path old))))))

(defun tramp-rpc--clear-direnv-cache (&optional vec)
  "Clear direnv caches on VEC's current generation, or all generations.
Swap cache objects so an in-flight probe cannot undo the reset."
  (if vec
      (when-let* ((connection (tramp-rpc--get-connection vec)))
        (tramp-rpc--reset-connection-environment connection t))
    (maphash (lambda (_key connection)
               (tramp-rpc--reset-connection-environment connection t))
             tramp-rpc--connections)))

;; ============================================================================
;; Environment merging
;; ============================================================================

(defun tramp-rpc--environment-with (env key value)
  "Return ENV with KEY set to VALUE.
ENV is an alist of (KEY . VALUE) string pairs.  If KEY already exists,
its value is replaced in-place in the returned list; otherwise a new
entry is appended."
  (if-let* ((cell (assoc key env)))
      (progn
        (setcdr cell value)
        env)
    (append env (list (cons key value)))))

(defun tramp-rpc--ensure-inside-emacs-env (env)
  "Ensure INSIDE_EMACS is set in environment alist ENV.
ENV is an alist of (KEY . VALUE) string pairs, or nil.
Use `tramp-inside-emacs' unless its current value already names tramp;
an unrelated value such as \=`31.1,comint' is replaced, as in tramp-sh.
Returns the (possibly augmented) alist."
  (if-let* ((ie (cdr (assoc "INSIDE_EMACS" env)))
	    ((string-match-p "tramp" ie)))
      env
    (tramp-rpc--environment-with env "INSIDE_EMACS" (tramp-inside-emacs))))

(defun tramp-rpc--merge-environments (&rest environments)
  "Merge ENVIRONMENTS alists with later entries overriding earlier ones.
Duplicate variable names are removed before the alist is sent over RPC.
This avoids relying on duplicate MessagePack map key ordering on the Rust
server side."
  (let ((seen (make-hash-table :test 'equal))
        merged)
    (dolist (env environments)
      (dolist (pair env)
        (when (and (consp pair)
                   (stringp (car pair))
                   (stringp (cdr pair)))
          (let ((key (car pair))
                (val (cdr pair)))
            (if-let* ((cell (gethash key seen)))
                (setcdr cell val)
              (let ((cell (cons key val)))
                (puthash key cell seen)
                (push cell merged)))))))
    (nreverse merged)))

(defun tramp-rpc--cached-remote-path (vec)
  "Return cached remote PATH directories for VEC, computing them if needed.
Return incomplete results without caching them."
  (let* ((connection (tramp-rpc--ensure-connection vec))
         (environment (tramp-rpc--environment-state connection))
         (cached (tramp-rpc-environment-exec-path environment)))
    (if cached
        (car cached)
      (let ((computed (tramp-rpc--compute-remote-path vec environment)))
        (when (cdr computed)
          (setf (tramp-rpc-environment-exec-path environment) computed))
        (car computed)))))

(defun tramp-rpc--remote-path-environment (vec)
  "Return the configured PATH environment entry for VEC.
Uses `tramp-remote-path' by default.  A non-nil deprecated
`tramp-rpc-remote-path' overrides it for compatibility."
  (let ((remote-path (tramp-rpc--cached-remote-path vec)))
    (when remote-path
      `(("PATH" . ,(mapconcat #'identity remote-path ":"))))))

(defun tramp-rpc--cached-login-path (vec)
  "Return the login shell PATH directories for VEC, caching the result.
A failed fetch is not cached."
  (condition-case nil
      (let* ((connection (tramp-rpc--ensure-connection vec))
             (environment (tramp-rpc--environment-state connection))
             (cached (tramp-rpc-environment-login-path environment)))
        (if cached
            (cdr cached)
          (let ((path (tramp-rpc--fetch-remote-exec-path vec)))
            (setf (tramp-rpc-environment-login-path environment) (cons t path))
            path)))
    (error '())))

(defun tramp-rpc--process-path-environment (vec)
  "Return the PATH entry used for shell child processes on VEC.
Configured `tramp-remote-path' entries keep precedence.  Append missing
entries from the remote login shell PATH so shell commands behave like
`tramp-sh', whose persistent login shell retains its own PATH."
  (let ((seen (make-hash-table :test 'equal))
        path)
    (dolist (entry (tramp-rpc--cached-remote-path vec))
      (unless (gethash entry seen)
        (puthash entry t seen)
        (push entry path)))
    (dolist (entry (tramp-rpc--cached-login-path vec))
      (unless (gethash entry seen)
        (puthash entry t seen)
        (push entry path)))
    (when path
      `(("PATH" . ,(mapconcat #'identity (nreverse path) ":"))))))

(defvar tramp-remote-process-environment)

(defun tramp-rpc--environment-list-to-alist (environment)
  "Convert ENVIRONMENT strings of the form NAME=VALUE to an alist.
Entries without an equals sign are ignored because they request unsetting a
variable in Emacs process APIs, while tramp-rpc sends an explicit environment
map to the remote server."
  (let (alist)
    (dolist (elt environment)
      (when-let* ((pos (and (stringp elt) (string-search "=" elt)))
                  ((> pos 0)))
        (push (cons (substring elt 0 pos) (substring elt (1+ pos))) alist)))
    (nreverse alist)))

(defun tramp-rpc--tramp-remote-process-environment ()
  "Return dynamic `tramp-remote-process-environment' entries as an alist.
This includes dynamic bindings made by packages such as python.el for remote
processes.  The baseline `tramp-remote-process-environment' entries are shell
setup snippets for tramp-sh (for example, LC_CTYPE set to two single quotes),
not a direct exec environment.  Do not pass those defaults to RPC child
processes, because they can leak shell-only quoting and produce warnings on
stdout/stderr."
  (when (boundp 'tramp-remote-process-environment)
    (let ((baseline (default-toplevel-value 'tramp-remote-process-environment))
          dynamic)
      (dolist (elt tramp-remote-process-environment)
        (unless (member elt baseline)
          (push elt dynamic)))
      (tramp-rpc--environment-list-to-alist (nreverse dynamic)))))

(defun tramp-rpc--emacsclient-tramp-environment (vec)
  "Return an EMACSCLIENT_TRAMP entry for VEC.
Depends on `tramp-propagate-emacsclient-tramp' being non-nil."
  ;; `tramp-propagate-emacsclient-tramp' exists since Tramp 2.8.1.5.
  (when (bound-and-true-p tramp-propagate-emacsclient-tramp)
    `(("EMACSCLIENT_TRAMP" . ,(tramp-make-tramp-file-name vec 'noloc)))))

(defun tramp-rpc--caller-environment ()
  "Extract environment variable overrides from `process-environment'.
Emacs packages dynamically bind env vars via `with-environment-variables'
or `setenv' (e.g. magit sets GIT_INDEX_FILE for temp-index operations).
These additions/changes land in `process-environment' but are not forwarded
by `tramp-rpc-handle-process-file' unless we explicitly extract them.

Compares the current `process-environment' against the toplevel default.
Entries that are only present in the current dynamic scope (e.g. added
by `with-environment-variables') are returned as an alist of
\(NAME . VALUE) pairs."
  (let ((toplevel (default-toplevel-value 'process-environment))
        (env nil))
    (dolist (elt process-environment)
      (when-let* ((pos (and (stringp elt)
                            (not (member elt toplevel))
                            (string-search "=" elt)))
                  ((> pos 0)))
        (push (cons (substring elt 0 pos) (substring elt (1+ pos))) env)))
    (nreverse env)))

(defun tramp-rpc--process-environment (vec localname &optional login-path)
  "Return the effective child environment for LOCALNAME on VEC.
The configured remote PATH is the baseline.  When LOGIN-PATH is non-nil,
append entries from the remote login shell PATH; this matches `tramp-sh' for
commands run through `shell-file-name'.  Dynamic TRAMP environment,
EMACSCLIENT_TRAMP, direnv, and caller overrides are merged in that order, so
later and more specific values replace earlier ones."
  (tramp-rpc--ensure-inside-emacs-env
   (tramp-rpc--merge-environments
    (if login-path
        (tramp-rpc--process-path-environment vec)
      (tramp-rpc--remote-path-environment vec))
    (tramp-rpc--tramp-remote-process-environment)
    (tramp-rpc--emacsclient-tramp-environment vec)
    (tramp-rpc--get-direnv-environment vec localname)
    (tramp-rpc--caller-environment))))

;; ============================================================================
;; Remote PATH and login shell
;; ============================================================================

(defun tramp-rpc--effective-remote-path-spec (vec)
  "Return the remote PATH specification used by tramp-rpc on VEC.
Connection-local values are honored, matching `tramp-get-remote-path'."
  (with-suppressed-warnings ((obsolete tramp-rpc-remote-path))
    (condition-case nil
        (let ((default-directory (tramp-make-tramp-file-name vec "/")))
          (with-connection-local-variables
           (copy-tree (or tramp-rpc-remote-path tramp-remote-path))))
      (error
       (copy-tree (or tramp-rpc-remote-path tramp-remote-path))))))

(defun tramp-rpc--append-path-entries (entries result)
  "Append string ENTRIES to RESULT, preserving order and removing duplicates."
  (let ((seen (make-hash-table :test 'equal))
        acc)
    (dolist (dir result)
      (puthash dir t seen)
      (push dir acc))
    (dolist (dir entries)
      (when (and (stringp dir)
                 (not (string-empty-p dir))
                 (not (gethash dir seen)))
        (puthash dir t seen)
        (push dir acc)))
    (nreverse acc)))

(defun tramp-rpc--expand-remote-path-entry (vec entry)
  "Expand one remote PATH ENTRY for VEC when necessary."
  (if (and (stringp entry)
           (string-match "\\`~\\([^/]*\\)\\(/.*\\)?\\'" entry))
      (let* ((user (match-string 1 entry))
             (suffix (or (match-string 2 entry) ""))
             (home (tramp-get-home-directory
                    vec (unless (string-empty-p user) user))))
        (concat (directory-file-name home) suffix))
    entry))

(defun tramp-rpc--fetch-default-remote-path (vec)
  "Fetch the POSIX default PATH for VEC, falling back to /bin:/usr/bin.
Prefers `default_path' from `system.info' (zero extra RTTs), falling back
to `getconf PATH' when unavailable.  Signals when VEC cannot be reached."
  (let* ((info (condition-case nil
                   (tramp-rpc--system-info vec)
                 (error nil)))
         (default-path (and (listp info)
                            (tramp-rpc--decode-string
                             (alist-get 'default_path info)))))
    (if (and (stringp default-path) (not (string-empty-p default-path)))
        (split-string default-path ":" t)
      (let* ((result (tramp-rpc--call vec "process.run"
                                      `((cmd . "/bin/sh")
                                        (args . ["-c" "getconf PATH 2>/dev/null"])
                                        (cwd . "/"))))
             (exit-code (alist-get 'exit_code result))
             (stdout (tramp-rpc--decode-output
                      (alist-get 'stdout result))))
        (if (and (eq exit-code 0) (> (length stdout) 0))
            (split-string (string-trim stdout) ":" t)
          '("/bin" "/usr/bin"))))))

(defun tramp-rpc--compute-remote-path (vec &optional environment)
  "Compute remote variable `exec-path' for VEC from `tramp-remote-path'.
A non-nil deprecated `tramp-rpc-remote-path' overrides
`tramp-remote-path'.  Supports the standard TRAMP placeholders
`tramp-default-remote-path' and `tramp-own-remote-path'.  The old
`tramp-rpc-own-remote-path' placeholder is treated like
`tramp-own-remote-path'.  Duplicate, unsupported, and nonexistent
entries are removed.
When ENVIRONMENT is provided and `tramp-own-remote-path' fetches the login
shell PATH, also populate ENVIRONMENT's `login-path' slot so subsequent
shell commands do not probe it a second time.
Return (DIRECTORIES . COMPLETE), with COMPLETE non-nil if every fetch
succeeds."
  (let ((own-path nil)
        (own-path-fetched nil)
        (default-path nil)
        (complete t)
        (seen (make-hash-table :test 'equal))
        (acc nil))
    (cl-flet ((add-entries (entries)
                (dolist (dir entries)
                  (when (and (stringp dir)
                             (not (string-empty-p dir))
                             (not (gethash dir seen)))
                    (puthash dir t seen)
                    (push dir acc)))))
      (dolist (entry (tramp-rpc--effective-remote-path-spec vec))
        (setq entry (tramp-rpc--expand-remote-path-entry vec entry))
        (cond
         ((eq entry 'tramp-default-remote-path)
          (unless default-path
            (setq default-path
                  (condition-case nil
                      (tramp-rpc--fetch-default-remote-path vec)
                    (error (setq complete nil) '("/bin" "/usr/bin")))))
          (add-entries default-path))
         ((memq entry '(tramp-own-remote-path tramp-rpc-own-remote-path))
          (unless own-path-fetched
            (setq own-path-fetched t)
            (let ((server-path (tramp-rpc--server-exec-path vec)))
              (if server-path
                  (setq own-path server-path)
                (let ((cached (and environment
                                   (tramp-rpc-environment-login-path environment))))
                  (if cached
                      (setq own-path (cdr cached))
                    (condition-case nil
                        (progn
                          (setq own-path (or (tramp-rpc--fetch-remote-exec-path vec) '()))
                          (when environment
                            (setf (tramp-rpc-environment-login-path environment)
                                  (cons t own-path))))
                      (error
                       (setq complete nil
                             own-path '()))))))))
          (add-entries own-path))
         ((stringp entry)
          (add-entries (list entry)))
         (t
          (tramp-rpc--debug "Ignoring unsupported remote PATH entry: %S" entry)))))
    ;; Remove non-existing directories (matches tramp-sh behavior), checking
    ;; all candidates in one round trip.  If that fails, keep every
    ;; candidate and report the result as incomplete.
    (let* ((candidates (nreverse acc))
           (directories
            (when candidates
              (condition-case nil
                  (cl-loop for dir in candidates
                           for stat in (tramp-rpc--call-batch
                                        vec (mapcar (lambda (dir)
                                                      (cons "file.stat"
                                                            (tramp-rpc--encode-path dir)))
                                                    candidates))
                           when (and (not (tramp-rpc--batch-error-p stat))
                                     (equal (alist-get 'type stat) "directory"))
                           collect dir)
                (error (setq complete nil) candidates)))))
      (cons directories complete))))

(defun tramp-rpc--get-remote-login-shell (vec)
  "Return the login shell for the remote user on VEC.
Tries the `shell' field from system.info (populated via getpwuid on
the server).  Falls back to looking up the user via `getent passwd'
and extracting field 7.  Returns \"/bin/sh\" if all lookups fail.
Result is cached on the generation that started the probe."
  (let* ((connection (tramp-rpc--ensure-connection vec))
         (environment (tramp-rpc--environment-state connection))
         (cached (tramp-rpc-environment-login-shell environment)))
    (or cached
        (let ((shell
               (condition-case nil
                   (let* ((info (tramp-rpc--system-info vec))
                          (sh (alist-get 'shell info)))
                     (if (and sh (stringp sh) (> (length sh) 0))
                         sh
                       (tramp-rpc--get-remote-login-shell-via-getent vec)))
                 (error (tramp-rpc--get-remote-login-shell-via-getent vec)))))
          (setf (tramp-rpc-environment-login-shell environment) shell)
          shell))))

(defun tramp-rpc--get-remote-login-shell-via-getent (vec)
  "Look up the login shell for the remote user on VEC via getent.
Returns \"/bin/sh\" if the lookup fails."
  (condition-case nil
      (let* ((user (or (tramp-file-name-user vec) ""))
             ;; If no user in the vec, fall back to system.info user
             (target-user (if (string-empty-p user)
                              (tramp-rpc--decode-string
                               (alist-get 'user (tramp-rpc--system-info vec)))
                            user))
             (result (tramp-rpc--call vec "process.run"
                                       `((cmd . "getent")
                                         (args . ["passwd" ,target-user])
                                         (cwd . "/"))))
             (exit-code (alist-get 'exit_code result))
             (stdout (tramp-rpc--decode-output
                      (alist-get 'stdout result))))
        (if (and (eq exit-code 0) (> (length stdout) 0))
            ;; getent passwd format: name:x:uid:gid:gecos:home:shell
            (let* ((fields (split-string (string-trim stdout) ":"))
                   (shell (and (>= (length fields) 7) (nth 6 fields))))
              (if (and shell (> (length shell) 0))
                  shell
                "/bin/sh"))
          "/bin/sh"))
    (error "/bin/sh")))

(defun tramp-rpc--fetch-remote-exec-path (vec)
  "Fetch the remote PATH from VEC using the user's login shell.
Invokes the login shell with `-l' to source shell configuration files.
A marker separates shell startup output, MOTD text, or banners from the
actual PATH line, matching the robustness of upstream TRAMP.
Signals when VEC cannot be reached or the probe fails.  A successful empty
PATH returns nil; callers may cache that result."
  (let* ((marker (md5 (format "tramp-rpc-path-%s" (float-time))))
         (shell (tramp-rpc--get-remote-login-shell vec))
         (result (tramp-rpc--call vec "process.run"
                                  `((cmd . ,shell)
                                    (args . ["-l" "-c"
                                             ,(format "echo %s; printenv PATH" marker)])
                                    (cwd . "/"))))
         (exit-code (alist-get 'exit_code result))
         (stdout (tramp-rpc--decode-output
                  (alist-get 'stdout result))))
    (unless (and (eq exit-code 0)
                 (string-match
                  (concat (regexp-quote marker) "\r?\n\\([^\r\n]*\\)\r?\n")
                  stdout))
      (signal 'remote-file-error '("Remote login PATH probe failed")))
    (split-string (string-trim (match-string 1 stdout)) ":" t)))


;; ============================================================================
;; Cache invalidation
;; ============================================================================

(defun tramp-rpc--clear-environment-caches (&optional vec)
  "Reset VEC's cached environment, or all current generations' environments.
This never opens a connection.  Retirement needs no equivalent: a new
generation starts with no environment object."
  (if vec
      (when-let* ((connection (tramp-rpc--get-connection vec)))
        (tramp-rpc--reset-connection-environment connection))
    (maphash (lambda (_key connection)
               (tramp-rpc--reset-connection-environment connection))
             tramp-rpc--connections)))

(provide 'tramp-rpc-environment)
;;; tramp-rpc-environment.el ends here
