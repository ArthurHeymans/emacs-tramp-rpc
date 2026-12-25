;;; tramp-rpc-magit-tests.el --- Real Magit over SSH/RPC tests -*- lexical-binding: t; -*-

;; Run with `cargo xtask verify magit'.  All repositories and server binaries
;; must be disposable; the suite never uses an existing remote repository.

(require 'ert)
(require 'cl-lib)
(require 'magit)
(require 'magit-stash)
(require 'tramp-rpc)

(defvar tramp-rpc-magit-test--root nil)
(defvar tramp-rpc-magit-test--trace nil)
(defvar tramp-rpc-magit-test--hits 0)
(defvar tramp-rpc-magit-test--measurements nil)

(defun tramp-rpc-magit-test--record-rpc (orig vec method params &rest rest)
  (push (cons method params) tramp-rpc-magit-test--trace)
  (apply orig vec method params rest))

(defun tramp-rpc-magit-test--record-hit (orig &rest args)
  (let ((result (apply orig args)))
    (when result (cl-incf tramp-rpc-magit-test--hits))
    result))

(defun tramp-rpc-magit-test--measure (label thunk)
  "Call THUNK, recording actual transport requests and elapsed time."
  (let ((tramp-rpc-magit-test--trace nil)
        (tramp-rpc-magit-test--hits 0)
        (start (float-time)))
    (advice-add 'tramp-rpc--call :around #'tramp-rpc-magit-test--record-rpc)
    (advice-add 'tramp-rpc-magit--process-cache-lookup
                :around #'tramp-rpc-magit-test--record-hit)
    (unwind-protect
        (let* ((result (save-current-buffer (funcall thunk)))
               (trace (nreverse tramp-rpc-magit-test--trace))
               (row (list :label label :seconds (- (float-time) start)
                          :rpcs (length trace) :hits tramp-rpc-magit-test--hits
                          :process-run (cl-count "process.run" trace
                                                 :key #'car :test #'equal)
                          :batches (cl-count "commands.run_parallel" trace
                                            :key #'car :test #'equal)
                          :trace trace :result result)))
          (push row tramp-rpc-magit-test--measurements)
          (message "MAGIT-MEASURE %s %.3fs rpc=%d process.run=%d batches=%d hits=%d"
                   label (plist-get row :seconds) (plist-get row :rpcs)
                   (plist-get row :process-run) (plist-get row :batches)
                   (plist-get row :hits))
          row)
      (advice-remove 'tramp-rpc--call #'tramp-rpc-magit-test--record-rpc)
      (advice-remove 'tramp-rpc-magit--process-cache-lookup
                     #'tramp-rpc-magit-test--record-hit))))

(defun tramp-rpc-magit-test--git (&rest args)
  "Run a fixture command, without consulting Magit's process cache."
  (let ((tramp-rpc-magit--allow-process-cache nil)
        (process-file-side-effects t))
    (with-temp-buffer
      (let ((exit (apply #'process-file "git" nil t nil args)))
        (unless (zerop exit)
          (error "Fixture git %S: %s" args (buffer-string)))
        (string-trim-right (buffer-string))))))

(defun tramp-rpc-magit-test--write (file text)
  (with-temp-file (expand-file-name file default-directory) (insert text)))

(defun tramp-rpc-magit-test--init ()
  (tramp-rpc-magit-test--git "init" "-b" "main")
  (tramp-rpc-magit-test--git "config" "user.name" "RPC Magit Test")
  (tramp-rpc-magit-test--git "config" "user.email" "rpc-test@example.invalid")
  (tramp-rpc-magit-test--git "config" "commit.gpgsign" "false")
  (tramp-rpc-magit-test--git "config" "tag.gpgsign" "false")
  (tramp-rpc-magit-test--git "config" "core.autocrlf" "false"))

(defun tramp-rpc-magit-test--commit (message)
  (tramp-rpc-magit-test--git "add" "--all")
  (tramp-rpc-magit-test--git "commit" "-m" message))

(defun tramp-rpc-magit-test--rich-fixture ()
  (tramp-rpc-magit-test--init)
  (dolist (file '("tracked.txt" "staged.txt" "deleted.txt" "rename.txt"
                  "space name.txt" "literal[1]|é.txt"))
    (tramp-rpc-magit-test--write file "base\n"))
  (tramp-rpc-magit-test--write ".gitignore" "ignored.txt\n")
  (tramp-rpc-magit-test--commit "initial")
  (tramp-rpc-magit-test--git "tag" "v1")
  (tramp-rpc-magit-test--git "branch" "other")
  (tramp-rpc-magit-test--write "tracked.txt" "stash\n")
  (tramp-rpc-magit-test--git "stash" "push" "-m" "saved change")
  (tramp-rpc-magit-test--write "staged.txt" "staged change\n")
  (tramp-rpc-magit-test--git "add" "staged.txt")
  (tramp-rpc-magit-test--git "mv" "rename.txt" "renamed space.txt")
  (delete-file (expand-file-name "deleted.txt" default-directory))
  (dolist (file '("tracked.txt" "space name.txt" "literal[1]|é.txt"))
    (tramp-rpc-magit-test--write file "unstaged change\n"))
  (tramp-rpc-magit-test--write "untracked.txt" "new\n")
  (tramp-rpc-magit-test--write "ignored.txt" "ignored\n"))

(defun tramp-rpc-magit-test--kill-buffers ()
  (dolist (buffer (buffer-list))
    (when (with-current-buffer buffer
            (and (derived-mode-p 'magit-mode)
                 (string-prefix-p tramp-rpc-magit-test--root default-directory)))
      (kill-buffer buffer))))

(defmacro tramp-rpc-magit-test--with-repo (&rest body)
  "Create an isolated remote repository and always clean it up."
  (declare (indent 0) (debug t))
  `(with-temp-buffer
     (let* ((host (or (getenv "TRAMP_RPC_TEST_HOST") "localhost"))
            (tramp-rpc-magit-test--root
             (file-name-as-directory
              (make-temp-file (format "/rpc:%s:/tmp/tramp-rpc-magit-" host) t)))
            (default-directory tramp-rpc-magit-test--root)
            (magit-status-mode-hook
             (cons (lambda ()
                     (setq-local magit-section-initial-visibility-alist
                                 '((staged . hide) (unstaged . hide) (untracked . hide)))
                     (setq-local magit-section-set-visibility-hook nil))
                   magit-status-mode-hook))
            (magit-refresh-verbose nil)
            (magit-auto-revert-mode nil)
            (magit-process-popup-time -1)
            (magit-save-repository-buffers nil))
       (unwind-protect (progn ,@body)
         (tramp-rpc-magit-test--kill-buffers)
         (tramp-rpc-magit--clear-cache)
         (delete-directory tramp-rpc-magit-test--root t)
         (tramp-rpc-magit-enable)))))

(defun tramp-rpc-magit-test--sections (&optional root)
  (let ((root (or root magit-root-section)))
    (cons root (mapcan #'tramp-rpc-magit-test--sections (oref root children)))))

(defun tramp-rpc-magit-test--expand ()
  "Expand real lazy sections, including children created during expansion."
  (cl-labels ((show (section)
                (when (oref section hidden) (magit-section-show section))
                (mapc #'show (oref section children))))
    (show magit-root-section))
  (buffer-substring-no-properties (point-min) (point-max)))

(defun tramp-rpc-magit-test--status (optimized &optional expanded)
  (let ((directory default-directory)
        (tramp-rpc-magit-optimize optimized))
    (save-current-buffer
      (tramp-rpc-magit-test--kill-buffers)
      (tramp-rpc-magit--clear-caches-for-directory directory)
      (if optimized (tramp-rpc-magit-enable) (tramp-rpc-magit-disable))
      (let* ((default-directory directory)
             (buffer (magit-status-setup-buffer directory)))
        (should (bufferp buffer))
        (with-current-buffer buffer
          (should (file-remote-p default-directory))
          (should (string-prefix-p tramp-rpc-magit-test--root default-directory))
          (if expanded (tramp-rpc-magit-test--expand)
            (buffer-substring-no-properties (point-min) (point-max))))))))

(defun tramp-rpc-magit-test--current-status-text ()
  "Read the sentinel-refreshed status buffer without forcing another refresh."
  (with-current-buffer (magit-get-mode-buffer 'magit-status-mode)
    (tramp-rpc-magit-test--expand)))

(defun tramp-rpc-magit-test--parity (&optional label)
  "Compare complete real Magit output with and without optimization."
  (let ((plain (tramp-rpc-magit-test--measure
                (concat (or label "status") "/plain")
                (lambda () (tramp-rpc-magit-test--status nil t))))
        (fast (tramp-rpc-magit-test--measure
               (concat (or label "status") "/optimized")
               (lambda () (tramp-rpc-magit-test--status t t)))))
    (should (equal (plist-get plain :result) (plist-get fast :result)))
    (should (> (plist-get fast :hits) 0))
    (should (> (plist-get fast :batches) 0))
    (cons plain fast)))

(defun tramp-rpc-magit-test--wait (process)
  "Wait for the real Magit sentinel, with a hard deadline."
  (should (processp process))
  (let ((deadline (+ (float-time) 30)))
    (while (and (process-live-p process) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (should-not (process-live-p process))
    (should (= (process-exit-status process) 0))))

(ert-deftest tramp-rpc-magit-test-status-and-refresh ()
  (tramp-rpc-magit-test--with-repo
    (tramp-rpc-magit-test--rich-fixture)
    (let* ((pair (tramp-rpc-magit-test--parity "rich-status"))
           (plain (car pair)) (fast (cdr pair))
           (trace (plist-get fast :trace))
           (updates (cl-remove-if-not
                     (lambda (entry)
                       (and (equal (car entry) "process.run")
                            (member "update-index"
                                    (append (alist-get 'args (cdr entry)) nil))))
                     trace)))
      (let ((state-keys
             (mapcan (lambda (entry)
                       (when (equal (car entry) "commands.run_parallel")
                         (cl-loop for command across (alist-get 'commands (cdr entry))
                                  for key = (alist-get 'key command)
                                  when (string-prefix-p "state_file:" key)
                                  collect key)))
                     trace)))
        (should (= (length state-keys) (length tramp-rpc-magit--state-files)))
        (should (= (length state-keys) (length (delete-dups state-keys)))))
      (should (< (plist-get fast :process-run) (plist-get plain :process-run)))
      (should (< (plist-get fast :rpcs) (plist-get plain :rpcs)))
      (should (= (length updates) 1))
      (should (< (cl-position (car updates) trace)
                 (cl-position "commands.run_parallel" trace
                              :key #'car :test #'equal))))
    (let* ((buffer (magit-get-mode-buffer 'magit-status-mode))
           (before (with-current-buffer buffer (buffer-string)))
           (refresh (tramp-rpc-magit-test--measure
                     "expanded-refresh"
                     (lambda ()
                       (with-current-buffer buffer
                         (magit-refresh)
                         (tramp-rpc-magit-test--expand))))))
      (should (> (plist-get refresh :batches) 0))
      (with-current-buffer buffer
        (should (equal (substring-no-properties before)
                       (buffer-substring-no-properties (point-min) (point-max))))))))

(ert-deftest tramp-rpc-magit-test-lazy-and-expired-sections ()
  (tramp-rpc-magit-test--with-repo
    (tramp-rpc-magit-test--rich-fixture)
    (tramp-rpc-magit-test--status nil)
    (let ((expected
           (plist-get
            (tramp-rpc-magit-test--measure
             "plain-lazy-expand"
             (lambda ()
               (with-current-buffer (magit-get-mode-buffer 'magit-status-mode)
                 (tramp-rpc-magit-test--expand))))
            :result)))
      (tramp-rpc-magit-test--status t)
      (with-current-buffer (magit-get-mode-buffer 'magit-status-mode)
        (should (cl-some (lambda (section) (oref section hidden))
                         (tramp-rpc-magit-test--sections)))
        (let ((row (tramp-rpc-magit-test--measure
                    "lazy-expand" #'tramp-rpc-magit-test--expand)))
          (should (equal expected (plist-get row :result)))
          ;; This Magit can wash saved diff output without invoking Git again.
          (should (= (plist-get row :rpcs) 0)))
        (dolist (section (tramp-rpc-magit-test--sections))
          (when (eq (oref section type) 'file) (magit-section-hide section)))
        (maphash (lambda (_key entry)
                   (setf (plist-get entry :time) (- (float-time) 3600)))
                 tramp-rpc-magit--process-caches)
        (should-not (tramp-rpc-magit--get-process-cache))
        (let ((row (tramp-rpc-magit-test--measure
                    "expired-file-expand" #'tramp-rpc-magit-test--expand)))
          (should (equal expected (plist-get row :result)))
          (should (= (plist-get row :rpcs) 0)))
        (let ((row (tramp-rpc-magit-test--measure
                    "repeat-expand" #'tramp-rpc-magit-test--expand)))
          (should (= (plist-get row :rpcs) 0)))))))

(ert-deftest tramp-rpc-magit-test-stage-unstage-commit-checkout-stash ()
  (tramp-rpc-magit-test--with-repo
    (tramp-rpc-magit-test--init)
    (tramp-rpc-magit-test--write "tracked.txt" "base\n")
    (tramp-rpc-magit-test--commit "initial")
    (tramp-rpc-magit-test--git "branch" "other")
    (tramp-rpc-magit-test--write "tracked.txt" "changed\n")
    (tramp-rpc-magit-test--status t t)
    (with-current-buffer (magit-get-mode-buffer 'magit-status-mode)
      (magit-stage-files '("tracked.txt"))
      (should (string-match-p "^Staged changes"
                              (tramp-rpc-magit-test--current-status-text)))
      (should-not (string-match-p "Unstaged changes"
                                  (tramp-rpc-magit-test--current-status-text)))
      (should (equal (tramp-rpc-magit-test--git "diff" "--cached" "--name-only")
                     "tracked.txt"))
      (magit-unstage-files '("tracked.txt"))
      (should (string-match-p "Unstaged changes"
                              (tramp-rpc-magit-test--current-status-text)))
      (should-not (string-match-p "^Staged changes"
                                  (tramp-rpc-magit-test--current-status-text)))
      (should (string-empty-p (tramp-rpc-magit-test--git
                               "diff" "--cached" "--name-only")))
      (magit-stage-files '("tracked.txt"))
      (tramp-rpc-magit-test--wait
       (magit-run-git-async "commit" "-m" "Magit commit")))
    (should (string-match-p "Head:.*main.*Magit commit"
                            (tramp-rpc-magit-test--current-status-text)))
    (should (equal (tramp-rpc-magit-test--git "log" "-1" "--format=%s")
                   "Magit commit"))
    (tramp-rpc-magit-test--parity "after-commit")
    (with-current-buffer (magit-get-mode-buffer 'magit-status-mode)
      (tramp-rpc-magit-test--wait (magit-run-git-async "checkout" "other")))
    (should (string-match-p "Head:.*other.*initial"
                            (tramp-rpc-magit-test--current-status-text)))
    (should (equal (tramp-rpc-magit-test--git "branch" "--show-current") "other"))
    (tramp-rpc-magit-test--parity "after-checkout")
    (tramp-rpc-magit-test--write "tracked.txt" "stash me\n")
    (with-current-buffer (magit-get-mode-buffer 'magit-status-mode)
      (tramp-rpc-magit-test--wait
       (magit-run-git-async "stash" "push" "-m" "Magit stash")))
    (should (string-match-p "Magit stash"
                            (tramp-rpc-magit-test--current-status-text)))
    (should-not (string-match-p "Unstaged changes"
                                (tramp-rpc-magit-test--current-status-text)))
    (should (string-empty-p (tramp-rpc-magit-test--git "status" "--porcelain")))
    (tramp-rpc-magit-test--parity "after-stash")
    (with-current-buffer (magit-get-mode-buffer 'magit-status-mode)
      (magit-stash-pop "stash@{0}"))
    (should (string-match-p "Unstaged changes"
                            (tramp-rpc-magit-test--current-status-text)))
    (should (equal (tramp-rpc-magit-test--git "diff" "--name-only") "tracked.txt"))
    (tramp-rpc-magit-test--parity "after-stash-pop")))

(ert-deftest tramp-rpc-magit-test-unborn-and-detached ()
  (tramp-rpc-magit-test--with-repo
    (tramp-rpc-magit-test--init)
    (tramp-rpc-magit-test--write "new.txt" "new\n")
    (tramp-rpc-magit-test--parity "unborn-untracked")
    (tramp-rpc-magit-test--git "add" "new.txt")
    (tramp-rpc-magit-test--parity "unborn-staged")
    (tramp-rpc-magit-test--commit "initial")
    (tramp-rpc-magit-test--git "checkout" "--detach")
    (tramp-rpc-magit-test--parity "detached")))

(ert-deftest tramp-rpc-magit-test-linked-worktree-and-subdirectory ()
  (tramp-rpc-magit-test--with-repo
    (tramp-rpc-magit-test--init)
    (make-directory "sub")
    (tramp-rpc-magit-test--write "sub/file.txt" "base\n")
    (tramp-rpc-magit-test--commit "initial")
    (let ((default-directory (expand-file-name "sub/" default-directory)))
      (tramp-rpc-magit-test--parity "subdirectory"))
    (tramp-rpc-magit-test--git "worktree" "add" "-b" "linked" "linked")
    (let ((default-directory (expand-file-name "linked/" default-directory)))
      (tramp-rpc-magit-test--write "sub/file.txt" "linked change\n")
      (tramp-rpc-magit-test--parity "linked-worktree"))))

(ert-deftest tramp-rpc-magit-test-log-diff-show-and-blame ()
  (tramp-rpc-magit-test--with-repo
    (tramp-rpc-magit-test--rich-fixture)
    (dolist (operation
             (list (cons "log" (lambda () (magit-log-setup-buffer
                                           '("HEAD") '("-n10" "--decorate") nil)))
                   (cons "diff" (lambda () (magit-diff-setup-buffer
                                            nil "--cached" '("--no-ext-diff") nil)))
                   (cons "show" (lambda ()
                                  (magit-show-commit "HEAD")
                                  (magit-get-mode-buffer 'magit-revision-mode)))
                   (cons "blame" (lambda () (magit-git-string
                                             "blame" "--line-porcelain" "HEAD"
                                             "--" "tracked.txt")))))
      (let (outputs)
        (dolist (optimized '(nil t))
          (let ((tramp-rpc-magit-optimize optimized))
            (tramp-rpc-magit-test--status optimized t)
            (push (plist-get
                   (tramp-rpc-magit-test--measure
                    (format "%s/%s" (car operation) (if optimized "optimized" "plain"))
                    (lambda ()
                      (let ((result (funcall (cdr operation))))
                        (if (bufferp result)
                            (with-current-buffer result
                              (buffer-substring-no-properties (point-min) (point-max)))
                          result))))
                   :result) outputs)))
        (should (stringp (car outputs)))
        (should-not (string-empty-p (car outputs)))
        (should (equal (car outputs) (cadr outputs)))))))

(ert-deftest tramp-rpc-magit-test-prefetch-command-parity ()
  "Check every cached argv against real, uncached Git over the same transport."
  (tramp-rpc-magit-test--with-repo
    (tramp-rpc-magit-test--rich-fixture)
    (tramp-rpc-magit-test--status t t)
    (let ((cache (copy-hash-table (tramp-rpc-magit--get-process-cache)))
          (checked 0))
      (should (> (hash-table-count cache) 60))
      (maphash
       (lambda (key expected)
         (let* ((args (append tramp-rpc-magit--git-prefetch-prefix-args (read key)))
                (actual
                 (let ((tramp-rpc-magit--allow-process-cache nil)
                       (process-file-side-effects nil))
                   (with-temp-buffer
                     (let ((exit (apply #'process-file "git" nil '(t nil) nil args)))
                       (cons exit (buffer-string)))))))
           (ert-info ((format "Prefetched argv: %s" key))
             (should (equal expected actual)))
           (cl-incf checked)))
       cache)
      (message "MAGIT-PREFETCH checked %d actual Git commands" checked))))

(ert-deftest tramp-rpc-magit-test-hunk-stage-with-stdin ()
  "Use Magit's patch-via-stdin path, not just whole-file Git add/reset."
  (tramp-rpc-magit-test--with-repo
    (tramp-rpc-magit-test--init)
    (tramp-rpc-magit-test--write "file.txt" "base\n")
    (tramp-rpc-magit-test--commit "initial")
    (tramp-rpc-magit-test--write "file.txt" "changed\n")
    (tramp-rpc-magit-test--status t t)
    (with-current-buffer (magit-get-mode-buffer 'magit-status-mode)
      (let ((hunk (cl-find 'hunk (tramp-rpc-magit-test--sections)
                           :key (lambda (section) (oref section type)))))
        (should hunk)
        (goto-char (oref hunk start))
        (magit-stage))
      (should (equal (tramp-rpc-magit-test--git "diff" "--cached" "--name-only")
                     "file.txt"))
      (should (string-empty-p (tramp-rpc-magit-test--git "diff" "--name-only"))))
    (tramp-rpc-magit-test--parity "after-hunk-stage")))

(ert-deftest tramp-rpc-magit-test-merge-rebase-cherry-pick-conflicts ()
  (tramp-rpc-magit-test--with-repo
    (tramp-rpc-magit-test--init)
    (tramp-rpc-magit-test--write "conflict.txt" "base\n")
    (tramp-rpc-magit-test--commit "initial")
    (tramp-rpc-magit-test--git "checkout" "-b" "topic")
    (tramp-rpc-magit-test--write "conflict.txt" "topic\n")
    (tramp-rpc-magit-test--commit "topic change")
    (tramp-rpc-magit-test--git "checkout" "main")
    (tramp-rpc-magit-test--write "conflict.txt" "main\n")
    (tramp-rpc-magit-test--commit "main change")
    (dolist (scenario '(("merge" "topic") ("rebase" "main")
                        ("cherry-pick" "main")))
      (unless (equal (car scenario) "merge")
        (tramp-rpc-magit-test--git "checkout" "topic"))
      (with-temp-buffer
        (should (= (apply #'process-file "git" nil t nil scenario) 1)))
      (let ((pair (tramp-rpc-magit-test--parity (concat (car scenario) "-conflict"))))
        (should (string-match-p "conflict.txt" (plist-get (cdr pair) :result))))
      (tramp-rpc-magit-test--git (car scenario) "--abort"))))

(ert-deftest tramp-rpc-magit-test-fetch-push-and-upstream ()
  (tramp-rpc-magit-test--with-repo
    (tramp-rpc-magit-test--init)
    (tramp-rpc-magit-test--write "tracked.txt" "base\n")
    (tramp-rpc-magit-test--commit "initial")
    (let ((origin (expand-file-name "origin.git" default-directory)))
      (tramp-rpc-magit-test--git "init" "--bare" "-b" "main" "origin.git")
      (tramp-rpc-magit-test--git "remote" "add" "origin" (file-local-name origin))
      (tramp-rpc-magit-test--git "push" "-u" "origin" "main")
      (tramp-rpc-magit-test--git "remote" "set-head" "origin" "main")
      (tramp-rpc-magit-test--git "config" "remote.pushDefault" "origin")
      ;; Keep the embedded bare fixture out of Magit's untracked section.
      (tramp-rpc-magit-test--write ".git/info/exclude" "origin.git/\n")
      (tramp-rpc-magit-test--write "tracked.txt" "ahead\n")
      (tramp-rpc-magit-test--commit "ahead of upstream")
      (tramp-rpc-magit-test--parity "ahead-upstream")
      (with-current-buffer (magit-get-mode-buffer 'magit-status-mode)
        (tramp-rpc-magit-test--wait (magit-run-git-async "push" "origin" "main"))
        (tramp-rpc-magit-test--wait (magit-run-git-async "fetch" "origin")))
      (tramp-rpc-magit-test--parity "after-push-fetch")
      (should (equal (tramp-rpc-magit-test--git "rev-parse" "HEAD")
                     (tramp-rpc-magit-test--git "rev-parse" "origin/main"))))))

(ert-deftest tramp-rpc-magit-test-many-files-and-custom-diff ()
  "Many changed files should not schedule speculative per-file Git commands."
  (tramp-rpc-magit-test--with-repo
    (tramp-rpc-magit-test--init)
    (dotimes (i 55)
      (tramp-rpc-magit-test--write (format "file-%02d.txt" i) "base\n"))
    (tramp-rpc-magit-test--commit "many files")
    (dotimes (i 55)
      (tramp-rpc-magit-test--write (format "file-%02d.txt" i) "changed\n"))
    (let* ((pair (tramp-rpc-magit-test--parity "55-files"))
           (fast (cdr pair)))
      (should (= (plist-get fast :batches) 2)))
    (let ((old (get 'magit-status-mode 'magit-diff-current-arguments)))
      (unwind-protect
          (progn
            (put 'magit-status-mode 'magit-diff-current-arguments
                 '("--no-ext-diff" "--ignore-space-change" "--histogram"))
            (tramp-rpc-magit-test--parity "custom-diff"))
        (if old (put 'magit-status-mode 'magit-diff-current-arguments old)
          (cl-remprop 'magit-status-mode 'magit-diff-current-arguments))))))

(ert-deftest tramp-rpc-magit-test-alternate-index-and-semantic-flags ()
  "A real alternate index and semantic prefixes must bypass the snapshot."
  (tramp-rpc-magit-test--with-repo
    (tramp-rpc-magit-test--rich-fixture)
    (tramp-rpc-magit-test--status t t)
    (let ((tramp-rpc-magit--allow-process-cache t)
          (process-file-side-effects nil))
      (let ((process-environment
             (cons (concat "GIT_INDEX_FILE="
                           (file-local-name (expand-file-name "alternate-index")))
                   process-environment)))
        (should (zerop (process-file "git" nil nil nil "read-tree" "--empty")))
        (let ((row (tramp-rpc-magit-test--measure
                    "alternate-index"
                    (lambda () (magit-git-string "ls-files" "-z" "--full-name")))))
          (should-not (plist-get row :result))
          (should (= (plist-get row :hits) 0))
          (should (= (plist-get row :process-run) 1))))
      (dolist (prefix '(("-c" "diff.noprefix=true") ("--glob-pathspecs")
                        ("-C" ".")))
        (let ((args (append prefix '("diff" "--stat" "--no-color"))))
          (let ((row (tramp-rpc-magit-test--measure
                      (format "semantic-prefix/%S" prefix)
                      (lambda ()
                        (with-temp-buffer
                          (should (zerop (apply #'process-file "git" nil t nil args)))
                          (buffer-string))))))
            (should (= (plist-get row :hits) 0))
            (should (= (plist-get row :process-run) 1))
            (let ((tramp-rpc-magit--allow-process-cache nil))
              (with-temp-buffer
                (should (zerop (apply #'process-file "git" nil t nil args)))
                (should (equal (plist-get row :result) (buffer-string)))))))))))

(ert-deftest tramp-rpc-magit-test-cached-error-preserves-stderr ()
  "A cache hit must preserve Git diagnostics when output is merged."
  (tramp-rpc-magit-test--with-repo
    (tramp-rpc-magit-test--init)
    (tramp-rpc-magit-test--write "tracked.txt" "base\n")
    (tramp-rpc-magit-test--commit "initial")
    (tramp-rpc-magit-test--status t t)
    (let ((process-file-side-effects nil)
          (args '("rev-parse" "--abbrev-ref" "@{upstream}"))
          outputs)
      (dolist (cached '(nil t))
        (let ((tramp-rpc-magit--allow-process-cache cached))
          (with-temp-buffer
            (should (= (apply #'process-file "git" nil t nil args) 128))
            (push (buffer-string) outputs))))
      (should (string-match-p "no upstream configured" (cadr outputs)))
      (should (equal (car outputs) (cadr outputs))))))

(ert-deftest tramp-rpc-magit-test-output-destinations-and-cache-storage ()
  "Preserve diagnostics for every destination without poisoning stdout hits."
  (tramp-rpc-magit-test--with-repo
    (tramp-rpc-magit-test--init)
    (tramp-rpc-magit-test--write "tracked.txt" "base\n")
    (tramp-rpc-magit-test--commit "initial")
    (tramp-rpc-magit-test--status t t)
    (let ((process-file-side-effects nil)
          (tramp-rpc-magit--allow-process-cache t)
          (args '("rev-parse" "--abbrev-ref" "@{upstream}"))
          (output (generate-new-buffer " *rpc-magit-output*"))
          (file (make-temp-file "rpc-magit-output-"))
          (stderr-file (make-temp-file "rpc-magit-stderr-")))
      (unwind-protect
          (progn
            (dolist (destination (list t output (buffer-name output)
                                      (list :file file) '(t t) (list t stderr-file)))
              (with-current-buffer output (erase-buffer))
              (let ((row (tramp-rpc-magit-test--measure
                          (format "output-destination/%S" destination)
                          (lambda ()
                            (with-temp-buffer
                              (should (= (apply #'process-file "git" nil destination nil args)
                                         128))
                              (cond
                               ((equal destination (list :file file))
                                (insert-file-contents file))
                               ((equal destination (list t stderr-file))
                                (insert-file-contents stderr-file))
                               ((or (eq destination output)
                                    (equal destination (buffer-name output)))
                                (insert (with-current-buffer output (buffer-string)))))
                              (buffer-string))))))
                (should (= (plist-get row :process-run) 1))
                (should (= (plist-get row :hits) 0))
                (should (string-match-p "no upstream configured" (plist-get row :result)))))
            ;; An uncached merged-output call must not store diagnostics under
            ;; a key that a later stdout-only caller can hit.
            (let ((missing '("rev-parse" "--verify" "refs/heads/nonexistent")))
              (with-temp-buffer
                (should (= (apply #'process-file "git" nil t nil missing) 128))
                (should-not (string-empty-p (buffer-string))))
              (dolist (expected-rpcs '(1 0))
                (let ((row (tramp-rpc-magit-test--measure
                            "stdout-after-merged-miss"
                            (lambda ()
                              (with-temp-buffer
                                (should (= (apply #'process-file "git" nil '(t nil) nil missing)
                                           128))
                                (buffer-string))))))
                  (should (string-empty-p (plist-get row :result)))
                  (should (= (plist-get row :process-run) expected-rpcs)))))
            ;; Exit-code-only calls remain eligible for the prefetched cache.
            (let ((row (tramp-rpc-magit-test--measure
                        "discarded-output-hit"
                        (lambda () (process-file "git" nil nil nil "rev-parse" "HEAD")))))
              (should (= (plist-get row :result) 0))
              (should (= (plist-get row :rpcs) 0))
              (should (= (plist-get row :hits) 1))))
        (kill-buffer output)
        (delete-file file)
        (delete-file stderr-file)))))

(ert-deftest tramp-rpc-magit-test-expired-unwashed-section ()
  "Actual deferred section bodies still get a snapshot after expiry."
  (tramp-rpc-magit-test--with-repo
    (tramp-rpc-magit-test--rich-fixture)
    (let ((expected (tramp-rpc-magit-test--status nil t)))
      (tramp-rpc-magit-test--status t)
      (with-current-buffer (magit-get-mode-buffer 'magit-status-mode)
        (should (cl-some (lambda (section) (oref section washer))
                         (tramp-rpc-magit-test--sections)))
        (maphash (lambda (_key entry)
                   (setf (plist-get entry :time) (- (float-time) 3600)))
                 tramp-rpc-magit--process-caches)
        (let ((row (tramp-rpc-magit-test--measure
                    "expired-lazy-expand" #'tramp-rpc-magit-test--expand)))
          (should (equal expected (plist-get row :result)))
          (should (> (plist-get row :batches) 0)))))))

(ert-deftest tramp-rpc-magit-test-opt-in-tab-width-probing ()
  "Retain batched file inspection when remote tab-width probing is enabled."
  (tramp-rpc-magit-test--with-repo
    (tramp-rpc-magit-test--init)
    (dotimes (i 55)
      (tramp-rpc-magit-test--write (format "file-%02d.txt" i) "\tbase\n"))
    (tramp-rpc-magit-test--commit "tabbed files")
    (dotimes (i 55)
      (tramp-rpc-magit-test--write (format "file-%02d.txt" i) "\tchanged\n"))
    (let* ((magit-diff-adjust-tab-width 'always)
           (tramp-rpc-magit-disable-remote-diff-tab-width-detection nil)
           (pair (tramp-rpc-magit-test--parity "opt-in-tab-width")))
      (should (>= (plist-get (cdr pair) :batches) 3)))))

(ert-deftest tramp-rpc-magit-test-timing-samples ()
  "Interleave repeated plain/optimized runs; do not assert wall-clock speed."
  (tramp-rpc-magit-test--with-repo
    (tramp-rpc-magit-test--rich-fixture)
    (dotimes (i 5)
      (tramp-rpc-magit-test--parity (format "sample-%d" i)))))

(ert-deftest tramp-rpc-magit-test-external-change-invalidates-snapshot ()
  "An external SSH write invalidates the snapshot via real fs.events."
  (tramp-rpc-magit-test--with-repo
    (tramp-rpc-magit-test--init)
    (tramp-rpc-magit-test--write "tracked.txt" "base\n")
    (tramp-rpc-magit-test--commit "initial")
    (tramp-rpc-magit-test--status t t)
    (should (tramp-rpc-magit--get-process-cache))
    (let ((file (file-local-name (expand-file-name "tracked.txt")))
          (default-directory temporary-file-directory))
      (should (zerop
               (process-file "ssh" nil nil nil "-o" "BatchMode=yes"
                             (or (getenv "TRAMP_RPC_TEST_HOST") "localhost")
                             (concat "printf 'external change\\n' > "
                                     (shell-quote-argument file))))))
    (let ((deadline (+ (float-time) 10)))
      (while (and (tramp-rpc-magit--get-process-cache) (< (float-time) deadline))
        (accept-process-output nil 0.02))
      (should-not (tramp-rpc-magit--get-process-cache)))
    (with-current-buffer (magit-get-mode-buffer 'magit-status-mode)
      (magit-refresh)
      (should (string-match-p "external change" (tramp-rpc-magit-test--expand))))))

(ert-deftest tramp-rpc-magit-test-config-writes-are-not-queries ()
  "Git reads options only before the configuration key."
  (should (tramp-rpc-magit--git-config-readonly-p '("--get" "a.b")))
  (should (tramp-rpc-magit--git-config-readonly-p '("-z" "a.b")))
  (dolist (args '(("a.b" "--get") ("--global" "a.b" "--list") ("a.b" "c")))
    (should-not (tramp-rpc-magit--git-config-readonly-p args))))

;; Refresh plans

(defun tramp-rpc-magit-test--methods (thunk)
  "Return the methods of all request frames written while THUNK runs."
  (let (methods)
    (cl-letf* ((encode (symbol-function 'tramp-rpc-protocol-encode-request-with-id))
               ((symbol-function 'tramp-rpc-protocol-encode-request-with-id)
                (lambda (method params)
                  (push method methods)
                  (funcall encode method params))))
      (funcall thunk)
      ;; Include whatever the refresh left to timers and process output.
      (let ((end (+ (float-time) 0.3)))
        (while (< (float-time) end)
          (accept-process-output nil 0.05))))
    (nreverse methods)))

(defun tramp-rpc-magit-test--rendered ()
  "Return the current buffer's text, faces and sections in comparable form."
  (list (buffer-substring-no-properties (point-min) (point-max))
        (let ((pos (point-min)) faces)
          (while (< pos (point-max))
            (push (cons pos (get-text-property pos 'font-lock-face)) faces)
            (setq pos (next-single-property-change
                       pos 'font-lock-face nil (point-max))))
          faces)
        (mapcar (lambda (section)
                  (list (oref section type) (format "%S" (oref section value))
                        (oref section hidden)
                        (marker-position (oref section start))))
                (tramp-rpc-magit-test--sections))))

(defun tramp-rpc-magit-test--plain-render ()
  "Render the status of `default-directory' in a new buffer without batching."
  (let ((tramp-rpc-plan-refresh nil)
        (directory default-directory)
        buffer)
    (tramp-rpc-magit-disable)
    (unwind-protect
        (save-current-buffer
          ;; Do not find and reuse the buffer under test.
          (cl-letf (((symbol-function 'magit-get-mode-buffer) #'ignore))
            (setq buffer (magit-status-setup-buffer directory)))
          (with-current-buffer buffer
            (tramp-rpc-magit-test--rendered)))
      (when buffer (kill-buffer buffer))
      (tramp-rpc-magit-enable))))

(defmacro tramp-rpc-magit-test--with-plan (buffer &rest body)
  "Open a status BUFFER whose refreshes use plans, and run BODY."
  (declare (indent 1) (debug (symbolp body)))
  `(tramp-rpc-magit-test--with-repo
     (let ((tramp-rpc-plan-refresh t)
           (tramp-rpc-plan--plans (make-hash-table :test 'equal))
           (magit-status-mode-hook nil))
       (tramp-rpc-magit-test--rich-fixture)
       (let ((,buffer (save-current-buffer
                        (magit-status-setup-buffer default-directory))))
         ,@body))))

(defun tramp-rpc-magit-test--refresh (buffer)
  "Refresh BUFFER, check it against a plain render, and return the methods."
  (with-current-buffer buffer
    (let ((methods (tramp-rpc-magit-test--methods #'magit-refresh)))
      (should (equal (tramp-rpc-magit-test--rendered)
                     (tramp-rpc-magit-test--plain-render)))
      methods)))

(ert-deftest tramp-rpc-magit-test-plan-refreshes-in-one-request ()
  "Everyday changes are rendered correctly from a single request."
  (tramp-rpc-magit-test--with-plan buffer
    (pcase-dolist
        (`(,change ,expected)
         `((ignore "saved change")
           (,(lambda () (tramp-rpc-magit-test--write "tracked.txt" "again\n"))
            "+again")
           (,(lambda () (tramp-rpc-magit-test--write "second.txt" "new\n"))
            "Untracked files (2)")
           (,(lambda () (tramp-rpc-magit-test--git "add" "tracked.txt"))
            "Staged changes (3)")
           (,(lambda () (tramp-rpc-magit-test--git "commit" "-m" "from outside"))
            "from outside")
           (,(lambda () (tramp-rpc-magit-test--git "tag" "v2")) "v2")))
      (funcall change)
      (should (equal (tramp-rpc-magit-test--refresh buffer) '("batch")))
      (with-current-buffer buffer
        (should (string-search expected (buffer-string)))))))

(ert-deftest tramp-rpc-magit-test-plan-miss-starts-over ()
  "A request the plan lacks is not sent into a half-rendered buffer."
  (tramp-rpc-magit-test--with-plan buffer
    (progn
      (with-current-buffer buffer
        (goto-char (oref (magit-get-section '((stashes . "refs/stash") (status)))
                         start)))
      (tramp-rpc-magit-test--git "stash" "push")
      (tramp-rpc-magit-test--git "checkout" "other")
      (let ((methods (tramp-rpc-magit-test--refresh buffer)))
        (should (equal (car methods) "batch"))
        (should (length> methods 20)))
      (with-current-buffer buffer
        (should (eq (oref (magit-current-section) type) 'stashes))))
    ;; The plan now covers both branches, and learns the dirty worktree.
    (tramp-rpc-magit-test--git "checkout" "main")
    (tramp-rpc-magit-test--refresh buffer)
    (dolist (branch '("other" "main" "other"))
      (tramp-rpc-magit-test--git "checkout" branch)
      (should (equal (tramp-rpc-magit-test--refresh buffer) '("batch"))))))

(ert-deftest tramp-rpc-magit-test-plan-miss-keeps-other-buffers ()
  "Starting over clears the status buffer, not one a section switched to."
  (tramp-rpc-magit-test--with-plan buffer
    (with-temp-buffer
      (insert "unsaved")
      (let* ((other (current-buffer))
             (extra nil)
             (magit-status-sections-hook
              (append magit-status-sections-hook
                      (list (lambda ()
                              (when extra
                                (with-current-buffer other
                                  (let ((default-directory
                                         tramp-rpc-magit-test--root))
                                    (magit-git-string "rev-parse" "HEAD^{tree}")))))))))
        (tramp-rpc-magit-test--refresh buffer)
        (setq extra t)
        (should (length> (tramp-rpc-magit-test--refresh buffer) 1))
        (should (equal (buffer-string) "unsaved"))
        (should (equal (tramp-rpc-magit-test--refresh buffer) '("batch")))))))

(ert-deftest tramp-rpc-magit-test-plan-survives-refused-batch ()
  "A batch the server refuses does not keep the buffer from refreshing."
  (tramp-rpc-magit-test--with-plan buffer
    (tramp-rpc-magit-test--refresh buffer)
    (maphash (lambda (key steps)
               ;; One request more than the server accepts.
               (puthash key (append steps (make-list 64 (car steps)))
                        tramp-rpc-plan--plans))
             tramp-rpc-plan--plans)
    (should (length> (tramp-rpc-magit-test--refresh buffer) 1))
    (should-not (equal (car (tramp-rpc-magit-test--refresh buffer)) "batch"))))

(ert-deftest tramp-rpc-magit-test-plan-does-not-silently-reconnect ()
  "Losing the connection while rendering abandons the plan with a message."
  (tramp-rpc-magit-test--with-plan buffer
    (let* ((lose nil)
           (messages nil)
           (magit-status-sections-hook
            (cons (lambda ()
                    (when lose
                      (setq lose nil)
                      (tramp-rpc-cleanup-connection
                       (tramp-dissect-file-name default-directory))))
                  magit-status-sections-hook)))
      (tramp-rpc-magit-test--refresh buffer)
      (setq lose t)
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (when format (push (apply #'format format args) messages)))))
        (tramp-rpc-magit-test--refresh buffer))
      (should (cl-find "without a plan" messages :test #'string-search)))))

(ert-deftest tramp-rpc-magit-test-plan-records-again-for-other-inputs ()
  "Changed sections or options are noticed before anything is sent."
  (tramp-rpc-magit-test--with-plan buffer
    (let ((magit-status-sections-hook
           (append magit-status-sections-hook '(magit-insert-tracked-files))))
      (should-not (member "batch" (tramp-rpc-magit-test--refresh buffer)))
      (should (equal (tramp-rpc-magit-test--refresh buffer) '("batch"))))
    (let ((process-environment (cons "GIT_LITERAL_PATHSPECS=1" process-environment)))
      (should-not (member "batch" (tramp-rpc-magit-test--refresh buffer))))
    (should (equal (tramp-rpc-magit-test--refresh buffer) '("batch")))))

(ert-deftest tramp-rpc-magit-test-plan-never-repeats-changing-commands ()
  "A section that changes the repository runs once per refresh, unbatched."
  (tramp-rpc-magit-test--with-plan buffer
    (cl-letf* (((symbol-function 'tramp-rpc-magit-test--change-config)
                (lambda () (magit-call-git "config" "--add" "test.count" "1")))
               (magit-status-sections-hook
                (cons 'tramp-rpc-magit-test--change-config
                      magit-status-sections-hook)))
      (with-current-buffer buffer
        (dotimes (_ 3)
          (should-not (equal '("batch")
                             (tramp-rpc-magit-test--methods #'magit-refresh)))))
      (should (equal (tramp-rpc-magit-test--git "config" "--get-all" "test.count")
                     "1\n1\n1")))))

(provide 'tramp-rpc-magit-tests)
;;; tramp-rpc-magit-tests.el ends here
