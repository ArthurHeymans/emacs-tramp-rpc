;;; benchmark-refresh.el --- Wire-level Magit and Majutsu refresh benchmark -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Arthur Heymans <arthur@aheymans.xyz>

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Compare refreshes with no batching (plain), with the built-in prefetching
;; (prefetch) and with recorded plans (plan).  scripts/wire-relay.py runs in
;; place of the server: it adds latency and logs every frame, so requests are
;; counted on the wire rather than in Lisp.  Each sample changes a file first
;; and fails unless the refreshed buffer shows the change.
;;
;; The host must be an SSH name of this machine, because the repositories, the
;; relay and its log are accessed locally.  With Magit, Majutsu, msgpack and
;; their dependencies on `load-path':
;;
;;   cargo build --release
;;   TRAMP_RPC_TEST_HOST=localhost emacs -Q --batch -L lisp ... \
;;     -l benchmark/benchmark-refresh.el -f tramp-rpc-benchmark-refresh

;;; Code:

(require 'cl-lib)
(require 'tramp-rpc)
(require 'magit)
(require 'majutsu)

(defvar tramp-rpc-plan-refresh)
(defvar tramp-rpc-plan--plans)

(defconst tramp-rpc-benchmark-refresh--root
  (expand-file-name ".." (file-name-directory load-file-name)))

(defvar tramp-rpc-benchmark-refresh-round-trips '(0 20 50 100)
  "Added round-trip times to measure, in milliseconds.")

(defvar tramp-rpc-benchmark-refresh-samples 10
  "Number of refreshes measured for each configuration.")

(defvar tramp-rpc-benchmark-refresh--directory nil
  "Local scratch directory with the repositories and the wire log.")

(defun tramp-rpc-benchmark-refresh--file (name)
  "Return the local name of scratch file NAME."
  (expand-file-name name tramp-rpc-benchmark-refresh--directory))

(defun tramp-rpc-benchmark-refresh--sh (directory script)
  "Run shell SCRIPT in local scratch DIRECTORY."
  (let ((default-directory (tramp-rpc-benchmark-refresh--file directory)))
    (with-temp-buffer
      (unless (eq 0 (call-process "sh" nil t nil "-ec" script))
        (error "Fixture failed: %s" (buffer-string))))))

(defun tramp-rpc-benchmark-refresh--create-repositories ()
  "Create one Git repository with an upstream and one jj workspace."
  (tramp-rpc-benchmark-refresh--sh "." "
rm -rf git git-remote.git jj
mkdir git jj
cd git
git init -q -b main
git config user.name T; git config user.email t@example.invalid
git config commit.gpgsign false; git config tag.gpgsign false
for i in $(seq 1 15); do echo $i > f$i.txt; git add .; git commit -qm \"commit $i\"; done
git tag v1
git init -q --bare ../git-remote.git
git remote add origin ../git-remote.git
git push -q -u origin main
echo local > local.txt; git add .; git commit -qm 'local commit'
echo saved > f1.txt; git stash push -q -m saved
echo staged > f2.txt; git add f2.txt
echo new > untracked.txt
cd ../jj
export JJ_USER=T JJ_EMAIL=t@example.invalid
alias jj='jj --quiet --config signing.behavior=\\\"drop\\\"'
jj git init .
jj config set --repo user.name T; jj config set --repo user.email t@example.invalid
jj config set --repo signing.behavior drop
for i in $(seq 1 12); do echo $i > f$i.txt; jj commit -m \"commit $i\"; done"))

(defun tramp-rpc-benchmark-refresh--install-relay (round-trip)
  "Make new connections pass a relay adding ROUND-TRIP milliseconds."
  (tramp-rpc-cleanup-all-connections)
  (let ((script (tramp-rpc-benchmark-refresh--file "server")))
    (with-temp-file script
      (insert (format "#!/bin/sh\nexec python3 %s --one-way-ms %s --log %s %s \"$@\"\n"
                      (expand-file-name "scripts/wire-relay.py"
                                        tramp-rpc-benchmark-refresh--root)
                      (/ round-trip 2.0)
                      (tramp-rpc-benchmark-refresh--file "wire.jsonl")
                      (or (getenv "TRAMP_RPC_BENCHMARK_SERVER")
                          (expand-file-name "target/release/tramp-rpc-server"
                                            tramp-rpc-benchmark-refresh--root)))))
    (set-file-modes script #o700)
    (setq tramp-rpc-deploy-never-deploy t
          tramp-rpc-deploy-remote-binary-path script)))

(defun tramp-rpc-benchmark-refresh--wire (offset)
  "Return the frames logged after byte OFFSET, in order."
  (with-temp-buffer
    (insert-file-contents (tramp-rpc-benchmark-refresh--file "wire.jsonl")
                          nil offset nil)
    (let (frames)
      (while (not (eobp))
        (push (json-parse-buffer :object-type 'alist :null-object nil) frames)
        (skip-chars-forward "\n"))
      (nreverse frames))))

(defun tramp-rpc-benchmark-refresh--settle ()
  "Handle timers, notifications and process output for half a second."
  (let ((end (+ (float-time) 0.5)))
    (while (< (float-time) end)
      (accept-process-output nil 0.05))))

(defun tramp-rpc-benchmark-refresh--measure (function)
  "Call FUNCTION; return its seconds and the ordered frames it caused.
Frames are collected until things have settled, so work that is only deferred
counts as well."
  (let* ((log (tramp-rpc-benchmark-refresh--file "wire.jsonl"))
         (offset (or (file-attribute-size (file-attributes log)) 0))
         (seconds (car (benchmark-call function 1))))
    (tramp-rpc-benchmark-refresh--settle)
    (cons seconds (tramp-rpc-benchmark-refresh--wire offset))))

(defun tramp-rpc-benchmark-refresh--count (frames &rest kinds)
  "Count FRAMES of KINDS."
  (cl-count-if (lambda (frame) (member (alist-get 'kind frame) kinds)) frames))

(defun tramp-rpc-benchmark-refresh--run (package mode round-trip)
  "Measure PACKAGE refreshes in MODE with ROUND-TRIP and print a table row."
  (when (boundp 'tramp-rpc-plan-refresh)
    (clrhash tramp-rpc-plan--plans)
    (setq tramp-rpc-plan-refresh (eq mode 'plan)))
  (setq tramp-rpc-majutsu-optimize (eq mode 'prefetch))
  (if (eq mode 'plain) (tramp-rpc-magit-disable) (tramp-rpc-magit-enable))
  (tramp-rpc-benchmark-refresh--install-relay round-trip)
  (tramp-rpc-benchmark-refresh--create-repositories)
  (let* ((directory (symbol-name (if (eq package 'magit) 'git 'jj)))
         (default-directory
          (format "/rpc:%s:%s/" (or (getenv "TRAMP_RPC_TEST_HOST") "localhost")
                  (tramp-rpc-benchmark-refresh--file directory)))
         buffer
         (cold (tramp-rpc-benchmark-refresh--measure
                (lambda ()
                  (setq buffer (save-current-buffer
                                 (if (eq package 'magit)
                                     (magit-status-setup-buffer default-directory)
                                   (majutsu-log-setup-buffer)))))))
         seconds counts frames)
    (dotimes (index tramp-rpc-benchmark-refresh-samples)
      ;; Magit shows contents; Majutsu's status shows which files changed.
      (let ((marker (format "%s-%s-%d-%d" mode package round-trip index)))
        (tramp-rpc-benchmark-refresh--sh
         directory (if (eq package 'magit)
                       (format "echo %s > f3.txt" marker)
                     (format "rm -f *-majutsu-*; echo > %s" marker)))
        ;; A change notification during the refresh would drop prefetched
        ;; results, so give prefetching its best case.
        (tramp-rpc-benchmark-refresh--settle)
        (with-current-buffer buffer
          (let ((sample (tramp-rpc-benchmark-refresh--measure
                         (if (eq package 'magit) #'magit-refresh #'majutsu-refresh))))
            (unless (string-search marker (buffer-string))
              (error "Refresh shows stale data"))
            (push (car sample) seconds)
            (setq frames (cdr sample))
            (cl-pushnew
             (list (tramp-rpc-benchmark-refresh--count frames "request")
                   (tramp-rpc-benchmark-refresh--count frames "reply" "error"))
             counts :test #'equal)))))
    (kill-buffer buffer)
    (setq seconds (sort seconds #'<))
    (princ (format "| %-7s | %-8s | %6d | %-10s | %7.0f | %7.0f | %7.0f | %6.0f (%d) |\n"
                   package mode round-trip
                   (mapconcat (lambda (count) (format "%d/%d" (car count) (cadr count)))
                              (reverse counts) " ")
                   (* 1000 (nth (/ (length seconds) 2) seconds))
                   (* 1000 (car seconds)) (* 1000 (car (last seconds)))
                   (* 1000 (car cold))
                   (tramp-rpc-benchmark-refresh--count (cdr cold) "request")))
    (when (getenv "TRAMP_RPC_BENCHMARK_VERBOSE")
      (dolist (frame frames)
        (princ (format "    %s %s %s %s bytes\n" (alist-get 'kind frame)
                       (or (alist-get 'method frame) "") (alist-get 'id frame)
                       (alist-get 'bytes frame)))))))

(defun tramp-rpc-benchmark-refresh ()
  "Print a table of refresh round trips and times for each configuration."
  (let ((tramp-rpc-benchmark-refresh--directory (make-temp-file "tramp-rpc-refresh-" t))
        (magit-refresh-verbose nil))
    (unwind-protect
        (progn
          (princ (concat "| package | mode     | rtt ms | req/reply  |  median |     min |     max | open (requests) |\n"
                         "|---------+----------+--------+------------+---------+---------+---------+-----------------|\n"))
          (dolist (package '(magit majutsu))
            (dolist (round-trip tramp-rpc-benchmark-refresh-round-trips)
              (dolist (mode (append '(plain prefetch)
                                    (when (boundp 'tramp-rpc-plan-refresh) '(plan))))
                (tramp-rpc-benchmark-refresh--run package mode round-trip)))))
      (tramp-rpc-cleanup-all-connections)
      (delete-directory tramp-rpc-benchmark-refresh--directory t))))

;;; benchmark-refresh.el ends here
