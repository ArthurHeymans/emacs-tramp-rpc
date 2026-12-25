;;; tramp-rpc-plan.el --- Recorded refresh plans for TRAMP-RPC -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Arthur Heymans <arthur@aheymans.xyz>

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A front end's refresh is Lisp that asks for one RPC result after another.
;; Its source cannot be turned into a batch: compiled functions have no forms
;; to inspect, and most requests are computed from options and earlier results.
;; Repeated refreshes ask nearly the same questions though, so record the RPCs
;; of an ordinary refresh as a plan, and let the next refresh send them as one
;; `batch' request and render from its reply alone.
;;
;; A plan only predicts requests, never results.  Every result comes from the
;; batch sent for the refresh being rendered, and answers exactly the request
;; that was made.  A wrong prediction therefore costs time, not correctness:
;; no further request is sent, the refresh is abandoned with a message, and an
;; ordinary refresh records a new plan.

;;; Code:

(require 'cl-lib)
(require 'tramp)
(require 'tramp-rpc-protocol)
(require 'tramp-rpc-transport)
(require 'tramp-rpc-environment)
(require 'tramp-rpc-cache)

(defcustom tramp-rpc-plan-refresh nil
  "Whether to refresh Magit status and Majutsu log buffers in one round trip.
The first refresh of a buffer records which RPCs it makes.  Later ones send
them together and render from the single reply.  This replaces the prefetching
that `tramp-rpc-magit-optimize' and `tramp-rpc-majutsu-optimize' do during a
refresh.

A refresh that needs something the recorded one did not, for example after
switching branches, says so in the echo area and starts over without a plan.
Hooks that run before or after the buffer is filled make their own requests.
This feature is experimental."
  :type 'boolean
  :group 'tramp-rpc)

(cl-defstruct (tramp-rpc-plan-step (:constructor tramp-rpc-plan--make-step)
                                   (:copier nil))
  "One RPC of a refresh.
SEGMENT counts the barrier steps before it.  A BARRIER step may change what
other steps report, so it runs alone and separates two segments."
  segment barrier method params)

(defvar tramp-rpc-plan--plans (make-hash-table :test 'equal)
  "Recorded plans, keyed by refresh inputs.
A plan is a list of steps in request order.  A number instead is the time at
which a refresh turned out to have no plan.")

(defconst tramp-rpc-plan--refusal-ttl 300
  "Seconds before recording again after a refresh turned out to have no plan.
The reason can be passing, such as a conflict being resolved.")

(defconst tramp-rpc-plan--max-plans 64
  "Number of recorded plans at which all are dropped.")

(defconst tramp-rpc-plan--query-methods
  '("file.stat" "file.access" "file.truename" "file.read" "dir.list"
    "ancestors.scan" "highlevel.test_files_in_dir"
    "highlevel.locate_dominating_file_multi"
    "highlevel.dir_locals_find_file_cache_update"
    "system.statvfs" "system.user_home")
  "RPC methods that only read remote state.")

(defun tramp-rpc-plan-active-p ()
  "Return non-nil while a refresh is recorded or rendered from a plan."
  (and tramp-rpc--call-interceptor t))

(defun tramp-rpc-plan--step-key (segment method params)
  "Identify the request METHOD with PARAMS made in SEGMENT."
  (list segment method params))

(defun tramp-rpc-plan--step-kind (classify method params)
  "Return how METHOD with PARAMS may be planned: `query', `barrier' or nil.
CLASSIFY decides for a command, given its program and argument list.  Nil
means the request must not be repeated by a plan."
  (cond ((member method tramp-rpc-plan--query-methods) 'query)
        ((equal method "process.run")
         (funcall classify (alist-get 'cmd params)
                  (append (alist-get 'args params) nil)))))

(defun tramp-rpc-plan--merge (old new)
  "Return plan NEW extended by what still fits of plan OLD.
A refresh can alternate between a few variants, such as two branches.  Keep
them all while the barriers agree and the batch limit allows it."
  (cl-flet ((barriers (steps)
              (mapcar #'tramp-rpc-plan-step-params
                      (cl-remove-if-not #'tramp-rpc-plan-step-barrier steps))))
    (let ((merged
           (and old
                (equal (barriers old) (barriers new))
                ;; Stable, so each barrier stays last in its segment.
                (cl-stable-sort
                 (append (cl-remove-if #'tramp-rpc-plan-step-barrier
                                       (cl-set-difference old new :test #'equal))
                         new)
                 #'< :key #'tramp-rpc-plan-step-segment))))
      (if (and merged
               (not (length> merged tramp-rpc--batch-max-entries)))
          merged
        new))))

(defun tramp-rpc-plan--record (vec classify refresh)
  "Call REFRESH on VEC and return its plan, or the time if it has none.
CLASSIFY is as for `tramp-rpc-plan--step-kind'."
  (let* ((host (tramp-rpc--connection-key-string vec))
         (seen (make-hash-table :test 'equal))
         (segment 0)
         steps unplannable
         (tramp-rpc--frame-guard
          (lambda (_connection)
            ;; Only synchronous calls are recorded.
            (setq unplannable "an asynchronous request")))
         (tramp-rpc--call-interceptor
          (lambda (call vec method params)
            ;; The caller may reuse its parameters for something else.
            (let* ((params (copy-tree params t))
                   (kind (and (equal (tramp-rpc--connection-key-string vec) host)
                              (tramp-rpc-plan--step-kind classify method params)))
                   (key (tramp-rpc-plan--step-key segment method params)))
              (unless kind
                (setq unplannable
                      (format "%s %S" method (alist-get 'args params))))
              (unless (gethash key seen)
                (puthash key t seen)
                (push (tramp-rpc-plan--make-step
                       :segment segment :barrier (eq kind 'barrier)
                       :method method :params params)
                      steps))
              (when (eq kind 'barrier)
                (cl-incf segment)))
            (funcall call))))
    (funcall refresh)
    (when (length> steps tramp-rpc--batch-max-entries)
      (setq unplannable (format "its %d requests" (length steps))))
    (if (not unplannable)
        (nreverse steps)
      (message "tramp-rpc: no refresh plan for %s because of %s"
               (buffer-name) (truncate-string-to-width unplannable 200))
      (float-time))))

(defun tramp-rpc-plan--fetch (vec plan)
  "Run PLAN on VEC in one request and return its results by step key.
Return nil with a message if the server refuses, such as for a reply that
exceeds the frame limit.  Signal an error if the connection is lost."
  (let ((connection (tramp-rpc--get-connection vec)))
    (condition-case err
        (tramp-rpc-plan--fetch-1 vec plan)
      (file-error
       (unless (eq (tramp-rpc--get-connection vec) connection)
         (signal (car err) (cdr err)))
       (message "tramp-rpc: refreshing without a plan, which failed: %s"
                (error-message-string err))
       nil))))

(defun tramp-rpc-plan--fetch-1 (vec plan)
  "Run PLAN on VEC in one request and return its results by step key."
  (let* ((reply (tramp-rpc--call
                 vec "batch"
                 `((requests
                    . ,(vconcat
                        (mapcar (lambda (step)
                                  `((method . ,(tramp-rpc-plan-step-method step))
                                    (params . ,(tramp-rpc-plan-step-params step))
                                    ,@(when (tramp-rpc-plan-step-barrier step)
                                        '((barrier . t)))))
                                plan))))))
         (entries (alist-get 'results reply))
         (results (make-hash-table :test 'equal)))
    (unless (length= entries (length plan))
      (signal 'remote-file-error '("Malformed batch RPC response")))
    (cl-mapc (lambda (step entry)
               (puthash (tramp-rpc-plan--step-key
                         (tramp-rpc-plan-step-segment step)
                         (tramp-rpc-plan-step-method step)
                         (tramp-rpc-plan-step-params step))
                        (cons step entry) results))
             plan entries)
    results))

(defun tramp-rpc-plan--replay (vec results refresh)
  "Call REFRESH with only the RESULTS that a plan fetched from VEC.
Return nil, or a description of the first request the plan did not predict.
That request is not sent, and REFRESH does not return from making it.  This
holds for every host and even if the connection is lost while rendering."
  (let ((host (tramp-rpc--connection-key-string vec))
        (segment 0))
    (catch 'tramp-rpc-plan--miss
      (let ((tramp-rpc--frame-guard
             (lambda (_connection)
               (throw 'tramp-rpc-plan--miss "an asynchronous request")))
            (tramp-rpc--call-interceptor
             (lambda (_call vec method params)
               (pcase (and (equal (tramp-rpc--connection-key-string vec) host)
                           (gethash (tramp-rpc-plan--step-key
                                     segment method params)
                                    results))
                 ('nil
                  (throw 'tramp-rpc-plan--miss
                         (string-join
                          (cons method (append (alist-get 'args params) nil))
                          " ")))
                 (`(,step . ,entry)
                  (when (tramp-rpc-plan-step-barrier step)
                    (cl-incf segment))
                  (when-let* ((err (alist-get 'error entry)))
                    (tramp-rpc--signal-rpc-error
                     "RPC" (alist-get 'message err) (alist-get 'code err)
                     (alist-get 'os_errno (alist-get 'data err))
                     nil (alist-get 'data err)))
                  (alist-get 'result entry))))))
        (funcall refresh)
        nil))))

(defun tramp-rpc-plan-run (inputs classify refresh ordinary)
  "Fill the empty current buffer by calling REFRESH, if possible in one request.
INPUTS lists the values that decide what REFRESH asks for.  A plan is used
only for the inputs, directory and remote environment it was recorded with.
CLASSIFY is as for `tramp-rpc-plan--step-kind'.  Call ORDINARY instead while
a refresh with these inputs is known to have no plan."
  (let* ((vec (tramp-dissect-file-name default-directory))
         ;; This probes a remote environment that is unknown or has expired,
         ;; so rendering never has to.
         (environment (tramp-rpc--process-environment
                       vec (tramp-file-local-name default-directory)))
         (key (list (tramp-rpc--connection-key-string vec) default-directory
                    environment inputs))
         (plan (gethash key tramp-rpc-plan--plans))
         (refused (and (numberp plan)
                       (< (- (float-time) plan) tramp-rpc-plan--refusal-ttl)))
         (plan (and (listp plan) plan))
         results)
    (unless refused
      ;; Which requests are made must not depend on metadata cached earlier.
      (tramp-rpc--clear-file-caches-for-connection vec)
      (when plan
        (setq results (tramp-rpc-plan--fetch vec plan))
        (unless results
          (setq refused t)
          (puthash key (float-time) tramp-rpc-plan--plans))))
    (if refused
        (funcall ordinary)
      (when-let* ((miss (or (null plan)
                            ;; Abandoning REFRESH must not leave us in a
                            ;; buffer it had switched to.
                            (save-current-buffer
                              (tramp-rpc-plan--replay vec results refresh)))))
        (when plan
          (message "tramp-rpc: refreshing again without a plan, which lacks: %s"
                   (truncate-string-to-width miss 200))
          (tramp-rpc--clear-file-caches-for-connection vec)
          (let ((inhibit-read-only t))
            (erase-buffer)))
        (let ((steps (tramp-rpc-plan--record vec classify refresh)))
          (when (>= (hash-table-count tramp-rpc-plan--plans)
                    tramp-rpc-plan--max-plans)
            (clrhash tramp-rpc-plan--plans))
          (puthash key (if (listp steps)
                           (tramp-rpc-plan--merge plan steps)
                         steps)
                   tramp-rpc-plan--plans))))))

(provide 'tramp-rpc-plan)
;;; tramp-rpc-plan.el ends here
