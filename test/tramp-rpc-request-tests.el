;;; tramp-rpc-request-tests.el --- Request lifecycle tests -*- lexical-binding: t; -*-
;; Assisted-by: various LLMs

(require 'ert)
(require 'cl-lib)
(require 'tramp-rpc)

(declare-function tramp-rpc--handle-process-notification
                  "tramp-rpc-process" (process method params))
(declare-function tramp-rpc--invalidate-timed-out-connection "tramp-rpc-transport"
                  (process vec event))
(declare-function tramp-rpc--track-pending-request "tramp-rpc-transport"
                  (conn id))
(declare-function tramp-rpc--connection-filter "tramp-rpc-transport"
                  (process output))
(declare-function tramp-rpc--drain-connection-stderr "tramp-rpc-transport"
                  (conn))
(declare-function tramp-rpc-mock-test--wait-for "tramp-rpc-mock-tests"
                  (predicate description &optional process))

(defun tramp-rpc-mock-test-request--vec ()
  "Return a harmless vector for lifecycle diagnostics."
  (tramp-dissect-file-name "/rpc:request-test:/tmp/"))

(defun tramp-rpc-mock-test-request--connection ()
  "Return an attached connection generation for request lifecycle tests.
The generation's transport is a live pipe process on a fresh buffer."
  (let* ((buffer (generate-new-buffer " *tramp-rpc-mock-test-request*"))
         (process (make-pipe-process :name "tramp-rpc-mock-test-request"
                                     :buffer buffer :noquery t)))
    (tramp-rpc--attach-connection
     (tramp-rpc--make-connection
      :process process :buffer buffer
      :vec (tramp-rpc-mock-test-request--vec)))))

(defmacro tramp-rpc-mock-test-request--with-connection (spec &rest body)
  "Run BODY with a disposable generation bound to PROCESS, BUFFER and CONNECTION.
SPEC is (PROCESS BUFFER [CONNECTION]); CONNECTION defaults to `connection'."
  (declare (indent 1) (debug t))
  (let ((process (nth 0 spec))
        (buffer (nth 1 spec))
        (connection (or (nth 2 spec) 'connection)))
    `(let* ((,connection (tramp-rpc-mock-test-request--connection))
            (,process (tramp-rpc-connection-process ,connection))
            (,buffer (tramp-rpc-connection-buffer ,connection)))
       (unwind-protect
           (progn ,@body)
         (when (process-live-p ,process)
           (delete-process ,process))
         (when (buffer-live-p ,buffer)
           (kill-buffer ,buffer))))))

(defun tramp-rpc-mock-test-request--timeout-clock ()
  "Return a clock which makes the first wait check expire."
  (let ((calls 0))
    (lambda (&rest _)
      (setq calls (1+ calls))
      (if (<= calls 2) 0 100))))

(ert-deftest tramp-rpc-mock-test-request-sync-timeout-discards-late-response ()
  "A timed out synchronous ID is not buffered when its response arrives late."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let ((clock (tramp-rpc-mock-test-request--timeout-clock))
          ;; Probe behavior is tested separately; this models a live server.
          (_ (setf (tramp-rpc-connection-probing connection) t))
          (vec (tramp-rpc-mock-test-request--vec))
          (tramp-rpc--connections (make-hash-table :test 'equal))
          invalidated)
      (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                 (lambda (_vec) connection))
                ((symbol-function 'tramp-rpc-protocol-encode-request-with-id)
                 (lambda (&rest _) '(101 . "request")))
                ((symbol-function 'process-send-string) #'ignore)
                ((symbol-function 'tramp-rpc--invalidate-timed-out-connection)
                 (lambda (timed-out-process timed-out-vec _event)
                   (setq invalidated (list timed-out-process timed-out-vec))))
                ((symbol-function 'float-time) clock))
        (should-error (tramp-rpc--call-with-timeout vec "test" nil 0 0)
                      :type 'remote-file-error)
        (should-not invalidated)
        (should (zerop (hash-table-count
                        (tramp-rpc-connection-pending-responses connection))))
        (let ((messages (list '(:id 101 :result late))))
          (cl-letf (((symbol-function 'tramp-rpc-protocol-try-read-message)
                     (lambda (_buffer)
                       (set-marker (mark-marker) (point-max))
                       (pop messages))))
            (tramp-rpc--connection-filter process "late")))
        (should (zerop (hash-table-count
                        (tramp-rpc-connection-pending-responses connection))))))))

;; A busy rejection means the request never ran, so the synchronous caller
;; resends it on the same generation instead of failing.
(defmacro tramp-rpc-mock-test-request--with-replies (replies sent &rest body)
  "Run BODY answering each sent request with the next of REPLIES.
Request frames are collected in SENT, oldest first."
  (declare (indent 2))
  `(let ((next-id 200))
     (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                (lambda (_vec) connection))
               ((symbol-function 'tramp-rpc-protocol-encode-request-with-id)
                (lambda (&rest _)
                  (setq next-id (1+ next-id))
                  (cons next-id (format "request-%d" next-id))))
               ((symbol-function 'tramp-rpc--send-request-frame)
                (lambda (_conn _vec request _event)
                  (setq ,sent (append ,sent (list request)))))
               ((symbol-function 'tramp-rpc--wait-for-response-ids)
                (lambda (_conn ids &rest _)
                  (let ((responses (make-hash-table :test 'eql)))
                    (puthash (car ids) (append (list :id (car ids))
                                               (if (cdr ,replies)
                                                   (pop ,replies)
                                                 (car ,replies)))
                             responses)
                    (list :responses responses :elapsed 0 :process-live t)))))
       ,@body)))

(ert-deftest tramp-rpc-mock-test-request-busy-rejection-is-resent ()
  "A request rejected as busy is sent again and its later result returned."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let ((vec (tramp-rpc-mock-test-request--vec))
          (replies (list `(:error (:code ,tramp-rpc-protocol-error-server-busy
                                   :message "Server deferred request queue is full"))
                         '(:result written)))
          sent)
      (tramp-rpc-mock-test-request--with-replies replies sent
        (should (eq (tramp-rpc--call-with-timeout
                     vec "process.write_pty" nil 5 0.01)
                    'written))
        (should (equal sent '("request-201" "request-202")))))))

(ert-deftest tramp-rpc-mock-test-request-busy-retry-budget-starts-with-call ()
  "A busy reply arriving after the call's timeout is not resent."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let ((vec (tramp-rpc-mock-test-request--vec))
          (replies (list `(:error (:code ,tramp-rpc-protocol-error-server-busy
                                   :message "Server deferred request queue is full"))))
          sent)
      (tramp-rpc-mock-test-request--with-replies replies sent
        (let ((wait (symbol-function 'tramp-rpc--wait-for-response-ids)))
          (cl-letf (((symbol-function 'tramp-rpc--wait-for-response-ids)
                     (lambda (&rest args)
                       (sleep-for 0.2)
                       (apply wait args))))
            (should-error (tramp-rpc--call-with-timeout vec "system.info" nil 0.1 0.01)
                          :type 'tramp-rpc-server-busy)))
        (should (equal sent '("request-201")))))))

(ert-deftest tramp-rpc-mock-test-request-busy-rejection-stops-at-timeout ()
  "A server that stays busy fails the call once its timeout is spent."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let ((vec (tramp-rpc-mock-test-request--vec))
          (replies (list `(:error (:code ,tramp-rpc-protocol-error-server-busy
                                   :message "Server deferred request queue is full"))))
          sent)
      (tramp-rpc-mock-test-request--with-replies replies sent
        (should-error (tramp-rpc--call-with-timeout vec "system.info" nil 0.1 0.01)
                      :type 'tramp-rpc-server-busy)
        (should (> (length sent) 1))))))

(ert-deftest tramp-rpc-mock-test-request-id-less-error-retires-generation ()
  "An uncorrelated error fails all callers rather than guessing a request ID."
  (dolist (synchronous '(nil t))
    (tramp-rpc-mock-test-request--with-connection (process buffer)
      (when synchronous
        (tramp-rpc--track-pending-request connection 202)
        (tramp-rpc--track-pending-request connection 101))
      (let ((messages (list '(:id nil :error (:code -32600
                                              :message "frame too large"))
                            '(:id 101 :result late)))
            callback-response)
        (puthash 303 (lambda (response) (setq callback-response response))
                 (tramp-rpc-connection-async-callbacks connection))
        (cl-letf (((symbol-function 'tramp-rpc-protocol-try-read-message)
                   (lambda (_buffer)
                     (set-marker (mark-marker) (point-max))
                     (pop messages))))
          (tramp-rpc--connection-filter process "error"))
        (should-not (process-live-p process))
        (should (tramp-rpc-connection-transport-dead connection))
        (should (eq (tramp-rpc-connection-cleanup-reason connection)
                    :protocol-error))
        (should (string-match-p "frame too large"
                                (tramp-rpc-connection-cleanup-event connection)))
        (should (= -32098 (plist-get (plist-get callback-response :error) :code)))
        (should (zerop (hash-table-count
                        (tramp-rpc-connection-async-callbacks connection))))
        (maphash (lambda (_id response)
                   (should (= -32098
                              (plist-get (plist-get response :error) :code))))
                 (tramp-rpc-connection-pending-responses connection))))))

(ert-deftest tramp-rpc-mock-test-request-timeout-probe-uses-captured-generation ()
  "The timeout probe uses the reserved ping method on the original transport."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let ((vec (tramp-rpc-mock-test-request--vec))
          probed invalidated)
      (cl-letf (((symbol-function 'tramp-rpc--call-with-timeout)
                 (lambda (_vec method _params _timeout _interval conn)
                   (setq probed (list method conn))
                   (signal 'remote-file-error '("dead tunnel"))))
                ((symbol-function 'tramp-rpc--invalidate-timed-out-connection)
                 (lambda (transport _vec _event) (setq invalidated transport))))
        (tramp-rpc--probe-live-connection vec connection process "test"))
      (should (equal probed (list "system.ping" connection)))
      (should (eq invalidated process)))))

(ert-deftest tramp-rpc-mock-test-request-probe-is-per-generation ()
  "A probe on one generation neither blocks nor repeats on another."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (tramp-rpc-mock-test-request--with-connection (other-process other-buffer
                                                   other)
      (let ((vec (tramp-rpc-mock-test-request--vec))
            probed)
        (cl-letf (((symbol-function 'tramp-rpc--call-with-timeout)
                   (lambda (_vec _method _params _timeout _interval conn)
                     (push conn probed)
                     ;; The other generation times out during this probe.
                     (when (eq conn connection)
                       (tramp-rpc--probe-live-connection
                        vec other other-process "other")
                       ;; This generation's probe timing out does not recurse.
                       (tramp-rpc--probe-live-connection
                        vec connection process "again")))))
          (tramp-rpc--probe-live-connection vec connection process "test"))
        (should (equal probed (list other connection)))
        (should-not (tramp-rpc-connection-probing connection))
        (should-not (tramp-rpc-connection-probing other))))))

(ert-deftest tramp-rpc-mock-test-stderr-buffer-is-bounded ()
  "Long-lived SSH stderr output must not grow without bound."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let ((stderr-buffer (generate-new-buffer " *tramp-rpc-stderr-test*"))
          (stderr-process nil))
      (unwind-protect
          (progn
            (setq stderr-process
                  (make-pipe-process :name "tramp-rpc-stderr-test"
                                     :buffer stderr-buffer :noquery t))
            (setf (tramp-rpc-connection-stderr-buffer connection) stderr-buffer)
            (with-current-buffer stderr-buffer
              (insert (make-string (* 2 tramp-rpc-stderr-buffer-limit) ?x))
              (insert "TAIL-MARKER"))
            (tramp-rpc--drain-connection-stderr connection)
            (with-current-buffer stderr-buffer
              (should (= (buffer-size) tramp-rpc-stderr-buffer-limit))
              (should (string-suffix-p "TAIL-MARKER" (buffer-string)))))
        (when (process-live-p stderr-process) (delete-process stderr-process))
        (when (buffer-live-p stderr-buffer) (kill-buffer stderr-buffer))))))

(defun tramp-rpc-mock-test-request--check-wait-quit (kind)
  "Abandon a KIND wait without disrupting other users of its transport."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let* ((vec (tramp-rpc-mock-test-request--vec))
           (tramp-rpc--connections (make-hash-table :test 'equal))
           (tramp-rpc--managed-processes (make-hash-table :test 'eq))
           (tramp-rpc--pid-index (make-hash-table :test 'equal))
           (relay (make-pipe-process :name "request-quit-relay" :noquery t))
           (pending (tramp-rpc-connection-pending-responses connection))
           callback-response)
      (unwind-protect
          (progn
            (puthash (tramp-rpc--connection-key vec) connection tramp-rpc--connections)
            (puthash relay (tramp-rpc-mock-test--remote-state relay :vec vec :pid 42 :connection-process process) tramp-rpc--managed-processes)
            (puthash (cons process 42) relay tramp-rpc--pid-index)
            ;; A different synchronous waiter and an async reader share this
            ;; transport.  Cancelling our request must not release either.
            (tramp-rpc--track-pending-request connection 900)
            (puthash 901 (lambda (response) (setq callback-response response))
                     (tramp-rpc-connection-async-callbacks connection))
            (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                       (lambda (_vec) connection))
                      ((symbol-function 'tramp-rpc-protocol-encode-request-with-id)
                       (lambda (&rest _) '(102 . "request")))
                      ((symbol-function 'process-send-string) #'ignore)
                      ((symbol-function 'accept-process-output)
                       (lambda (&rest _) (signal 'quit nil)))
                      ;; A regression must never attempt SSH cleanup in tests.
                      ((symbol-function 'tramp-rpc--cleanup-controlmaster-unlocked) #'ignore))
              (should
               (eq 'quit
                   (condition-case nil
                       (progn
                         (pcase kind
                           ('sync (tramp-rpc--call-with-timeout vec "test" nil 1 0))
                           ('batch (tramp-rpc--call-batch vec '(("test"))))
                           ('pipeline
                            (tramp-rpc--track-pending-request connection 102)
                            (tramp-rpc--track-pending-request connection 103)
                            (puthash 102 '(:id 102 :result completed) pending)
                            (tramp-rpc--receive-responses vec '(102 103) 1 connection)))
                         'returned)
                     (quit 'quit)))))
            (should (process-live-p process))
            (should (eq connection (tramp-rpc--get-connection vec)))
            (should (process-live-p relay))
            (should (gethash relay tramp-rpc--managed-processes))
            (should (equal '(900) (hash-table-keys pending)))
            (should (eq 'pending (gethash 900 pending)))
            ;; Deliver late and unrelated replies together through the filter.
            (let ((messages (list '(:id 102 :result abandoned)
                                  '(:id 103 :result abandoned)
                                  '(:id 900 :result other-waiter)
                                  '(:id 901 :result async-output))))
              (cl-letf (((symbol-function 'tramp-rpc-protocol-try-read-message)
                         (lambda (_buffer)
                           (set-marker (mark-marker) (point-max))
                           (pop messages))))
                (tramp-rpc--connection-filter process "responses")))
            (should (= 1 (hash-table-count pending)))
            (should (equal '(:id 900 :result other-waiter) (gethash 900 pending)))
            (should (equal '(:id 901 :result async-output) callback-response))
            ;; A new call must still complete on this exact connection.
            (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                       (lambda (_vec) (tramp-rpc--get-connection vec)))
                      ((symbol-function 'tramp-rpc-protocol-encode-request-with-id)
                       (lambda (&rest _) '(104 . "next")))
                      ((symbol-function 'process-send-string)
                       (lambda (target _bytes)
                         (should (eq process target))
                         (puthash 104 '(:id 104 :result next-result) pending))))
              (should (eq 'next-result
                          (tramp-rpc--call-with-timeout vec "next" nil 1 0)))))
        (remhash relay tramp-rpc--managed-processes)
        (remhash (cons process 42) tramp-rpc--pid-index)
        (when (process-live-p relay) (delete-process relay))))))

(ert-deftest tramp-rpc-mock-test-request-sync-wait-quit-preserves-generation ()
  "Quitting a synchronous wait preserves unrelated work and late reply routing."
  (tramp-rpc-mock-test-request--check-wait-quit 'sync))

(ert-deftest tramp-rpc-mock-test-request-batch-wait-quit-preserves-generation ()
  "Quitting a batch wait preserves unrelated work and late reply routing."
  (tramp-rpc-mock-test-request--check-wait-quit 'batch))

(ert-deftest tramp-rpc-mock-test-request-pipeline-wait-quit-preserves-generation ()
  "Quitting a partially completed pipeline preserves other transport users."
  (tramp-rpc-mock-test-request--check-wait-quit 'pipeline))

(ert-deftest tramp-rpc-mock-test-request-send-quit-retires-generation ()
  "An interrupted single or batch frame write still retires its transport."
  (dolist (kind '(sync batch))
    (tramp-rpc-mock-test-request--with-connection (process buffer)
      (let* ((vec (tramp-rpc-mock-test-request--vec))
             (tramp-rpc--connections (make-hash-table :test 'equal)))
        (puthash (tramp-rpc--connection-key vec) connection tramp-rpc--connections)
        (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                   (lambda (_vec) connection))
                  ((symbol-function 'process-send-string)
                   (lambda (&rest _) (signal 'quit nil)))
                  ((symbol-function 'tramp-rpc--cleanup-controlmaster-unlocked) #'ignore))
          (should
           (eq 'quit
               (condition-case nil
                   (progn
                     (if (eq kind 'sync)
                         (tramp-rpc--call-with-timeout vec "test" nil 1 0)
                       (tramp-rpc--call-batch vec '(("test"))))
                     'returned)
                 (quit 'quit)))))
        (should-not (process-live-p process))
        (should-not (tramp-rpc--get-connection vec))
        (should (zerop (hash-table-count
                        (tramp-rpc-connection-pending-responses connection))))))))

(ert-deftest tramp-rpc-mock-test-request-between-pipeline-frames-quit-preserves-generation ()
  "Quit while encoding a pipelined request sends nothing and keeps transport live."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let ((vec (tramp-rpc-mock-test-request--vec))
          (encodes 0)
          (sends 0))
      (cl-letf (((symbol-function 'tramp-rpc-protocol-encode-request-with-id)
                 (lambda (&rest _)
                   (if (= (cl-incf encodes) 2)
                       (signal 'quit nil)
                     '(201 . "request"))))
                ((symbol-function 'process-send-string)
                 (lambda (&rest _) (cl-incf sends)))
                ((symbol-function 'tramp-rpc--cleanup-controlmaster-unlocked) #'ignore))
        (should
         (eq 'quit
             (condition-case nil
                 (progn (tramp-rpc--send-requests vec '(("one") ("two")) connection)
                        'returned)
               (quit 'quit)))))
      ;; Frames are encoded before the single coalesced write, so nothing is sent.
      (should (= sends 0))
      (should (process-live-p process))
      (should (zerop (hash-table-count
                      (tramp-rpc-connection-pending-responses connection)))))))

(ert-deftest tramp-rpc-mock-test-request-partial-pipeline-send-quit-retires-generation ()
  "Quit during a coalesced pipelined write retires its ambiguously framed generation."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let* ((vec (tramp-rpc-mock-test-request--vec))
           (connection connection)
           (tramp-rpc--connections (make-hash-table :test 'equal))
           (next-id 200)
           (send-count 0)
           sent-bytes)
      (puthash (tramp-rpc--connection-key vec) connection tramp-rpc--connections)
      (cl-letf (((symbol-function 'tramp-rpc-protocol-encode-request-with-id)
                 (lambda (&rest _)
                   (setq next-id (1+ next-id))
                   (cons next-id (format "req-%d" next-id))))
                ((symbol-function 'process-send-string)
                 (lambda (_proc bytes)
                   (setq send-count (1+ send-count)
                         sent-bytes bytes)
                   (signal 'quit nil)))
                ((symbol-function 'tramp-rpc--cleanup-managed-processes) #'ignore)
                ((symbol-function 'tramp-rpc--cleanup-watches-for-connection) #'ignore)
                ((symbol-function 'tramp-rpc--cleanup-file-notify-for-connection) #'ignore)
                ((symbol-function 'tramp-rpc--clear-direnv-cache) #'ignore)
                ((symbol-function 'tramp-rpc--clear-file-caches-for-connection) #'ignore)
                ((symbol-function 'tramp-rpc-magit--clear-status-cache-for-connection) #'ignore)
                ((symbol-function 'tramp-rpc--cleanup-controlmaster-unlocked) #'ignore))
        (should
         (eq (condition-case nil
                 (progn
                   (tramp-rpc--send-requests
                    vec '(("one") ("two")) connection)
                   nil)
               (quit 'quit))
             'quit)))
      (should (= send-count 1))
      (should (equal sent-bytes "req-201req-202"))
      (should-not (process-live-p process))
      (should-not (tramp-rpc--get-connection vec))
      (should (zerop (hash-table-count
                      (tramp-rpc-connection-pending-responses connection)))))))

(ert-deftest tramp-rpc-mock-test-request-async-send-quit-retires-generation ()
  "Quit inside an async frame write retires its generation and callback."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let* ((vec (tramp-rpc-mock-test-request--vec))
           (connection connection)
           (tramp-rpc--connections (make-hash-table :test 'equal)))
      (puthash (tramp-rpc--connection-key vec) connection tramp-rpc--connections)
      (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                   (lambda (_vec) connection))
                ((symbol-function 'tramp-rpc-protocol-encode-request-with-id)
                 (lambda (&rest _) '(301 . "request")))
                ((symbol-function 'process-send-string)
                 (lambda (&rest _) (signal 'quit nil)))
                ((symbol-function 'tramp-rpc--cleanup-controlmaster-unlocked) #'ignore))
        (should
         (eq 'quit
             (condition-case nil
                 (progn
                   (tramp-rpc--call-async vec "test" nil #'ignore)
                   'returned)
               (quit 'quit)))))
      (should-not (process-live-p process))
      (should-not (tramp-rpc--get-connection vec))
      (should-not (gethash 301 (tramp-rpc-connection-async-callbacks connection))))))

(ert-deftest tramp-rpc-mock-test-request-pipeline-encode-error-preserves-generation ()
  "Failure before a pipelined transport write leaves the generation reusable."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let* ((vec (tramp-rpc-mock-test-request--vec))
           (connection connection)
           sent)
      (cl-letf (((symbol-function 'tramp-rpc-protocol-encode-request-with-id)
                 (lambda (&rest _) (error "encode failed")))
                ((symbol-function 'process-send-string)
                 (lambda (&rest _) (setq sent t))))
        (should-error
         (tramp-rpc--send-requests vec '(("one")) connection)))
      (should-not sent)
      (should (process-live-p process))
      (should (zerop (hash-table-count
                      (tramp-rpc-connection-pending-responses connection)))))))

(ert-deftest tramp-rpc-mock-test-request-pipeline-collects-partial-responses ()
  "Pipelined waiting retains partial completion and original ID order."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let* ((vec (tramp-rpc-mock-test-request--vec))
           (connection connection)
           (pending (tramp-rpc-connection-pending-responses connection))
           (tramp-rpc-poll-interval 0.001)
           delivered)
      (tramp-rpc--track-pending-request connection 301)
      (tramp-rpc--track-pending-request connection 302)
      (puthash 301 '(:id 301 :result first) pending)
      (cl-letf (((symbol-function 'accept-process-output)
                 (lambda (&rest _)
                   (unless delivered
                     (setq delivered t)
                     (puthash 302 '(:id 302 :result second) pending))
                   t)))
        (should
         (equal (tramp-rpc--receive-responses
                 vec '(301 302) 1 connection)
                '((301 :id 301 :result first)
                  (302 :id 302 :result second))))))))

(ert-deftest tramp-rpc-mock-test-request-pipeline-timeout-includes-stderr ()
  "Pipelined timeout diagnostics include missing IDs and SSH stderr."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let* ((stderr-buffer (generate-new-buffer " *tramp-rpc-request-stderr*"))
           (vec (tramp-rpc-mock-test-request--vec))
           (connection (progn (setf (tramp-rpc-connection-stderr-buffer connection)
                                    stderr-buffer)
                              connection))
           message)
      (unwind-protect
          (progn
            (with-current-buffer stderr-buffer (insert "permission denied"))
            (cl-letf (((symbol-function 'tramp-rpc--invalidate-timed-out-connection)
                       #'ignore))
              (condition-case err
                  (tramp-rpc--receive-responses vec '(401 402) 0 connection)
                (remote-file-error
                 (setq message (error-message-string err)))))
            (should (string-match-p "missing ids: (401 402)" message))
            (should (string-match-p "SSH stderr: permission denied" message)))
        (kill-buffer stderr-buffer)))))

(ert-deftest tramp-rpc-mock-test-request-timeout-invalidates-ssh-generation ()
  "Timeout invalidation removes the transport and its ControlMaster."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let* ((vec (tramp-rpc-mock-test-request--vec))
           (connection connection)
           (tramp-rpc--connections (make-hash-table :test 'equal))
           controlmaster-cleaned)
      (puthash (tramp-rpc--connection-key vec) connection tramp-rpc--connections)
      (cl-letf (((symbol-function 'tramp-rpc--cleanup-managed-processes) #'ignore)
                ((symbol-function 'tramp-rpc--cleanup-watches-for-connection) #'ignore)
                ((symbol-function 'tramp-rpc--cleanup-file-notify-for-connection) #'ignore)
                ((symbol-function 'tramp-rpc--clear-direnv-cache) #'ignore)
                ((symbol-function 'tramp-rpc--clear-file-caches-for-connection) #'ignore)
                ((symbol-function 'tramp-rpc-magit--clear-status-cache-for-connection) #'ignore)
                ((symbol-function 'tramp-rpc--cleanup-controlmaster-unlocked)
                 (lambda (cleaned-vec)
                   (setq controlmaster-cleaned cleaned-vec))))
        (tramp-rpc--invalidate-timed-out-connection
         process vec "test timeout\n"))
      (should-not (process-live-p process))
      (should-not (tramp-rpc--get-connection vec))
      (should (equal vec controlmaster-cleaned)))))

(ert-deftest tramp-rpc-mock-test-request-wait-timeout-preserves-managed-processes ()
  "A completed request write timing out must not retire shared processes."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let* ((vec (tramp-rpc-mock-test-request--vec))
           (connection connection)
           (clock (tramp-rpc-mock-test-request--timeout-clock))
           (_ (setf (tramp-rpc-connection-probing connection) t))
           (tramp-rpc--connections (make-hash-table :test 'equal))
           (tramp-rpc--managed-processes (make-hash-table :test 'eq))
           (tramp-rpc--pid-index (make-hash-table :test 'equal))
           (managed-process
            (make-pipe-process :name "tramp-rpc-timeout-managed-process"
                               :noquery t)))
      (puthash (tramp-rpc--connection-key vec) connection tramp-rpc--connections)
      (puthash managed-process (tramp-rpc-mock-test--remote-state managed-process :vec vec :pid 999 :connection-process process) tramp-rpc--managed-processes)
      (puthash (cons process 999) managed-process tramp-rpc--pid-index)
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                       (lambda (_vec) connection))
                      ((symbol-function 'tramp-rpc-protocol-encode-request-with-id)
                       (lambda (&rest _) '(109 . "request")))
                      ((symbol-function 'process-send-string)
                       #'ignore)
                      ((symbol-function 'float-time) clock))
              (should-error
               (tramp-rpc--call-with-timeout vec "slow" nil 0 0)
               :type 'remote-file-error))
            (should (process-live-p process))
            (should (eq connection (tramp-rpc--get-connection vec)))
            (should (process-live-p managed-process))
            (should (gethash managed-process tramp-rpc--managed-processes))
            (should (zerop (hash-table-count
                            (tramp-rpc-connection-pending-responses connection)))))
        (remhash managed-process tramp-rpc--managed-processes)
        (remhash (cons process 999) tramp-rpc--pid-index)
        (when (process-live-p managed-process)
          (delete-process managed-process))))))

(ert-deftest tramp-rpc-mock-test-request-deferred-quit-preserves-sent-frame ()
  "A keyboard quit deferred until after a complete write preserves transport."
  (tramp-rpc-mock-test-request--with-connection (process _buffer)
    (let* ((vec (tramp-rpc-mock-test-request--vec))
           (connection connection)
           (tramp-rpc--connections (make-hash-table :test 'equal))
           (quit-flag nil))
      (puthash (tramp-rpc--connection-key vec) connection tramp-rpc--connections)
      (cl-letf (((symbol-function 'process-send-string)
                 (lambda (&rest _) (setq quit-flag t))))
        (should
         (eq (condition-case nil
                 (progn
                   (tramp-rpc--send-request-frame
                    connection vec "request" "interrupted write\n")
                   ;; Ensure a deferred quit fires inside this condition-case
                   ;; even when bytecode does not poll `quit-flag' on return.
                   (when quit-flag (signal 'quit nil))
                   nil)
               (quit 'quit))
             'quit)))
      (setq quit-flag nil)
      (should (process-live-p process))
      (should (eq connection (tramp-rpc--get-connection vec))))))

(ert-deftest tramp-rpc-mock-test-request-timeout-preserves-replacement-controlmaster ()
  "Timeout cleanup does not tear down a replacement connection."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let* ((vec (tramp-rpc-mock-test-request--vec))
           (replacement-buffer (generate-new-buffer
                                " *tramp-rpc-mock-test-replacement*"))
           (replacement (make-pipe-process
                         :name "tramp-rpc-mock-test-replacement"
                         :buffer replacement-buffer :noquery t))
           (old-connection connection)
           (replacement-connection
            (tramp-rpc--attach-connection
             (tramp-rpc--make-connection :process replacement
                                         :buffer replacement-buffer :vec vec)))
           (tramp-rpc--connections (make-hash-table :test 'equal))
           cleanup-attempted)
      (unwind-protect
          (progn
            (puthash (tramp-rpc--connection-key vec) replacement-connection
                     tramp-rpc--connections)
            (cl-letf (((symbol-function 'tramp-rpc--cleanup-managed-processes)
                       #'ignore)
                      ((symbol-function 'tramp-rpc--cleanup-watches-for-connection)
                       #'ignore)
                      ((symbol-function 'tramp-rpc--cleanup-file-notify-for-connection)
                       #'ignore)
                      ((symbol-function 'tramp-rpc--controlmaster-socket-path)
                       (lambda (_vec) (setq cleanup-attempted t))))
              (tramp-rpc--invalidate-timed-out-connection
               process vec "test timeout\n"))
            (should-not (process-live-p process))
            (should (process-live-p replacement))
            (should (eq replacement-connection
                        (tramp-rpc--get-connection vec)))
            (should-not cleanup-attempted))
        (when (process-live-p replacement)
          (delete-process replacement))
        (when (buffer-live-p replacement-buffer)
          (kill-buffer replacement-buffer))))))

(ert-deftest tramp-rpc-mock-test-request-timeout-preserves-shared-controlmaster ()
  "Timeout cleanup does not tear down a ControlMaster shared with a live connection."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let* ((vec (tramp-rpc-mock-test-request--vec))
           (other-buffer (generate-new-buffer " *tramp-rpc-mock-test-shared*"))
           (other (make-pipe-process :name "tramp-rpc-mock-test-shared"
                                     :buffer other-buffer :noquery t))
           (other-vec (tramp-dissect-file-name "/rpc:shared-test:/tmp/"))
           (old-connection connection)
           (other-connection
            (tramp-rpc--attach-connection
             (tramp-rpc--make-connection :process other :buffer other-buffer
                                         :vec other-vec)))
           (tramp-rpc--connections (make-hash-table :test 'equal))
           cleanup-attempted)
      (unwind-protect
          (progn
            (puthash (tramp-rpc--connection-key vec) old-connection
                     tramp-rpc--connections)
            (puthash (tramp-rpc--connection-key other-vec) other-connection
                     tramp-rpc--connections)
            (cl-letf (((symbol-function 'tramp-rpc--cleanup-managed-processes)
                       #'ignore)
                      ((symbol-function 'tramp-rpc--cleanup-watches-for-connection)
                       #'ignore)
                      ((symbol-function 'tramp-rpc--cleanup-file-notify-for-connection)
                       #'ignore)
                      ((symbol-function 'tramp-rpc--clear-direnv-cache) #'ignore)
                      ((symbol-function 'tramp-rpc--clear-file-caches-for-connection)
                       #'ignore)
                      ((symbol-function 'tramp-rpc-magit--clear-status-cache-for-connection)
                       #'ignore)
                      ((symbol-function 'tramp-rpc--controlmaster-socket-path)
                       (lambda (_v) "/tmp/tramp-rpc-mock-shared-socket"))
                      ((symbol-function 'tramp-rpc--cleanup-controlmaster-unlocked)
                       (lambda (_v) (setq cleanup-attempted t))))
              (tramp-rpc--invalidate-timed-out-connection
               process vec "test timeout\n"))
            (should-not (process-live-p process))
            (should (process-live-p other))
            (should (eq other-connection
                        (tramp-rpc--get-connection other-vec)))
            (should-not cleanup-attempted))
        (when (process-live-p other)
          (delete-process other))
        (when (buffer-live-p other-buffer)
          (kill-buffer other-buffer))))))

(ert-deftest tramp-rpc-mock-test-request-callback-error-does-not-strand-next-frame ()
  "A failing async callback does not stop delivery of buffered responses."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let ((callbacks (tramp-rpc-connection-async-callbacks connection))
          (messages (list '(:id 201 :result first)
                          '(:id 202 :result second))))
      (puthash 201 (lambda (_response) (error "callback failed")) callbacks)
      (tramp-rpc--track-pending-request connection 202)
      (cl-letf (((symbol-function 'tramp-rpc-protocol-try-read-message)
                 (lambda (_buffer)
                   (set-marker (mark-marker) (point-max))
                   (pop messages))))
        (tramp-rpc--connection-filter process "two responses"))
      (should-not (gethash 201 callbacks))
      (should (equal '(:id 202 :result second)
                     (gethash 202 (tramp-rpc-connection-pending-responses connection)))))))

(defun tramp-rpc-mock-test-request--assert-notification-survives-wait
    (vec connection-process deliver wait)
  "Assert a relay notification received inside a synchronous RPC wait is handled.
CONNECTION-PROCESS is the transport the waiter listens on.  DELIVER runs
inside the first `accept-process-output\=' and must buffer the response the
waiter expects.  WAIT performs the synchronous call; its value is returned.
The helper also verifies that the output payload in the notification is queued."
  (let* ((relay (make-pipe-process
                 :name "tramp-rpc-mock-test-request-relay"
                 :noquery t))
         (tramp-rpc--managed-processes (make-hash-table :test 'eq))
         (tramp-rpc--pid-index (make-hash-table :test 'equal))
         (original-accept-process-output
          (symbol-function 'accept-process-output))
         queued-output
         response-delivered
         result)
    (unwind-protect
        (progn
          (puthash relay (tramp-rpc-mock-test--remote-state relay :vec vec :pid 42 :connection-process connection-process :stderr-buffer nil :pending-output nil :pending-exit nil :delivery-timer nil) tramp-rpc--managed-processes)
          (puthash (cons connection-process 42) relay tramp-rpc--pid-index)
          (cl-letf (((symbol-function 'tramp-rpc--queue-process-output)
                     (lambda (_proc stdout _stderr _buf)
                       (setq queued-output stdout)))
                    ((symbol-function 'accept-process-output)
                     (lambda (&rest args)
                       (if response-delivered
                           (apply original-accept-process-output args)
                         (setq response-delivered t)
                         (tramp-rpc--handle-process-notification
                          connection-process "process.output"
                          '((pid . 42) (stdout . "ping")))
                         (funcall deliver)
                         t))))
            (setq result (funcall wait)))
          (should (equal queued-output "ping"))
          result)
      (when (process-live-p relay)
        (delete-process relay)))))

(ert-deftest tramp-rpc-mock-test-request-wait-preserves-async-process-notification ()
  "A push notification received during a sync wait is handled without disrupting the wait."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let ((vec (tramp-rpc-mock-test-request--vec))
          (tramp-rpc--connections (make-hash-table :test 'equal)))
      (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                 (lambda (_vec) connection))
                ((symbol-function 'tramp-rpc-protocol-encode-request-with-id)
                 (lambda (&rest _) '(301 . "request")))
                ((symbol-function 'process-send-string)
                 #'ignore))
        (should (eq 'done
                    (tramp-rpc-mock-test-request--assert-notification-survives-wait
                     vec process
                     (lambda ()
                       (puthash 301 '(:id 301 :result done)
                                (tramp-rpc-connection-pending-responses connection)))
                     (lambda ()
                       (tramp-rpc--call-with-timeout
                        vec "test" nil 1 0.01)))))))))

(ert-deftest tramp-rpc-mock-test-request-batch-wait-preserves-async-process-notification ()
  "A push notification received during a batch wait is handled without disrupting the wait."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let ((vec (tramp-rpc-mock-test-request--vec))
          (tramp-rpc--connections (make-hash-table :test 'equal)))
      (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                 (lambda (_vec) connection))
                ((symbol-function 'tramp-rpc-protocol-encode-request-with-id)
                 (lambda (&rest _) '(302 . "batch")))
                ((symbol-function 'process-send-string)
                 #'ignore))
        (should (equal '(batch-result)
                       (tramp-rpc-mock-test-request--assert-notification-survives-wait
                        vec process
                        (lambda ()
                          (puthash 302 '(:id 302 :result ((results . (((result . batch-result))))))
                                   (tramp-rpc-connection-pending-responses connection)))
                        (lambda ()
                          (tramp-rpc--call-batch vec '(("test" . nil)))))))))))

(ert-deftest tramp-rpc-mock-test-request-receive-preserves-async-process-notification ()
  "A push notification received during a pipelined wait is handled without disrupting the wait."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let ((vec (tramp-rpc-mock-test-request--vec))
          (tramp-rpc--connections (make-hash-table :test 'equal)))
      (tramp-rpc--track-pending-request connection 303)
      (should (equal '((303 . (:id 303 :result pipelined)))
                     (tramp-rpc-mock-test-request--assert-notification-survives-wait
                      vec process
                      (lambda ()
                        (puthash 303 '(:id 303 :result pipelined)
                                 (tramp-rpc-connection-pending-responses connection)))
                      (lambda ()
                        (tramp-rpc--receive-responses
                         vec '(303) 1 connection))))))))

(ert-deftest tramp-rpc-mock-test-request-batch-timeout-cleans-id ()
  "A batch timeout releases its request ID and response table."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let ((_ (setf (tramp-rpc-connection-probing connection) t))
          (vec (tramp-rpc-mock-test-request--vec))
          (tramp-rpc--connections (make-hash-table :test 'equal))
          invalidated)
      (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                 (lambda (_vec) connection))
                ((symbol-function 'tramp-rpc-protocol-encode-request-with-id)
                 (lambda (&rest _) '(102 . "batch")))
                ((symbol-function 'process-send-string) #'ignore)
                ((symbol-function 'tramp-rpc--invalidate-timed-out-connection)
                 (lambda (timed-out-process timed-out-vec _event)
                   (setq invalidated (list timed-out-process timed-out-vec))))
                ((symbol-function 'float-time) (tramp-rpc-mock-test-request--timeout-clock)))
        (should-error (tramp-rpc--call-batch vec '(("test" . nil)))
                      :type 'remote-file-error)
        (should-not invalidated)
        (should (zerop (hash-table-count
                        (tramp-rpc-connection-pending-responses connection))))))))

(ert-deftest tramp-rpc-mock-test-request-batch-uses-configured-timeout ()
  "Batch RPC calls wait for the configured synchronous timeout."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let ((vec (tramp-rpc-mock-test-request--vec))
          (tramp-rpc-call-timeout 75)
          (tramp-rpc--connections (make-hash-table :test 'equal))
          (clock-calls 0))
      (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                 (lambda (_vec) connection))
                ((symbol-function 'tramp-rpc-protocol-encode-request-with-id)
                 (lambda (&rest _) '(103 . "batch")))
                ((symbol-function 'process-send-string) #'ignore)
                ((symbol-function 'float-time)
                 (lambda (&rest _)
                   (setq clock-calls (1+ clock-calls))
                   (if (<= clock-calls 2) 0 50)))
                ((symbol-function 'accept-process-output)
                 (lambda (&rest _)
                   (puthash 103 '(:id 103 :result ((results . (((result . batch-result))))))
                            (tramp-rpc-connection-pending-responses connection))
                   t)))
        (should (equal '(batch-result)
                       (tramp-rpc--call-batch vec '(("test" . nil)))))))))

(ert-deftest tramp-rpc-mock-test-request-pipeline-death-keeps-receive-on-old-generation ()
  "A pipeline receives its injected error from the generation that sent it."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let* ((replacement-buffer (generate-new-buffer " *tramp-rpc-replacement*"))
           (replacement (make-pipe-process :name "tramp-rpc-replacement"
                                           :buffer replacement-buffer :noquery t))
           (vec (tramp-rpc-mock-test-request--vec))
           (old-connection connection)
           (replacement-connection
            (tramp-rpc--attach-connection
             (tramp-rpc--make-connection :process replacement
                                         :buffer replacement-buffer :vec vec)))
           (tramp-rpc--connections (make-hash-table :test 'equal))
           (ensure-calls 0))
      (unwind-protect
          (progn
            (puthash (tramp-rpc--connection-key vec) old-connection
                     tramp-rpc--connections)
            (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                       (lambda (_vec)
                         (setq ensure-calls (1+ ensure-calls))
                         (tramp-rpc--get-connection vec)))
                      ((symbol-function 'tramp-rpc-protocol-encode-request-with-id)
                       (lambda (&rest _) '(103 . "request")))
                      ((symbol-function 'process-send-string)
                       (lambda (&rest _)
                         (puthash (tramp-rpc--connection-key vec)
                                  replacement-connection tramp-rpc--connections)
                         (tramp-rpc--cleanup-connection-generation
                          process vec "closed\n" :transport-death))))
              (should (equal '((:error -32098 :message "RPC transport closed for request-test (closed)"))
                             (tramp-rpc--call-pipelined vec '(("test" . nil)))))
              (should (= ensure-calls 1))
              (should (zerop (hash-table-count
                        (tramp-rpc-connection-pending-responses connection))))
              (should (eq replacement
                          (tramp-rpc--connection-transport (tramp-rpc--get-connection vec)))))
        (when (process-live-p replacement)
          (delete-process replacement))
        (when (buffer-live-p replacement-buffer)
          (kill-buffer replacement-buffer)))))))

(ert-deftest tramp-rpc-mock-test-request-user-quit-cleans-id ()
  "User quit while synchronously waiting releases the request ID."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let ((vec (tramp-rpc-mock-test-request--vec))
          (tramp-rpc--connections (make-hash-table :test 'equal)))
      (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                 (lambda (_vec) connection))
                ((symbol-function 'tramp-rpc-protocol-encode-request-with-id)
                 (lambda (&rest _) '(105 . "quit")))
                ((symbol-function 'process-send-string) #'ignore)
                ((symbol-function 'accept-process-output)
                 (lambda (&rest _) (signal 'quit nil))))
        (condition-case nil
            (tramp-rpc--call-with-timeout vec "test" nil 30 0)
          (quit nil))
        (should (zerop (hash-table-count
                        (tramp-rpc-connection-pending-responses connection))))))))

(ert-deftest tramp-rpc-mock-test-request-send-error-cleans-id ()
  "A send failure before waiting releases the request ID."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let ((vec (tramp-rpc-mock-test-request--vec))
          (tramp-rpc--connections (make-hash-table :test 'equal)))
      (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                 (lambda (_vec) connection))
                ((symbol-function 'tramp-rpc-protocol-encode-request-with-id)
                 (lambda (&rest _) '(106 . "send-error")))
                ((symbol-function 'process-send-string)
                 (lambda (&rest _) (error "send failed"))))
        (should-error (tramp-rpc--call-with-timeout vec "test" nil 30 0))
        (should (zerop (hash-table-count
                        (tramp-rpc-connection-pending-responses connection))))))))

(ert-deftest tramp-rpc-mock-test-request-non-essential-bailout-cleans-id ()
  "A non-essential locked wait releases the request ID."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let ((vec (tramp-rpc-mock-test-request--vec))
          (non-essential t)
          (tramp-rpc--connections (make-hash-table :test 'equal)))
      (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
                 (lambda (_vec) connection))
                ((symbol-function 'tramp-rpc-protocol-encode-request-with-id)
                 (lambda (&rest _) '(107 . "bail")))
                ((symbol-function 'process-send-string) #'ignore)
                ((symbol-function 'tramp-rpc--process-accessible-p)
                 #'ignore))
        (should (eq 'non-essential
                    (catch 'non-essential
                      (tramp-rpc--call-with-timeout vec "test" nil 30 0)
                      nil)))
        (should (zerop (hash-table-count
                        (tramp-rpc-connection-pending-responses connection))))))))

(ert-deftest tramp-rpc-mock-test-request-transport-death-response-is-not-overwritten ()
  "Late normal output cannot overwrite a transport error awaiting its waiter."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let ((vec (tramp-rpc-mock-test-request--vec))
          (tramp-rpc--connections (make-hash-table :test 'equal)))
      (tramp-rpc--track-pending-request connection 108)
      (tramp-rpc--cleanup-connection-generation process vec "closed\n"
                                                 :transport-death)
      (let ((messages (list '(:id 108 :result late))))
        (cl-letf (((symbol-function 'tramp-rpc-protocol-try-read-message)
                   (lambda (_buffer)
                     (set-marker (mark-marker) (point-max))
                     (pop messages))))
          (tramp-rpc--connection-filter process "late")))
      (let ((response (tramp-rpc--find-response-by-id connection 108)))
        (should (tramp-rpc-protocol-error-p response))
        (should (= -32098 (tramp-rpc-protocol-error-code response))))
      (should (zerop (hash-table-count
                        (tramp-rpc-connection-pending-responses connection)))))))

(ert-deftest tramp-rpc-mock-test-request-abandon-one-preserves-live-request ()
  "Releasing one request does not discard another live request's response."
  (tramp-rpc-mock-test-request--with-connection (process buffer)
    (let ((pending (tramp-rpc-connection-pending-responses connection)))
      (tramp-rpc--track-pending-request connection 109)
      (tramp-rpc--track-pending-request connection 110)
      (puthash 110 '(:id 110 :result live) pending)
      (tramp-rpc--release-pending-requests connection '(109))
      (should (equal '(110) (hash-table-keys pending)))
      (should (equal '(:id 110 :result live) (gethash 110 pending)))
      (should (= 1 (hash-table-count pending))))))

(ert-deftest tramp-rpc-mock-test-request-batch-pins-all-chunks ()
  "Pipelined batch chunks stay pinned to the original captured connection."
  (let ((vec (tramp-rpc-mock-test-request--vec))
        (tramp-rpc--batch-max-entries 2)
        (requests '(("a") ("b") ("c")))
        (generation 'original)
        (ensures 0)
        sent-reqs
        send-conn
        recv-conn)
    (cl-letf (((symbol-function 'tramp-rpc--ensure-connection)
               (lambda (_vec) (cl-incf ensures) generation))
              ((symbol-function 'tramp-rpc--send-requests)
               (lambda (_vec reqs &optional connection)
                 (setq send-conn connection
                       sent-reqs reqs
                       generation 'replacement)
                 (number-sequence 1 (length reqs))))
              ((symbol-function 'tramp-rpc--receive-responses)
               (lambda (_vec ids _timeout &optional connection)
                 (setq recv-conn connection)
                 (cl-mapcar
                  (lambda (id req)
                    (cons id
                          (list :id id
                                :result
                                `((results
                                   . ,(mapcar
                                       (lambda (entry)
                                         `((result . ,(alist-get 'method entry))))
                                       (append (alist-get 'requests (cdr req)) nil)))))))
                  ids sent-reqs))))
      (should (equal (tramp-rpc--call-batch vec requests) '("a" "b" "c"))))
    (should (= ensures 1))
    (should (= (length sent-reqs) 2))
    (should (eq send-conn 'original))
    (should (eq recv-conn 'original))))

(ert-deftest tramp-rpc-mock-test-request-batch-rejects-short-results ()
  "Missing batch results are protocol failures, not successful nil values."
  (cl-letf (((symbol-function 'tramp-rpc--call)
             (lambda (&rest _) '((results . (((result . nil))))))))
    (should-error (tramp-rpc--call-batch-1
                   (tramp-rpc-mock-test-request--vec) '(("a") ("b")))
                  :type 'remote-file-error)
    (should (equal (tramp-rpc--call-batch-1
                    (tramp-rpc-mock-test-request--vec) '(("a")))
                   '(nil)))))

;;; tramp-rpc-request-tests.el ends here
