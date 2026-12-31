;; -*- lexical-binding: t -*-
(require 'cl-lib)
(add-to-list 'load-path (expand-file-name ".." (file-name-directory load-file-name)))
(require 'memo-rpc)
(require 'memo-api)

(defun check (cond fmt &rest args)
  (unless cond
    (princ (format "FAIL: %s\n" (apply #'format fmt args)))
    (kill-emacs 1))
  (princ (format "PASS: %s\n" (apply #'format fmt args))))

(defun wait-until (timeout f)
  (let ((deadline (+ (float-time) timeout)))
    (while (and (< (float-time) deadline) (not (funcall f)))
      (accept-process-output nil 0.05)
      (sleep-for 0.05))
    (funcall f)))

;; Business API response processing.
(check (equal (memo-api--normalize
               '(:ok t :none :json-false :items [(:x 1) :flag :json-false]))
              '(:ok t :none nil :items ((:x 1) :flag nil)))
       "normalize JSON arrays to lists and booleans to t/nil")
(check (equal (memo-api-format-timestamp
               '(:year 2026 :month 12 :day 20 :hasTime t :hour 9))
              "2026-12-20 09:00")
       "timestamp formats omitted zero minute")
(check (null (memo-api-format-date '(:hasDate :json-false)))
       "date without hasDate yields nil")
(check (equal (memo-api-format-date
               '(:hasDate t :year 2026 :month 12 :day 20 :hasTime nil))
              "2026-12-20")
       "date-only value formats without time")

(let ((org-file (getenv "MEMO_TEST_ORG_FILE")))
  (memo-rpc-connect)
  (check (eq (memo-rpc-state) 'ready) "connected and ready")

  ;; Open-file reporting and indirect dedup.
  (find-file org-file)
  (let ((files (append (memo-rpc-open-files) nil)))
    (check (= (length files) 1) "one open file reported: %S" files)
    (check (equal (plist-get (car files) :path) org-file) "access path reported"))
  (let ((clone (clone-indirect-buffer "rpc-indirect" nil t)))
    (let ((files (append (memo-rpc-open-files) nil)))
      (check (= (length files) 1) "indirect buffer deduplicated"))
    (with-current-buffer "rpc-indirect" (kill-buffer)))
  (with-current-buffer (find-file-noselect org-file)
    (let ((indirect (make-indirect-buffer (current-buffer) "rpc-ind2" t)))
      (check (= (length (append (memo-rpc-open-files) nil)) 1) "make-indirect deduplicated")
      (kill-buffer indirect)))

  ;; Wait for startup sync and query tasks/timeline/outline.
  (check (wait-until 8 (lambda ()
                         (condition-case nil
                             (let ((r (memo-api-tasks)))
                               (equal (plist-get (plist-get r :coverage) :state) "complete"))
                           (error nil))))
         "index coverage becomes complete")
  (let* ((resp (memo-api-tasks))
         (tasks (append (plist-get resp :tasks) nil)))
    (check (= (length tasks) 1) "one formal task")
    (check (equal (plist-get (plist-get (car tasks) :node) :orgId) "task-1") "task id"))
  (let ((resp (memo-api-outline)))
    (check (= (length (append (plist-get resp :outline) nil)) 1) "outline root"))
  (let ((resp (memo-api-timeline (list :date "2026-12-20"))))
    (check (equal (plist-get (plist-get resp :coverage) :state) "complete") "timeline coverage")
    (check (listp (plist-get resp :entries)) "timeline entries present"))

  ;; Modify unopened file via real Go RPC, then verify file and index update.
  (let* ((hash (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (insert-file-contents-literally org-file)
                 (secure-hash 'sha256 (current-buffer))))
         (bind (list :operation "task.complete"
                     :target (list :kind "node" :orgId "task-1")
                     :realPath org-file :accessPath org-file
                     :readMode "saved" :savedHash hash
                     :preconditions (list :expectedState "TODO")))
         (res (memo-api-modify bind)))
    (check (equal (plist-get res :category) "applied") "modify applied: %S" res)
    (check (equal (plist-get res :persistence) "persisted") "modify persisted")
    (let ((content (with-temp-buffer
                     (insert-file-contents org-file)
                     (buffer-string))))
      (check (string-match-p "\\* DONE 搜索服务" content) "file updated"))
    ;; Save event bridge updates index without waiting for the scan interval.
    (check (wait-until 4 (lambda ()
                           (let ((tresp (memo-api-tasks)))
                             (cl-some (lambda (t)
                                        (equal (plist-get (plist-get t :node) :todoKeyword) "DONE"))
                                      (append (plist-get tresp :tasks) nil)))))
           "index updated after save bridge")
    ;; Stale saved hash is rejected with a structured result.
    (let ((stale (memo-api-modify bind)))
      (check (equal (plist-get stale :category) "rejected") "stale rejected")
      (check (equal (plist-get stale :reason) "version-conflict") "stale reason")))

  ;; Standard JSON-RPC error maps to memo-rpc-error.
  (let ((err (condition-case e
                 (progn (memo-rpc-request 'memo/noSuchMethod nil) nil)
               (memo-rpc-error (error-message-string e)))))
    (check (and err (stringp err)) "unknown method signals memo-rpc-error: %S" err))

  ;; Disconnect/reconnect lifecycle (client-initiated).
  (memo-rpc-disconnect)
  (check (eq (memo-rpc-state) 'closed) "disconnected state")
  (memo-rpc-connect)
  (check (memo-rpc-ready-p) "reconnected ready")
  (memo-api-coverage)

  ;; Server crash recovery (D122): automatic reconnect with backoff, then
  ;; handshake + open-file report after the service restarts.
  (let ((server-pid (string-to-number (or (getenv "MEMO_TEST_SERVER_PID") "0")))
        (bin (getenv "MEMO_TEST_SERVER_BIN")))
    (setq memo-rpc-reconnect-initial-delay 0.15
          memo-rpc-reconnect-max-delay 0.5)
    (signal-process server-pid 'SIGTERM)
    (check (wait-until 3 (lambda () (not (memo-rpc-ready-p))))
           "client notices server death")
    (check (wait-until 2 (lambda () (memq (memo-rpc-state) '(disconnected connecting))))
           "client enters reconnect state")
    (sleep-for 0.4)
    (check (or (eq (memo-rpc-state) 'disconnected) (eq (memo-rpc-state) 'connecting))
           "client stays disconnected while service is down")
    (let* ((env (copy-sequence process-environment))
           (proc (let ((process-environment env))
                   (setenv "XDG_RUNTIME_DIR" (getenv "MEMO_TEST_RUN_DIR"))
                   (make-process
                    :name "memo-rpc-restart-server"
                    :command (list bin
                                   "--data-dir" (getenv "MEMO_TEST_DATA_DIR")
                                   "--index-dir" (getenv "MEMO_TEST_INDEX_DIR")
                                   "--org-root" (getenv "MEMO_TEST_ORG_ROOT")
                                   "--raw-domain" "sessions"
                                   "--scan-interval" "1s"
                                   "--reconcile-interval" "1s")
                    :connection-type 'pipe
                    :noquery t))))
      (unwind-protect
          (progn
            (check (wait-until 8 #'memo-rpc-ready-p)
                   "client automatically reconnects after restart")
            (let ((tasks (memo-api-tasks)))
              (check (equal (plist-get (plist-get tasks :coverage) :state) "complete")
                     "business query works after reconnect")))
        (ignore-errors (signal-process (process-id proc) 'SIGTERM))
        (ignore-errors (delete-process proc)))))
  (princ "ALL PASS\n"))
