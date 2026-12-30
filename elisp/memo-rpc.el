;;; memo-rpc.el --- Memo RPC client over jsonrpc.el -*- lexical-binding: t; -*-

;; Copyright (c) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; D120–D122: Memo business RPC client using Emacs-builtin jsonrpc.el over a
;; local Unix socket.  Handles initialize/version handshake, reportOpenFiles
;; with base-buffer deduplication, request timeout and memo/cancel, state
;; tracking, and exponential reconnect without replaying old requests.

;;; Code:

(require 'cl-lib)
(require 'jsonrpc)
(require 'subr-x)

(defconst memo-rpc-protocol-version 1)
(defconst memo-rpc-client-version "0.0.0-s1")

(defcustom memo-rpc-request-timeout 10.0
  "Default Memo RPC request timeout in seconds (D121)."
  :type 'number :group 'memo)

(defcustom memo-rpc-reconnect-initial-delay 1.0
  "Initial reconnect delay in seconds (D122)."
  :type 'number :group 'memo)

(defcustom memo-rpc-reconnect-max-delay 30.0
  "Maximum reconnect delay in seconds (D122)."
  :type 'number :group 'memo)

(defvar memo-rpc-socket-override nil
  "Optional explicit Memo RPC socket path for tests.")
(defvar memo-rpc-lsp-socket-override nil
  "Optional explicit Memo LSP socket path for tests.")

(defvar memo-rpc-ready-hook nil
  "Hook run after handshake and open-file report succeed.")

(defvar memo-rpc--conn nil)
(defvar memo-rpc--proc nil)
(defvar memo-rpc--state 'disconnected)
(defvar memo-rpc--reconnect-timer nil)
(defvar memo-rpc--reconnect-delay nil)
(defvar memo-rpc--closing nil)

(define-error 'memo-rpc-error "Memo RPC error")

(defun memo-rpc-socket-path ()
  "Resolve the Memo RPC socket path using D122 rules."
  (or memo-rpc-socket-override
      (getenv "MEMO_RPC_SOCKET")
      (let ((runtime (getenv "XDG_RUNTIME_DIR")))
        (when (and runtime (not (string-empty-p runtime)))
          (expand-file-name "memo/memo.sock" runtime)))
      (user-error "Memo RPC socket path unavailable: set MEMO_RPC_SOCKET or XDG_RUNTIME_DIR")))

(defun memo-rpc-lsp-socket-path ()
  "Resolve the Memo LSP socket path using D123 rules."
  (or memo-rpc-lsp-socket-override
      (getenv "MEMO_LSP_SOCKET")
      (let ((runtime (getenv "XDG_RUNTIME_DIR")))
        (when (and runtime (not (string-empty-p runtime)))
          (expand-file-name "memo/lsp.sock" runtime)))
      (user-error "Memo LSP socket path unavailable: set MEMO_LSP_SOCKET or XDG_RUNTIME_DIR")))

(defun memo-rpc-state ()
  "Return current connection state symbol."
  memo-rpc--state)

(defun memo-rpc-ready-p ()
  "Return non-nil when the Memo RPC connection is ready."
  (and (eq memo-rpc--state 'ready)
       memo-rpc--conn
       (process-live-p memo-rpc--proc)))

(defun memo-rpc-open-files ()
  "Collect base-buffer visited files deduplicated by truename (D115, D121)."
  (let ((seen (make-hash-table :test #'equal))
        files)
    (dolist (buf (buffer-list))
      (unless (buffer-base-buffer buf)
        (let ((file (buffer-file-name buf)))
          (when (and file (buffer-live-p buf))
            (let* ((abs (expand-file-name file))
                   (true (ignore-errors (file-truename abs))))
              (when (and true (not (gethash true seen)))
                (puthash true t seen)
                (push (list :path abs) files)))))))
    (vconcat (nreverse files))))

(defun memo-rpc--handle-shutdown (conn)
  "Handle process shutdown for CONN."
  (when (eq conn memo-rpc--conn)
    (unless memo-rpc--closing
      (setq memo-rpc--conn nil
            memo-rpc--proc nil
            memo-rpc--state 'disconnected)
      (memo-rpc--schedule-reconnect))))

(defun memo-rpc--connect-now ()
  "Open the connection, perform handshake and report open files."
  (setq memo-rpc--state 'connecting)
  (let* ((path (memo-rpc-socket-path))
         (proc nil)
         (conn nil))
    (condition-case err
        (progn
          (setq proc (make-network-process
                      :name "memo-rpc"
                      :family 'local
                      :service path
                      :coding 'binary
                      :noquery t))
          (setq conn (let (c)
                       (setq c (jsonrpc-process-connection
                                :name "memo-rpc"
                                :process proc
                                :on-shutdown (lambda (_conn) (memo-rpc--handle-shutdown c))))
                       c))
          (let ((res (jsonrpc-request
                      conn 'memo/initialize
                      (list :protocolVersion memo-rpc-protocol-version
                            :client (list :name "memo-emacs"
                                          :version memo-rpc-client-version))
                      :timeout memo-rpc-request-timeout)))
            (unless (and (listp res)
                         (eql (plist-get res :protocolVersion)
                              memo-rpc-protocol-version))
              (error "Memo RPC protocol version mismatch: %S" res)))
          (jsonrpc-request
           conn 'memo/reportOpenFiles
           (list :files (memo-rpc-open-files))
           :timeout memo-rpc-request-timeout)
          (setq memo-rpc--conn conn
                memo-rpc--proc proc
                memo-rpc--state 'ready
                memo-rpc--reconnect-delay nil)
          (run-hooks 'memo-rpc-ready-hook)
          conn)
      (error
       (when (and proc (process-live-p proc))
         (delete-process proc))
       (setq memo-rpc--conn nil
             memo-rpc--proc nil
             memo-rpc--state 'disconnected)
       (signal (car err) (cdr err))))))

(defun memo-rpc--schedule-reconnect ()
  "Schedule the next reconnect attempt with exponential backoff."
  (unless memo-rpc--closing
    (when memo-rpc--reconnect-timer
      (cancel-timer memo-rpc--reconnect-timer))
    (setq memo-rpc--reconnect-delay
          (if memo-rpc--reconnect-delay
              (min (* 2.0 memo-rpc--reconnect-delay)
                   memo-rpc-reconnect-max-delay)
            memo-rpc-reconnect-initial-delay))
    (setq memo-rpc--reconnect-timer
          (run-at-time memo-rpc--reconnect-delay nil
                       #'memo-rpc--reconnect-attempt))))

(defun memo-rpc--reconnect-attempt ()
  "Attempt a reconnect; schedule another attempt on failure."
  (setq memo-rpc--reconnect-timer nil)
  (unless (or memo-rpc--closing (memo-rpc-ready-p))
    (condition-case err
        (memo-rpc--connect-now)
      (error
       (message "[memo] RPC reconnect failed: %s"
                (error-message-string err))
       (memo-rpc--schedule-reconnect)))))

(defun memo-rpc-connect ()
  "Connect to the Memo RPC service.  Signals on failure and schedules retry."
  (interactive)
  (when memo-rpc--reconnect-timer
    (cancel-timer memo-rpc--reconnect-timer)
    (setq memo-rpc--reconnect-timer nil))
  (setq memo-rpc--closing nil)
  (unless (memo-rpc-ready-p)
    (condition-case err
        (progn
          (memo-rpc--connect-now)
          (when (called-interactively-p 'interactive)
            (message "Memo RPC ready")))
      (error
       (memo-rpc--schedule-reconnect)
       (signal (car err) (cdr err)))))
  memo-rpc--conn)

(defun memo-rpc-disconnect ()
  "Close the Memo RPC connection and stop reconnect attempts."
  (interactive)
  (setq memo-rpc--closing t)
  (when memo-rpc--reconnect-timer
    (cancel-timer memo-rpc--reconnect-timer)
    (setq memo-rpc--reconnect-timer nil))
  (when memo-rpc--proc
    (ignore-errors (delete-process memo-rpc--proc)))
  (setq memo-rpc--conn nil
        memo-rpc--proc nil
        memo-rpc--state 'closed
        memo-rpc--reconnect-delay nil
        memo-rpc--closing nil))

(defun memo-rpc--ensure-ready ()
  "Return connection or signal unavailable."
  (unless (memo-rpc-ready-p)
    (error "Memo RPC is unavailable (%s)" memo-rpc--state))
  memo-rpc--conn)

(defun memo-rpc-cancel (id)
  "Send memo/cancel for request ID."
  (when (and memo-rpc--conn (eq memo-rpc--state 'ready))
    (ignore-errors
      (jsonrpc-notify memo-rpc--conn 'memo/cancel (list :id id)))))

(defun memo-rpc-request (method params &optional timeout)
  "Send a synchronous Memo RPC request METHOD with PARAMS.
TIMEOUT defaults to `memo-rpc-request-timeout'.  Supports cancellation via
`memo/cancel' on timeout or `C-g'.  Signals `memo-rpc-error' on failure."
  (let* ((conn (memo-rpc--ensure-ready))
         (timeout (or timeout memo-rpc-request-timeout))
         (done nil)
         (result nil)
         (failure nil)
         (request-id nil))
    (setq request-id
          (car (jsonrpc-async-request
                conn method params
                :success-fn (lambda (res) (unless done (setq result res done t)))
                :error-fn (lambda (err) (unless done (setq failure (list 'rpc err) done t)))
                :timeout-fn (lambda () (unless done (setq failure '(timeout) done t)))
                :timeout timeout)))
    (condition-case nil
        (let ((deadline (+ (float-time) timeout 1.0)))
          (while (and (not done) (< (float-time) deadline))
            (accept-process-output nil 0.02)
            (unless (and memo-rpc--proc (process-live-p memo-rpc--proc))
              (unless done (setq failure '(disconnected) done t)))))
      (quit
       (memo-rpc-cancel request-id)
       (signal 'quit nil)))
    (cond
     ((null failure)
      (if done
          result
        (memo-rpc-cancel request-id)
        (signal 'memo-rpc-error
                (list "Memo RPC request timed out"
                      :code -32000 :message "timeout" :data nil))))
     ((eq (car failure) 'timeout)
      (memo-rpc-cancel request-id)
      (signal 'memo-rpc-error
              (list "Memo RPC request timed out"
                    :code -32000 :message "timeout" :data nil)))
     ((eq (car failure) 'disconnected)
      (signal 'memo-rpc-error
              (list "Memo RPC connection lost"
                    :code -32000 :message "disconnected" :data nil)))
     (t
      (let* ((err (cadr failure))
             (plist (if (and (listp err) (keywordp (car err))) err (car err))))
        (signal 'memo-rpc-error
                (list (format "Memo RPC error: %s" (plist-get plist :message))
                      :code (plist-get plist :code)
                      :message (plist-get plist :message)
                      :data (plist-get plist :data))))))))

;;; Provisional business method wrappers (D128/D129 prototype DTOs)

(defun memo-rpc-outline ()
  "Query the node outline."
  (memo-rpc-request 'memo/query/outline nil))

(defun memo-rpc-tasks ()
  "Query tasks, projects and candidates."
  (memo-rpc-request 'memo/query/tasks nil))

(defun memo-rpc-timeline (&optional filter-plist)
  "Query the timeline with optional FILTER-PLIST."
  (memo-rpc-request 'memo/query/timeline filter-plist))

(defun memo-rpc-coverage (&optional scope)
  "Query index coverage; SCOPE is an optional list of real paths or record scopes."
  (memo-rpc-request 'memo/query/coverage
                    (when scope (list :scope (vconcat scope)))))

(defun memo-rpc-index-sync ()
  "Request an on-demand index sync (prototype)."
  (memo-rpc-request 'memo/index/sync nil))

(defun memo-rpc-index-rebuild ()
  "Request an index rebuild (prototype)."
  (memo-rpc-request 'memo/index/rebuild nil))

(defun memo-rpc-session-list ()
  "List stored AI sessions (prototype)."
  (memo-rpc-request 'memo/session/list nil))

(defun memo-rpc-session-load (session-id)
  "Load entries and conclusion for SESSION-ID."
  (memo-rpc-request 'memo/session/load (list :sessionId session-id)))

(defun memo-rpc-session-conclude (session-id text &optional expected-version)
  "Save TEXT as the human conclusion for SESSION-ID."
  (let ((params (list :sessionId session-id :text text)))
    (when (and expected-version (> expected-version 0))
      (setq params (plist-put params :expectedVersion expected-version)))
    (memo-rpc-request 'memo/session/conclude params)))

(defun memo-rpc-nodes (kind &optional tag limit)
  "List Saved nodes of KIND with optional TAG/LIMIT (prototype)."
  (let ((params (list :kind kind)))
    (when (and tag (not (string-empty-p tag))) (setq params (plist-put params :tag tag)))
    (when (and limit (> limit 0)) (setq params (plist-put params :limit limit)))
    (memo-rpc-request 'memo/query/nodes params)))

(defun memo-rpc-record (real-path org-id)
  "Read Direct/Record/Subtree content for ORG-ID in REAL-PATH (prototype)."
  (memo-rpc-request 'memo/query/record
                    (list :realPath real-path :orgId org-id)))

(defun memo-rpc-journals (&optional filter-plist)
  "Query personal journals with optional FILTER-PLIST."
  (memo-rpc-request 'memo/query/journals filter-plist))

(defun memo-rpc-search (query &optional kind tag limit)
  "Search Saved nodes with substring QUERY and optional KIND/TAG/LIMIT."
  (let ((params (list :query query)))
    (when (and kind (not (string-empty-p kind))) (setq params (plist-put params :kind kind)))
    (when (and tag (not (string-empty-p tag))) (setq params (plist-put params :tag tag)))
    (when (and limit (> limit 0)) (setq params (plist-put params :limit limit)))
    (memo-rpc-request 'memo/query/search params)))

(defun memo-rpc-relations (org-id &optional relation direction)
  "Query semantic relations for ORG-ID, optionally filtered by RELATION/DIRECTION."
  (let ((params (list :orgId org-id)))
    (when (and relation (not (string-empty-p relation)))
      (setq params (plist-put params :relation relation)))
    (when (and direction (not (string-empty-p direction)))
      (setq params (plist-put params :direction direction)))
    (memo-rpc-request 'memo/query/relations params)))

(defun memo-rpc-modify (bind-plist)
  "Send a single-target modification BIND-PLIST."
  (memo-rpc-request 'memo/modify bind-plist))

(defun memo-rpc-modify-batch (batch-plist)
  "Send a batch modification BATCH-PLIST."
  (memo-rpc-request 'memo/modifyBatch batch-plist))

(defun memo-rpc-diff (real-path original-hash confirm-hash)
  "Request the difference between specified versions (D96)."
  (memo-rpc-request 'memo/diff
                    (list :realPath real-path
                          :originalHash original-hash
                          :confirmHash confirm-hash)))

(provide 'memo-rpc)
;;; memo-rpc.el ends here
