;;; memo-api.el --- Memo business API over the Go backend -*- lexical-binding: t; -*-

;; Copyright (c) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Business-facing client for the Go Memo backend.  `memo-rpc.el' owns the
;; JSON-RPC transport and connection lifecycle; this module owns the Memo
;; business methods (protocols.md section 5) and decodes responses for
;; Emacs:
;; - JSON objects stay plists with keyword keys, arrays become lists and
;;   JSON booleans become t/nil.
;; - Date, timestamp and planning values are formatted with missing
;;   zero-valued time fields treated as 00:00.
;; - Small lookup helpers operate on decoded query responses.
;;
;; Callers are responsible for making sure the RPC connection is ready
;; (D121); requests go through `memo-rpc-request' and inherit its timeout,
;; cancellation, error and reconnect semantics.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'memo-rpc)

;;; Request and response normalization

(defun memo-api--normalize (value)
  "Normalize JSON-decoded VALUE into Elisp conventions.
Vectors become lists, :json-false becomes nil, and nested values are
normalized recursively.  Plist keyword keys are preserved."
  (cond
   ((eq value :json-false) nil)
   ((vectorp value)
    (mapcar #'memo-api--normalize (append value nil)))
   ((consp value)
    (mapcar (lambda (item)
              (if (eq item :json-false) nil (memo-api--normalize item)))
            value))
   (t value)))

(defun memo-api--truthy-p (value)
  "Return non-nil when JSON-decoded VALUE represents true."
  (and value (not (eq value :json-false))))

(defun memo-api-request (method params &optional timeout)
  "Call Go backend METHOD with PARAMS and return the normalized result.
METHOD is a symbol such as `memo/query/tasks'; TIMEOUT defaults to
`memo-rpc-request-timeout'.  Signals `memo-rpc-error' on failure."
  (memo-api--normalize (memo-rpc-request method params timeout)))

;;; Business RPC methods (D128/D129 prototype DTOs)

(defun memo-api-outline ()
  "Query the node outline."
  (memo-api-request 'memo/query/outline nil))

(defun memo-api-tasks ()
  "Query tasks, projects and candidates."
  (memo-api-request 'memo/query/tasks nil))

(defun memo-api-timeline (&optional filter-plist)
  "Query the timeline with optional FILTER-PLIST."
  (memo-api-request 'memo/query/timeline filter-plist))

(defun memo-api-coverage (&optional scope)
  "Query index coverage; SCOPE is an optional list of real paths or record scopes."
  (memo-api-request 'memo/query/coverage
                    (when scope (list :scope (vconcat scope)))))

(defun memo-api-index-sync ()
  "Request an on-demand index sync (prototype)."
  (memo-api-request 'memo/index/sync nil))

(defun memo-api-index-rebuild ()
  "Request an index rebuild (prototype)."
  (memo-api-request 'memo/index/rebuild nil))

(defun memo-api-session-list ()
  "List stored AI sessions (prototype)."
  (memo-api-request 'memo/session/list nil))

(defun memo-api-session-load (session-id)
  "Load entries and conclusion for SESSION-ID."
  (memo-api-request 'memo/session/load (list :sessionId session-id)))

(defun memo-api-session-conclude (session-id text &optional expected-version)
  "Save TEXT as the human conclusion for SESSION-ID."
  (let ((params (list :sessionId session-id :text text)))
    (when (and expected-version (> expected-version 0))
      (setq params (plist-put params :expectedVersion expected-version)))
    (memo-api-request 'memo/session/conclude params)))

(defun memo-api-nodes (kind &optional tag limit)
  "List Saved nodes of KIND with optional TAG/LIMIT (prototype)."
  (let ((params (list :kind kind)))
    (when (and tag (not (string-empty-p tag))) (setq params (plist-put params :tag tag)))
    (when (and limit (> limit 0)) (setq params (plist-put params :limit limit)))
    (memo-api-request 'memo/query/nodes params)))

(defun memo-api-record (real-path org-id)
  "Read Direct/Record/Subtree content for ORG-ID in REAL-PATH (prototype)."
  (memo-api-request 'memo/query/record
                    (list :realPath real-path :orgId org-id)))

(defun memo-api-journals (&optional filter-plist)
  "Query personal journals with optional FILTER-PLIST."
  (memo-api-request 'memo/query/journals filter-plist))

(defun memo-api-search (query &optional kind tag limit)
  "Search Saved nodes with substring QUERY and optional KIND/TAG/LIMIT."
  (let ((params (list :query query)))
    (when (and kind (not (string-empty-p kind))) (setq params (plist-put params :kind kind)))
    (when (and tag (not (string-empty-p tag))) (setq params (plist-put params :tag tag)))
    (when (and limit (> limit 0)) (setq params (plist-put params :limit limit)))
    (memo-api-request 'memo/query/search params)))

(defun memo-api-relations (org-id &optional relation direction)
  "Query semantic relations for ORG-ID, optionally filtered by RELATION/DIRECTION."
  (let ((params (list :orgId org-id)))
    (when (and relation (not (string-empty-p relation)))
      (setq params (plist-put params :relation relation)))
    (when (and direction (not (string-empty-p direction)))
      (setq params (plist-put params :direction direction)))
    (memo-api-request 'memo/query/relations params)))

(defun memo-api-modify (bind-plist)
  "Send a single-target modification BIND-PLIST."
  (memo-api-request 'memo/modify bind-plist))

(defun memo-api-modify-batch (batch-plist)
  "Send a batch modification BATCH-PLIST."
  (memo-api-request 'memo/modifyBatch batch-plist))

(defun memo-api-diff (real-path original-hash confirm-hash)
  "Request the difference between specified versions (D96)."
  (memo-api-request 'memo/diff
                    (list :realPath real-path
                          :originalHash original-hash
                          :confirmHash confirm-hash)))

;;; Response data processing helpers

(defun memo-api--ymd-string (plist)
  "Return YYYY-MM-DD from year/month/day fields in PLIST, or nil."
  (let ((year (plist-get plist :year))
        (month (plist-get plist :month))
        (day (plist-get plist :day)))
    (when (and (integerp year) (integerp month) (integerp day)
               (> year 0) (> month 0) (> day 0))
      (format "%04d-%02d-%02d" year month day))))

(defun memo-api--with-time (plist base)
  "Append HH:MM from PLIST to BASE date string when PLIST has a time.
Zero-valued hour/minute fields omitted by the backend default to 0."
  (if (memo-api--truthy-p (plist-get plist :hasTime))
      (let ((hour (plist-get plist :hour))
            (minute (plist-get plist :minute)))
        (format "%s %02d:%02d" base
                (if (integerp hour) hour 0)
                (if (integerp minute) minute 0)))
    base))

(defun memo-api-format-timestamp (ts)
  "Format backend Timestamp plist TS as YYYY-MM-DD[ HH:MM], or nil."
  (when (listp ts)
    (when-let* ((base (memo-api--ymd-string ts)))
      (memo-api--with-time ts base))))

(defun memo-api-format-date (date)
  "Format backend DateInfo plist DATE as YYYY-MM-DD[ HH:MM], or nil.
Returns nil when DATE has no date."
  (when (and (listp date)
             (memo-api--truthy-p (plist-get date :hasDate)))
    (when-let* ((base (memo-api--ymd-string date)))
      (memo-api--with-time date base))))

(defun memo-api-planning-date (planning key)
  "Return the first formatted timestamp for KEY in PLANNING plist, or nil.
KEY is one of :scheduled, :deadline or :closed."
  (when (listp planning)
    (let ((items (append (plist-get planning key) nil)))
      (when items
        (memo-api-format-timestamp (car items))))))

(defun memo-api-find-task (resp org-id)
  "Find the task entry with ORG-ID in tasks response RESP, or nil."
  (cl-find-if (lambda (task)
                (equal (plist-get (plist-get task :node) :orgId) org-id))
              (append (plist-get resp :tasks) nil)))

(provide 'memo-api)
;;; memo-api.el ends here
