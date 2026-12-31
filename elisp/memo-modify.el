;;; memo-modify.el --- Shared Memo modification pipeline -*- lexical-binding: t; -*-

;; Copyright (c) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Shared modification request pipeline used by both `memo-org.el' commands
;; and `memo-ui.el' views (D94/D95, D103, D128, D130):
;; - flush pending Eglot edits before sending a business modification;
;; - send a Bind plist through `memo-api-modify';
;; - present `needs-confirmation' with the current basis and changes, and
;;   resend only after explicit user confirmation;
;; - report the structured result categories (applied, needs-confirmation,
;;   skipped, rejected, failed).
;;
;; This module does not touch Org buffer content or render views.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'memo-api)
(require 'memo-eglot-adapter)

(defun memo-modify--confirmation-summary (confirmation)
  "Build a readable summary of CONFIRMATION."
  (let* ((reason (or (plist-get confirmation :reason) "unknown"))
         (target (plist-get confirmation :target))
         (basis (plist-get confirmation :currentBasis))
         (changes (append (plist-get confirmation :changes) nil))
         (change-text
          (if changes
              (mapconcat
               (lambda (ch)
                 (format "%s: %s -> %s"
                         (plist-get ch :field)
                         (plist-get ch :old)
                         (plist-get ch :new)))
               changes "; ")
            "no comparable changes")))
    (format "Memo confirmation (%s) for %s\nread basis: mode=%s version=%S hash=%s\n%s"
            reason
            (if target (or (plist-get target :orgId) "") "")
            (or (plist-get basis :readMode) "")
            (plist-get basis :version)
            (or (plist-get basis :hash) "")
            change-text)))

(defun memo-modify--heading-state-from-content (content)
  "Extract a leading Org TODO state from CONTENT, if present."
  (when (and (stringp content) (not (string-empty-p content)))
    (with-temp-buffer
      (insert content)
      (goto-char (point-min))
      (when (looking-at "^\\*+\\s-+\\([A-Z]+\\)\\b")
        (match-string 1)))))

(defun memo-modify--confirmed-preconditions (bind confirmation)
  "Derive preconditions for the confirmed request from CONFIRMATION.
For task.complete, use the new todoKeyword change or parse the current
content when the original basis was unavailable."
  (let ((pre (copy-sequence (or (plist-get bind :preconditions) nil)))
        (changes (append (plist-get confirmation :changes) nil))
        (operation (plist-get bind :operation)))
    (dolist (ch changes)
      (pcase (plist-get ch :field)
        ("todoKeyword" (setq pre (plist-put pre :expectedState (plist-get ch :new))))
        ("kind" (setq pre (plist-put pre :expectedKind (plist-get ch :new))))))
    (when (and (equal operation "task.complete")
               (not (cl-some (lambda (ch) (equal (plist-get ch :field) "todoKeyword")) changes)))
      (let ((state (memo-modify--heading-state-from-content
                    (plist-get confirmation :currentContent))))
        (when state
          (setq pre (plist-put pre :expectedState state)))))
    pre))

(defun memo-modify--confirm-and-retry (bind result)
  "Show confirmation and, if user confirms, send a new request (D94/D95)."
  (let* ((conf (plist-get result :confirmation))
         (summary (memo-modify--confirmation-summary conf)))
    (with-output-to-temp-buffer "*Memo Confirmation*"
      (princ summary)
      (princ "\n")
      (when-let* ((content (plist-get conf :currentContent)))
        (princ "\n--- current content ---\n")
        (princ content)
        (princ "\n")))
    (when (y-or-n-p (format "Memo: %s; apply anyway? "
                            (or (plist-get conf :reason) "confirmation needed")))
      (let* ((basis (plist-get conf :currentBasis))
             (new-bind (list :operation (plist-get bind :operation)
                             :target (plist-get bind :target)
                             :realPath (plist-get bind :realPath)
                             :accessPath (plist-get bind :accessPath)
                             :readMode "live"
                             :session (plist-get basis :session)
                             :params (plist-get bind :params)
                             :preconditions (memo-modify--confirmed-preconditions bind conf)
                             :confirm t
                             :basisHash (plist-get basis :hash))))
        (memo-modify-send-bind new-bind)))))

(defun memo-modify--find-base-buffer-for-file (file)
  "Find an open base buffer visiting FILE by truename."
  (when (and file (stringp file))
    (let ((true (ignore-errors (file-truename file))))
      (when true
        (cl-find-if
         (lambda (buf)
           (and (buffer-live-p buf)
                (null (buffer-base-buffer buf))
                (let ((f (buffer-file-name buf)))
                  (and f (equal (ignore-errors (file-truename f)) true)))))
         (buffer-list))))))

(defun memo-modify--flush-pending-edits (bind)
  "Flush pending Eglot edits for the document in BIND before a business RPC (D103)."
  (when-let* ((file (plist-get bind :realPath))
              (buf (memo-modify--find-base-buffer-for-file file)))
    (when (and (fboundp 'memo-eglot-adapter-immediate-send)
               (memo-eglot-adapter-session-token buf)
               (fboundp 'eglot-managed-p)
               (with-current-buffer buf (eglot-managed-p)))
      (memo-eglot-adapter-immediate-send buf))))

(defun memo-modify-send-bind (bind)
  "Send BIND with `memo-api-modify' and handle the result categories."
  (memo-modify--flush-pending-edits bind)
  (let* ((res (memo-api-modify bind))
         (category (plist-get res :category))
         (reason (plist-get res :reason))
         (persistence (plist-get res :persistence)))
    (cond
     ((equal category "applied")
      (message "Memo: applied (%s)" (or persistence "persisted"))
      res)
     ((equal category "needs-confirmation")
      (let ((retry (memo-modify--confirm-and-retry bind res)))
        (or retry res)))
     ((equal category "skipped")
      (message "Memo: skipped (%s)" (or reason "duplicate"))
      res)
     ((equal category "rejected")
      (message "Memo: rejected (%s)" (or reason "unknown"))
      res)
     (t
      (message "Memo: %s (%s)" (or category "failed") (or reason "unknown"))
      res))))

(provide 'memo-modify)
;;; memo-modify.el ends here
