;;; memo-eglot-adapter.el --- Centralized Eglot adapter for Memo -*- lexical-binding: t; -*-

;; Copyright (c) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; D118/D119: all dependencies on Eglot internals live in this module.
;; Other Memo modules must call these functions instead of touching eglot--
;; symbols directly.
;;
;; Provided operations:
;; - memo-eglot-adapter-immediate-send: flush pending changes (D103)
;; - memo-eglot-adapter-restore-full: post-rollback full-text restore (D101)
;; - memo-eglot-adapter-normalize-indirect-buffer / install indirect editing
;;   forwarding (D116)
;; - memo-eglot-adapter-session-token / clear-session (D117/D118)
;; - memo-eglot-adapter-apply-edit request validation + atomic apply (D117/D118)

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'url-util)
(require 'eglot)

(defconst memo-eglot-adapter--required-functions
  '(eglot--signal-textDocument/didChange
    eglot--after-change
    eglot--apply-text-edits
    eglot--managed-mode
    eglot-handle-notification
    eglot-handle-request
    eglot-managed-p
    eglot-uri-to-path
    eglot-path-to-uri
    eglot-range-region
    eglot-region-range)
  "Eglot functions required by the adapter (D119).")

(defconst memo-eglot-adapter--required-variables
  '(eglot--docver
    eglot--recent-changes
    eglot--change-idle-timer
    eglot--managed-mode
    eglot--saved-bindings
    eglot--cached-server
    eglot--TextDocumentIdentifier-cache
    eglot-managed-mode-hook)
  "Eglot variables required by the adapter (D119).")

(defvar-local memo-eglot-adapter--session-token nil
  "Document session token for the current base buffer (D117/D118).")

(defvar memo-eglot-adapter--hooks-installed nil
  "Non-nil once global adapter hooks have been installed.")

(defun memo-eglot-adapter-missing-symbols ()
  "Return Eglot symbols required by the adapter that are missing."
  (append (cl-remove-if #'fboundp memo-eglot-adapter--required-functions)
          (cl-remove-if #'boundp memo-eglot-adapter--required-variables)))

(defun memo-eglot-adapter-check-compatibility (&optional signal)
  "Check required Eglot internals.
Return the list of missing symbols.  When SIGNAL is non-nil and any symbol
is missing, signal an explicit error instead of returning silently."
  (let ((missing (memo-eglot-adapter-missing-symbols)))
    (when (and missing signal)
      (error "Memo Eglot adapter is incompatible; missing Eglot symbols: %S"
             missing))
    missing))

(defun memo-eglot-adapter-ensure-compatible ()
  "Signal an error if the loaded Eglot lacks required internals."
  (memo-eglot-adapter-check-compatibility t))

;;; Base buffer and session token

(defun memo-eglot-adapter--base-buffer (&optional buffer)
  "Return the base buffer for BUFFER (or current buffer), or nil."
  (let ((buf (get-buffer (or buffer (current-buffer)))))
    (while (and buf (buffer-base-buffer buf))
      (setq buf (buffer-base-buffer buf)))
    (and buf (buffer-live-p buf) buf)))

(defun memo-eglot-adapter-session-token (&optional buffer)
  "Return the document session token for the base buffer of BUFFER."
  (let ((base (memo-eglot-adapter--base-buffer buffer)))
    (and base
         (with-current-buffer base
           memo-eglot-adapter--session-token))))

(defun memo-eglot-adapter-clear-session (&optional buffer)
  "Clear the local document session token for the base buffer of BUFFER."
  (let ((base (memo-eglot-adapter--base-buffer buffer)))
    (when base
      (with-current-buffer base
        (setq-local memo-eglot-adapter--session-token nil)))))

(defun memo-eglot-adapter--set-session-token (buffer token)
  "Bind TOKEN to the base buffer of BUFFER."
  (let ((base (memo-eglot-adapter--base-buffer buffer)))
    (when base
      (with-current-buffer base
        (setq-local memo-eglot-adapter--session-token token)))))

(defun memo-eglot-adapter--find-base-buffer (path)
  "Find an open base buffer visiting PATH (compared by truename)."
  (when (and path (stringp path))
    (let ((true (ignore-errors (file-truename path))))
      (when true
        (cl-find-if
         (lambda (buf)
           (and (buffer-live-p buf)
                (null (buffer-base-buffer buf))
                (with-current-buffer buf
                  (let ((file buffer-file-name))
                    (and file
                         (equal (ignore-errors (file-truename file)) true))))))
         (buffer-list))))))

(defun memo-eglot-adapter--clear-session-on-kill ()
  "Kill hook: clear the session token stored in this buffer."
  (when memo-eglot-adapter--session-token
    (setq-local memo-eglot-adapter--session-token nil)))

(defun memo-eglot-adapter--on-managed-mode-change ()
  "Clear the token when Eglot stops managing a base buffer."
  (unless (and (fboundp 'eglot-managed-p) (eglot-managed-p))
    ;; Only base buffers own tokens; normalizing an indirect clone toggles
    ;; managed mode in the clone and must not clear the base token.
    (when (null (buffer-base-buffer))
      (setq-local memo-eglot-adapter--session-token nil))))

(defun memo-eglot-adapter-install-hooks ()
  "Install global lifecycle hooks used by the adapter (idempotent)."
  (unless memo-eglot-adapter--hooks-installed
    (add-hook 'eglot-managed-mode-hook #'memo-eglot-adapter--on-managed-mode-change)
    (add-hook 'kill-buffer-hook #'memo-eglot-adapter--clear-session-on-kill)
    (when (boundp 'clone-indirect-buffer-hook)
      (add-hook 'clone-indirect-buffer-hook
                #'memo-eglot-adapter--on-clone-indirect-buffer))
    (setq memo-eglot-adapter--hooks-installed t)))

;;; Notifications and requests (D118)

(defun memo-eglot-adapter--uri-to-path (uri)
  "Convert file URI to a local path without requiring a current buffer."
  (when (and (stringp uri) (string-prefix-p "file://" uri))
    (let* ((raw (substring uri (length "file://")))
           (path (url-unhex-string raw)))
      (when (string-prefix-p "/" path)
        path))))

(cl-defmethod eglot-handle-notification
  ((_server eglot-lsp-server) (_method (eql memo/documentSession))
   &key textDocument session &allow-other-keys)
  "Store the document session token sent by Go for an open base buffer."
  (memo-eglot-adapter-ensure-compatible)
  (let* ((uri (and (listp textDocument) (plist-get textDocument :uri)))
         (path (or (memo-eglot-adapter--uri-to-path uri)
                   (and uri (ignore-errors (eglot-uri-to-path uri)))))
         (base (and path (memo-eglot-adapter--find-base-buffer path))))
    (when (and base session (stringp session))
      (with-current-buffer base
        ;; A new notification replaces any previous token.
        (setq-local memo-eglot-adapter--session-token session))))
  nil)

(cl-defmethod eglot-handle-request
  ((_server eglot-lsp-server) (_method (eql memo/applyEdit))
   &key session edit &allow-other-keys)
  "Validate session/version and atomically apply a single-document edit."
  (memo-eglot-adapter-ensure-compatible)
  (memo-eglot-adapter--handle-apply-edit session edit))

;;; Immediate send and full restore (D103, D101)

(defun memo-eglot-adapter-immediate-send (&optional buffer)
  "Flush pending changes for the base buffer of BUFFER and return its version.
Uses the base buffer's Eglot context; no-op when nothing is pending.  The
pending idle timer is canceled so the same changes are not sent twice."
  (memo-eglot-adapter-ensure-compatible)
  (let ((base (memo-eglot-adapter--base-buffer buffer)))
    (if (not base)
        (user-error "Memo adapter: buffer is not live")
      (with-current-buffer base
        (when eglot--change-idle-timer
          (cancel-timer eglot--change-idle-timer)
          (setq eglot--change-idle-timer nil))
        (when (and (eglot-managed-p) (eglot-current-server))
          (eglot--signal-textDocument/didChange))
        eglot--docver))))

(defun memo-eglot-adapter-restore-full (&optional buffer)
  "Send the complete base buffer text as a higher-version full update.
Intended for use in the same call stack immediately after a D100
`atomic-change-group' rollback (D101, D119)."
  (memo-eglot-adapter-ensure-compatible)
  (let ((base (memo-eglot-adapter--base-buffer buffer)))
    (if (not base)
        (user-error "Memo adapter: buffer is not live")
      (with-current-buffer base
        (when eglot--change-idle-timer
          (cancel-timer eglot--change-idle-timer)
          (setq eglot--change-idle-timer nil))
        (when (eglot-managed-p)
          (setq eglot--docver (max 1 (1+ eglot--docver)))
          (setq eglot--recent-changes :emacs-messup)
          (when (eglot-current-server)
            (eglot--signal-textDocument/didChange)))
        eglot--docver))))

;;; Indirect buffers (D115, D116, D119)

(defun memo-eglot-adapter--on-clone-indirect-buffer ()
  "Clone hook: normalize an indirect clone of an Eglot base buffer."
  (let ((clone (current-buffer)))
    (when (and (buffer-base-buffer clone)
               (with-current-buffer (buffer-base-buffer clone)
                 (eglot-managed-p)))
      (memo-eglot-adapter-normalize-indirect-buffer clone))))

(defun memo-eglot-adapter-normalize-indirect-buffer (&optional buffer)
  "Clean inherited Eglot state in indirect BUFFER and install edit forwarding.
The base buffer keeps its single Eglot document session.  User-installed
minor modes are preserved; only Eglot callbacks installed by
`eglot--managed-mode' are removed in the indirect view."
  (memo-eglot-adapter-ensure-compatible)
  (let* ((buf (get-buffer (or buffer (current-buffer))))
         (base (and buf (buffer-base-buffer buf))))
    (when base
      (with-current-buffer buf
        ;; Turn off the cloned managed mode in this view only.  This removes
        ;; Eglot's hooks in this buffer; it does not disable user modes.
        (when (or (eglot-managed-p)
                  (and (boundp 'eglot--managed-mode) eglot--managed-mode))
          (eglot--managed-mode -1))
        ;; Clear inherited Eglot bookkeeping without canceling a timer that
        ;; may belong to the base buffer.
        (setq-local eglot--recent-changes nil
                    eglot--change-idle-timer nil
                    eglot--docver -1
                    eglot--TextDocumentIdentifier-cache nil
                    eglot--cached-server nil
                    memo-eglot-adapter--session-token nil)
        ;; Install edit forwarding to the base buffer.
        (remove-hook 'after-change-functions
                     #'memo-eglot-adapter--indirect-after-change t)
        (add-hook 'after-change-functions
                  #'memo-eglot-adapter--indirect-after-change nil t)
        (setq-local memo-eglot-adapter--normalized-indirect t)
        buf))))

(defun memo-eglot-adapter--indirect-after-change (_beg _end _len)
  "Forward an edit in an indirect view to the base buffer as full sync."
  (let ((base (buffer-base-buffer)))
    (when base
      (memo-eglot-adapter--mark-full-sync base))))

(defun memo-eglot-adapter--mark-full-sync (base)
  "Mark BASE buffer for full-text sync and schedule its idle timer."
  (with-current-buffer base
    (when (and (eglot-managed-p) (eglot-current-server))
      (setq eglot--docver (max 1 (1+ eglot--docver)))
      (setq eglot--recent-changes :emacs-messup)
      (unless eglot--change-idle-timer
        (let ((buf (current-buffer)))
          (setq eglot--change-idle-timer
                (run-with-idle-timer
                 eglot-send-changes-idle-time nil
                 (lambda ()
                   (when (buffer-live-p buf)
                     (with-current-buffer buf
                       (setq eglot--change-idle-timer nil)
                       (when (and (eglot-managed-p) eglot--recent-changes)
                         (memo-eglot-adapter-immediate-send buf))))))))))))

(defun memo-eglot-adapter-indirect-p (&optional buffer)
  "Return non-nil if BUFFER is a normalized indirect view."
  (let ((buf (get-buffer (or buffer (current-buffer)))))
    (and buf (buffer-local-value 'memo-eglot-adapter--normalized-indirect buf))))

;;; memo/applyEdit handling (D117, D118, D128)

(defun memo-eglot-adapter--as-list (seq)
  "Return SEQ as a proper list, or nil for non-sequences."
  (cond
   ((null seq) nil)
   ((vectorp seq) (append seq nil))
   ((listp seq) seq)
   (t nil)))

(defun memo-eglot-adapter--valid-position-p (pos)
  (and (listp pos)
       (integerp (plist-get pos :line))
       (>= (plist-get pos :line) 0)
       (integerp (plist-get pos :character))
       (>= (plist-get pos :character) 0)))

(defun memo-eglot-adapter--valid-range-p (range)
  (and (listp range)
       (memo-eglot-adapter--valid-position-p (plist-get range :start))
       (memo-eglot-adapter--valid-position-p (plist-get range :end))))

(defun memo-eglot-adapter--apply-edit-failure (reason)
  (list :applied :json-false :failureReason
        (if (symbolp reason) (symbol-name reason) reason)))

(defun memo-eglot-adapter--parse-single-document-edit (edit)
  "Validate EDIT shape and return (URI VERSION EDITS) or \='invalid-edit.
Only WorkspaceEdit with documentChanges containing exactly one
TextDocumentEdit for one document is accepted (D118)."
  (let ((result 'invalid-edit))
    (when (and (listp edit)
               (null (plist-get edit :changes)))
      (let ((doc-changes (memo-eglot-adapter--as-list
                          (plist-get edit :documentChanges))))
        (when (and doc-changes (= (length doc-changes) 1))
          (let* ((change (car doc-changes))
                 (td (and (listp change) (plist-get change :textDocument)))
                 (uri (and (listp td) (plist-get td :uri)))
                 (version (and (listp td) (plist-get td :version)))
                 (raw-edits (and (listp change)
                                 (memo-eglot-adapter--as-list
                                  (plist-get change :edits)))))
            (when (and (stringp uri)
                       (integerp version)
                       raw-edits)
              (let ((valid t))
                (dolist (te raw-edits)
                  (unless (and (listp te)
                               (stringp (plist-get te :newText))
                               (memo-eglot-adapter--valid-range-p
                                (plist-get te :range)))
                    (setq valid nil)))
                (when valid
                  (setq result (list uri version raw-edits)))))))))
    result))

(defun memo-eglot-adapter--validate-buffer-edits (edits)
  "Validate EDITS ranges in current buffer; return non-nil when valid.
Signals an error if a range is out of bounds or edits overlap."
  (let ((ranges nil))
    (dolist (te edits)
      (let ((region (condition-case nil
                        (eglot-range-region (plist-get te :range))
                      (error nil))))
        (unless (and (consp region)
                     (integerp (car region))
                     (integerp (cdr region))
                     (<= (point-min) (car region))
                     (<= (car region) (cdr region))
                     (<= (cdr region) (point-max)))
          (error "invalid-edit"))
        (push region ranges)))
    (let ((sorted (sort (copy-sequence ranges)
                        (lambda (a b) (< (car a) (car b))))))
      (cl-loop for (a . rest) on sorted
               while rest
               do (when (< (car (car rest)) (cdr a))
                    (error "invalid-edit"))))
    t))

(defun memo-eglot-adapter--handle-apply-edit (session edit)
  "Handle a memo/applyEdit request with SESSION and EDIT."
  (cl-block handle
    (condition-case nil
        (let ((parsed (memo-eglot-adapter--parse-single-document-edit edit)))
          (when (symbolp parsed)
            (cl-return-from handle
              (memo-eglot-adapter--apply-edit-failure parsed)))
          (pcase-let ((`(,uri ,version ,edits) parsed))
            (let* ((path (or (memo-eglot-adapter--uri-to-path uri)
                             (ignore-errors (eglot-uri-to-path uri))))
                   (base (and path (memo-eglot-adapter--find-base-buffer path))))
              ;; 1. target document is an open base buffer
              (unless base
                (cl-return-from handle
                  (memo-eglot-adapter--apply-edit-failure "not-open")))
              (with-current-buffer base
                (let ((token memo-eglot-adapter--session-token))
                  ;; 2. session token matches
                  (unless (and (stringp session)
                               (stringp token)
                               (string= session token))
                    (cl-return-from handle
                      (memo-eglot-adapter--apply-edit-failure
                       "stale-session")))
                  ;; 3. version equals current document version
                  (unless (and (integerp eglot--docver)
                               (= version eglot--docver))
                    (cl-return-from handle
                      (memo-eglot-adapter--apply-edit-failure
                       "version-mismatch")))
                  ;; 4. validate ranges and apply atomically
                  (unless (condition-case nil
                              (memo-eglot-adapter--validate-buffer-edits edits)
                            (error nil))
                    (cl-return-from handle
                      (memo-eglot-adapter--apply-edit-failure
                       "invalid-edit")))
                  (cl-return-from handle
                    (memo-eglot-adapter--apply-and-report
                     base edits version)))))))
      (error (memo-eglot-adapter--apply-edit-failure "apply-failed")))))

(defun memo-eglot-adapter--apply-and-report (base edits version)
  "Apply EDITS to BASE at VERSION and report persistence status."
  (with-current-buffer base
    (let ((was-modified (buffer-modified-p))
          (applied nil))
      (condition-case nil
          (progn
            (eglot--apply-text-edits (append edits nil) version t)
            (setq applied t))
        (error
         ;; D100/D101: atomic-change-group rolled back; restore full text in
         ;; this same call stack so old versions are invalidated.
         (memo-eglot-adapter-restore-full base)
         (setq applied nil)))
      (if (not applied)
          (memo-eglot-adapter--apply-edit-failure "apply-failed")
        (let ((persistence
               (if was-modified
                   "buffer-only"
                 (condition-case nil
                     (progn
                       (let ((inhibit-message t))
                         (save-buffer))
                       "persisted")
                   (error "save-failed")))))
          (list :applied t :persistence persistence))))))

;;; Compatibility check at load (explicit warning, not silent)
(when (memo-eglot-adapter-missing-symbols)
  (display-warning 'memo-eglot-adapter
                   (format "Incompatible Eglot installation; missing symbols: %S"
                           (memo-eglot-adapter-missing-symbols))
                   :error))

(memo-eglot-adapter-install-hooks)

(provide 'memo-eglot-adapter)
;;; memo-eglot-adapter.el ends here
