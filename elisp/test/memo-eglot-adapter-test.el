;; -*- lexical-binding: t -*-
(require 'cl-lib)
(require 'eglot)
(add-to-list 'load-path (expand-file-name ".." (file-name-directory load-file-name)))
(require 'memo-eglot-adapter)

(setq eglot-sync-connect 1)
(setq eglot-send-changes-idle-time 0.2)
(defun check (cond fmt &rest args)
  (unless cond
    (princ (format "FAIL: %s\n" (apply #'format fmt args)))
    (kill-emacs 1))
  (princ (format "PASS: %s\n" (apply #'format fmt args))))

(defun mk-te (l1 c1 l2 c2 text)
  (list :range (list :start (list :line l1 :character c1)
                     :end (list :line l2 :character c2))
        :newText text))
(defun mk-edit (uri version &rest edits)
  (list :documentChanges
        (vector (list :textDocument (list :uri uri :version version)
                      :edits (vconcat edits)))))
(defun editor (session edit)
  (memo-eglot-adapter--handle-apply-edit session edit))
(defun wait-proc (secs)
  (let ((deadline (+ (float-time) secs)))
    (while (< (float-time) deadline)
      (accept-process-output nil 0.05))))

(defun memo-test-connect ()
  (make-network-process :name "memo-lsp" :family 'local
                        :service (or (getenv "MEMO_TEST_LSP_SOCKET") "/tmp/mock-lsp.sock")
                        :coding 'binary :noquery t))
(setq eglot-server-programs '((org-mode . (:process memo-test-connect))))

(let* ((dir (make-temp-file "memo-s3-" t)))
  (make-directory (expand-file-name ".git" dir))
  (let* ((file (expand-file-name "work.org" dir))
         (uri (concat "file://" file)))
    (with-temp-file file (insert "* TODO 任务\n正文\n"))
    (setq default-directory (file-name-as-directory dir))
    (find-file file)
    (eglot--connect '(org-mode) (project-current t) 'eglot-lsp-server '(:process memo-test-connect) '("org"))
    (let ((deadline (+ (float-time) 5)))
      (while (and (not (memo-eglot-adapter-session-token)) (< (float-time) deadline))
        (accept-process-output nil 0.05)))
    (let ((base (current-buffer)))
      (check (eglot-managed-p) "base managed")
      (check (equal (memo-eglot-adapter-session-token) "tok-1") "token bound")
      (check (= eglot--docver 0) "initial docver 0")

      ;; D103 immediate send
      (goto-char (point-max))
      (insert "增量一")
      (let ((v (memo-eglot-adapter-immediate-send)))
        (check (> v 0) "immediate-send version %S" v)
        (check (null eglot--recent-changes) "pending changes cleared")
        (check (null eglot--change-idle-timer) "idle timer canceled"))
      (let ((v (memo-eglot-adapter-immediate-send)))
        (check (= v eglot--docver) "second immediate-send no-op"))

      ;; D116 indirect buffer
      (visual-line-mode 1)
      (let ((clone (clone-indirect-buffer "work-indirect" nil t)))
        (check (eq (buffer-base-buffer clone) base) "clone indirect")
        (with-current-buffer clone
          (check (not (eglot-managed-p)) "clone unmanaged")
          (check (null (memq 'eglot--after-change after-change-functions)) "clone eglot hook removed")
          (check (memq 'memo-eglot-adapter--indirect-after-change after-change-functions) "forward hook added")
          (check visual-line-mode "clone kept user mode"))
        (check (equal (memo-eglot-adapter-session-token clone) "tok-1") "indirect shares token")
        (check (equal (memo-eglot-adapter-session-token base) "tok-1") "base token kept")
        (let ((vbefore eglot--docver))
          (with-current-buffer clone
            (goto-char (point-max))
            (insert "间接内容"))
          (wait-proc 0.7)
          (check (> eglot--docver vbefore) "indirect edit incremented version %S->%S" vbefore eglot--docver)
          (memo-eglot-adapter-immediate-send)
          (check (null eglot--recent-changes) "indirect sync flushed"))
        (kill-buffer clone)
        (check (buffer-live-p base) "base alive")
        (check (equal (memo-eglot-adapter-session-token base) "tok-1") "token kept after kill"))

      ;; D101 restore full
      (goto-char (point-max))
      (insert "再改")
      (let ((v (memo-eglot-adapter-restore-full)))
        (check (> v 0) "restore-full version %S" v)
        (check (null eglot--recent-changes) "restore-full flushed")
        (check (null eglot--change-idle-timer) "restore-full canceled timer"))

      ;; memo/applyEdit validation and application
      (let ((res (editor "wrong" (mk-edit uri eglot--docver (mk-te 0 0 0 1 "*")))))
        (check (eq (plist-get res :applied) :json-false) "wrong session rejected")
        (check (equal (plist-get res :failureReason) "stale-session") "stale-session"))
      (let ((res (editor "tok-1" (mk-edit uri (+ eglot--docver 5) (mk-te 0 0 0 1 "*")))))
        (check (equal (plist-get res :failureReason) "version-mismatch") "version-mismatch"))
      (let ((res (editor "tok-1" (list :documentChanges
                                       (vector (list :textDocument (list :uri uri :version eglot--docver) :edits (vector))
                                               (list :textDocument (list :uri uri :version eglot--docver) :edits (vector)))))))
        (check (equal (plist-get res :failureReason) "invalid-edit") "multi-doc invalid-edit"))
      (let ((res (editor "tok-1" (mk-edit "file:///tmp/memo-missing.org" 2 (mk-te 0 0 0 0 "x")))))
        (check (equal (plist-get res :failureReason) "not-open") "not-open"))

      (with-current-buffer base
        (goto-char (point-max))
        (insert "草稿"))
      (let ((res (editor "tok-1" (mk-edit uri eglot--docver (mk-te 0 0 0 1 "*")))))
        (check (eq (plist-get res :applied) t) "dirty apply success")
        (check (equal (plist-get res :persistence) "buffer-only") "dirty buffer-only")
        (check (buffer-modified-p base) "dirty still modified"))

      (with-current-buffer base
        (save-buffer)
        (let* ((v eglot--docver)
               (res (editor "tok-1" (mk-edit uri v (mk-te 0 0 0 1 "*")))))
          (check (eq (plist-get res :applied) t) "clean apply success")
          (check (equal (plist-get res :persistence) "persisted") "clean persisted %S" res)
          (check (not (buffer-modified-p base)) "clean saved")))

      ;; Apply failure with read-only region -> rollback + full restore
      (with-current-buffer base
        (let* ((text (buffer-string))
               (ro-beg (save-excursion (goto-char (point-max)) (forward-line -1) (point)))
               (ro-end (point-max)))
          (put-text-property ro-beg ro-end 'read-only t)
          (let* ((v eglot--docver)
                 (res (editor "tok-1" (mk-edit uri v
                                                (mk-te 0 0 0 1 "*")
                                                (mk-te 2 0 2 1 "Z")))))
            (check (eq (plist-get res :applied) :json-false) "read-only apply failed")
            (check (equal (plist-get res :failureReason) "apply-failed") "apply-failed %S" res)
            (check (equal (buffer-string) text) "buffer rolled back")
            (check (> eglot--docver v) "restore-full advanced version"))))

      ;; public extension point registration
      (check (and (cl-find-method #'eglot-handle-notification nil
                               (list 'eglot-lsp-server
                                     (list 'eql 'memo/documentSession)))
                  t)
             "documentSession notification method registered")
      (check (and (cl-find-method #'eglot-handle-request nil
                               (list 'eglot-lsp-server
                                     (list 'eql 'memo/applyEdit)))
                  t)
             "applyEdit request method registered")

      ;; compatibility check
      (let ((def (symbol-function 'eglot-region-range)))
        (fmakunbound 'eglot-region-range)
        (check (memq 'eglot-region-range (memo-eglot-adapter-check-compatibility)) "missing symbol reported")
        (let ((errored nil))
          (condition-case nil
              (progn (memo-eglot-adapter-check-compatibility t) (setq errored nil))
            (error (setq errored t)))
          (check errored "compatibility check signals error"))
        (fset 'eglot-region-range def))

      (wait-proc 0.6)
      (eglot-shutdown (eglot-current-server))
      (princ "ALL PASS\n"))))
