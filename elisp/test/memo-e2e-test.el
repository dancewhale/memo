;; -*- lexical-binding: t -*-
(add-to-list 'load-path (expand-file-name ".." (file-name-directory load-file-name)))
(require 'cl-lib)
(require 'eglot)
(require 'memo-eglot-adapter)
(require 'memo-rpc)
(require 'memo-api)
(require 'memo-ui)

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

(defun memo-e2e-connect ()
  (make-network-process :name "memo-lsp-e2e" :family 'local
                        :service (getenv "MEMO_TEST_LSP_SOCKET")
                        :coding 'binary :noquery t))
(setq eglot-server-programs '((org-mode . (:process memo-e2e-connect))))

(let* ((org-file (getenv "MEMO_TEST_ORG_FILE"))
       (dir (file-name-directory org-file)))
  (memo-rpc-connect)
  (setq default-directory dir)
  (find-file org-file)
  (eglot--connect '(org-mode) (project-current t) 'eglot-lsp-server
                  '(:process memo-e2e-connect) '("org"))
  (check (wait-until 5 (lambda () (memo-eglot-adapter-session-token)))
         "Eglot connected and token received")
  (check (wait-until 8 (lambda ()
                         (condition-case nil
                             (equal (plist-get (plist-get (memo-api-tasks) :coverage) :state)
                                    "complete")
                           (error nil))))
         "initial index complete")

  ;; 1. Open buffer with unsaved body draft: Saved request auto-routes to Live,
  ;; applies edit in buffer (buffer-only), keeps draft, disk remains unchanged.
  (let ((base (current-buffer)))
    (goto-char (point-max))
    (insert "未保存草稿")
    (let ((v (memo-eglot-adapter-immediate-send base)))
      (check (> v 0) "draft synced to Go at version %S" v))
    (sleep-for 0.1)
    (memo-ui-tasks)
    (with-current-buffer memo-ui-tasks-buffer
      (goto-char (point-min))
      (search-forward "第一个任务")
      (let ((res (memo-ui-complete-task)))
        (check (equal (plist-get res :category) "applied") "live buffer apply category: %S" res)
        (check (equal (plist-get res :persistence) "buffer-only")
               "live apply keeps draft as buffer-only: %S" res)))
    (with-current-buffer base
      (let ((text (buffer-string)))
        (check (string-match-p "\\* DONE 第一个任务" text) "buffer heading completed")
        (check (string-match-p "未保存草稿" text) "draft preserved in buffer")
        (check (buffer-modified-p base) "buffer remains modified")))
    (let ((disk (with-temp-buffer (insert-file-contents org-file) (buffer-string))))
      (check (string-match-p "\\* TODO 第一个任务" disk) "disk still has TODO before save")
      (check (not (string-match-p "未保存草稿" disk)) "draft not on disk"))
    ;; Save buffer -> didChange/didSave -> index updates to DONE.
    (with-current-buffer base (save-buffer))
    (check (wait-until 4 (lambda ()
                           (memo-ui--refresh-tasks memo-ui-tasks-buffer)
                           (with-current-buffer memo-ui-tasks-buffer
                             (goto-char (point-min))
                             (and (search-forward "第一个任务" nil t)
                                  (save-excursion
                                    (beginning-of-line)
                                    (string-match-p "DONE" (buffer-string)))))))
           "index updated after saving live buffer"))

  ;; 2. Confirmation flow with Live state change (D89/D94/D95): index shows
  ;; TODO, buffer draft changes second task to WAITING; completing asks
  ;; confirmation, and accepting applies DONE on top of the draft.
  (let ((base (get-file-buffer org-file)))
    (with-current-buffer base
      (goto-char (point-min))
      (search-forward "TODO 第二个任务")
      (let ((start (match-beginning 0)))
        (delete-region start (+ start 4))
        (goto-char start)
        (insert "WAITING"))
      (let ((v (memo-eglot-adapter-immediate-send base)))
        (check (> v 0) "second draft synced at version %S" v))
      (sleep-for 0.1))
    (memo-ui--refresh-tasks memo-ui-tasks-buffer)
    (with-current-buffer memo-ui-tasks-buffer
      (goto-char (point-min))
      (search-forward "第二个任务")
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        (let ((res (memo-ui-complete-task)))
          (check (equal (plist-get res :category) "applied")
                 "confirmed live apply succeeded: %S" res)
          (check (equal (plist-get res :persistence) "buffer-only")
                 "confirmed apply buffer-only"))))
    (with-current-buffer base
      (let ((text (buffer-string)))
        (check (string-match-p "\\* DONE 第二个任务" text)
               "confirmed completion applied to buffer")
        (check (buffer-modified-p base) "draft remains unsaved"))))

  (princ "ALL PASS\n"))
