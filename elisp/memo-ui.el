;;; memo-ui.el --- Minimal Memo query and edit UI -*- lexical-binding: t; -*-

;; Copyright (c) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Views and commands over memo-api:
;; - `memo-ui-tasks' shows formal tasks and allows completing one (D130/D131).
;; - `memo-ui-timeline' shows worklogs and completion events.
;; - Modification sends and confirmation (D94/D95) go through memo-modify.
;; - Commands that execute inside Org buffers live in memo-org.

;;; Code:

(require 'cl-lib)
(require 'tabulated-list)
(require 'org)
(require 'org-id)
(require 'memo-rpc)
(require 'memo-api)
(require 'memo-modify)
(require 'memo-org)

(defvar memo-ui-tasks-buffer "*Memo Tasks*")
(defvar memo-ui-timeline-buffer "*Memo Timeline*")
(defvar memo-ui-coverage-buffer "*Memo Coverage*")
(defvar memo-ui-candidates-buffer "*Memo Candidates*")
(defvar memo-ui-relations-buffer "*Memo Relations*")
(defvar memo-ui-projects-buffer "*Memo Projects*")
(defvar memo-ui-diagnostics-buffer "*Memo Diagnostics*")
(defvar memo-ui-search-buffer "*Memo Search*")
(defvar memo-ui-diff-buffer "*Memo Diff*")
(defvar memo-ui-journals-buffer "*Memo Journals*")
(defvar memo-ui-record-buffer "*Memo Record*")
(defvar memo-ui-focus-buffer "*Memo Task Focus*")
(defvar memo-ui-nodes-buffer "*Memo Nodes*")
(defvar memo-ui-outline-buffer "*Memo Outline*")
(defvar memo-ui-sessions-buffer "*Memo Sessions*")
(defvar memo-ui-session-buffer "*Memo Session*")

(defcustom memo-ui-default-worklog-file nil
  "Default file used when adding worklogs from the tasks view."
  :type '(choice (const nil) file) :group 'memo)

(defcustom memo-ui-timeline-page-size 50
  "Number of timeline entries per page."
  :type 'integer :group 'memo)

(defvar-local memo-ui--tasks nil "Hash orgId -> task plist.")
(defvar-local memo-ui--candidates nil "Hash key -> candidate info plist.")
(defvar-local memo-ui--tasks-filter nil "Tasks view filter plist.")
(defvar-local memo-ui--timeline-filter nil)
(defvar-local memo-ui--timeline-page 1)
(defvar-local memo-ui--timeline-resp nil)

(defun memo-ui--ensure-connected ()
  "Ensure Memo RPC is ready, connecting if needed."
  (unless (memo-rpc-ready-p)
    (memo-rpc-connect)))

(defun memo-ui--coverage-text (coverage)
  "Return a short coverage summary string."
  (if (not (listp coverage))
      "coverage: unknown"
    (let ((state (or (plist-get coverage :state) "unknown"))
          (issues (append (plist-get coverage :incompleteSources) nil)))
      (if issues
          (format "coverage: %s (%d incomplete)" state (length issues))
        (format "coverage: %s" state)))))

;;; Tasks view

(define-derived-mode memo-ui-tasks-mode tabulated-list-mode "Memo-Tasks"
  "Major mode for the Memo tasks view."
  (setq tabulated-list-format
        [("State" 10 t)
         ("Pri" 4 nil)
         ("Title" 30 t)
         ("Project" 16 t)
         ("Due" 12 nil)
         ("ID" 20 nil)])
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key nil)
  (tabulated-list-init-header))

(define-key memo-ui-tasks-mode-map (kbd "g") #'memo-ui-refresh)
(define-key memo-ui-tasks-mode-map (kbd "c") #'memo-ui-complete-task)
(define-key memo-ui-tasks-mode-map (kbd "C") #'memo-ui-convert-task-at-point)
(define-key memo-ui-tasks-mode-map (kbd "s") #'memo-ui-set-state)
(define-key memo-ui-tasks-mode-map (kbd "a") #'memo-ui-add-progress)
(define-key memo-ui-tasks-mode-map (kbd "v") #'memo-ui-task-record)
(define-key memo-ui-tasks-mode-map (kbd "f") #'memo-ui-task-focus)
(define-key memo-ui-tasks-mode-map (kbd "d") #'memo-ui-diagnostics)
(define-key memo-ui-tasks-mode-map (kbd "RET") #'memo-ui-open-entry)
(define-key memo-ui-tasks-mode-map (kbd "q") #'quit-window)

(defun memo-ui--task-matches-filter (task filter)
  "Return non-nil when TASK matches FILTER plist."
  (if (not filter)
      t
    (let* ((node (plist-get task :node))
           (project (plist-get task :project))
           (want-state (plist-get filter :state))
           (want-project (plist-get filter :projectOrgId)))
      (and (or (not want-state)
               (string-empty-p want-state)
               (equal (plist-get node :todoKeyword) want-state))
           (or (not want-project)
               (string-empty-p want-project)
               (and project
                    (equal (plist-get project :orgId) want-project)))))))

(defun memo-ui--task-entries (resp &optional filter)
  "Convert a tasks query response into tabulated entries and lookup table."
  (let ((table (make-hash-table :test #'equal))
        entries)
    (dolist (task (append (plist-get resp :tasks) nil))
      (let* ((node (plist-get task :node))
             (id (plist-get node :orgId))
             (project (plist-get task :project)))
        (puthash id task table)
        (when (memo-ui--task-matches-filter task filter)
          (let ((row (vector
                      (or (plist-get node :todoKeyword) "")
                      (or (plist-get node :priority) "")
                      (or (plist-get node :title) "")
                      (if project (or (plist-get project :title) "") "")
                      (or (memo-api-planning-date (plist-get node :planning) :deadline) "")
                      (or id ""))))
            (push (list id row) entries)))))
    (list (nreverse entries) table)))

(defun memo-ui--filter-summary (filter)
  "Return a short description of FILTER plist."
  (if (not filter)
      "filter: none"
    (let (parts)
      (cl-loop for (k v) on filter by #'cddr
               when (and v (not (string-empty-p (format "%s" v))))
               do (push (format "%s=%s" (substring (symbol-name k) 1) v) parts))
      (if parts (concat "filter: " (mapconcat #'identity (nreverse parts) " "))
        "filter: none"))))

(defun memo-ui--refresh-tasks (&optional buffer)
  "Refresh the tasks view in BUFFER (default current buffer or tasks buffer)."
  (let* ((resp (memo-api-tasks))
         (buf (or buffer (if (derived-mode-p 'memo-ui-tasks-mode)
                             (current-buffer)
                           (get-buffer-create memo-ui-tasks-buffer))))
         (filter (with-current-buffer buf memo-ui--tasks-filter))
         (parsed (memo-ui--task-entries resp filter))
         (diag-count (length (append (plist-get resp :diagnostics) nil))))
    (with-current-buffer buf
      (unless (derived-mode-p 'memo-ui-tasks-mode)
        (memo-ui-tasks-mode))
      (setq memo-ui--tasks (nth 1 parsed))
      (setq tabulated-list-entries (nth 0 parsed))
      (setq header-line-format
            (format "%s | %s%s"
                    (memo-ui--coverage-text (plist-get resp :coverage))
                    (memo-ui--filter-summary filter)
                    (if (> diag-count 0)
                        (format " | diagnostics: %d" diag-count) "")))
      (tabulated-list-print t)
      (goto-char (point-min)))
    resp))

(defun memo-ui-tasks ()
  "Open the Memo tasks view."
  (interactive)
  (memo-ui--ensure-connected)
  (let ((buf (get-buffer-create memo-ui-tasks-buffer)))
    (with-current-buffer buf
      (unless (derived-mode-p 'memo-ui-tasks-mode)
        (memo-ui-tasks-mode)))
    (memo-ui--refresh-tasks buf)
    (pop-to-buffer buf)))

(defun memo-ui-tasks-apply-filter (filter &optional buffer)
  "Apply FILTER plist to the tasks view in BUFFER and refresh."
  (let ((buf (or buffer (get-buffer-create memo-ui-tasks-buffer))))
    (with-current-buffer buf
      (setq memo-ui--tasks-filter filter))
    (memo-ui--refresh-tasks buf)))

(defun memo-ui-tasks-filter ()
  "Prompt for state/project filters in the tasks view."
  (interactive)
  (let* ((state (completing-read "State (empty for all): "
                                 '("" "TODO" "DOING" "WAITING" "DONE" "CANCELLED")
                                 nil nil nil nil
                                 (or (plist-get memo-ui--tasks-filter :state) "")))
         (project (read-string "Project Org ID (empty for all): "
                               (or (plist-get memo-ui--tasks-filter :projectOrgId) "")))
         (filter nil))
    (unless (string-empty-p state)
      (setq filter (plist-put filter :state state)))
    (unless (string-empty-p project)
      (setq filter (plist-put filter :projectOrgId project)))
    (memo-ui-tasks-apply-filter filter (current-buffer))))

(defun memo-ui-tasks-clear-filter ()
  "Clear filters in the tasks view."
  (interactive)
  (memo-ui-tasks-apply-filter nil (get-buffer-create memo-ui-tasks-buffer)))

;;; Candidates view

(define-derived-mode memo-ui-candidates-mode tabulated-list-mode "Memo-Candidates"
  "Major mode for Memo task/project candidates."
  (setq tabulated-list-format
        [("State" 10 t)
         ("Kind" 8 nil)
         ("Title" 36 t)
         ("ID" 20 nil)])
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key nil)
  (tabulated-list-init-header))

(define-key memo-ui-candidates-mode-map (kbd "g") #'memo-ui-refresh)
(define-key memo-ui-candidates-mode-map (kbd "p") #'memo-ui-promote-candidate)
(define-key memo-ui-candidates-mode-map (kbd "RET") #'memo-ui-open-entry)
(define-key memo-ui-candidates-mode-map (kbd "q") #'quit-window)

(defun memo-ui--candidate-entries (resp)
  "Build tabulated candidates entries and lookup from RESP."
  (let ((table (make-hash-table :test #'equal))
        entries
        (seq 0))
    (dolist (pair (list (cons "task" (plist-get resp :taskCandidates))
                        (cons "project" (plist-get resp :projectCandidates))))
      (dolist (entry (append (cdr pair) nil))
        (let* ((want (car pair))
               (node (plist-get entry :node))
               (id (or (plist-get node :orgId) ""))
               (key (if (not (string-empty-p id))
                        (format "%s:%s" want id)
                      (format "%s:#%d" want seq)))
               (row (vector
                     (or (plist-get node :todoKeyword) "")
                     want
                     (or (plist-get node :title) "")
                     id)))
          (setq seq (1+ seq))
          (puthash key (list :entry entry :want want) table)
          (push (list key row) entries))))
    (list (nreverse entries) table)))

(defun memo-ui--refresh-candidates (&optional buffer)
  "Refresh the candidates view in BUFFER."
  (let* ((resp (memo-api-tasks))
         (buf (or buffer (if (derived-mode-p 'memo-ui-candidates-mode)
                             (current-buffer)
                           (get-buffer-create memo-ui-candidates-buffer))))
         (parsed (memo-ui--candidate-entries resp))
         (count (+ (length (append (plist-get resp :taskCandidates) nil))
                   (length (append (plist-get resp :projectCandidates) nil)))))
    (with-current-buffer buf
      (unless (derived-mode-p 'memo-ui-candidates-mode)
        (memo-ui-candidates-mode))
      (setq memo-ui--candidates (nth 1 parsed))
      (setq tabulated-list-entries (nth 0 parsed))
      (setq header-line-format
            (format "%s | candidates: %d"
                    (memo-ui--coverage-text (plist-get resp :coverage))
                    count))
      (tabulated-list-print t)
      (goto-char (point-min)))
    resp))

(defun memo-ui-candidates ()
  "Open the Memo task/project candidates view."
  (interactive)
  (memo-ui--ensure-connected)
  (let ((buf (get-buffer-create memo-ui-candidates-buffer)))
    (memo-ui--refresh-candidates buf)
    (pop-to-buffer buf)))

(defun memo-ui--candidate-at-point ()
  "Return candidate info plist at point in the candidates view."
  (when (derived-mode-p 'memo-ui-candidates-mode)
    (let ((key (tabulated-list-get-id)))
      (and key (gethash key memo-ui--candidates)))))

(defun memo-ui-promote-candidate ()
  "Promote the candidate at point; IDs are generated when missing (D134)."
  (interactive)
  (let* ((info (memo-ui--candidate-at-point))
         (entry (and info (plist-get info :entry)))
         (want (and info (plist-get info :want)))
         (node (and entry (plist-get entry :node)))
         (file (and entry (plist-get entry :file)))
         (id (and node (plist-get node :orgId)))
         (seq (and node (plist-get node :seq)))
         (state (and node (plist-get node :todoKeyword))))
    (unless entry (user-error "No candidate on this line"))
    (let ((target (if (and id (not (string-empty-p id)))
                      (list :kind "node" :orgId id)
                    (unless (integerp seq)
                      (user-error "Candidate has neither Org ID nor node sequence"))
                    (list :kind "node" :nodeSeq seq))))
      (let* ((bind (list :operation "node.promote"
                         :target target
                         :realPath (plist-get file :realPath)
                         :accessPath (plist-get file :accessPath)
                         :readMode "saved"
                         :savedHash (plist-get file :contentHash)
                         :params (list :kind want)
                         :preconditions (list :expectedState state)))
             (res (memo-modify-send-bind bind)))
        (memo-ui--refresh-candidates (get-buffer memo-ui-candidates-buffer))
        res))))

(defun memo-ui-refresh ()
  "Refresh the current Memo UI buffer."
  (interactive)
  (cond
   ((derived-mode-p 'memo-ui-tasks-mode) (memo-ui--refresh-tasks (current-buffer)))
   ((derived-mode-p 'memo-ui-timeline-mode) (memo-ui--refresh-timeline (current-buffer) memo-ui--timeline-filter))
   ((derived-mode-p 'memo-ui-candidates-mode) (memo-ui--refresh-candidates (current-buffer)))
   ((derived-mode-p 'memo-ui-sessions-mode) (memo-ui--refresh-sessions (current-buffer)))
   ((derived-mode-p 'memo-ui-session-mode) (memo-ui--refresh-session (current-buffer) memo-ui--session-id))
   ((derived-mode-p 'memo-ui-outline-mode) (memo-ui--refresh-outline (current-buffer)))
   ((derived-mode-p 'memo-ui-nodes-mode)
    (let ((p memo-ui--nodes-params))
      (memo-ui--refresh-nodes (current-buffer) (plist-get p :kind) (plist-get p :tag) (plist-get p :limit))))
   ((derived-mode-p 'memo-ui-focus-mode) (memo-ui--refresh-task-focus (current-buffer) memo-ui--focus-org-id))
   ((derived-mode-p 'memo-ui-record-mode)
    (let ((a memo-ui--record-args))
      (memo-ui--refresh-record (current-buffer) (plist-get a :realPath) (plist-get a :orgId))))
   ((derived-mode-p 'memo-ui-journals-mode)
    (memo-ui--refresh-journals (current-buffer) memo-ui--journals-filter))
   ((derived-mode-p 'memo-ui-diff-mode)
    (let ((a memo-ui--diff-args))
      (memo-ui-diff (plist-get a :realPath) (plist-get a :originalHash) (plist-get a :confirmHash))))
   ((derived-mode-p 'memo-ui-search-mode)
    (let ((p memo-ui--search-params))
      (memo-ui--refresh-search (current-buffer)
                               (plist-get p :query)
                               (plist-get p :kind)
                               (plist-get p :tag)
                               (plist-get p :limit))))
   ((derived-mode-p 'memo-ui-diagnostics-mode) (memo-ui--refresh-diagnostics (current-buffer)))
   ((derived-mode-p 'memo-ui-projects-mode) (memo-ui--refresh-projects (current-buffer)))
   ((derived-mode-p 'memo-ui-relations-mode)
    (let ((p memo-ui--relations-params))
      (memo-ui--refresh-relations (current-buffer)
                                  (plist-get p :orgId)
                                  (plist-get p :relation)
                                  (plist-get p :direction))))
   (t (user-error "Not in a Memo UI buffer"))))

(defun memo-ui--task-at-point ()
  "Return the task plist at point in a tasks buffer."
  (when (derived-mode-p 'memo-ui-tasks-mode)
    (let ((id (tabulated-list-get-id)))
      (and id (gethash id memo-ui--tasks)))))

(defun memo-ui-complete-task ()
  "Complete the task at point in the Memo tasks view (D131)."
  (interactive)
  (let* ((task (memo-ui--task-at-point))
         (node (and task (plist-get task :node)))
         (file (and task (plist-get task :file)))
         (id (and node (plist-get node :orgId)))
         (state (and node (plist-get node :todoKeyword))))
    (cond
     ((not task) (user-error "No task on this line"))
     ((not (equal (plist-get node :kind) "task"))
      (user-error "Not a formal task"))
     ((equal state "DONE") (user-error "Task is already DONE"))
     (t
      (let* ((bind (list :operation "task.complete"
                         :target (list :kind "node" :orgId id)
                         :realPath (plist-get file :realPath)
                         :accessPath (plist-get file :accessPath)
                         :readMode "saved"
                         :savedHash (plist-get file :contentHash)
                         :preconditions (list :expectedState state)))
             (res (memo-modify-send-bind bind)))
        (memo-ui--refresh-tasks (get-buffer memo-ui-tasks-buffer))
        res)))))

(defun memo-ui-open-entry ()
  "Jump to the Org source of the entry at point."
  (interactive)
  (let* ((cand (ignore-errors (memo-ui--candidate-at-point)))
         (cand-entry (and cand (plist-get cand :entry)))
         (file (or (get-text-property (line-beginning-position) 'memo-ui-file)
                   (ignore-errors
                     (let ((task (memo-ui--task-at-point)))
                       (and task (plist-get (plist-get task :file) :realPath))))
                   (and cand-entry (plist-get (plist-get cand-entry :file) :realPath))))
         (title (or (get-text-property (line-beginning-position) 'memo-ui-title)
                    (ignore-errors
                      (let ((task (memo-ui--task-at-point)))
                        (and task (plist-get (plist-get task :node) :title))))
                    (and cand-entry (plist-get (plist-get cand-entry :node) :title)))))
    (unless file (user-error "No source file for this line"))
    (let* ((orgid (get-text-property (line-beginning-position) 'memo-ui-orgid))
           (buf (find-file-noselect file t)))
      (with-current-buffer buf
        (when (and (not (buffer-modified-p)) (buffer-file-name))
          (ignore-errors (revert-buffer t t t))))
      (pop-to-buffer buf)
      (goto-char (point-min))
      (when (and (or (null title) (string-empty-p title))
                 (stringp orgid) (not (string-empty-p orgid)))
        (unless (re-search-forward (concat "^[ \t]*:ID:[ \t]+" (regexp-quote orgid) "[ \t]*$") nil t)
          (message "Memo: node ID %S not found in %s" orgid file)))
      (when (and title (not (string-empty-p title)))
        (unless (re-search-forward
                 (concat "^\\*+[ \t]+\\(?:[A-Z]+[ \t]+\\)?\\(?:\\[[#][A-Za-z0-9]+\\][ \t]+\\)?"
                         (regexp-quote title)
                         "\\(?:[ \t]+:.*:\\)?[ \t]*$")
                 nil t)
          (message "Memo: heading %S not found in %s" title file))))))

(defun memo-ui-add-progress (target-org-id file title &optional body)
  "Add a worklog for the task at point in the tasks view (prototype)."
  (interactive
   (let* ((task (memo-ui--task-at-point))
          (id (and task (plist-get (plist-get task :node) :orgId))))
     (unless id (user-error "No task on this line"))
     (list id
           (read-file-name "Worklog file: " nil nil t
                           (or memo-ui-default-worklog-file
                               (plist-get (plist-get task :file) :realPath)))
           (read-string "Title: ")
           (read-string "Body (optional): "))))
  (unless (and target-org-id (not (string-empty-p target-org-id)))
    (user-error "Target task Org ID is required"))
  (let ((id (memo-org-add-progress-for-task target-org-id file title body)))
    (message "Memo: added worklog %s for %s" id target-org-id)
    id))

(defun memo-ui-set-state (state)
  "Set the task at point in the tasks view to org state STATE (D131 prototype)."
  (interactive
   (list (completing-read "New state: "
                          '("TODO" "DOING" "WAITING" "DONE" "CANCELLED")
                          nil t)))
  (let* ((task (memo-ui--task-at-point))
         (node (and task (plist-get task :node)))
         (file (and task (plist-get task :file)))
         (id (and node (plist-get node :orgId)))
         (current (and node (plist-get node :todoKeyword)))
         (kind (and node (downcase (string-trim (or (plist-get node :kind) ""))))))
    (cond
     ((not task) (user-error "No task on this line"))
     ((not (equal kind "task")) (user-error "Not a formal task"))
     ((or (null current) (string-empty-p current) (equal current "PROJ"))
      (user-error "Task has no TODO state"))
     ((equal current state) (user-error "Task is already %s" state))
     (t
      (let* ((bind (list :operation "task.set-state"
                         :target (list :kind "node" :orgId id)
                         :realPath (plist-get file :realPath)
                         :accessPath (plist-get file :accessPath)
                         :readMode "saved"
                         :savedHash (plist-get file :contentHash)
                         :params (list :state state)
                         :preconditions (list :expectedState current)))
             (res (memo-modify-send-bind bind)))
        (memo-ui--refresh-tasks (get-buffer memo-ui-tasks-buffer))
        res)))))

(defun memo-ui-convert-task-at-point ()
  "Convert the formal task at point in the tasks view to a project (D54)."
  (interactive)
  (let* ((task (memo-ui--task-at-point))
         (node (and task (plist-get task :node)))
         (file (and task (plist-get task :file)))
         (id (and node (plist-get node :orgId)))
         (state (and node (plist-get node :todoKeyword)))
         (kind (and node (downcase (string-trim (or (plist-get node :kind) ""))))))
    (cond
     ((not task) (user-error "No task on this line"))
     ((not (equal kind "task")) (user-error "Not a formal task"))
     ((or (null state) (string-empty-p state) (equal state "PROJ"))
      (user-error "Task has no TODO state"))
     (t
      (let* ((bind (list :operation "task.convert-project"
                         :target (list :kind "node" :orgId id)
                         :realPath (plist-get file :realPath)
                         :accessPath (plist-get file :accessPath)
                         :readMode "saved"
                         :savedHash (plist-get file :contentHash)
                         :preconditions (list :expectedState state)))
             (res (memo-modify-send-bind bind)))
        (memo-ui--refresh-tasks (get-buffer memo-ui-tasks-buffer))
        res)))))

;;; Journal view

(define-derived-mode memo-ui-journals-mode special-mode "Memo-Journals"
  "Major mode for the Memo journals view.")

(define-key memo-ui-journals-mode-map (kbd "g") #'memo-ui-refresh)
(define-key memo-ui-journals-mode-map (kbd "RET") #'memo-ui-open-entry)
(define-key memo-ui-journals-mode-map (kbd "q") #'quit-window)

(defvar-local memo-ui--journals-filter nil)

(defun memo-ui--render-journals (resp filter &optional buffer)
  "Render journals RESP and FILTER into BUFFER."
  (let* ((buf (or buffer (get-buffer-create memo-ui-journals-buffer)))
         (items (append (plist-get resp :items) nil)))
    (with-current-buffer buf
      (unless (derived-mode-p 'memo-ui-journals-mode)
        (memo-ui-journals-mode))
      (setq memo-ui--journals-filter filter)
      (setq header-line-format
            (format "%s | %s"
                    (memo-ui--coverage-text (plist-get resp :coverage))
                    (memo-ui--filter-summary filter)))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (if (null items)
            (insert "No journal entries.\n")
          (dolist (it items)
            (let* ((node (plist-get it :node))
                   (file (plist-get it :file))
                   (date (or (memo-api-format-date (plist-get it :date)) "date-unknown"))
                   (title (or (plist-get node :title) ""))
                   (tags (mapconcat #'identity (append (plist-get node :tags) nil) ":"))
                   (start (point)))
              (insert (format "%s  %s (%s)%s\n"
                              date title (or (plist-get node :orgId) "")
                              (if (string-empty-p tags) "" (format " :%s:" tags))))
              (put-text-property start (point) 'memo-ui-file (plist-get file :realPath))
              (put-text-property start (point) 'memo-ui-title title)
              (put-text-property start (point) 'memo-ui-entry it))))
        (goto-char (point-min))))
    buf))

(defun memo-ui--refresh-journals (&optional buffer filter)
  "Refresh journals view in BUFFER with FILTER."
  (let* ((resp (memo-api-journals filter))
         (buf (or buffer (if (derived-mode-p 'memo-ui-journals-mode)
                             (current-buffer)
                           (get-buffer-create memo-ui-journals-buffer)))))
    (memo-ui--render-journals resp filter buf)
    resp))

(defun memo-ui-journals (&optional filter)
  "Open the personal journals view with optional FILTER plist."
  (interactive)
  (memo-ui--ensure-connected)
  (let ((buf (get-buffer-create memo-ui-journals-buffer)))
    (memo-ui--refresh-journals buf filter)
    (pop-to-buffer buf)))

(defun memo-ui-journals-date (date)
  "Open journals view filtered to DATE (YYYY-MM-DD)."
  (interactive "sDate (YYYY-MM-DD): ")
  (memo-ui-journals (when (and date (not (string-empty-p date)))
                      (list :date date))))

(defun memo-ui-journals-filter (filter)
  "Open journals view prompting for date/range/tag FILTER."
  (interactive "xFilter plist (optional): ")
  (let* ((f (if (listp filter) filter nil))
         (date (read-string "Date YYYY-MM-DD (empty=none): " (or (plist-get f :date) "")))
         (from (read-string "From YYYY-MM-DD (empty=none): " (or (plist-get f :from) "")))
         (to (read-string "To YYYY-MM-DD (empty=none): " (or (plist-get f :to) "")))
         (tag (read-string "Tag (empty=none): " (or (plist-get f :tag) "")))
         (new nil))
    (dolist (pair (list (cons :date date) (cons :from from) (cons :to to) (cons :tag tag)))
      (unless (string-empty-p (cdr pair))
        (setq new (plist-put new (car pair) (cdr pair)))))
    (memo-ui-journals new)))

;;; AI session views;;; AI session views (D76, D129 prototype)

(define-derived-mode memo-ui-sessions-mode special-mode "Memo-Sessions"
  "Major mode for stored AI sessions.")

(define-key memo-ui-sessions-mode-map (kbd "g") #'memo-ui-refresh)
(define-key memo-ui-sessions-mode-map (kbd "RET") #'memo-ui-sessions-open)
(define-key memo-ui-sessions-mode-map (kbd "q") #'quit-window)

(defun memo-ui--render-sessions (resp &optional buffer)
  "Render session list RESP into BUFFER."
  (let* ((buf (or buffer (get-buffer-create memo-ui-sessions-buffer)))
         (sessions (append (plist-get resp :sessions) nil)))
    (with-current-buffer buf
      (unless (derived-mode-p 'memo-ui-sessions-mode)
        (memo-ui-sessions-mode))
      (setq header-line-format (format "sessions: %d" (length sessions)))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (if (null sessions)
            (insert "No sessions.\n")
          (dolist (s sessions)
            (let ((start (point)))
              (insert (format "%s  (v%s)\n"
                              (or (plist-get s :sessionId) "")
                              (plist-get s :version)))
              (put-text-property start (point) 'memo-ui-session-id
                                 (plist-get s :sessionId)))))
        (goto-char (point-min))))
    buf))

(defun memo-ui--refresh-sessions (&optional buffer)
  "Refresh session list in BUFFER."
  (let* ((resp (memo-api-session-list))
         (buf (or buffer (if (derived-mode-p 'memo-ui-sessions-mode)
                             (current-buffer)
                           (get-buffer-create memo-ui-sessions-buffer)))))
    (memo-ui--render-sessions resp buf)
    resp))

(defun memo-ui-sessions ()
  "Open the AI sessions list view."
  (interactive)
  (memo-ui--ensure-connected)
  (let ((buf (get-buffer-create memo-ui-sessions-buffer)))
    (memo-ui--refresh-sessions buf)
    (pop-to-buffer buf)))

(defun memo-ui-sessions-open ()
  "Open the session at point."
  (interactive)
  (let ((id (get-text-property (line-beginning-position) 'memo-ui-session-id)))
    (unless id (user-error "No session on this line"))
    (memo-ui-session id)))

(define-derived-mode memo-ui-session-mode special-mode "Memo-Session"
  "Major mode for one AI session record.")

(define-key memo-ui-session-mode-map (kbd "g") #'memo-ui-refresh)
(define-key memo-ui-session-mode-map (kbd "c") #'memo-ui-edit-conclusion)
(define-key memo-ui-session-mode-map (kbd "q") #'quit-window)

(defvar-local memo-ui--session-id nil)
(defvar-local memo-ui--conclusion-version 0)

(defun memo-ui--render-session (resp &optional buffer)
  "Render session detail RESP into BUFFER."
  (let* ((buf (or buffer (get-buffer-create memo-ui-session-buffer)))
         (entries (append (plist-get resp :entries) nil))
         (conclusion (or (plist-get resp :conclusion) "")))
    (with-current-buffer buf
      (unless (derived-mode-p 'memo-ui-session-mode)
        (memo-ui-session-mode))
      (setq memo-ui--session-id (plist-get resp :sessionId)
            memo-ui--conclusion-version (or (plist-get resp :conclusionVersion) 0))
      (setq header-line-format
            (format "session %s (v%s) conclusion v%s"
                    memo-ui--session-id (plist-get resp :version)
                    memo-ui--conclusion-version))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "--- Entries ---\n")
        (if (null entries)
            (insert "(no entries)\n")
          (dolist (e entries)
            (insert (format "#%s [%s] submission=%s\n"
                            (plist-get e :seq) (plist-get e :type)
                            (or (plist-get e :submissionId) "")))
            (when-let* ((text (plist-get e :text)))
              (unless (string-empty-p text) (insert text "\n")))
            (dolist (m (append (plist-get e :materials) nil))
              (insert (format "  material[%s] %s %s %s\n"
                              (plist-get m :order)
                              (or (plist-get m :blobHash) "")
                              (or (plist-get m :sourcePath) "")
                              (or (plist-get m :range) ""))))))
        (insert (format "\n--- Conclusion (v%s) ---\n" memo-ui--conclusion-version))
        (insert (if (string-empty-p conclusion) "(none)\n" (concat conclusion "\n")))
        (goto-char (point-min))))
    buf))

(defun memo-ui--refresh-session (&optional buffer session-id)
  "Refresh session detail view in BUFFER for SESSION-ID."
  (let* ((id (or session-id (with-current-buffer (or buffer (current-buffer)) memo-ui--session-id)))
         (resp (memo-api-session-load id))
         (buf (or buffer (if (derived-mode-p 'memo-ui-session-mode)
                             (current-buffer)
                           (get-buffer-create memo-ui-session-buffer)))))
    (memo-ui--render-session resp buf)
    resp))

(defun memo-ui-session (session-id)
  "Open the detail view for SESSION-ID."
  (interactive "sSession ID: ")
  (memo-ui--ensure-connected)
  (let ((buf (get-buffer-create memo-ui-session-buffer)))
    (with-current-buffer buf
      (setq memo-ui--session-id session-id)
      (unless (derived-mode-p 'memo-ui-session-mode)
        (memo-ui-session-mode)))
    (memo-ui--refresh-session buf session-id)
    (pop-to-buffer buf)))

(defun memo-ui-session-save-conclusion (text)
  "Save TEXT as the current session's human conclusion and refresh."
  (interactive "sConclusion: ")
  (let ((id memo-ui--session-id)
        (expected memo-ui--conclusion-version))
    (unless id (user-error "No session in this buffer"))
    (let ((resp (memo-api-session-conclude id text expected)))
      (unless (plist-get resp :saved)
        (user-error "Conclusion not saved: %s" (or (plist-get resp :reason) "unknown")))
      (memo-ui--refresh-session (current-buffer) id)
      resp)))

(defun memo-ui-edit-conclusion ()
  "Prompt and save the human conclusion for the current session."
  (interactive)
  (let* ((cur (save-excursion
                (goto-char (point-min))
                (when (re-search-forward "^--- Conclusion" nil t)
                  (forward-line 1)
                  (unless (looking-at "(none)")
                    (buffer-substring-no-properties (point) (line-end-position))))))
         (text (read-string "Conclusion: " cur)))
    (memo-ui-session-save-conclusion text)))

;;; Outline view

(define-derived-mode memo-ui-outline-mode special-mode "Memo-Outline"
  "Major mode for the Memo node outline view.")

(define-key memo-ui-outline-mode-map (kbd "g") #'memo-ui-refresh)
(define-key memo-ui-outline-mode-map (kbd "RET") #'memo-ui-open-entry)
(define-key memo-ui-outline-mode-map (kbd "q") #'quit-window)

(defun memo-ui--insert-outline-nodes (nodes depth)
  "Insert outline NODES at DEPTH."
  (dolist (entry (append nodes nil))
    (let* ((node (plist-get entry :node))
           (file (plist-get entry :file))
           (title (or (plist-get node :title) ""))
           (todo (or (plist-get node :todoKeyword) ""))
           (kind (or (plist-get node :kind) ""))
           (org-id (or (plist-get node :orgId) ""))
           (tags (mapconcat #'identity (append (plist-get node :tags) nil) ":"))
           (indent (make-string (* 2 depth) ?\s))
           (start (point)))
      (insert (format "%s- %s%s%s%s%s\n"
                      indent
                      (if (string-empty-p todo) "" (concat todo " "))
                      title
                      (if (string-empty-p kind) "" (format " [%s]" kind))
                      (if (string-empty-p org-id) "" (format " (%s)" org-id))
                      (if (string-empty-p tags) "" (format " :%s:" tags))))
      (put-text-property start (point) 'memo-ui-file (plist-get file :realPath))
      (put-text-property start (point) 'memo-ui-title title)
      (dolist (child (append (plist-get entry :children) nil))
        (memo-ui--insert-outline-nodes (list child) (1+ depth))))))

(defun memo-ui--render-outline (resp &optional buffer)
  "Render outline response RESP into BUFFER."
  (let* ((buf (or buffer (get-buffer-create memo-ui-outline-buffer)))
         (nodes (append (plist-get resp :outline) nil)))
    (with-current-buffer buf
      (unless (derived-mode-p 'memo-ui-outline-mode)
        (memo-ui-outline-mode))
      (setq header-line-format
            (format "%s | top-level nodes: %d"
                    (memo-ui--coverage-text (plist-get resp :coverage))
                    (length nodes)))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (if (null nodes)
            (insert "No outline nodes.\n")
          (memo-ui--insert-outline-nodes nodes 0))
        (goto-char (point-min))))
    buf))

(defun memo-ui--refresh-outline (&optional buffer)
  "Refresh outline view in BUFFER."
  (let* ((resp (memo-api-outline))
         (buf (or buffer (if (derived-mode-p 'memo-ui-outline-mode)
                             (current-buffer)
                           (get-buffer-create memo-ui-outline-buffer)))))
    (memo-ui--render-outline resp buf)
    resp))

(defun memo-ui-outline ()
  "Open the Memo node outline view."
  (interactive)
  (memo-ui--ensure-connected)
  (let ((buf (get-buffer-create memo-ui-outline-buffer)))
    (memo-ui--refresh-outline buf)
    (pop-to-buffer buf)))

;;; Index operations

(defun memo-ui-sync ()
  "Ask the Go service to sync Org roots and raw domains now."
  (interactive)
  (memo-ui--ensure-connected)
  (let* ((resp (memo-api-index-sync))
         (cov (plist-get resp :coverage)))
    (message "Memo: index sync requested (%s)" (memo-ui--coverage-text cov))
    resp))

(defun memo-ui-rebuild ()
  "Ask the Go service to rebuild the derived index generation."
  (interactive)
  (memo-ui--ensure-connected)
  (let* ((resp (memo-api-index-rebuild))
         (cov (plist-get resp :coverage)))
    (if (plist-get resp :started)
        (message "Memo: rebuild started (%s)" (memo-ui--coverage-text cov))
      (message "Memo: rebuild not started (%s)" (or (plist-get resp :reason) "unknown")))
    resp))

;;; Kind-filtered node views (Question/Judgment/Note)

(define-derived-mode memo-ui-nodes-mode special-mode "Memo-Nodes"
  "Major mode for Kind-filtered node lists.")

(define-key memo-ui-nodes-mode-map (kbd "g") #'memo-ui-refresh)
(define-key memo-ui-nodes-mode-map (kbd "RET") #'memo-ui-open-entry)
(define-key memo-ui-nodes-mode-map (kbd "q") #'quit-window)

(defvar-local memo-ui--nodes-params nil)

(defun memo-ui--render-nodes (resp params &optional buffer)
  "Render nodes response RESP and PARAMS into BUFFER."
  (let* ((buf (or buffer (get-buffer-create memo-ui-nodes-buffer)))
         (items (append (plist-get resp :items) nil)))
    (with-current-buffer buf
      (unless (derived-mode-p 'memo-ui-nodes-mode)
        (memo-ui-nodes-mode))
      (setq memo-ui--nodes-params params)
      (setq header-line-format
            (format "%s | %s | %d items"
                    (memo-ui--coverage-text (plist-get resp :coverage))
                    (memo-ui--filter-summary params)
                    (length items)))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (if (null items)
            (insert "No nodes.\n")
          (dolist (it items)
            (let* ((node (plist-get it :node))
                   (file (plist-get it :file))
                   (title (or (plist-get node :title) ""))
                   (org-id (or (plist-get node :orgId) ""))
                   (tags (mapconcat #'identity (append (plist-get node :tags) nil) ":"))
                   (start (point)))
              (insert (format "%s (%s)%s\n"
                              title org-id
                              (if (string-empty-p tags) "" (format " :%s:" tags))))
              (put-text-property start (point) 'memo-ui-file (plist-get file :realPath))
              (put-text-property start (point) 'memo-ui-title title)
              (put-text-property start (point) 'memo-ui-entry it))))
        (goto-char (point-min))))
    buf))

(defun memo-ui--refresh-nodes (&optional buffer kind tag limit)
  "Refresh nodes view in BUFFER for KIND/TAG/LIMIT."
  (let* ((resp (memo-api-nodes kind tag limit))
         (params (list :kind kind))
         (buf (or buffer (if (derived-mode-p 'memo-ui-nodes-mode)
                             (current-buffer)
                           (get-buffer-create memo-ui-nodes-buffer)))))
    (when (and tag (not (string-empty-p tag))) (setq params (plist-put params :tag tag)))
    (when (and limit (> limit 0)) (setq params (plist-put params :limit limit)))
    (memo-ui--render-nodes resp params buf)
    resp))

(defun memo-ui-nodes (kind &optional tag limit)
  "Open a list view of Saved nodes of KIND."
  (interactive "sKind (task/project/worklog/questions/etc): ")
  (memo-ui--ensure-connected)
  (let ((buf (get-buffer-create memo-ui-nodes-buffer)))
    (memo-ui--refresh-nodes buf kind tag limit)
    (pop-to-buffer buf)))

(defun memo-ui-questions (&optional tag limit)
  "Open the Question list view."
  (interactive)
  (memo-ui-nodes "question" tag limit))

(defun memo-ui-judgments (&optional tag limit)
  "Open the Judgment list view."
  (interactive)
  (memo-ui-nodes "judgment" tag limit))

(defun memo-ui-notes (&optional tag limit)
  "Open the Note list view."
  (interactive)
  (memo-ui-nodes "note" tag limit))

;;; Record content view (D56–D58, D67)

(define-derived-mode memo-ui-record-mode special-mode "Memo-Record"
  "Major mode for a node's Direct/Record content view.")

(define-key memo-ui-record-mode-map (kbd "g") #'memo-ui-refresh)
(define-key memo-ui-record-mode-map (kbd "q") #'quit-window)

(defvar-local memo-ui--record-args nil)

(defun memo-ui--render-record (resp args &optional buffer)
  "Render record content RESP and ARGS into BUFFER."
  (let* ((buf (or buffer (get-buffer-create memo-ui-record-buffer)))
         (node (plist-get resp :node))
         (excluded (append (plist-get resp :excluded) nil)))
    (with-current-buffer buf
      (unless (derived-mode-p 'memo-ui-record-mode)
        (memo-ui-record-mode))
      (setq memo-ui--record-args args)
      (setq header-line-format
            (format "record for %s (%s) source=%s"
                    (or (plist-get node :title) "")
                    (or (plist-get node :orgId) "")
                    (or (plist-get resp :source) "")))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "%s [%s] (%s)\n"
                        (or (plist-get node :title) "")
                        (or (plist-get node :kind) "")
                        (or (plist-get node :orgId) "")))
        (insert "\n--- Record ---\n")
        (dolist (frag (append (plist-get resp :record) nil))
          (insert (or (plist-get frag :text) ""))
          (unless (bolp) (insert "\n")))
        (when excluded
          (insert "\n--- Excluded ---\n")
          (dolist (ex excluded)
            (insert (format "- %s: %s (%s)\n"
                            (or (plist-get ex :kind) "")
                            (or (plist-get ex :title) "")
                            (or (plist-get ex :orgId) "")))))
        (goto-char (point-min))))
    buf))

(defun memo-ui--refresh-record (&optional buffer real-path org-id)
  "Refresh record view for ORG-ID in REAL-PATH."
  (let* ((resp (memo-api-record real-path org-id))
         (args (list :realPath real-path :orgId org-id))
         (buf (or buffer (if (derived-mode-p 'memo-ui-record-mode)
                             (current-buffer)
                           (get-buffer-create memo-ui-record-buffer)))))
    (memo-ui--render-record resp args buf)
    resp))

(defun memo-ui-record (real-path org-id)
  "Show Direct/Record/Subtree content for ORG-ID in REAL-PATH."
  (interactive
   (list (or (and (derived-mode-p 'org-mode) buffer-file-name)
             (read-file-name "Org file: "))
         (or (and (derived-mode-p 'org-mode) (org-entry-get nil "ID"))
             (read-string "Org ID: "))))
  (memo-ui--ensure-connected)
  (let ((buf (get-buffer-create memo-ui-record-buffer)))
    (memo-ui--refresh-record buf real-path org-id)
    (pop-to-buffer buf)
    (memo-ui--record-result)))

(defun memo-ui--record-result ()
  "Return last record response from the record buffer."
  (with-current-buffer memo-ui-record-buffer
    memo-ui--record-args))

(defun memo-ui-task-record ()
  "Show the Record content for the task at point in the tasks view."
  (interactive)
  (let* ((task (memo-ui--task-at-point))
         (node (and task (plist-get task :node)))
         (file (and task (plist-get task :file)))
         (id (and node (plist-get node :orgId))))
    (unless (and id file) (user-error "No task on this line"))
    (memo-ui-record (plist-get file :realPath) id)))

;;; Task focus view (D51, D11, R-TASK-07)

(define-derived-mode memo-ui-focus-mode special-mode "Memo-Focus"
  "Major mode for the task focus view.")

(define-key memo-ui-focus-mode-map (kbd "g") #'memo-ui-focus-refresh)
(define-key memo-ui-focus-mode-map (kbd "c") #'memo-ui-focus-complete)
(define-key memo-ui-focus-mode-map (kbd "s") #'memo-ui-focus-set-state)
(define-key memo-ui-focus-mode-map (kbd "a") #'memo-ui-focus-add-progress)
(define-key memo-ui-focus-mode-map (kbd "q") #'quit-window)

(defvar-local memo-ui--focus-org-id nil)

(defun memo-ui--insert-subtasks (resp parent-id depth)
  "Insert direct/descendant tasks of PARENT-ID from RESP at DEPTH."
  (dolist (task (append (plist-get resp :tasks) nil))
    (let* ((parent (plist-get task :parentTask))
           (parent-id-value (and parent (plist-get parent :orgId)))
           (node (plist-get task :node)))
      (when (equal parent-id-value parent-id)
        (insert (format "%s- %s %s (%s)\n"
                        (make-string (* 2 depth) ?\s)
                        (or (plist-get node :todoKeyword) "")
                        (or (plist-get node :title) "")
                        (or (plist-get node :orgId) "")))
        (memo-ui--insert-subtasks resp (plist-get node :orgId) (1+ depth))))))

(defun memo-ui--render-task-focus (task resp record timeline &optional buffer)
  "Render task focus data for TASK using RESP, RECORD and TIMELINE into BUFFER."
  (let* ((buf (or buffer (get-buffer-create memo-ui-focus-buffer)))
         (node (plist-get task :node))
         (file (plist-get task :file))
         (project (plist-get task :project))
         (org-id (plist-get node :orgId)))
    (with-current-buffer buf
      (unless (derived-mode-p 'memo-ui-focus-mode)
        (memo-ui-focus-mode))
      (setq memo-ui--focus-org-id org-id)
      (setq header-line-format
            (format "focus | %s | %s"
                    (memo-ui--coverage-text (plist-get resp :coverage))
                    (or (plist-get node :title) "")))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "%s [%s]%s%s\n"
                        (or (plist-get node :title) "")
                        (or (plist-get node :todoKeyword) "")
                        (let ((p (plist-get node :priority)))
                          (if (and p (not (string-empty-p p)))
                              (format " [#%s]" p) ""))
                        (let ((tags (mapconcat #'identity (append (plist-get node :tags) nil) ":")))
                          (if (string-empty-p tags) "" (format " :%s:" tags)))))
        (insert (format "ID: %s  File: %s\n" (or org-id "") (or (plist-get file :realPath) "")))
        (when project
          (insert (format "Project: %s (%s)\n"
                          (or (plist-get project :title) "")
                          (or (plist-get project :orgId) ""))))
        (let ((planning (plist-get node :planning)))
          (when (listp planning)
            (let ((sched (memo-api-planning-date planning :scheduled))
                  (deadline (memo-api-planning-date planning :deadline))
                  (closed (memo-api-planning-date planning :closed)))
              (when (or sched deadline closed)
                (insert "Planning:")
                (when sched (insert (format " SCHEDULED=%s" sched)))
                (when deadline (insert (format " DEADLINE=%s" deadline)))
                (when closed (insert (format " CLOSED=%s" closed)))
                (insert "\n")))))
        (let ((props (append (plist-get node :properties) nil)))
          (when props
            (insert "Properties: "
                    (mapconcat (lambda (p)
                                 (format "%s=%s" (plist-get p :key) (plist-get p :value)))
                               props " ")
                    "\n")))
        (insert "\n--- Record ---\n")
        (if record
            (dolist (frag (append (plist-get record :record) nil))
              (insert (or (plist-get frag :text) ""))
              (unless (bolp) (insert "\n")))
          (insert "(record unavailable)\n"))
        (insert "\n--- Subtasks ---\n")
        (let ((start (point)))
          (memo-ui--insert-subtasks resp org-id 0)
          (when (= start (point))
            (insert "(none)\n")))
        (insert "\n--- Timeline ---\n")
        (let ((entries (if timeline (append (plist-get timeline :entries) nil) nil)))
          (if (null entries)
              (insert "(no entries)\n")
            (dolist (entry entries)
              (pcase-let* ((`(,line ,tf ,title) (memo-ui--timeline-line entry))
                           (start (point)))
                (insert line "\n")
                (put-text-property start (point) 'memo-ui-file tf)
                (put-text-property start (point) 'memo-ui-title title)))))
        (goto-char (point-min))))
    buf))

(defun memo-ui--refresh-task-focus (&optional buffer org-id)
  "Refresh task focus view in BUFFER for ORG-ID. Returns parsed data plist."
  (let* ((buf (or buffer (current-buffer)))
         (id (or org-id (with-current-buffer buf memo-ui--focus-org-id))))
    (let* ((resp (memo-api-tasks))
           (task (memo-api-find-task resp id)))
      (unless task (user-error "Task %s not found" id))
      (let* ((file (plist-get task :file))
             (real (plist-get file :realPath))
             (record (condition-case nil (memo-api-record real id) (error nil)))
             (timeline (condition-case nil
                           (memo-api-timeline (list :taskOrgId id))
                         (error nil))))
        (memo-ui--render-task-focus task resp record timeline buf)
        (list :task task :tasks resp :record record :timeline timeline)))))

(defun memo-ui-focus-refresh ()
  "Refresh the current task focus buffer."
  (interactive)
  (memo-ui--refresh-task-focus (current-buffer) memo-ui--focus-org-id))

(defun memo-ui-task-focus (&optional org-id)
  "Open the task focus view for ORG-ID or the task at point."
  (interactive
   (list (or (and (derived-mode-p 'memo-ui-tasks-mode)
                  (plist-get (plist-get (memo-ui--task-at-point) :node) :orgId))
             (read-string "Task Org ID: "))))
  (when (and (or (null org-id) (string-empty-p org-id))
             (derived-mode-p 'memo-ui-tasks-mode))
    (setq org-id (plist-get (plist-get (memo-ui--task-at-point) :node) :orgId)))
  (unless (and org-id (not (string-empty-p org-id)))
    (user-error "Task Org ID is required"))
  (memo-ui--ensure-connected)
  (let ((buf (get-buffer-create memo-ui-focus-buffer)))
    (with-current-buffer buf
      (setq memo-ui--focus-org-id org-id)
      (unless (derived-mode-p 'memo-ui-focus-mode)
        (memo-ui-focus-mode)))
    (memo-ui--refresh-task-focus buf org-id)
    (pop-to-buffer buf)))

(defun memo-ui--focus-task-and-file ()
  "Return (TASK . FILE) for the current focus task."
  (let* ((id memo-ui--focus-org-id)
         (resp (memo-api-tasks))
         (task (memo-api-find-task resp id)))
    (unless task (user-error "Task %s not found" id))
    (cons task (plist-get task :file))))

(defun memo-ui--focus-bind (operation &optional params)
  "Build a Saved bind for OPERATION in the current focus task."
  (pcase-let* ((`(,task . ,file) (memo-ui--focus-task-and-file))
               (node (plist-get task :node))
               (id (plist-get node :orgId))
               (state (plist-get node :todoKeyword)))
    (append
     (list :operation operation
           :target (list :kind "node" :orgId id)
           :realPath (plist-get file :realPath)
           :accessPath (plist-get file :accessPath)
           :readMode "saved"
           :savedHash (plist-get file :contentHash)
           :preconditions (list :expectedState state))
     (when params (list :params params)))))

(defun memo-ui-focus-complete ()
  "Complete the focused task from the focus view."
  (interactive)
  (let* ((task (plist-get (memo-ui--focus-task-and-file) 0))
         (node (plist-get task :node))
         (state (plist-get node :todoKeyword)))
    (unless (equal (downcase (string-trim (or (plist-get node :kind) ""))) "task")
      (user-error "Not a formal task"))
    (unless (equal state "DONE")
      (let ((res (memo-modify-send-bind (memo-ui--focus-bind "task.complete"))))
        (memo-ui--refresh-task-focus (current-buffer) memo-ui--focus-org-id)
        res))))

(defun memo-ui-focus-set-state (state)
  "Set focused task STATE from the focus view."
  (interactive (list (completing-read "New state: "
                                      '("TODO" "DOING" "WAITING" "DONE" "CANCELLED")
                                      nil t)))
  (let ((res (memo-modify-send-bind (memo-ui--focus-bind "task.set-state" (list :state state)))))
    (memo-ui--refresh-task-focus (current-buffer) memo-ui--focus-org-id)
    res))

(defun memo-ui-focus-add-progress (title &optional body)
  "Add a worklog for the focused task."
  (interactive (list (read-string "Title: ")
                     (read-string "Body (optional): ")))
  (pcase-let* ((`(,task . ,file) (memo-ui--focus-task-and-file))
               (id (plist-get (plist-get task :node) :orgId))
               (log-file (read-file-name "Worklog file: " nil nil t
                                         (or memo-ui-default-worklog-file
                                             (plist-get file :realPath)))))
    (memo-org-add-progress-for-task id log-file title body)))

;;; Timeline view

(define-derived-mode memo-ui-timeline-mode special-mode "Memo-Timeline"
  "Major mode for the Memo timeline view."
  (setq truncate-lines t)
  (setq-local header-line-format nil))

(define-key memo-ui-timeline-mode-map (kbd "g") #'memo-ui-refresh)
(define-key memo-ui-timeline-mode-map (kbd "n") #'memo-ui-timeline-next-page)
(define-key memo-ui-timeline-mode-map (kbd "p") #'memo-ui-timeline-prev-page)
(define-key memo-ui-timeline-mode-map (kbd "RET") #'memo-ui-open-entry)
(define-key memo-ui-timeline-mode-map (kbd "q") #'quit-window)

(defun memo-ui--timeline-line (entry)
  "Return (LINE FILE TITLE) for a timeline ENTRY."
  (let* ((kind (plist-get entry :kind))
         (date (or (memo-api-format-date (plist-get entry :date)) "date-unknown")))
    (if (equal kind "worklog")
        (let* ((wl (plist-get entry :worklog))
               (node (plist-get wl :node))
               (owner (plist-get wl :ownerRef))
               (owner-title (if owner (or (plist-get owner :title)
                                          (plist-get wl :ownerOrgId) "")
                              (or (plist-get wl :ownerOrgId) "")))
               (file (plist-get (plist-get wl :file) :realPath))
               (title (plist-get node :title)))
          (list (format "%s  [worklog] %s  (owner: %s)  %s"
                        date title owner-title (or (plist-get node :orgId) ""))
                file title))
      (let* ((ce (plist-get entry :completion))
             (node (plist-get ce :node))
             (file (plist-get (plist-get ce :file) :realPath))
             (title (plist-get node :title)))
        (list (format "%s  [completion] %s (%s)%s"
                      date title (or (plist-get ce :taskOrgId) "")
                      (if (plist-get ce :synthetic) " [CLOSED]" ""))
              file title)))))

(defun memo-ui--render-timeline (resp filter &optional buffer reset-page)
  "Render timeline RESP with FILTER into BUFFER."
  (let* ((buf (or buffer (get-buffer-create memo-ui-timeline-buffer)))
         (entries (append (plist-get resp :entries) nil)))
    (with-current-buffer buf
      (unless (derived-mode-p 'memo-ui-timeline-mode)
        (memo-ui-timeline-mode))
      (setq memo-ui--timeline-filter filter
            memo-ui--timeline-resp resp)
      (when reset-page
        (setq memo-ui--timeline-page 1))
      (let* ((page-size (max 1 memo-ui-timeline-page-size))
             (total (length entries))
             (pages (max 1 (ceiling total page-size)))
             (page (min (max 1 memo-ui--timeline-page) pages)))
        (setq memo-ui--timeline-page page
              header-line-format
              (format "%s | page %d/%d"
                      (memo-ui--filter-summary filter) page pages))
        (let ((slice (cl-subseq entries
                                (* (1- page) page-size)
                                (min total (* page page-size)))))
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert (format "Coverage: %s\n" (memo-ui--coverage-text (plist-get resp :coverage))))
            (dolist (entry slice)
              (pcase-let* ((`(,line ,file ,title) (memo-ui--timeline-line entry))
                           (start (point)))
                (insert line "\n")
                (put-text-property start (point) 'memo-ui-file file)
                (put-text-property start (point) 'memo-ui-title title)
                (put-text-property start (point) 'memo-ui-entry entry)))
            (goto-char (point-min))))))
    buf))

(defun memo-ui--rerender-timeline-at-page (page)
  "Re-render stored timeline response at PAGE."
  (when memo-ui--timeline-resp
    (setq memo-ui--timeline-page page)
    (memo-ui--render-timeline memo-ui--timeline-resp memo-ui--timeline-filter
                              (current-buffer) nil)
    (goto-char (point-min))))

(defun memo-ui-timeline-next-page ()
  "Show the next page of timeline entries."
  (interactive)
  (when memo-ui--timeline-resp
    (let* ((total (length (append (plist-get memo-ui--timeline-resp :entries) nil)))
           (pages (max 1 (ceiling total (max 1 memo-ui-timeline-page-size)))))
      (if (< memo-ui--timeline-page pages)
          (memo-ui--rerender-timeline-at-page (1+ memo-ui--timeline-page))
        (message "Memo: last page")))))

(defun memo-ui-timeline-prev-page ()
  "Show the previous page of timeline entries."
  (interactive)
  (when memo-ui--timeline-resp
    (if (> memo-ui--timeline-page 1)
        (memo-ui--rerender-timeline-at-page (1- memo-ui--timeline-page))
      (message "Memo: first page"))))

(defun memo-ui--refresh-timeline (&optional buffer filter)
  "Refresh timeline FILTER into BUFFER."
  (let* ((resp (memo-api-timeline filter))
         (buf (or buffer (if (derived-mode-p 'memo-ui-timeline-mode)
                             (current-buffer)
                           (get-buffer-create memo-ui-timeline-buffer)))))
    (memo-ui--render-timeline resp filter buf t)
    resp))

(defun memo-ui-timeline (&optional filter)
  "Open the Memo timeline view with optional FILTER plist."
  (interactive)
  (memo-ui--ensure-connected)
  (let ((buf (get-buffer-create memo-ui-timeline-buffer)))
    (memo-ui--refresh-timeline buf filter)
    (pop-to-buffer buf)))

(defun memo-ui-timeline-date (date)
  "Open the Memo timeline view filtered to DATE (YYYY-MM-DD)."
  (interactive "sDate (YYYY-MM-DD): ")
  (memo-ui-timeline (when (and date (not (string-empty-p date)))
                      (list :date date))))

(defun memo-ui--timeline-choices (field)
  "Return completion choices for timeline FIELD from the tasks query."
  (condition-case nil
      (let ((resp (memo-api-tasks)))
        (cond
         ((eq field 'project)
          (mapcar (lambda (p) (or (plist-get (plist-get p :node) :orgId) ""))
                  (append (plist-get resp :projects) nil)))
         ((eq field 'task)
          (mapcar (lambda (t) (or (plist-get (plist-get t :node) :orgId) ""))
                  (append (plist-get resp :tasks) nil)))))
    (error nil)))

(defun memo-ui-timeline-filter (filter)
  "Open the timeline with FILTER plist, prompting for each optional field."
  (interactive "xFilter (plist, e.g. (:date \"2026-12-20\")): ")
  (let* ((filter (if (listp filter) filter nil))
         (date (read-string "Date YYYY-MM-DD (empty=none): " (or (plist-get filter :date) "")))
         (from (read-string "From YYYY-MM-DD (empty=none): " (or (plist-get filter :from) "")))
         (to (read-string "To YYYY-MM-DD (empty=none): " (or (plist-get filter :to) "")))
         (project (completing-read "Project Org ID (empty=all): "
                                   (memo-ui--timeline-choices 'project) nil nil nil nil
                                   (or (plist-get filter :projectOrgId) "")))
         (task-id (completing-read "Task Org ID (empty=all): "
                                   (memo-ui--timeline-choices 'task) nil nil nil nil
                                   (or (plist-get filter :taskOrgId) "")))
         (tag (read-string "Tag (empty=none): " (or (plist-get filter :tag) "")))
         (new nil))
    (dolist (pair (list (cons :date date) (cons :from from) (cons :to to)
                        (cons :projectOrgId project) (cons :taskOrgId task-id)
                        (cons :tag tag)))
      (unless (string-empty-p (cdr pair))
        (setq new (plist-put new (car pair) (cdr pair)))))
    (memo-ui-timeline new)))

(defun memo-ui-timeline-clear-filter ()
  "Open the timeline with no filters."
  (interactive)
  (memo-ui-timeline nil))

;;; Coverage view

(define-derived-mode memo-ui-coverage-mode special-mode "Memo-Coverage"
  "Major mode for the Memo coverage view.")

(defun memo-ui--render-coverage (resp &optional buffer)
  "Render coverage response RESP into BUFFER."
  (let* ((buf (or buffer (get-buffer-create memo-ui-coverage-buffer)))
         (cov (plist-get resp :coverage))
         (issues (append (plist-get cov :incompleteSources) nil)))
    (with-current-buffer buf
      (unless (derived-mode-p 'memo-ui-coverage-mode)
        (memo-ui-coverage-mode))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "State: %s\n" (or (plist-get cov :state) "unknown")))
        (insert (format "Rebuilding: %s\n" (if (plist-get cov :rebuilding) "yes" "no")))
        (if issues
            (dolist (issue issues)
              (insert (format "- %s status=%s%s%s reason=%s\n"
                              (or (plist-get issue :realPath)
                                  (format "record:%s/%s"
                                          (or (plist-get issue :domain) "")
                                          (or (plist-get issue :recordId) "")))
                              (or (plist-get issue :status) "")
                              (if (plist-get issue :kind)
                                  (format " kind=%s" (plist-get issue :kind)) "")
                              ""
                              (or (plist-get issue :reason) ""))))
          (insert "No incomplete sources.\n")))
      (goto-char (point-min)))
    buf))

(defun memo-ui-coverage (&optional scope)
  "Open the index coverage view for optional SCOPE."
  (interactive)
  (memo-ui--ensure-connected)
  (let* ((resp (memo-api-coverage scope))
         (buf (get-buffer-create memo-ui-coverage-buffer)))
    (memo-ui--render-coverage resp buf)
    (pop-to-buffer buf)))

;;; Version diff view (D96)

(define-derived-mode memo-ui-diff-mode special-mode "Memo-Diff"
  "Major mode for on-demand version differences.")

(define-key memo-ui-diff-mode-map (kbd "g") #'memo-ui-refresh)
(define-key memo-ui-diff-mode-map (kbd "q") #'quit-window)

(defvar-local memo-ui--diff-args nil)

(defun memo-ui--render-diff (resp args &optional buffer)
  "Render diff response RESP and ARGS into BUFFER."
  (let ((buf (or buffer (get-buffer-create memo-ui-diff-buffer))))
    (with-current-buffer buf
      (unless (derived-mode-p 'memo-ui-diff-mode)
        (memo-ui-diff-mode))
      (setq memo-ui--diff-args args)
      (setq header-line-format
            (format "original=%s confirm=%s currentChanged=%s"
                    (if (plist-get resp :originalAvailable) "available" "unavailable")
                    (if (plist-get resp :confirmAvailable) "available" "unavailable")
                    (if (plist-get resp :currentChanged) "yes" "no")))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "RealPath: %s\nOriginal: %s\nConfirm: %s\n"
                        (or (plist-get args :realPath) "")
                        (or (plist-get args :originalHash) "")
                        (or (plist-get args :confirmHash) "")))
        (insert (format "Original available: %s\nConfirm available: %s\nCurrent changed: %s\n"
                        (if (plist-get resp :originalAvailable) "yes" "no")
                        (if (plist-get resp :confirmAvailable) "yes" "no")
                        (if (plist-get resp :currentChanged) "yes" "no")))
        (when-let* ((reason (plist-get resp :reason)))
          (insert (format "Reason: %s\n" reason)))
        (when-let* ((diff (plist-get resp :diff)))
          (unless (string-empty-p diff)
            (insert "\n--- diff ---\n")
            (insert diff)))
        (when-let* ((content (plist-get resp :confirmContent)))
          (unless (string-empty-p content)
            (insert "\n--- confirm content ---\n")
            (insert content)))
        (goto-char (point-min))))
    buf))

(defun memo-ui-diff (real-path original-hash confirm-hash)
  "Show the difference between ORIGINAL-HASH and CONFIRM-HASH (D96)."
  (interactive (list (read-file-name "Real path: ")
                     (read-string "Original hash: ")
                     (read-string "Confirm hash: ")))
  (memo-ui--ensure-connected)
  (let* ((resp (memo-api-diff real-path original-hash confirm-hash))
         (args (list :realPath real-path :originalHash original-hash :confirmHash confirm-hash))
         (buf (get-buffer-create memo-ui-diff-buffer)))
    (memo-ui--render-diff resp args buf)
    (pop-to-buffer buf)
    resp))

;;; Search view

(define-derived-mode memo-ui-search-mode special-mode "Memo-Search"
  "Major mode for Memo Saved search results.")

(define-key memo-ui-search-mode-map (kbd "g") #'memo-ui-refresh)
(define-key memo-ui-search-mode-map (kbd "RET") #'memo-ui-open-entry)
(define-key memo-ui-search-mode-map (kbd "q") #'quit-window)

(defvar-local memo-ui--search-params nil)

(defun memo-ui--render-search (resp params &optional buffer)
  "Render search response RESP and PARAMS into BUFFER."
  (let* ((buf (or buffer (get-buffer-create memo-ui-search-buffer)))
         (items (append (plist-get resp :items) nil)))
    (with-current-buffer buf
      (unless (derived-mode-p 'memo-ui-search-mode)
        (memo-ui-search-mode))
      (setq memo-ui--search-params params)
      (setq header-line-format
            (format "%s | %s"
                    (memo-ui--coverage-text (plist-get resp :coverage))
                    (memo-ui--filter-summary params)))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (if (null items)
            (insert "No matches.\n")
          (dolist (it items)
            (let* ((node (plist-get it :node))
                   (file (plist-get it :file))
                   (title (or (plist-get node :title) ""))
                   (kind (or (plist-get node :kind) ""))
                   (org-id (or (plist-get node :orgId) ""))
                   (fields (mapconcat #'identity (append (plist-get it :matchedFields) nil) ","))
                   (snippet (or (plist-get it :snippet) ""))
                   (start (point)))
              (insert (format "%s [%s] (%s) {%s}\n    %s\n"
                              title kind org-id fields snippet))
              (put-text-property start (point) 'memo-ui-file (plist-get file :realPath))
              (put-text-property start (point) 'memo-ui-title title)
              (put-text-property start (point) 'memo-ui-entry it))))
        (goto-char (point-min))))
    buf))

(defun memo-ui--refresh-search (&optional buffer query kind tag limit)
  "Run search QUERY and render into BUFFER."
  (let* ((resp (memo-api-search query kind tag limit))
         (params (list :query query))
         (buf (or buffer (if (derived-mode-p 'memo-ui-search-mode)
                             (current-buffer)
                           (get-buffer-create memo-ui-search-buffer)))))
    (when (and kind (not (string-empty-p kind))) (setq params (plist-put params :kind kind)))
    (when (and tag (not (string-empty-p tag))) (setq params (plist-put params :tag tag)))
    (when (and limit (> limit 0)) (setq params (plist-put params :limit limit)))
    (memo-ui--render-search resp params buf)
    resp))

(defun memo-ui-search (query &optional kind tag limit)
  "Search Saved nodes for QUERY and open the results view."
  (interactive "sSearch query: ")
  (memo-ui--ensure-connected)
  (let ((buf (get-buffer-create memo-ui-search-buffer)))
    (memo-ui--refresh-search buf query kind tag limit)
    (pop-to-buffer buf)))

;;; Diagnostics view

(define-derived-mode memo-ui-diagnostics-mode special-mode "Memo-Diagnostics"
  "Major mode for Memo task/project diagnostics.")

(define-key memo-ui-diagnostics-mode-map (kbd "g") #'memo-ui-refresh)
(define-key memo-ui-diagnostics-mode-map (kbd "RET") #'memo-ui-open-entry)
(define-key memo-ui-diagnostics-mode-map (kbd "q") #'quit-window)

(defun memo-ui--render-diagnostics (resp &optional buffer)
  "Render diagnostics from tasks response RESP into BUFFER."
  (let* ((buf (or buffer (get-buffer-create memo-ui-diagnostics-buffer)))
         (diags (append (plist-get resp :diagnostics) nil)))
    (with-current-buffer buf
      (unless (derived-mode-p 'memo-ui-diagnostics-mode)
        (memo-ui-diagnostics-mode))
      (setq header-line-format
            (format "%s | diagnostics: %d"
                    (memo-ui--coverage-text (plist-get resp :coverage))
                    (length diags)))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (if (null diags)
            (insert "No diagnostics.\n")
          (dolist (d diags)
            (let ((start (point)))
              (insert (format "%s  %s  node=%s  %s\n"
                              (or (plist-get d :code) "")
                              (or (plist-get d :message) "")
                              (or (plist-get d :orgId) "")
                              (or (plist-get d :realPath) "")))
              (put-text-property start (point) 'memo-ui-file (plist-get d :realPath))
              (put-text-property start (point) 'memo-ui-title nil)
              (put-text-property start (point) 'memo-ui-orgid (plist-get d :orgId))
              (put-text-property start (point) 'memo-ui-entry d))))
        (goto-char (point-min))))
    buf))

(defun memo-ui--refresh-diagnostics (&optional buffer)
  "Refresh diagnostics view in BUFFER."
  (let* ((resp (memo-api-tasks))
         (buf (or buffer (if (derived-mode-p 'memo-ui-diagnostics-mode)
                             (current-buffer)
                           (get-buffer-create memo-ui-diagnostics-buffer)))))
    (memo-ui--render-diagnostics resp buf)
    resp))

(defun memo-ui-diagnostics ()
  "Open the Memo diagnostics view."
  (interactive)
  (memo-ui--ensure-connected)
  (let ((buf (get-buffer-create memo-ui-diagnostics-buffer)))
    (memo-ui--refresh-diagnostics buf)
    (pop-to-buffer buf)))

;;; Projects view

(define-derived-mode memo-ui-projects-mode special-mode "Memo-Projects"
  "Major mode for the Memo project tree view.")

(define-key memo-ui-projects-mode-map (kbd "g") #'memo-ui-refresh)
(define-key memo-ui-projects-mode-map (kbd "RET") #'memo-ui-open-entry)
(define-key memo-ui-projects-mode-map (kbd "q") #'quit-window)

(defun memo-ui--insert-task-tree (task-tree depth)
  "Insert TASK-TREE at DEPTH into current buffer."
  (if (null task-tree)
      nil
    (let* ((task (plist-get task-tree :task))
           (node (plist-get task :node))
           (file (plist-get task :file))
           (indent (make-string (* 2 depth) ?\s))
           (start (point)))
      (insert (format "%s- %s %s (%s)\n"
                      indent
                      (or (plist-get node :todoKeyword) "")
                      (or (plist-get node :title) "")
                      (or (plist-get node :orgId) "")))
      (put-text-property start (point) 'memo-ui-file (plist-get file :realPath))
      (put-text-property start (point) 'memo-ui-title (plist-get node :title))
      (dolist (child (append (plist-get task-tree :children) nil))
        (memo-ui--insert-task-tree child (1+ depth))))))

(defun memo-ui--insert-project-tree (tree depth)
  "Insert project TREE at DEPTH."
  (if (null tree)
      nil
    (let* ((proj (plist-get tree :project))
           (node (plist-get proj :node))
           (file (plist-get proj :file))
           (indent (make-string (* 2 depth) ?\s))
           (start (point)))
      (insert (format "%sProject: %s (%s)\n"
                      indent
                      (or (plist-get node :title) "")
                      (or (plist-get node :orgId) "")))
      (put-text-property start (point) 'memo-ui-file (plist-get file :realPath))
      (put-text-property start (point) 'memo-ui-title (plist-get node :title))
      (dolist (task (append (plist-get tree :tasks) nil))
        (memo-ui--insert-task-tree task (1+ depth)))
      (dolist (sub (append (plist-get tree :subprojects) nil))
        (memo-ui--insert-project-tree sub (1+ depth))))))

(defun memo-ui--render-projects (resp &optional buffer)
  "Render projects response RESP into BUFFER."
  (let* ((buf (or buffer (get-buffer-create memo-ui-projects-buffer)))
         (trees (append (plist-get resp :projectTrees) nil)))
    (with-current-buffer buf
      (unless (derived-mode-p 'memo-ui-projects-mode)
        (memo-ui-projects-mode))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Coverage: %s\n" (memo-ui--coverage-text (plist-get resp :coverage))))
        (if (null trees)
            (insert "No formal projects.\n")
          (dolist (tree trees)
            (memo-ui--insert-project-tree tree 0)))
        (goto-char (point-min))))
    buf))

(defun memo-ui--refresh-projects (&optional buffer)
  "Refresh the projects view in BUFFER."
  (let* ((resp (memo-api-tasks))
         (buf (or buffer (if (derived-mode-p 'memo-ui-projects-mode)
                             (current-buffer)
                           (get-buffer-create memo-ui-projects-buffer)))))
    (memo-ui--render-projects resp buf)
    resp))

(defun memo-ui-projects ()
  "Open the Memo project tree view."
  (interactive)
  (memo-ui--ensure-connected)
  (let ((buf (get-buffer-create memo-ui-projects-buffer)))
    (memo-ui--refresh-projects buf)
    (pop-to-buffer buf)))

;;; Relations view

(define-derived-mode memo-ui-relations-mode special-mode "Memo-Relations"
  "Major mode for Memo semantic relations.")

(define-key memo-ui-relations-mode-map (kbd "g") #'memo-ui-refresh)
(define-key memo-ui-relations-mode-map (kbd "RET") #'memo-ui-open-entry)
(define-key memo-ui-relations-mode-map (kbd "q") #'quit-window)

(defvar-local memo-ui--relations-params nil)

(defun memo-ui--render-relations (resp params &optional buffer)
  "Render relations response RESP and PARAMS into BUFFER."
  (let* ((buf (or buffer (get-buffer-create memo-ui-relations-buffer)))
         (items (append (plist-get resp :items) nil)))
    (with-current-buffer buf
      (unless (derived-mode-p 'memo-ui-relations-mode)
        (memo-ui-relations-mode))
      (setq memo-ui--relations-params params)
      (setq header-line-format (memo-ui--filter-summary params))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Coverage: %s\n" (memo-ui--coverage-text (plist-get resp :coverage))))
        (if (null items)
            (insert "No semantic relations.\n")
          (dolist (it items)
            (let* ((dir (plist-get it :direction))
                   (rel (plist-get it :relation))
                   (source (plist-get it :source))
                   (target-id (or (plist-get it :targetOrgId) ""))
                   (target (plist-get it :target))
                   (status (or (plist-get it :targetStatus) ""))
                   (source-title (or (plist-get source :title) ""))
                   (source-id (or (plist-get source :orgId) ""))
                   (target-title (if target (or (plist-get target :title) "") ""))
                   (start (point))
                   (line
                    (if (equal dir "outgoing")
                        (format "outgoing  %s  %s (%s) -> %s%s [%s]\n"
                                rel source-title source-id
                                (if (not (string-empty-p target-title))
                                    target-title target-id)
                                (if (and (not (string-empty-p target-title))
                                         (not (string-empty-p target-id)))
                                    (format " (%s)" target-id) "")
                                status)
                      (format "incoming  %s  %s (%s) <- %s (%s) [%s]\n"
                              rel target-id
                              (if (not (string-empty-p target-title)) target-title "")
                              source-title source-id status))))
              (insert line)
              (put-text-property start (point) 'memo-ui-file (plist-get source :realPath))
              (put-text-property start (point) 'memo-ui-title source-title)
              (put-text-property start (point) 'memo-ui-entry it))))
        (goto-char (point-min))))
    buf))

(defun memo-ui--refresh-relations (&optional buffer org-id relation direction)
  "Refresh the relations view for ORG-ID."
  (let* ((resp (memo-api-relations org-id relation direction))
         (params (list :orgId org-id))
         (buf (or buffer (if (derived-mode-p 'memo-ui-relations-mode)
                             (current-buffer)
                           (get-buffer-create memo-ui-relations-buffer)))))
    (when (and relation (not (string-empty-p relation)))
      (setq params (plist-put params :relation relation)))
    (when (and direction (not (string-empty-p direction)))
      (setq params (plist-put params :direction direction)))
    (memo-ui--render-relations resp params buf)
    resp))

(defun memo-ui-relations (org-id &optional relation direction)
  "Open the semantic relations view for ORG-ID (D59–D66)."
  (interactive
   (list (or (and (derived-mode-p 'org-mode) (org-entry-get nil "ID"))
             (read-string "Org ID: "))
         (read-string "Relation (empty=all): ")
         (completing-read "Direction: " '("both" "incoming" "outgoing")
                          nil nil nil nil "both")))
  (memo-ui--ensure-connected)
  (let ((buf (get-buffer-create memo-ui-relations-buffer)))
    (memo-ui--refresh-relations buf org-id relation direction)
    (pop-to-buffer buf)))

(provide 'memo-ui)
;;; memo-ui.el ends here
