;;; memo-org.el --- Memo Org buffer commands and local editing -*- lexical-binding: t; -*-

;; Copyright (c) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Commands and helpers that execute inside Org buffers:
;; - read the current heading's Memo state and register Memo TODO keywords
;;   (D54);
;; - in-place heading operations through the Go modification pipeline:
;;   `memo-org-promote-node' (D50, D55), `memo-org-convert-to-project'
;;   (D54) and `memo-org-add-relation' (D131);
;; - local prototype creation of Org nodes in the current file: tasks,
;;   projects, journals, notes, questions, judgments, worklogs and task
;;   progress worklogs (D58, D65, D66, D136).
;;
;; View rendering, navigation and tasks-view commands remain in `memo-ui.el'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'org)
(require 'org-id)
(require 'memo-modify)
(require 'memo-eglot-adapter)

;;; Heading state and Org setup

(defun memo-org--heading-state ()
  "Return the current Org heading Memo TODO state, or empty string."
  (save-excursion
    (beginning-of-line)
    (when (looking-at "^\\*+\\s-+\\(TODO\\|DOING\\|WAITING\\|DONE\\|CANCELLED\\|PROJ\\)\\(?:\\s-\\|$\\)")
      (match-string 1))))

(defun memo-org-configure-todo-keywords ()
  "Register Memo Org TODO keywords including DOING/WAITING/CANCELLED/PROJ (D54)."
  (require 'org)
  (let ((required '("TODO" "DOING" "WAITING" "DONE" "CANCELLED" "PROJ"))
        (known (flatten-tree (bound-and-true-p org-todo-keywords))))
    (unless (cl-every (lambda (kw) (member kw known)) required)
      (setq org-todo-keywords
            '((sequence "TODO" "DOING" "WAITING" "|" "DONE" "CANCELLED" "PROJ"))))))

(memo-org-configure-todo-keywords)

;;; In-place heading operations

(defun memo-org--file-hash (file)
  "Return SHA-256 hex of FILE bytes."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (secure-hash 'sha256 (current-buffer))))

(defun memo-org-promote-node ()
  "Promote the current Org candidate heading to task or project (D50, D55).
Requires an existing stable Org ID; writing an ID for candidates without one
awaits the final Org ID format decision."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in an Org buffer"))
  (let* ((id (org-entry-get nil "ID"))
         (kind (or (org-entry-get nil "KIND") ""))
         (state (memo-org--heading-state))
         (file buffer-file-name))
    (unless (and id (not (string-empty-p id)))
      (user-error "Current heading has no Org ID"))
    (unless (string-empty-p kind)
      (user-error "Heading already has KIND %s" kind))
    (unless file
      (user-error "Buffer is not visiting a file"))
    (let ((want (cond
                 ((equal state "PROJ") "project")
                 ((member state '("TODO" "DOING" "WAITING" "DONE" "CANCELLED")) "task")
                 (t (user-error "Heading is not a task or project candidate")))))
      (let* ((bind (list :operation "node.promote"
                         :target (list :kind "node" :orgId id)
                         :realPath (file-truename file)
                         :accessPath file
                         :readMode "saved"
                         :savedHash (memo-org--file-hash file)
                         :params (list :kind want)
                         :preconditions (list :expectedState state))))
        (memo-modify-send-bind bind)))))

(defun memo-org-convert-to-project ()
  "Convert the current Org task heading to a project in place (D54).
Changes KIND task -> project and TODO state -> PROJ, and clears NEXT."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in an Org buffer"))
  (let* ((id (org-entry-get nil "ID"))
         (kind (or (org-entry-get nil "KIND") ""))
         (state (memo-org--heading-state))
         (file buffer-file-name))
    (unless (and id (not (string-empty-p id)))
      (user-error "Current heading has no Org ID"))
    (unless (equal (downcase (string-trim kind)) "task")
      (user-error "Current heading is not a formal task"))
    (unless (and (not (string-empty-p state)) (not (equal state "PROJ")))
      (user-error "Task has no TODO state"))
    (unless file
      (user-error "Buffer is not visiting a file"))
    (let ((bind (list :operation "task.convert-project"
                      :target (list :kind "node" :orgId id)
                      :realPath (file-truename file)
                      :accessPath file
                      :readMode "saved"
                      :savedHash (memo-org--file-hash file)
                      :preconditions (list :expectedState state))))
      (memo-modify-send-bind bind))))

(defun memo-org-add-relation (relation target-org-id &optional description)
  "Append a memo relation link at the current Org heading (D131).
RELATION is one of the registered memo relations; TARGET-ORG-ID is the target
stable Org ID; DESCRIPTION is optional."
  (interactive
   (list (completing-read "Relation: "
                          '("memo-material-for" "memo-supports"
                            "memo-counters" "memo-judgment-for")
                          nil t nil nil "memo-material-for")
         (read-string "Target Org ID: ")
         (read-string "Description (optional): ")))
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in an Org buffer"))
  (let* ((id (org-entry-get nil "ID"))
         (file buffer-file-name))
    (unless (and id (not (string-empty-p id)))
      (user-error "Current heading has no Org ID"))
    (unless file
      (user-error "Buffer is not visiting a file"))
    ;; D103: flush pending Eglot edits before a Live-related request.
    (when (and (fboundp 'memo-eglot-adapter-immediate-send)
               (fboundp 'eglot-managed-p)
               (eglot-managed-p))
      (memo-eglot-adapter-immediate-send (current-buffer)))
    (let* ((real (file-truename file))
           (hash (memo-org--file-hash file))
           (params (append (list :relation relation
                                 :targetOrgId target-org-id)
                           (when (and description (not (string-empty-p description)))
                             (list :description description))))
           (bind (list :operation "relation.add"
                       :target (list :kind "node" :orgId id)
                       :realPath real
                       :accessPath file
                       :readMode "saved"
                       :savedHash hash
                       :params params)))
      (memo-modify-send-bind bind))))

;;; Task/project creation

(defun memo-org--append-property-node (heading kind properties &optional body)
  "Append a new Org heading with generated ID, KIND and PROPERTIES.
Inserts optional BODY after the property drawer. Returns the generated Org ID."
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in an Org buffer"))
  (unless buffer-file-name
    (user-error "Buffer is not visiting a file"))
  (let ((id (memo-org--generate-org-id)))
    (save-excursion
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (insert (format "\n* %s\n" heading))
      (insert ":PROPERTIES:\n")
      (insert (format ":ID: %s\n" id))
      (insert (format ":KIND: %s\n" kind))
      (dolist (kv properties)
        (insert (format ":%s: %s\n" (car kv) (cdr kv))))
      (insert ":END:\n")
      (when (and (stringp body) (not (string-empty-p body)))
        (insert body "\n")))
    (save-buffer)
    id))

(defun memo-org-add-task (title &optional state)
  "Append a new formal task heading to the current Org file (prototype).
STATE defaults to TODO."
  (interactive (list (read-string "Task title: ")
                     (completing-read "State: " '("TODO" "DOING" "WAITING")
                                      nil t nil nil "TODO")))
  (unless (and (stringp title) (not (string-empty-p title)))
    (user-error "Title is required"))
  (setq state (or state "TODO"))
  (unless (member state '("TODO" "DOING" "WAITING" "DONE" "CANCELLED"))
    (user-error "Invalid task state: %s" state))
  (memo-org--append-property-node (format "%s %s" state title) "task" nil))

(defun memo-org-add-project (title)
  "Append a new formal project heading to the current Org file (prototype)."
  (interactive "sProject title: ")
  (unless (and (stringp title) (not (string-empty-p title)))
    (user-error "Title is required"))
  (memo-org--append-property-node (format "PROJ %s" title) "project" nil))

;;; Journal creation

(defun memo-org-add-journal (title &optional body date)
  "Append a new personal journal heading to the current Org file (prototype).
Uses generated Org ID, KIND journal, DATE (归属日, defaults to now) and
CREATED timestamp (D136)."
  (interactive (list (read-string "Journal title: ")
                     (read-string "Body (optional): ")
                     (read-string "Date (Org timestamp or YYYY-MM-DD, empty=now): ")))
  (unless (and (stringp title) (not (string-empty-p title)))
    (user-error "Title is required"))
  (let* ((ts (memo-org--org-timestamp-now))
         (day (memo-org--normalize-occurred date ts)))
    (memo-org--append-property-node
     title "journal"
     (list (cons "DATE" day) (cons "CREATED" ts))
     body)))

;;; Question, note and judgment creation

(defun memo-org-add-note (title &optional body)
  "Append a new Note heading to the current Org file (D58 prototype)."
  (interactive (list (read-string "Note title: ")
                     (read-string "Body (optional): ")))
  (unless (and (stringp title) (not (string-empty-p title)))
    (user-error "Title is required"))
  (memo-org--append-property-node
   title "note"
   (list (cons "CREATED" (memo-org--org-timestamp-now)))
   body))

(defun memo-org-add-question (title &optional body)
  "Append a new Question heading to the current Org file (prototype)."
  (interactive (list (read-string "Question title: ")
                     (read-string "Body (optional): ")))
  (unless (and (stringp title) (not (string-empty-p title)))
    (user-error "Title is required"))
  (memo-org--append-property-node
   title "question"
   (list (cons "CREATED" (memo-org--org-timestamp-now)))
   body))

(defun memo-org-add-judgment (title question-ids &optional body)
  "Append a Judgment heading with optional memo-judgment-for links (D65, D66).
QUESTION-IDS is a comma-separated string of Org IDs or a list of strings."
  (interactive (list (read-string "Judgment title: ")
                     (read-string "Question Org IDs (comma-separated, optional): ")
                     (read-string "Body (optional): ")))
  (unless (and (stringp title) (not (string-empty-p title)))
    (user-error "Title is required"))
  (let* ((ids (cond
               ((listp question-ids) question-ids)
               ((stringp question-ids)
                (cl-remove-if #'string-empty-p
                              (mapcar #'string-trim (split-string question-ids "," t))))
               (t nil)))
         (parts nil))
    (when (and (stringp body) (not (string-empty-p body)))
      (push body parts))
    (dolist (qid ids)
      (push (format "[[memo-judgment-for:id:%s]]" qid) parts))
    (memo-org--append-property-node
     title "judgment"
     (list (cons "CREATED" (memo-org--org-timestamp-now)))
     (mapconcat #'identity (nreverse parts) "\n"))))

;;; Worklog creation

(defun memo-org--org-timestamp-now ()
  "Return an Org inactive timestamp for the current time."
  (format-time-string "[%Y-%m-%d %a %H:%M]"))

(defun memo-org--generate-org-id ()
  "Generate a new Org ID not present in the current buffer."
  (require 'org-id)
  (catch 'found
    (dotimes (_ 10)
      (let ((id (if (fboundp 'org-id-new)
                    (org-id-new)
                  (format "memo-%s" (format-time-string "%Y%m%dT%H%M%S")))))
        (unless (save-excursion
                  (goto-char (point-min))
                  (re-search-forward (concat "^[ \t]*:ID:[ \t]+" (regexp-quote id) "[ \t]*$") nil t))
          (throw 'found id))))
    (format "memo-%s-%d" (format-time-string "%Y%m%dT%H%M%S") (random 1000000))))

(defun memo-org--normalize-occurred (occurred default)
  "Normalize OCCURRED timestamp string or return DEFAULT."
  (if (and (stringp occurred) (not (string-empty-p (string-trim occurred))))
      (let ((s (string-trim occurred)))
        (if (string-match-p "^[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}$" s)
            (format "<%s>" s)
          s))
    default))

(defun memo-org-add-worklog (target-org-id title &optional body occurred)
  "Append a new worklog heading at the end of the current Org buffer (prototype).
Uses candidate fields OCCURRED/CREATED/TARGET_ID and a generated Org ID; saves
the buffer after insertion. OCCURRED defaults to the current time."
  (interactive
   (list (read-string "Target Org ID (empty=unattributed): "
                      (or (and (derived-mode-p 'org-mode) (org-entry-get nil "ID")) ""))
         (read-string "Title: ")
         (read-string "Body (optional): ")
         (read-string "Occurred (Org timestamp or YYYY-MM-DD, empty=now): ")))
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in an Org buffer"))
  (unless buffer-file-name
    (user-error "Buffer is not visiting a file"))
  (unless (and (stringp title) (not (string-empty-p title)))
    (user-error "Title is required"))
  (let ((id (memo-org--generate-org-id))
        (ts (memo-org--org-timestamp-now))
        (occ (memo-org--normalize-occurred occurred (memo-org--org-timestamp-now))))
    (save-excursion
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (unless (bolp) (insert "\n"))
      (insert (format "\n* %s\n" title))
      (insert ":PROPERTIES:\n")
      (insert (format ":ID: %s\n" id))
      (insert ":KIND: worklog\n")
      (when (and (stringp target-org-id) (not (string-empty-p target-org-id)))
        (insert (format ":TARGET_ID: %s\n" target-org-id)))
      (insert (format ":CREATED: %s\n" ts))
      (insert (format ":OCCURRED: %s\n" occ))
      (insert ":END:\n")
      (when (and (stringp body) (not (string-empty-p body)))
        (insert body "\n")))
    (save-buffer)
    id))

(defun memo-org-add-progress-for-task (target-org-id file title &optional body occurred)
  "Add a worklog for TARGET-ORG-ID in FILE and return the new Org ID."
  (unless (and (stringp file) (not (string-empty-p file)))
    (user-error "Worklog file is required"))
  (let ((buf (find-file-noselect file t)))
    (with-current-buffer buf
      (unless (derived-mode-p 'org-mode)
        (org-mode))
      (memo-org-add-worklog target-org-id title body occurred))))

(provide 'memo-org)
;;; memo-org.el ends here
