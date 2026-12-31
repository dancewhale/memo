;; -*- lexical-binding: t -*-
(add-to-list 'load-path (expand-file-name ".." (file-name-directory load-file-name)))
(require 'cl-lib)
(require 'org)
(require 'memo-rpc)
(require 'memo-api)
(require 'memo-modify)
(require 'memo-org)
(require 'memo-ui)
(require 'memo)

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

(let ((org-file (getenv "MEMO_TEST_ORG_FILE"))
      (log-file (getenv "MEMO_TEST_LOG_FILE")))
  (memo-rpc-connect)
  ;; Entry point wiring.
  (check (fboundp 'memo) "memo entry command available")
  (check (eq (lookup-key memo-command-map (kbd "t")) #'memo-ui-tasks)
         "memo command map tasks binding")
  (check (eq (lookup-key memo-command-map (kbd "s")) #'memo-ui-search)
         "memo command map search binding")
  (check (keymapp memo-mode-map) "memo mode map available")
  (check (eq (lookup-key memo-command-map (kbd "S")) #'memo-ui-sessions)
         "memo command map sessions binding")
  (check (eq (lookup-key memo-command-map (kbd "y")) #'memo-ui-sync)
         "memo command map sync binding")
  ;; Wait for initial index.
  (check (wait-until 8 (lambda ()
                         (condition-case nil
                             (equal (plist-get (plist-get (memo-api-tasks) :coverage) :state)
                                    "complete")
                           (error nil))))
         "tasks index complete")

  ;; Tasks view rendering and completion.
  (memo-ui-tasks)
  (with-current-buffer memo-ui-tasks-buffer
    (check (derived-mode-p 'memo-ui-tasks-mode) "tasks mode")
    (check (string-match-p "搜索服务" (buffer-string)) "task row rendered")
    (check (string-match-p "coverage: complete" header-line-format) "header coverage")
    (check (string-match-p "diagnostics: 1" header-line-format) "header diagnostics count")
    (check (string-match-p "2026-12-25" (buffer-string)) "tasks view shows deadline")
    (goto-char (point-min))
    (search-forward "搜索服务")
    (let ((res (memo-ui-complete-task)))
      (check (equal (plist-get res :category) "applied") "complete task result: %S" res)))
  (let ((content (with-temp-buffer (insert-file-contents org-file) (buffer-string))))
    (check (string-match-p "\\* DONE 搜索服务" content) "task completed in file"))
  ;; Refresh and verify the view now shows DONE after the save bridge updates.
  (check (wait-until 4 (lambda ()
                         (memo-ui--refresh-tasks memo-ui-tasks-buffer)
                         (with-current-buffer memo-ui-tasks-buffer
                           (string-match-p "DONE" (buffer-string)))))
         "tasks view refreshed DONE")
  ;; Tasks state filter: only DONE task shown while DOING task-3 is hidden.
  (memo-ui-tasks-apply-filter (list :state "DONE") memo-ui-tasks-buffer)
  (with-current-buffer memo-ui-tasks-buffer
    (check (string-match-p "搜索服务" (buffer-string)) "state filter keeps DONE task")
    (check (not (string-match-p "第三个任务" (buffer-string))) "state filter hides DOING task")
    (check (string-match-p "state=DONE" header-line-format) "tasks filter header"))
  (memo-ui-tasks-apply-filter nil memo-ui-tasks-buffer)
  (with-current-buffer memo-ui-tasks-buffer
    (check (string-match-p "第三个任务" (buffer-string)) "clear filter shows all tasks"))

  ;; State transition from tasks view: TODO -> DOING.
  (memo-ui--refresh-tasks memo-ui-tasks-buffer)
  (with-current-buffer memo-ui-tasks-buffer
    (goto-char (point-min))
    (search-forward "第五个任务")
    (let ((res (memo-ui-set-state "DOING")))
      (check (equal (plist-get res :category) "applied") "set-state applied: %S" res)))
  (let ((content (with-temp-buffer (insert-file-contents org-file) (buffer-string))))
    (check (string-match-p "\\* DOING 第五个任务" content) "fifth task state written"))
  (check (wait-until 4 (lambda ()
                         (let ((resp (memo-api-tasks)))
                           (cl-some (lambda (task)
                                      (and (equal (plist-get (plist-get task :node) :orgId) "task-5")
                                           (equal (plist-get (plist-get task :node) :todoKeyword) "DOING")))
                                    (append (plist-get resp :tasks) nil)))))
         "index reflects new task state")

  ;; Add progress for a task from the tasks view (target association).
  ;; Backdated worklog is classified by OCCURRED date.
  (let ((bid (memo-org-add-progress-for-task "task-5" org-file "补记进度" "补记内容" "2026-12-20")))
    (check (and (stringp bid) (> (length bid) 0)) "backdated worklog created")
    (check (wait-until 5 (lambda ()
                           (let ((resp (memo-api-timeline (list :date "2026-12-20"))))
                             (cl-some (lambda (e)
                                        (let ((wl (plist-get e :worklog)))
                                          (and wl (equal (plist-get (plist-get wl :node) :title) "补记进度"))))
                                      (append (plist-get resp :entries) nil)))))
           "backdated worklog classified by occurred date"))
  (let ((wid (memo-org-add-progress-for-task "task-5" org-file "任务五进度" "针对任务五的进度")))
    (check (and (stringp wid) (> (length wid) 0)) "task progress worklog created")
    (let ((content (with-temp-buffer (insert-file-contents org-file) (buffer-string))))
      (check (string-match-p "\\* 任务五进度" content) "task progress heading written")
      (check (string-match-p ":TARGET_ID: task-5" content) "task progress target written"))
    (check (wait-until 5 (lambda ()
                           (let ((resp (memo-api-timeline nil)))
                             (cl-some (lambda (e)
                                        (let ((wl (plist-get e :worklog)))
                                          (and wl
                                               (equal (plist-get (plist-get wl :node) :title) "任务五进度")
                                               (equal (plist-get wl :ownerKind) "task")
                                               (equal (plist-get wl :ownerOrgId) "task-5"))))
                                      (append (plist-get resp :entries) nil)))))
           "task progress appears in timeline with task owner"))

  ;; Add a worklog entry via Emacs command and verify index/timeline update.
  (let (new-id)
    (with-current-buffer (find-file-noselect org-file t)
      (setq new-id (memo-org-add-worklog "task-1" "新进度" "进度正文内容")))
    (check (and (stringp new-id) (> (length new-id) 0)) "worklog new ID generated")
    (let ((content (with-temp-buffer (insert-file-contents org-file) (buffer-string))))
      (check (string-match-p "\\* 新进度" content) "worklog heading written")
      (check (string-match-p ":KIND: worklog" content) "worklog KIND written")
      (check (string-match-p ":TARGET_ID: task-1" content) "worklog target written")
      (check (string-match-p ":OCCURRED:" content) "worklog OCCURRED written"))
    (check (wait-until 5 (lambda ()
                           (let ((resp (memo-api-timeline nil)))
                             (cl-some (lambda (e)
                                        (let ((wl (plist-get e :worklog)))
                                          (and wl (equal (plist-get (plist-get wl :node) :title) "新进度"))))
                                      (append (plist-get resp :entries) nil)))))
           "new worklog appears in timeline index"))

  ;; Timeline view.
  (check (wait-until 4 (lambda ()
                         (condition-case nil
                             (progn (memo-ui-timeline)
                                    (with-current-buffer memo-ui-timeline-buffer
                                      (string-match-p "\\[worklog\\]" (buffer-string))))
                           (error nil))))
         "timeline view shows worklog")
  (with-current-buffer memo-ui-timeline-buffer
    (check (derived-mode-p 'memo-ui-timeline-mode) "timeline mode")
    (check (string-match-p "Coverage: coverage: complete" (buffer-string)) "timeline coverage line")
    ;; Jump from timeline worklog entry to source.
    (goto-char (point-min))
    (search-forward "[worklog]")
    (let* ((title (get-text-property (line-beginning-position) 'memo-ui-title))
           (line (buffer-substring (line-beginning-position) (line-end-position))))
      (check (stringp title) "timeline entry has title: %S" line)
      (call-interactively #'memo-ui-open-entry)
      (check (equal (buffer-file-name) org-file) "open-entry jumped to source org file")
      (check (string-match-p (regexp-quote title)
                             (buffer-substring (line-beginning-position) (line-end-position)))
             "jumped heading title")))
  ;; Timeline filters (project/task/tag/date) via RPC params D130.
  (let ((resp (memo-ui--refresh-timeline memo-ui-timeline-buffer
                                         (list :projectOrgId "proj-1"
                                               :taskOrgId "task-1"
                                               :tag "exp"
                                               :date "2026-12-20"))))
    (check (= (length (append (plist-get resp :entries) nil)) 1)
           "filtered timeline returns one worklog: %S" (plist-get resp :entries))
    (with-current-buffer memo-ui-timeline-buffer
      (check (string-match-p "projectOrgId=proj-1" header-line-format)
             "timeline filter header")
      (check (string-match-p "\\[worklog\\]" (buffer-string)) "filtered view renders worklog")))
  (let ((resp (memo-ui--refresh-timeline memo-ui-timeline-buffer
                                         (list :projectOrgId "no-such-project"))))
    (check (= (length (append (plist-get resp :entries) nil)) 0) "unknown project yields no entries")
    (with-current-buffer memo-ui-timeline-buffer
      (check (not (string-match-p "\\[worklog\\]" (buffer-string))) "filtered view hides worklog")))
  ;; Timeline pagination with a stubbed large response.
  (let* ((entry '(:kind "completion"
                  :date (:hasDate t :year 2026 :month 12 :day 20 :source "state-history")
                  :completion (:taskOrgId "t1" :synthetic nil
                               :node (:title "分页任务")
                               :file (:realPath "/tmp/f.org"))))
         (entries (vconcat (make-list 120 entry)))
         (buf (generate-new-buffer " *memo-tl-page*")))
    (unwind-protect
        (cl-letf (((symbol-function 'memo-api-timeline)
                   (lambda (&optional _filter)
                     (list :coverage (list :state "complete") :entries entries)))
                  (memo-ui-timeline-page-size 50))
          (memo-ui--refresh-timeline buf nil)
          (with-current-buffer buf
            (check (string-match-p "page 1/3" header-line-format) "timeline page 1/3")
            (check (= (how-many "\\[completion\\]") 50) "page 1 has 50 entries")
            (memo-ui-timeline-next-page)
            (check (string-match-p "page 2/3" header-line-format) "timeline page 2/3")
            (check (= (how-many "\\[completion\\]") 50) "page 2 has 50 entries")
            (memo-ui-timeline-next-page)
            (check (string-match-p "page 3/3" header-line-format) "timeline page 3/3")
            (check (= (how-many "\\[completion\\]") 20) "last page has 20 entries")
            (memo-ui-timeline-next-page)
            (check (string-match-p "page 3/3" header-line-format) "next stays on last page")
            (memo-ui-timeline-prev-page)
            (check (string-match-p "page 2/3" header-line-format) "previous goes to 2/3")))
      (kill-buffer buf)))
  ;; Coverage detail view.
  (memo-ui-coverage)
  (with-current-buffer memo-ui-coverage-buffer
    (check (derived-mode-p 'memo-ui-coverage-mode) "coverage mode")
    (check (string-match-p "State: complete" (buffer-string)) "coverage view state")
    (check (string-match-p "No incomplete sources" (buffer-string)) "coverage view no issues"))

  ;; Relation add on an open Org heading.
  (with-current-buffer (find-file-noselect org-file)
    (goto-char (point-min))
    (search-forward "实验日志")
    (let ((res (memo-org-add-relation "memo-material-for" "q-001" "问题一")))
      (check (equal (plist-get res :category) "applied") "relation add applied: %S" res)))
  (let ((content (with-temp-buffer (insert-file-contents org-file) (buffer-string))))
    (check (string-match-p "\\[\\[memo-material-for:id:q-001\\]\\[问题一\\]\\]" content)
           "relation link written"))

  ;; Semantic relations view: incoming for question, outgoing from worklog.
  (memo-ui-relations "q-001" nil "incoming")
  (with-current-buffer memo-ui-relations-buffer
    (check (derived-mode-p 'memo-ui-relations-mode) "relations mode")
    (check (string-match-p "incoming  memo-material-for  q-001" (buffer-string))
           "incoming relation rendered")
    (check (string-match-p "实验日志" (buffer-string)) "incoming source title")
    (check (string-match-p "orgId=q-001" header-line-format) "relations header")
    (goto-char (point-min))
    (search-forward "incoming")
    (call-interactively #'memo-ui-open-entry)
    (check (equal (buffer-file-name) org-file) "relations jump to source"))
  (let ((resp (memo-ui--refresh-relations memo-ui-relations-buffer
                                          "log-1" "memo-material-for" "outgoing")))
    (check (= (length (append (plist-get resp :items) nil)) 1)
           "outgoing filtered relation count")
    (with-current-buffer memo-ui-relations-buffer
      (check (string-match-p "outgoing  memo-material-for" (buffer-string))
             "outgoing relation rendered")
      (check (string-match-p "问题一 (q-001) \\[ok\\]" (buffer-string))
             "resolved target title and status")))

  ;; Promote an existing-ID task candidate via Emacs command.
  (with-current-buffer (find-file-noselect org-file t)
    (goto-char (point-min))
    (search-forward "候选任务")
    (let ((res (memo-org-promote-node)))
      (check (equal (plist-get res :category) "applied") "promote candidate applied: %S" res)))
  (let ((content (with-temp-buffer (insert-file-contents org-file) (buffer-string))))
    (check (string-match-p ":KIND: task" content) "candidate KIND written")
    (check (string-match-p "\* TODO 候选任务" content) "candidate TODO state preserved"))
  (check (wait-until 4 (lambda ()
                         (let ((resp (memo-api-tasks)))
                           (cl-some (lambda (task)
                                      (equal (plist-get (plist-get task :node) :orgId) "cand-1"))
                                    (append (plist-get resp :tasks) nil)))))
         "promoted candidate appears as formal task in index")

  ;; Candidates view: cand-1 was promoted, project candidate remains; promote it from view.
  (memo-ui-candidates)
  (with-current-buffer memo-ui-candidates-buffer
    (check (derived-mode-p 'memo-ui-candidates-mode) "candidates mode")
    (check (not (string-match-p "候选任务" (buffer-string))) "promoted candidate no longer listed")
    (check (string-match-p "候选项目" (buffer-string)) "project candidate listed")
    (check (string-match-p "candidates: 2" header-line-format) "candidate count header")
    (goto-char (point-min))
    (search-forward "候选项目")
    (let ((res (memo-ui-promote-candidate)))
      (check (equal (plist-get res :category) "applied") "promote project candidate applied: %S" res)))
  (let ((content (with-temp-buffer (insert-file-contents org-file) (buffer-string))))
    (check (string-match-p ":ID: cand-proj-1\n:KIND: project" content)
           "project candidate KIND written"))
  (check (wait-until 4 (lambda ()
                         (let ((resp (memo-api-tasks)))
                           (cl-some (lambda (p)
                                      (equal (plist-get (plist-get p :node) :orgId) "cand-proj-1"))
                                    (append (plist-get resp :projects) nil)))))
         "promoted project candidate appears in project query")

  ;; Candidate without an ID is promoted by bounded NodeSeq with generated UUID.
  (memo-ui--refresh-candidates memo-ui-candidates-buffer)
  (with-current-buffer memo-ui-candidates-buffer
    (goto-char (point-min))
    (search-forward "无ID候选")
    (let ((res (memo-ui-promote-candidate)))
      (check (equal (plist-get res :category) "applied") "missing-id promote applied: %S" res)))
  (let ((content (with-temp-buffer (insert-file-contents org-file) (buffer-string))))
    (check (string-match-p "\\* TODO 无ID候选" content) "missing-id heading preserved")
    (check (string-match-p ":ID: [0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{12\\}" content)
           "missing-id generated UUID written")
    (check (string-match-p ":KIND: task" content) "missing-id KIND written")
    (check (string-match-p "无ID正文" content) "missing-id body preserved"))
  (check (wait-until 5 (lambda ()
                         (let ((resp (memo-api-tasks)))
                           (cl-some (lambda (task)
                                      (let ((node (plist-get task :node)))
                                        (and (equal (plist-get node :title) "无ID候选")
                                             (stringp (plist-get node :orgId))
                                             (> (length (plist-get node :orgId)) 0))))
                                    (append (plist-get resp :tasks) nil)))))
         "missing-id promoted candidate indexed with generated Org ID")

  ;; Convert a task to project in place.
  (with-current-buffer (find-file-noselect org-file t)
    (goto-char (point-min))
    (search-forward "第三个任务")
    (let ((res (memo-org-convert-to-project)))
      (check (equal (plist-get res :category) "applied") "convert to project applied: %S" res)))
  (let ((content (with-temp-buffer (insert-file-contents org-file) (buffer-string))))
    (check (string-match-p "\\* PROJ 第三个任务" content) "heading converted to PROJ")
    (check (string-match-p ":KIND: project" content) "KIND changed to project")
    (check (not (string-match-p ":NEXT:" content)) "NEXT cleared"))
  (check (wait-until 4 (lambda ()
                         (let ((resp (memo-api-tasks)))
                           (cl-some (lambda (p)
                                      (equal (plist-get (plist-get p :node) :orgId) "task-3"))
                                    (append (plist-get resp :projects) nil)))))
         "converted project appears in project query")

  ;; Tasks view convert shortcut for the fourth task.
  (memo-ui--refresh-tasks memo-ui-tasks-buffer)
  (with-current-buffer memo-ui-tasks-buffer
    (goto-char (point-min))
    (search-forward "第四个任务")
    (let ((res (memo-ui-convert-task-at-point)))
      (check (equal (plist-get res :category) "applied") "tasks view convert applied: %S" res)))
  (let ((content (with-temp-buffer (insert-file-contents org-file) (buffer-string))))
    (check (string-match-p "\\* PROJ 第四个任务" content) "fourth task converted in file"))
  (check (wait-until 4 (lambda ()
                         (let ((resp (memo-api-tasks)))
                           (cl-some (lambda (p)
                                      (equal (plist-get (plist-get p :node) :orgId) "task-4"))
                                    (append (plist-get resp :projects) nil)))))
         "fourth task appears in project query")

  ;; D96 diff view rendering and unavailable states.
  (cl-letf (((symbol-function 'memo-api-diff)
             (lambda (path orig confirm)
               (list :originalAvailable t :confirmAvailable t
                     :currentChanged t :currentHash "cur-hash"
                     :diff "-旧行\n+新行\n"
                     :confirmContent "新内容"))))
    (let ((resp (memo-ui-diff org-file "orig-hash" "confirm-hash")))
      (check (plist-get resp :currentChanged) "diff response current changed")
      (with-current-buffer memo-ui-diff-buffer
        (check (derived-mode-p 'memo-ui-diff-mode) "diff mode")
        (check (string-match-p "original=available confirm=available currentChanged=yes" header-line-format)
               "diff header")
        (check (string-match-p "-旧行" (buffer-string)) "diff removed line")
        (check (string-match-p "+新行" (buffer-string)) "diff added line")
        (check (string-match-p "new content\\|新内容" (buffer-string)) "diff confirm content"))))
  (cl-letf (((symbol-function 'memo-api-diff)
             (lambda (&rest _)
               (list :originalAvailable nil :confirmAvailable t
                     :currentChanged nil :reason "original-unavailable"
                     :confirmContent "当前内容"))))
    (memo-ui-diff org-file "missing-orig" "confirm")
    (with-current-buffer memo-ui-diff-buffer
      (check (string-match-p "original=unavailable confirm=available" header-line-format)
             "diff unavailable header")
      (check (string-match-p "Reason: original-unavailable" (buffer-string))
             "diff unavailable reason")
      (check (string-match-p "当前内容" (buffer-string)) "diff current content available")))

  ;; Saved search view finds body text and supports kind filter.
  (memo-ui-search "冲突正文")
  (with-current-buffer memo-ui-search-buffer
    (check (derived-mode-p 'memo-ui-search-mode) "search mode")
    (check (string-match-p "冲突任务" (buffer-string)) "search result title")
    (check (string-match-p "conflict-1" (buffer-string)) "search result org id")
    (check (string-match-p "body" (buffer-string)) "search matched body field")
    (check (string-match-p "query=冲突正文" header-line-format) "search header params")
    (goto-char (point-min))
    (call-interactively #'memo-ui-open-entry)
    (check (equal (buffer-file-name) org-file) "search jump to source"))
  (let ((resp (memo-ui--refresh-search memo-ui-search-buffer "冲突" "task" nil 10)))
    (check (>= (length (append (plist-get resp :items) nil)) 1) "search kind filter returns task")
    (with-current-buffer memo-ui-search-buffer
      (check (string-match-p "kind=task" header-line-format) "search kind header")))
  (let ((resp (memo-ui--refresh-search memo-ui-search-buffer "不存在的查询词" nil nil nil)))
    (check (= (length (append (plist-get resp :items) nil)) 0) "search empty result")
    (with-current-buffer memo-ui-search-buffer
      (check (string-match-p "No matches" (buffer-string)) "search no matches message")))

  ;; Diagnostics view shows kind/state conflict.
  (memo-ui-diagnostics)
  (with-current-buffer memo-ui-diagnostics-buffer
    (check (derived-mode-p 'memo-ui-diagnostics-mode) "diagnostics mode")
    (check (string-match-p "kind-state-conflict" (buffer-string)) "conflict diagnostic shown")
    (check (string-match-p "conflict-1" (buffer-string)) "diagnostic org id shown")
    (check (string-match-p "diagnostics: 1" header-line-format) "diagnostics header count"))

  ;; On-demand index sync RPC works from Emacs.
  (let ((resp (memo-ui-sync)))
    (check (plist-get resp :started) "on-demand index sync started"))

  ;; AI sessions list/detail and separate human conclusion.
  (memo-ui-sessions)
  (with-current-buffer memo-ui-sessions-buffer
    (check (derived-mode-p 'memo-ui-sessions-mode) "sessions list mode")
    (check (string-match-p "sess-ui" (buffer-string)) "session listed")
    (check (string-match-p "v2" (buffer-string)) "session version shown")
    (goto-char (point-min))
    (search-forward "sess-ui")
    (memo-ui-sessions-open))
  (with-current-buffer memo-ui-session-buffer
    (check (derived-mode-p 'memo-ui-session-mode) "session detail mode")
    (check (string-match-p "user-input" (buffer-string)) "session user input entry")
    (check (string-match-p "模型原始回复" (buffer-string)) "session raw reply entry")
    (check (string-match-p "material\\[1\\] abc123" (buffer-string)) "session material ref")
    (check (string-match-p "(none)" (buffer-string)) "session no conclusion initially")
    (memo-ui-session-save-conclusion "人工结论")
    (check (string-match-p "人工结论" (buffer-string)) "session conclusion rendered")
    (check (string-match-p "Conclusion (v1)" (buffer-string)) "session conclusion version"))

  ;; Outline view shows hierarchy.
  (memo-ui-outline)
  (with-current-buffer memo-ui-outline-buffer
    (check (derived-mode-p 'memo-ui-outline-mode) "outline mode")
    (check (string-match-p "项目一" (buffer-string)) "outline project rendered")
    (check (string-match-p "搜索服务" (buffer-string)) "outline task rendered")
    (check (string-match-p "top-level nodes" header-line-format) "outline header"))

  ;; Task focus view aggregates record, subtasks and timeline.
  (memo-ui--refresh-tasks memo-ui-tasks-buffer)
  (with-current-buffer memo-ui-tasks-buffer
    (goto-char (point-min))
    (search-forward "搜索服务")
    (memo-ui-task-focus))
  (with-current-buffer memo-ui-focus-buffer
    (check (derived-mode-p 'memo-ui-focus-mode) "focus mode")
    (check (string-match-p "搜索服务" (buffer-string)) "focus title")
    (check (string-match-p "--- Record ---" (buffer-string)) "focus record section")
    (check (string-match-p "正文" (buffer-string)) "focus record body")
    (check (string-match-p "--- Subtasks ---" (buffer-string)) "focus subtasks section")
    (check (string-match-p "--- Timeline ---" (buffer-string)) "focus timeline section")
    (check (string-match-p "实验日志" (buffer-string)) "focus timeline worklog")
    (check (string-match-p "focus |" header-line-format) "focus header")
    (check (string-match-p "DEADLINE=2026-12-25" (buffer-string)) "focus shows deadline")
    (check (string-match-p "SCHEDULED=2026-12-23" (buffer-string)) "focus shows scheduled")
    (check (string-match-p "Properties: ID=task-1" (buffer-string)) "focus shows properties"))

  ;; Record content view shows Record fragments.
  (memo-ui-record org-file "log-1")
  (with-current-buffer memo-ui-record-buffer
    (check (derived-mode-p 'memo-ui-record-mode) "record mode")
    (check (string-match-p "实验日志" (buffer-string)) "record title rendered")
    (check (string-match-p "日志正文" (buffer-string)) "record body rendered")
    (check (string-match-p "record for" header-line-format) "record header"))
  ;; From tasks view: show record for task-1.
  (memo-ui--refresh-tasks memo-ui-tasks-buffer)
  (with-current-buffer memo-ui-tasks-buffer
    (goto-char (point-min))
    (search-forward "搜索服务")
    (memo-ui-task-record))
  (with-current-buffer memo-ui-record-buffer
    (check (string-match-p "搜索服务" (buffer-string)) "task record title")
    (check (string-match-p "正文" (buffer-string)) "task record body"))

  ;; Project tree view shows nested converted project and tasks.
  (memo-ui-projects)
  (with-current-buffer memo-ui-projects-buffer
    (check (derived-mode-p 'memo-ui-projects-mode) "projects mode")
    (check (string-match-p "Project: 项目一" (buffer-string)) "root project rendered")
    (check (string-match-p "Project: 第三个任务" (buffer-string)) "converted subproject rendered")
    (check (string-match-p "- DONE 搜索服务" (buffer-string)) "task state rendered in tree"))

  ;; Local creation of a task and a project in the current Org file.
  (let (tid pid jid oldjid nid qid jgid)
    (with-current-buffer (find-file-noselect org-file t)
      (revert-buffer t t t)
      (setq tid (memo-org-add-task "第六个任务" "TODO"))
      (setq pid (memo-org-add-project "第二项目"))
      (setq jid (memo-org-add-journal "今天的日记 :life:" "日记正文内容"))
      (setq oldjid (memo-org-add-journal "补写的日记" "补写日记正文" "2026-12-21"))
      (setq nid (memo-org-add-note "知识笔记一" "笔记正文"))
      (setq qid (memo-org-add-question "长期问题一" "问题正文"))
      (setq jgid (memo-org-add-judgment "判断一" qid "判断正文")))
    (check (and (stringp tid) (> (length tid) 0)) "new task ID generated")
    (check (and (stringp pid) (> (length pid) 0)) "new project ID generated")
    (check (and (stringp jid) (> (length jid) 0)) "new journal ID generated")
    (let ((content (with-temp-buffer (insert-file-contents org-file) (buffer-string))))
      (check (string-match-p "\\* TODO 第六个任务" content) "new task heading written")
      (check (string-match-p "\\* PROJ 第二项目" content) "new project heading written")
      (check (string-match-p "\\* 今天的日记" content) "new journal heading written")
      (check (string-match-p ":KIND: journal" content) "journal KIND written")
      (check (string-match-p ":CREATED:" content) "journal CREATED written")
      (check (string-match-p ":DATE: <2026-12-21>" content) "journal DATE written for backdated entry")
      (check (string-match-p "\\* 补写的日记" content) "backdated journal heading written")
      (check (string-match-p "\\* 知识笔记一" content) "note heading written")
      (check (string-match-p ":KIND: note" content) "note KIND written")
      (check (string-match-p "\\* 长期问题一" content) "question heading written")
      (check (string-match-p ":KIND: question" content) "question KIND written")
      (check (string-match-p "问题正文" content) "question body written")
      (check (string-match-p "\\* 判断一" content) "judgment heading written")
      (check (string-match-p ":KIND: judgment" content) "judgment KIND written")
      (check (string-match-p "\\[\\[memo-judgment-for:id:" content) "judgment link written")
      (check (string-match-p (regexp-quote qid) content) "judgment link targets question"))
    (check (wait-until 5 (lambda ()
                           (let ((resp (memo-api-tasks)))
                             (and (cl-some (lambda (task)
                                             (equal (plist-get (plist-get task :node) :orgId) tid))
                                           (append (plist-get resp :tasks) nil))
                                  (cl-some (lambda (proj)
                                             (equal (plist-get (plist-get proj :node) :orgId) pid))
                                           (append (plist-get resp :projects) nil))))))
           "created task and project appear in index")
    (check (wait-until 5 (lambda ()
                           (let ((resp (memo-api-journals nil)))
                             (cl-some (lambda (it)
                                        (equal (plist-get (plist-get it :node) :orgId) jid))
                                      (append (plist-get resp :items) nil)))))
           "created journal appears in journal query")
    (check (wait-until 5 (lambda ()
                           (let ((resp (memo-api-journals (list :date "2026-12-21"))))
                             (cl-some (lambda (it)
                                        (and (equal (plist-get (plist-get it :node) :orgId) oldjid)
                                             (equal (plist-get (plist-get it :date) :source) "date")))
                                      (append (plist-get resp :items) nil)))))
           "backdated journal classified by DATE")
    (memo-ui-journals)
    (with-current-buffer memo-ui-journals-buffer
      (check (derived-mode-p 'memo-ui-journals-mode) "journals mode")
      (check (string-match-p "今天的日记" (buffer-string)) "journal title rendered")
      (check (string-match-p "life" (buffer-string)) "journal tag rendered"))
    (check (wait-until 5 (lambda ()
                           (let ((resp (memo-api-search "知识笔记一" "note" nil 10)))
                             (cl-some (lambda (it)
                                        (equal (plist-get (plist-get it :node) :orgId) nid))
                                      (append (plist-get resp :items) nil)))))
           "created note appears in search")
    (check (wait-until 5 (lambda ()
                           (let ((resp (memo-api-search "问题正文" "question" nil 10)))
                             (cl-some (lambda (it)
                                        (equal (plist-get (plist-get it :node) :orgId) qid))
                                      (append (plist-get resp :items) nil)))))
           "created question appears in search")
    (check (wait-until 5 (lambda ()
                           (let ((resp (memo-api-relations qid "memo-judgment-for" "incoming")))
                             (cl-some (lambda (it)
                                        (and (equal (plist-get (plist-get it :source) :orgId) jgid)
                                             (equal (plist-get it :targetStatus) "ok")))
                                      (append (plist-get resp :items) nil)))))
           "created judgment linked to question in relation query")
    (memo-ui-questions)
    (with-current-buffer memo-ui-nodes-buffer
      (check (derived-mode-p 'memo-ui-nodes-mode) "questions mode")
      (check (string-match-p "长期问题一" (buffer-string)) "question list contains new question")
      (check (string-match-p "kind=question" header-line-format) "question list header"))
    (memo-ui-notes)
    (with-current-buffer memo-ui-nodes-buffer
      (check (string-match-p "知识笔记一" (buffer-string)) "note list contains new note"))
    (memo-ui-judgments)
    (with-current-buffer memo-ui-nodes-buffer
      (check (string-match-p "判断一" (buffer-string)) "judgment list contains new judgment")))

  ;; Confirmation flow: accept sends a live confirm request with updated preconditions.
  (let ((calls nil)
        (responses (list
                    (list :category "needs-confirmation"
                          :reason "related-change"
                          :confirmation (list :operation "task.complete"
                                              :target (list :kind "node" :orgId "task-1")
                                              :reason "related-change"
                                              :comparable t
                                              :changes (vector (list :field "todoKeyword"
                                                                     :old "TODO" :new "WAITING"))
                                              :currentBasis (list :realPath org-file
                                                                  :readMode "live"
                                                                  :version 5
                                                                  :hash "hash-v5"
                                                                  :session (list :session "tok-1" :version 5))
                                              :currentContent "* WAITING 搜索服务\n"))
                    (list :category "applied" :persistence "buffer-only")))
        )
    (cl-letf (((symbol-function 'memo-api-modify)
               (lambda (bind)
                 (push bind calls)
                 (pop responses)))
              ((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
      (let* ((orig-bind (list :operation "task.complete"
                              :target (list :kind "node" :orgId "task-1")
                              :realPath org-file :accessPath org-file
                              :readMode "saved" :savedHash "hash-old"
                              :preconditions (list :expectedState "TODO")))
             (res (memo-modify-send-bind orig-bind)))
        (check (equal (plist-get res :category) "applied") "confirmed retry applied")
        (check (= (length calls) 2) "two modify calls")
        (let ((retry (car calls)))
          (check (equal (plist-get retry :readMode) "live") "retry readMode live")
          (check (equal (plist-get retry :confirm) t) "retry confirm flag")
          (check (equal (plist-get retry :basisHash) "hash-v5") "retry basis hash")
          (check (equal (plist-get (plist-get retry :session) :session) "tok-1") "retry session")
          (check (equal (plist-get (plist-get retry :preconditions) :expectedState) "WAITING")
                 "retry preconditions updated to current state")))))

  ;; Confirmation declined sends no retry request.
  (let ((calls 0))
    (cl-letf (((symbol-function 'memo-api-modify)
               (lambda (_bind)
                 (setq calls (1+ calls))
                 (list :category "needs-confirmation"
                       :confirmation (list :reason "original-unavailable"
                                           :comparable nil
                                           :currentBasis (list :readMode "live" :version 2 :hash "h")
                                           :currentContent "* WAITING T\n"))))
              ((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
      (let ((res (memo-modify-send-bind (list :operation "task.complete"
                                           :target (list :kind "node" :orgId "task-1")
                                           :realPath org-file
                                           :preconditions (list :expectedState "TODO")))))
        (check (equal (plist-get res :category) "needs-confirmation") "declined keeps confirmation")
        (check (= calls 1) "declined no retry"))))

  (princ "ALL PASS\n"))
