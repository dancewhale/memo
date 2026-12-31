;;; memo.el --- Memo Emacs entry point -*- lexical-binding: t; -*-

;; Copyright (c) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Entry point loading Memo's Emacs modules (D34, D104, D118):
;; - memo-rpc: Memo RPC transport and connection lifecycle
;; - memo-api: Go backend business calls and response processing
;; - memo-eglot-adapter: centralized Eglot integration
;; - memo-modify: modification send and confirmation pipeline
;; - memo-org: Org buffer commands and local editing
;; - memo-ui: query/edit views and commands
;;
;; Enable `memo-mode' for the `C-c m' command prefix, or call `memo'
;; directly to open the tasks view.

;;; Code:

(defgroup memo nil
  "Memo personal information system integration."
  :group 'convenience)

(require 'memo-rpc)
(require 'memo-api)
(require 'memo-eglot-adapter)
(require 'memo-modify)
(require 'memo-org)
(require 'memo-ui)

(defvar memo-command-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "t") #'memo-ui-tasks)
    (define-key map (kbd "o") #'memo-ui-outline)
    (define-key map (kbd "f") #'memo-ui-task-focus)
    (define-key map (kbd "n") #'memo-ui-notes)
    (define-key map (kbd "Q") #'memo-ui-questions)
    (define-key map (kbd "J") #'memo-ui-judgments)
    (define-key map (kbd "c") #'memo-ui-candidates)
    (define-key map (kbd "p") #'memo-ui-projects)
    (define-key map (kbd "l") #'memo-ui-timeline)
    (define-key map (kbd "j") #'memo-ui-journals)
    (define-key map (kbd "s") #'memo-ui-search)
    (define-key map (kbd "d") #'memo-ui-diagnostics)
    (define-key map (kbd "b") #'memo-ui-coverage)
    (define-key map (kbd "r") #'memo-ui-relations)
    (define-key map (kbd "S") #'memo-ui-sessions)
    (define-key map (kbd "y") #'memo-ui-sync)
    (define-key map (kbd "R") #'memo-ui-rebuild)
    (define-key map (kbd "q") #'memo-rpc-disconnect)
    map)
  "Keymap for Memo commands, bound under `C-c m' by `memo-mode'.")

(defvar memo-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c m") 'memo-command-map)
    map)
  "Keymap for `memo-mode'.")

;;;###autoload
(define-minor-mode memo-mode
  "Global minor mode exposing Memo commands under `C-c m'."
  :global t
  :keymap memo-mode-map
  :group 'memo)

;;;###autoload
(defun memo ()
  "Open the Memo tasks view."
  (interactive)
  (memo-ui-tasks))

(defun memo-ensure-compatible ()
  "Run Memo module compatibility checks."
  (interactive)
  (memo-eglot-adapter-ensure-compatible)
  (memo-rpc-socket-path))

(provide 'memo)
;;; memo.el ends here
