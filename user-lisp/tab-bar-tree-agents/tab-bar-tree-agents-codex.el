;;; tab-bar-tree-agents-codex.el --- Codex transcripts -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "32.1") (tab-bar-tree-agents "0.1"))
;; Keywords: tools
;; URL: https://github.com/rynffoll/emacs

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; The transcripts of Codex for `tab-bar-tree-agents'.
;;
;; Codex calls them rollouts:
;; ~/.codex/sessions/YYYY/MM/DD/rollout-*.jsonl.  They do not name the
;; process.  Thus the rollout of a session is the one in its directory
;; that began nearest to the start of the process.

;;; Code:

(require 'tab-bar-tree-agents)

(defvar tab-bar-tree-agents-codex--rollouts (make-hash-table :weakness 'key)
  "Hash table of sessions and their rollout files.")


;;; Rollouts

(defun tab-bar-tree-agents-codex--meta (file)
  "Return the first entry of rollout FILE as an alist, or nil."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file nil 0 65536)
    (ignore-errors
      (json-parse-buffer :object-type 'alist :array-type 'list
                         :null-object nil :false-object nil))))

(defun tab-bar-tree-agents-codex--day-files (time)
  "Return the rollout files of the day of TIME."
  (let ((directory (expand-file-name
                    (format-time-string "sessions/%Y/%m/%d" time)
                    (or (getenv "CODEX_HOME") "~/.codex"))))
    (when (file-directory-p directory)
      (directory-files directory t (rx bos "rollout-" (* nonl) ".jsonl" eos)))))

(defun tab-bar-tree-agents-codex--find-rollout (directory pid)
  "Return the rollout file of the CLI with PID in DIRECTORY, or nil."
  (when-let* ((start (alist-get 'start (process-attributes pid))))
    (let (found)
      (dolist (days '(-1 0 1))
        (dolist (file (tab-bar-tree-agents-codex--day-files
                       (time-add start (days-to-time days))))
          ;; Skip the files that only earlier processes wrote.
          (when (time-less-p start (file-attribute-modification-time
                                    (file-attributes file)))
            (let-alist (tab-bar-tree-agents-codex--meta file)
              (when-let* ((cwd .payload.cwd)
                          ((equal (file-name-as-directory cwd) directory))
                          (time (tab-bar-tree-agents--parse-time .timestamp)))
                (push (cons (abs (float-time (time-subtract start time))) file)
                      found))))))
      (cdar (sort found :key #'car)))))


;;; Transcripts

(cl-defmethod tab-bar-tree-agents-transcript-file ((_backend (eql 'codex))
                                                   session)
  "Return the rollout file of Codex SESSION, or nil."
  (when-let* ((pid (agents-session-pid session)))
    (with-memoization (gethash session tab-bar-tree-agents-codex--rollouts)
      (tab-bar-tree-agents-codex--find-rollout
       (agents-session-directory session) pid))))

(defun tab-bar-tree-agents-codex--tool-event (item time)
  "Return the event of completed ITEM at TIME, or nil if it is no tool call."
  (let-alist item
    (pcase-let ((`(,tool ,label)
                 (pcase .type
                   ("CommandExecution"
                    (list "Bash" (or (alist-get 'cmd (car-safe .parsed_cmd))
                                     (string-join (ensure-list .command) " "))))
                   ("FileChange"
                    (list "Edit" (mapconcat (lambda (change)
                                              (alist-get 'path change))
                                            .changes ", ")))
                   ((or "CustomToolCall" "FunctionCall")
                    (list (or .name "tool") (or .input .arguments))))))
      (when tool
        (list time
              (if (or (member .status '("failed" "error"))
                      (not (memq .exit_code '(nil 0))))
                  'error
                'done)
              tool
              (if (stringp label) (tab-bar-tree-agents--first-line label) ""))))))

(cl-defmethod tab-bar-tree-agents-parse-transcript ((_backend (eql 'codex))
                                                    file size)
  "Return the data of Codex rollout FILE of SIZE bytes."
  (let (model time prompt events)
    (dolist (entry (tab-bar-tree-agents--transcript-entries file size))
      (let-alist entry
        (setq time (or .timestamp time))
        (pcase .type
          ((or "turn_context" "token_usage_record")
           (setq model (or .payload.model model)))
          ("response_item"
           (when (and (equal .payload.type "message")
                      (equal .payload.role "user"))
             (dolist (part .payload.content)
               (let ((text (alist-get 'text part)))
                 (when (tab-bar-tree-agents--prompt-p text)
                   (setq prompt (tab-bar-tree-agents--first-line text))
                   (push (list time 'done "prompt" prompt) events))))))
          ("event_msg"
           (when-let* (((equal .payload.type "item_completed"))
                       (event (tab-bar-tree-agents-codex--tool-event
                               .payload.item time)))
             (push event events))))))
    (list :branch (let-alist (tab-bar-tree-agents-codex--meta file)
                    .payload.git.branch)
          :model model
          :time (tab-bar-tree-agents--parse-time time)
          :prompt prompt
          :events (tab-bar-tree-agents--latest-events events))))

(provide 'tab-bar-tree-agents-codex)
;;; tab-bar-tree-agents-codex.el ends here
