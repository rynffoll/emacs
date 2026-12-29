;;; tab-bar-tree-agents-claude.el --- Claude Code transcripts -*- lexical-binding: t; -*-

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

;; The transcripts of Claude Code for `tab-bar-tree-agents'.
;;
;; A transcript is found through the CLI's pid:
;; ~/.claude/sessions/PID.json names the session, whose transcript is
;; ~/.claude/projects/*/SESSION.jsonl.  Both are internal files of
;; Claude Code.

;;; Code:

(require 'tab-bar-tree-agents)

(defvar tab-bar-tree-agents-claude--transcripts (make-hash-table :test #'equal)
  "Hash table of session ids and their transcript files.")


;;; Session files

(defconst tab-bar-tree-agents-claude--sessions-directory "~/.claude/sessions/"
  "Directory of the session files of Claude Code, PID.json.")

(defvar tab-bar-tree-agents-claude--sessions (make-hash-table)
  "Hash table of CLI pids and the (MTIME . DATA) of their session files.")

(defun tab-bar-tree-agents-claude--session-data (pid)
  "Return the session file of the CLI with PID as an alist, or nil."
  (let* ((file (expand-file-name (format "%d.json" pid)
                                 tab-bar-tree-agents-claude--sessions-directory))
         (mtime (file-attribute-modification-time (file-attributes file)))
         (cached (gethash pid tab-bar-tree-agents-claude--sessions)))
    (cond
     ((null mtime) nil)
     ((equal (car cached) mtime) (cdr cached))
     ;; Do not cache a failure: the file can be half written.
     ((when-let* ((data (ignore-errors
                          (with-temp-buffer
                            (insert-file-contents file)
                            (json-parse-buffer :object-type 'alist)))))
        (cdr (puthash pid (cons mtime data)
                      tab-bar-tree-agents-claude--sessions)))))))

(defun tab-bar-tree-agents-claude--background-session (title directory)
  "Return the data of the background session TITLE in DIRECTORY, or nil.
Return nil also if there are several."
  (let ((found (seq-filter
                (lambda (data)
                  (let-alist data
                    (and (equal .kind "bg")
                         (equal .name title)
                         (equal .cwd directory))))
                (mapcar (lambda (file)
                          (tab-bar-tree-agents-claude--session-data
                           (string-to-number (file-name-base file))))
                        (directory-files
                         tab-bar-tree-agents-claude--sessions-directory
                         nil (rx bos (+ digit) ".json" eos))))))
    (and (length= found 1) (car found))))

(defun tab-bar-tree-agents-claude--session-id (pid title)
  "Return the id of the session that the CLI with PID shows, or nil.
TITLE is the title of its terminal."
  (when-let* ((data (tab-bar-tree-agents-claude--session-data pid)))
    (alist-get
     'sessionId
     ;; A CLI can show a background session, which runs in another process.
     ;; Its own file does not tell which one: only the title does.
     (or (and title
              (not (equal title (alist-get 'name data)))
              (tab-bar-tree-agents-claude--background-session
               title (alist-get 'cwd data)))
         data))))


;;; Transcripts

(cl-defmethod tab-bar-tree-agents-transcript-file ((_backend (eql 'claude))
                                                   session)
  "Return the transcript file of Claude Code SESSION, or nil."
  (when-let* ((pid (agents-session-pid session))
              (id (tab-bar-tree-agents-claude--session-id
                   pid (agents-session-title session))))
    ;; A transcript does not move: the cache by id does not go stale.
    (with-memoization (gethash id tab-bar-tree-agents-claude--transcripts)
      ;; PERF: Stat the file in each project; "*/ID.jsonl" lists them all.
      (locate-file (concat id ".jsonl")
                   (file-expand-wildcards "~/.claude/projects/*")))))

(defun tab-bar-tree-agents-claude--tool-label (input cwd)
  "Return the label of a tool call with INPUT.
A file name in CWD is relative to CWD."
  (let ((file (alist-get 'file_path input)))
    (tab-bar-tree-agents--first-line
     (or (alist-get 'description input)
         (alist-get 'summary input)
         (alist-get 'question (car (alist-get 'questions input)))
         ;; Not `file-in-directory-p': truenames cost a stat per event.
         (and file (if (and cwd (string-prefix-p (file-name-as-directory cwd)
                                                 file))
                       (file-relative-name file cwd)
                     (abbreviate-file-name file)))
         (alist-get 'pattern input)
         (alist-get 'url input)
         (alist-get 'skill input)
         (alist-get 'query input)
         (alist-get 'command input)
         (seq-find #'stringp (mapcar #'cdr input))
         ""))))

(cl-defmethod tab-bar-tree-agents-parse-transcript ((_backend (eql 'claude))
                                                    file size)
  "Return the data of Claude Code transcript FILE of SIZE bytes.
The model has no \"claude-\" prefix."
  (let ((tools (make-hash-table :test #'equal))
        branch model time title custom-title prompt events)
    (dolist (entry (tab-bar-tree-agents--transcript-entries file size))
      (let-alist entry
        ;; isMeta marks injected text, e.g. reminders and peer messages.
        (unless (or .isSidechain (and .isMeta (equal .type "user")))
          (setq time (or .timestamp time))
          ;; Claude Code also writes "HEAD" outside a repository: no branch.
          (when (and .gitBranch (not (equal .gitBranch "HEAD")))
            (setq branch .gitBranch))
          (pcase .type
            ("ai-title" (setq title .aiTitle))
            ("custom-title" (setq custom-title .customTitle))
            ("user"
             (dolist (part (if (stringp .message.content)
                               `(((type . "text") (text . ,.message.content)))
                             .message.content))
               (let-alist part
                 (pcase .type
                   ("text"
                    (when (tab-bar-tree-agents--prompt-p .text)
                      (setq prompt (tab-bar-tree-agents--first-line .text))
                      (push (list time 'done "prompt" prompt) events)))
                   ("tool_result"
                    (when-let* ((.is_error)
                                (event (gethash .tool_use_id tools)))
                      (setf (nth 1 event) 'error)))))))
            ("assistant"
             (let ((cwd .cwd))
               (let-alist .message
                 (when (and .model (not (equal .model "<synthetic>")))
                   (when (and model (not (equal model .model)))
                     (push (list time 'model "model"
                                 (format "%s → %s" model .model))
                           events))
                   (setq model .model))
                 (dolist (part .content)
                   (let-alist part
                     (when (equal .type "tool_use")
                       (let ((event (list time 'done .name
                                          (tab-bar-tree-agents-claude--tool-label .input cwd))))
                         (puthash .id event tools)
                         (push event events))))))))))))
    (list :branch branch
          :model (and model (string-remove-prefix "claude-" model))
          :time (tab-bar-tree-agents--parse-time time)
          :title (or custom-title title) :prompt prompt
          :events (tab-bar-tree-agents--latest-events events))))

(provide 'tab-bar-tree-agents-claude)
;;; tab-bar-tree-agents-claude.el ends here
