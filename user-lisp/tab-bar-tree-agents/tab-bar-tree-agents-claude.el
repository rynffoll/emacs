;;; tab-bar-tree-agents-claude.el --- Claude Code backend -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "31.1") (tab-bar-tree-agents "0.1"))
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

;; The Claude Code sessions of claude-code-ide as a
;; `tab-bar-tree-agents-backend':
;;
;;   (setq tab-bar-tree-agents-backend tab-bar-tree-agents-claude-backend)
;;
;; The transcript is found through the CLI's pid:
;; ~/.claude/sessions/PID.json names the session, whose transcript is
;; ~/.claude/projects/*/SESSION.jsonl.  Both are internal files of
;; Claude Code.

;;; Code:

(require 'tab-bar-tree-agents)
(require 'parse-time)

(declare-function claude-code-ide-mcp-session-buffer "claude-code-ide-mcp" (session))
(declare-function claude-code-ide-mcp-session-cli-pid "claude-code-ide-mcp" (session))
(defvar claude-code-ide-mcp--sessions)
(defvar claude-code-ide--session)

(defconst tab-bar-tree-agents-claude--tail-bytes (* 768 1024)
  "Bytes read from the end of a transcript.")

(defvar tab-bar-tree-agents-claude--transcripts (make-hash-table :test #'equal)
  "Hash table of session ids and their transcript files.")

(defvar tab-bar-tree-agents-claude--session-ids (make-hash-table)
  "Hash table of CLI pids and their (MTIME . ID).
ID is the session id in ~/.claude/sessions/PID.json, MTIME the time of
that file.")


;;; Sessions

(defun tab-bar-tree-agents-claude-buffers ()
  "Return the buffers of the claude-code-ide sessions."
  ;; PERF: Read the session registry, not each buffer.
  (when (boundp 'claude-code-ide-mcp--sessions)
    (seq-filter #'buffer-live-p
                (mapcar #'claude-code-ide-mcp-session-buffer
                        (hash-table-values claude-code-ide-mcp--sessions)))))

(defun tab-bar-tree-agents-claude--pid (buffer)
  "Return the pid of the CLI of the session in BUFFER, or nil."
  (when-let* (((fboundp 'claude-code-ide-mcp-session-cli-pid))
              (session (buffer-local-value 'claude-code-ide--session buffer)))
    (claude-code-ide-mcp-session-cli-pid session)))

(defun tab-bar-tree-agents-claude-name (buffer)
  "Return the name in brackets in the name of BUFFER, or nil.
For a second session in a project, e.g. \"emacs:test\"."
  (let ((name (buffer-name buffer)))
    (and name
         (string-match (rx "[" (group (+ (not "]"))) "]") name)
         (match-string 1 name))))


;;; Transcripts

(defconst tab-bar-tree-agents-claude--sessions-directory "~/.claude/sessions/"
  "Directory of the session files of Claude Code, PID.json.")

(defun tab-bar-tree-agents-claude--read-json (file)
  "Return the JSON object in FILE as an alist."
  (with-temp-buffer
    (insert-file-contents file)
    (json-parse-buffer :object-type 'alist)))

(defun tab-bar-tree-agents-claude--session-id (pid)
  "Return the id of the session of the CLI with PID, or nil."
  (when-let* ((file (expand-file-name (format "%d.json" pid)
                                      tab-bar-tree-agents-claude--sessions-directory))
              (mtime (file-attribute-modification-time (file-attributes file))))
    ;; Key on mtime: Claude Code rewrites the file when the id changes.
    (tab-bar-tree-agents--cached
     tab-bar-tree-agents-claude--session-ids pid mtime
     (lambda ()
       (alist-get 'sessionId (ignore-errors (tab-bar-tree-agents-claude--read-json file)))))))

(defun tab-bar-tree-agents-claude-transcript (buffer)
  "Return the transcript file of the session in BUFFER, or nil."
  (when-let* ((pid (tab-bar-tree-agents-claude--pid buffer))
              (id (tab-bar-tree-agents-claude--session-id pid)))
    ;; A transcript does not move: the cache by id does not go stale.
    (with-memoization (gethash id tab-bar-tree-agents-claude--transcripts)
      (car (file-expand-wildcards
            (expand-file-name (format "~/.claude/projects/*/%s.jsonl" id)))))))

(defun tab-bar-tree-agents-claude--transcript-entries (file size)
  "Return the JSON entries at the end of FILE, oldest first.
SIZE is the size of FILE in bytes."
  (let (entries)
    (with-temp-buffer
      ;; Read bytes: the tail can start inside a character.
      ;; `json-parse-buffer' decodes UTF-8.
      (set-buffer-multibyte nil)
      (insert-file-contents-literally
       file nil (max 0 (- size tab-bar-tree-agents-claude--tail-bytes)) size)
      (goto-char (point-min))
      ;; Skip the first line: the tail can start in it.
      (when (> size tab-bar-tree-agents-claude--tail-bytes)
        (forward-line 1))
      (while (not (eobp))
        (let ((end (line-end-position)))
          (when (> end (point))
            (condition-case nil
                (push (json-parse-buffer :object-type 'alist :array-type 'list
                                         :null-object nil :false-object nil)
                      entries)
              (json-error nil)))
          (goto-char (min (point-max) (1+ end))))))
    (nreverse entries)))

(defun tab-bar-tree-agents-claude--first-line (string)
  "Return the first line of STRING, with pasted content as \"[paste]\"."
  (let ((string (string-trim
                 (if (string-search "<pasted_content" string)
                     (replace-regexp-in-string
                      (rx "<pasted_content" (* (not ">")) ">" (*? anything)
                          (or "</pasted_content>" eos))
                      "[paste] " string)
                   string))))
    (string-trim (substring string 0 (string-search "\n" string)))))

(defun tab-bar-tree-agents-claude--tool-label (input cwd)
  "Return the label of a tool call with INPUT.
A file name in CWD is relative to CWD."
  (let ((file (alist-get 'file_path input)))
    (tab-bar-tree-agents-claude--first-line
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

(defun tab-bar-tree-agents-claude--prompt-p (text)
  "Return non-nil if TEXT of a user entry is a prompt."
  ;; A leading tag marks injected text, e.g. command output or
  ;; reminders.  A paste is user text.
  (and (stringp text)
       (or (not (string-prefix-p "<" text))
           (string-prefix-p "<pasted_content" text))))

(defun tab-bar-tree-agents-claude--parse-time (stamp)
  "Return the time of ISO 8601 STAMP, or nil."
  (and stamp (ignore-errors (parse-iso8601-time-string stamp))))

(defun tab-bar-tree-agents-claude-parse (file size)
  "Return the data of transcript FILE of SIZE bytes.
As :parse of `tab-bar-tree-agents-backend'.  The model has no
\"claude-\" prefix.  The TIME of an event is \"%T\", or \"--:--:--\" if
unknown."
  (let ((tools (make-hash-table :test #'equal))
        branch model time title custom-title prompt events)
    (dolist (entry (tab-bar-tree-agents-claude--transcript-entries file size))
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
                    (when (tab-bar-tree-agents-claude--prompt-p .text)
                      (setq prompt (tab-bar-tree-agents-claude--first-line .text))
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
          :time (tab-bar-tree-agents-claude--parse-time time)
          :title (or custom-title title) :prompt prompt
          ;; PERF: Format the times once here, not on each render.
          :events (mapcar (pcase-lambda (`(,stamp . ,rest))
                            (cons (if-let* ((time (tab-bar-tree-agents-claude--parse-time stamp)))
                                      (format-time-string "%T" time)
                                    "--:--:--")
                                  rest))
                          (nreverse (take tab-bar-tree-agents-max-events events))))))

(defvar tab-bar-tree-agents-claude-backend
  '( :buffers tab-bar-tree-agents-claude-buffers
     :name tab-bar-tree-agents-claude-name
     :transcript tab-bar-tree-agents-claude-transcript
     :parse tab-bar-tree-agents-claude-parse)
  "The `tab-bar-tree-agents-backend' of Claude Code in claude-code-ide.")

(provide 'tab-bar-tree-agents-claude)
;;; tab-bar-tree-agents-claude.el ends here
