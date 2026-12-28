;;; tab-bar-tree-agents.el --- Agent sessions at a glance -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "31.1") (agents "0.1") (tab-bar-status "0.1") (tab-bar-tree "0.1") (blinker "0.1"))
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

;; The tabs of `tab-bar-tree' with the agent sessions in Emacs under
;; them, in a buffer of its own.  A session's line shows its
;; status and message as on its tab, from `tab-bar-status', and,
;; from its transcript, its branch, model and title.  A tab with one
;; session shows it on the tab's line; a folded tab with more shows the
;; most urgent one.  TAB on a session shows its latest events, RET goes
;; to it; on a tab or a group, TAB folds it.  Other buffers of a tab
;; keep their `tab-bar-status' messages.
;;
;; The sessions are those of `agents'.  The methods in
;; tab-bar-tree-agents-claude.el and tab-bar-tree-agents-codex.el read
;; their transcripts.
;;
;; The buffer is rendered on events, not on a timer: a change of the
;; status, the selected tab or the theme, and a write to the transcript
;; of a working session, which is watched with `file-notify' while it
;; works.
;;
;; `tab-bar-tree-agents' shows the buffer; `tab-bar-tree-agents-render'
;; returns it, for display elsewhere, e.g. in a child frame.

;;; Code:

(require 'agents)
(require 'cl-lib)
(require 'parse-time)
(require 'tab-bar)
(require 'tab-bar-status)
(require 'tab-bar-tree)
(require 'blinker)
(require 'filenotify)

(defgroup tab-bar-tree-agents nil
  "Agent sessions at a glance."
  :group 'tools
  :prefix "tab-bar-tree-agents-")

(defcustom tab-bar-tree-agents-icon nil
  "String shown before the title in the header line, or nil."
  :type '(choice (const :tag "None" nil) string)
  :group 'tab-bar-tree-agents)

(defcustom tab-bar-tree-agents-status-icons nil
  "Alist of (STATUS . ICON) shown instead of `tab-bar-tree-agents-icon'.
The header line shows the ICON of the first STATUS that a session has.
STATUS is a key of `tab-bar-status-alist' or `idle'."
  :type '(alist :key-type symbol :value-type string)
  :group 'tab-bar-tree-agents)

(defcustom tab-bar-tree-agents-tab-color-function nil
  "Function returning the color of the names of a tab's sessions, or nil.
Called with TAB and its number I, from 1.  For example,
`tab-bar-theme-tab-color'."
  :type '(choice (const :tag "None" nil) function)
  :group 'tab-bar-tree-agents)

(defcustom tab-bar-tree-agents-max-events 10
  "Maximum number of events kept for a session."
  :type 'natnum
  :group 'tab-bar-tree-agents)

(defvar tab-bar-tree-agents--data-cache (make-hash-table :test #'equal)
  "Hash table of transcript files and their (SIZE . DATA).
DATA is the value of `tab-bar-tree-agents-parse-transcript'.")

(defvar tab-bar-tree-agents--watches nil
  "Alist of (BUFFER . WATCH) for the transcripts of working sessions.")

(defvar tab-bar-tree-agents-transcript-change-hook nil
  "Hook run after a burst of writes to the transcripts of working sessions.")

(defvar tab-bar-tree-agents--notify-timer nil
  "Timer that runs `tab-bar-tree-agents-transcript-change-hook', or nil.")


;;; Agents

;; An agent is a symbol of `agents-backends'.  Its methods are in the
;; library tab-bar-tree-agents-SYMBOL, loaded for its first session.

(cl-defgeneric tab-bar-tree-agents-transcript-file (_backend _session)
  "Return the transcript file of SESSION, an `agents-session' of BACKEND.
Return nil, the default, if there is none."
  nil)

(cl-defgeneric tab-bar-tree-agents-parse-transcript (backend file size)
  "Return the data of transcript FILE of SIZE bytes, written by BACKEND.
That is a plist: :branch, :model, :title, :prompt, :time of the last
entry and :events, the last `tab-bar-tree-agents-max-events' events,
oldest first.  An event is (TIME STATUS TOOL LABEL): TIME is a string,
STATUS `done', `error' or `model'.")

(defun tab-bar-tree-agents--transcript-file (buffer)
  "Return the transcript file of the session in BUFFER, or nil."
  (let* ((session (agents-buffer-session buffer))
         (backend (agents-session-backend session)))
    (require (intern (format "tab-bar-tree-agents-%s" backend)) nil t)
    (tab-bar-tree-agents-transcript-file backend session)))


;;; Transcripts

(defconst tab-bar-tree-agents--tail-bytes (* 768 1024)
  "Bytes read from the end of a transcript.")

(defun tab-bar-tree-agents--parse-time (stamp)
  "Return the time of ISO 8601 STAMP, or nil."
  (and stamp (ignore-errors (parse-iso8601-time-string stamp))))

(defun tab-bar-tree-agents--transcript-entries (file size)
  "Return the JSON entries at the end of FILE, oldest first.
SIZE is the size of FILE in bytes."
  (let (entries)
    (with-temp-buffer
      ;; Read bytes: the tail can start inside a character.
      ;; `json-parse-buffer' decodes UTF-8.
      (set-buffer-multibyte nil)
      (insert-file-contents-literally
       file nil (max 0 (- size tab-bar-tree-agents--tail-bytes)) size)
      (goto-char (point-min))
      ;; Skip the first line: the tail can start in it.
      (when (> size tab-bar-tree-agents--tail-bytes)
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

(defun tab-bar-tree-agents--first-line (string)
  "Return the first line of STRING, with pasted content as \"[paste]\"."
  (let ((string (string-trim
                 (if (string-search "<pasted_content" string)
                     (replace-regexp-in-string
                      (rx "<pasted_content" (* (not ">")) ">" (*? anything)
                          (or "</pasted_content>" eos))
                      "[paste] " string)
                   string))))
    (string-trim (substring string 0 (string-search "\n" string)))))

(defun tab-bar-tree-agents--prompt-p (text)
  "Return non-nil if TEXT of a user entry is a prompt."
  ;; A leading tag marks injected text, e.g. command output or
  ;; reminders.  A paste is user text.
  (and (stringp text)
       (or (not (string-prefix-p "<" text))
           (string-prefix-p "<pasted_content" text))))

(defun tab-bar-tree-agents--latest-events (events)
  "Return the :events of a transcript from EVENTS, the latest first.
The time of each of EVENTS is an ISO 8601 stamp, or nil if unknown."
  ;; PERF: Format the times once here, not on each render.
  (mapcar (pcase-lambda (`(,stamp . ,rest))
            (cons (if-let* ((time (tab-bar-tree-agents--parse-time stamp)))
                      (format-time-string "%T" time)
                    "--:--:--")
                  rest))
          (nreverse (take tab-bar-tree-agents-max-events events))))

(defun tab-bar-tree-agents--transcript-data (buffer)
  "Return the parsed transcript of the session in BUFFER, or nil."
  (when-let* ((file (tab-bar-tree-agents--transcript-file buffer))
              (size (file-attribute-size (file-attributes file))))
    (let ((cached (gethash file tab-bar-tree-agents--data-cache)))
      ;; Key on size: a transcript only grows.
      (if (eql (car cached) size)
          (cdr cached)
        (cdr (puthash file
                      (cons size
                            (tab-bar-tree-agents-parse-transcript
                             (agents-session-backend
                              (agents-buffer-session buffer))
                             file size))
                      tab-bar-tree-agents--data-cache))))))


;;; Sessions

(defun tab-bar-tree-agents--tab-number (buffer tabs)
  "Return the number of the tab of BUFFER in TABS, from 1, or nil.
The tab is the one `tab-bar-status-tab-predicate' matches."
  (and-let* ((index (seq-position tabs (buffer-local-value 'default-directory buffer)
                                  tab-bar-status-tab-predicate)))
    (1+ index)))

(defun tab-bar-tree-agents-collect-rows ()
  "Return the rows of the sessions, by tab, then by name.
Sessions without a tab come last.  A row is a plist with :buffer,
:status, :message, :data, and :tab and its number :i."
  (sort (let ((tabs (funcall tab-bar-tabs-function
                             ;; A child frame has no tabs of its own.
                             (or (frame-parent) (selected-frame))))
              (entries (tab-bar-status--entries))
              ;; PERF: Transcripts are local: skip the file name handlers.
              (file-name-handler-alist nil))
          (mapcar (lambda (buffer)
                    (pcase-let* ((`(,status . ,message)
                                  (tab-bar-tree-agents--status buffer entries))
                                 (i (tab-bar-tree-agents--tab-number buffer tabs)))
                      (list :buffer buffer :status status :message message
                            :data (tab-bar-tree-agents--transcript-data buffer)
                            :tab (and i (nth (1- i) tabs)) :i i)))
                  (mapcar #'agents-session-buffer (agents-sessions))))
        :key (lambda (row)
               (list (or (plist-get row :i) most-positive-fixnum)
                     (tab-bar-tree-agents--session-name (plist-get row :buffer))
                     ;; Sessions can have the same name.
                     (buffer-name (plist-get row :buffer))))))

(defun tab-bar-tree-agents--status-counts (rows)
  "Return an alist of (STATUS . COUNT) for ROWS."
  (let (counts)
    (dolist (row rows counts)
      (incf (alist-get (plist-get row :status) counts 0)))))

(defun tab-bar-tree-agents--session-name (buffer)
  "Return the name to show for the session in BUFFER, e.g. \"claude:test\"."
  (let* ((session (agents-buffer-session buffer))
         (backend (symbol-name (agents-session-backend session)))
         (name (agents-session-name session)))
    (if name (concat backend ":" name) backend)))

(defun tab-bar-tree-agents--status (buffer entries)
  "Return (STATUS . MESSAGE) of the session in BUFFER, from ENTRIES.
ENTRIES is the `tab-bar-status--entries'.  STATUS is `idle' if the
session reports none."
  (if-let* ((report (cdr (assq buffer entries))))
      (cons (plist-get report :status)
            ;; The message is empty, e.g. while the model thinks.  Nil
            ;; shows the title.
            (let ((message (plist-get report :message)))
              (unless (equal message "") message)))
    (cons 'idle nil)))


;;; Rendering

(defun tab-bar-tree-agents--indicator (status)
  "Return the indicator of STATUS, blinking if STATUS blinks."
  (cond ((assq status tab-bar-status-alist)
         (tab-bar-status--blinking-indicator status t))
        ((eq status 'model) (propertize "◆" 'face 'font-lock-keyword-face))
        (t (propertize "·" 'face 'shadow))))

(defun tab-bar-tree-agents--format-model (data)
  "Return the model of DATA, or \"\"."
  (or (plist-get data :model) ""))

(defun tab-bar-tree-agents--fit (string width &optional left)
  "Return STRING cut or padded to WIDTH columns.
If LEFT is non-nil, pad on the left."
  (let ((string (truncate-string-to-width string width nil nil "…")))
    (if left
        (concat (make-string (- width (string-width string)) ?\s) string)
      (truncate-string-to-width string width nil ?\s))))

(defconst tab-bar-tree-agents--tool-width 12
  "Width of the tool column of an event line.")

(defconst tab-bar-tree-agents--branch-width 12
  "Maximum width of the branch column.")

(defun tab-bar-tree-agents--right-column-widths (rows)
  "Return a plist of the :branch and :model column widths for ROWS.
A column is as wide as its widest cell.  The branch column is at most
`tab-bar-tree-agents--branch-width'."
  (let* ((data (mapcar (lambda (row) (plist-get row :data)) rows))
         (widest (lambda (cell)
                   (apply #'max 0 (mapcar (lambda (d) (string-width (funcall cell d)))
                                          data)))))
    (list :branch (min tab-bar-tree-agents--branch-width
                       (funcall widest (lambda (d) (or (plist-get d :branch) ""))))
          :model (funcall widest #'tab-bar-tree-agents--format-model))))

(defun tab-bar-tree-agents--format-right-columns (data columns)
  "Return the branch and model of DATA.
COLUMNS is a plist of the :branch and :model widths."
  ;; Pad on the left to align the columns to the right edge.
  (concat (tab-bar-tree-agents--fit (or (plist-get data :branch) "")
                                    (plist-get columns :branch) t)
          "    "
          (tab-bar-tree-agents--fit (tab-bar-tree-agents--format-model data)
                                    (plist-get columns :model) t)))


;;; Lines

(defun tab-bar-tree-agents--message (row)
  "Return the message of ROW.
Without a message, return the session title in italics, else the last
prompt."
  (let ((message (plist-get row :message))
        (data (plist-get row :data)))
    (cond (message)
          ((not data) "no messages yet")
          ((plist-get data :title)
           (propertize (plist-get data :title) 'face 'italic))
          (t (or (plist-get data :prompt) "")))))

(defun tab-bar-tree-agents--event-line (event)
  "Return the line of EVENT, an element of the :events of transcript data."
  (pcase-let ((`(,time ,status ,tool ,label) event)
              (positions (tab-bar-tree-agents--layout)))
    (concat (tab-bar-tree-align-to (plist-get positions :time))
            time
            (tab-bar-tree-align-to (plist-get positions :status))
            (tab-bar-tree-agents--indicator status)
            (tab-bar-tree-align-to (plist-get positions :message))
            (tab-bar-tree-agents--fit tool tab-bar-tree-agents--tool-width)
            " "
            (tab-bar-tree-agents--fit label (plist-get positions :label)))))


;;; Watches

(defun tab-bar-tree-agents--notify-handler (_event)
  "Run `tab-bar-tree-agents-transcript-change-hook' after a burst of writes.
For `file-notify-add-watch'."
  (unless tab-bar-tree-agents--notify-timer
    (setq tab-bar-tree-agents--notify-timer
          (run-with-timer 0.5 nil
                          (lambda ()
                            (setq tab-bar-tree-agents--notify-timer nil)
                            (run-hooks 'tab-bar-tree-agents-transcript-change-hook))))))

(defun tab-bar-tree-agents--watch (buffers)
  "Watch the transcripts of the sessions in BUFFERS.
Stop all other watches."
  (pcase-dolist (`(,buffer . ,watch) tab-bar-tree-agents--watches)
    (unless (memq buffer buffers)
      (file-notify-rm-watch watch)))
  (setq tab-bar-tree-agents--watches
        (seq-filter (lambda (entry) (memq (car entry) buffers))
                    tab-bar-tree-agents--watches))
  (dolist (buffer buffers)
    (when-let* (((not (assq buffer tab-bar-tree-agents--watches)))
                (file (tab-bar-tree-agents--transcript-file buffer))
                ((file-exists-p file)))
      (push (cons buffer (file-notify-add-watch
                          file '(change) #'tab-bar-tree-agents--notify-handler))
            tab-bar-tree-agents--watches))))


;;; Buffer mode

(defconst tab-bar-tree-agents--buffer-name "*tab-bar-tree-agents*"
  "Default base name of agent tree buffers, see `tab-bar-tree-agents-render'.")

(defvar tab-bar-tree-agents--buffers nil
  "The agent tree buffers of all frames.")

(defmacro tab-bar-tree-agents--with-settings (&rest body)
  "Evaluate BODY with the `tab-bar-tree' settings of agent trees."
  (declare (indent 0) (debug t))
  `(let ((tab-bar-tree-title #'tab-bar-tree-agents--header-title)
         (tab-bar-tree-header-format (tab-bar-tree-agents--header-format)))
     ,@body))

(defvar-local tab-bar-tree-agents-rows nil
  "Rows of the last render, see `tab-bar-tree-agents-collect-rows'.")

(defvar tab-bar-tree-agents--base-tab-name-format-function nil
  "Original value of `tab-bar-tab-name-format-function', while rendering.")

(defvar tab-bar-tree-agents--all-rows nil
  "Rows of all tabs while rendering, see `tab-bar-tree-agents-collect-rows'.")

(defvar tab-bar-tree-agents--labels nil
  "Alist of tab numbers and their labels, cached while rendering.")

(defvar tab-bar-tree-agents--layout-cache nil
  "Value of `tab-bar-tree-agents--layout', cached while rendering.")

(defvar tab-bar-tree-agents--counts nil
  "Status counts of all sessions at the last render.")

(define-minor-mode tab-bar-tree-agents-buffer-mode
  "Minor mode for agent tree buffers."
  :lighter nil
  (if tab-bar-tree-agents-buffer-mode
      (progn
        (cl-pushnew (current-buffer) tab-bar-tree-agents--buffers)
        ;; The global hooks update all agent trees.  The last tree removes them.
        (tab-bar-tree-agents--global-hooks #'add-hook)
        ;; The tree renders with it on fold, show and resize.
        (setq-local tab-bar-tree-render-function #'tab-bar-tree-agents-render)
        (add-hook 'kill-buffer-hook #'tab-bar-tree-agents--forget-buffer nil t))
    (tab-bar-tree-agents--forget-buffer)
    (kill-local-variable 'tab-bar-tree-render-function)
    (remove-hook 'kill-buffer-hook #'tab-bar-tree-agents--forget-buffer t)))

(defun tab-bar-tree-agents--global-hooks (fn)
  "Call FN, `add-hook' or `remove-hook', on the global hooks of agent trees."
  (pcase-dolist (`(,hook . ,function)
                 '((tab-bar-status-change-hook . tab-bar-tree-agents--status-changed)
                   (tab-bar-tree-agents-transcript-change-hook . tab-bar-tree-agents-update)
                   (tab-bar-tab-post-select-functions . tab-bar-tree-agents-update)
                   (tab-bar-status-blink-hook . tab-bar-tree-agents--blink)
                   (enable-theme-functions . tab-bar-tree-agents-update)
                   (disable-theme-functions . tab-bar-tree-agents-update)))
    (funcall fn hook function)))

(defun tab-bar-tree-agents--forget-buffer ()
  "Forget the current agent tree.
With the last one, stop the watches and the global hooks.  For
`kill-buffer-hook'."
  (unless (setq tab-bar-tree-agents--buffers
                (delq (current-buffer) tab-bar-tree-agents--buffers))
    (tab-bar-tree-agents--global-hooks #'remove-hook)
    (tab-bar-tree-agents--watch nil)
    (when tab-bar-tree-agents--notify-timer
      (cancel-timer tab-bar-tree-agents--notify-timer))
    (setq tab-bar-tree-agents--notify-timer nil
          tab-bar-tree-agents--counts nil)))


;;; Tree

(defun tab-bar-tree-agents--tab-rows (i)
  "Return the rows of the sessions of the tab at number I."
  (seq-filter (lambda (row) (eql (plist-get row :i) i))
              tab-bar-tree-agents--all-rows))

(defun tab-bar-tree-agents--session-properties (buffer)
  "Return the text properties of the lines of the session in BUFFER."
  `( tab-bar-tree-agents-session ,buffer
     help-echo "TAB: events, RET: go to the session"))

(defun tab-bar-tree-agents-tab-color (row)
  "Return the color of the tab of ROW, or nil.
See `tab-bar-tree-agents-tab-color-function'."
  (and-let* ((function tab-bar-tree-agents-tab-color-function)
             (tab (plist-get row :tab)))
    (funcall function tab (plist-get row :i))))

(defun tab-bar-tree-agents--format-session-name (row)
  "Return the name of the session of ROW, in its tab's color if any."
  (let ((name (tab-bar-tree-agents--session-name (plist-get row :buffer))))
    (if-let* ((color (tab-bar-tree-agents-tab-color row)))
        (propertize name 'face `(:foreground ,color))
      name)))

(defun tab-bar-tree-agents--status-x ()
  "Return the x in pixels of the status column.
The column is after the widest label of a tab with one line, the widest
session name under a tab and the times of the events."
  (let ((indentation (tab-bar-tree-indentation))
        (time-width (tab-bar-tree-node-text-width "00:00:00"))
        (marker-width (tab-bar-tree-node-text-width
                       (car tab-bar-tree-fold-markers)))
        widths)
    (seq-do-indexed
     (lambda (tab index)
       (let* ((i (1+ index))
              (rows (tab-bar-tree-agents--tab-rows i))
              (group (funcall tab-bar-tab-group-function tab)))
         (when (and rows (tab-bar-tree-group-open-p group))
           (let* ((label (tab-bar-tree-agents--tab-label tab i rows))
                  (line (if group (concat indentation label) label))
                  (x (tab-bar-tree-child-x line)))
             (if (or (length= rows 1) (not (tab-bar-tree-tab-open-p i)))
                 (progn
                   (push (string-pixel-width line (current-buffer)) widths)
                   (push (+ x time-width) widths))
               ;; The events are one level below the sessions.
               (push (+ x marker-width time-width) widths)
               (dolist (row rows)
                 (push (+ x (tab-bar-tree-node-text-width
                             (tab-bar-tree-agents--format-session-name row)))
                       widths)))))))
     (funcall tab-bar-tabs-function))
    (+ (apply #'max 0 widths)
       (tab-bar-tree-node-text-width "  "))))

(defun tab-bar-tree-agents--layout ()
  "Return the column positions of the lines, as a plist.
:time, :status, :message and :end of the text are in pixels; :columns
and :label are the widths of a message and of an event label in
columns; :widths is the `tab-bar-tree-agents--right-column-widths'."
  (with-memoization tab-bar-tree-agents--layout-cache
    (let* ((rows tab-bar-tree-agents--all-rows)
           (widths (tab-bar-tree-agents--right-column-widths rows))
           (window tab-bar-tree-render-window)
           ;; Not `window-body-width': count columns in the remapped font.
           (width (max 60 (window-max-chars-per-line window)))
           (status-x (tab-bar-tree-agents--status-x))
           (message-x (+ status-x (tab-bar-tree-node-text-width "● ")))
           (end (- (window-body-width window t)
                   ;; All rows are as wide: measure the first one.  Add
                   ;; one column before them.
                   (if rows
                       (+ (tab-bar-tree-node-text-width
                           (tab-bar-tree-agents--format-right-columns
                            (plist-get (car rows) :data) widths))
                          (frame-char-width))
                     0))))
      (list :time (- status-x (tab-bar-tree-node-text-width "00:00:00  "))
            :status status-x
            :message message-x
            :end end
            :columns (max 8 (/ (- end message-x) (tab-bar-tree-node-text-width "x")))
            ;; Name column, tool, separators: 2 + indicator 1 + 1 + 1.
            :label (max 8 (- width (min 32 (max 20 (/ width 4)))
                             tab-bar-tree-agents--tool-width 5))
            :widths widths))))

(defun tab-bar-tree-agents--session-text (row &optional name count)
  "Return the status and the message of ROW, then its right columns.
NAME, if non-nil, precedes the message.  COUNT, if non-nil, is the number
of sessions of the tab.  The count of the other sessions follows the
message."
  (let* ((positions (tab-bar-tree-agents--layout))
         (more (and count
                    (concat " ⁺" (tab-bar-status--superscript (1- count)))))
         (text (concat (truncate-string-to-width
                        (concat name (and name ": ") (tab-bar-tree-agents--message row))
                        (- (plist-get positions :columns) (string-width (or more "")))
                        nil nil "…")
                       more
                       (tab-bar-tree-align-to (plist-get positions :end))
                       (tab-bar-tree-agents--format-right-columns
                        (plist-get row :data) (plist-get positions :widths)))))
    (concat (tab-bar-tree-align-to (plist-get positions :status))
            (tab-bar-tree-agents--indicator (plist-get row :status))
            (tab-bar-tree-align-to (plist-get positions :message))
            text)))

(defun tab-bar-tree-agents--event-nodes (row)
  "Return the nodes of the events of ROW, the latest first."
  (let ((properties (tab-bar-tree-agents--session-properties (plist-get row :buffer))))
    (mapcar (lambda (event)
              (list :label (lambda ()
                             (tab-bar-tree-agents--event-line event))
                    :properties properties
                    :action #'tab-bar-tree-agents-visit))
            (reverse (plist-get (plist-get row :data) :events)))))

(defun tab-bar-tree-agents--session-node (row)
  "Return the node of the session of ROW, its events folded."
  (let ((buffer (plist-get row :buffer)))
    (list :label (lambda ()
                   (concat (tab-bar-tree-agents--format-session-name row)
                           (tab-bar-tree-agents--session-text row)))
          :key buffer
          :folded t
          :children (tab-bar-tree-agents--event-nodes row)
          :properties (tab-bar-tree-agents--session-properties buffer)
          :action #'tab-bar-tree-agents-visit)))

(defun tab-bar-tree-agents--tab-label (tab i rows)
  "Return the label of TAB at number I.
If ROWS is non-nil, omit the statuses of TAB: the session lines show
them."
  (with-memoization (alist-get i tab-bar-tree-agents--labels)
    (let ((tab-bar-tab-name-format-functions
           (if rows
               (remq #'tab-bar-status-tab-name-format
                     tab-bar-tab-name-format-functions)
             tab-bar-tab-name-format-functions)))
      (funcall tab-bar-tree-agents--base-tab-name-format-function tab i))))

(defconst tab-bar-tree-agents--urgent-statuses '(blocked error working done)
  "Statuses that a folded tab shows first, the most urgent first.")

(defun tab-bar-tree-agents--most-urgent-row (rows)
  "Return the most urgent row of ROWS, else the latest one."
  (car (sort rows
             :key (lambda (row)
                    (list (or (seq-position tab-bar-tree-agents--urgent-statuses
                                            (plist-get row :status))
                              (length tab-bar-tree-agents--urgent-statuses))
                          ;; For equal statuses, the latest session first.
                          (- (float-time (or (plist-get (plist-get row :data) :time)
                                             0))))))))

(defun tab-bar-tree-agents--tab-name-format (tab i)
  "Return the label of TAB at number I and the line of one session.
That is its only session, or the most urgent one if TAB is folded.  For
`tab-bar-tab-name-format-function'."
  (let* ((rows (tab-bar-tree-agents--tab-rows i))
         (folded (and (cdr rows) (not (tab-bar-tree-tab-open-p i))))
         (row (if folded
                  (tab-bar-tree-agents--most-urgent-row rows)
                (and (length= rows 1) (car rows)))))
    (concat (tab-bar-tree-agents--tab-label tab i rows)
            (when row
              (let ((text (tab-bar-tree-agents--session-text
                           row
                           (and folded (tab-bar-tree-agents--session-name
                                        (plist-get row :buffer)))
                           (and folded (length rows)))))
                ;; The face of the lines under a tab.  The tree does not give it
                ;; to a tab's line.
                (add-face-text-property 0 (length text) 'tab-bar-tree-node
                                        t text)
                text)))))

(defun tab-bar-tree-agents--tab-nodes (tab i)
  "Return the nodes under TAB at number I.
These are the nodes of its sessions, or the folded events of its only
session.  The messages of its other buffers follow.  For
`tab-bar-tree-tab-nodes-function'."
  (let* ((rows (tab-bar-tree-agents--tab-rows i))
         (sessions (mapcar (lambda (row) (plist-get row :buffer)) rows))
         ;; PERF: Filter the entries first: the tab predicate is slow.
         (messages (mapcar (lambda (entry) (plist-get (cdr entry) :message))
                           (tab-bar-status--tab-entries
                            tab (seq-filter
                                 (lambda (entry)
                                   (and (not (memq (car entry) sessions))
                                        (plist-get (cdr entry) :message)))
                                 (tab-bar-status--entries))))))
    (if (cdr rows)
        (nconc (mapcar #'tab-bar-tree-agents--session-node rows) messages)
      (list :children (nconc (and rows (tab-bar-tree-agents--event-nodes (car rows)))
                             messages)
            :folded t))))


;;; Header

(defun tab-bar-tree-agents--header-title ()
  "Return the icon and the title of the agent trees.
For `tab-bar-tree-title'."
  (concat (when-let* ((icon (or (cdr (seq-find (lambda (entry)
                                                 (assq (car entry)
                                                       tab-bar-tree-agents--counts))
                                               tab-bar-tree-agents-status-icons))
                                tab-bar-tree-agents-icon)))
            (concat icon " "))
          (propertize "agents" 'face 'shadow)))

(defun tab-bar-tree-agents--header-summary ()
  "Return the indicators of the session statuses, with their counts.
As `tab-bar-status-summary', but counting sessions, not tabs."
  (concat (mapconcat (lambda (status)
                       (tab-bar-status--blinking-indicator
                        status t (alist-get status tab-bar-tree-agents--counts)))
                     (seq-filter (lambda (status)
                                   (assq status tab-bar-tree-agents--counts))
                                 (mapcar #'car tab-bar-status-alist))
                     " ")
          " "))

(defun tab-bar-tree-agents--header-format ()
  "Return the `tab-bar-tree-header-format' of the agent trees."
  `(,@(and (memq 'tab-bar-color-bar-strut tab-bar-tree-header-format)
           '(tab-bar-color-bar-strut))
    tab-bar-tree-header-format-title
    tab-bar-tree-header-format-align-right
    tab-bar-tree-agents--header-summary))

(defun tab-bar-tree-agents--blink ()
  "Rebuild the header lines of agent trees if a counted status blinks.
For `tab-bar-status-blink-hook'."
  (when (seq-some (lambda (entry)
                    (memq (car entry) tab-bar-status-blink-statuses))
                  tab-bar-tree-agents--counts)
    (tab-bar-tree-agents--with-settings
      (mapc #'tab-bar-tree-update-buffer-header-line
            tab-bar-tree-agents--buffers))))


;;; Buffer

;;;###autoload
(defun tab-bar-tree-agents-render (&optional name)
  "Render the agent tree of the selected frame and return its buffer.
NAME is the base name of the buffer, by default
`tab-bar-tree-agents--buffer-name'."
  (let ((tab-bar-tree-buffer-name (or name tab-bar-tree-agents--buffer-name))
        (all (tab-bar-tree-agents-collect-rows)))
    (setq tab-bar-tree-agents--counts (tab-bar-tree-agents--status-counts all))
    (tab-bar-tree-agents--watch (seq-keep (lambda (row)
                                        (and (eq (plist-get row :status) 'working)
                                             (plist-get row :buffer)))
                                      all))
    (let* ((tab-bar-tree-agents--all-rows all)
           (tab-bar-tree-agents--layout-cache nil)
           (tab-bar-tree-agents--labels nil)
           (tab-bar-tree-tab-nodes-function #'tab-bar-tree-agents--tab-nodes)
           (tab-bar-tree-agents--base-tab-name-format-function tab-bar-tab-name-format-function)
           (tab-bar-tab-name-format-function #'tab-bar-tree-agents--tab-name-format)
           (buffer (tab-bar-tree-agents--with-settings (tab-bar-tree-render))))
      (with-current-buffer buffer
        (setq tab-bar-tree-agents-rows all)
        (unless tab-bar-tree-agents-buffer-mode
          (tab-bar-tree-agents-buffer-mode)))
      buffer)))

(defun tab-bar-tree-agents--status-changed ()
  "Render the visible agent trees, for `tab-bar-status-change-hook'.
If no agent tree is visible, stop the watches.  The next render starts
them again."
  (unless (seq-some (lambda (buffer) (get-buffer-window buffer 'visible))
                    tab-bar-tree-agents--buffers)
    (tab-bar-tree-agents--watch nil))
  (tab-bar-tree-agents-update))

(defun tab-bar-tree-agents-update (&rest _)
  "Render the visible agent trees.
For use as a hook function.  Arguments are ignored."
  (mapc #'tab-bar-tree-update-buffer tab-bar-tree-agents--buffers))


;;; Commands

(defun tab-bar-tree-agents-visit ()
  "Show the session at point in its tab."
  (interactive)
  (when-let* ((session (get-text-property (point) 'tab-bar-tree-agents-session))
              ((buffer-live-p session)))
    (when-let* ((parent (frame-parent)))
      ;; In a child frame, e.g. `popbuf-frame', the tabs are in the parent.
      (select-frame-set-input-focus parent))
    (when-let* ((i (tab-bar-tree-agents--tab-number
                    session (funcall tab-bar-tabs-function))))
      (tab-bar-select-tab i))
    (tab-bar-status--show-buffer session)))

;;;###autoload
(defun tab-bar-tree-agents ()
  "Show the agent sessions under their tabs."
  (interactive)
  (pop-to-buffer (tab-bar-tree-agents-render)))

(provide 'tab-bar-tree-agents)
;;; tab-bar-tree-agents.el ends here
