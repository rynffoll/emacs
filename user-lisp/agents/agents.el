;;; agents.el --- Run agent CLIs per project -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "32.1"))
;; Keywords: tools, processes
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

;; Run agent CLIs, e.g. Claude Code, in terminals per project, and send
;; them prompts, e.g. about a region.  Start with `agents-menu'.
;;
;; Agents and terminals are symbols with methods in the library
;; agents-SYMBOL: see `agents-backend-command', `agents-terminal-start'.

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'seq)
(require 'transient)


(defgroup agents nil
  "Run agent CLIs per project."
  :group 'tools
  :prefix "agents-")

(defcustom agents-backends '(claude codex)
  "Agents to choose from.
Each is a symbol whose methods are in the library agents-SYMBOL."
  :type '(repeat symbol))

(defcustom agents-default-backend 'claude
  "Agent of new sessions, one of `agents-backends'."
  :type 'symbol)

(defcustom agents-default-terminal 'ghostel
  "Terminal of new sessions.
A symbol whose methods are in the library agents-SYMBOL."
  :type 'symbol)


;;; Backends

(cl-defgeneric agents-backend-command
    (_backend _action &key &allow-other-keys)
  "Return the command of BACKEND for ACTION, a list (PROGRAM ARGUMENT...).
ACTION and its keyword arguments are one of:

  `start'   :name :prompt  a new session; both are strings or nil
  `resume'  :latest        the latest conversation in `default-directory';
                           if nil, the user chooses one in the CLI
  `fork'    :latest        like `resume', but into a new conversation

Return nil, the default, if BACKEND does not support ACTION."
  nil)

(cl-defgeneric agents-backend-mention (_backend file &optional _beg _end)
  "Return a reference to FILE for a prompt to BACKEND.
BEG and END are the first and last line, or nil for the whole file."
  (concat "@" file))

(cl-defgeneric agents-terminal-start (terminal session command)
  "Run COMMAND in SESSION's buffer with TERMINAL.
COMMAND is a list (PROGRAM ARGUMENT...).
Return a non-nil handle for the other `agents-terminal-' functions.")

(cl-defgeneric agents-terminal-send-string (terminal handle string)
  "Send STRING to the program of HANDLE, as a paste if TERMINAL can.")

(cl-defgeneric agents-terminal-send-return (terminal handle)
  "Press Return in the program of HANDLE, run by TERMINAL.")

(cl-defgeneric agents-terminal-pid (_terminal _handle)
  "Return the process id of the program of HANDLE, or nil if unknown."
  nil)

(cl-defgeneric agents-terminal-title (_terminal _handle)
  "Return the title that the program of HANDLE set, or nil if unknown."
  nil)

(defun agents--load (symbol)
  "Load the library with the methods of SYMBOL, if there is one."
  (require (intern (format "agents-%s" symbol)) nil t))


;;; Sessions

(cl-defstruct (agents-session (:constructor agents--make-session)
                              (:copier nil))
  "A running agent."
  backend terminal handle directory name buffer)

(defvar-local agents--session nil
  "The `agents-session' of this buffer.")
;; The terminal's major mode must not drop it.
(put 'agents--session 'permanent-local t)

(defun agents-current-session ()
  "Return the session of the current buffer, or nil."
  agents--session)

(defun agents-buffer-session (buffer)
  "Return the session of BUFFER, a buffer or its name, or nil."
  (and-let* ((buffer (get-buffer buffer)))
    (buffer-local-value 'agents--session buffer)))

(defun agents-session-pid (session)
  "Return the process id of the agent of SESSION, or nil if unknown."
  (and-let* ((handle (agents-session-handle session)))
    (agents-terminal-pid (agents-session-terminal session) handle)))

(defun agents-session-title (session)
  "Return the terminal title of SESSION, or nil if unknown."
  (and-let* ((handle (agents-session-handle session)))
    (agents-terminal-title (agents-session-terminal session) handle)))

(defun agents--directory-name (directory)
  "Return DIRECTORY in the form kept in a session."
  (file-name-as-directory (expand-file-name directory)))

(defun agents--directory ()
  "Return the project root, or `default-directory' outside a project.
For a command of `agents-menu', use the directory of the menu."
  (or (transient-scope 'agents-menu)
      (agents--directory-name (if-let* ((project (project-current)))
                                  (project-root project)
                                default-directory))))

(defun agents--sessions-in (directory)
  "Return the sessions running in DIRECTORY, recently used first."
  (seq-filter (lambda (session)
                (equal (agents-session-directory session) directory))
              (agents-sessions)))

(defun agents-sessions (&optional project)
  "Return the sessions, recently used first.
If PROJECT is non-nil, return only its sessions."
  (if project
      (agents--sessions-in (agents--directory-name (project-root project)))
    (seq-keep #'agents-buffer-session (buffer-list))))

(defun agents--project-sessions ()
  "Return the sessions of the project."
  (agents--sessions-in (agents--directory)))

(defun agents-read-session (prompt &optional sessions)
  "Read one of SESSIONS, by default of all sessions, with PROMPT."
  (let ((sessions (or sessions (agents-sessions))))
    (agents-buffer-session
     (read-buffer prompt (agents-session-buffer (car sessions)) t
                  (lambda (buffer)
                    (memq (agents-buffer-session (or (cdr-safe buffer) buffer))
                          sessions))))))

(defun agents--choose-session ()
  "Return a session of the project, or nil if there is none.
That is the current buffer's, else the only one shown in this frame,
else the only one, else one the user chooses."
  (let* ((sessions (agents--project-sessions))
         (shown (seq-filter (lambda (session)
                              (get-buffer-window
                               (agents-session-buffer session)))
                            sessions)))
    (cond ((car (memq (agents-current-session) sessions)))
          ((length= shown 1) (car shown))
          ((length< sessions 2) (car sessions))
          (t (agents-read-session "Session: " sessions)))))

(defun agents--buffer-name (backend &optional name)
  "Return the buffer name for BACKEND, with session NAME if non-nil."
  (let ((mode (format "agents[%s%s]" backend (if name (concat ":" name) ""))))
    (if (project-current)
        (project-prefixed-buffer-name mode)
      (format "*%s*" mode))))

(defun agents--pop-to-buffer (buffer)
  "Select BUFFER in this window; `display-buffer-alist' can override this."
  (pop-to-buffer buffer '(display-buffer-same-window
                          (inhibit-same-window . nil)
                          (category . agents))))

(defun agents--start (backend action &rest args)
  "Start a session of BACKEND and select it.
For ACTION and ARGS, see `agents-backend-command'."
  (agents--load backend)
  (agents--load agents-default-terminal)
  (let* ((default-directory (agents--directory))
         (command (or (apply #'agents-backend-command backend action args)
                      (user-error "%s does not support %s" backend action)))
         ;; The terminal's PATH may lack directories of `exec-path'.
         (program (or (executable-find (car command) t)
                      (user-error "Program %s not found" (car command))))
         (name (plist-get args :name))
         (buffer (generate-new-buffer (agents--buffer-name backend name)))
         (session (agents--make-session
                   :backend   backend
                   :terminal  agents-default-terminal
                   :directory default-directory
                   :name      name
                   :buffer    buffer)))
    (with-current-buffer buffer
      (setq agents--session session))
    (unwind-protect
        (progn
          ;; Shown first, so that the terminal starts at the window's size.
          (agents--pop-to-buffer buffer)
          (setf (agents-session-handle session)
                (agents-terminal-start agents-default-terminal session
                                       (cons program (cdr command)))))
      (unless (agents-session-handle session)
        (kill-buffer buffer)))
    session))


;;; Commands

;;;###autoload
(defun agents ()
  "Switch to the project's agent session, or start one.
Outside a project, use `default-directory'."
  (interactive)
  (if-let* ((session (agents--choose-session)))
      (agents--pop-to-buffer (agents-session-buffer session))
    (agents-new)))

(defun agents--read-name ()
  "Read a session name; return nil if it is empty."
  (let ((name (string-trim (read-string "Session name (empty for none): "))))
    (unless (string-empty-p name) name)))

;;;###autoload
(defun agents-new (&optional name prompt backend)
  "Start a session called NAME in the project.
PROMPT is its first message.  BACKEND is its agent, by default
`agents-default-backend'."
  (interactive (list (agents--read-name)))
  (agents--start (or backend agents-default-backend)
                 'start :name name :prompt prompt))

;;;###autoload
(defun agents-resume (&optional choose backend)
  "Resume the project's latest conversation in a new session.
If CHOOSE (interactively, the prefix argument) is non-nil, the user chooses
one in the CLI.  For BACKEND, see `agents-new'."
  (interactive "P")
  (agents--start (or backend agents-default-backend)
                 'resume :latest (not choose)))

;;;###autoload
(defun agents-fork (&optional choose backend)
  "Fork the project's latest conversation into a new session.
For CHOOSE and BACKEND, see `agents-resume'."
  (interactive "P")
  (agents--start (or backend agents-default-backend)
                 'fork :latest (not choose)))


;;; Send

(defun agents--target-session ()
  "Return the session of the project to send to.
Ask if there are several."
  (let ((sessions (agents--project-sessions)))
    (cond ((null sessions)
           (user-error "No agent session here; start one with `agents'"))
          ((cdr sessions)
           (agents-read-session "Session: " sessions))
          (t (car sessions)))))

;;;###autoload
(defun agents-send-prompt (prompt &optional session)
  "Send PROMPT to SESSION and submit it.
SESSION defaults to the project's only one; if there are several, ask."
  (interactive
   (let ((session (agents--target-session)))
     (list (read-string "Prompt: ") session)))
  (let* ((session (or session (agents--target-session)))
         (terminal (agents-session-terminal session))
         (handle (agents-session-handle session)))
    ;; If PROMPT ends with "@file", the CLI shows a file list, and Return
    ;; selects a file.  The space closes the list, so Return submits.
    (agents-terminal-send-string terminal handle (concat prompt " "))
    (agents-terminal-send-return terminal handle)))

(defun agents--buffer-file ()
  "Return the file of the current buffer, also of an indirect one, or nil."
  (buffer-file-name (buffer-base-buffer)))

;;;###autoload
(defun agents-send-file (file &optional beg end)
  "Read a prompt that starts with a reference to FILE, and send it.
BEG and END are the first and last line, or nil for the whole file."
  (interactive "fSend file: ")
  (let* ((file (expand-file-name file))
         (session (agents--target-session))
         (directory (agents-session-directory session))
         (mention (agents-backend-mention
                   (agents-session-backend session)
                   (if (file-in-directory-p file directory)
                       (file-relative-name file directory)
                     file)
                   beg end)))
    (agents-send-prompt (read-string "Prompt: " (concat mention " "))
                        session)))

;;;###autoload
(defun agents-send-region (beg end)
  "Read a prompt that starts with a reference to the region, and send it.
The reference is to the lines from BEG to END."
  (interactive "r")
  (agents-send-file
   (or (agents--buffer-file)
       (user-error "Buffer does not visit a file"))
   (line-number-at-pos beg t)
   ;; A region of whole lines ends at the start of the next one.
   (line-number-at-pos (max beg (1- end)) t))
  (deactivate-mark))

;;;###autoload
(defun agents-send ()
  "Read a prompt and send it to an agent session.
In a file buffer, it starts with a reference to the region or the file."
  (interactive)
  (cond ((not (agents--buffer-file))
         (call-interactively #'agents-send-prompt))
        ((use-region-p)
         (call-interactively #'agents-send-region))
        (t
         (agents-send-file (agents--buffer-file)))))


;;; Menu

(defclass agents--backend-variable (transient-lisp-variable) ()
  "A variable whose value is one of `agents-backends'.")

(cl-defmethod transient-infix-read ((obj agents--backend-variable))
  "Return the agent after the value of OBJ; after the last, the first."
  (or (cadr (memq (oref obj value) agents-backends))
      (car agents-backends)))

(cl-defmethod transient-format-value ((obj agents--backend-variable))
  "Return the agents, with the value of OBJ highlighted."
  (cl-flet ((delimiter (string) (propertize string 'face 'transient-delimiter)))
    (concat (delimiter "[")
            (mapconcat (lambda (backend)
                         (propertize (symbol-name backend) 'face
                                     (if (eq backend (oref obj value))
                                         'transient-value
                                       'transient-inactive-value)))
                       agents-backends (delimiter "|"))
            (delimiter "]"))))

(transient-define-infix agents--menu-backend ()
  "Choose the default agent."
  :class       'agents--backend-variable
  :variable    'agents-default-backend
  :description "agent"
  :format      " %k %d %v")

(defun agents--menu-label (action)
  "Return the label of ACTION, which takes the latest conversation.
After \\`C-u', the user chooses one."
  (concat action (if prefix-arg " choose" " last")))

(defun agents--menu-heading ()
  "Return the project, or the directory outside one, and its session count.
Omit the count if it is 0."
  (let* ((default-directory (agents--directory))
         (count (length (agents--sessions-in default-directory))))
    (concat (propertize "Agents: " 'face 'transient-heading)
            (propertize
             (concat (if-let* ((project (project-current)))
                         (project-name project)
                       (abbreviate-file-name default-directory))
                     (unless (zerop count)
                       (format (ngettext " (%d session)" " (%d sessions)" count)
                               count)))
             'face 'shadow))))

;;;###autoload
(transient-define-prefix agents-menu ()
  "Start agent sessions and send to them."
  [:description agents--menu-heading
   ["Session"
    ("a" "switch" agents)
    ("n" "new"    agents-new)
    ("r" (lambda () (agents--menu-label "resume")) agents-resume)
    ("f" (lambda () (agents--menu-label "fork"))   agents-fork)]
   ["Send"
    :inapt-if-not agents--project-sessions
    ("s" "send"   agents-send)
    ("p" "prompt" agents-send-prompt)]
   ["Options"
    ("A" agents--menu-backend
     :if (lambda () (length> agents-backends 1)))
    ("C-u" "last/choose" universal-argument :transient t)]]
  (interactive)
  ;; `project-switch-project' sets the project only until the menu shows.
  (transient-setup 'agents-menu nil nil :scope (agents--directory)))

(provide 'agents)
;;; agents.el ends here
