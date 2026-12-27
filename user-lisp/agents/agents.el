;;; agents.el --- Run agent CLIs per project -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "31.1"))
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
;; them references to code.  Start with `agents-menu'.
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
                           if nil, the user picks one in the CLI
  `fork'    :latest        like `resume', but into a new conversation

Return nil, the default, if BACKEND does not support ACTION."
  nil)

(cl-defgeneric agents-backend-mention (_backend file &optional _beg _end)
  "Return a reference to FILE for the input of BACKEND.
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
              (seq-keep #'agents-buffer-session (buffer-list))))

(defun agents-sessions (&optional project backend)
  "Return the sessions, recently used first.
If non-nil, PROJECT and BACKEND each filter the list."
  (let ((sessions (if project
                      (agents--sessions-in
                       (agents--directory-name (project-root project)))
                    (seq-keep #'agents-buffer-session (buffer-list)))))
    (if backend
        (seq-filter (lambda (session)
                      (eq (agents-session-backend session) backend))
                    sessions)
      sessions)))

(defun agents-read-session (prompt &optional sessions)
  "Read one of SESSIONS, by default of all sessions, with PROMPT."
  (let ((sessions (or sessions (agents-sessions))))
    (agents-buffer-session
     (read-buffer prompt (agents-session-buffer (car sessions)) t
                  (lambda (buffer)
                    (memq (agents-buffer-session (or (cdr-safe buffer) buffer))
                          sessions))))))

(defun agents--default-session ()
  "Return the current buffer's session or one shown in this frame, or nil."
  (or (agents-current-session)
      (seq-find (lambda (session)
                  (get-buffer-window (agents-session-buffer session)))
                (agents--sessions-in (agents--directory)))))

(defun agents--choose-session ()
  "Return the session to switch to, or nil if there is none.
That is the default one, else the project's only one, else one the user
picks."
  (or (agents--default-session)
      (let ((sessions (agents--sessions-in (agents--directory))))
        (if (length< sessions 2)
            (car sessions)
          (agents-read-session "Session: " sessions)))))

(defun agents--buffer-name (backend &optional name)
  "Return the buffer name for BACKEND, with session NAME if non-nil."
  (let ((mode (format "agents[%s%s]" backend (if name (concat ":" name) ""))))
    (if (project-current)
        (project-prefixed-buffer-name mode)
      (format "*%s*" mode))))

(defun agents--pop-to-buffer (buffer)
  "Select BUFFER in this window; `display-buffer-alist' can override this."
  (pop-to-buffer buffer (append display-buffer--same-window-action
                                '((category . agents)))))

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

(defun agents--read-name ()
  "Read a session name; return nil if it is empty."
  (let ((name (string-trim (read-string "Session name (empty for none): "))))
    (unless (string-empty-p name) name)))

;;;###autoload
(defun agents (&optional new name prompt backend)
  "Switch to the project's agent session, or start one.
If NEW is non-nil, always start one.  Interactively, a prefix argument
sets NEW and reads NAME.  Outside a project, use `default-directory'.

NAME, PROMPT and BACKEND are a new session's name, first message and
agent.  BACKEND defaults to `agents-default-backend'."
  (interactive (list current-prefix-arg
                     (and current-prefix-arg (agents--read-name))))
  (if-let* ((session (and (not new) (agents--choose-session))))
      (agents--pop-to-buffer (agents-session-buffer session))
    (agents--start (or backend agents-default-backend)
                   'start :name name :prompt prompt)))

;;;###autoload
(defun agents-resume (&optional pick backend)
  "Resume the project's latest conversation in a new session.
If PICK (interactively, the prefix argument) is non-nil, the user picks
one in the CLI.  For BACKEND, see `agents'."
  (interactive "P")
  (agents--start (or backend agents-default-backend)
                 'resume :latest (not pick)))

;;;###autoload
(defun agents-fork (&optional pick backend)
  "Fork the project's latest conversation into a new session.
For PICK and BACKEND, see `agents-resume'."
  (interactive "P")
  (agents--start (or backend agents-default-backend)
                 'fork :latest (not pick)))


;;; Send

(defun agents--target-session ()
  "Return the session to send to, or signal an error.
Never ask: take the default session, else the latest of the project."
  (or (agents--default-session)
      (car (agents--sessions-in (agents--directory)))
      (user-error "No agent session here; start one with `agents'")))

(defun agents--send (session string &optional submit)
  "Insert STRING into the input of SESSION and show the session.
If SUBMIT is non-nil, also submit the input."
  (let ((terminal (agents-session-terminal session))
        (handle (agents-session-handle session)))
    ;; The space closes the CLI's file picker, which would take the Return.
    (agents-terminal-send-string terminal handle (concat string " "))
    (when submit
      (agents-terminal-send-return terminal handle))
    (display-buffer (agents-session-buffer session)
                    '(nil (inhibit-same-window . t) (category . agents)))))

;;;###autoload
(defun agents-send-prompt (prompt &optional session)
  "Send PROMPT to SESSION and submit it.
SESSION defaults to the one of this buffer, one shown in this frame, or
the latest of the project."
  (interactive "sPrompt: ")
  (agents--send (or session (agents--target-session)) prompt t))

(defun agents--buffer-file ()
  "Return the file of the current buffer, also of an indirect one, or nil."
  (buffer-file-name (buffer-base-buffer)))

;;;###autoload
(defun agents-send-file (file &optional beg end)
  "Insert a reference to FILE into the input of a session.
BEG and END are the first and last line, or nil for the whole file."
  (interactive "fSend file: ")
  (let* ((file (expand-file-name file))
         (session (agents--target-session))
         (directory (agents-session-directory session)))
    (agents--send
     session
     (agents-backend-mention (agents-session-backend session)
                             (if (file-in-directory-p file directory)
                                 (file-relative-name file directory)
                               file)
                             beg end))))

;;;###autoload
(defun agents-send-region (beg end)
  "Insert a reference to the lines from BEG to END into the input."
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
  "Send the region, the file or a prompt to an agent session.
Insert a reference to the region or the file.  In a buffer without a
file, read a prompt and submit it."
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

(transient-define-suffix agents--menu-new (name)
  "Start a session called NAME."
  (interactive (list (agents--read-name)))
  (agents t name))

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
    ("n" "new"    agents--menu-new)
    ("r" "resume" agents-resume)
    ("f" "fork"   agents-fork)]
   ["Send"
    :inapt-if-not (lambda ()
                    (or (agents-current-session)
                        (agents--sessions-in (agents--directory))))
    ("s" "send"   agents-send)
    ("p" "prompt" agents-send-prompt)]
   ["Options"
    :if (lambda () (length> agents-backends 1))
    ("A" agents--menu-backend)]]
  (interactive)
  ;; `project-switch-project' sets the project only until the menu shows.
  (transient-setup 'agents-menu nil nil :scope (agents--directory)))

(provide 'agents)
;;; agents.el ends here
