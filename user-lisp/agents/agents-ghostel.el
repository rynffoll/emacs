;;; agents-ghostel.el --- Ghostel terminals for agents -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "32.1") (agents "0.1") (ghostel "0.69"))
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

;; A terminal of `agents'.  The handle is the buffer.
;;
;; desktop.el restores its sessions.  A session resumes the latest
;; conversation in its directory.  If several sessions of an agent were
;; there, the user chooses the conversation of each one in the CLI.

;;; Code:

(require 'agents)
(require 'ghostel)

(declare-function ghostel-desktop--shield-replay "ghostel-desktop" (buf))

;; desktop.el loads this file for the mode.
;;;###autoload
(define-derived-mode agents-ghostel-mode ghostel-mode "Ghostel"
  "Major mode of the terminals of agent sessions, for desktop.el."
  :interactive nil
  ;; The keymap of the input mode, not that of this mode.
  (use-local-map ghostel-semi-char-mode-map)
  (setq-local desktop-save-buffer #'agents-ghostel-desktop-save-buffer))

(cl-defmethod agents-terminal-start ((_terminal (eql 'ghostel)) session command)
  "Run COMMAND as a ghostel terminal in the buffer of SESSION."
  (let ((buffer (agents-session-buffer session)))
    ;; `ghostel-exec' keeps a mode derived from `ghostel-mode'.
    (with-current-buffer buffer
      (agents-ghostel-mode))
    (ghostel-exec buffer (car command) (cdr command))
    (with-current-buffer buffer
      ;; `auto' ignores the program that `ghostel-exec' runs.
      (setq-local ghostel-query-before-killing t))
    buffer))

(cl-defmethod agents-terminal-send-string ((_terminal (eql 'ghostel))
                                           buffer string)
  "Paste STRING into the terminal in BUFFER."
  (with-current-buffer buffer
    (ghostel-paste-string string)))

(cl-defmethod agents-terminal-send-return ((_terminal (eql 'ghostel)) buffer)
  "Press Return in the terminal in BUFFER."
  (with-current-buffer buffer
    (ghostel-send-key "return")))

(cl-defmethod agents-terminal-pid ((_terminal (eql 'ghostel)) buffer)
  "Return the process id of the program in BUFFER."
  ;; The buffer's process is only a pipe to ghostel's native PTY.
  (buffer-local-value 'ghostel--pid buffer))

(cl-defmethod agents-terminal-title ((_terminal (eql 'ghostel)) buffer)
  "Return the title of the terminal in BUFFER."
  (buffer-local-value 'ghostel-title buffer))


;;; Desktop

(defun agents-ghostel-desktop-save-buffer (_dirname)
  "Return the desktop data of the session of the current buffer."
  (let ((session (agents-current-session)))
    (list :backend   (agents-session-backend session)
          :directory (agents-session-directory session)
          :name      (agents-session-name session)
          ;; Only one conversation can be the latest.
          :latest    (= 1 (cl-count (agents-session-backend session)
                                    (agents--sessions-in
                                     (agents-session-directory session))
                                    :key #'agents-session-backend)))))

(cl-defun agents-ghostel--resume (&key backend directory name latest)
  "Resume a conversation of BACKEND in DIRECTORY and return its session.
NAME is the name of the session.  For LATEST, see
`agents-backend-command'."
  (when (or (file-remote-p directory) (not (file-directory-p directory)))
    (error "No local directory %s" directory))
  (let ((default-directory directory)
        (agents-default-terminal 'ghostel))
    ;; desktop.el restores the windows later.
    (save-window-excursion
      (agents--start backend 'resume :name name :latest latest))))

(defun agents-ghostel-restore-desktop-buffer (_file-name buffer-name data)
  "Restore the session with the desktop data DATA and return its buffer.
If BUFFER-NAME already has a session, return that buffer."
  (let ((buffer (agents-session-buffer
                 (or (agents-buffer-session buffer-name)
                     (apply #'agents-ghostel--resume data)))))
    ;; desktop.el also restores the mark and `buffer-read-only'.
    (require 'ghostel-desktop)
    (ghostel-desktop--shield-replay buffer)
    buffer))

(add-to-list 'desktop-buffer-mode-handlers
             '(agents-ghostel-mode . agents-ghostel-restore-desktop-buffer))

(provide 'agents-ghostel)
;;; agents-ghostel.el ends here
