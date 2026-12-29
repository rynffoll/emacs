;;; agents-ghostel.el --- Ghostel terminals for agents -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "32.1") (agents "0.1") (ghostel "0.60"))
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

;;; Code:

(require 'agents)
(require 'ghostel)

(cl-defmethod agents-terminal-start ((_terminal (eql 'ghostel)) session command)
  "Run COMMAND as a ghostel terminal in the buffer of SESSION."
  (let ((buffer (agents-session-buffer session)))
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

(provide 'agents-ghostel)
;;; agents-ghostel.el ends here
