;;; agents-codex.el --- Codex for agents -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "31.1") (agents "0.1"))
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

;; An agent of `agents'.  Codex takes no session name, so only the buffer
;; name shows it.

;;; Code:

(require 'agents)

(defcustom agents-codex-program "codex"
  "The Codex CLI."
  :type 'string
  :group 'agents)

(defcustom agents-codex-args nil
  "Arguments for every start of Codex."
  :type '(repeat string)
  :group 'agents)

(cl-defmethod agents-backend-command ((_backend (eql 'codex)) action
                                      &key prompt latest &allow-other-keys)
  "Return the Codex command for ACTION with PROMPT and LATEST."
  `(,agents-codex-program
    ,@agents-codex-args
    ,@(pcase-exhaustive action
        ('start  `(,@(ensure-list prompt)))
        ('resume `("resume" ,@(and latest '("--last"))))
        ('fork   `("fork"   ,@(and latest '("--last")))))))

(cl-defmethod agents-backend-mention ((_backend (eql 'codex)) file
                                      &optional beg end)
  "Return a Codex reference to FILE, lines BEG to END."
  ;; Codex cannot find the file in @FILE#L1-2.
  (cond ((null beg)  (cl-call-next-method))
        ((= beg end) (format "%s:%d" file beg))
        (t           (format "%s:%d-%d" file beg end))))

(provide 'agents-codex)
;;; agents-codex.el ends here
