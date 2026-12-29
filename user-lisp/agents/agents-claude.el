;;; agents-claude.el --- Claude Code for agents -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "32.1") (agents "0.1"))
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

;; An agent of `agents'.

;;; Code:

(require 'agents)

(defcustom agents-claude-program "claude"
  "The Claude Code CLI."
  :type 'string
  :group 'agents)

(defcustom agents-claude-args nil
  "Arguments for every start of Claude Code."
  :type '(repeat string)
  :group 'agents)

(cl-defmethod agents-backend-command ((_backend (eql 'claude)) action
                                      &key name prompt latest)
  "Return the Claude Code command for ACTION with NAME, PROMPT and LATEST."
  `(,agents-claude-program
    ,@agents-claude-args
    ,@(pcase-exhaustive action
        ('start  `(,@(and name `("--name" ,name)) ,@(ensure-list prompt)))
        ('resume `(,(if latest "--continue" "--resume")))
        ('fork   `(,(if latest "--continue" "--resume") "--fork-session")))))

(cl-defmethod agents-backend-mention ((_backend (eql 'claude)) file
                                      &optional beg end)
  "Return a Claude Code reference to FILE, lines BEG to END."
  (concat "@" file
          (cond ((null beg)  nil)
                ((= beg end) (format "#L%d" beg))
                (t           (format "#L%d-%d" beg end)))))

(provide 'agents-claude)
;;; agents-claude.el ends here
