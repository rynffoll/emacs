;;; tab-bar-tree-agents-nerd-icons.el --- Icons for the agent tree -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "32.1") (tab-bar-tree-agents "0.1") (nerd-icons "0.1"))
;; Keywords: convenience, tools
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

;; Icons of `nerd-icons' for the header line of `tab-bar-tree-agents':
;;
;;   (setq tab-bar-tree-agents-icon-function #'tab-bar-tree-agents-nerd-icons)

;;; Code:

(require 'nerd-icons)

(defvar tab-bar-tree-agents-nerd-icons-alist
  '((blocked . "nf-cod-copilot_blocked")
    (error   . "nf-cod-copilot_error")
    (working . "nf-cod-copilot_in_progress")
    (done    . "nf-cod-copilot_success")
    (flag    . "nf-cod-copilot_warning")
    (idle    . "nf-cod-copilot_snooze"))
  "Alist of statuses and the names of their codicons.")

;;;###autoload
(defun tab-bar-tree-agents-nerd-icons (status)
  "Return the codicon of STATUS, or a plain one if it has none.
For `tab-bar-tree-agents-icon-function'."
  (concat (nerd-icons-codicon
           (alist-get status tab-bar-tree-agents-nerd-icons-alist
                      "nf-cod-copilot"))
          " "))

(provide 'tab-bar-tree-agents-nerd-icons)
;;; tab-bar-tree-agents-nerd-icons.el ends here
