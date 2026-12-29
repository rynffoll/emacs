;;; agents-consult.el --- Consult sources of agent sessions -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "32.1") (agents "0.1") (consult "3.0"))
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

;; Sources of `agents' sessions for `consult-buffer':
;;
;;   (add-to-list 'consult-buffer-sources 'agents-consult-source t)
;;   (add-to-list 'consult-buffer-sources 'agents-consult-project-source t)
;;
;; Both are hidden: `a' narrows to all sessions, `A' to the project's.

;;; Code:

(require 'agents)
(require 'consult)

(defun agents-consult--items (&optional project)
  "Return the session buffers, only those of PROJECT if non-nil."
  (consult--buffer-query
   :sort 'visibility
   :buffer-list (mapcar #'agents-session-buffer (agents-sessions project))
   :as #'consult--buffer-pair))

(defvar agents-consult-source
  `( :name     "Agent"
     :narrow   ?a
     :hidden   t
     :category buffer
     :face     consult-buffer
     :history  buffer-name-history
     :state    ,#'consult--buffer-state
     :items    ,#'agents-consult--items)
  "Agent sessions, for `consult-buffer-sources'.")

(defvar agents-consult-project-source
  `( :name     "Project Agent"
     :narrow   ?A
     :enabled  ,#'project-current
     :items    ,(lambda () (agents-consult--items (project-current)))
     ,@agents-consult-source)
  "Agent sessions of the project, for `consult-buffer-sources'.")

(provide 'agents-consult)
;;; agents-consult.el ends here
