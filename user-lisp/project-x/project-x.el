;;; project-x.el --- Project extensions -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "32.1"))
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

;; Project extensions built on top of project.el.
;; Provides per-project named layouts via `project-x-layouts'.
;; Each layout is a function or a list of functions arranging windows.
;; When more than one layout is defined, `project-x-open-layout' prompts
;; for the one to open.  .dir-locals.el can set the layouts per project.

;;; Code:

(require 'project)

(defgroup project-x nil
  "Project extensions."
  :group 'project)


(defcustom project-x-layouts nil
  "Named layouts for projects.
An alist mapping a layout NAME (a string) to a LAYOUT, where LAYOUT is
either a function or a list of functions called in order to build the
layout.  Can be set per-project via .dir-locals.el; Emacs asks before it
uses such a value, as a layout can run any code."
  :type '(alist :key-type string
                :value-type (choice function (repeat function)))
  :group 'project-x)


;;;###autoload
(defun project-x-open-layout (&optional name)
  "Open a project layout from `project-x-layouts'.
With a single layout defined, open it directly.  With several, prompt
for NAME.  With a prefix argument, always prompt."
  (interactive
   (list (when (or current-prefix-arg (cdr project-x-layouts))
           (completing-read "Layout: " (mapcar #'car project-x-layouts)
                            nil t))))
  (let* ((name (or name (caar project-x-layouts)))
         (layout (cdr (assoc name project-x-layouts))))
    (mapc #'funcall (if (functionp layout) (list layout) layout))))

(provide 'project-x)
;;; project-x.el ends here
