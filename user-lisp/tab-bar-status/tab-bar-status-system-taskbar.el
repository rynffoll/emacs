;;; tab-bar-status-system-taskbar.el --- Tab status in the system taskbar -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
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

;; Show the status of tab-bar tabs in the system taskbar:
;;
;;   (system-taskbar-mode 1)
;;   (tab-bar-status-system-taskbar-mode 1)
;;
;; The taskbar badge shows the summary of all tabs, with the emoji of
;; `tab-bar-status-system-taskbar-badge-alist', since the badge has no
;; faces.  The progress indicator shows the mean progress of all buffers.

;;; Code:

(require 'system-taskbar)
(require 'blinker)
(require 'tab-bar-status)


(defcustom tab-bar-status-system-taskbar-badge-alist
  '((working "⚪" "⚫")
    (blocked "🟡")
    (done    "🟢")
    (error   "🔴")
    (flag    "🚩"))
  "Alist of statuses (STATUS EMOJI [DIMMED-EMOJI]) for the taskbar badge.
The badge has no faces, so EMOJI tells the statuses apart.  DIMMED-EMOJI
alternates with it while any status blinks, see
`tab-bar-status-blink-statuses'.  A status not listed here shows its
indicator from `tab-bar-status-alist'."
  :type '(alist :key-type (symbol :tag "Status")
                :value-type (repeat (string :tag "Emoji")))
  :group 'tab-bar-status)


(defun tab-bar-status-system-taskbar--badge ()
  "Display the summary of all tabs in the taskbar badge.
This is for use in `tab-bar-status-blink-hook' too."
  (let* ((strings (mapcar
                   (pcase-lambda (`(,status ,emoji ,dimmed))
                     (cons status (or (and (blinker-dimmed-p) dimmed) emoji)))
                   tab-bar-status-system-taskbar-badge-alist))
         (tabs (seq-mapcat tab-bar-tabs-function (get-mru-frames t t))))
    (system-taskbar-badge
     (substring-no-properties (tab-bar-status-summary tabs nil strings)))))

(defun tab-bar-status-system-taskbar--progress ()
  "Display the mean progress of all buffers in the taskbar.
Remove the progress indicator if no buffer reports progress."
  (let ((ps (tab-bar-status-progresses)))
    (system-taskbar-progress
     (and ps (/ (apply #'+ ps) 100.0 (length ps))))))

(defun tab-bar-status-system-taskbar--update ()
  "Update the taskbar badge and progress indicator.
This is for use in `tab-bar-status-change-hook'."
  (tab-bar-status-system-taskbar--badge)
  (tab-bar-status-system-taskbar--progress))


;;;###autoload
(define-minor-mode tab-bar-status-system-taskbar-mode
  "Toggle display of tab statuses and progress in the system taskbar.
The summary of all tabs is displayed in the taskbar badge, with the
emoji of `tab-bar-status-system-taskbar-badge-alist'.  The mean progress
of all buffers is displayed in the taskbar progress indicator.

This mode has no effect unless `system-taskbar-mode' is enabled."
  :global t
  :group 'tab-bar-status
  (if tab-bar-status-system-taskbar-mode
      (progn
        (add-hook 'tab-bar-status-change-hook
                  #'tab-bar-status-system-taskbar--update)
        (add-hook 'tab-bar-status-blink-hook
                  #'tab-bar-status-system-taskbar--badge)
        (tab-bar-status-system-taskbar--update))
    (remove-hook 'tab-bar-status-change-hook
                 #'tab-bar-status-system-taskbar--update)
    (remove-hook 'tab-bar-status-blink-hook
                 #'tab-bar-status-system-taskbar--badge)
    (system-taskbar-badge nil)
    (system-taskbar-progress nil)))

(provide 'tab-bar-status-system-taskbar)
;;; tab-bar-status-system-taskbar.el ends here
