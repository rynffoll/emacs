;;; ghostel-x.el --- Ghostel extensions -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "31.1") (tab-bar-project "0.1") (ghostel "0.69") (tab-bar-status "0.1"))
;; Keywords: convenience, processes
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

;; Functions for `ghostel-notification-functions':
;;
;; - `ghostel-x-notify-macos' shows a macOS notification with the status
;;   of the terminal, and closes it when you see the result or answer
;;   the program; a click goes to the terminal in its project's tab;
;; - `ghostel-x-notify-taskbar' flashes the icon in the taskbar.
;;
;; `ghostel-x-send-escape' sends Escape to the terminal.  Bind it if
;; Emacs keeps the Escape key, e.g. for evil.

;;; Code:

(require 'ghostel)
(require 'ghostel-status)
(require 'project)
(require 'seq)
(require 'system-taskbar)
(require 'tab-bar-project)
(require 'tab-bar-status)
(require 'tab-bar-status-system-taskbar)
;; Only on macOS.
(require 'macos-notifications nil t)


(defun ghostel-x--switch-to-buffer (buffer)
  "Switch to terminal BUFFER in its project's tab."
  (when (buffer-live-p buffer)
    ;; Not in a project: stay in this tab.
    (ignore-error user-error
      (tab-bar-project-select (buffer-local-value 'default-directory buffer)))
    (tab-bar-status--show-buffer buffer)
    (select-frame-set-input-focus (selected-frame))))

(defvar-local ghostel-x--notification-id nil
  "Id of the last macOS notification of this terminal, or nil.")

(defun ghostel-x--close-notification (_id old _new)
  "Close the notification when the status leaves the notify states.
These are `ghostel-status-notify-states'.  OLD is the record before the
change.
`ghostel-x-notify-macos' adds this to `ghostel-program-status-functions'."
  (when (and ghostel-x--notification-id
             (memq (plist-get old :state) ghostel-status-notify-states)
             (not (ghostel-status-buffer-state (current-buffer))))
    (macos-notifications-close ghostel-x--notification-id)
    (setq ghostel-x--notification-id nil)))

;;;###autoload
(defun ghostel-x-notify-macos (title body)
  "Show a macOS notification with TITLE and BODY for the current terminal.
The notification replaces the last one of the terminal.  It closes when
the status of the terminal leaves `ghostel-status-notify-states'.

Its title is \"PROJECT: TITLE · TERMINAL-TITLE\".  If TITLE is empty, use
the buffer name.  The emoji of the status, from
`tab-bar-status-system-taskbar-badge-alist', precedes BODY.

Do nothing without a macOS GUI frame."
  (when (and (fboundp 'macos-notifications-notify)
             (seq-some #'display-graphic-p (frame-list)))
    (let* ((buffer (current-buffer))
           (project (project-current))
           (title (if (string-empty-p title) (buffer-name) title))
           (emoji (car (alist-get (ghostel-status-buffer-state buffer)
                                  tab-bar-status-system-taskbar-badge-alist))))
      (setq ghostel-x--notification-id
            (macos-notifications-notify
             :title (concat (and project (concat (project-name project) ": "))
                            (string-join
                             (delete-dups (delq nil (list title ghostel-title)))
                             " · "))
             :body (if emoji (concat emoji " " body) body)
             :replaces-id ghostel-x--notification-id
             :on-action (lambda (_id _key)
                          (ghostel-x--switch-to-buffer buffer))))
      (add-hook 'ghostel-program-status-functions
                #'ghostel-x--close-notification nil t))))

;;;###autoload
(defun ghostel-x-notify-taskbar (_title _body)
  "Flash the taskbar icon until Emacs gets the focus."
  (system-taskbar-attention 'critical))

;;;###autoload
(defun ghostel-x-send-escape ()
  "Send Escape to the terminal in the current buffer."
  (interactive)
  (ghostel-send-key "escape"))

(provide 'ghostel-x)
;;; ghostel-x.el ends here
