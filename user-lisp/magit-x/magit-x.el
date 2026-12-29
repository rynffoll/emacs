;;; magit-x.el --- Magit extensions -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "32.1") (magit "4.7"))
;; Keywords: git, tools, vc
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

;; Restore status buffers with desktop.el:
;;
;;   (add-hook 'magit-status-mode-hook #'magit-x-desktop-setup)
;;
;; Only the directory is saved: the restored buffer shows the current
;; status.  A buffer shown only in a child frame, e.g. by
;; `popbuf-frame-magit', is not saved.

;;; Code:

(declare-function magit-status-setup-buffer "magit-status" (&optional directory))
(declare-function magit-toplevel "magit-git" (&optional directory))


;;; Desktop

(defun magit-x--desktop-save-buffer (_dirname)
  "Return the desktop data of the current status buffer, its directory."
  default-directory)

(defun magit-x--desktop-window-change (window)
  "Save the current buffer in desktop files once WINDOW shows it in a tab.
On the buffer-local `window-buffer-change-functions'."
  (when (and (eq (window-buffer window) (current-buffer))
             (not (frame-parent (window-frame window))))
    (setq-local desktop-save-buffer #'magit-x--desktop-save-buffer)))

;;;###autoload
(defun magit-x-desktop-setup ()
  "Make desktop.el save the current status buffer.
For `magit-status-mode-hook'."
  (add-hook 'window-buffer-change-functions
            #'magit-x--desktop-window-change nil t)
  ;; `magit-status' runs the mode again in a shown buffer: no window change.
  (mapc #'magit-x--desktop-window-change (get-buffer-window-list nil nil t)))

;;;###autoload
(defun magit-x-restore-desktop-buffer (_file-name _buffer-name directory)
  "Return a new status buffer of the repository in DIRECTORY.
Return nil if it is remote or no longer a repository."
  (when (and directory
             (not (file-remote-p directory))
             (file-directory-p directory)
             (require 'magit)
             (magit-toplevel directory))
    ;; desktop.el restores the windows later.
    (let ((buffer (save-window-excursion
                    (magit-status-setup-buffer directory))))
      (with-current-buffer buffer
        (setq-local desktop-save-buffer #'magit-x--desktop-save-buffer))
      buffer)))

;;;###autoload
(add-to-list 'desktop-buffer-mode-handlers
             '(magit-status-mode . magit-x-restore-desktop-buffer))

(provide 'magit-x)
;;; magit-x.el ends here
