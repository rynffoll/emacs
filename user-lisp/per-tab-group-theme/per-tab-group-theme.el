;;; per-tab-group-theme.el --- Per Tab Group Theme  -*- lexical-binding: t; -*-

;; Copyright (C) 2024  Ruslan Kamashev
;; Copyright (C) 2025  Ruslan Kamashev and Claude Code

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "32.1"))
;; Keywords: faces, frames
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
;; Use a separate theme for each tab group.  `load-theme' sets the theme
;; of the current group, and selecting a tab loads the theme of its group.

;;; Code:

(require 'tab-bar)



(defgroup per-tab-group-theme nil
  "Per Tab Group Theme."
  :group 'tab-bar)

(defcustom per-tab-group-theme-alist nil
  "Alist mapping tab group names (strings) to theme symbols.
Example: ((\"Work\" . modus-vivendi) (\"Play\" . catppuccin-latte))."
  :type '(alist :key-type string :value-type symbol)
  :group 'per-tab-group-theme)



(defvar per-tab-group-theme-mode)

(defvar per-tab-group-theme--ignore-theme-change nil
  "Flag to ignore theme changes during internal switching.")

(defvar per-tab-group-theme--default-theme nil
  "Default theme to use when no group-specific theme is set.")

(defun per-tab-group-theme--current-group ()
  "Return current tab group string or nil if no group."
  (funcall tab-bar-tab-group-function
           (assq 'current-tab (funcall tab-bar-tabs-function))))

(defun per-tab-group-theme--get-default-theme ()
  "Get default theme."
  (or per-tab-group-theme--default-theme
      (car custom-enabled-themes)))

(defun per-tab-group-theme--get-group-theme (group)
  "Get theme for GROUP or default if no mapping exists."
  (or (and group (alist-get group per-tab-group-theme-alist nil nil #'string=))
      (per-tab-group-theme--get-default-theme)))

(defun per-tab-group-theme--set-group-theme (group theme)
  "Set THEME for GROUP, or set default theme if GROUP is nil."
  (if group
      (setf (alist-get group per-tab-group-theme-alist nil nil #'string=) theme)
    (setq per-tab-group-theme--default-theme theme)))

(defun per-tab-group-theme--on-enable-theme (theme)
  "Save THEME as the theme of the current tab group."
  (unless per-tab-group-theme--ignore-theme-change
    (per-tab-group-theme--set-group-theme
     (per-tab-group-theme--current-group) theme)))

(defun per-tab-group-theme--apply-for-group (&optional _frame _tab)
  "Load the theme of the current tab group if the mode is on."
  (when per-tab-group-theme-mode
    (let* ((current-group (per-tab-group-theme--current-group))
           (target-theme (per-tab-group-theme--get-group-theme current-group))
           (current-theme (car custom-enabled-themes)))
      (when (and target-theme (not (eq target-theme current-theme)))
        (let ((per-tab-group-theme--ignore-theme-change t))
          (condition-case err
              (progn
                (mapc #'disable-theme custom-enabled-themes)
                (load-theme target-theme :no-confirm))
            (error
             (when current-theme
               (ignore-errors (load-theme current-theme :no-confirm)))
             (message "[per-tab-group-theme] Failed to load %S: %s"
                      target-theme (error-message-string err)))))))))

;;;###autoload
(defun per-tab-group-theme-reset (group)
  "Reset theme mapping for GROUP and apply default theme.
Interactively, GROUP is the current tab group."
  (interactive (list (per-tab-group-theme--current-group)))
  (when group
    (setq per-tab-group-theme-alist
          (assoc-delete-all group per-tab-group-theme-alist)))
  (per-tab-group-theme--apply-for-group))

;;;###autoload
(defun per-tab-group-theme-reset-all ()
  "Reset all tab group theme mappings and apply default theme."
  (interactive)
  (setq per-tab-group-theme-alist nil)
  (per-tab-group-theme--apply-for-group))

;;;###autoload
(defun per-tab-group-theme-show-mappings ()
  "Show current theme mappings."
  (interactive)
  (let ((current-group (per-tab-group-theme--current-group))
        (width (apply #'max 0 (mapcar (lambda (pair) (length (car pair)))
                                      per-tab-group-theme-alist))))
    (message "Default theme: %s\nGroups:\n%s"
             (or per-tab-group-theme--default-theme "none")
             (if per-tab-group-theme-alist
                 (mapconcat (lambda (pair)
                              (format "%s  %s → %s"
                                      (if (equal (car pair) current-group) "•" " ")
                                      (string-pad (car pair) width)
                                      (cdr pair)))
                            per-tab-group-theme-alist "\n")
               "  none"))))

(defconst per-tab-group-theme--hooks
  '((tab-bar-tab-post-select-functions       . per-tab-group-theme--apply-for-group)
    (tab-bar-tab-post-open-functions         . per-tab-group-theme--apply-for-group)
    (tab-bar-tab-post-change-group-functions . per-tab-group-theme--apply-for-group)
    (after-make-frame-functions              . per-tab-group-theme--apply-for-group)
    (enable-theme-functions                  . per-tab-group-theme--on-enable-theme))
  "Alist of (HOOK . FUNCTION) that `per-tab-group-theme-mode' installs.")

(defun per-tab-group-theme--install-hooks (install)
  "Run INSTALL (`add-hook' or `remove-hook') over `per-tab-group-theme--hooks'."
  (pcase-dolist (`(,hook . ,fn) per-tab-group-theme--hooks)
    (funcall install hook fn)))

;;;###autoload
(define-minor-mode per-tab-group-theme-mode
  "Toggle a separate theme for each tab group.
`load-theme' sets the theme of the current tab group.  When you select a
tab, the theme of its group is loaded.  Tabs without a group, and groups
without a theme, use the default theme."
  :global t
  :group 'per-tab-group-theme
  (per-tab-group-theme--install-hooks
   (if per-tab-group-theme-mode #'add-hook #'remove-hook))
  (when per-tab-group-theme-mode
    (unless per-tab-group-theme--default-theme
      (setq per-tab-group-theme--default-theme (car custom-enabled-themes)))
    (per-tab-group-theme--apply-for-group)))

(provide 'per-tab-group-theme)
;;; per-tab-group-theme.el ends here
