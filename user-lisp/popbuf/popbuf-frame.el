;;; popbuf-frame.el --- Toggle any buffer in a centered child frame -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "32.1"))
;; Keywords: convenience, frames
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

;; Toggle a centered, focused child frame, shown by
;; `display-buffer-in-child-frame' and shared by its `share-child-frame'
;; parameter.
;;
;; The first `popbuf-frame' call makes the child frame.  The optional
;; argument is a buffer spec: a buffer, a buffer name, or a function that
;; returns one.  A function is called inside `save-window-excursion', so
;; one with window side effects, e.g. `ghostel-project', works.  The
;; default spec is `popbuf-frame-default-buffer':
;;
;;   (setq popbuf-frame-default-buffer #'ghostel-project)
;;   (popbuf-frame)             ; toggle the default buffer
;;   (popbuf-frame #'ghostel)   ; toggle some other buffer
;;
;; All specs share one child frame: a new spec replaces the buffer in its
;; window.  `popbuf-frame' for the buffer on show hides the child frame.
;;
;; `popbuf-frame' with no argument shows tabs, grouped by
;; `popbuf-key-function'; with a spec, no tabs.  The tab of
;; `popbuf-frame-default-buffer' is static: always present, first, and
;; recreated on demand; killing it closes the child frame.
;; `popbuf-frame-pin' toggles the current buffer as a dynamic tab; killing a
;; shown dynamic tab shows its neighbor.
;;
;; Selecting a window outside the child frame hides it.

;;; Code:

(require 'popbuf)


(defgroup popbuf-frame nil
  "Toggle any buffer in a centered child frame."
  :group 'popbuf)

(defcustom popbuf-frame-default-buffer nil
  "Default buffer spec shown by `popbuf-frame' when called with no argument.
A buffer, a buffer name, or a function returning one.  A function is
called inside `save-window-excursion'."
  :type '(choice (const :tag "None" nil) function string))

(defcustom popbuf-frame-parameters
  '((width . 0.8)
    (height . 0.7)
    (title . "popbuf-frame")
    (min-width . 0)
    (min-height . 0)
    (menu-bar-lines . 0)
    (tool-bar-lines . 0)
    (tab-bar-lines . 0)
    (vertical-scroll-bars . nil)
    (horizontal-scroll-bars . nil)
    (unsplittable . t)
    (no-other-frame . t)
    (no-special-glyphs . t)
    (undecorated . nil)
    (undecorated-round . t)
    (alpha . 95)
    (desktop-dont-save . t)
    (window-parameters (tab-line-format . popbuf-tab-line-format)))
  "Frame parameters of the child frame, applied on every showing.
Floats in `width' and `height' are fractions of the parent frame.  The
frame is centered.  `parent-frame', `minibuffer', `visibility',
`auto-hide-function' and `share-child-frame' are reserved.
`window-parameters' entries are parameters of the frame's window, as in
`display-buffer'; the entries merge, and an earlier one wins."
  :type '(alist :key-type symbol :value-type sexp))

(defcustom popbuf-frame-mode-line-pin "■"
  "Mode line marker of a buffer pinned by `popbuf-frame-pin'.
See `popbuf-frame-mode-line-format'."
  :type 'string)

(defface popbuf-frame-mode-line '((t :inherit shadow))
  "Face of `popbuf-frame-mode-line-pin' on the mode line.")


(defvar-local popbuf-frame--key nil
  "Key this buffer is a tab of, or nil; see `popbuf--key'.")

(defvar-local popbuf-frame--pinned nil
  "Non-nil in a buffer pinned by `popbuf-frame-pin'.
Not in the buffer from `popbuf-frame-default-buffer'.")

;; A user's decision, not mode state: survive `kill-all-local-variables',
;; run on every mode re-run (e.g. `magit-status' on its open buffer).
(put 'popbuf-frame--key 'permanent-local t)
(put 'popbuf-frame--pinned 'permanent-local t)

(defun popbuf-frame--key-buffers (key)
  "Return the live tabs of KEY, the default one first, then by name.
See `popbuf--key'."
  (sort (seq-filter (lambda (buffer)
                      (equal key (buffer-local-value 'popbuf-frame--key buffer)))
                    (buffer-list))
        :key (lambda (buffer)
               (list (if (buffer-local-value 'popbuf-frame--pinned buffer) 1 0)
                     (buffer-name buffer)))))

(defun popbuf-frame--shown-buffer ()
  "Return the buffer in the child frame's window, or nil."
  (when-let* ((window (popbuf-frame--window)))
    (window-buffer window)))

(defun popbuf-frame--buffer-to-show (key)
  "Return the buffer `popbuf-frame' shows for KEY with no spec.
That is the shown buffer if it is a tab of KEY, else KEY's first tab.  If
the tab from `popbuf-frame-default-buffer' is missing, e.g. after it was
killed, add it first."
  (let ((tabs (popbuf-frame--key-buffers key))
        (shown (popbuf-frame--shown-buffer)))
    ;; Add the default, unless it is a tab already or a shown tab is
    ;; toggled off.
    (unless (or (and (memq shown tabs) (popbuf-frame--showing-p shown))
                (and tabs
                     (not (buffer-local-value 'popbuf-frame--pinned (car tabs)))))
      (when-let* ((buffer (and popbuf-frame-default-buffer
                               (popbuf--resolve popbuf-frame-default-buffer))))
        (with-current-buffer buffer
          (setq popbuf-frame--key key))
        (push buffer tabs)))
    (if (memq shown tabs) shown (car tabs))))

(defun popbuf-frame--window ()
  "Return the window of the live popbuf-frame child frame, or nil."
  (when-let* ((child-frame (popbuf-frame--live-child-frame)))
    ;; Main, not root: a side window, e.g. a transient's, splits the root.
    (window-main-window child-frame)))

(defun popbuf-frame--kill-buffer-update ()
  "Unpin the buffer being killed and display the tabs anew.
A shown tab is replaced by its neighbor first, so the child frame is not
deleted with it.  Not the default buffer: killing it closes the child
frame, and `popbuf-frame' shows a new one.  On `kill-buffer-hook'."
  (when popbuf-frame--key
    (when-let* ((popbuf-frame--pinned)
                (buffer (current-buffer))
                ((eq buffer (popbuf-frame--shown-buffer)))
                (neighbor (popbuf--neighbor-tab buffer (popbuf-frame--tabs))))
      (popbuf--switch-to-tab (popbuf-frame--window) neighbor))
    (kill-local-variable 'popbuf-frame--key)
    (tab-line-force-update t)))

(defun popbuf-frame--live-child-frame ()
  "Return the live popbuf-frame child frame, or nil."
  (seq-find (lambda (frame)
              (eq (frame-parameter frame 'share-child-frame) 'popbuf-frame))
            (frame-list)))

(defun popbuf-frame--live-parent-frame ()
  "Return the parent frame of the popbuf-frame child frame, or nil."
  (when-let* ((child-frame (popbuf-frame--live-child-frame)))
    (frame-parent child-frame)))

(defun popbuf-frame--showing-p (buffer)
  "Return non-nil if the child frame is visible and shows BUFFER."
  (and (eq buffer (popbuf-frame--shown-buffer))
       (frame-visible-p (popbuf-frame--live-child-frame))))

(defun popbuf-frame--focus-parent-frame ()
  "Give input focus to the child frame's live parent frame, if any."
  (when-let* ((parent-frame (popbuf-frame--live-parent-frame)))
    (select-frame-set-input-focus parent-frame)))

(defun popbuf-frame--hide (&optional keep-focus)
  "Make the child frame invisible and bury its buffer.
Return focus to its parent frame unless KEEP-FOCUS is non-nil."
  (bury-buffer (popbuf-frame--shown-buffer))
  (make-frame-invisible (popbuf-frame--live-child-frame))
  (unless keep-focus
    (popbuf-frame--focus-parent-frame)))

(defun popbuf-frame--hide-on-leave (_frame)
  "Hide the visible child frame once a window outside it is selected.
On `window-selection-change-functions'.  The minibuffer window, which is
the parent frame's, does not count."
  (when-let* ((child-frame (popbuf-frame--live-child-frame)))
    (unless (or (not (frame-visible-p child-frame))
                (eq (selected-frame) child-frame)
                (window-minibuffer-p))
      ;; The user already moved focus.
      (popbuf-frame--hide t))))

(defun popbuf-frame--restore-parent-focus (deleted-frame)
  "Focus the parent frame when DELETED-FRAME is the popbuf-frame child frame.
On `delete-frame-functions'."
  (when (eq deleted-frame (popbuf-frame--live-child-frame))
    (popbuf-frame--focus-parent-frame)))

(defun popbuf-frame--fit (child-frame parameters)
  "Apply PARAMETERS to CHILD-FRAME, setting only changed ones, and center it.
Runs on every showing: the parent may have been resized meanwhile."
  (modify-frame-parameters
   child-frame
   (seq-remove (lambda (parameter)
                 (or (memq (car parameter)
                           '(parent-frame minibuffer visibility
                             auto-hide-function share-child-frame))
                     (equal (frame-parameter child-frame (car parameter))
                            (cdr parameter))))
               (seq-uniq parameters (lambda (a b) (eq (car a) (car b))))))
  ;; Not `left' and `top' floats: unsupported on text terminals, see
  ;; (info "(elisp) Position Parameters").
  (let ((parent-frame (frame-parent child-frame)))
    (set-frame-position
     child-frame
     (max 0 (/ (- (frame-pixel-width parent-frame)
                  (frame-pixel-width child-frame))
               2))
     (max 0 (/ (- (frame-pixel-height parent-frame)
                  (frame-pixel-height child-frame))
               2)))))

(defun popbuf-frame--refuse-split (&rest _)
  "Refuse to split a child frame's window.
Set as the `split-window' window parameter."
  (user-error "Cannot split a popbuf-frame window"))

(defun popbuf-frame--display (parent-frame buffer parameters window-parameters)
  "Show BUFFER in PARENT-FRAME's child frame, fit it and focus it.
Create the child frame with PARAMETERS if there is none.  Give its
window WINDOW-PARAMETERS."
  (let* ((display-buffer-overriding-action
          `(display-buffer-in-child-frame
            (child-frame-parameters
             ;; First match wins: reserved parameters go first.
             (share-child-frame . popbuf-frame)
             (minibuffer . ,(minibuffer-window parent-frame))
             (visibility . nil)
             ;; Else `frame-auto-hide-function' (`iconify-frame'), a
             ;; no-op on a child frame.
             (auto-hide-function . popbuf-frame-hide)
             ,@parameters)
            ;; `unsplittable' only stops `display-buffer'; this stops
            ;; `split-window'.
            (window-parameters ,@window-parameters
                               (split-window . popbuf-frame--refuse-split))
            (inhibit-switch-frame . t)))
         (window (with-selected-frame parent-frame
                   (display-buffer buffer)))
         (child-frame (window-frame window)))
    ;; `display-buffer' dedicates only a window it made.
    (set-window-dedicated-p window t)
    ;; `auto-hide-function' is skipped when Emacs deletes the frame
    ;; itself, e.g. as its last buffer is killed.
    (add-hook 'delete-frame-functions #'popbuf-frame--restore-parent-focus)
    (add-hook 'window-selection-change-functions #'popbuf-frame--hide-on-leave)
    (add-hook 'kill-buffer-hook #'popbuf-frame--kill-buffer-update)
    (popbuf--install)
    (popbuf-frame--fit child-frame parameters)
    ;; Raising, it also makes CHILD-FRAME visible.
    (select-frame-set-input-focus child-frame)))


(defun popbuf-frame--tabs ()
  "Return the tabs of the popbuf-frame's key, or nil.
The key is set by `popbuf-frame' without a spec."
  (when-let* ((window (popbuf-frame--window))
              (key (window-parameter window 'popbuf-frame-key)))
    (popbuf-frame--key-buffers key)))

;;;###autoload
(defun popbuf-frame-pin ()
  "Pin or unpin the current buffer as a popbuf-frame tab of its key.
See `popbuf-key-function'.  Unpinning hides the popbuf-frame if it shows
the buffer.  A pin lasts until the buffer is killed."
  (interactive)
  ;; Before `popbuf-frame--hide' makes the parent frame's buffer current.
  (let ((name (buffer-name)))
    (if popbuf-frame--key
        (progn
          (kill-local-variable 'popbuf-frame--key)
          (kill-local-variable 'popbuf-frame--pinned)
          (tab-line-force-update t)
          ;; Before the message: it goes to the parent frame's echo area.
          (when (popbuf-frame--showing-p (current-buffer))
            (popbuf-frame--hide))
          (message "popbuf-frame: unpinned buffer `%s'" name))
      (setq popbuf-frame--key (popbuf--key)
            popbuf-frame--pinned t)
      (tab-line-force-update t)
      (message "popbuf-frame: pinned buffer `%s'" name))))

;;;###autoload
(defun popbuf-frame-delete ()
  "Delete the popbuf-frame child frame instead of hiding it.
`popbuf-frame' recreates it on its next call."
  (interactive)
  (when-let* ((child-frame (popbuf-frame--live-child-frame)))
    (delete-frame child-frame)))

;;;###autoload
(defun popbuf-frame (&optional spec parameters)
  "Toggle the popbuf-frame child frame showing SPEC.
SPEC is a buffer, a buffer name, or a function returning one; a function
is called inside `save-window-excursion'.  Without SPEC, show a tab of the
current key: the buffer that the child frame has, if it is a tab, else
the first tab, that of `popbuf-frame-default-buffer' if it is set.
Return the buffer if shown, nil if hidden.

PARAMETERS override `popbuf-frame-parameters' for this call."
  (interactive)
  (let* ((key (unless spec (popbuf--key)))
         (parameters (append parameters popbuf-frame-parameters))
         (window-parameters (popbuf--window-parameters parameters))
         (parameters (assq-delete-all 'window-parameters
                                      (copy-sequence parameters)))
         (parent-frame (or (popbuf-frame--live-parent-frame) (selected-frame)))
         ;; Parent selected: a provider's window side effects must land
         ;; there, not on the child frame.
         (buffer (with-selected-frame parent-frame
                   (if spec
                       (popbuf--resolve spec)
                     (popbuf-frame--buffer-to-show key)))))
    (unless (buffer-live-p buffer)
      (user-error "popbuf-frame: the spec gives no buffer"))
    (cond
     ((popbuf-frame--showing-p buffer)
      (popbuf-frame--hide)
      nil)
     (t
      ;; The window is reused: drop the last showing's parameters.
      (when-let* ((window (popbuf-frame--window)))
        (dolist (name (window-parameter window 'popbuf-frame-window-parameters))
          (set-window-parameter window name nil)))
      (popbuf-frame--display
       parent-frame buffer parameters
       `(,@window-parameters
         (popbuf-frame-window-parameters . ,(mapcar #'car window-parameters))
         (popbuf-frame-key . ,key)
         (popbuf-tabs . popbuf-frame--tabs)))
      buffer))))

;;;###autoload
(defun popbuf-frame-hide ()
  "Hide the popbuf-frame child frame if it is visible."
  (interactive)
  (when-let* ((child-frame (popbuf-frame--live-child-frame))
              ((frame-visible-p child-frame)))
    (popbuf-frame--hide)))

(defvar popbuf-frame-mode-line-format '(:eval (popbuf-frame-mode-line-format))
  "Mode line construct marking a buffer pinned by `popbuf-frame-pin'.
Put it into `mode-line-format'.")
(put 'popbuf-frame-mode-line-format 'risky-local-variable t)

(defun popbuf-frame-mode-line-format ()
  "Return `popbuf-frame-mode-line-pin' in a pinned buffer, else nil."
  (when popbuf-frame--pinned
    (concat " "
            (propertize popbuf-frame-mode-line-pin
                        'face 'popbuf-frame-mode-line
                        'help-echo "popbuf-frame: pinned"))))

(provide 'popbuf-frame)
;;; popbuf-frame.el ends here
