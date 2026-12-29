;;; watchcat.el --- An agent that watches the agents -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "32.1") (agents "0.1") (tab-bar-project "0.1") (tab-bar-status "0.1") (tab-bar-tree-agents "0.1"))
;; Keywords: tools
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

;; `watchcat' selects a tab of its own with two windows:
;;
;; - the yard above the tree of `tab-bar-tree-agents'.  The yard shows the
;;   sessions as think tanks in the color of their tabs, posed by their
;;   status.  The sessions of a tab or a tab group stand together.  The
;;   sessions of a repository have the same sprite;
;; - the cat, an agent session in `watchcat-directory'.  Ask it about the
;;   others.  In the yard, it is a tachikoma with a halo.
;;
;; `watchcat-gallery' shows all sprites and animations.
;;
;; The directory holds the character and the rules of the cat in SOUL.md,
;; and its memory in MEMORY.md.  CLAUDE.md and AGENTS.md point to them.
;;
;; The cat reads the state of the sessions with `watchcat-report',
;; through `emacsclient'.  Nothing here writes to another session.
;;
;; In the yard, the sessions of the line at point have a colored shadow,
;; and open their eyes if they sleep.  A click on one goes to its line.

;;; Code:

(require 'agents)
(require 'cl-lib)
(require 'color)
(require 'tab-bar)
(require 'tab-bar-project)
(require 'tab-bar-status)
(require 'tab-bar-tree-agents)
(require 'watchcat-scene)
(require 'watchcat-sprites)

(defgroup watchcat nil
  "An agent that watches the agents."
  :group 'tools
  :prefix "watchcat-")

(defcustom watchcat-directory
  (file-name-directory (locate-library "watchcat"))
  "Directory of the cat's session and its SOUL.md.
It must be the root of a project, see `project-vc-extra-root-markers'.
The default is that of this package."
  :type 'directory
  :group 'watchcat)

(defcustom watchcat-backend nil
  "Agent of the cat, one of `agents-backends'.
If nil, use `agents-default-backend'."
  :type '(choice (const :tag "Default" nil) symbol)
  :group 'watchcat)

(defcustom watchcat-scale 2
  "Largest size of an art pixel, in screen pixels.
It is smaller if the sessions do not fit in a row."
  :type 'natnum
  :group 'watchcat)

(defcustom watchcat-quiet-times '((working . 600) (blocked . 300))
  "Alist of (STATUS . SECONDS), limits for the quiet time of a session.
`watchcat-report' marks a session in STATUS that is quiet for longer.
A session is quiet while its transcript has no new entries.  A long
command is quiet too."
  :type '(alist :key-type symbol :value-type natnum)
  :group 'watchcat)


;;; Sessions

(defun watchcat--directory ()
  "Return `watchcat-directory' in the form kept in a session."
  (file-name-as-directory (expand-file-name watchcat-directory)))

(defun watchcat--session ()
  "Return the session of the cat, or nil."
  (car (agents-sessions (cons 'transient (watchcat--directory)))))

(defun watchcat--cat-p (row)
  "Return non-nil if ROW is a session in the cat's directory."
  (equal (agents-session-directory
          (agents-buffer-session (plist-get row :buffer)))
         (watchcat--directory)))

(defun watchcat--quiet (row)
  "Return the seconds ROW is quiet if that is too long, else nil.
See `watchcat-quiet-times'."
  (when-let* ((limit (alist-get (plist-get row :status) watchcat-quiet-times))
              (time (plist-get (plist-get row :data) :time))
              (seconds (float-time (time-since time)))
              ((> seconds limit)))
    seconds))

(defun watchcat--state (row)
  "Return the status of ROW as text, with its quiet time if too long."
  (concat (symbol-name (plist-get row :status))
          (and-let* ((seconds (watchcat--quiet row)))
            (format ", quiet %dm" (/ seconds 60)))))

;;;###autoload
(defun watchcat-report ()
  "Return the state of all sessions except the cat's, as a list of plists.
The cat runs: emacsclient --eval \"(watchcat-report)\"."
  (mapcar
   (lambda (row)
     (let ((session (agents-buffer-session (plist-get row :buffer)))
           (data (plist-get row :data)))
       (list :session (buffer-name (plist-get row :buffer))
             :agent (agents-session-backend session)
             :directory (agents-session-directory session)
             :state (watchcat--state row)
             :message (plist-get row :message)
             :title (plist-get data :title)
             :prompt (plist-get data :prompt)
             :branch (plist-get data :branch)
             :events (mapcar (pcase-lambda (`(,time ,status ,tool ,label))
                               (format "%s %s %s %s" time status
                                       (or tool "") (or label "")))
                             (plist-get data :events)))))
   (seq-remove #'watchcat--cat-p (tab-bar-tree-agents-collect-rows))))


;;; Yard

(defconst watchcat--buffer-name "*watchcat*"
  "Base name of the yard buffers, see `tab-bar-tree-agents-render'.")

(defvar-local watchcat--timer nil
  "Timer that animates the buffer, while a window shows it.")

(defvar-local watchcat--step-function #'watchcat--step-yard
  "Function that steps and draws the scenes that a window, its argument, shows.")

(defvar-local watchcat--overlay nil
  "Overlay that shows the yard above the tree.")

(defvar-local watchcat--scenes nil
  "Scenes of the yard, a row of sessions each.")

(defvar-local watchcat--scenes-key nil
  "What `watchcat--scenes' were made for, see `watchcat--update-scenes'.")

(defvar-local watchcat--selected nil
  "Sessions selected in the last draw of the yard.")

(defun watchcat--hex (color)
  "Return COLOR, a name or a hex string, as \"#rrggbb\"."
  (apply #'color-rgb-to-hex (append (color-name-to-rgb color) '(2))))

(defun watchcat--tab-color (row)
  "Return the color of the tab of ROW, or that of the `shadow' face."
  (or (tab-bar-tree-agents-tab-color row)
      (face-foreground 'shadow nil 'default)))

(defun watchcat--body-color (color)
  "Return a soft color with the hue of COLOR, as \"#rrggbb\".
The color of a tab is for text: strong, and dark or light as the theme
needs.  A body has the same lightness in all themes."
  (pcase-let ((`(,hue ,saturation ,_)
               (apply #'color-rgb-to-hsl (color-name-to-rgb color))))
    (apply #'color-rgb-to-hex
           (append (color-hsl-to-rgb hue (min saturation 0.5) 0.5) '(2)))))

(defun watchcat--status-color (status)
  "Return the color of STATUS in `tab-bar-status-alist', as \"#rrggbb\"."
  (watchcat--hex
   (face-foreground (or (nth 2 (assq status tab-bar-status-alist)) 'default)
                    nil 'default)))

(defun watchcat--sprite (directory)
  "Return the sprite of the sessions in DIRECTORY.
It is the same for all working trees of a repository."
  (let ((name (tab-bar-project-group-by-repository (cons 'transient directory))))
    ;; Not `sxhash-equal': it is not stable across Emacs versions.
    (car (nth (mod (string-to-number (substring (md5 name) 0 8) 16)
                   (length watchcat-sprites))
              watchcat-sprites))))

(defun watchcat--group (row)
  "Return the tab group of ROW, else its tab number, or nil."
  (or (and-let* ((tab (plist-get row :tab)))
        (funcall tab-bar-tab-group-function tab))
      (plist-get row :i)))

(defun watchcat--spec (row)
  "Return the actor spec of ROW, see `watchcat-scene-set-actors'."
  (let ((buffer (plist-get row :buffer))
        (status (plist-get row :status))
        (cat (watchcat--cat-p row)))
    (list :id buffer
          :halo cat
          :sprite (if cat
                      'tachikoma
                    (watchcat--sprite (agents-session-directory
                                       (agents-buffer-session buffer))))
          :group (watchcat--group row)
          :status status
          :color (watchcat--body-color (watchcat--tab-color row))
          :status-color (watchcat--status-color status))))

(defvar-keymap watchcat-yard-map
  :doc "Keymap of the yard, above that of the tree."
  ;; Else the press starts a region, and the click extends it.
  "<down-mouse-1>" #'ignore
  "<mouse-1>" #'watchcat-select-at-mouse
  ;; A click that moved a bit.
  "<drag-mouse-1>" #'watchcat-select-at-mouse)

(defun watchcat--flush-scenes (scenes)
  "Remove the images of SCENES from the image cache."
  ;; The cache keeps megabytes for minutes.
  (dolist (scene scenes)
    (image-flush (watchcat-scene-image scene) t)))

(defun watchcat--update-scenes (specs width)
  "Update `watchcat--scenes' for the actors SPECS in WIDTH pixels.
Use the largest scale, up to `watchcat-scale', that fits all actors in
one row.  If none fits, use scale 1 and more rows."
  (let* ((needed (watchcat-scene-min-width specs))
         (scale (max 1 (min watchcat-scale (/ width (max 1 needed)))))
         (count (ceiling (* scale needed) width))
         (background (watchcat--hex (face-background 'default nil t)))
         (key (list width scale count background)))
    (unless (equal key watchcat--scenes-key)
      (watchcat--flush-scenes watchcat--scenes)
      (setq watchcat--scenes-key key
            watchcat--scenes
            (cl-loop repeat count
                     collect (watchcat-scene-create width scale background)))
      (overlay-put watchcat--overlay 'before-string
                   (concat
                    (mapconcat (lambda (scene)
                                 (concat (propertize " "
                                                     'display (watchcat-scene-image scene)
                                                     'watchcat-scene scene
                                                     'keymap watchcat-yard-map)
                                         (propertize "\n" 'face 'default)))
                               watchcat--scenes)
                    (propertize "\n" 'face 'default))))
    (when specs
      (cl-loop for scene in watchcat--scenes
               for part in (seq-partition specs (ceiling (length specs) count))
               do (watchcat-scene-set-actors scene part)))))

(defun watchcat--sessions-at (position)
  "Return the sessions of the line at POSITION, as a list of buffers.
On the line of a tab or a group, these are all its sessions."
  (save-excursion
    (goto-char position)
    (if-let* ((session (get-text-property (pos-bol) 'tab-bar-tree-agents-session)))
        (list session)
      (pcase-let* ((`(,kind . ,key) (get-text-property (pos-bol) 'tab-bar-tree))
                   (row-key (pcase kind
                              ('tab (lambda (row) (plist-get row :i)))
                              ('group #'watchcat--group))))
        (when row-key
          (seq-keep (lambda (row)
                      (and (equal (funcall row-key row) key)
                           (plist-get row :buffer)))
                    tab-bar-tree-agents-rows))))))

(defun watchcat--session-position (session)
  "Return the position of the line of SESSION, a buffer, or nil.
If it has none, return that of its tab or of its folded group."
  (or (text-property-any (point-min) (point-max)
                         'tab-bar-tree-agents-session session)
      (save-excursion
        (goto-char (point-min))
        ;; The last one: the line of a tab is after that of its group.
        (cl-loop until (eobp)
                 when (memq session (watchcat--sessions-at (point)))
                 maximize (point)
                 do (forward-line 1)))))

(defun watchcat--focus-p ()
  "Return non-nil if a graphical frame of Emacs has the focus."
  ;; The focus can be in a child frame.  A hidden one can keep its state.
  (seq-some (lambda (frame)
              (and (display-graphic-p frame) (frame-focus-state frame)))
            (visible-frame-list)))

(defun watchcat--step-yard (window)
  "Step the scenes of the yard in WINDOW, and draw those that changed."
  (let* ((selected (watchcat--sessions-at (window-point window)))
         (new (not (equal selected watchcat--selected))))
    (setq watchcat--selected selected)
    (dolist (scene watchcat--scenes)
      (when (or (watchcat-scene-step scene selected) new)
        (watchcat-scene-draw scene selected)))))

(defun watchcat--animate (buffer)
  "Call `watchcat--step-function' in BUFFER for a frame of its animation.
Without the focus, skip the frame.  Without a window, stop the timer;
`watchcat--start' starts it again."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq watchcat--timer nil)
      (when-let* ((window (get-buffer-window buffer t)))
        (when (and (watchcat--focus-p)
                   (display-graphic-p (window-frame window))
                   (eq (frame-visible-p (window-frame window)) t))
          (funcall watchcat--step-function window))
        (watchcat--start)))))

(defun watchcat--start (&rest _)
  "Animate the current buffer, for `window-buffer-change-functions'."
  (unless watchcat--timer
    ;; A late repeating timer runs again at once, and can block Emacs.
    (setq watchcat--timer (run-with-timer (if (watchcat--focus-p) 0.04 0.5) nil
                                          #'watchcat--animate (current-buffer)))))

(defvar-keymap watchcat-mode-map
  :doc "Keymap of `watchcat-mode'."
  ;; The yard stays in its tab.
  "<remap> <quit-window>" #'ignore)

(define-minor-mode watchcat-mode
  "Minor mode of an agent tree with a yard above it."
  :lighter nil
  :interactive nil
  (when watchcat-mode
    (setq-local tab-bar-tree-render-function #'watchcat-render
                desktop-save-buffer #'tab-bar-tree-desktop-save-buffer)
    (setq default-directory (watchcat--directory))
    ;; The tree has no mode line; here a window is below it.
    (kill-local-variable 'mode-line-format)
    (hl-line-mode 1)
    ;; desktop.el sets the mode again.
    (unless watchcat--overlay
      (setq watchcat--overlay (make-overlay (point-min) (point-min))))
    (add-hook 'window-buffer-change-functions #'watchcat--start nil t)))

(defun watchcat--render-yard ()
  "Render the yard of the current buffer, if a window shows it."
  (when-let* ((window (get-buffer-window nil 'visible))
              ((display-graphic-p (window-frame window))))
    (watchcat--update-scenes (mapcar #'watchcat--spec tab-bar-tree-agents-rows)
                             (window-body-width window t))
    (setq watchcat--selected (watchcat--sessions-at (window-point window)))
    (dolist (scene watchcat--scenes)
      (watchcat-scene-draw scene watchcat--selected))))

;;;###autoload
(defun watchcat-render ()
  "Render the yard and the tree of the selected frame.
Return their buffer."
  (with-current-buffer (tab-bar-tree-agents-render watchcat--buffer-name)
    (unless watchcat-mode
      (watchcat-mode))
    (watchcat--render-yard)
    (current-buffer)))

(defun watchcat-select-at-mouse (event)
  "Go to the line of the session at EVENT in the yard."
  (interactive "e")
  (let* ((position (event-start event))
         (window (posn-window position)))
    (with-current-buffer (window-buffer window)
      (when-let* ((scene (mouse-posn-property position 'watchcat-scene))
                  (session (watchcat-scene-id-at
                            scene (car (posn-object-x-y position))))
                  (line (watchcat--session-position session)))
        (select-window window)
        (goto-char line)))))


;;; Tab

;;;###autoload
(defun watchcat ()
  "Select the tab with the yard and the cat, starting the cat if needed."
  (interactive)
  (let ((directory (watchcat--directory))
        (session (watchcat--session)))
    (tab-bar-project-select directory)
    (pop-to-buffer (watchcat-render) '(display-buffer-full-frame) t)
    ;; Before the cat starts, so that its terminal has the final size.
    (select-window (split-window-below (round (* 0.6 (window-total-height)))))
    (if session
        (switch-to-buffer (agents-session-buffer session) nil t)
      (agents-new nil nil watchcat-backend))
    (tab-bar-tree-agents-update)))

(provide 'watchcat)
;;; watchcat.el ends here
