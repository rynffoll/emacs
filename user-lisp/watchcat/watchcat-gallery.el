;;; watchcat-gallery.el --- Sprites and animations of watchcat -*- lexical-binding: t; -*-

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

;; `watchcat-gallery' shows all sprites of `watchcat-sprites' and all their
;; animations, also the disabled ones.
;; `g' draws it again, for a new width or theme.

;;; Code:

(require 'watchcat)

(defconst watchcat-gallery-animations
  '((:status working :label "supervisor, with a halo" :task code :halo t)
    (:status working :label "cable" :task code)
    (:status working :label "graph" :task think)
    (:status working :label "repair" :task repair :disabled t)
    (:status working :label "helpers" :task helpers :disabled t)
    (:status done :label "check mark")
    (:status done :label "walk" :motion walk :disabled t)
    (:status blocked :label "exclamation mark")
    (:status error :label "cross and sparks")
    (:status idle :label "sleep")
    (:status idle :label "sleepy, at point" :selected t)
    (:status idle :label "fall asleep, wake up" :motion sleep))
  "Rows of the gallery, a list of plists.
:task is that of a working actor.  With the :motion `walk' or `sleep', the
home or the status changes.  With :selected, the actors are selected.
With :halo, they have the halo of the supervisor.
The yard does not use an animation that is :disabled.")

(defconst watchcat-gallery-colors
  '("blue" "green" "purple" "red")
  "Colors of the sprites, in the order of `watchcat-sprites'.")

(defvar-local watchcat-gallery--rows nil
  "The `watchcat-gallery-animations', each with its :scene and :position.")

(defun watchcat-gallery--specs (status &optional animation)
  "Return the actor specs of all sprites in STATUS.
ANIMATION, a plist, has the other keys of the specs."
  (cl-loop for (name) in watchcat-sprites
           for color in watchcat-gallery-colors
           collect `( :id ,name :sprite ,name :status ,status
                      :color ,(watchcat--body-color color)
                      :status-color ,(watchcat--status-color status)
                      ,@animation)))

(defun watchcat-gallery--selected (row)
  "Return the ids of the selected actors of ROW."
  (and (plist-get row :selected) (mapcar #'car watchcat-sprites)))

(defun watchcat-gallery--step (row)
  "Step the scene of ROW, and draw it if it changed."
  (let* ((scene (plist-get row :scene))
         (selected (watchcat-gallery--selected row))
         (frame (watchcat-scene-frame scene)))
    (pcase (plist-get row :motion)
      ('walk
       (when (= (mod frame 70) 0)
         (dolist (actor (watchcat-scene-actors scene))
           (incf (watchcat-scene-actor-home actor)
                 (if (= (mod frame 140) 0) -20 20)))))
      ('sleep
       (when (= (mod frame 80) 0)
         (watchcat-scene-set-actors
          scene (watchcat-gallery--specs
                 (if (= (mod frame 160) 0) 'done 'idle)
                 row)))))
    (when (watchcat-scene-step scene selected)
      (watchcat-scene-draw scene selected))))

(defun watchcat-gallery--step-window (window)
  "Step the rows that WINDOW shows."
  (dolist (row watchcat-gallery--rows)
    (when (pos-visible-in-window-p (plist-get row :position) window t)
      (watchcat-gallery--step row))))

(defun watchcat-gallery--header (scene)
  "Return a header line with the name of each actor of SCENE above it."
  (cl-loop for actor in (watchcat-scene-actors scene)
           for name = (propertize (symbol-name (watchcat-scene-actor-id actor))
                                  'face 'bold)
           for center = (* (watchcat-scene-scale scene)
                           (+ (watchcat-scene-actor-home actor)
                              (/ watchcat-sprites-width 2)))
           for left = (- center (/ (string-pixel-width name) 2))
           collect (propertize " " 'display `(space :align-to (+ left (,left))))
           collect name))

(defun watchcat-gallery--render (width)
  "Render the gallery in the current buffer for WIDTH pixels."
  (let* ((inhibit-read-only t)
         (specs (watchcat-gallery--specs 'done))
         (scale (max 1 (min watchcat-scale
                            (/ width (watchcat-scene-min-width specs)))))
         (background (watchcat--hex (face-background 'default nil t))))
    (watchcat--flush-scenes
     (mapcar (lambda (row) (plist-get row :scene)) watchcat-gallery--rows))
    (erase-buffer)
    (setq watchcat-gallery--rows
          (cl-loop
           for animation in watchcat-gallery-animations
           for scene = (watchcat-scene-create width scale background)
           do (watchcat-scene-set-actors
               scene (watchcat-gallery--specs (plist-get animation :status)
                                              animation))
           (insert (propertize (format "%s:" (plist-get animation :status))
                               'face 'bold)
                   " " (plist-get animation :label)
                   (if (plist-get animation :disabled)
                       (propertize " (disabled)" 'face '(shadow bold))
                     "")
                   "\n")
           collect `(:scene ,scene :position ,(point) ,@animation)
           do (insert (propertize " " 'display (watchcat-scene-image scene))
                      "\n\n")))
    (dolist (row watchcat-gallery--rows)
      (watchcat-scene-draw (plist-get row :scene)
                           (watchcat-gallery--selected row)))
    (setq header-line-format
          (watchcat-gallery--header
           (plist-get (car watchcat-gallery--rows) :scene)))
    (goto-char (point-min))))

(defun watchcat-gallery--revert (&rest _)
  "Render the gallery again, for `revert-buffer-function'."
  (watchcat-gallery--render
   (window-body-width (get-buffer-window nil t) t)))

(define-derived-mode watchcat-gallery-mode special-mode "Gallery"
  "Major mode of `watchcat-gallery'."
  :interactive nil
  (setq-local revert-buffer-function #'watchcat-gallery--revert
              watchcat--step-function #'watchcat-gallery--step-window
              ;; The scenes keep megabytes.
              quit-window-kill-buffer t)
  (add-hook 'window-buffer-change-functions #'watchcat--start nil t))

;;;###autoload
(defun watchcat-gallery ()
  "Show all sprites and animations of the yard."
  (interactive)
  (unless (display-graphic-p)
    (user-error "The gallery needs a graphical display"))
  (let ((buffer (get-buffer-create "*watchcat-gallery*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'watchcat-gallery-mode)
        (watchcat-gallery-mode)))
    (pop-to-buffer-same-window buffer)
    (revert-buffer)))

(provide 'watchcat-gallery)
;;; watchcat-gallery.el ends here
