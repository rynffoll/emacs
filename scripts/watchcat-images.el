;;; watchcat-images.el --- Draw the images of watchcat -*- lexical-binding: t; -*-

;;; Commentary:

;; Draws watchcat.gif and gallery.gif in user-lisp/watchcat/images/, with
;; ImageMagick.  Run it in batch, e.g. with `make images'.

;;; Code:

(require 'cl-lib)
(require 'watchcat-scene)

(defconst watchcat-images--directory
  (expand-file-name "../user-lisp/watchcat/images/"
                    (file-name-directory load-file-name)))

(defconst watchcat-images--colors
  '((working . "#6d5000") (done . "#006800") (blocked . "#a0132f")
    (error . "#a60000") (idle . "#595959"))
  "Alist of (STATUS . COLOR) for the signs in the eyes.")

(defconst watchcat-images--yard
  '((tachikoma working "#a441bd" 1 :task code :halo t)
    (fuchikoma working "#bf3f3f" 2 :task think)
    (fuchikoma done "#bf3f3f" 2)
    (uchikoma blocked "#3f6ebf" 3)
    (logicoma error "#3f9a4c" 4)
    (tachikoma idle "#bf7a3f" 5))
  "Actors of the yard, as (SPRITE STATUS COLOR GROUP . KEYS).")

(defconst watchcat-images--gallery
  (cl-loop for (status . keys) in '((working :task think) (done)
                                    (blocked) (error) (idle))
           collect
           (cl-loop for sprite in '(tachikoma logicoma uchikoma fuchikoma)
                    for color in '("#3f6ebf" "#3f9a4c" "#a441bd" "#bf3f3f")
                    for group from 0
                    collect `(,sprite ,status ,color ,group ,@keys)))
  "Rows of the gallery, a list of actors each.
The yard shows a cable; here, it makes the image too large.")

(defun watchcat-images--scene (width actors)
  "Return a scene WIDTH art pixels wide with ACTORS."
  (let ((scene (watchcat-scene-create width 1 "#ffffff")))
    (watchcat-scene-set-actors
     scene
     (cl-loop for (sprite status color group . keys) in actors
              for id from 0
              collect `( :id ,id :sprite ,sprite :status ,status
                         :color ,color :group ,group
                         :status-color ,(alist-get status watchcat-images--colors)
                         ,@keys)))
    scene))

(defun watchcat-images--insert-frame (scenes)
  "Insert a PPM image of SCENES, one below the other."
  (insert (format "P6 %d %d 255\n"
                  (watchcat-scene-width (car scenes))
                  (apply #'+ (mapcar #'watchcat-scene-height scenes))))
  (dolist (scene scenes)
    (cl-loop for pixel across (watchcat-scene-data scene)
             do (insert (logand (ash pixel -16) 255)
                        (logand (ash pixel -8) 255)
                        (logand pixel 255)))))

(defun watchcat-images--draw (name width rows frames step)
  "Draw ROWS of actors, WIDTH art pixels wide, to file NAME.
The image has each STEP-th of FRAMES frames."
  (random name)
  (let ((scenes (mapcar (lambda (actors) (watchcat-images--scene width actors))
                        rows))
        (coding-system-for-write 'binary))
    ;; Until the cables are in.
    (dotimes (_ 72)
      (mapc #'watchcat-scene-step scenes))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (dotimes (_ (/ frames step))
        (dolist (scene scenes)
          (dotimes (_ step)
            (watchcat-scene-step scene))
          (watchcat-scene-draw scene))
        (watchcat-images--insert-frame scenes))
      (unless (eq 0 (call-process-region
                     nil nil "magick" nil nil nil
                     "-delay" (number-to-string (* 4 step)) "-loop" "0"
                     ;; `-layers optimize' changes the colors.
                     "ppm:-" "-layers" "OptimizeTransparency"
                     "+dither" "-colors" "255" "-sample" "200%"
                     (expand-file-name name watchcat-images--directory)))
        (error "ImageMagick failed for %s" name)))))

(watchcat-images--draw "watchcat.gif" 600 (list watchcat-images--yard) 144 1)
(watchcat-images--draw "gallery.gif" 400 watchcat-images--gallery 72 3)

;;; watchcat-images.el ends here
