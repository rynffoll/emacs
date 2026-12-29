;;; watchcat-sprites.el --- Pixel art for watchcat -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "32.1"))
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

;; Sprites in the style of the think tanks of Ghost in the Shell.
;;
;; A sprite is a plist:
;;
;;   :parts   the parts from back to front, see below
;;   :eyes    (X Y SIZE) of each eye; SIZE is 0 for big, 1 for small
;;   :plug    (X Y) of the place where a cable holds on to the body
;;
;; A part is (KIND PHASE X Y . ROWS).  X and Y are its place in the
;; sprite.  KIND is `pod', `head', `arms' or `leg'.  A leg with a PHASE
;; walks, and is that many pixels of the way ahead of the first.  One
;; without a PHASE rolls, and does not bend.
;;
;; The pixels are in sheets, images/NAME.xpm, one for each sprite.  A
;; sheet is a row of equal cells, with one part in each cell.  The cells
;; are in the order of the parts in `watchcat-sprites--layout'.  A cell is
;; as big as a sprite, and the part is at its X and Y in the cell.
;;
;; Emacs shows a sheet as an image.  Type `C-c C-c' to see its text.
;; A character of the text is a pixel:
;;
;;   H L M  lights     B  body       S T D  shadows    O  outline
;;   E  white      K  black      R  lamp       W  joint
;;   G  metal      Y  searchlight   C  green lamp         .  nothing
;;   Q V  white of an eye       P  pupil           A  arc of a closed eye
;;   I  pupil on that arc
;;
;; The character X is only in `watchcat-sprites-eye-glyphs', for the
;; sign of a status in an eye.  The colors in a sheet are only for the
;; view.  The scene gives each character its color.
;;
;; The sprites face left.

;;; Code:

(require 'cl-lib)

(defconst watchcat-sprites-width 64
  "Width of a sprite in art pixels.")

(defconst watchcat-sprites-height 56
  "Height of a sprite in art pixels.")


;;; Sheets

(defconst watchcat-sprites--layout
  '((tachikoma
     :cells ((leg 8) (leg 0) (pod nil) (leg 0) (head nil) (leg 8)
             (arms nil) (head nil))
     :eyes ((10 17 1) (15 23 0) (33 21 1))
     :plug (51 21))
    (logicoma
     :cells ((head nil) (leg nil) (leg nil) (head nil) (arms nil) (leg nil))
     :eyes ((19 15 0))
     :plug (40 15))
    (uchikoma
     :cells ((leg 8) (leg 0) (pod nil) (leg 0) (head nil) (leg 8)
             (arms nil) (head nil))
     :eyes ((16 24 0))
     :plug (53 17))
    (fuchikoma
     :cells ((leg 8) (leg 0) (pod nil) (leg 0) (head nil) (leg 8)
             (arms nil) (head nil))
     :eyes ((14 24 0))
     :plug (55 17)))
  "Alist of (NAME . PLIST), the contents of the sheets.
:cells has (KIND PHASE) of each cell.  The others are those of the sprite.")

(defun watchcat-sprites--read (file)
  "Return the rows of pixels of the XPM sheet FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (let (strings)
      (while (re-search-forward "\"\\([^\"]*\\)\"" nil t)
        (push (match-string 1) strings))
      ;; The header is "WIDTH HEIGHT COLORS 1", then the colors, the rows.
      (pcase-let* ((`(,header . ,rest) (nreverse strings))
                   (colors (string-to-number (nth 2 (split-string header)))))
        (nthcdr colors rest)))))

(defun watchcat-sprites--trim (rows)
  "Return (X Y . ROWS), ROWS of a cell cut to the box of its pixels."
  (let* ((drawn (lambda (row) (string-match-p "[^.]" row)))
         (top (cl-position-if drawn rows))
         (rows (nthcdr top rows))
         (rows (seq-take rows (1+ (cl-position-if drawn rows :from-end t))))
         (left (seq-min (delq nil (mapcar drawn rows))))
         (right (seq-max (mapcar (lambda (row)
                                   (string-match-p "\\.*\\'" row))
                                 rows))))
    `(,left ,top . ,(mapcar (lambda (row) (substring row left right)) rows))))

(defun watchcat-sprites--parts (file cells)
  "Return the parts of the sheet FILE, which has CELLS, a list."
  (let* ((rows (watchcat-sprites--read file))
         (width watchcat-sprites-width))
    (unless (= (length (car rows)) (* width (length cells)))
      (error "%s: %s pixels wide, not %d cells of %d"
             file (length (car rows)) (length cells) width))
    (seq-map-indexed
     (lambda (cell i)
       (append cell
               (watchcat-sprites--trim
                (mapcar (lambda (row)
                          (substring row (* i width) (* (1+ i) width)))
                        rows))))
     cells)))

(defconst watchcat-sprites
  (let ((dir (expand-file-name "images" (file-name-directory
                                         (macroexp-file-name)))))
    (mapcar (pcase-lambda (`(,name . ,plist))
              `(,name
                :parts ,(watchcat-sprites--parts
                         (expand-file-name (format "%s.xpm" name) dir)
                         (plist-get plist :cells))
                ,@plist))
            watchcat-sprites--layout))
  "Alist of sprites, (NAME . PLIST).  See the commentary.")


;;; Small sprites

(defun watchcat-sprites--small (parts)
  "Return the rows of a sprite of PARTS in half its size.
The characters are E for an edge, L for an eye, B for the rest of
the body, and `.' for nothing."
  (let* ((width watchcat-sprites-width)
         (grid (make-vector (* width watchcat-sprites-height) ?.)))
    (pcase-dolist (`(,_ ,_ ,x ,y . ,rows) parts)
      (cl-loop for row in rows for j from y
               do (cl-loop for char across row for i from x
                           unless (eq char ?.)
                           do (aset grid (+ (* j width) i) char))))
    (cl-loop
     for y below watchcat-sprites-height by 2
     collect
     (concat
      (cl-loop
       for x below width by 2
       for at = (+ (* y width) x)
       for chars = (mapcar (lambda (i) (aref grid (+ at i)))
                           (list 0 1 width (1+ width)))
       collect (cond ((>= (cl-count ?. chars) 3) ?.)
                     ((cl-intersection chars '(?Q ?V ?P ?E)) ?L)
                     ((cl-intersection chars '(?O ?K)) ?E)
                     (t ?B)))))))

(defconst watchcat-sprites-small
  (mapcar (pcase-lambda (`(,name . ,sprite))
            (cons name (watchcat-sprites--small (plist-get sprite :parts))))
          watchcat-sprites)
  "Alist of (NAME . ROWS), the sprites in half their size.")


;;; Eyes

(defconst watchcat-sprites-eye-glyphs
  '((blocked ("........"
               "...XX..."
               "...XX..."
               "...XX..."
               "...XX..."
               "........"
               "...XX...")
              (".XX.."
               ".XX.."
               ".XX.."
               "....."
               ".XX.."))
    (error ("........"
             ".XX..XX."
             "..XXXX.."
             "...XX..."
             "..XXXX.."
             ".XX..XX.")
            ("X..X."
             ".XX.."
             ".XX.."
             "X..X."))
    (done ("........"
            "........"
            ".....XX."
            ".X..XXX."
            ".XXXXX.."
            ".XXXX..."
            "..XX....")
           ("....."
            "...XX"
            "X.XX."
            "XXX.."
            ".X...")))
  "Alist of (STATUS . GLYPHS), the signs in the eyes for that status.
GLYPHS has a glyph for a big eye and one for a small eye.")

(provide 'watchcat-sprites)
;;; watchcat-sprites.el ends here
