;;; tab-bar-images.el --- Draw the images of the tab-bar packages -*- lexical-binding: t; -*-

;;; Commentary:

;; Draws an annotated tree as an SVG file, in the faces, colors and
;; icons of the running Emacs.  Each tab-bar-images-NAME.el next to this
;; file holds the data of one image and draws it: load it there, e.g.
;; with `make images'.

;;; Code:
(require 'ai-buffer)
(require 'svg)
(require 'tab-bar-theme)
(require 'tab-bar-color-bar)
(require 'tab-bar-tree)
(require 'tab-bar-tree-agents)

;; A card is (TITLE HEADER ROWS DETAILS SOURCE-TITLE SOURCE).  HEADER
;; is (ICON TITLE SUMMARY LABEL): ICON a variable holding the icon, as
;; the config sets it, or (VARIABLE . ARG) to call the function in
;; VARIABLE with ARG;
;; SUMMARY a list of (TEXT FACE).  A row is (KIND COL SEGMENTS LABEL):
;; KIND is `group', `tab', `current' or `node'; COL the column of its
;; first segment, in columns of the tab font, as the tree places it;
;; LABEL, if any, is shown right of the tree with a leader.  A segment
;; is (TEXT FACE [AT]): FACE a number of `tab-bar-theme-color-faces',
;; from 1, or a symbol of the faces; AT a column, or `right' for the
;; right edge.  Rows at COL 2 and over are in the group above.  Node
;; rows are in the node font, 0.8 of the tab font.  DETAILS are (HEAD
;; TEXT).

(defconst tab-bar-images--package-regexp
  (regexp-opt (directory-files user-lisp-directory nil "\\`tab-bar-"))
  "Regexp that matches the names of the local tab-bar packages.")

(defun tab-bar-images--text (svg text &rest args)
  "Like `svg-text', with the names of the local packages in TEXT bold."
  (apply #'svg-text svg "" args)
  (let ((node (car (last (dom-children svg))))
        (start 0) parts)
    (while (string-match tab-bar-images--package-regexp text start)
      (push (substring text start (match-beginning 0)) parts)
      (push (dom-node 'tspan '((font-weight . "bold")) (match-string 0 text)) parts)
      (setq start (match-end 0)))
    (push (substring text start) parts)
    (setcdr (cdr node) (nreverse parts))))

(defun tab-bar-images--tint (color fraction)
  "Return COLOR mixed into the background by FRACTION."
  (tab-bar-theme--blend-color (ai-buffer-color 'default :background)
                              color fraction))

(defun tab-bar-images--card (card)
  "Return the SVG of CARD: its tree as the buffer shows it, then details."
  (pcase-let* ((`(,title (,icon ,head ,summary ,head-label) ,rows ,details ,source-title ,source) card)
               (fg (ai-buffer-color 'default))
               (muted (ai-buffer-color 'shadow))
               (faces `((fg . ,(face-foreground 'tab-bar-tab-ungrouped nil t))
                        (text . ,muted) (marker . ,muted) (node . ,muted) (message . ,muted)
                        (idle . ,muted)
                        ,@(mapcar (pcase-lambda (`(,status ,_ ,face))
                                    (cons status (ai-buffer-color face)))
                                  tab-bar-status-alist)))
               (family (concat (face-attribute 'default :family) ", monospace"))
               (size (aref (font-info (face-font 'default)) 2))
               ;; Fonts, widths and heights as the tree buffer shows
               ;; them, with its face remapping.
               (tree (tab-bar-tree--buffer))
               (window (get-buffer-window tree))
               (width-of (lambda (face)
                           (/ (string-pixel-width
                               (propertize (make-string 10 ?x) 'face face) tree)
                              10.0)))
               ;; Character width per pixel of font size, in Emacs.
               (em (/ (string-pixel-width (make-string 10 ?x)) 10.0 size))
               (fs (round (/ (funcall width-of 'tab-bar-tab) em)))
               (ns (round (/ (funcall width-of 'tab-bar-tree-node) em)))
               ;; librsvg draws the font wider than Emacs does.
               (cw (* 0.6 fs)) (ncw (* 0.6 ns))
               (lh (with-selected-window window
                     (save-excursion
                       (goto-char (point-min))
                       (line-pixel-height))))
               (ss (* 0.75 size))
               (left 2) (pad 14) (bar 8)
               (cols (apply #'max (mapcar
                                   (pcase-lambda (`(,kind ,col ,segments ,_))
                                     (let ((c col) (w (if (eq kind 'node) (/ ncw cw) 1)))
                                       (dolist (seg segments c)
                                         (pcase (nth 2 seg)
                                           ('right (setq c (+ c 4 (* w (length (car seg))))))
                                           ((and (pred numberp) at) (setq c at)))
                                         (unless (eq (nth 2 seg) 'right)
                                           (setq c (+ c (* w (length (car seg)))))))))
                                   rows)))
               (tree-w (round (+ (* cols cw) bar (* 2 pad))))
               (x-col (+ left tree-w 32))
               (labels-w (* 0.6 ss (apply #'max (length (or head-label ""))
                                         (mapcar (lambda (row) (length (or (nth 3 row) "")))
                                                 rows))))
               (width (round (+ x-col labels-w left)))
               (svg (svg-create width 5000))
               (y 4)
               (face-color (lambda (face)
                             (if (integerp face)
                                 (ai-buffer-color
                                  (nth (1- face) tab-bar-theme-color-faces))
                               (cdr (assq face faces)))))
               ;; Tab and group colors of other than the current tab:
               ;; dimmed, as `tab-bar-theme-tab-inactive-blend'.
               (dim (lambda (face kind)
                      (if (and (integerp face) (not (eq kind 'current)))
                          (tab-bar-images--tint (funcall face-color face)
                                                tab-bar-theme-tab-inactive-blend)
                        (funcall face-color face)))))
    (let* ((top y)
           (x0 (+ left 4 (* 0.9 cw)))
           (right (+ left tree-w (- pad)))
           (header-h (window-header-line-height window))
           (h (+ header-h (* (length rows) lh) pad)))
      (svg-rectangle svg left top tree-w h :rx 6
                     :fill (ai-buffer-color 'default :background)
                     :stroke (ai-buffer-shade 15))
      ;; Header line: as the tab bar.
      (svg-rectangle svg (1+ left) (1+ top) (- tree-w 2) header-h
                     ;; The tree remaps its header line to the tab bar's.
                     :fill (face-background 'tab-bar nil t))
      ;; The icon as the config sets it, in its own font.
      (let ((hy (+ top (* 0.7 header-h))))
        (svg-text svg (string-trim
                       (substring-no-properties
                        (if (consp icon)
                            (funcall (symbol-value (car icon)) (cdr icon))
                          (symbol-value icon))))
                  :x (+ left pad) :y hy :fill muted :font-size fs
                  :font-family "Symbols Nerd Font Mono, monospace")
        (svg-text svg head :x (+ left pad (* 2.5 cw)) :y hy :fill muted
                  :font-family family :font-size fs)
        (svg-text svg "" :x right :y hy :text-anchor "end"
                  :font-family family :font-size ss :xml:space "preserve")
        (let ((node (car (last (dom-children svg)))))
          (setcdr (cdr node)
                  (mapcar (pcase-lambda (`(,text ,face))
                            (dom-node 'tspan `((fill . ,(cdr (assq face faces)))) text))
                          summary)))
        (when head-label
          (let ((ly (- hy (* 0.3 fs))))
            (svg-line svg (+ left tree-w 4) ly (- x-col 6) ly :stroke muted :stroke-width 1)
            (svg-circle svg (+ left tree-w 4) ly 2.5 :fill muted)
            (tab-bar-images--text svg head-label :x x-col :y (+ ly 4) :fill fg
                                  :font-family family :font-size ss))))
      (setq y (+ top header-h (* pad 0.4)))
      (let ((in-group nil))
        (pcase-dolist (`(,kind ,col ,segments ,label) rows)
          (let* ((node-p (eq kind 'node))
                 (size (if node-p ns fs))
                 (w (if node-p ncw cw))
                 (base (+ y (* 0.7 lh)))
                 (x (+ x0 (* col cw)))
                 (color (when-let* ((n (seq-find #'integerp (mapcar #'cadr segments))))
                          (funcall face-color n))))
            (cond ((eq kind 'group) (setq in-group t))
                  ((and (not node-p) (< col 2)) (setq in-group nil)))
            (when (eq kind 'current)
              (svg-rectangle svg (1+ left) y (- tree-w 2) lh
                             :fill (tab-bar-images--tint (or color fg)
                                                         tab-bar-theme-tab-tint-blend)))
            ;; Color bars, as tab-bar-color-bar draws them: a prefix of
            ;; tab and group labels, none on nodes.  At the window's
            ;; edge, a grouped tab's after its indentation.
            (unless node-p
              (svg-rectangle svg (+ left 1 (if (and in-group (not (eq kind 'group)))
                                               (* 2 cw)
                                             0))
                             y (if (eq kind 'current) 3 1) lh
                             :fill (if (eq kind 'current)
                                       (tab-bar-color-bar--mix tab-bar-color-bar-blend
                                                               'tab-bar-tab (or color fg))
                                     (tab-bar-color-bar--inactive-color
                                      'tab-bar-tab-inactive))))
            (pcase-dolist (`(,text ,face ,at) segments)
              (cond ((eq at 'right)
                     (svg-text svg text :x right :y base :text-anchor "end"
                               :fill (funcall dim face kind) :font-family family
                               :font-size ns :xml:space "preserve"))
                    (t
                     (when at (setq x (+ x0 (* at cw))))
                     ;; Columns placed by the agents are in the node
                     ;; face, on a tab's line too.
                     (let ((size (if at ns size)) (w (if at ncw w)))
                       (unless (eq face 'pad)
                         (svg-text svg text :x x :y base
                                   :fill (funcall dim face kind)
                                   :font-weight (if (eq kind 'group) "bold" "normal")
                                   :font-style (if (eq face 'message) "italic" "normal")
                                   :font-family family :font-size size
                                   :xml:space "preserve"))
                       (setq x (+ x (* (length text) w)))))))
            (when label
              (let ((ly (- base (* 0.3 size))))
                (svg-line svg (+ left tree-w 4) ly (- x-col 6) ly
                          :stroke muted :stroke-width 1)
                (svg-circle svg (+ left tree-w 4) ly 2.5 :fill muted)
                (tab-bar-images--text svg label :x x-col :y (+ ly 4) :fill fg
                                      :font-family family :font-size ss)))
            (setq y (+ y lh)))))
      (setq y (+ top h 4)))
    (dom-set-attribute svg 'height y)
    (dom-set-attribute svg 'viewBox (format "0 0 %d %d" width y))
    ;; Opaque: readable on a dark page too.
    (svg-rectangle svg 0 0 width y :fill (ai-buffer-color 'default :background))
    (let ((bg (car (last (dom-children svg)))))
      (setcdr (cdr svg) (cons bg (butlast (dom-children svg)))))
    svg))

(defun tab-bar-images--frame ()
  "Return a frame that shows the tab tree."
  (if-let* ((window (seq-some (lambda (buffer) (get-buffer-window buffer 'visible))
                              (tab-bar-tree-buffers))))
      (window-frame window)
    (user-error "No visible tab tree")))

(defun tab-bar-images-write (file card)
  "Write the SVG of CARD to FILE, relative to `user-emacs-directory'."
  (let ((file (expand-file-name file user-emacs-directory))
        ;; The selected frame can be a child frame, without a tree.
        (svg (with-selected-frame (tab-bar-images--frame)
               (tab-bar-images--card card))))
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (svg-print svg)
      (insert "\n"))
    (message "Wrote %s" file)))

(provide 'tab-bar-images)

;;; tab-bar-images.el ends here
