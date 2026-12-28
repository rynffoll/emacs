;;; watchcat-scene.el --- Animated pixel art scene for watchcat -*- lexical-binding: t; -*-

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

;; A scene is a canvas image with the sprites of `watchcat-sprites'.
;; The scene knows nothing about agents or buffers: it takes actor
;; specs, steps them frame by frame and draws them.
;;
;; An actor at work does one task until its status changes: it gets a
;; cable from the top of the scene, or it looks for an Eulerian trail.
;; The tasks `helpers' and `repair' are off for now.

;;; Code:

(require 'cl-lib)
(require 'watchcat-sprites)

(cl-defstruct (watchcat-scene (:constructor watchcat-scene--make))
  "A canvas scene with its actors."
  image data width height scale background shadow actors (frame 0))

(cl-defstruct (watchcat-scene-actor (:constructor watchcat-scene--make-actor))
  "An actor, a sprite in a scene."
  id sprite status colors home grouped x target pause mirrored wake clock
  task task-data (cable 0) halo)


;;; Motions

(defconst watchcat-scene--poses
  (vconcat
   ;; It blinks.
   [(13 . t) (13) (13) (13) (13) (13 . t) (13 . t) (13) (13) (13)
    (13) (13) (13) (13) (13)]
   ;; It rises, slowly at both ends, and a bit too high.
   [(13) (12) (11) (9) (7) (5) (3) (2) (1) (0) (0) (-1) (-1) (-1) (0) (0) (0)])
  "Poses from asleep to awake, a frame each, as (SINK . CLOSED).
SINK is how many pixels the head is lower.  CLOSED is non-nil if the eyes
are closed.")

(defconst watchcat-scene--awake (1- (length watchcat-scene--poses))
  "Index of the last of `watchcat-scene--poses'.")

(defconst watchcat-scene--lying
  (cl-position 13 watchcat-scene--poses :key #'car :from-end t)
  "Index of the last of `watchcat-scene--poses' that lies, with open eyes.")

(defconst watchcat-scene--stride
  [(0 . 0) (1 . 0) (2 . 0) (3 . 0) (4 . 0) (3 . 1) (2 . 2) (1 . 3)
   (0 . 3) (-1 . 3) (-2 . 2) (-3 . 1) (-4 . 0) (-3 . 0) (-2 . 0) (-1 . 0)]
  "Places of a foot along the way of a sprite, as (BACK . UP).
On the ground, the foot goes back a pixel for each pixel of the way, so
that it stays in place while the body passes over it.")

(defconst watchcat-scene--beat 36
  "Frames of a beat, the period of `watchcat-scene--motions'.")

(defconst watchcat-scene--motions
  `((blocked . ,(vconcat [1 2 3 3 2 0 -2 -4 -5 -6 -6 -5 -4 -2 0 2 2 1]
                         (make-vector 18 0)))
    ;; It shakes, gives way with a jolt, and gets up again.
    (error . [0 0 1 1 0 0 1 1 0 0 1 1 2 4 7 9 8 8 9 9 9 9 9 7
              9 9 9 8 7 6 5 4 3 2 1 0]))
  "Alist of (STATUS . SINKS), the motions that repeat.
SINKS has the pixels that the body is lower, for the frames of a beat.")

(defconst watchcat-scene--sparks
  '((30 10 "..X.." "..X.." "XX.XX" "..X.." "..X..")
    (38 8 "X...X" ".X.X." "....." ".X.X." "X...X")
    (34 14 "..X.." "..X.." "XX.XX" "..X.." "..X..")
    (42 17 "X.X" "..." "X.X"))
  "Sparks of a sprite with an error, each (X Y . ROWS), shown in turn.
The places are on the body of every sprite.")


;;; Colors

(defun watchcat-scene--parse-color (hex)
  "Return the canvas pixel for the color HEX, a \"#rrggbb\" string."
  (logior #xff000000 (string-to-number (substring hex 1) 16)))

(defun watchcat-scene--mix (color other ratio)
  "Mix the canvas pixel COLOR with OTHER, which has the weight RATIO."
  (cl-loop for shift in '(0 8 16)
           for a = (logand #xff (ash color (- shift)))
           for b = (logand #xff (ash other (- shift)))
           sum (ash (round (+ a (* ratio (- b a)))) shift) into rgb
           finally return (logior #xff000000 rgb)))

(defun watchcat-scene--palette (body)
  "Return the alist of pixel characters and colors for the color BODY."
  `((?B . ,body)
    ;; Warm lights and cool shadows.
    ,@(cl-loop for (char color ratio) in
               '((?H #xfffff4d0 0.5) (?L #xfffff4d0 0.3) (?M #xfffff4d0 0.15)
                 (?S #xff100830 0.2) (?T #xff100830 0.38)
                 (?D #xff100830 0.55) (?O #xff100830 0.8))
               collect (cons char (watchcat-scene--mix body color ratio)))
    (?W . #xffcccccc) (?E . #xffffffff) (?R . #xffff6347)
    (?K . #xff000000) (?G . #xff8c8c8c) (?Y . #xfff5a030)
    (?C . #xff35d0b8)))


;;; Scene

(defun watchcat-scene--art-width (scene)
  "Return the width of SCENE in art pixels."
  (/ (watchcat-scene-width scene) (watchcat-scene-scale scene)))

(defun watchcat-scene--right-limit (scene)
  "Return the largest position in SCENE that shows a whole sprite."
  (max 0 (- (watchcat-scene--art-width scene) watchcat-sprites-width)))

(defconst watchcat-scene--headroom 7
  "Free rows above a standing sprite, so that a hop stays in the scene.")

(defun watchcat-scene-create (width scale background)
  "Return an empty scene WIDTH screen pixels wide, SCALE per art pixel.
BACKGROUND is the color \"#rrggbb\" of the scene."
  (let* ((height (* scale (+ watchcat-scene--headroom watchcat-sprites-height)))
         (color (watchcat-scene--parse-color background))
         (data (make-vector (* width height) color)))
    (watchcat-scene--make
     :image (create-image data 'canvas t :scale 1 :data-width width :data-height height)
     :data data :width width :height height :scale scale
     :background color
     ;; Nothing is darker than a black background.
     :shadow (if (color-dark-p (color-name-to-rgb background))
                 (watchcat-scene--mix color #xffffffff 0.18)
               (watchcat-scene--mix color #xff000000 0.12)))))

(defconst watchcat-scene--group-step 48
  "Art pixels from an actor to the next one in a group.  They overlap a bit.")

(defun watchcat-scene--group-sizes (specs)
  "Return the sizes of the runs of SPECS with the same :group."
  (let (sizes last)
    (dolist (spec specs (nreverse sizes))
      (let ((group (plist-get spec :group)))
        (if (and group (equal group last))
            (incf (car sizes))
          (push 1 sizes))
        (setq last group)))))

(defun watchcat-scene--span (specs)
  "Return the art pixels that the actors of SPECS take side by side."
  (cl-loop for size in (watchcat-scene--group-sizes specs)
           sum (+ watchcat-sprites-width
                  (* (1- size) watchcat-scene--group-step))))

(defun watchcat-scene-min-width (specs)
  "Return the art pixels that the actors of SPECS need, with gaps."
  (+ (watchcat-scene--span specs)
     (* 6 (length (watchcat-scene--group-sizes specs)))))

(defun watchcat-scene--homes (sizes margin)
  "Return (HOME . GROUPED) of each actor in groups of SIZES.
A group has MARGIN pixels on both sides.  GROUPED is non-nil if the group
has more than one actor."
  (let ((x 0.0))
    (cl-loop for size in sizes
             do (incf x margin)
             nconc (cl-loop for i below size
                            collect (cons (round (+ x (* i watchcat-scene--group-step)))
                                          (> size 1)))
             do (incf x (+ watchcat-sprites-width margin
                           (* (1- size) watchcat-scene--group-step))))))

(defun watchcat-scene--random-clock ()
  "Return a start value for a clock, the last frame of 2 to 4 beats."
  (1- (* watchcat-scene--beat (+ 2 (random 3)))))

(defun watchcat-scene-set-actors (scene specs)
  "Set the actors of SCENE from SPECS, a list of plists, left to right.
Each plist has :id, :sprite, :status, :color, :status-color and, optional,
:group, :halo and :task.  Neighbors with the same :group stand close
together.  An actor with :halo has a halo of light behind it.  :task is
the task of an actor at work, instead of a random one.  An actor with a
known :id keeps its pose and clock, and its task until its status changes."
  (let* ((sizes (watchcat-scene--group-sizes specs))
         (margin (/ (- (watchcat-scene--art-width scene)
                       (watchcat-scene--span specs))
                    2.0 (length sizes)))
         (limit (watchcat-scene--right-limit scene))
         (old (watchcat-scene-actors scene)))
    (setf (watchcat-scene-actors scene)
          (cl-loop
           for spec in specs
           for (home . grouped) in (watchcat-scene--homes sizes margin)
           collect
           (let* ((id (plist-get spec :id))
                  (status (plist-get spec :status))
                  (home (max 0 (min limit home)))
                  (actor (or (cl-find id old :key #'watchcat-scene-actor-id)
                             (watchcat-scene--make-actor
                              :id id :x home :target home :pause 0
                              :clock (watchcat-scene--random-clock)
                              :wake (if (eq status 'idle) 0 watchcat-scene--awake)))))
             (unless (eq status (watchcat-scene-actor-status actor))
               (setf (watchcat-scene-actor-task actor) (plist-get spec :task)))
             (setf (watchcat-scene-actor-sprite actor) (plist-get spec :sprite)
                   (watchcat-scene-actor-status actor) status
                   (watchcat-scene-actor-colors actor)
                   `((?X . ,(watchcat-scene--parse-color
                             (plist-get spec :status-color)))
                     ,@(watchcat-scene--palette
                        (watchcat-scene--parse-color (plist-get spec :color))))
                   (watchcat-scene-actor-home actor) home
                   (watchcat-scene-actor-grouped actor) grouped
                   (watchcat-scene-actor-halo actor) (plist-get spec :halo))
             ;; No walk to a new home for now.
             (setf (watchcat-scene-actor-x actor) home
                   (watchcat-scene-actor-target actor) home)
             (when grouped
               (setf (watchcat-scene-actor-mirrored actor) nil))
             actor)))))


;;; Trails

;; An Eulerian trail takes each edge of a graph once.  A node is (X . Y).

(defconst watchcat-scene--trail-size 14
  "Number of edges of the graph.")

(defun watchcat-scene--walk-edges (edges node)
  "Return the nodes of a random walk on EDGES from NODE, each edge once.
An edge is (NODE . NODE).  The walk ends at a dead end, or after
`watchcat-scene--trail-size' edges."
  (let ((nodes (list node)))
    (while-let (((<= (length nodes) watchcat-scene--trail-size))
                (free (seq-filter (lambda (edge)
                                    (or (eq (car edge) node) (eq (cdr edge) node)))
                                  edges))
                (edge (seq-random-elt free)))
      (setq edges (remq edge edges)
            node (if (eq (car edge) node) (cdr edge) (car edge)))
      (push node nodes))
    (nreverse nodes)))

(defun watchcat-scene--grid-edges ()
  "Return the edges between neighbors in a crooked grid of 5 x 3 nodes.
The nodes are above the head of a sprite."
  (let ((nodes (cl-loop for i below 15
                        collect (cons (+ -18 (* 8 (mod i 5)) (random 4))
                                      (+ -6 (* 8 (/ i 5)) (random 4))))))
    (cl-loop for a in nodes for i from 0
             nconc (cl-loop for b in (nthcdr (1+ i) nodes) for j from (1+ i)
                            when (and (<= (abs (- (mod i 5) (mod j 5))) 1)
                                      (<= (- (/ j 5) (/ i 5)) 1))
                            collect (cons a b)))))

(defun watchcat-scene--trails ()
  "Return walks on a random graph, the last one with all its edges."
  (let* ((grid (watchcat-scene--grid-edges))
         (trail (cl-loop for walk = (watchcat-scene--walk-edges
                                     grid (car (seq-random-elt grid)))
                         until (length> walk watchcat-scene--trail-size)
                         finally return walk))
         ;; The edges of a walk are a graph that has a trail.
         (edges (cl-loop for (a b) on trail while b collect (cons a b))))
    (append (cl-loop repeat 2
                     for walk = (watchcat-scene--walk-edges edges (car trail))
                     until (length> walk watchcat-scene--trail-size)
                     collect walk)
            (list trail))))

(defun watchcat-scene--walk-frames (walk)
  "Return the number of frames that show WALK, with the pause after it."
  (+ 10 (* 3 (1- (length walk)))))

(defun watchcat-scene--trail-frames (trails)
  "Return the number of frames that show TRAILS."
  ;; The graph, the walks, and the whole trail.
  (+ watchcat-scene--trail-size
     (cl-loop for walk in trails sum (watchcat-scene--walk-frames walk))
     20))


;;; Steps

(defconst watchcat-scene--cable-frames 34
  "Frames until the cable of an actor holds on to it.")

(defconst watchcat-scene--cable-tasks '(code helpers)
  "Tasks for which an actor gets a cable.")

(defconst watchcat-scene--repair-frames 110
  "Frames of a repair.")

(defconst watchcat-scene--helper-frames 300
  "Frames of a stop with helpers, until the cable starts to go away.")

(defconst watchcat-scene--helper-places '((-46 . 34) (76 . 34) (108 . 33))
  "Places (X . Y) of the helpers beside a sprite.")

(defun watchcat-scene--walk (actor)
  "Move ACTOR towards its target, and turn it that way.
In a group it always faces left, and steps back to the right.  A long
way it runs.  Return non-nil if it moved."
  (let ((distance (- (watchcat-scene-actor-target actor)
                     (watchcat-scene-actor-x actor))))
    (unless (= distance 0)
      (setf (watchcat-scene-actor-mirrored actor)
            (and (> distance 0) (not (watchcat-scene-actor-grouped actor))))
      (incf (watchcat-scene-actor-x actor)
            (* (cl-signum distance) (if (> (abs distance) 48) 2 1)))
      t)))

(defun watchcat-scene--work (actor)
  "Let ACTOR do its task at home, again and again."
  (let ((home (watchcat-scene-actor-home actor)))
    (if (> (watchcat-scene-actor-pause actor) 0)
        (progn
          ;; Before it walks home, the cable goes away.
          (when (and (eq (watchcat-scene-actor-task actor) 'code)
                     (/= (watchcat-scene-actor-x actor) home))
            (cl-callf min (watchcat-scene-actor-pause actor)
              watchcat-scene--cable-frames))
          (decf (watchcat-scene-actor-pause actor)))
      (setf (watchcat-scene-actor-target actor) home)
      (unless (watchcat-scene--walk actor)
        (watchcat-scene--start-task
         actor (or (watchcat-scene-actor-task actor)
                   ;; `helpers', for subagents, and `repair' are off for now.
                   (seq-random-elt '(code think))))))))

(defun watchcat-scene--start-task (actor task)
  "Let ACTOR stand for a while and do TASK.
TASK is `code', `helpers', `think' or `repair'."
  (let ((data (pcase task
                ('helpers (take (1+ (random 3)) watchcat-scene--helper-places))
                ('think (watchcat-scene--trails)))))
    (setf (watchcat-scene-actor-task actor) task
          (watchcat-scene-actor-task-data actor) data
          (watchcat-scene-actor-pause actor)
          (pcase task
            ;; Until the status changes.
            ('code most-positive-fixnum)
            ('helpers (+ watchcat-scene--helper-frames
                         watchcat-scene--cable-frames))
            ('think (watchcat-scene--trail-frames data))
            ('repair watchcat-scene--repair-frames)))))

(defun watchcat-scene--step-cable (actor)
  "Move the cable of ACTOR one frame, to its body or away.
Return non-nil if there is a cable."
  (pcase-let* (((cl-struct watchcat-scene-actor status task pause cable) actor)
               (wanted (and (eq status 'working)
                            (memq task watchcat-scene--cable-tasks)
                            ;; Away before the end of the pause.
                            (> pause watchcat-scene--cable-frames))))
    (setf (watchcat-scene-actor-cable actor)
          (if wanted
              (min (1+ cable) watchcat-scene--cable-frames)
            (max 0 (1- cable))))
    (> (watchcat-scene-actor-cable actor) 0)))

(defun watchcat-scene--step-wake (actor selected)
  "Move the wake pose of ACTOR one step towards its goal.
The actor lies down only at home, when idle.  If it is in SELECTED, its
eyes stay open.  Return non-nil if the pose changed."
  (pcase-let* (((cl-struct watchcat-scene-actor id status home x target wake)
                actor)
               (goal (cond
                      ((not (and (eq status 'idle) (= x target home)))
                       watchcat-scene--awake)
                      ((memq id selected) watchcat-scene--lying)
                      (t 0))))
    (unless (= wake goal)
      (setf (watchcat-scene-actor-wake actor) (+ wake (if (> goal wake) 1 -1)))
      t)))

(defun watchcat-scene--step-actor (actor selected)
  "Advance ACTOR one frame.  Return non-nil if it moved or animates.
An idle actor whose id is in SELECTED, a list, opens its eyes."
  (let ((status (watchcat-scene-actor-status actor)))
    (cond
     ((and (not (eq status 'working)) (watchcat-scene--step-cable actor)) t)
     ((watchcat-scene--step-wake actor selected) t)
     ((eq status 'working)
      (watchcat-scene--step-cable actor)
      (watchcat-scene--work actor)
      t)
     ((memq status '(blocked error))
      (setf (watchcat-scene-actor-pause actor) 0
            (watchcat-scene-actor-target actor) (watchcat-scene-actor-x actor))
      t)
     (t
      (setf (watchcat-scene-actor-pause actor) 0
            (watchcat-scene-actor-target actor) (watchcat-scene-actor-home actor))
      (watchcat-scene--walk actor)))))

(defconst watchcat-scene--blink 3
  "Number of frames of a blink, the last ones of a clock.")

(defun watchcat-scene--step-clock (actor)
  "Count down the clock of ACTOR, if it stands or lies with open eyes.
Return non-nil if its eyes change."
  (when (memq (watchcat-scene-actor-wake actor)
              (list watchcat-scene--lying watchcat-scene--awake))
    (let ((clock (1- (watchcat-scene-actor-clock actor))))
      (when (< clock 0)
        (setq clock (watchcat-scene--random-clock)))
      (setf (watchcat-scene-actor-clock actor) clock)
      (or (= clock (1- watchcat-scene--blink))
          (= (mod clock watchcat-scene--beat) (1- watchcat-scene--beat))))))

(defun watchcat-scene-step (scene &optional selected)
  "Advance the actors of SCENE one frame.
The idle actors whose ids are in SELECTED, a list, open their eyes.
Return non-nil if anything moves or animates."
  (let ((moved nil))
    (incf (watchcat-scene-frame scene))
    (dolist (actor (watchcat-scene-actors scene))
      (when (watchcat-scene--step-actor actor selected)
        (setq moved t))
      (when (watchcat-scene--step-clock actor)
        (setq moved t)))
    moved))


;;; Drawing

(defun watchcat-scene--fill (scene x y width color)
  "Fill WIDTH art pixels of SCENE from X, Y to the right with COLOR.
They are clipped to the scene."
  (let* ((scale (watchcat-scene-scale scene))
         (row-width (watchcat-scene-width scene))
         (data (watchcat-scene-data scene))
         (left (max 0 (* scale x)))
         (right (min row-width (* scale (+ x width)))))
    (cl-loop for row from (max 0 (* scale y))
             below (min (watchcat-scene-height scene) (* scale (1+ y)))
             for start = (* row row-width)
             do (cl-loop for i from (+ start left) below (+ start right)
                         do (aset data i color)))))

(defun watchcat-scene--eye-colors (colors closed)
  "Return COLORS with those of the eyes added.
If CLOSED is non-nil, only the arcs A and I show, and the rest is in the shade."
  (append colors
          (mapcar (pcase-lambda (`(,char . ,as))
                    (cons char (alist-get as colors)))
                  (if closed
                      '((?Q . ?S) (?V . ?S) (?P . ?S) (?A . ?O) (?I . ?O))
                    '((?Q . ?E) (?A . ?E) (?V . ?W) (?P . ?K) (?I . ?K))))))

(defun watchcat-scene--column (x left width mirrored)
  "Return the art column of a part WIDTH wide, LEFT pixels into a sprite at X.
Mirror its place if MIRRORED is non-nil."
  (+ x (if mirrored (- watchcat-sprites-width left width) left)))

(defun watchcat-scene--row (scene row x y colors mirrored)
  "Draw ROW of pixels in SCENE at art X, Y, using COLORS.
Mirror ROW if MIRRORED is non-nil."
  (let ((n (length row))
        (i 0))
    (while (< i n)
      (let ((char (aref row i))
            (j (1+ i)))
        ;; One rectangle for a run of equal pixels.
        (while (and (< j n) (eq (aref row j) char))
          (setq j (1+ j)))
        (when-let* ((color (cdr (assq char colors))))
          (watchcat-scene--fill scene (+ x (if mirrored (- n j) i)) y (- j i) color))
        (setq i j)))))

(defun watchcat-scene--rows (scene rows x y colors &optional mirrored)
  "Draw ROWS in SCENE at art X, Y.
COLORS and MIRRORED are those of `watchcat-scene--row'."
  (dolist (row rows)
    (watchcat-scene--row scene row x y colors mirrored)
    (setq y (1+ y))))

(defconst watchcat-scene--foot 7
  "Rows of a foot, which keep their shape as the leg bends.")

(defun watchcat-scene--limb (scene rows x y sink back up colors mirrored)
  "Draw ROWS, a limb, in SCENE at art X, Y with COLORS.
Its top is SINK pixels lower, and its foot BACK pixels to the back and UP
pixels higher; the rows between them follow.  MIRRORED is as in
`watchcat-scene--row'."
  (let* ((n (length rows))
         (height (- n sink up))
         (shin (- height watchcat-scene--foot)))
    (dotimes (i (max 0 height))
      (watchcat-scene--row
       scene
       (nth (if (>= i shin)
                (- n (- height i))
              (/ (* i (- n watchcat-scene--foot)) shin))
            rows)
       (funcall (if mirrored #'- #'+) x (if (>= i shin) back (/ (* back i) shin)))
       (+ y sink i) colors mirrored))))

(defun watchcat-scene--draw-shadow (scene actor colored)
  "Draw the shadow of ACTOR of SCENE.
If COLORED is non-nil, it has the color of its body."
  (let ((x (watchcat-scene-actor-x actor))
        (color (if colored
                   (watchcat-scene--mix
                    (watchcat-scene-background scene)
                    (alist-get ?B (watchcat-scene-actor-colors actor)) 0.5)
                 (watchcat-scene-shadow scene))))
    (cl-loop for left in '(8 4 2 2 4 8)
             for y from (+ watchcat-scene--headroom watchcat-sprites-height -6)
             do (watchcat-scene--fill scene (+ x left) y
                                      (- watchcat-sprites-width (* 2 left))
                                      color))))

(defun watchcat-scene--draw-eyes (scene eyes glyphs colors x y mirrored)
  "Draw the sign of a status in EYES, `:eyes' of a sprite at art X, Y.
GLYPHS has the sign for each size of an eye.  SCENE, COLORS and MIRRORED are
those of `watchcat-scene--row'."
  (pcase-dolist (`(,left ,top ,size) eyes)
    (let ((glyph (nth size glyphs)))
      (watchcat-scene--rows
       scene glyph
       (watchcat-scene--column x left (length (car glyph)) mirrored)
       (+ y top) colors))))

(defun watchcat-scene--beat-frame (actor)
  "Return the frame of the beat that ACTOR is in, from 0."
  (mod (- (watchcat-scene-actor-clock actor)) watchcat-scene--beat))

(defun watchcat-scene--sinks (actor way)
  "Return (HEAD . POD), how many pixels these parts of ACTOR are lower.
WAY is how far it walked, or nil if it stands.  The pod follows the head
a bit later."
  (let* ((wake (watchcat-scene-actor-wake actor))
         (motion (alist-get (watchcat-scene-actor-status actor)
                            watchcat-scene--motions))
         (beat (watchcat-scene--beat-frame actor))
         (sink (lambda (lag)
                 (cond
                  (way (if (< (mod (- way lag) 8) 4) 0 1))
                  ((and motion (= wake watchcat-scene--awake))
                   (aref motion (mod (- beat lag) watchcat-scene--beat)))
                  (t (car (aref watchcat-scene--poses
                                (max 0 (- wake lag)))))))))
    (let ((head (funcall sink 0)))
      ;; At most a pixel above the head, or the pod comes off the body.
      (cons head (max (1- head) (funcall sink 2))))))

(defun watchcat-scene--ease (from to value)
  "Return how far VALUE is from FROM to TO, from 0 to 1, slow at both ends."
  (let ((ratio (max 0.0 (min 1.0 (/ (- value from) (float (- to from)))))))
    (* ratio ratio (- 3 (* 2 ratio)))))

(defun watchcat-scene--draw-part (scene part x sinks way colors mirrored)
  "Draw PART of a sprite at art X in SCENE.
SINKS is from `watchcat-scene--sinks'.  WAY is how far the sprite walked,
or nil.  COLORS and MIRRORED are those of `watchcat-scene--row'."
  (pcase-let* ((`(,kind ,phase ,left ,top . ,rows) part)
               (`(,head . ,pod) sinks)
               (x (watchcat-scene--column x left (length (car rows)) mirrored))
               (y (+ watchcat-scene--headroom top)))
    (pcase kind
      ('head (watchcat-scene--rows scene rows x (+ y head) colors mirrored))
      ('pod (watchcat-scene--rows scene rows x (+ y pod) colors mirrored))
      (_
       (pcase-let ((`(,back . ,up)
                    (if (and way phase)
                        (aref watchcat-scene--stride (mod (+ way phase) 16))
                      '(0 . 0))))
         ;; In a jump the feet leave the ground.
         (watchcat-scene--limb scene rows x (+ y (min 0 (+ head 2)))
                               ;; The knees stay high beside a low body.
                               (cond ((eq kind 'arms) (max -2 head))
                                     (phase (max -2 (min 3 head)))
                                     (t 0))
                               back up colors mirrored))))))

(defun watchcat-scene--activity (actor)
  "Return the task that ACTOR does now, or nil if it walks or waits."
  (pcase-let (((cl-struct watchcat-scene-actor status x target task pause wake cable)
               actor))
    (and (eq status 'working) (= wake watchcat-scene--awake)
         (= x target) (> pause 0)
         ;; First the cable must hold on.
         (or (= cable watchcat-scene--cable-frames)
             (not (memq task watchcat-scene--cable-tasks)))
         task)))


;;; Code and cable

(defconst watchcat-scene--code-color #xff12a150
  "Color of the code.")

(defconst watchcat-scene--code-light #xff5df08e
  "Color of the code where it is bright.")

(defconst watchcat-scene--spark-color #xffffb000
  "Color of a spark.")

(defun watchcat-scene--faded-code-color (scene ratio)
  "Return the color of the code, faded by RATIO into the background of SCENE."
  (watchcat-scene--mix watchcat-scene--code-color
                       (watchcat-scene-background scene) ratio))

(defconst watchcat-scene--code-glyphs
  [("X.X" ".X." "XX." "..X" ".X.") ("XXX" "..X" ".XX" ".X." "X..")
   (".X." "XXX" ".X." ".XX" "X..") ("X.." "XXX" "X.X" "..X" ".X.")
   ("XX." "..X" "XXX" "..X" "XX.") (".X." "X.X" "..X" ".X." "XXX")
   ("X.X" "X.X" ".XX" "..X" "..X") ("XXX" "X.." "XX." "X.." "XXX")
   (".X." ".X." "XX." ".X." ".XX")]
  "Characters of the code.")

(defun watchcat-scene--noise (a b)
  "Return a number that looks random, but is the same for the same A and B."
  (mod (logxor (* (+ a 7) 7919) (* (+ b 3) 104729)) 9973))

(defconst watchcat-scene--halo
  (let ((center-y 42)
        (radius 46)
        ;; An ordered dither: the pixels of a cell change one by one.
        (thresholds [[0 8 2 10] [12 4 14 6] [3 11 1 9] [15 7 13 5]]))
    (cl-loop
     for y below (+ watchcat-scene--headroom watchcat-sprites-height)
     collect
     (cl-loop
      for x from (- radius) to radius
      for distance = (/ (sqrt (+ (* x x) (expt (* 1.15 (- y center-y)) 2)))
                        radius)
      for threshold = (/ (+ 0.5 (aref (aref thresholds (mod y 4)) (mod x 4)))
                         16)
      for level = (min 3 (ceiling (- (* 3 (- 1.05 distance)) threshold)))
      concat (if (> level 0) (number-to-string level) "."))))
  "Rows of the halo around the center of a sprite, from 1, faint, to 3.")

(defun watchcat-scene--draw-halo (scene x)
  "Draw a halo behind a sprite at X in SCENE."
  (watchcat-scene--rows
   scene watchcat-scene--halo
   (- (+ x (/ watchcat-sprites-width 2))
      (/ (length (car watchcat-scene--halo)) 2))
   0
   (cl-loop for (char . ratio) in '((?1 . 0.11) (?2 . 0.22) (?3 . 0.34))
            collect (cons char (watchcat-scene--mix
                                (watchcat-scene-background scene)
                                #xffffd23c ratio)))))

(defun watchcat-scene--draw-rain (scene x)
  "Draw the code that falls behind a sprite at X in SCENE."
  ;; The columns have fixed places, so that neighbors share them.
  (cl-loop
   with frame = (watchcat-scene-frame scene)
   for column from (floor (- x 8) 4) repeat 20
   for seed = (watchcat-scene--noise column 0)
   for size = (+ 4 (mod seed 4))
   for head = (mod (+ (/ frame (+ 2 (mod seed 3))) seed) 17)
   do (cl-loop
       for age below size for row = (- head age 1)
       when (<= 0 row 9)
       do (watchcat-scene--rows
           scene
           (aref watchcat-scene--code-glyphs
                 (mod (watchcat-scene--noise
                       (+ row column) (/ (+ frame seed) (if (= age 0) 2 23)))
                      (length watchcat-scene--code-glyphs)))
           (* 4 column) (1+ (* 6 row))
           `((?X . ,(watchcat-scene--faded-code-color
                     scene
                     (if (= age 0) 0.25 (+ 0.45 (/ (* 0.5 age) size))))))))))

(defconst watchcat-scene--plug
  '("KKKKK.." "KEGYGKK" "KGGYGGK" "KGGYGGK" "KGGYGKK" "KKKKK..")
  "Rows of the plug of a cable, on the right side of a sprite.")

(defun watchcat-scene--plug-place (actor)
  "Return (FREE X Y SPARKS) of the plug of ACTOR in its sprite.
FREE is the column where it hangs while it is not in the body.  SPARKS is
non-nil if it makes sparks."
  (pcase-let* (((cl-struct watchcat-scene-actor sprite status cable) actor)
               (`(,x ,y) (plist-get (alist-get sprite watchcat-sprites) :plug))
               (free (min (+ x 13) 62)))
    (cons
     free
     (cond
      ;; Torn out: it swings beside the body, and goes up.
      ((and (eq status 'error) (< cable watchcat-scene--cable-frames))
       (list (round (- free (* 5 (sin (/ cable 3.0))
                                 (/ (float cable) watchcat-scene--cable-frames))))
             (round (- (* (+ y 23) (watchcat-scene--ease 0 12 cable)) 14))
             (< 12 cable)))
      ((< cable 24)
       (list free (round (- (* (+ y 11) (watchcat-scene--ease 0 24 cable)) 14))
             nil))
      (t
       (list (round (- free (* (- free x) (watchcat-scene--ease 24 30 cable))))
             (- y 3) (< 29 cable watchcat-scene--cable-frames)))))))

(defvar watchcat-scene--curves (make-hash-table)
  "Hash table of the values of `watchcat-scene--curve'.")

(defun watchcat-scene--curve (x0 x1 y1)
  "Return the points (X . Y) of a cable from X0 to its plug at X1, Y1."
  ;; PERF: The floats are most of the garbage of a frame.
  (with-memoization (gethash (+ x0 (* 256 (+ x1 (* 256 y1))))
                             watchcat-scene--curves)
    (let ((y0 (- (1+ watchcat-scene--headroom)))
          (reach (max 0 (min 9 (- (+ x0 3) x1)))))
      (cl-loop
       for k to 70 for u = (/ k 70.0) for v = (- 1 u)
       collect
       (cons (round (+ (* v v v x0) (* 3 v v u (+ x0 2))
                       (* 3 v u u (+ x1 (* 1.5 reach))) (* u u u x1)))
             (+ watchcat-scene--headroom
                (round (+ (* v v v y0) (* 3 v v u (+ y0 (* 0.6 (- y1 y0))))
                          (* 3 v u u (+ y1 (* 0.7 reach))) (* u u u y1)))))))))

(defun watchcat-scene--dot (scene x y color)
  "Draw a dot of COLOR in SCENE, around the 2 x 2 pixels at art X, Y."
  (watchcat-scene--rows scene '(".XX." "XXXX" "XXXX" ".XX.") (1- x) (1- y)
                        `((?X . ,color))))

(defun watchcat-scene--draw-cable (scene actor)
  "Draw the cable of ACTOR, from the top of SCENE to its body."
  (pcase-let*
      (((cl-struct watchcat-scene-actor x mirrored) actor)
       (`(,free ,left ,top ,sparks) (watchcat-scene--plug-place actor))
       (frame (watchcat-scene-frame scene))
       (connected (= (watchcat-scene-actor-cable actor) watchcat-scene--cable-frames))
       (color (lambda (k code plain)
                (if (and connected (< (mod (- k (* 2 frame)) 34) 9)) code plain)))
       (points
        (mapcar (pcase-lambda (`(,left . ,y))
                  (cons (watchcat-scene--column x left 2 mirrored) y))
                (watchcat-scene--curve (+ free 4) (+ left 6) (+ top 2)))))
    (pcase-dolist (`(,x . ,y) points)
      (watchcat-scene--dot scene x y #xff1c1c28))
    (cl-loop for (x . y) in points for k from 0
             do (watchcat-scene--fill
                 scene x y 2 (funcall color k watchcat-scene--code-light #xff5a5a6e))
             (watchcat-scene--fill
              scene x (1+ y) 2 (funcall color k watchcat-scene--code-color #xff44445a)))
    (watchcat-scene--rows
     scene watchcat-scene--plug (watchcat-scene--column x left 7 mirrored)
     (+ watchcat-scene--headroom top)
     `((?K . #xff1c1c28) (?E . #xffffffff) (?Y . #xfff5b942)
       (?G . ,(funcall color (1- (length points)) watchcat-scene--code-light #xff9a9aa8)))
     mirrored)
    (when sparks
      (dotimes (k 3)
        (let ((noise (watchcat-scene--noise frame k)))
          (watchcat-scene--fill
           scene
           (watchcat-scene--column x (- left (mod noise 7)) 2 mirrored)
           (+ watchcat-scene--headroom top -4 (mod (/ noise 7) 13))
           2 watchcat-scene--spark-color))))))


;;; Helpers

(defun watchcat-scene--fill-behind (scene x y color)
  "Fill the pixel X, Y of SCENE with COLOR, if it is empty or a shadow."
  (when (and (< -1 x (watchcat-scene--art-width scene))
             (< -1 y (+ watchcat-scene--headroom watchcat-sprites-height))
             (let ((pixel (aref (watchcat-scene-data scene)
                                (* (watchcat-scene-scale scene)
                                   (+ x (* y (watchcat-scene-width scene)))))))
               (or (eq pixel (watchcat-scene-background scene))
                   (eq pixel (watchcat-scene-shadow scene)))))
    (watchcat-scene--fill scene x y 1 color)))

(defun watchcat-scene--draw-helper (scene rows x y shown frame)
  "Draw a helper of ROWS at X, Y in SCENE, in FRAME.
Only the last SHOWN rows are there."
  (let* ((light watchcat-scene--code-light)
         (edge (watchcat-scene--faded-code-color scene 0.15))
         (body (watchcat-scene--faded-code-color scene 0.78))
         (first (- (length rows) shown)))
    (cl-loop
     for row in (nthcdr first rows) for j from first
     ;; A line of light moves over it.
     for lit = (or (= j first) (= (mod (- j (/ frame 2)) 14) 0))
     do (cl-loop for char across row for i from 0
                 unless (eq char ?.)
                 do (watchcat-scene--fill-behind
                     scene (+ x i) (+ y j)
                     (cond ((or lit (eq char ?L)) light)
                           ((eq char ?E) edge)
                           (t body)))))))

(defun watchcat-scene--draw-thread (scene x0 y0 x1 y1 frame)
  "Draw a thread in SCENE from X0, Y0 to X1, Y1.
In FRAME, pulses go there and back on it."
  (let ((size (max 1 (abs (- x1 x0))))
        (faint (watchcat-scene--faded-code-color scene 0.62)))
    (dotimes (k (1+ size))
      (let* ((way (/ k (float size)))
             (x (round (+ x0 (* way (- x1 x0)))))
             (y (round (+ y0 (* way (- y1 y0)) (* -22 way (- 1 way)))))
             (pulse (cond ((< (mod (- k frame) 26) 4) watchcat-scene--code-color)
                          ((< (mod (+ k frame) 52) 3) watchcat-scene--code-light))))
        (cond (pulse
               (watchcat-scene--fill-behind scene x y pulse)
               (watchcat-scene--fill-behind scene x (1+ y) pulse))
              ((= (mod k 3) 0)
               (watchcat-scene--fill-behind scene x y faint)))))))

(defun watchcat-scene--draw-helpers (scene actor)
  "Draw the helpers of ACTOR of SCENE, small holograms behind the actors."
  (pcase-let*
      (((cl-struct watchcat-scene-actor sprite x pause task-data) actor)
       (rows (alist-get sprite watchcat-sprites-small))
       (frame (- (+ watchcat-scene--helper-frames watchcat-scene--cable-frames)
                 pause)))
    (cl-loop
     for (left . top) in task-data for k from 0
     ;; They come one after another, from the feet up, and go in reverse.
     for shown = (min (length rows)
                      (- frame 36 (* 30 k))
                      (- watchcat-scene--helper-frames 15 (* 18 k) frame))
     for y = (+ top (if (< (mod (+ frame (* 17 k)) 40) 20) 1 0))
     when (> shown 0)
     do (watchcat-scene--draw-helper scene rows (+ x left) y shown frame)
     (when (> shown 10)
       (let ((left-p (< left 0)))
         (watchcat-scene--draw-thread
          scene (+ x (if left-p 14 50)) 34
          (+ x left (if left-p 29 3)) (+ y 16) frame))))))


;;; Thoughts and repairs

(defun watchcat-scene--line (scene x0 y0 x1 y1 color)
  "Draw a line in SCENE from X0, Y0 to X1, Y1 with COLOR."
  (let ((size (max 1 (abs (- x1 x0)) (abs (- y1 y0)))))
    (dotimes (k (1+ size))
      (watchcat-scene--fill scene
                            (+ x0 (round (* k (- x1 x0)) size))
                            (+ y0 (round (* k (- y1 y0)) size))
                            1 color))))

(defun watchcat-scene--draw-trail (scene actor)
  "Draw the graph on which ACTOR of SCENE looks for a trail."
  (pcase-let*
      (((cl-struct watchcat-scene-actor x mirrored pause task-data) actor)
       (trail (car (last task-data)))
       (frame (- (watchcat-scene--trail-frames task-data) pause))
       (left (- frame watchcat-scene--trail-size))
       (walk (cl-loop for walk in task-data
                      for frames = (watchcat-scene--walk-frames walk)
                      when (or (< left frames) (eq walk trail)) return walk
                      do (decf left frames)))
       (steps (min (/ (max 0 left) 3) (1- (length walk))))
       (dead-end (and (not (eq walk trail)) (= steps (1- (length walk)))))
       (dim (watchcat-scene--faded-code-color scene 0.65))
       (place (lambda (node)
                (cons (watchcat-scene--column x (car node) 2 mirrored)
                      (+ watchcat-scene--headroom (cdr node)))))
       (edges (lambda (nodes count color)
                (cl-loop for (a b) on nodes repeat count
                         for (x0 . y0) = (funcall place a)
                         for (x1 . y1) = (funcall place b)
                         do (watchcat-scene--line scene x0 y0 x1 y1 color)))))
    (funcall edges trail (min frame watchcat-scene--trail-size) dim)
    (funcall edges walk steps
             (cond (dead-end #xffff8c1a)
                   ((= steps watchcat-scene--trail-size) watchcat-scene--code-light)
                   (t watchcat-scene--code-color)))
    (dolist (node (take (1+ frame) trail))
      (pcase-let ((`(,x . ,y) (funcall place node)))
        (watchcat-scene--rows scene '("XX" "XX") x y
                              `((?X . ,watchcat-scene--code-color)))))
    (when (>= left 0)
      (pcase-let ((`(,x . ,y) (funcall place (nth steps walk))))
        (watchcat-scene--dot scene x y (if dead-end #xffff8c1a
                                         watchcat-scene--code-light))))))

(defun watchcat-scene--arc-p (actor)
  "Return non-nil if the iron of ACTOR, which repairs itself, makes an arc."
  (let ((pause (watchcat-scene-actor-pause actor)))
    (and (> pause 10) (< (mod pause 20) 13))))

(defun watchcat-scene--draw-repair (scene actor)
  "Draw the iron with which ACTOR of SCENE repairs its front leg."
  (pcase-let*
      (((cl-struct watchcat-scene-actor x mirrored pause) actor)
       (frame (- watchcat-scene--repair-frames pause))
       (arc (watchcat-scene--arc-p actor))
       (top (+ watchcat-scene--headroom 42))
       ;; The iron touches the leg in the arc.
       (lift (if arc 0 2))
       (column (lambda (left width) (watchcat-scene--column x left width mirrored))))
    (cl-loop for color in '(#xff303040 #xff9a9aa8 #xff303040) for y from top
             do (watchcat-scene--line scene (funcall column 20 1) (- y 3)
                                      (funcall column (+ 10 lift) 1) (1+ y)
                                      color))
    (watchcat-scene--fill scene (funcall column (+ 8 lift) 2) (+ top 2) 2 #xfff5b942)
    (when arc
      (watchcat-scene--rows
       scene (if (evenp frame) '("..X.." ".XEX." "XEEEX" ".XEX." "..X..")
               '("X...X" ".XEX." ".EEE." ".XEX." "X...X"))
       (funcall column 4 5) top '((?X . #xff6ab0f3) (?E . #xffe8f6ff)))
      ;; Sparks fly up and fall.
      (dotimes (k 6)
        (let* ((age (mod (+ frame (* 3 k)) 12))
               (noise (watchcat-scene--noise k (/ (+ frame (* 3 k)) 12)))
               (speed (- (mod noise 5) 2)))
          (watchcat-scene--fill
           scene (funcall column (+ 6 (/ (* speed age) 3)) 1)
           (min (+ top 12)
                (+ top 2 (/ (* age age) 6) (- (/ (* age (+ 4 (mod noise 3))) 4))))
           1 (if (< age 6) watchcat-scene--spark-color #xffd9601a)))))))


;;; Actors

(defun watchcat-scene--draw-actor (scene actor)
  "Draw ACTOR of SCENE, without its shadow."
  (pcase-let*
      (((cl-struct watchcat-scene-actor sprite status colors home x target
                   mirrored wake clock)
        actor)
       (art (alist-get sprite watchcat-sprites))
       (awake (= wake watchcat-scene--awake))
       (way (and awake
                 (/= x target)
                 (funcall (if mirrored #'+ #'-) (- x home))))
       (sinks (watchcat-scene--sinks actor way))
       (beat (watchcat-scene--beat-frame actor))
       ;; The shaking of `watchcat-scene--motions', and its jolt.
       (broken (and awake (eq status 'error) (or (< beat 12) (<= 22 beat 24))))
       (x (if (and broken (oddp (/ beat 2))) (1+ x) x))
       (glyphs (and awake (alist-get status watchcat-sprites-eye-glyphs)))
       (activity (watchcat-scene--activity actor))
       (colors (watchcat-scene--eye-colors
                colors (or (cdr (aref watchcat-scene--poses wake))
                           (memq activity '(code helpers think))
                           (and (or awake (= wake watchcat-scene--lying))
                                (< clock watchcat-scene--blink)
                                (null glyphs)))))
       (colors (append (pcase activity
                         ;; Light under the lids.
                         ((or 'code 'helpers)
                          `((?A . ,watchcat-scene--code-color)
                            (?I . ,watchcat-scene--code-color)))
                         ;; Dark glasses, with the arc in them.
                         ('repair
                          (let* ((dark #xff1c2433)
                                 (glare (if (watchcat-scene--arc-p actor)
                                            #xffbfe8ff
                                          dark)))
                            `((?Q . ,dark) (?V . ,dark) (?A . ,dark)
                              (?P . ,glare) (?I . ,glare)))))
                       colors))
       ;; A glyph takes the place of the pupils, and tints the eye.
       (colors (if glyphs
                   (cl-flet ((tint (char)
                               (watchcat-scene--mix (alist-get char colors)
                                                    (alist-get ?X colors) 0.2)))
                     (append (mapcar (lambda (char) (cons char (tint ?E)))
                                     '(?Q ?A ?P ?I))
                             `((?V . ,(tint ?W)))
                             colors))
                 colors)))
    (dolist (part (plist-get art :parts))
      (watchcat-scene--draw-part scene part x sinks way colors mirrored))
    (when glyphs
      (watchcat-scene--draw-eyes scene (plist-get art :eyes) glyphs colors
                                 x (+ watchcat-scene--headroom (car sinks))
                                 mirrored))
    (when broken
      (pcase-let ((`(,left ,top . ,rows)
                   (nth (mod (/ beat 3) (length watchcat-scene--sparks))
                        watchcat-scene--sparks)))
        (watchcat-scene--rows
         scene rows
         (watchcat-scene--column x left (length (car rows)) mirrored)
         (+ watchcat-scene--headroom top (cdr sinks))
         `((?X . ,watchcat-scene--spark-color)))))
    (when (> (watchcat-scene-actor-cable actor) 0)
      (watchcat-scene--draw-cable scene actor))))

(defun watchcat-scene-draw (scene &optional selected)
  "Draw SCENE.
The actors whose ids are in SELECTED, a list, get a colored shadow."
  (fillarray (watchcat-scene-data scene) (watchcat-scene-background scene))
  (let* ((actors (watchcat-scene-actors scene))
         (selected-p (lambda (actor)
                       (memq (watchcat-scene-actor-id actor) selected))))
    (dolist (actor actors)
      (when (watchcat-scene-actor-halo actor)
        (watchcat-scene--draw-halo scene (watchcat-scene-actor-x actor))))
    (dolist (actor actors)
      (when (memq (watchcat-scene--activity actor) watchcat-scene--cable-tasks)
        (watchcat-scene--draw-rain scene (watchcat-scene-actor-x actor))))
    ;; Neighbors can stand on a shadow.  The colored ones go over the others.
    (dolist (actor (seq-remove selected-p actors))
      (watchcat-scene--draw-shadow scene actor nil))
    (dolist (actor (seq-filter selected-p actors))
      (watchcat-scene--draw-shadow scene actor t))
    (dolist (actor actors)
      (watchcat-scene--draw-actor scene actor))
    (dolist (actor actors)
      (pcase (watchcat-scene--activity actor)
        ('helpers (watchcat-scene--draw-helpers scene actor))
        ('think (watchcat-scene--draw-trail scene actor))
        ('repair (watchcat-scene--draw-repair scene actor)))))
  (canvas-refresh (watchcat-scene-image scene) 'reload-data))

(defun watchcat-scene-id-at (scene x)
  "Return the id of the front-most actor of SCENE at screen pixel X, or nil.
An actor is at X if X falls in the art columns of its sprite."
  (let ((column (/ x (watchcat-scene-scale scene))))
    (and-let* ((actor (cl-find-if
                       (lambda (actor)
                         (< -1 (- column (watchcat-scene-actor-x actor))
                            watchcat-sprites-width))
                       (watchcat-scene-actors scene) :from-end t)))
      (watchcat-scene-actor-id actor))))

(provide 'watchcat-scene)
;;; watchcat-scene.el ends here
