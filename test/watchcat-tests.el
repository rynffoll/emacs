;;; watchcat-tests.el --- Tests for watchcat -*- lexical-binding: t; -*-

;;; Commentary:

;; Run via `make test-watchcat'.

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'cl-lib)
(require 'desktop)
(require 'watchcat)
(require 'watchcat-gallery)

(defmacro watchcat-tests--with-row (status age &rest body)
  "Run BODY with `row', a Claude session in STATUS, quiet for AGE seconds."
  (declare (indent 2))
  `(with-temp-buffer
     (setq agents--session
           (agents--make-session :backend 'claude :directory "/tmp/proj/"
                                 :name "fix" :buffer (current-buffer)))
     (let ((row (list :buffer (current-buffer) :status ,status
                      :message "make \"test\""
                      :data (list :time (time-subtract nil ,age)
                                  :events '(("12:00:00" done "Bash" "ls"))))))
       ,@body)))

(defun watchcat-tests--spec (id sprite status &optional group)
  "Return the spec of an actor with ID, SPRITE, STATUS and GROUP."
  (list :id id :sprite sprite :status status :group group
        :color "#0000ff" :status-color "#ff0000"))

(defun watchcat-tests--actor (scene id)
  "Return the actor of SCENE with ID."
  (cl-find id (watchcat-scene-actors scene) :key #'watchcat-scene-actor-id))

(ert-deftest watchcat-test-sprites ()
  "Every part is inside the sprite."
  (pcase-dolist (`(,_ . ,sprite) watchcat-sprites)
    (pcase-dolist (`(,kind ,_ ,x ,y . ,rows) (plist-get sprite :parts))
      (should (memq kind '(pod head arms leg)))
      (should (<= (+ y (length rows)) watchcat-sprites-height))
      (should (<= (+ x (length (car rows))) watchcat-sprites-width)))))

(ert-deftest watchcat-test-sprite-chars ()
  "Every pixel of a part has a color."
  (let ((colors (watchcat-scene--eye-colors (watchcat-scene--palette 0) nil)))
    (pcase-dolist (`(,_ . ,sprite) watchcat-sprites)
      (pcase-dolist (`(,_ ,_ ,_ ,_ . ,rows) (plist-get sprite :parts))
        (dolist (row rows)
          (seq-doseq (char row)
            (should (or (eq char ?.) (assq char colors)))))))))

(ert-deftest watchcat-test-motions ()
  "The motions take a beat, and stay in the scene."
  (pcase-dolist (`(,_ . ,sinks) watchcat-scene--motions)
    (should (= (length sinks) watchcat-scene--beat))
    (should (< (- (seq-min sinks)) watchcat-scene--headroom))))

(ert-deftest watchcat-test-sparks ()
  "The center of a spark is on the body of every sprite."
  (pcase-dolist (`(,_ . ,sprite) watchcat-sprites)
    (pcase-dolist (`(,left ,top . ,rows) watchcat-scene--sparks)
      (let ((x (+ left (/ (length (car rows)) 2)))
            (y (+ top (/ (length rows) 2))))
        (should (seq-some
                 (pcase-lambda (`(,kind ,_ ,px ,py . ,part))
                   (and (memq kind '(pod head))
                        (< -1 (- y py) (length part))
                        (< -1 (- x px) (length (car part)))
                        (/= (aref (nth (- y py) part) (- x px)) ?.)))
                 (plist-get sprite :parts)))))))

(ert-deftest watchcat-test-shadow ()
  "A shadow differs from a light and from a black background."
  (dolist (background '("#ffffff" "#000000"))
    (let ((scene (watchcat-scene-create 300 1 background)))
      (should-not (eq (watchcat-scene-shadow scene)
                      (watchcat-scene-background scene))))))

(ert-deftest watchcat-test-stride ()
  "A foot on the ground goes back as fast as the body goes forward."
  (dotimes (way 16)
    (pcase-let ((`(,back . ,up) (aref watchcat-scene--stride way))
                (`(,next . ,next-up)
                 (aref watchcat-scene--stride (mod (1+ way) 16))))
      (should (= (abs (- next back)) 1))
      (when (= up next-up 0)
        (should (= (- next back) 1))))))

(ert-deftest watchcat-test-scene ()
  "A scene with work moves; a scene at rest does not."
  (let* ((scene (watchcat-scene-create 1500 5 "#ffffff"))
         (x (lambda (id)
              (watchcat-scene-actor-x (watchcat-tests--actor scene id)))))
    (watchcat-scene-set-actors
     scene (list (watchcat-tests--spec 'sleeper 'tachikoma 'idle)
                 (watchcat-tests--spec 'worker 'tachikoma 'working)
                 (watchcat-tests--spec 'waiter 'logicoma 'blocked)))
    (dotimes (_ 400)
      (should (watchcat-scene-step scene))
      (watchcat-scene-draw scene '(waiter sleeper)))
    (should (eq (watchcat-scene-id-at scene (* 5 (+ 5 (funcall x 'waiter))))
                'waiter))
    (watchcat-scene-set-actors
     scene (list (watchcat-tests--spec 'waiter 'logicoma 'done)))
    (dotimes (_ 800) (watchcat-scene-step scene))
    (setf (watchcat-scene-actor-clock (watchcat-tests--actor scene 'waiter)) 20)
    (should-not (watchcat-scene-step scene))))

(ert-deftest watchcat-test-work ()
  "An actor at work keeps its task until its status changes."
  (let ((scene (watchcat-scene-create 300 1 "#ffffff")))
    (cl-flet ((activities (status frames)
                (watchcat-scene-set-actors
                 scene (list (watchcat-tests--spec 'tachi 'tachikoma status)))
                (cl-loop repeat frames
                         do (watchcat-scene-step scene)
                         (watchcat-scene-draw scene)
                         collect (watchcat-scene--activity
                                  (watchcat-tests--actor scene 'tachi)))))
      (activities 'working 1)
      (dolist (task '(repair think helpers code))
        (watchcat-scene--start-task (watchcat-tests--actor scene 'tachi) task)
        ;; Long enough for a second stop.
        (should (equal (delq nil (delete-dups (activities 'working 900)))
                       (list task))))
      (activities 'working 100)
      (should (equal (delete-dups (activities 'error 60)) '(nil)))
      (should-not (watchcat-scene-actor-task
                   (watchcat-tests--actor scene 'tachi)))
      (should (= 0 (watchcat-scene-actor-cable
                    (watchcat-tests--actor scene 'tachi)))))))

(ert-deftest watchcat-test-cable ()
  "A cable holds while its actor works at home, also at a new one."
  (let ((scene (watchcat-scene-create 900 1 "#ffffff"))
        (specs (mapcar (lambda (id) (watchcat-tests--spec id 'tachikoma 'working))
                       '(tachi other third))))
    (cl-flet ((cables (frames)
                (cl-loop repeat frames
                         do (watchcat-scene-step scene)
                         collect (watchcat-scene-actor-cable
                                  (watchcat-tests--actor scene 'tachi)))))
      (watchcat-scene-set-actors scene (take 1 specs))
      (watchcat-scene--start-task (watchcat-tests--actor scene 'tachi) 'code)
      (cables watchcat-scene--cable-frames)
      (should (equal (delete-dups (cables 2000))
                     (list watchcat-scene--cable-frames)))
      (watchcat-scene-set-actors scene specs)
      (should (equal (delete-dups (cables 100))
                     (list watchcat-scene--cable-frames)))
      (let ((actor (watchcat-tests--actor scene 'tachi)))
        (should (= (watchcat-scene-actor-x actor)
                   (watchcat-scene-actor-home actor)))
        ;; Away from home, it walks back without the cable.
        (incf (watchcat-scene-actor-x actor) 16)
        (should (memq 0 (cables 1000)))
        (should (= (watchcat-scene-actor-cable actor)
                   watchcat-scene--cable-frames))
        (should (= (watchcat-scene-actor-x actor)
                   (watchcat-scene-actor-home actor)))))))

(ert-deftest watchcat-test-helpers ()
  "Helpers are drawn, but not over an actor."
  (let ((scene (watchcat-scene-create 300 1 "#ffffff")))
    (watchcat-scene-set-actors
     scene (list (watchcat-tests--spec 'tachi 'tachikoma 'working)))
    (let ((actor (watchcat-tests--actor scene 'tachi)))
      (watchcat-scene--start-task actor 'helpers)
      (dotimes (_ 120) (watchcat-scene-step scene))
      (watchcat-scene-draw scene)
      (let ((with (copy-sequence (watchcat-scene-data scene)))
            (without (watchcat-scene-data scene)))
        (setf (watchcat-scene-actor-task-data actor) nil)
        (watchcat-scene-draw scene)
        (should-not (equal with without))
        (dotimes (i (length with))
          (unless (eql (aref with i) (aref without i))
            (should (memql (aref without i)
                           (list (watchcat-scene-background scene)
                                 (watchcat-scene-shadow scene))))))))))

(ert-deftest watchcat-test-trails ()
  "The last walk takes each edge once; the others leave some."
  (dotimes (_ 20)
    (let* ((edges (lambda (walk)
                    (cl-loop for (a b) on walk while b
                             collect (sort (list a b)))))
           (walks (mapcar edges (watchcat-scene--trails)))
           (trail (car (last walks))))
      (should (length= (delete-dups (copy-sequence trail))
                       watchcat-scene--trail-size))
      (dolist (walk (butlast walks))
        (should (length< walk watchcat-scene--trail-size))
        (should (equal walk (delete-dups (copy-sequence walk))))
        (should-not (seq-difference walk trail))))))

(ert-deftest watchcat-test-way-home ()
  "An actor that ends its work in a pause walks home, not slides."
  (let ((scene (watchcat-scene-create 1500 5 "#ffffff")))
    (watchcat-scene-set-actors
     scene (list (watchcat-tests--spec 'tachi 'tachikoma 'done)))
    (let ((actor (watchcat-tests--actor scene 'tachi)))
      (incf (watchcat-scene-actor-x actor) 16)
      (setf (watchcat-scene-actor-pause actor) 13)
      (watchcat-scene-step scene)
      (should (= (watchcat-scene-actor-pause actor) 0))
      (dotimes (_ 20) (watchcat-scene-step scene))
      (should (= (watchcat-scene-actor-x actor)
                 (watchcat-scene-actor-home actor))))))

(ert-deftest watchcat-test-groups ()
  "Actors of a group stand close, and groups apart."
  (let ((scene (watchcat-scene-create 1200 2 "#ffffff")))
    (watchcat-scene-set-actors
     scene (mapcar (lambda (group)
                     (watchcat-tests--spec (gensym) 'tachikoma 'idle group))
                   '("a" "a" "b" nil nil)))
    (pcase-let ((`(,a ,a2 ,b ,c ,d)
                 (mapcar #'watchcat-scene-actor-home (watchcat-scene-actors scene)))
                (first (car (watchcat-scene-actors scene))))
      (should (= (- a2 a) watchcat-scene--group-step))
      (should (> (- b a2) watchcat-sprites-width))
      (should (> (- d c) watchcat-sprites-width))
      ;; It steps back, and does not turn to its neighbor.
      (setf (watchcat-scene-actor-target first) (+ a 8))
      (watchcat-scene--walk first)
      (should (= (watchcat-scene-actor-x first) (1+ a)))
      (should-not (watchcat-scene-actor-mirrored first)))))

(ert-deftest watchcat-test-blink ()
  "A done actor closes its eyes for three frames, then not for a beat or more."
  (let ((scene (watchcat-scene-create 1500 5 "#ffffff")))
    (watchcat-scene-set-actors
     scene (list (watchcat-tests--spec 'tachi 'tachikoma 'done)))
    (let ((actor (watchcat-tests--actor scene 'tachi)))
      (setf (watchcat-scene-actor-clock actor) 3)
      (should (equal (cl-loop repeat 4 collect (watchcat-scene-step scene))
                     '(t nil nil t)))
      (should (>= (watchcat-scene-actor-clock actor) watchcat-scene--beat)))))

(ert-deftest watchcat-test-wake ()
  "An idle actor sleeps at home, and only opens its eyes while selected."
  (let* ((scene (watchcat-scene-create 1500 5 "#ffffff"))
         (wake (lambda ()
                 (watchcat-scene-actor-wake
                  (watchcat-tests--actor scene 'tachi)))))
    (watchcat-scene-set-actors
     scene (list (watchcat-tests--spec 'tachi 'tachikoma 'idle)))
    (should (= (funcall wake) 0))
    (should-not (watchcat-scene-step scene))
    (dotimes (_ 100) (watchcat-scene-step scene '(tachi)))
    (should (= (funcall wake) watchcat-scene--lying))
    ;; It blinks.
    (setf (watchcat-scene-actor-clock (watchcat-tests--actor scene 'tachi)) 3)
    (should (equal (cl-loop repeat 4 collect (watchcat-scene-step scene '(tachi)))
                   '(t nil nil t)))
    (should-not (watchcat-scene-step scene '(tachi)))
    (dotimes (_ watchcat-scene--awake) (watchcat-scene-step scene))
    (should (= (funcall wake) 0))))

(ert-deftest watchcat-test-state ()
  "A session quiet for too long is marked, per status."
  (watchcat-tests--with-row 'working 60
    (should (equal (watchcat--state row) "working")))
  (watchcat-tests--with-row 'working 720
    (should (equal (watchcat--state row) "working, quiet 12m")))
  (watchcat-tests--with-row 'idle 7200
    (should (equal (watchcat--state row) "idle"))))

(ert-deftest watchcat-test-report ()
  "The report lists the sessions without the cat's."
  (watchcat-tests--with-row 'working 60
    (cl-letf (((symbol-function 'tab-bar-tree-agents-collect-rows)
               (lambda () (list row))))
      (let ((session (car (watchcat-report))))
        (should (equal (plist-get session :message) "make \"test\""))
        (should (equal (plist-get session :events)
                       '("12:00:00 done Bash ls"))))
      (let ((watchcat-directory "/tmp/proj"))
        (should-not (watchcat-report))))))

(ert-deftest watchcat-test-tab ()
  "The tab is created once, and `watchcat' keeps its two windows.
The cat starts in its directory, also inside a project."
  (ert-with-temp-directory dir
    (let ((watchcat-directory (expand-file-name "cat" dir))
          (project-vc-extra-root-markers '(".project"))
          (started 0))
      (make-directory (expand-file-name ".git" dir))
      (make-directory watchcat-directory)
      (make-empty-file (expand-file-name ".project" watchcat-directory))
      (cl-letf (((symbol-function 'agents-new)
                 (lambda (&rest _)
                   (incf started)
                   (switch-to-buffer (generate-new-buffer "cat"))
                   (setq agents--session
                         (agents--make-session
                          :backend 'claude :directory (agents--directory)
                          :buffer (current-buffer))))))
        (watchcat)
        (tab-bar-select-tab 1)
        (watchcat)
        (should (= started 1))
        (should (= (length (funcall tab-bar-tabs-function)) 2))
        (should (= (length (window-list)) 2))
        (let ((yard (watchcat-render)))
          (should (get-buffer-window yard))
          (should (memq yard tab-bar-tree-agents--buffers))
          (should (memq #'tab-bar-tree-agents--status-changed
                        tab-bar-status-change-hook))
          (kill-buffer yard)
          (should-not (memq yard tab-bar-tree-agents--buffers)))
        (should-not (memq #'tab-bar-tree-agents--status-changed
                          tab-bar-status-change-hook))))))

(defvar desktop-first-buffer)
(defvar desktop-buffer-ok-count)
(defvar desktop-buffer-fail-count)

(ert-deftest watchcat-test-desktop ()
  "desktop.el restores the yard and an agent tree in a window, not a popup."
  (cl-flet ((saved-p (buffer)
              (desktop-save-buffer-p nil (buffer-name buffer)
                                     'tab-bar-tree-buffer-mode))
            (restore (buffer)
              (let* ((desktop-io-file-version desktop-native-file-version)
                     (args (cdr (desktop-buffer-info buffer)))
                     (desktop-first-buffer nil)
                     (desktop-buffer-ok-count 0)
                     (desktop-buffer-fail-count 0)
                     (desktop-file-modtime (current-time)))
                (kill-buffer buffer)
                (should (apply #'desktop-create-buffer
                               desktop-native-file-version args)))))
    (let ((tree (tab-bar-tree-agents-render)))
      (should-not (saved-p tree))
      (save-window-excursion (tab-bar-tree-agents))
      (should (saved-p tree))
      (kill-buffer (restore tree)))
    (let ((yard (restore (watchcat-render))))
      (should (saved-p yard))
      (with-current-buffer yard
        (should watchcat-mode)
        (should (length= (overlays-in (point-min) (point-min)) 1))
        (should (eq tab-bar-tree-render-function #'watchcat-render))
        (should (equal default-directory (watchcat--directory))))
      (kill-buffer yard))))

(ert-deftest watchcat-test-spec ()
  "The cat has its sprite, and the colors of an actor are hex."
  (cl-letf (((symbol-function 'watchcat--tab-color) (lambda (_) "red"))
            ((symbol-function 'watchcat--status-color) (lambda (_) "#0000ff")))
    (watchcat-tests--with-row 'working 60
      (cl-letf (((symbol-function 'watchcat--cat-p) (lambda (_) t)))
        (let ((spec (watchcat--spec row)))
          (should (eq (plist-get spec :id) (current-buffer)))
          (should (eq (plist-get spec :sprite) 'tachikoma))
          (should (plist-get spec :halo))
          (should (equal (plist-get spec :color) "#bf3f3f"))
          (should (equal (plist-get spec :status-color) "#0000ff"))))
      (should (eq (plist-get (watchcat--spec row) :sprite)
                  (watchcat--sprite "/tmp/proj/"))))))

(ert-deftest watchcat-test-sprite ()
  "The working trees of a repository share its sprite."
  (ert-with-temp-directory dir
    (let ((main (expand-file-name "my_app/" dir))
          (tree (expand-file-name "other/" dir)))
      (make-directory (expand-file-name ".git" main) t)
      (make-directory tree)
      (with-temp-file (expand-file-name ".git" tree)
        (insert "gitdir: " main ".git/worktrees/other\n"))
      (cl-letf (((symbol-function 'md5)
                 (lambda (name &rest _)
                   (if (equal name "my_app") "00000001" "00000002"))))
        (should (eq (watchcat--sprite main) (caadr watchcat-sprites)))
        (should (eq (watchcat--sprite tree) (watchcat--sprite main)))))))

(ert-deftest watchcat-test-lines ()
  "A line has its session, or all sessions of its tab or group."
  (let ((a (generate-new-buffer "a")) (b (generate-new-buffer "b"))
        (c (generate-new-buffer "c")))
    (unwind-protect
        (with-temp-buffer
          (setq tab-bar-tree-agents-rows
                (list (list :buffer a :i 1 :tab '(tab (name . "x") (group . "g")))
                      (list :buffer b :i 1 :tab '(tab (name . "x") (group . "g")))
                      (list :buffer c :i 2 :tab '(tab (name . "y") (group . "g")))))
          (insert (propertize "g\n" 'tab-bar-tree '(group . "g"))
                  (propertize "x\n" 'tab-bar-tree '(tab . 1))
                  (propertize "a\n" 'tab-bar-tree '(tab . 1)
                              'tab-bar-tree-agents-session a))
          (should (equal (watchcat--sessions-at 1) (list a b c)))
          (should (equal (watchcat--sessions-at 3) (list a b)))
          (should (equal (watchcat--sessions-at 5) (list a)))
          (should (= (watchcat--session-position a) 5))
          (should (= (watchcat--session-position b) 3))
          ;; Without a line of its own: that of the group.
          (should (= (watchcat--session-position c) 1)))
      (mapc #'kill-buffer (list a b c)))))

(ert-deftest watchcat-test-gallery ()
  "Every row of the gallery has all sprites, and they stay in their columns."
  (cl-letf (((symbol-function 'watchcat--hex) (lambda (_) "#ffffff")))
    (with-temp-buffer
      (watchcat-gallery-mode)
      (watchcat-gallery--render 600)
      (should (= (length watchcat-gallery--rows)
                 (length watchcat-gallery-animations)))
      (dolist (row watchcat-gallery--rows)
        (let ((scene (plist-get row :scene)))
          (dotimes (_ 200) (watchcat-gallery--step row))
          (should (equal (mapcar #'watchcat-scene-actor-sprite
                                 (watchcat-scene-actors scene))
                         (mapcar #'car watchcat-sprites)))
          (dolist (actor (watchcat-scene-actors scene))
            (should (eq (watchcat-scene-actor-task actor)
                        (plist-get row :task)))
            (should (eq (watchcat-scene-actor-halo actor)
                        (plist-get row :halo)))
            (should (<= (abs (- (watchcat-scene-actor-x actor)
                                (watchcat-scene-actor-home actor)))
                        20))))))))

(ert-deftest watchcat-test-gallery-quit ()
  "To quit the gallery kills its buffer."
  (let ((buffer (generate-new-buffer "gallery")))
    (with-current-buffer buffer
      (watchcat-gallery-mode))
    (switch-to-buffer buffer)
    (quit-window)
    (should-not (buffer-live-p buffer))))

(ert-deftest watchcat-test-scale ()
  "Many actors get a smaller scale, and then more rows."
  (cl-letf (((symbol-function 'watchcat--hex) (lambda (_) "#ffffff")))
    (with-temp-buffer
      (setq watchcat--overlay (make-overlay 1 1))
      (let ((layout (lambda (count)
                      (watchcat--update-scenes
                       (cl-loop for id below count
                                collect (watchcat-tests--spec id 'tachikoma 'idle))
                       600)
                      (cons (watchcat-scene-scale (car watchcat--scenes))
                            (mapcar (lambda (scene)
                                      (length (watchcat-scene-actors scene)))
                                    watchcat--scenes)))))
        (should (equal (funcall layout 3) '(2 3)))
        (should (equal (funcall layout 7) '(1 7)))
        (should (equal (funcall layout 10) '(1 5 5)))
        ;; Two rows and an empty line, so that the tree starts on its own line.
        (let ((string (overlay-get watchcat--overlay 'before-string)))
          (should (= (cl-count ?\n string) 3))
          (should-not (get-text-property (1- (length string)) 'display string)))
        (watchcat--update-scenes nil 600)
        (should-not watchcat--scenes)))))

;;; watchcat-tests.el ends here
