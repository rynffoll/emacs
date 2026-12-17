;;; tab-theme-tests.el --- Tests for the tab-bar/tab-line decoration stack -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for tab-bar-color-bar, tab-bar-theme and tab-line-theme.
;;
;; Run via `make test-tab-theme'.

;;; Code:

(require 'ert)
(require 'tab-bar-status)
(require 'tab-bar-color-bar)
(require 'tab-bar-theme)
(require 'tab-line-theme)

(defun tab-theme-tests--tab (kind name &rest params)
  "Return a tab of KIND with NAME and PARAMS.
It has the format of `tab-bar--current-tab-make'."
  (cons kind (cons (cons 'name name) params)))

(defun tab-theme-tests--face-attr (string pos attribute)
  "Return ATTRIBUTE of the face at POS in STRING.
The `face' property can be a face name, a plist or a list of these."
  (named-let attr ((face (get-text-property pos 'face string)))
    (cond ((keywordp (car-safe face)) (plist-get face attribute))
          ((and face (symbolp face))
           ;; In batch, unset colors are the "unspecified-" strings.
           (let ((value (face-attribute face attribute nil t)))
             (unless (member value '(unspecified "unspecified-fg" "unspecified-bg"))
               value)))
          ((consp face) (seq-some (lambda (one) (attr one)) face)))))

(defun tab-theme-tests--snapshot (vars faces)
  "Return the values of VARS and the attributes of FACES.
The attributes include the override spec."
  (list (mapcar (lambda (s) (cons s (symbol-value s))) vars)
        (mapcar (lambda (f)
                  (cons f (list (face-attribute f :background nil nil)
                                (face-attribute f :foreground nil nil)
                                (face-attribute f :weight nil nil)
                                (get f 'face-override-spec))))
                faces)))

(defmacro tab-theme-tests--with-mode (&rest body)
  "Run BODY with `tab-bar-theme-mode' on, restoring it after.
Also drops the derived-color caches first: they outlive the mode."
  (declare (indent 0) (debug t))
  (let ((was-on (make-symbol "was-on")))
    `(let ((,was-on tab-bar-theme-mode))
       (unwind-protect
           (progn
             (tab-bar-theme-mode 1)
             (tab-bar-theme--drop-pairs)
             ,@body)
         (tab-bar-theme-mode (if ,was-on 1 -1))))))


;;; Coloring a tab or a group

(ert-deftest tab-bar-theme-test-position-color ()
  "With no policy, a tab takes the face of its place in the row, wrapping."
  (tab-theme-tests--with-mode
    (let* ((tab-bar-theme-tab-colors t)
           (tab-bar-theme-tab-color-face-function nil)
           (a (tab-theme-tests--tab 'current-tab "a"))
           (b (tab-theme-tests--tab 'tab "b")))
      (should (eq (tab-bar-theme--tab-color-face a 1 'tabs)
                  (nth 0 tab-bar-theme-color-faces)))
      (should (eq (tab-bar-theme--tab-color-face b 2 'tabs)
                  (nth 1 tab-bar-theme-color-faces)))
      (should (equal (tab-bar-theme--tab-label-spec b nil 2 'tabs)
                     (cdr (tab-bar-theme--face-pair (nth 1 tab-bar-theme-color-faces)))))
      (should (eq (tab-bar-theme--tab-color-face
                   b (1+ (length tab-bar-theme-color-faces)) 'tabs)
                  (nth 0 tab-bar-theme-color-faces))))))

(ert-deftest tab-bar-theme-test-policy-color ()
  "A tab the policy answers for keeps its own pair; one it does not is bare."
  (tab-theme-tests--with-mode
    (let* ((tab-bar-theme-tab-colors t)
           (tab-bar-theme-tab-color-face-function
            (lambda (tab) (and (alist-get 'mine tab) 'tab-bar-theme-color-3)))
           (mine (tab-theme-tests--tab 'current-tab "m" '(mine . t)))
           (other (tab-theme-tests--tab 'tab "o")))
      (should (equal (tab-bar-theme--tab-label-spec mine t 1 'tabs)
                     (car (tab-bar-theme--face-pair 'tab-bar-theme-color-3))))
      ;; Left uncolored: its label takes no spec of its own.
      (should-not (tab-bar-theme--tab-label-spec other nil 2 'tabs)))))

(ert-deftest tab-bar-theme-test-tab-colors-gate ()
  "`tab-bar-theme-tab-colors' gates whether tabs, groups, both, or neither color."
  (tab-theme-tests--with-mode
    (let* ((tab-bar-theme-tab-color-face-function
            (lambda (tab) (and (alist-get 'mine tab) 'tab-bar-theme-color-3)))
           (mine (tab-theme-tests--tab 'current-tab "m" '(mine . t)))
           (hand (tab-theme-tests--tab 'tab "h" '(tab-bar-theme-color . tab-bar-theme-color-1))))
      (let ((tab-bar-theme-tab-colors 'groups))
        (tab-bar-theme--drop-pairs)
        (should-not (tab-bar-theme--tab-color-face mine 1 'tabs))
        (should-not (tab-bar-theme--tab-color-face hand 2 'tabs))
        (should (eq (tab-bar-theme--tab-color-face
                     (tab-theme-tests--tab 'tab "g" '(group . "grp")) 1 'groups)
                    (tab-bar-theme-color-from-key "grp"))))
      (let ((tab-bar-theme-tab-colors nil))
        (tab-bar-theme--drop-pairs)
        (should-not (tab-bar-theme--tab-color-face mine 1 'tabs))
        (should-not (tab-bar-theme--tab-color-face mine 1 'groups))))))

(ert-deftest tab-bar-theme-test-group-not-a-tab ()
  "The color of a group depends only on its name.
The label is made from the first tab of the group, but the color, the
policy and the index of that tab have no effect."
  (tab-theme-tests--with-mode
    (let* ((tab-bar-theme-tab-colors t)
           (tab-bar-theme-tab-color-face-function
            (lambda (tab) (and (alist-get 'mine tab) 'tab-bar-theme-color-3)))
           (hand (tab-theme-tests--tab 'tab "h" '(mine . t) '(group . "grp")
                                       '(tab-bar-theme-color . tab-bar-theme-color-1))))
      (should (eq (tab-bar-theme--tab-color-face hand 4 'tabs) 'tab-bar-theme-color-1))
      (should (eq (tab-bar-theme--tab-color-face hand 4 'groups)
                  (tab-bar-theme-color-from-key "grp")))
      (should (eq (tab-bar-theme--tab-color-face hand 9 'groups)
                  (tab-bar-theme--tab-color-face hand 4 'groups)))
      (should (eq (tab-bar-theme--tab-color-face
                   (tab-theme-tests--tab 'tab "m" '(mine . t) '(group . "other")) 4 'groups)
                  (tab-bar-theme-color-from-key "other"))))))

(ert-deftest tab-bar-theme-test-group-color-fallback ()
  "A tab without a policy color gets the color of its group, if any."
  (tab-theme-tests--with-mode
    (let* ((tab-bar-theme-tab-colors t)
           (tab-bar-theme-tab-color-face-function #'ignore)
           (grouped (tab-theme-tests--tab 'tab "g" '(group . "grp")))
           (loose (tab-theme-tests--tab 'tab "l")))
      (should (eq (tab-bar-theme--tab-color-face grouped 1 'tabs)
                  (tab-bar-theme-color-from-key "grp")))
      (should-not (tab-bar-theme--tab-color-face loose 2 'tabs))
      ;; A color the policy does name outranks the group's.
      (let ((tab-bar-theme-tab-color-face-function
             (lambda (_tab) 'tab-bar-theme-color-5)))
        (tab-bar-theme--drop-pairs)
        (should (eq (tab-bar-theme--tab-color-face grouped 1 'tabs)
                    'tab-bar-theme-color-5))))))

(ert-deftest tab-bar-theme-test-hand-set-color ()
  "A color set on the tab itself outranks the policy, with or without one."
  (tab-theme-tests--with-mode
    (let* ((tab-bar-theme-tab-colors t)
           (tab-bar-theme-tab-color-face-function
            (lambda (tab) (and (alist-get 'mine tab) 'tab-bar-theme-color-3)))
           (mine (tab-theme-tests--tab 'current-tab "m" '(mine . t)))
           (other (tab-theme-tests--tab 'tab "o")))
      (nconc mine (list (cons 'tab-bar-theme-color 'tab-bar-theme-color-1)))
      (tab-bar-theme--drop-pairs)
      (should (eq (tab-bar-theme--tab-color-face mine 1 'tabs) 'tab-bar-theme-color-1))
      (should (equal (tab-bar-theme--tab-label-spec mine t 1 'tabs)
                     (car (tab-bar-theme--face-pair 'tab-bar-theme-color-1))))
      (setq tab-bar-theme-tab-color-face-function nil)
      (tab-bar-theme--drop-pairs)
      (should (eq (tab-bar-theme--tab-color-face mine 1 'tabs) 'tab-bar-theme-color-1))
      (should (eq (tab-bar-theme--tab-color-face other 2 'tabs)
                  (nth 1 tab-bar-theme-color-faces))))))

(ert-deftest tab-bar-theme-test-tab-color ()
  "`tab-bar-theme-tab-color' gives a tab's own color, nil for none.
A nil TAB answers nil without asking the tab policy function."
  (tab-theme-tests--with-mode
    (unwind-protect
        (progn
          (face-spec-set 'tab-bar-theme-color-1 '((t :foreground "#7f0000"))
                        'face-override-spec)
          (tab-bar-theme--drop-pairs)
          (let* ((tab-bar-theme-tab-colors t)
                 (calls 0)
                 (tab-bar-theme-tab-color-face-function
                  (lambda (_tab) (incf calls) nil))
                 (a (tab-theme-tests--tab
                     'tab "a" '(tab-bar-theme-color . tab-bar-theme-color-1))))
            (should (equal (tab-bar-theme-tab-color a 1) "#7f0000"))
            (should-not (tab-bar-theme-tab-color nil nil))
            (should (= calls 0))))
      (face-spec-set 'tab-bar-theme-color-1 nil 'face-override-spec)
      (tab-bar-theme--drop-pairs))))

(ert-deftest tab-bar-theme-test-last-color-cache ()
  "Asking for the same tab, index, and axis twice runs the policy once."
  (tab-theme-tests--with-mode
    (let* ((tab-bar-theme-tab-colors t)
           (calls 0)
           (tab-bar-theme-tab-color-face-function
            (lambda (tab)
              (incf calls)
              (and (alist-get 'mine tab) 'tab-bar-theme-color-3)))
           (a (tab-theme-tests--tab 'tab "a" '(mine . t))))
      (tab-bar-theme--tab-color-face a 1 'tabs)
      (tab-bar-theme--tab-color-face a 1 'tabs)
      (should (= calls 1))
      (tab-bar-theme--tab-color-face (tab-theme-tests--tab 'tab "b") 2 'tabs)
      (tab-bar-theme--tab-color-face a 1 'tabs)
      (should (= calls 3)))))

(ert-deftest tab-bar-theme-test-set-tab-color-command ()
  "`tab-bar-theme-set-tab-color' writes onto, and clears, the current tab."
  (let ((saved-tabs (frame-parameter nil 'tabs))
        (mine (tab-theme-tests--tab 'current-tab "m")))
    (unwind-protect
        (progn
          (set-frame-parameter nil 'tabs (list mine (tab-theme-tests--tab 'tab "o")))
          (tab-bar-theme-set-tab-color 'tab-bar-theme-color-2)
          (should (eq (alist-get 'tab-bar-theme-color (tab-bar--current-tab-find))
                      'tab-bar-theme-color-2))
          (tab-bar-theme-set-tab-color nil)
          (should-not (assq 'tab-bar-theme-color (tab-bar--current-tab-find)))
          (should (eq (car (tab-bar--current-tab-find)) 'current-tab)))
      (set-frame-parameter nil 'tabs saved-tabs))))

(ert-deftest tab-bar-theme-test-lazy-pair-build ()
  "The color pair of a tab is made when the tab is first formatted."
  (tab-theme-tests--with-mode
    (let* ((tab-bar-theme-tab-colors t)
           (tab-bar-theme-tab-color-face-function
            (lambda (tab) (and (alist-get 'mine tab) 'tab-bar-theme-color-3)))
           (late (tab-theme-tests--tab 'tab "late" '(mine . t))))
      (tab-bar-theme--tab-label-spec late nil 2 'tabs)
      (should (gethash 'tab-bar-theme-color-3 tab-bar-theme--pair-cache)))))

(ert-deftest tab-bar-theme-test-inactive-blend-dimming ()
  "A color spec names the color outright; a number mixes toward FULL."
  (should (equal (tab-bar-theme--resolve-color "#123456" "#000000" "#ffffff")
                 "#123456"))
  (should (equal (tab-bar-theme--resolve-color 0.5 "#000000" "#ffffff")
                 (tab-bar-theme--blend-color "#000000" "#ffffff" 0.5)))
  (should (equal (tab-bar-theme--resolve-color nil "#000000" "#ffffff")
                 "#ffffff")))

(ert-deftest tab-bar-theme-test-face-fg-or-bg ()
  "Use the background of a face if its foreground is that of `default'.
For example, the color of `highlight' is its background."
  (let ((default-fg (face-foreground 'default nil 'default)))
    (unwind-protect
        (progn
          (face-spec-set 'tab-bar-theme-color-1
                        `((t :foreground ,default-fg :background "#123456"))
                        'face-override-spec)
          (face-spec-set 'tab-bar-theme-color-2
                        '((t :foreground "#7f0000" :background "#123456"))
                        'face-override-spec)
          (should (equal (tab-bar-theme--face-fg-or-bg 'tab-bar-theme-color-1) "#123456"))
          (should (equal (tab-bar-theme--face-fg-or-bg 'tab-bar-theme-color-2) "#7f0000")))
      (face-spec-set 'tab-bar-theme-color-1 nil 'face-override-spec)
      (face-spec-set 'tab-bar-theme-color-2 nil 'face-override-spec))))

(ert-deftest tab-bar-theme-test-group-label-format ()
  "The group's name formatting, with and without the current hint."
  (tab-theme-tests--with-mode
    (let ((tab-bar-theme-tab-colors t)
          (tab-bar-tab-hints t)
          (g (tab-theme-tests--tab 'tab "b" '(group . "grp"))))
      (should (string-match-p "3" (tab-bar-theme-tab-group-format g 3 nil)))
      (should (equal (string-trim (substring-no-properties
                                   (tab-bar-theme-tab-group-format g 3 t)))
                     "grp"))
      (let* ((rendered (tab-bar-theme-tab-group-format g 3 nil))
             (color (plist-get (tab-bar-theme--tab-label-spec g nil 3 'groups)
                              :foreground)))
        ;; The color covers the hint and the padding too.
        (dotimes (pos (length rendered))
          (should (equal (tab-theme-tests--face-attr rendered pos :foreground)
                        color))
          (should-not (tab-theme-tests--face-attr rendered pos :underline)))))))

(ert-deftest tab-bar-theme-test-group-label-pipeline ()
  "Group label formatters of three packages compose like tab formatters.
The fold marker and the state counts keep their own faces under the
group's color; the color bar leads the label."
  (tab-theme-tests--with-mode
    (let* ((tab-bar-theme-tab-colors t)
           (tab-bar-tab-hints nil)
           (tab-bar-status-functions
            (list (lambda (buffer)
                    (and (eq buffer (window-buffer)) '(:status blocked)))))
           (tab-bar-status-tab-predicate (lambda (tab _dir) (alist-get 'group tab)))
           (tab-bar-status--entries 'unset)
           (tab-bar-theme-tab-group-format-functions
            '(tab-bar-status-tab-group-format
              tab-bar-theme-tab-group-format-padding
              tab-bar-theme-tab-group-format-fold
              tab-bar-color-bar-tab-group-format
              tab-bar-theme-tab-group-format-face))
           (g (tab-theme-tests--tab 'tab "b" '(group . "grp")))
           (tab-bar-tabs-function (lambda (&optional _frame) (list g))))
      (let* ((label (tab-bar-theme-tab-group-format g 3 nil))
             (text (substring-no-properties label))
             (fold (string-search "›" text))
             (mark (string-search "●" text)))
        (should (string-match-p "› *grp ●¹" text))
        (should (memq 'shadow (ensure-list (get-text-property fold 'face label))))
        (should (eq (car (ensure-list (get-text-property mark 'face label)))
                    'warning))
        (should (memq 'tab-bar-tab-group-inactive
                      (ensure-list (get-text-property 0 'face label)))))
      ;; Open: no counts, the open marker.
      (should-not (string-search
                   "●" (tab-bar-theme-tab-group-format g 3 t)))
      (should (string-search
               "⌵" (tab-bar-theme-tab-group-format g 3 t))))))

(ert-deftest tab-bar-theme-test-color-key-function ()
  "A tab is colored by its key, after a face function and a hand-set color."
  (tab-theme-tests--with-mode
    (let* ((tab-bar-theme-tab-colors t)
           (tab-bar-theme-tab-color-face-function nil)
           (tab-bar-theme-tab-color-key-function
            (lambda (tab) (alist-get 'key tab)))
           (a (tab-theme-tests--tab 'tab "a" '(key . "/x/")))
           (b (tab-theme-tests--tab 'tab "b")))
      (should (eq (tab-bar-theme--tab-color-face a 1 'tabs)
                  (tab-bar-theme-color-from-key "/x/")))
      ;; No key: the group's color, here none.
      (should-not (tab-bar-theme--tab-color-face b 2 'tabs))
      (let ((tab-bar-theme-tab-color-face-function
             (lambda (_tab) 'tab-bar-theme-color-3)))
        (tab-bar-theme--drop-pairs)
        (should (eq (tab-bar-theme--tab-color-face a 1 'tabs)
                    'tab-bar-theme-color-3))))))

(ert-deftest tab-bar-theme-test-color-from-key ()
  "`tab-bar-theme-color-from-key' hashes a string to a stable, nil-safe face."
  (should (eq (tab-bar-theme-color-from-key "/tmp/x/")
              (tab-bar-theme-color-from-key "/tmp/x/")))
  (should-not (tab-bar-theme-color-from-key nil)))



;;; Mode lifecycle

(ert-deftest tab-bar-theme-test-mode-roundtrip ()
  "Disabling the mode restores all that it changed, also after two enables.
To disable it again has no effect.  The mode does not change
`tab-bar-tab-name-format-functions'."
  (tab-bar-theme-mode -1)
  (unwind-protect
      (let* ((vars '(tab-bar-tab-face-function tab-bar-tab-group-face-function
                     tab-bar-tab-group-format-function
                     tab-bar-tab-name-format-functions))
             (faces '( tab-bar tab-bar-tab tab-bar-tab-inactive
                       tab-bar-tab-ungrouped tab-bar-tab-group-inactive
                       tab-bar-tab-group-current))
             (snap (lambda () (tab-theme-tests--snapshot vars faces)))
             (before (funcall snap)))
        (tab-bar-theme-mode 1)
        (tab-bar-theme-mode 1)
        (should-not (equal before (funcall snap)))
        (tab-bar-theme-mode -1)
        (should (equal before (funcall snap)))
        (tab-bar-theme-mode -1))
    (tab-bar-theme-mode -1)))


;;; tab-bar-color-bar

(ert-deftest tab-bar-color-bar-test-build ()
  "`tab-bar-color-bar-build' returns a bar in COLOR and caches it.
An undefined COLOR gives a blank of the same length.  Width 0 gives an
empty string."
  (let ((tab-bar-color-bar-width 4))
    (let ((none (tab-bar-color-bar-build "not-a-color"))
          (real (tab-bar-color-bar-build "#7f0000")))
      (should (> (length none) 0))
      (should (equal (length none) (length real))))
    (should (> (length (tab-bar-color-bar-build nil)) 0))
    (let ((a (tab-bar-color-bar-build "#7f0000"))
          (b (tab-bar-color-bar-build "#7f0000")))
      (should (> (length a) 0))
      (should (eq a b)))
    (let ((tab-bar-color-bar-width 0))
      (should (equal (tab-bar-color-bar-build "#7f0000") "")))))

(ert-deftest tab-bar-color-bar-test-width-fraction ()
  "A float width is a fraction of the frame's character width.
An integer stays literal pixels, unaffected by font size; a fraction
still draws at least one pixel rather than rounding itself away."
  (let ((tab-bar-color-bar-width 0.5))
    (should (tab-bar-color-bar--drawn-p))
    (should (= (tab-bar-color-bar--width)
              (max 1 (round (* 0.5 (frame-char-width)))))))
  (let ((tab-bar-color-bar-width 4))
    (should (= (tab-bar-color-bar--width) 4)))
  (let ((tab-bar-color-bar-width 0.0))
    (should-not (tab-bar-color-bar--drawn-p)))
  ;; Two different resolved widths must not share a cache slot: reusing a
  ;; bar built for another width is how a font-size change would go stale.
  (let ((tab-bar-color-bar--cache (make-hash-table :test #'equal)))
    (let ((tab-bar-color-bar-width 4)) (tab-bar-color-bar-build "#123456"))
    (let ((tab-bar-color-bar-width 10)) (tab-bar-color-bar-build "#123456"))
    (should (= (hash-table-count tab-bar-color-bar--cache) 2))))

(ert-deftest tab-bar-color-bar-test-build-inactive-cache ()
  "A tab that is not current gets its own cache slot, not the current one's."
  (let ((tab-bar-color-bar--cache (make-hash-table :test #'equal)))
    (tab-bar-color-bar-build "#123456")
    (tab-bar-color-bar-build "#123456" t)
    (should (= (hash-table-count tab-bar-color-bar--cache) 2))))

(ert-deftest tab-bar-color-bar-test-build-inactive-symbol ()
  "On a text terminal, a tab that is not current gets the inactive symbol.
The symbols are ASCII: in batch, `char-displayable-p' can reject the
block elements."
  (let ((tab-bar-color-bar--cache (make-hash-table :test #'equal))
        (tab-bar-color-bar-symbol "F")
        (tab-bar-color-bar-inactive-symbol "n"))
    (should (equal (substring-no-properties (tab-bar-color-bar-build "#123456" t)) "F"))
    (should (equal (substring-no-properties (tab-bar-color-bar-build "#123456")) "n"))))

(ert-deftest tab-bar-color-bar-test-build-face ()
  "FACE is appended behind the bar and has its own cache slot.
On a text terminal, the color of the bar is a face too: FACE must not
override it."
  (let ((tab-bar-color-bar--cache (make-hash-table :test #'equal))
        (tab-bar-color-bar-symbol "F"))
    (let ((bare (tab-bar-color-bar-build "#123456"))
          (faced (tab-bar-color-bar-build "#123456" nil 'tab-bar-tab)))
      (should (equal (tab-theme-tests--face-attr bare 0 :foreground) "#123456"))
      (should (equal (tab-theme-tests--face-attr faced 0 :foreground) "#123456"))
      (should-not (memq 'tab-bar-tab (get-text-property 0 'face bare)))
      (should (memq 'tab-bar-tab (get-text-property 0 'face faced)))
      (should (= (hash-table-count tab-bar-color-bar--cache) 2)))))

(ert-deftest tab-bar-color-bar-test-tab-name-format-guard ()
  "`tab-bar-color-bar-tab-name-format' is a no-op with no color function.
A nil color keeps the bar's width as a blank."
  (let ((tab (tab-theme-tests--tab 'tab "f")))
    (let ((tab-bar-color-bar-color-function nil))
      (should (equal (tab-bar-color-bar-tab-name-format "f" tab 1) "f")))
    (let ((tab-bar-color-bar-color-function (lambda (_tab _i) "#7f0000")))
      (should (string-suffix-p "f" (tab-bar-color-bar-tab-name-format "f" tab 1)))
      (should (> (length (tab-bar-color-bar-tab-name-format "f" tab 1)) 1)))
    (let ((tab-bar-color-bar-color-function #'ignore))
      (should (string-suffix-p "f" (tab-bar-color-bar-tab-name-format "f" tab 1)))
      (should (> (length (tab-bar-color-bar-tab-name-format "f" tab 1)) 1)))))

(ert-deftest tab-bar-color-bar-test-separator ()
  "`tab-bar-color-bar-separator' is empty without a color function.
With one, it has the muted color and does not call the function."
  (let (seen)
    (let ((tab-bar-color-bar-color-function nil))
      (should (equal (tab-bar-color-bar-separator) "")))
    (let ((tab-bar-color-bar-color-function
           (lambda (tab i) (setq seen (list tab i)) "#7f0000")))
      (should (> (length (tab-bar-color-bar-separator)) 0))
      (should-not seen))))

(ert-deftest tab-bar-color-bar-test-mix ()
  "A number mixes the background with the target color.
A string is used as is.  Nil gives the target."
  (let ((tab-bar-color-bar--color-cache (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (face-spec-set 'tab-bar-tab '((t :background "#000000" :foreground "#ffffff"))
                        'face-override-spec)
          (should (equal (tab-bar-color-bar--mix 0.5 'tab-bar-tab "#ff0000")
                         (apply #'color-rgb-to-hex
                                (append (color-blend '(1.0 0.0 0.0) '(0.0 0.0 0.0) 0.5)
                                        '(2)))))
          (should (equal (tab-bar-color-bar--mix "#123456" 'tab-bar-tab "#ff0000")
                         "#123456"))
          (should (equal (tab-bar-color-bar--mix nil 'tab-bar-tab "#ff0000") "#ff0000"))
          ;; No target: the face's foreground.
          (should (equal (tab-bar-color-bar--mix nil 'tab-bar-tab) "#ffffff")))
      (face-spec-set 'tab-bar-tab nil 'face-override-spec))))

;;; tab-line-theme

(ert-deftest tab-line-theme-test-mode-roundtrip ()
  "Enabling and disabling `tab-line-theme-mode' is a clean round-trip."
  (tab-line-theme-mode -1)
  (unwind-protect
      (let* ((vars '(tab-line-tab-name-function))
             (faces '( tab-line tab-line-tab tab-line-tab-current
                       tab-line-tab-inactive tab-line-tab-group tab-line-highlight))
             (snap (lambda () (tab-theme-tests--snapshot vars faces)))
             (before (funcall snap)))
        (tab-line-theme-mode 1)
        (tab-line-theme-mode 1)
        (should-not (equal before (funcall snap)))
        (tab-line-theme-mode -1)
        (should (equal before (funcall snap))))
    (tab-line-theme-mode -1)))

(ert-deftest tab-line-theme-test-doric-inheritance-cycle ()
  "Toggle the mode under a theme in which `tab-line' faces inherit.
In doric-themes, `tab-line-tab' inherits `tab-line-tab-current'.  The
specs of the mode must not close an inheritance cycle."
  (let ((dir (car (last (seq-filter
                        #'file-directory-p
                        (file-expand-wildcards
                         (expand-file-name "elpa/doric-themes-*")))))))
    (skip-unless dir)
    (add-to-list 'load-path dir)
    (add-to-list 'custom-theme-load-path dir)
    (unwind-protect
        (progn
          (load-theme 'doric-cherry :no-confirm)
          (tab-line-theme-mode 1)
          (tab-line-theme-mode -1)
          (tab-line-theme-mode 1)
          (load-theme 'doric-cherry :no-confirm)
          (tab-line-theme-mode -1))
      (tab-line-theme-mode -1)
      (disable-theme 'doric-cherry))))

;;; tab-theme-tests.el ends here
