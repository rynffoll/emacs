;;; tab-bar-tree-tests.el --- Tests for tab-bar-tree -*- lexical-binding: t; -*-

;;; Commentary:

;; Run via `make test-tab-bar-tree'.

;;; Code:

(require 'ert)
(require 'desktop)
(require 'tab-bar-tree)

(defun tab-bar-tree-tests--goto-line (line)
  "Move point to the start of LINE and return point."
  (goto-char (point-min))
  (forward-line (1- line))
  (point))

(defmacro tab-bar-tree-tests--with-tabs (names &rest body)
  "Run BODY with the mode on and one tab per buffer in NAMES, the last current."
  (declare (indent 1))
  `(let ((tab-bar-show nil)
         (tab-bar-tab-name-format-functions
          (cons #'tab-bar-tree-tab-name-format-marker
                (default-value 'tab-bar-tab-name-format-functions)))
         (inhibit-message t))
     (unwind-protect
         (progn
           (switch-to-buffer (get-buffer-create ,(car names)))
           (tab-bar-tree-mode 1)
           (dolist (name ',(cdr names))
             (tab-bar-new-tab)
             (switch-to-buffer (get-buffer-create name)))
           ,@body)
       (tab-bar-tree-mode -1)
       (tab-bar-close-other-tabs)
       (tab-bar-rename-tab "")
       (tab-bar-change-tab-group "")
       (setq tab-bar-closed-tabs nil)
       (delete-other-windows))))

(defun tab-bar-tree-tests--lines ()
  "Return the lines of the selected frame's tree."
  (with-current-buffer (tab-bar-tree--buffer)
    (split-string (buffer-substring-no-properties (point-min) (point-max))
                  " x?\n" t)))

(defun tab-bar-tree-tests--tree-window ()
  (get-buffer-window (tab-bar-tree--buffer)))

(ert-deftest tab-bar-tree-test-close-and-rename-refresh ()
  (tab-bar-tree-tests--with-tabs ("A" "B" "C")
    (tab-bar-close-tab 1)
    (should (equal (tab-bar-tree-tests--lines) '("B" "C")))
    (tab-bar-rename-tab "R")
    (should (equal (tab-bar-tree-tests--lines) '("B" "R")))))

(ert-deftest tab-bar-tree-test-automatic-name-follows-buffer ()
  "A buffer change renames the current tab in the tree, after a timer.
A tab with an explicit name is skipped."
  (tab-bar-tree-tests--with-tabs ("A" "B")
    (unwind-protect
        (progn
          (let ((before (tab-bar-tree-tests--lines)))
            (switch-to-buffer (get-buffer-create "C"))
            (tab-bar-tree--window-change (selected-frame))
            (should tab-bar-tree--name-timer)
            ;; Deferred: not rendered yet.
            (should (equal (tab-bar-tree-tests--lines) before)))
          (timer-event-handler tab-bar-tree--name-timer)
          (should-not tab-bar-tree--name-timer)
          (should (equal (tab-bar-tree-tests--lines) '("A" "C")))
          ;; Unchanged name: no render scheduled.
          (tab-bar-tree--window-change (selected-frame))
          (should-not tab-bar-tree--name-timer)
          ;; Explicit name: skipped.
          (tab-bar-rename-tab "R")
          (switch-to-buffer (get-buffer-create "D"))
          (tab-bar-tree--window-change (selected-frame))
          (should-not tab-bar-tree--name-timer))
      (when tab-bar-tree--name-timer
        (cancel-timer tab-bar-tree--name-timer)
        (setq tab-bar-tree--name-timer nil)))))

(ert-deftest tab-bar-tree-test-render-keeps-window-point ()
  (tab-bar-tree-tests--with-tabs ("A" "B" "C")
    (let ((window (tab-bar-tree-tests--tree-window)))
      (set-window-point window (with-current-buffer (window-buffer window)
                                 (tab-bar-tree-tests--goto-line 3)))
      (tab-bar-tree-refresh)
      (should (= 3 (with-current-buffer (window-buffer window)
                     (line-number-at-pos (window-point window))))))))

(ert-deftest tab-bar-tree-test-click-keeps-selected-window ()
  (tab-bar-tree-tests--with-tabs ("A" "C")
    (tab-bar-select-tab 1)
    (let ((b (split-window-right)))
      (set-window-buffer b (get-buffer-create "B"))
      (select-window b)
      (select-window (get-buffer-window "A")))
    (let* ((window (tab-bar-tree-tests--tree-window))
           (pos (with-current-buffer (window-buffer window)
                  (save-excursion (tab-bar-tree-tests--goto-line 2)))))
      (tab-bar-tree-select `(mouse-1 (,window ,pos (0 . 0) 0))))
    (tab-bar-select-tab 1)
    (should (equal (buffer-name) "A"))))

(ert-deftest tab-bar-tree-test-click-folds-in-tree-buffer ()
  (tab-bar-tree-tests--with-tabs ("A" "B")
    (tab-bar-change-tab-group "g")
    (tab-bar-select-tab 1)
    (tab-bar-change-tab-group "f")
    (let* ((window (tab-bar-tree-tests--tree-window))
           (pos (with-current-buffer (window-buffer window)
                         (save-excursion (tab-bar-tree-tests--goto-line 1)))))
      (tab-bar-tree-select `(mouse-1 (,window ,pos (0 . 0) 0))))
    (should-not tab-bar-tree--toggled)
    (should (equal (buffer-local-value 'tab-bar-tree--toggled
                                       (tab-bar-tree--buffer))
                   '((group . "g"))))))

(ert-deftest tab-bar-tree-test-key-leaves-tree ()
  (tab-bar-tree-tests--with-tabs ("A" "C")
    (tab-bar-select-tab 1)
    (tab-bar-tree-get-focus)
    (tab-bar-tree-tests--goto-line 2)
    (tab-bar-tree-select)
    (should (equal (mapcar (lambda (tab) (alist-get 'name tab)) (tab-bar-tabs))
                   '("A" "C")))
    (tab-bar-select-tab 1)
    (should (equal (buffer-name) "A"))))

(defun tab-bar-tree-tests--window-buffers ()
  (mapcar (lambda (w) (buffer-name (window-buffer w)))
          (window-list nil 'nomini)))

(ert-deftest tab-bar-tree-test-mode-off-drops-window-from-tabs ()
  (tab-bar-tree-tests--with-tabs ("A" "B" "C")
    (tab-bar-close-tab 1)
    (tab-bar-tree-mode -1)
    (should-not (tab-bar-tree-buffers))
    (tab-bar-select-tab 1)
    (should (equal (tab-bar-tree-tests--window-buffers) '("B")))
    (tab-bar-undo-close-tab)
    (should (equal (tab-bar-tree-tests--window-buffers) '("A")))))

(ert-deftest tab-bar-tree-test-restored-window-deleted ()
  (tab-bar-tree-tests--with-tabs ("A")
    (window-configuration-to-register ?t)
    (tab-bar-tree-mode -1)
    (let ((window-restore-killed-buffer-windows
           #'tab-bar-select-restore-windows))
      (jump-to-register ?t))
    (should-not (window-with-parameter 'window-side))))

(ert-deftest tab-bar-tree-test-update-does-not-show ()
  (tab-bar-tree-tests--with-tabs ("A")
    (window-toggle-side-windows)
    (tab-bar-tree--update-frame)
    (should-not (tab-bar-tree-tests--tree-window))
    (tab-bar-tree-refresh)
    (should (tab-bar-tree-tests--tree-window))))

(ert-deftest tab-bar-tree-test-string-nodes-keep-faces ()
  (let ((node (propertize "one" 'face 'bold)))
    (tab-bar-tree-tests--with-tabs ("A")
      (let ((tab-bar-tree-tab-nodes-function
             (lambda (_tab _i) (list node))))
        (tab-bar-tree-update)
        (with-current-buffer (tab-bar-tree--buffer)
          (goto-char (point-min))
          (search-forward "one")
          (should (equal (get-text-property (match-beginning 0) 'face)
                         '(bold tab-bar-tree-node))))
        ;; The string itself is not changed.
        (should (eq (get-text-property 0 'face node) 'bold))))))

(defun tab-bar-tree-tests--text ()
  "Return the lines of the selected frame's tree, without properties."
  (mapcar #'string-trim (string-lines (tab-bar-tree-tests--plain) t)))

(defun tab-bar-tree-tests--plain ()
  "Return the tree buffer's text, a space for each char displayed as one."
  (with-current-buffer (tab-bar-tree--buffer)
    (let ((text (buffer-string)))
      (apply #'string
             (seq-map-indexed
              (lambda (char i)
                (if (eq (car-safe (get-text-property i 'display text)) 'space)
                    ?\s
                  char))
              text)))))

(defun tab-bar-tree-tests--line-of (text)
  "Return the start of the line with TEXT in the current buffer."
  (goto-char (point-min))
  (search-forward text)
  (pos-bol))

(defvar tab-bar-tree-tests--visited nil)

(defun tab-bar-tree-tests--nodes (_tab i)
  "Return the test nodes if I is 1, else nil.
They are a folded node with a child, a node with an action and a string."
  (when (= i 1)
    (list (list :label "n" :key 'n :folded t
                :children (list (list :label "c")))
          (list :label "v"
                :action (lambda () (setq tab-bar-tree-tests--visited t)))
          "m")))

(ert-deftest tab-bar-tree-test-tab-nodes-fold ()
  (tab-bar-tree-tests--with-tabs ("A" "B")
    (let ((tab-bar-tree-tab-nodes-function #'tab-bar-tree-tests--nodes))
      (tab-bar-tree-update)
      ;; The tab has a marker; the node folds its child by default.
      (should (equal (tab-bar-tree-tests--text)
                     '("⌵ A x" "› n" "v" "m" "B x")))
      (with-current-buffer (tab-bar-tree--buffer)
        (goto-char (tab-bar-tree-tests--line-of "› n"))
        (call-interactively #'tab-bar-tree-toggle-fold)
        (should (equal (tab-bar-tree-tests--text)
                       '("⌵ A x" "⌵ n" "c" "v" "m" "B x")))
        ;; Folding the tab hides all its nodes, strings too.
        (tab-bar-tree-toggle-fold '(tab . "A"))
        (should (equal (tab-bar-tree-tests--text) '("› A x" "B x")))
        (should (tab-bar-tree-folded-p '(tab . "A")))))))

(ert-deftest tab-bar-tree-test-window-point-keeps-its-line ()
  "A render that adds lines above a window's point keeps it on its line."
  (tab-bar-tree-tests--with-tabs ("A" "B")
    (let ((tab-bar-tree-tab-nodes-function #'tab-bar-tree-tests--nodes)
          (window (tab-bar-tree-tests--tree-window)))
      (tab-bar-tree-update)
      (with-current-buffer (tab-bar-tree--buffer)
        (set-window-point window (1+ (tab-bar-tree-tests--line-of "v")))
        (tab-bar-tree-toggle-fold '(node . n))
        (should (equal (tab-bar-tree-tests--text)
                       '("⌵ A x" "⌵ n" "c" "v" "m" "B x")))
        (goto-char (window-point window))
        (should (equal (string-trim (buffer-substring-no-properties
                                     (pos-bol) (pos-eol)))
                       "v"))))))

(ert-deftest tab-bar-tree-test-tab-nodes-action ()
  (tab-bar-tree-tests--with-tabs ("A" "B")
    (let ((tab-bar-tree-tab-nodes-function #'tab-bar-tree-tests--nodes)
          (tab-bar-tree-tests--visited nil))
      (tab-bar-tree-update)
      (with-selected-window (tab-bar-tree-tests--tree-window)
        (goto-char (tab-bar-tree-tests--line-of "v"))
        (tab-bar-tree-select))
      (should tab-bar-tree-tests--visited)
      ;; The node's action, not the tab's selection.
      (should (equal (alist-get 'name (tab-bar--current-tab)) "B")))))

(ert-deftest tab-bar-tree-test-string-nodes ()
  (tab-bar-tree-tests--with-tabs ("A" "B")
    (let ((tab-bar-tree-tab-nodes-function
           (lambda (_tab i) (when (= i 1) '("one" "two")))))
      (tab-bar-tree-update)
      ;; String nodes lack the " x?" ending that
      ;; `tab-bar-tree-tests--lines' splits on.  They are nodes: the
      ;; tab gets a marker; each is aligned past the marker it lacks.
      ;; Tab B has no nodes: a blank takes the place of its marker.
      (should (equal (mapcar (lambda (line)
                               (replace-regexp-in-string " x?\\'" "" line))
                             (string-lines (tab-bar-tree-tests--plain) t))
                     '("⌵ A" " one" " two" "  B")))
      (with-current-buffer (tab-bar-tree--buffer)
        (should (equal (get-text-property (tab-bar-tree-tests--goto-line 3)
                                          'tab-bar-tree)
                       '(tab . 1)))
        ;; Only the tab's line is highlighted, not its nodes.
        (should (get-text-property (tab-bar-tree-tests--goto-line 1) 'mouse-face))
        (should-not (get-text-property (tab-bar-tree-tests--goto-line 3)
                                       'mouse-face))))))

(ert-deftest tab-bar-tree-test-highlight-skips-indentation ()
  "A grouped tab's indentation selects it but is not highlighted."
  (tab-bar-tree-tests--with-tabs ("A" "B")
    (tab-bar-change-tab-group "g")
    (tab-bar-tree-update)
    (with-current-buffer (tab-bar-tree--buffer)
      (goto-char (point-min))
      (let ((start (prop-match-beginning
                    (text-property-search-forward 'tab-bar-tree '(tab . 2) t))))
        (should (equal (get-text-property start 'tab-bar-tree) '(tab . 2)))
        (should-not (get-text-property start 'mouse-face))
        (should (get-text-property (1+ start)
                                   'mouse-face))))))

(ert-deftest tab-bar-tree-test-window-from-ws-gets-parameters ()
  "A tree window restored from a tab's `ws' gets its parameters back."
  (tab-bar-tree-tests--with-tabs ("A" "B")
    ;; Without `wc', selecting the tab restores its `ws'.
    (should (alist-get 'ws (car (tab-bar-tabs))))
    (setf (alist-get 'wc (car (tab-bar-tabs))) nil)
    (tab-bar-select-tab 1)
    (let ((window (tab-bar-tree-tests--tree-window)))
      (should (window-parameter window 'no-other-window))
      (should (eq (window-parameter window 'delete-window)
                  #'tab-bar-tree--delete-window)))))

(ert-deftest tab-bar-tree-test-kill-buffer-deletes-window ()
  (tab-bar-tree-tests--with-tabs ("A")
    (kill-buffer (tab-bar-tree--buffer))
    (should-not (window-with-parameter 'window-side))))

(ert-deftest tab-bar-tree-test-side-window-toggle-keeps-parameters ()
  (let ((before (copy-sequence window-persistent-parameters)))
    (tab-bar-tree-tests--with-tabs ("A")
      ;; Hidden and shown again from a window state, with nothing of
      ;; the mode's run in between.
      (window-toggle-side-windows)
      (window-toggle-side-windows)
      (let ((window (tab-bar-tree-tests--tree-window)))
        (should (window-parameter window 'no-other-window))
        (should (eq (window-parameter window 'delete-window)
                    #'tab-bar-tree--delete-window))
        (should (eq (window-dedicated-p window) 'side))))
    (should (equal window-persistent-parameters before))))

(ert-deftest tab-bar-tree-test-nodes-follow-indentation ()
  "Without the marker formatter, nodes start at the label of a grouped tab."
  (tab-bar-tree-tests--with-tabs ("A" "B")
    (tab-bar-change-tab-group "g")
    (let ((tab-bar-tab-name-format-functions
           (remq #'tab-bar-tree-tab-name-format-marker
                 tab-bar-tab-name-format-functions))
          (tab-bar-tree-tab-nodes-function
           (lambda (_tab i)
             (when (= i 2) '((:label "node" :key n :children ("c")))))))
      (tab-bar-tree-update)
      (with-current-buffer (tab-bar-tree--buffer)
        (let ((x (lambda (text)
                   (get-text-property (tab-bar-tree-tests--line-of text) 'display))))
          (should (equal (funcall x "node") (funcall x "B"))))))))

(ert-deftest tab-bar-tree-test-group-hints ()
  "Only folded groups get a number, padded to the largest one."
  (let* ((tab-bar-tab-hints t)
         (tab-bar-tree--hint-format "%2d ")
         (tab-bar-tab-group-format-function
          (lambda (tab i &optional current-p)
            (tab-bar-tree-tab-group-format-hints
             (substring-no-properties
              (tab-bar-tab-group-format-default tab i current-p))
             tab i current-p)))
         (label (lambda (group open-p)
                  (tab-bar-tree--group-string `(tab (group . ,group)) 5 nil open-p))))
    (should (equal (funcall label "foo" nil) " 5 foo"))
    (should (equal (funcall label "foo" t) "foo"))
    ;; A group name can start with the number.
    (should (equal (funcall label "5 foo" nil) " 5 5 foo"))
    (should (equal (funcall label "5 foo" t) "5 foo"))
    (let ((tab-bar-tree--hint-format nil))
      (should (equal (funcall label "foo" nil) "foo")))))

(ert-deftest tab-bar-tree-test-header-fit ()
  "The header's left part is cut so the rest fits; one that fits stays."
  (with-temp-buffer
    ;; Batch: one pixel per column, so no gap; the rest leaves 15.
    (let ((rest-width (- (window-body-width nil t) 15)))
      (setq tab-bar-tree--header-line (list "group:emacs" 11 "r" rest-width))
      (should (string-prefix-p "group:emacs " (tab-bar-tree--header-fit)))
      (setq tab-bar-tree--header-line
            (list "group:operation-facade" 22 "r" rest-width))
      (let ((left (car (split-string (tab-bar-tree--header-fit) " "))))
        (should (string-suffix-p "…" left))
        (should (= (string-pixel-width left) 15))))))

(ert-deftest tab-bar-tree-test-button-label ()
  (let* ((tab-bar-tree-button "B")
         (button (tab-bar-tree--menu-item
                  (car (tab-bar-tree-format-button)))))
    (should (equal button " B"))
    (should (eq (lookup-key (get-text-property 0 'keymap button)
                            [header-line down-mouse-1])
                #'tab-bar-tree-mode))))

(ert-deftest tab-bar-tree-test-desktop-mode ()
  "The mode follows the value of its variable read from a desktop file."
  (should (memq 'tab-bar-tree-mode desktop-globals-to-save))
  (should (memq #'tab-bar-tree-desktop-after-read desktop-after-read-hook))
  (tab-bar-tree-tests--with-tabs ("A")
    (setq tab-bar-tree-mode nil)
    (tab-bar-tree-desktop-after-read)
    (should-not (tab-bar-tree-tests--tree-window))
    (setq tab-bar-tree-mode t)
    (tab-bar-tree-desktop-after-read)
    (should (tab-bar-tree-tests--tree-window))))

;;; tab-bar-tree-tests.el ends here
