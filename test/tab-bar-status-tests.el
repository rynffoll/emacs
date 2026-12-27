;;; tab-bar-status-tests.el --- Tests for tab-bar-status -*- lexical-binding: t; -*-

;;; Commentary:

;; Run via `make test-tab-bar-status'.
;;
;; Tabs are alists with a `root'; buffers get their status from a stub
;; backend that reads the buffer-local `tab-bar-status-tests--status'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'tab-bar-status)
(require 'tab-bar-status-system-taskbar)

(defvar-local tab-bar-status-tests--status nil)

(defun tab-bar-status-tests--backend (buffer)
  (buffer-local-value 'tab-bar-status-tests--status buffer))

(defun tab-bar-status-tests--tab (kind name root &rest params)
  "Build a tab shaped as `tab-bar--current-tab-make' makes one."
  (cons kind (append (list (cons 'name name) (cons 'root root)) params)))

(defmacro tab-bar-status-tests--with (buffers &rest body)
  "Run BODY with BUFFERS, a list of (VAR DIR STATUS), as temporary buffers."
  (declare (indent 1))
  `(let ((tab-bar-status-functions (list #'tab-bar-status-tests--backend))
         (tab-bar-status--entries 'unset)
         (tab-bar-status-blink-statuses nil)
         (tab-bar-status-tab-predicate
          (lambda (tab dir) (string-prefix-p (alist-get 'root tab) dir)))
         ,@(mapcar (lambda (b)
                     `(,(car b) (generate-new-buffer " *tab-bar-status-test*")))
                   buffers))
     (unwind-protect
         (progn
           ,@(mapcar (lambda (b)
                       `(with-current-buffer ,(car b)
                          (setq default-directory ,(nth 1 b))
                          (setq tab-bar-status-tests--status ,(nth 2 b))))
                     buffers)
           (tab-bar-status-update)
           ,@body)
       ,@(mapcar (lambda (b) `(kill-buffer ,(car b))) buffers))))

(ert-deftest tab-bar-status-test-tab-messages ()
  "A buffer's message shows on its tabs, in the order of the statuses."
  (tab-bar-status-tests--with
      ((a "/work/a/" '(:status working :message "Reading"))
       (b "/work/a/sub/" '(:status done))
       (c "/work/a/" '(:status blocked :message "permission: Bash?")))
    (let ((tab (tab-bar-status-tests--tab 'tab "a" "/work/a/")))
      (should (equal (tab-bar-status-tab-messages tab 1)
                     '("Reading" "permission: Bash?")))
      (should-not (tab-bar-status-tab-messages
                   (tab-bar-status-tests--tab 'tab "b" "/work/b/") 1)))))

(ert-deftest tab-bar-status-test-name-format ()
  "A tab shows one indicator per buffer status or mark, in status order.
An unknown status shows nothing."
  (tab-bar-status-tests--with
      ((a "/work/a/" '(:status done))
       (b "/work/a/" '(:status done))
       (c "/work/a/" '(:status working))
       (d "/work/a/" '(:status unknown))
       (e "/work/a/" '(:status blocked)))
    (let ((tab (tab-bar-status-tests--tab 'tab "a" "/work/a/"
                                          '(tab-bar-status-marks flag)))
          (other (tab-bar-status-tests--tab 'tab "b" "/work/b/")))
      (should (equal (substring-no-properties
                      (tab-bar-status-tab-name-format "a" tab 1))
                     "a ● ● ● ⚑"))
      (should (eq (get-text-property 2 'face (tab-bar-status-tab-name-format
                                              "a" tab 1))
                  'shadow))
      (should (equal (tab-bar-status-tab-name-format "b" other 1) "b")))))

(ert-deftest tab-bar-status-test-summary ()
  "`tab-bar-status-summary' counts tabs per status, superscript."
  (tab-bar-status-tests--with
      ((a "/work/a/" '(:status error))
       (a2 "/work/a/" '(:status error))
       (b "/work/b/" '(:status error)))
    (let ((ta (tab-bar-status-tests--tab 'tab "a" "/work/a/"
                                         '(tab-bar-status-marks flag)))
          (tb (tab-bar-status-tests--tab 'tab "b" "/work/b/")))
      (should (equal (tab-bar-status-summary nil) ""))
      (should (equal (substring-no-properties (tab-bar-status-summary
                                               (list ta tb)))
                     "●² ⚑¹"))
      (should (equal (substring-no-properties
                      (tab-bar-status-summary (make-list 12 tb)))
                     "●⁹⁺"))
      (should (equal (tab-bar-status-summary (list ta) nil '((error . "E")
                                                             (flag . "F")))
                     "E¹ F¹")))))

(ert-deftest tab-bar-status-test-system-taskbar-badge ()
  "The badge shows emoji, or the indicator of a status without one.
A dimmed status shows its second emoji."
  (tab-bar-status-tests--with
      ((a "/work/a/" '(:status working))
       (b "/work/a/" '(:status done)))
    (let* ((tab (tab-bar-status-tests--tab 'tab "a" "/work/a/"))
           (tab-bar-tabs-function (lambda (&optional _frame) (list tab)))
           (tab-bar-status-alist '((working "●" shadow)
                                   (done    "✓" success)))
           (tab-bar-status-system-taskbar-badge-alist '((working "⚪" "⚫")))
           (dimmed nil)
           badge)
      (cl-letf (((symbol-function 'get-mru-frames) (lambda (&rest _) '(nil)))
                ((symbol-function 'blinker-dimmed-p) (lambda () dimmed))
                ((symbol-function 'system-taskbar-badge)
                 (lambda (value) (setq badge value))))
        (tab-bar-status-system-taskbar--badge)
        (should (equal badge "⚪¹ ✓¹"))
        (setq dimmed t)
        (tab-bar-status-system-taskbar--badge)
        (should (equal badge "⚫¹ ✓¹"))))))

(ert-deftest tab-bar-status-test-group-format ()
  "A folded group counts its tabs' statuses; an open one does not."
  (tab-bar-status-tests--with ((a "/work/a/" '(:status blocked)))
    (let* ((ta (tab-bar-status-tests--tab 'tab "a" "/work/a/" '(group . "g")))
           (tb (tab-bar-status-tests--tab 'tab "b" "/work/b/" '(group . "h")))
           (tab-bar-tabs-function (lambda (&optional _frame) (list ta tb)))
           (tab-bar-show-inactive-group-tabs nil))
      (should (equal (substring-no-properties
                      (tab-bar-status-tab-group-format "g" ta 1))
                     "g ●¹"))
      (should (equal (tab-bar-status-tab-group-format "g" ta 1 t) "g"))
      (should (equal (tab-bar-status-tab-group-format "h" tb 2) "h")))))

(ert-deftest tab-bar-status-test-progresses ()
  "Progress comes from every buffer that reports one."
  (tab-bar-status-tests--with
      ((a "/work/a/" '(:status working :progress 20))
       (b "/work/b/" '(:status working)))
    (should (equal (tab-bar-status-progresses) '(20)))))

(ert-deftest tab-bar-status-test-toggle ()
  "Marks toggle on the current tab and show in status order.
The tab has no marks entry after the last mark is removed."
  (let* ((tab (tab-bar-status-tests--tab 'current-tab "a" "/work/a/"))
         (tab-bar-tabs-function (lambda (&optional _frame) (list tab)))
         (tab-bar-status-functions nil)
         (tab-bar-status--entries 'unset)
         (runs 0)
         (tab-bar-status-change-hook (list (lambda () (incf runs)))))
    (tab-bar-status-toggle 'flag)
    (tab-bar-status-toggle 'blocked)
    (should (equal (alist-get 'tab-bar-status-marks tab) '(flag blocked)))
    (should (equal (substring-no-properties
                    (tab-bar-status-tab-name-format "a" tab 1))
                   "a ● ⚑"))
    (tab-bar-status-toggle 'flag)
    (tab-bar-status-toggle 'blocked)
    (should-not (assq 'tab-bar-status-marks tab))
    (should (= runs 4))))

(ert-deftest tab-bar-status-test-switch-to-tab ()
  "Candidates are the other tabs, by first status, then most recent.
A switch selects the tab and shows its buffer."
  (tab-bar-status-tests--with
      ((a "/work/a/" '(:status done))
       (b "/work/b/" '(:status blocked))
       (c "/work/c/" '(:status blocked)))
    (let* ((cur (tab-bar-status-tests--tab 'current-tab "x" "/work/b/"))
           (ta (tab-bar-status-tests--tab 'tab "a" "/work/a/" '(time . 3)))
           (tb (tab-bar-status-tests--tab 'tab "b" "/work/b/" '(time . 1)))
           (tc (tab-bar-status-tests--tab 'tab "c" "/work/c/" '(time . 2)))
           (td (tab-bar-status-tests--tab 'tab "d" "/work/d/" '(time . 4)
                                          '(tab-bar-status-marks flag)))
           (tab-bar-tabs-function (lambda (&optional _frame)
                                    (list cur ta tb tc td)))
           selected shown)
      (should (equal (tab-bar-status--tab-candidates)
                     (list (cons tc c) (cons tb b) (cons ta a) (cons td nil))))
      (should (equal (substring-no-properties
                      (tab-bar-status--tab-group "c" nil))
                     "● blocked"))
      (should (equal (tab-bar-status--tab-group "c" t) "c"))
      (cl-letf (((symbol-function 'tab-bar-select-tab)
                 (lambda (n) (setq selected n)))
                ((symbol-function 'tab-bar-status--show-buffer)
                 (lambda (buffer) (setq shown buffer))))
        (tab-bar-status-switch-to-tab "c")
        (should (= selected 4))
        (should (eq shown c))
        (setq shown nil)
        (tab-bar-status-switch-to-tab "d")
        (should (= selected 5))
        (should-not shown)
        (should-error (tab-bar-status-switch-to-tab "x") :type 'user-error)))))

(ert-deftest tab-bar-status-test-update-resets ()
  "Statuses are collected once per `tab-bar-status-update'.
Killed buffers are removed immediately."
  (tab-bar-status-tests--with ((a "/work/a/" '(:status done))
                               (b "/work/b/" '(:status done)))
    (should (= (length (tab-bar-status--entries)) 2))
    (with-current-buffer a (setq tab-bar-status-tests--status nil))
    (should (= (length (tab-bar-status--entries)) 2))
    (tab-bar-status-update)
    (should (= (length (tab-bar-status--entries)) 1))
    (kill-buffer b)
    (should-not (tab-bar-status--entries))
    (setq b (generate-new-buffer " *tab-bar-status-test*"))))

(ert-deftest tab-bar-status-test-blink ()
  "The indicator of a blinking status blinks, but not its count or a mark.
Blinking starts with the first such status and stops after the last."
  (tab-bar-status-tests--with ((a "/work/a/" '(:status working))
                               (b "/work/a/" '(:status done)))
    (let ((tab (tab-bar-status-tests--tab 'tab "a" "/work/a/"))
          (tab-bar-status-blink-statuses '(working))
          (started 0)
          (blinks 0))
      (cl-letf (((symbol-function 'blinker-string)
                 (lambda (string) (concat "<" string ">")))
                ((symbol-function 'blinker-start)
                 (lambda (_function) (incf started))))
        (should (equal (substring-no-properties
                        (tab-bar-status-tab-name-format "a" tab 1))
                       "a <●> ●"))
        (should (equal (substring-no-properties
                        (tab-bar-status-summary (list tab)))
                       "<●>¹ ●¹"))
        ;; A mark does not blink.
        (let ((marked (tab-bar-status-tests--tab
                       'tab "b" "/work/b/" '(tab-bar-status-marks working))))
          (should (equal (substring-no-properties
                          (tab-bar-status-tab-name-format "b" marked 2))
                         "b ●"))
          (should (equal (substring-no-properties
                          (tab-bar-status-summary (list marked)))
                         "●¹")))
        (let ((tab-bar-status-blink-hook
               (list (lambda () (incf blinks)))))
          (tab-bar-status-update)
          (should (= started 1))
          (should (tab-bar-status--blink))
          (should (= blinks 1))
          (with-current-buffer a
            (setq tab-bar-status-tests--status '(:status done)))
          (tab-bar-status-update)
          (should (= started 1))
          (should-not (tab-bar-status--blink))
          (should (= blinks 1)))))))

(ert-deftest tab-bar-status-test-affixate ()
  "Toggle candidates get their indicator as prefix and \"on\" if a mark."
  (let* ((tab (tab-bar-status-tests--tab 'current-tab "a" "/work/a/"
                                         '(tab-bar-status-marks flag)))
         (tab-bar-tabs-function (lambda (&optional _frame) (list tab))))
    (should (equal (mapcar (lambda (x) (mapcar #'substring-no-properties x))
                           (tab-bar-status--affixate '("blocked" "flag")))
                   '(("blocked" "● " "") ("flag" "⚑ " "     on"))))))

;;; tab-bar-status-tests.el ends here
