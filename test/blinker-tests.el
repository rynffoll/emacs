;;; blinker-tests.el --- Tests for blinker -*- lexical-binding: t; -*-

;;; Commentary:

;; Run via `make test-blinker'.
;;
;; Tests bind the phase and call the timer function themselves; focus
;; is stubbed, since a batch frame has none.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'blinker)

(defmacro blinker-tests--with (&rest body)
  "Run BODY with no timer, no functions, the shown phase and focus."
  (declare (indent 0))
  `(let ((blinker--timer nil)
         (blinker--dimmed nil)
         (blinker--functions nil))
     (cl-letf (((symbol-function 'blinker--focused-p) #'always))
       (unwind-protect
           (progn ,@body)
         (blinker--stop)))))

(ert-deftest blinker-test-string-dim ()
  "A dimmed string gets the dim face first; the argument is not changed."
  (blinker-tests--with
    (let ((blinker-blend "red")
          (string (propertize "●" 'face 'shadow)))
      (should (eq (get-text-property 0 'face (blinker-string string)) 'shadow))
      (setq blinker--dimmed t)
      (should (blinker-dimmed-p))
      (should (equal (get-text-property 0 'face (blinker-string string))
                     '((:foreground "red") shadow)))
      (should (eq (get-text-property 0 'face string) 'shadow)))))

(ert-deftest blinker-test-string-hide ()
  "With no color, a dimmed string shows as a blank of the same width."
  (blinker-tests--with
    (let ((blinker-blend nil))
      (setq blinker--dimmed t)
      (let ((string (blinker-string "●²")))
        (should (equal (substring-no-properties string) "●²"))
        (should (equal (get-text-property 0 'display string) "  "))))
    ;; As in batch: the colors of the `default' face are unknown.
    (let ((blinker-blend 0.15))
      (should-not (blinker--face)))))

(ert-deftest blinker-test-update-buffer ()
  "A buffer follows the phase in place and gets its faces back."
  (blinker-tests--with
    (let ((blinker-blend "red"))
      (with-temp-buffer
        (insert "a " (blinker-string (propertize "●" 'face 'shadow)) " b")
        (add-face-text-property (point-min) (point-max) 'bold t)
        (set-buffer-modified-p nil)
        (setq blinker--dimmed t)
        (blinker-update-buffer (current-buffer))
        (should (equal (get-text-property 3 'face)
                       '((:foreground "red") shadow bold)))
        (should-not (buffer-modified-p))
        (blinker-update-buffer (current-buffer))
        (should (equal (get-text-property 3 'face)
                       '((:foreground "red") shadow bold)))
        (setq blinker--dimmed nil)
        (blinker-update-buffer (current-buffer))
        (should (equal (get-text-property 3 'face) '(shadow bold)))
        (should (equal (get-text-property 1 'face) 'bold))
        ;; Hidden instead.
        (let ((blinker-blend nil))
          (setq blinker--dimmed t)
          (blinker-update-buffer (current-buffer))
          (should (equal (get-text-property 3 'display) " "))
          (setq blinker--dimmed nil)
          (blinker-update-buffer (current-buffer))
          (should-not (get-text-property 3 'display)))))))

(ert-deftest blinker-test-timer ()
  "The timer runs while a function returns non-nil.
A function that returns nil is removed."
  (blinker-tests--with
    (let* ((busy t)
           (phases nil)
           (function (lambda () (push (blinker-dimmed-p) phases) busy)))
      (blinker-start function)
      (blinker-start #'ignore)
      (should blinker--timer)
      (let ((timer blinker--timer))
        (blinker-start function)
        (should (eq blinker--timer timer)))
      (blinker--blink)
      (should (equal blinker--functions (list function)))
      (blinker--blink)
      (should (equal phases '(nil t)))
      (should blinker--timer)
      (setq busy nil)
      (blinker--blink)
      (should (equal phases '(t nil t)))
      (should-not blinker--functions)
      (should-not blinker--timer)
      (should-not (blinker-dimmed-p)))))

(ert-deftest blinker-test-focus ()
  "Blinking stops and restores without focus and starts again with it."
  (blinker-tests--with
    (let ((focus t)
          (phases nil))
      (cl-letf (((symbol-function 'blinker--focused-p) (lambda () focus)))
        (blinker-start (lambda () (push (blinker-dimmed-p) phases) t))
        (blinker--blink)
        (should (blinker-dimmed-p))
        (setq focus nil)
        (blinker--focus-change)
        (should-not blinker--timer)
        ;; Called once more, restored.
        (should (equal phases '(nil t)))
        (blinker-start #'always)
        (should-not blinker--timer)
        (setq focus t)
        (blinker--focus-change)
        (should blinker--timer)))))

;;; blinker-tests.el ends here
