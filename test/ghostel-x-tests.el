;;; ghostel-x-tests.el --- Tests for ghostel-x -*- lexical-binding: t; -*-

;;; Commentary:

;; Run via `make test-ghostel-x'.
;;
;; Notifications are captured, not shown.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ghostel-x)

(defun ghostel-x-tests--notify (state title body)
  "Return the notification for TITLE and BODY of a terminal in STATE."
  (let (notification)
    (cl-letf (((symbol-function 'display-graphic-p) #'always)
              ((symbol-function 'macos-notifications-notify)
               (lambda (&rest args) (setq notification args))))
      (with-temp-buffer
        (rename-buffer "term")
        (setq-local ghostel-program-status
                    (and state `(("" :state ,state))))
        (ghostel-x-notify-macos title body)))
    notification))

(ert-deftest ghostel-x-test-title ()
  "The title has the project; without a title, the buffer name."
  (let ((project-find-functions (list (lambda (_) '(transient . "/tmp/proj/")))))
    (should (equal (plist-get (ghostel-x-tests--notify nil "app" "") :title)
                   "proj: app")))
  (let ((project-find-functions nil))
    (should (equal (plist-get (ghostel-x-tests--notify nil "app" "") :title)
                   "app"))
    (should (equal (plist-get (ghostel-x-tests--notify nil "" "") :title)
                   "term"))))

(ert-deftest ghostel-x-test-body ()
  "The emoji of the status precedes the body."
  (let ((project-find-functions nil))
    (pcase-dolist (`(,state ,body ,expected)
                   '((done    "done"                "🟢 done")
                     (blocked "blocked: permission" "🟡 blocked: permission")
                     (error   "error"               "🔴 error")
                     (nil     "hello"               "hello")))
      (should (equal (plist-get (ghostel-x-tests--notify state "app" body)
                                :body)
                     expected)))))

(ert-deftest ghostel-x-test-click ()
  "A click selects the terminal; one for a killed terminal does nothing."
  (save-window-excursion
    (cl-letf (((symbol-function 'select-frame-set-input-focus) #'ignore)
              ((symbol-function 'tab-bar-project-select)
               (lambda (_) (user-error "Not in a project"))))
      (let ((buffer (generate-new-buffer "term")))
        (ghostel-x--switch-to-buffer buffer)
        (should (eq (window-buffer) buffer))
        (kill-buffer buffer)
        (ghostel-x--switch-to-buffer buffer)))))

(provide 'ghostel-x-tests)
;;; ghostel-x-tests.el ends here
