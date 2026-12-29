;;; tab-bar-ghostel-tests.el --- Tests for tab-bar-ghostel -*- lexical-binding: t; -*-

;;; Commentary:

;; Run via `make test-tab-bar-ghostel'.
;;
;; Records are set as a buffer-local `ghostel-program-status'; no
;; terminal runs.

;;; Code:

(require 'ert)
(require 'tab-bar-ghostel)

(defun tab-bar-ghostel-tests--status (records)
  "Return the backend status of a buffer holding RECORDS."
  (with-temp-buffer
    (setq ghostel-program-status records)
    (tab-bar-ghostel-status (current-buffer))))

(ert-deftest tab-bar-ghostel-test-no-records ()
  "A buffer without records has no status."
  (should-not (tab-bar-ghostel-tests--status nil))
  (should-not (tab-bar-ghostel-tests--status '(("" :state idle)))))

(ert-deftest tab-bar-ghostel-test-most-urgent-record ()
  "The status is that of the most urgent record.
The message is its text with the kind or progress; `done' has none."
  (should (equal (tab-bar-ghostel-tests--status
                  '(("" :state working :msg "Reading")
                    ("a" :state blocked :kind permission :msg "Bash?")))
                 '(:status blocked :message "permission: Bash?"
                           :progress nil)))
  (should (eq (plist-get (tab-bar-ghostel-tests--status
                          '(("" :state done) ("a" :state working)))
                         :status)
              'working))
  (should (equal (tab-bar-ghostel-tests--status
                  '(("" :state working :progress 42 :title "Build")))
                 '(:status working :message "42% Build" :progress 42)))
  (should (equal (tab-bar-ghostel-tests--status
                  '(("" :state error :app "cargo")))
                 '(:status error :message nil :progress nil)))
  (should (equal (tab-bar-ghostel-tests--status '(("" :state working)))
                 '(:status working :message nil :progress nil)))
  (should (equal (tab-bar-ghostel-tests--status
                  '(("" :state done :msg "claude")))
                 '(:status done :message nil :progress nil))))

(ert-deftest tab-bar-ghostel-test-mode-hooks ()
  "The mode adds the backend and the change hook, and removes them."
  (let ((tab-bar-status-functions nil)
        (ghostel-program-status-functions nil)
        (tab-bar-ghostel-mode nil))
    (tab-bar-ghostel-mode 1)
    (should (memq #'tab-bar-ghostel-status tab-bar-status-functions))
    (should (memq #'tab-bar-ghostel--status-change
                  ghostel-program-status-functions))
    (tab-bar-ghostel-mode -1)
    (should-not tab-bar-status-functions)
    (should-not ghostel-program-status-functions)))

;;; tab-bar-ghostel-tests.el ends here
