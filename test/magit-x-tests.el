;;; magit-x-tests.el --- Tests for magit-x -*- lexical-binding: t; -*-

;;; Commentary:

;; Run via `make test-magit-x'.

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'cl-lib)
(require 'desktop)
(require 'magit)
(require 'magit-x)

(ert-deftest magit-x-test-desktop-restore ()
  "A status buffer is restored from its directory, without its window."
  (should (eq (alist-get 'magit-status-mode desktop-buffer-mode-handlers)
              #'magit-x-restore-desktop-buffer))
  (ert-with-temp-directory dir
    (should-not (magit-x-restore-desktop-buffer nil "name" "/ssh:host:/repo/"))
    (should-not (magit-x-restore-desktop-buffer nil "name" "/no-such/"))
    (should-not (magit-x-restore-desktop-buffer nil "name" dir))
    (let ((default-directory dir)
          (shown (window-buffer)))
      (call-process "git" nil nil nil "init")
      (let ((buffer (magit-x-restore-desktop-buffer nil "name" dir)))
        (should (eq (window-buffer) shown))
        (with-current-buffer buffer
          (should (derived-mode-p 'magit-status-mode))
          ;; Also if no window shows it.
          (should desktop-save-buffer)
          (should (file-equal-p (magit-x--desktop-save-buffer nil) dir)))
        (kill-buffer buffer)))))

(ert-deftest magit-x-test-desktop-popup ()
  "A buffer is saved once a window of a tab shows it, not a child frame."
  (with-temp-buffer
    (magit-x-desktop-setup)
    (should (memq #'magit-x--desktop-window-change
                  window-buffer-change-functions))
    (save-window-excursion
      (set-window-buffer nil (current-buffer))
      (cl-letf (((symbol-function 'frame-parent) #'always))
        (magit-x--desktop-window-change (selected-window)))
      (should-not desktop-save-buffer)
      (magit-x--desktop-window-change (selected-window))
      (should desktop-save-buffer)
      ;; The mode runs again.
      (kill-local-variable 'desktop-save-buffer)
      (magit-x-desktop-setup)
      (should desktop-save-buffer))))

;;; magit-x-tests.el ends here
