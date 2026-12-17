;;; ai-buffer-tests.el --- Tests for ai-buffer -*- lexical-binding: t; -*-

;;; Commentary:

;; Run via `make test-ai-buffer'.

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'ai-buffer)
(require 'vtable)

(defvar ai-buffer-tests--renders nil
  "States passed to the render function, newest first.")

(defvar ai-buffer-tests--hook nil
  "A hook for `ai-buffer-test-hooks'.")

(defun ai-buffer-tests--render (state)
  "Record STATE and insert it."
  (push state ai-buffer-tests--renders)
  (insert (format "state: %S" state)))

(defun ai-buffer-tests--display (&rest args)
  "Display \"*ai: test*\" with the test render, unless ARGS give others."
  (apply #'ai-buffer-display
         (append args '(:name "test" :render ai-buffer-tests--render))))

(defun ai-buffer-tests--header ()
  "Return the parts of the current buffer's header line.
`format-mode-line' returns \"\" in batch."
  (apply #'concat ai-buffer-name (and ai-buffer-header " ") ai-buffer-header
         (seq-filter #'stringp ai-buffer--status)))

(defmacro ai-buffer-tests--with (&rest body)
  "Run BODY outside any project, AI buffers killed after."
  (declare (indent 0))
  `(let ((ai-buffer-tests--renders nil)
         (project-find-functions nil))
     (unwind-protect (progn ,@body)
       (mapc #'kill-buffer (match-buffers '(derived-mode . ai-buffer-mode))))))

(ert-deftest ai-buffer-test-display ()
  "Display an unselected *ai: NAME* buffer; again, reuse it."
  (ai-buffer-tests--with
    (let ((buffer (ai-buffer-tests--display)))
      (should (equal (buffer-name buffer) "*ai: test*"))
      (should-not (eq (window-buffer) buffer))
      (with-current-buffer buffer
        (should (eq major-mode 'ai-buffer-mode))
        (should (string-match-p "test.*[0-9:]+$" (ai-buffer-tests--header)))
        (should (equal "state: nil" (buffer-string))))
      (should (eq (ai-buffer-tests--display) buffer))
      (should (= (length ai-buffer-tests--renders) 2)))))

(ert-deftest ai-buffer-test-header ()
  "Show NAME, then HEADER shadowed, as symbols: no %-constructs.
Display anew clears HEADER."
  (ai-buffer-tests--with
    (with-current-buffer (ai-buffer-tests--display :header "50% done")
      (should (memq 'ai-buffer-name header-line-format))
      (should (member '(ai-buffer-header
                        (" " (:propertize ai-buffer-header face shadow)))
                      header-line-format))
      (should (equal ai-buffer-header "50% done"))
      (ai-buffer-tests--display)
      (should-not ai-buffer-header))))

(ert-deftest ai-buffer-test-project ()
  "Name the buffer after DIRECTORY's project; another project, another buffer."
  (ai-buffer-tests--with
    (let* ((project-find-functions
            (list (lambda (dir) (cons 'transient (file-name-as-directory dir)))))
           (one (ai-buffer-tests--display :directory "/tmp/one/"))
           (two (ai-buffer-tests--display :directory "/tmp/two/")))
      (should (equal (buffer-name one) "*ai[one]: test*"))
      (should (equal (buffer-name two) "*ai[two]: test*"))
      (with-current-buffer one
        (should (equal ai-buffer-name "test"))))))

(ert-deftest ai-buffer-test-lambda ()
  "RENDER may be a lambda; displaying again replaces it."
  (ai-buffer-tests--with
    (let ((buffer (ai-buffer-display :name "test"
                                     :render (lambda (_) (insert "one")))))
      (with-current-buffer buffer
        (should (string-prefix-p "one" (buffer-string)))
        (ai-buffer-display :name "test" :render (lambda (_) (insert "two")))
        (should (string-prefix-p "two" (buffer-string)))))))

(ert-deftest ai-buffer-test-directory ()
  "Take `default-directory' from the selected window's buffer."
  (ai-buffer-tests--with
    (save-window-excursion
      (with-temp-buffer
        (set-window-buffer nil (current-buffer))
        (setq default-directory "/tmp/")
        (let ((buffer (ai-buffer-tests--display)))
          (should (equal (buffer-local-value 'default-directory buffer)
                         "/tmp/"))
          (setq default-directory "/usr/")
          (ai-buffer-tests--display)
          (should (equal (buffer-local-value 'default-directory buffer)
                         "/usr/")))))))

(ert-deftest ai-buffer-test-state ()
  "Pass the parsed state file to RENDER; nil if missing or invalid."
  (ert-with-temp-file file
    :suffix ".json" :text "{\"done\": 3, \"of\": [1, 2]}"
    (ai-buffer-tests--with
      (with-current-buffer (ai-buffer-tests--display :state-file file)
        (should (equal (car ai-buffer-tests--renders)
                       '((done . 3) (of 1 2))))
        (should-not (string-match-p "invalid" (ai-buffer-tests--header)))
        (with-temp-file file (insert "{\"done\": "))
        (revert-buffer)
        (should-not (car ai-buffer-tests--renders))
        (should (string-match-p "invalid state file"
                                (ai-buffer-tests--header)))
        (delete-file file)
        (revert-buffer)
        (should-not (car ai-buffer-tests--renders))
        (should-not (string-match-p "invalid" (ai-buffer-tests--header)))))))

(ert-deftest ai-buffer-test-timer ()
  "Run the timer per INTERVAL; cancel it with the buffer or the mode.
Each display restarts it; no INTERVAL cancels it."
  (ai-buffer-tests--with
    (let* ((buffer (ai-buffer-tests--display :interval 60))
           (timer (buffer-local-value 'ai-buffer--timer buffer)))
      (should (memq timer timer-list))
      (ai-buffer-tests--display :interval 60)
      (should-not (memq timer timer-list))
      (setq timer (buffer-local-value 'ai-buffer--timer buffer))
      (should (memq timer timer-list))
      (ai-buffer-tests--display :interval 30)
      (should-not (memq timer timer-list))
      (setq timer (buffer-local-value 'ai-buffer--timer buffer))
      (should (= (timer--repeat-delay timer) 30))
      (ai-buffer-tests--display)
      (should-not (memq timer timer-list))
      (should-not (buffer-local-value 'ai-buffer--timer buffer))
      (setq timer (buffer-local-value
                   'ai-buffer--timer (ai-buffer-tests--display :interval 60)))
      (with-current-buffer buffer (ai-buffer-mode))
      (should-not (memq timer timer-list))
      (setq timer (buffer-local-value
                   'ai-buffer--timer (ai-buffer-tests--display :interval 60)))
      (kill-buffer buffer)
      (should-not (memq timer timer-list)))))

(ert-deftest ai-buffer-test-hooks ()
  "Add HOOKS globally; replace them on display, remove them on kill."
  (let ((ai-buffer-tests--hook nil)
        (one (lambda () 1))
        (two (lambda () 2)))
    (ai-buffer-tests--with
      (let ((buffer (ai-buffer-tests--display
                     :hooks `((ai-buffer-tests--hook . ,one)))))
        (should (equal ai-buffer-tests--hook (list one)))
        (ai-buffer-tests--display :hooks `((ai-buffer-tests--hook . ,two)))
        (should (equal ai-buffer-tests--hook (list two)))
        (with-current-buffer buffer (ai-buffer-mode))
        (should-not ai-buffer-tests--hook)
        (ai-buffer-tests--display :hooks `((ai-buffer-tests--hook . ,one)))
        (kill-buffer buffer)
        (should-not ai-buffer-tests--hook)))))

(ert-deftest ai-buffer-test-cleanup ()
  "Call CLEANUP once on display anew, mode re-entry and kill."
  (let ((calls 0))
    (ai-buffer-tests--with
      (let* ((cleanup (lambda () (incf calls)))
             (buffer (ai-buffer-tests--display :cleanup cleanup)))
        (should (= calls 0))
        (ai-buffer-tests--display :cleanup cleanup)
        (should (= calls 1))
        (with-current-buffer buffer (ai-buffer-mode))
        (should (= calls 2))
        (ai-buffer-tests--display :cleanup cleanup)
        (kill-buffer buffer)
        (should (= calls 3))))))

(ert-deftest ai-buffer-test-required ()
  "Signal an error without :name or :render."
  (should-error (ai-buffer-display :name "test"))
  (should-error (ai-buffer-display :render #'ignore)))

(ert-deftest ai-buffer-test-size-change ()
  "A size change re-renders for the window that changed."
  (ai-buffer-tests--with
    (let* (seen
           (buffer (ai-buffer-display :name "test"
                                      :render (lambda (_)
                                                (setq seen (selected-window)))))
           (window (split-window (get-buffer-window buffer))))
      (set-window-buffer window buffer)
      (should-not (eq (get-buffer-window buffer) window))
      (with-current-buffer buffer
        (run-hook-with-args 'window-size-change-functions window))
      (should (eq seen window)))))

(ert-deftest ai-buffer-test-window-point ()
  "A refresh keeps the start and point of a window not selected."
  (ai-buffer-tests--with
    (let* ((buffer (ai-buffer-display
                    :name "test"
                    :render (lambda (_)
                              (dotimes (i 200) (insert (format "%d\n" i))))))
           (window (get-buffer-window buffer)))
      (should-not (eq window (selected-window)))
      (set-window-start window 200)
      (set-window-point window 300)
      (ai-buffer-refresh buffer)
      (should (= (window-start window) 200))
      (should (= (window-point window) 300)))))

(ert-deftest ai-buffer-test-render-window ()
  "RENDER runs with the buffer's window selected, in the buffer."
  (ai-buffer-tests--with
    (let* (seen
           (buffer (ai-buffer-display
                    :name "test"
                    :render (lambda (_)
                              (setq seen (list (window-buffer) (current-buffer))))))
           (window (get-buffer-window buffer)))
      (should-not (eq window (selected-window)))
      (should (equal seen (list buffer buffer))))))

(ert-deftest ai-buffer-test-vtable ()
  "A render function may insert a `vtable'."
  (ai-buffer-tests--with
    (with-current-buffer
        (ai-buffer-display :name "test" :render
                           (lambda (_)
                             (make-vtable :columns '("name" "n")
                                          :objects '(("a" 1) ("b" 2)))))
      (goto-char (point-min))
      (should (vtable-current-table))
      (should (= (how-many "^b ") 1)))))

(ert-deftest ai-buffer-test-render-error ()
  "A failed render shows its error; the header line stays."
  (ai-buffer-tests--with
    (let ((debug-on-error nil))
      (with-current-buffer
          (ai-buffer-display :name "test"
                             :render (lambda (_) (insert "half") (error "Boom")))
        (should (string-prefix-p "Render failed: Boom" (buffer-string)))
        (should (string-match-p "[0-9:]+$" (ai-buffer-tests--header)))))))

;;; ai-buffer-tests.el ends here
