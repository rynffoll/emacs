;;; mise-env-tests.el --- Tests for mise-env -*- lexical-binding: t; -*-

;;; Commentary:

;; Run via `make test-mise-env'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ert-x)
(require 'mise-env)
(require 'mise-env-ghostel)

(defvar ghostel-identity)

(defconst mise-env-tests--stderr
  "mise ERROR error parsing config file: /tmp/a b/mise.toml
mise ERROR Config files in /tmp/a b/mise.toml are not trusted.
Trust them with `mise trust'.
mise ERROR Run with --verbose or MISE_VERBOSE=1 for more information\n")

(defmacro mise-env-tests--with-cache (&rest body)
  "Run BODY with an empty cache."
  (declare (indent 0) (debug t))
  `(let ((mise-env--cache (make-hash-table :test #'equal))
         (mise-env--last-message nil))
     ,@body))

(ert-deftest mise-env-test-ask-later ()
  "An untrusted directory is not an error; one question is pending."
  (mise-env-tests--with-cache
    (let ((noninteractive nil) (timer-idle-list nil))
      (cl-letf (((symbol-function 'process-lines)
                 (lambda (&rest _) '("/tmp: trusted" "/tmp/a b: untrusted")))
                ((symbol-function 'message) (lambda (&rest _) (ert-fail "message"))))
        (dotimes (_ 2)
          (mise-env--handle 1 "" mise-env-tests--stderr)))
      (should (gethash default-directory mise-env--cache))
      (should (equal (mapcar #'timer--args timer-idle-list) '(("/tmp/a b/")))))))

(ert-deftest mise-env-test-other-error ()
  "Another mise error is shown once, not asked about."
  (cl-letf (((symbol-function 'process-lines) (lambda (&rest _) (ert-fail "called"))))
    (dolist (case '((1 "" "mise ERROR bad TOML\n  line 2 100%\n" "mise ERROR bad TOML\n  line 2 100%")
                    (1 "" "" "mise failed")
                    (0 "{" "" "invalid mise output")))
      (mise-env-tests--with-cache
        (let (shown)
          (cl-letf (((symbol-function 'message)
                     (lambda (&rest args) (push (apply #'format args) shown))))
            (dotimes (_ 2)
              (apply #'mise-env--handle (take 3 case))))
          (should (equal shown (list (concat "mise-env: " (nth 3 case))))))))))

(ert-deftest mise-env-test-parse ()
  "Tool variables, PATH and values that are not strings are left out."
  (should (equal (mise-env--parse "{\"A\": {\"value\": \"1\", \"source\": \"/p/.env\"},
\"PATH\": {\"value\": \"/bin\"}, \"B\": {\"value\": null},
\"GOROOT\": {\"value\": \"/go\", \"tool\": \"go\"}}")
                 '(("A=1") "/p/.env"))))

(ert-deftest mise-env-test-fresh ()
  "Only a change of a config file or a source makes an entry stale."
  (mise-env-tests--with-cache
    (ert-with-temp-directory dir
      (let ((default-directory dir) entry)
        (cl-flet ((write (file)
                    (make-directory (file-name-directory (expand-file-name file)) t)
                    (write-region "x" nil file nil 'quiet))
                  (fresh () (mise-env--fresh-p entry dir)))
          (write "mise.toml")
          (setq entry (mise-env--store dir nil (list (expand-file-name ".env"))))
          (should (fresh))
          (write "Cargo.toml") (should (fresh))
          (write "mise/other") (should (fresh))
          (dolist (file '("mise.local.toml" "mise/config.ci.toml" ".env"
                          ".config/mise/conf.d/a.toml"))
            (write file) (should-not (fresh))
            (delete-file file) (should (fresh)))
          (set-file-times "mise.toml" 0) (should-not (fresh)))))))

(ert-deftest mise-env-test-fresh-symlink ()
  "A new config file in a symlinked directory makes the entry stale."
  (mise-env-tests--with-cache
    (ert-with-temp-directory root
      (make-directory (expand-file-name "target" root))
      (make-symbolic-link "target" (expand-file-name "link" root))
      (let* ((dir (expand-file-name "link/" root))
             (entry (mise-env--store dir nil nil)))
        (should (mise-env--fresh-p entry dir))
        (write-region "x" nil (expand-file-name "mise.toml" dir) nil 'quiet)
        (should-not (mise-env--fresh-p entry dir))))))

(ert-deftest mise-env-test-ghostel ()
  "Only programs get the variables, and only those that the caller did not set."
  (dolist (case '((t exec "dir" "caller") (t shell-command "dir" "caller")
                  (t term nil "caller") (nil exec nil "caller")))
    (pcase-let* ((`(,mode ,kind . ,values) case)
                 (process-environment (cons "MISE_ENV_B=caller" process-environment))
                 (mise-env-mode mode)
                 (ghostel-identity `((kind . ,kind))))
      (cl-letf (((symbol-function 'mise-env--lookup)
                 (lambda (_)
                   (mise-env--entry-create
                    :vars (list (mise-env--string "MISE_ENV_A" "dir")
                                (mise-env--string "MISE_ENV_B" "dir"))))))
        (mise-env-ghostel))
      (should (equal (list (getenv "MISE_ENV_A") (getenv "MISE_ENV_B")) values)))))

(ert-deftest mise-env-test-ask-answers ()
  "yes trusts, no ignores, C-g only clears the cache."
  (dolist (case '((t (nil)) (nil (("--ignore"))) (quit nil)))
    (pcase-let ((`(,answer ,calls) case)
                (mise-env--cache (make-hash-table :test #'equal))
                (called nil))
      (puthash "/tmp/a/" t mise-env--cache)
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (_)
                   (if (eq answer 'quit) (signal 'quit nil) answer)))
                ((symbol-function 'mise-env--trust)
                 (lambda (&rest args)
                   (should (equal default-directory "/tmp/a/"))
                   (push args called))))
        (mise-env--ask "/tmp/a/"))
      (should (equal called calls))
      (should (eq (hash-table-empty-p mise-env--cache) (eq answer 'quit))))))

(ert-deftest mise-env-test-ask-waits ()
  "Do not ask while the minibuffer is active, and keep the question."
  (let ((noninteractive nil) (timer-idle-list nil))
    (mise-env--ask-later "/tmp/a/")
    (cl-letf (((symbol-function 'active-minibuffer-window) #'selected-window)
              ((symbol-function 'yes-or-no-p) (lambda (&rest _) (ert-fail "asked"))))
      (mise-env--ask "/tmp/a/"))
    (should (length= timer-idle-list 1))
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) (signal 'quit nil))))
      (mise-env--ask "/tmp/a/"))
    (should-not timer-idle-list)))

(defmacro mise-env-tests--with-project (vars &rest body)
  "Run BODY in a buffer whose directory has the mise variables VARS.
BODY can set `entry' to change them."
  (declare (indent 1))
  `(let ((entry (mise-env--entry-create :vars ,vars))
         (process-environment process-environment))
     (cl-letf (((symbol-function 'mise-env--lookup) (lambda (_) entry)))
       (unwind-protect
           (with-current-buffer (get-buffer-create "mise-env-test")
             (let ((mise-env-mode t))
               (mise-env--update-buffer)
               ,@body))
         (kill-buffer "mise-env-test")))))

(ert-deftest mise-env-test-buffer ()
  "The local value follows the variables and goes away with them."
  (mise-env-tests--with-project (list (mise-env--string "MISE_ENV_A" "1"))
    (should (equal (getenv "MISE_ENV_A") "1"))
    (let ((env process-environment))
      (mise-env--update-buffer)
      (should (eq process-environment env))
      (setenv "MISE_ENV_A" "mine")
      (should (equal (mise-env--entry-vars entry) '("MISE_ENV_A=1")))
      (kill-local-variable 'process-environment)
      (mise-env--update-buffer))
    (setq entry (mise-env--entry-create :vars (list (mise-env--string "MISE_ENV_B" "2"))))
    (mise-env--update-buffer)
    (should-not (getenv "MISE_ENV_A"))
    (should (equal (getenv "MISE_ENV_B") "2"))
    (setq entry nil)
    (mise-env--update-buffer)
    (should-not (local-variable-p 'process-environment))))

(ert-deftest mise-env-test-buffer-foreign ()
  "Keep a local value that another package set."
  (mise-env-tests--with-project nil
    (let ((env (cons "MISE_ENV_X=x" process-environment)))
      (setq-local process-environment env)
      (setq entry (mise-env--entry-create :vars (list (mise-env--string "MISE_ENV_A" "1"))))
      (mise-env--update-buffer)
      (should (eq process-environment env))
      (let ((mise-env-mode nil))
        (mise-env--update-buffer))
      (should (eq process-environment env)))))

(ert-deftest mise-env-test-buffer-process ()
  "A process gets fresh variables, but a value that the caller bound wins."
  (mise-env-tests--with-project (list (mise-env--string "MISE_ENV_A" "old"))
    (setq entry (mise-env--entry-create :vars (list (mise-env--string "MISE_ENV_A" "new"))))
    (cl-flet ((values ()
                (let ((process-environment (mise-env--environment)))
                  (list (getenv "MISE_ENV_A") (getenv "MISE_ENV_X")))))
      (should (equal (values) '("new" nil)))
      (with-environment-variables (("MISE_ENV_X" "x"))
        (should (equal (values) '("new" "x")))
        (should (equal (with-temp-buffer (values)) '("new" "x"))))
      (with-environment-variables (("MISE_ENV_A" "mine"))
        (should (equal (values) '("mine" nil)))
        (should (equal (with-temp-buffer (values)) '("mine" nil)))))))

;;; mise-env-tests.el ends here
