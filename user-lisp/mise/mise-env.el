;;; mise-env.el --- mise environments for subprocesses  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;;; Commentary:

;; `mise-env-mode' gives each subprocess the [env] variables of the mise
;; project of its `default-directory'.  It omits PATH and tool variables:
;; mise shims set them.
;;
;; Buffers of the project get the same variables in a buffer-local
;; `process-environment', thus `getenv' returns them.
;;
;; The variables of a directory are cached until a config or env file
;; changes.

;;; Code:

(eval-when-compile (require 'cl-lib))
(require 'mise)
(require 'subr-x)
(require 'xdg)


;;; Customization

(defcustom mise-env-sync-wait 1
  "Seconds to wait for mise before a process starts.
After that, the process starts without the variables."
  :group 'mise
  :type 'number)

(defcustom mise-env-timeout 5
  "Seconds after which to kill mise."
  :group 'mise
  :type 'number)


;;; Utilities

(defvar mise-env--inhibit nil
  "Non-nil means do not change the environment of new processes.")

(defvar mise-env--last-message nil
  "Last message shown by `mise-env--message'.")

(defun mise-env--message (format &rest args)
  "Show a message from FORMAT and ARGS unless it is the last one shown."
  (let ((msg (apply #'format-message format args)))
    (unless (equal msg mise-env--last-message)
      (setq mise-env--last-message msg)
      (message "mise-env: %s" msg))))


;;; Cache

(cl-defstruct (mise-env--entry
               (:constructor mise-env--entry-create)
               (:copier nil)
               (:predicate nil))
  "Variables of a directory, and the files they depend on.
VARS are \"NAME=VALUE\" strings from `mise-env--string'.  CONFIGS are the
mise config files.  FILES and DIRS are alists of (FILE . MTIME): the
files to watch, and the existing directories where a config file can
appear."
  vars configs files dirs)

(defvar mise-env--cache (make-hash-table :test #'equal)
  "Hash table of directory names to `mise-env--entry' objects.")

(defun mise-env--cache-key (dir)
  "Return the key of directory DIR in `mise-env--cache'."
  (let ((file-name-handler-alist nil))
    (file-name-as-directory (expand-file-name dir))))

(defconst mise-env--config-subdirectories
  (seq-uniq (mapcar (lambda (wildcard) (or (file-name-directory wildcard) ""))
                    mise-config-wildcards))
  "Directories of `mise-config-wildcards'.")

(defun mise-env--config-directories (dir)
  "Return the directories where mise looks for the config files of DIR."
  (let* ((config (file-name-as-directory (xdg-config-home)))
         (dirs (list config
                     (file-name-concat config "mise/")
                     (file-name-concat config "mise/conf.d/"))))
    (while dir
      (dolist (sub mise-env--config-subdirectories)
        (push (file-name-concat dir sub) dirs))
      (setq dir (file-name-parent-directory dir)))
    (delete-dups dirs)))

(defun mise-env--config-files (dirs)
  "Return the mise config files in DIRS, an alist of (DIR . MTIME)."
  (seq-filter (lambda (file) (string-match-p mise-config-regexp file))
              (seq-mapcat (lambda (dir)
                            (ignore-error file-error
                              (directory-files (car dir) t "\\.toml\\'")))
                          dirs)))

(defun mise-env--mtime (file)
  "Return the modification time of FILE, or nil."
  (file-attribute-modification-time (file-attributes file)))

(defun mise-env--mtimes (files)
  "Return an alist of (FILE . MTIME) for FILES."
  (mapcar (lambda (file) (cons file (mise-env--mtime file))) files))

(defun mise-env--unchanged-p (mtimes)
  "Return non-nil if the files in MTIMES did not change."
  (seq-every-p (lambda (elt) (equal (cdr elt) (mise-env--mtime (car elt))))
               mtimes))

(defun mise-env--existing-directories (dir)
  "Return an alist of (DIR . MTIME) for the config directories of DIR."
  (seq-filter #'cdr (mise-env--mtimes (mise-env--config-directories dir))))

(defun mise-env--store (dir vars sources)
  "Cache VARS for DIR.
SOURCES are the files that supply them."
  (let* ((file-name-handler-alist nil)
         (dirs (mise-env--existing-directories dir))
         (configs (mise-env--config-files dirs))
         (files (append (mise-env--trust-directories) configs sources)))
    (puthash dir
             (mise-env--entry-create
              :vars vars
              :configs configs
              :files (mise-env--mtimes
                      (delete-dups (mapcar #'file-chase-links files)))
              :dirs dirs)
             mise-env--cache)))

(defun mise-env--fresh-p (entry dir)
  "Return non-nil if the cache ENTRY of DIR is still valid."
  (let ((file-name-handler-alist nil))
    (and (mise-env--unchanged-p (mise-env--entry-files entry))
         ;; A new directory changes its parent.
         (or (mise-env--unchanged-p (mise-env--entry-dirs entry))
             (let ((dirs (mise-env--existing-directories dir)))
               (when (equal (mise-env--config-files dirs)
                            (mise-env--entry-configs entry))
                 (setf (mise-env--entry-dirs entry) dirs)
                 t))))))

(defun mise-env--clear-cache ()
  "Clear the cached variables."
  (clrhash mise-env--cache)
  (setq mise-env--last-message nil))


;;; mise process

(defun mise-env--wait (proc seconds)
  "Accept output from PROC until it exits, at most SECONDS seconds."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (process-live-p proc) (< (float-time) deadline))
      (accept-process-output proc (- deadline (float-time)) nil 0))))

(defun mise-env--error-message (stderr)
  "Return a message for the mise error output STDERR."
  (let ((text (string-trim stderr)))
    (if (string-empty-p text) "mise failed" text)))

(defun mise-env--parse (json)
  "Return (VARS . SOURCES) from JSON, the output of `mise env'."
  (let (vars sources)
    (maphash (lambda (name info)
               (let ((value (gethash "value" info))
                     (source (gethash "source" info)))
                 (when (stringp source)
                   (push source sources))
                 (unless (or (gethash "tool" info) (equal name "PATH")
                             (not (stringp value)))
                   (push (mise-env--string name value) vars))))
             (json-parse-string json))
    (cons vars sources)))

(defun mise-env--handle (status stdout stderr)
  "Cache the result of a mise run in `default-directory'.
STATUS is the exit status, or nil if a signal killed mise.  STDOUT and
STDERR are its output."
  (let (result)
    (cond
     ((null status)
      (mise-env--message "mise timed out in %s"
                         (abbreviate-file-name default-directory)))
     ((= status 0)
      (condition-case nil
          (setq result (mise-env--parse stdout))
        (json-error (mise-env--message "invalid mise output"))))
     (t
      (if-let* ((dir (mise-env--untrusted-directory stderr)))
          (mise-env--ask-later dir)
        (mise-env--message "%s" (mise-env--error-message stderr)))))
    (mise-env--store default-directory (car result) (cdr result))))

(defun mise-env--finish (proc)
  "Handle the output of the exited mise process PROC, and clean up."
  (let ((stderr (process-get proc 'mise-env-stderr))
        (mise-env--inhibit t))
    (cancel-timer (process-get proc 'mise-env-timer))
    (while (accept-process-output proc 0 nil 0))
    (mise-env--wait stderr 1)
    (unwind-protect
        (with-current-buffer (process-buffer proc)
          (mise-env--handle (and (eq (process-status proc) 'exit)
                                 (process-exit-status proc))
                            (buffer-string)
                            (with-current-buffer (process-buffer stderr)
                              (buffer-string))))
      (kill-buffer (process-buffer stderr))
      (kill-buffer (process-buffer proc)))))

(defun mise-env--sentinel (proc _event)
  "Finish the background process PROC when it exits."
  (unless (process-live-p proc)
    (mise-env--finish proc)
    (mise-env--update-buffers t)))

(defun mise-env--run ()
  "Run mise in `default-directory' and cache the result.
Wait at most `mise-env-sync-wait' seconds.  If mise is still running,
cache the result when it finishes."
  (let* ((mise-env--inhibit t)
         (stderr (make-pipe-process
                  :name "mise-env-stderr"
                  :buffer (generate-new-buffer " *mise-env-stderr*" t)
                  :noquery t :sentinel #'ignore))
         (proc (make-process
                :name "mise-env"
                :buffer (generate-new-buffer " *mise-env*" t)
                :stderr stderr
                :command (list mise-program "env" "--json-extended")
                :connection-type 'pipe :noquery t
                :sentinel #'ignore)))
    (process-put proc 'mise-env-stderr stderr)
    (process-put proc 'mise-env-timer
                 (run-at-time mise-env-timeout nil #'delete-process proc))
    (unwind-protect
        (mise-env--wait proc mise-env-sync-wait)
      (if (process-live-p proc)
          (set-process-sentinel proc #'mise-env--sentinel)
        (mise-env--finish proc)))))


;;; Process environment

(defvar mise-env--strings (make-hash-table :test #'eq :weakness 'key)
  "Hash table of our \"NAME=VALUE\" strings to their NAME.")

(defun mise-env--string (name value)
  "Return a new \"NAME=VALUE\" string and record it as ours."
  (let ((string (concat name "=" value)))
    (puthash string name mise-env--strings)
    string))

(defun mise-env--string-name (string)
  "Return the variable name of STRING if it is ours, or nil."
  (gethash string mise-env--strings))

(defun mise-env--own-environment-p ()
  "Return non-nil if `process-environment' is the global value or ours."
  (if (local-variable-p 'process-environment)
      (and (mise-env--string-name (car process-environment))
           (eq process-environment
               (buffer-local-toplevel-value 'process-environment)))
    (eq process-environment (default-toplevel-value 'process-environment))))

(defun mise-env--lookup (dir)
  "Return the fresh cache entry of directory DIR, or nil."
  (let* ((dir (mise-env--cache-key dir))
         (entry (gethash dir mise-env--cache)))
    (unless (or (and entry (mise-env--fresh-p entry dir))
                (not (file-directory-p dir))
                (not (executable-find mise-program)))
      ;; Do not run mise again while it is running.
      (puthash dir (mise-env--entry-create) mise-env--cache)
      (let ((default-directory dir))
        (mise-env--run))
      (setq entry (gethash dir mise-env--cache)))
    entry))

(defun mise-env--variables (dir)
  "Return the mise variables of directory DIR."
  (when-let* ((entry (mise-env--lookup dir)))
    (mise-env--entry-vars entry)))

(defun mise-env--bound-environment (top)
  "Return the environment that a caller bound in another buffer, or nil.
TOP is the global value."
  ;; A binding of a buffer-local value is not visible in other buffers,
  ;; and a local value hides a global binding.
  (let ((env (default-value 'process-environment)))
    (if (not (eq env top))
        env
      (unless (hash-table-empty-p mise-env--strings)
        (seq-some
         (lambda (buffer)
           (when (local-variable-p 'process-environment buffer)
             (let ((env (buffer-local-value 'process-environment buffer)))
               (unless (eq env (buffer-local-toplevel-value
                                'process-environment buffer))
                 env))))
         (buffer-list))))))

(defun mise-env--merge (vars)
  "Return `process-environment' with the strings VARS added.
Skip a variable that the caller has changed from its global value."
  (let* ((top (default-toplevel-value 'process-environment))
         (env (or (and (mise-env--own-environment-p)
                       (mise-env--bound-environment top))
                  process-environment)))
    (unless (eq env top)
      ;; The values in the buffer can be old.
      (setq env (seq-remove #'mise-env--string-name env)))
    (dolist (string vars env)
      (let ((name (mise-env--string-name string)))
        (when (equal (getenv-internal name env) (getenv-internal name top))
          (push string env))))))

(defun mise-env--environment ()
  "Return the environment for a process in `default-directory'."
  (condition-case err
      (cond
       ;; The variables of the buffer must not change the output of mise.
       (mise-env--inhibit (default-toplevel-value 'process-environment))
       ((file-remote-p default-directory) process-environment)
       (t (mise-env--merge (mise-env--variables default-directory))))
    (error (mise-env--message "%s" (error-message-string err))
           process-environment)))

(defun mise-env--advice (fn &rest args)
  "Call FN with ARGS in the environment of `default-directory'."
  (let ((process-environment (mise-env--environment)))
    (apply fn args)))


;;; Buffers

(defvar mise-env-mode)

(defun mise-env--update-buffer (&optional cached)
  "Set the local `process-environment' of the current buffer.
Remove it if `default-directory' has no variables or `mise-env-mode' is
off.  Keep a value that `mise-env' did not set.  Non-nil CACHED means do
nothing for a directory that is not in the cache."
  (condition-case err
      (unless (or mise-env--inhibit
                  (string-prefix-p " " (buffer-name))
                  ;; An interactive shell loads the variables itself.
                  (derived-mode-p 'ghostel-mode)
                  (not (mise-env--own-environment-p))
                  (and cached
                       (not (gethash (mise-env--cache-key default-directory)
                                     mise-env--cache))))
        (let ((vars (and mise-env-mode
                         (not (file-remote-p default-directory))
                         (mise-env--variables default-directory)))
              (top (default-toplevel-value 'process-environment)))
          (cond
           ((null vars)
            (kill-local-variable 'process-environment))
           ;; Already made from VARS and TOP.
           ((and (eq (car process-environment) (car vars))
                 (eq (nthcdr (length vars) process-environment) top)))
           (t
            ;; `setenv' changes the list in place: do not share it.
            (setq-local process-environment (append vars top))))))
    (error (mise-env--message "%s" (error-message-string err)))))

(defun mise-env--update-buffers (&optional cached)
  "Call `mise-env--update-buffer' with CACHED in all buffers."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (mise-env--update-buffer cached))))

(defun mise-env--update-selected (frame)
  "Update the buffer of the selected window of FRAME."
  (with-current-buffer (window-buffer (frame-selected-window frame))
    (mise-env--update-buffer t)))

(defun mise-env-reload ()
  "Read the mise variables again."
  (interactive)
  (mise-env--clear-cache)
  (mise-env--update-buffers))

;;;###autoload
(define-minor-mode mise-env-mode
  "Give buffers and subprocesses the mise variables of their directory."
  :global t
  :group 'mise
  (dolist (fn '(make-process call-process call-process-region))
    (if mise-env-mode
        (advice-add fn :around #'mise-env--advice)
      (advice-remove fn #'mise-env--advice)))
  (pcase-dolist (`(,hook . ,fn)
                 '((change-major-mode-after-body-hook . mise-env--update-buffer)
                   (window-buffer-change-functions . mise-env--update-selected)
                   (window-selection-change-functions . mise-env--update-selected)))
    (if mise-env-mode
        (add-hook hook fn)
      (remove-hook hook fn)))
  (unless mise-env-mode
    (cancel-function-timers #'mise-env--ask))
  (mise-env--update-buffers))


;;; Trust

(defun mise-env--trust-directories ()
  "Return the directories where mise keeps the trust state."
  (let ((state (or (getenv "MISE_STATE_DIR")
                   (expand-file-name "mise" (xdg-state-home)))))
    (list (expand-file-name "trusted-configs" state)
          (expand-file-name "ignored-configs" state))))

(defun mise-env--untrusted-directory (stderr)
  "Return the directory of the untrusted config for `default-directory'.
Return nil if the mise error output STDERR has another cause."
  (when (string-search "not trusted" stderr)
    (seq-some (lambda (line)
                (when (string-suffix-p ": untrusted" line)
                  (file-name-as-directory
                   (expand-file-name
                    (string-remove-suffix ": untrusted" line)))))
              (process-lines mise-program "trust" "--show"))))

(defun mise-env--ask-later (dir)
  "Ask about the mise config of DIR when Emacs is next idle.
Replace a pending question."
  (unless noninteractive
    (cancel-function-timers #'mise-env--ask)
    ;; Not `run-with-timer': a command that waits can abort the question.
    (run-with-idle-timer 0 t #'mise-env--ask dir)))

(defun mise-env--ask (dir)
  "Ask whether to trust the mise config of DIR.
Do nothing while the minibuffer is active."
  (unless (active-minibuffer-window)
    (let ((default-directory dir)
          (inhibit-quit nil)) ; Timers bind it to t.
      (unwind-protect
          (condition-case nil
              (if (yes-or-no-p (format "Trust mise config in %s? "
                                       (abbreviate-file-name dir)))
                  (mise-trust)
                (mise-env--trust "--ignore"))
            ;; Let the next process ask again.
            (quit (mise-env--clear-cache)))
        (cancel-function-timers #'mise-env--ask)))))

(defun mise-env--trust (&rest args)
  "Run `mise trust' with ARGS in `default-directory'."
  (with-temp-buffer
    (unless (eql 0 (let ((mise-env--inhibit t))
                     (apply #'call-process mise-program nil t nil
                            "trust" args)))
      (user-error "Cannot change mise trust: %s"
                  (mise-env--error-message (buffer-string))))))

;;;###autoload
(defun mise-trust ()
  "Trust the mise config of `default-directory'."
  (interactive)
  (mise-env--trust)
  (mise-env--update-buffers t)
  (message "Trusted mise config in %s"
           (abbreviate-file-name default-directory)))

(provide 'mise-env)
;;; mise-env.el ends here
