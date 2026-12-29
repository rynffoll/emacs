;;; agents-tests.el --- Tests for agents -*- lexical-binding: t; -*-

;;; Commentary:

;; Run via `make test-agents'.
;;
;; A fake terminal logs the calls to it.  No CLI runs.

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'agents)
(require 'agents-claude)
(require 'agents-codex)
(require 'agents-consult)
(require 'desktop)
(require 'agents-ghostel)

(defvar agents-tests--log nil
  "Calls to the fake terminal, latest first.")

(cl-defmethod agents-terminal-start ((_ (eql 'fake)) session command)
  (push (list 'start (agents-session-directory session) command)
        agents-tests--log)
  (agents-session-buffer session))

(cl-defmethod agents-terminal-send-string ((_ (eql 'fake)) handle string)
  (push (list 'string (buffer-name handle) string) agents-tests--log))

(cl-defmethod agents-terminal-send-return ((_ (eql 'fake)) handle)
  (push (list 'return (buffer-name handle)) agents-tests--log))

(cl-defmethod agents-terminal-start ((_ (eql 'broken)) _session _command)
  (error "No terminal"))

(defmacro agents-tests--with-project (&rest body)
  "Run BODY in a project named proj, with the fake terminal."
  (declare (indent 0) (debug t))
  `(ert-with-temp-directory parent
     (let* ((root (file-name-as-directory (expand-file-name "proj" parent)))
            (default-directory root)
            (project-find-functions
             (list (lambda (dir)
                     (and (file-in-directory-p dir root)
                          (cons 'transient root)))))
            (agents-default-terminal 'fake)
            (agents-claude-program "true")
            (agents-tests--log nil))
       (make-directory root)
       (save-window-excursion
         (unwind-protect
             (progn ,@body)
           (dolist (session (agents-sessions))
             (kill-buffer (agents-session-buffer session))))))))

(defun agents-tests--buffer-names (sessions)
  "Return the buffer names of SESSIONS, sorted."
  (sort (mapcar (lambda (s) (buffer-name (agents-session-buffer s))) sessions)))

(defmacro agents-tests--in-file (name text &rest body)
  "Run BODY in a buffer visiting the project's file NAME with TEXT."
  (declare (indent 2) (debug t))
  `(let ((file (expand-file-name ,name root)))
     (write-region ,text nil file nil 'silent)
     (let ((buffer (find-file-noselect file)))
       (unwind-protect
           (with-current-buffer buffer
             (let ((transient-mark-mode t))
               ,@body))
         (kill-buffer buffer)))))

(ert-deftest agents-test-buffer-names ()
  "The name tells project, agent and session name."
  (agents-tests--with-project
    (dotimes (_ 2) (agents-new))
    (agents-new "test")
    (should (equal (agents-tests--buffer-names (agents-sessions))
                   '("*proj-agents[claude:test]*" "*proj-agents[claude]*"
                     "*proj-agents[claude]*<2>")))
    (let ((project-find-functions nil))
      (should (equal (agents--buffer-name 'claude) "*agents[claude]*")))))

(ert-deftest agents-test-start-or-switch ()
  "`agents' starts in the project root once, then switches."
  (agents-tests--with-project
    (make-directory "sub")
    (let ((default-directory (expand-file-name "sub/" root)))
      (agents)
      (should (equal agents-tests--log `((start ,root (,(executable-find "true")))))))
    (with-temp-buffer
      (agents)
      (should (agents-buffer-session (window-buffer))))
    (should (length= agents-tests--log 1))))

(ert-deftest agents-test-start-error ()
  "A session that fails to start leaves no buffer."
  (agents-tests--with-project
    (let ((agents-default-terminal 'broken))
      (should-error (agents)))
    (let ((agents-claude-program "agents-tests-no-such-program"))
      (should-error (agents) :type 'user-error))
    (should-not (agents-sessions))))

(ert-deftest agents-test-session-survives-mode-change ()
  "A terminal's major mode does not drop the session."
  (agents-tests--with-project
    (agents)
    (with-current-buffer (agents-session-buffer (car (agents-sessions)))
      (fundamental-mode)
      (should (agents-current-session)))))

(ert-deftest agents-test-sessions ()
  "`agents-sessions' filters by project."
  (agents-tests--with-project
    (agents)
    (let ((project (project-current)))
      (let ((project-find-functions nil)
            (default-directory parent))
        (agents-new))
      (should (length= (agents-sessions) 2))
      (should (equal (agents-tests--buffer-names (agents-sessions project))
                     '("*proj-agents[claude]*"))))))

(ert-deftest agents-test-consult-sources ()
  "One source has all sessions, the other only the project sessions."
  (agents-tests--with-project
    (save-current-buffer
      (agents)
      (let ((project-find-functions nil)
            (default-directory parent))
        (agents-new))
      (should-not (funcall (plist-get agents-consult-project-source :enabled))))
    (cl-flet ((names (source)
                (sort (mapcar #'car (funcall (plist-get source :items))))))
      (should (equal (names agents-consult-source)
                     '("*agents[claude]*" "*proj-agents[claude]*")))
      (should (funcall (plist-get agents-consult-project-source :enabled)))
      (should (equal (names agents-consult-project-source)
                     '("*proj-agents[claude]*"))))))

(ert-deftest agents-test-choose-session ()
  "The session is the current, the only, the visible or the chosen one."
  (agents-tests--with-project
    (should-not (agents--choose-session))
    (let* ((a (progn (agents-new "a") (agents-current-session)))
           (_ (should (eq (with-temp-buffer (agents--choose-session)) a)))
           (b (progn (agents-new "b") (agents-current-session))))
      (with-current-buffer (agents-session-buffer a)
        (should (eq (agents--choose-session) a))
        ;; The menu can be for another project.
        (cl-letf (((symbol-function 'agents--directory) (lambda () "/other/")))
          (should-not (agents--choose-session))))
      (with-temp-buffer
        (should (eq (agents--choose-session) b))
        (switch-to-buffer (current-buffer))
        (let ((read-buffer-function
               (lambda (_prompt _def _require-match predicate)
                 (let ((buffer (agents-session-buffer a)))
                   (should (funcall predicate (buffer-name buffer)))
                   (should (funcall predicate
                                    (cons (buffer-name buffer) buffer)))
                   (should-not (funcall predicate "*Messages*"))
                   (buffer-name buffer)))))
          (should (eq (agents--choose-session) a)))))))

(ert-deftest agents-test-send-mention ()
  "In a file buffer, the prompt starts with a reference."
  (agents-tests--with-project
    (agents)
    (agents-tests--in-file "a.el" "1\n2\n3\n4\n"
      (switch-to-buffer (current-buffer))
      (cl-flet ((sent ()
                  (setq agents-tests--log nil)
                  (ert-simulate-keys (kbd "h i RET")
                    (call-interactively #'agents-send))
                  agents-tests--log))
        (should (equal (sent)
                       '((return "*proj-agents[claude]*")
                         (string "*proj-agents[claude]*" "@a.el hi "))))
        ;; Whole lines 2 and 3, in a narrowed buffer.
        (goto-char 3)
        (narrow-to-region 3 (point-max))
        (push-mark (point) t t)
        (goto-char 7)
        (should (equal (sent)
                       '((return "*proj-agents[claude]*")
                         (string "*proj-agents[claude]*" "@a.el#L2-3 hi "))))
        (should-not (region-active-p))
        (should (eq (window-buffer) (current-buffer)))))))

(ert-deftest agents-test-send-prompt ()
  "In a buffer without a file, the prompt starts empty."
  (agents-tests--with-project
    (agents)
    (setq agents-tests--log nil)
    (with-temp-buffer
      (ert-simulate-keys (kbd "h i RET")
        (call-interactively #'agents-send)))
    (should (equal agents-tests--log
                   '((return "*proj-agents[claude]*")
                     (string "*proj-agents[claude]*" "hi "))))))

(ert-deftest agents-test-send-file ()
  "A reference to a file is relative inside the project only."
  (agents-tests--with-project
    (agents)
    (cl-letf (((symbol-function 'read-string)
               (lambda (_prompt initial &rest _) initial))
              ((symbol-function 'agents-send-prompt)
               (lambda (prompt _session) prompt)))
      (should (equal (agents-send-file "sub/a.el") "@sub/a.el "))
      (should (equal (agents-send-file "/b.el") "@/b.el ")))))

(ert-deftest agents-test-send-asks-session-first ()
  "Every send command asks for the session before the prompt."
  (agents-tests--with-project
    (agents)
    (agents-new "two")
    (agents-tests--in-file "a.el" "1\n"
      (switch-to-buffer (current-buffer))
      (delete-other-windows)
      (dolist (command '(agents-send-prompt agents-send))
        (setq agents-tests--log nil)
        (ert-simulate-keys (kbd "*proj-agents[claude:two]* RET h i RET")
          (call-interactively command))
        (should (equal (cadar agents-tests--log)
                       "*proj-agents[claude:two]*"))))))

(ert-deftest agents-test-send-keeps-windows ()
  "Sending changes no window, also if the session is not shown."
  (agents-tests--with-project
    (agents)
    (let ((session (agents-current-session)))
      (dolist (buffer (list (agents-session-buffer session) "*scratch*"))
        (switch-to-buffer buffer)
        (delete-other-windows)
        (set-window-buffer (split-window) "*Messages*")
        (let ((shown (mapcar #'window-buffer (window-list))))
          (agents-send-prompt "hi" session)
          (should (equal (mapcar #'window-buffer (window-list)) shown)))))))

(ert-deftest agents-test-send-without-session ()
  "Without a session, sending is an error."
  (agents-tests--with-project
    (should-error (agents-send-prompt "hi") :type 'user-error)))

(ert-deftest agents-test-send-asks ()
  "Ask for the session if the project has several, wherever they are shown."
  (agents-tests--with-project
    (let* ((a (progn (agents) (agents-current-session)))
           (asked 0))
      (cl-letf (((symbol-function 'agents-read-session)
                 (lambda (&rest _) (incf asked) a)))
        (agents-send-prompt "a")
        (should (= asked 0))
        (agents-new "two")
        (agents-send-prompt "b")
        (should (= asked 1))
        (switch-to-buffer (agents-session-buffer a))
        (delete-other-windows)
        (agents-send-prompt "c")
        (should (= asked 2))))))

(ert-deftest agents-test-menu ()
  "The menu starts sessions of the default agent, which A changes."
  (agents-tests--with-project
    (let ((agents-backends '(claude other))
          (agents-default-backend 'claude)
          ;; Transient advises `recursive-edit'; compiling that takes 0.3 s.
          (native-comp-enable-subr-trampolines nil)
          starts)
      (cl-letf (((symbol-function 'agents--start)
                 (lambda (backend action &rest args)
                   (push (list backend action args) starts))))
        (dolist (keys '("r" "C-u r" "A f" "n x RET" "n RET" "A a"))
          (execute-kbd-macro
           (kbd (concat "M-x agents-menu RET " keys)))))
      (should (equal (nreverse starts)
                     '((claude resume (:latest t))
                       (claude resume (:latest nil))
                       (other  fork   (:latest t))
                       (other  start  (:name "x" :prompt nil))
                       (other  start  (:name nil :prompt nil))
                       (claude start  (:name nil :prompt nil)))))
      (agents)
      (with-temp-buffer
        (execute-kbd-macro (kbd "M-x agents-menu RET a"))
        (should (agents-buffer-session (window-buffer))))
      (should (length= (agents-sessions) 1))
      (setq agents-tests--log nil)
      (execute-kbd-macro (kbd "M-x agents-menu RET p h i RET"))
      (should (equal (mapcar #'caddr agents-tests--log) '(nil "hi "))))))

(ert-deftest agents-test-menu-label ()
  "The labels tell what a prefix argument changes."
  (dolist (case '((nil . "resume last") ((4) . "resume choose")))
    (let ((prefix-arg (car case)))
      (should (equal (agents--menu-label "resume") (cdr case))))))

(ert-deftest agents-test-menu-heading ()
  "The heading has the project and its session count, unless that is 0."
  (agents-tests--with-project
    (dolist (heading '("Agents: proj" "Agents: proj (1 session)"))
      (should (equal (agents--menu-heading) heading))
      (agents-new))
    (let ((project-find-functions nil))
      (should (equal (agents--menu-heading)
                     (format "Agents: %s (2 sessions)"
                             (abbreviate-file-name root)))))))

(ert-deftest agents-test-menu-switch-project ()
  "After a project switch, the menu's commands use the new project."
  (agents-tests--with-project
    (let ((native-comp-enable-subr-trampolines nil)
          (project-switch-commands #'agents-menu)
          (default-directory parent)
          directory)
      (cl-letf (((symbol-function 'agents--start)
                 (lambda (&rest _) (setq directory (agents--directory))))
                ((symbol-function 'agents-tests-switch)
                 (lambda () (interactive) (project-switch-project root))))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (execute-kbd-macro (kbd "M-x agents-tests-switch RET r"))))
      (should (equal directory root)))))

(ert-deftest agents-test-unsupported-action ()
  "An action without a method is a user error and leaves no session."
  (agents-tests--with-project
    (should-error (agents-fork nil 'other) :type 'user-error)
    (should-not (agents-sessions))))

(ert-deftest agents-test-claude-command ()
  "Command lines of Claude Code."
  (let ((agents-claude-program "claude")
        (agents-claude-args '("--verbose")))
    (cl-flet ((args (&rest args)
                (cddr (apply #'agents-backend-command 'claude args))))
      (should (equal (agents-backend-command 'claude 'start)
                     '("claude" "--verbose")))
      (should (equal (args 'start :name "n" :prompt "p")
                     '("--name" "n" "p")))
      (should (equal (args 'resume :latest t) '("--continue")))
      (should (equal (args 'resume)           '("--resume")))
      (should (equal (args 'fork :latest t)   '("--continue" "--fork-session")))
      (should (equal (args 'fork)             '("--resume" "--fork-session"))))))

(ert-deftest agents-test-codex-command ()
  "Command lines of Codex; it takes no session name."
  (let ((agents-codex-program "codex")
        (agents-codex-args '("--no-alt-screen")))
    (cl-flet ((args (&rest args)
                (cddr (apply #'agents-backend-command 'codex args))))
      (should (equal (agents-backend-command 'codex 'start :name "n")
                     '("codex" "--no-alt-screen")))
      (should (equal (args 'start :name "n" :prompt "p") '("p")))
      (should (equal (args 'resume :latest t) '("resume" "--last")))
      (should (equal (args 'resume)           '("resume")))
      (should (equal (args 'fork :latest t)   '("fork" "--last"))))))

(defun agents-tests--restore (data)
  "Restore a session from desktop DATA, as read from a file."
  (cl-letf (((symbol-function 'ghostel-exec)
             (lambda (_buffer program args)
               (push (list 'start default-directory (cons program args))
                     agents-tests--log))))
    (agents-ghostel-restore-desktop-buffer
     nil "name" (read (prin1-to-string data)))))

(ert-deftest agents-test-desktop ()
  "The only session resumes the latest conversation; else the user chooses."
  (should (eq (alist-get 'agents-ghostel-mode desktop-buffer-mode-handlers)
              #'agents-ghostel-restore-desktop-buffer))
  (agents-tests--with-project
    (agents-new "a")
    (let ((a (agents-ghostel-desktop-save-buffer nil))
          (shown (window-buffer)))
      ;; A session with the saved buffer name still runs.
      (rename-buffer "name")
      (should (eq (agents-tests--restore a) (current-buffer)))
      (rename-buffer "other")
      (setq agents-tests--log nil)
      (with-current-buffer (agents-tests--restore a)
        (should (equal agents-tests--log
                       `((start ,root (,(executable-find "true")
                                       "--continue")))))
        (should (eq (window-buffer) shown))
        (should (eq major-mode 'agents-ghostel-mode))
        (should (eq (current-local-map) ghostel-semi-char-mode-map))
        (should (eq desktop-save-buffer #'agents-ghostel-desktop-save-buffer))
        (should (equal (agents-session-name (agents-current-session)) "a")))
      ;; Now there are two.
      (setq agents-tests--log nil)
      (agents-tests--restore (agents-ghostel-desktop-save-buffer nil))
      (should (equal (cdr (caddar agents-tests--log)) '("--resume"))))
    (should-error (agents-tests--restore
                   '(:backend claude :directory "/no-such/" :name nil :latest t)))))

(ert-deftest agents-test-mention ()
  "References of the agents and the default ones."
  (should (equal (agents-backend-mention 'codex "a")     "@a"))
  (should (equal (agents-backend-mention 'codex "a" 2 2) "a:2"))
  (should (equal (agents-backend-mention 'codex "a" 2 3) "a:2-3"))
  (should (equal (agents-backend-mention 'claude "a")     "@a"))
  (should (equal (agents-backend-mention 'claude "a" 2 2) "@a#L2"))
  (should (equal (agents-backend-mention 'claude "a" 2 3) "@a#L2-3"))
  (should (equal (agents-backend-mention 'other "a" 2 3)  "@a")))

(provide 'agents-tests)
;;; agents-tests.el ends here
