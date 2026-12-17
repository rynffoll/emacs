;;; tab-bar-project-tests.el --- Tests for tab-bar-project -*- lexical-binding: t; -*-

;;; Commentary:

;; Run via `make test-tab-bar-project'.

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'cl-lib)
(require 'tab-bar-project)

(defun tab-bar-project-tests--finder (roots)
  "Return a `project-find-functions' member for exactly ROOTS.
A directory under one of ROOTS gets a transient project there."
  (lambda (dir)
    (let ((dir (expand-file-name dir)))
      (seq-some (lambda (root)
                  (and (string-prefix-p root dir) (cons 'transient root)))
                roots))))

(defmacro tab-bar-project-tests--with-projects (vars &rest body)
  "Run BODY with the mode on, one tab, and a temporary project per VARS.
Each of VARS is bound to its project's root directory, and only those
directories are projects."
  (declare (indent 1))
  (let ((base (make-symbol "base")))
    `(let* ((,base (file-name-as-directory (make-temp-file "tbp" t)))
            ,@(mapcar (lambda (var)
                        `(,var (file-name-as-directory
                                (expand-file-name ,(symbol-name var) ,base))))
                      vars)
            (project-find-functions
             (list (tab-bar-project-tests--finder (list ,@vars))))
            (default-directory ,base)
            ;; Not the list of the user.
            (project-list-file (expand-file-name "projects.eld" ,base))
            (project--list 'unset)
            (tab-bar-show nil)
            (inhibit-message t))
       (dolist (root (list ,@vars))
         (make-directory root t))
       (unwind-protect
           (progn
             (tab-bar-mode 1)
             (tab-bar-project-mode 1)
             ,@body)
         (tab-bar-project-mode -1)
         (tab-bar-close-other-tabs)
         (tab-bar-rename-tab "")
         (tab-bar-change-tab-group "")
         (setf (alist-get 'tab-bar-project-root (cdr (tab-bar--current-tab-find)))
               nil)
         (delete-directory ,base t)))))

(defun tab-bar-project-tests--tab-count ()
  (length (funcall tab-bar-tabs-function)))

(ert-deftest tab-bar-project-test-select-creates-then-selects ()
  "A project gets a named, grouped tab once; later it is only selected."
  (tab-bar-project-tests--with-projects (alpha beta)
    (let ((tab-bar-project-group-function (lambda (_project) "grp"))
          (tab-bar-project-group-single-tabs t))
      (should (tab-bar-project-select alpha))
      (should (equal (tab-bar-project-root) alpha))
      (should (equal (alist-get 'name (tab-bar--current-tab)) "alpha"))
      (should (equal (funcall tab-bar-tab-group-function (tab-bar--current-tab))
                     "grp"))
      (should (tab-bar-project-select beta))
      (should-not (tab-bar-project-select (expand-file-name "sub" alpha)))
      (should (equal (tab-bar-project-root) alpha))
      (should (= 3 (tab-bar-project-tests--tab-count))))))

(ert-deftest tab-bar-project-test-select-drops-inherited-group ()
  "A new tab leaves the group it inherits for no group."
  (tab-bar-project-tests--with-projects (alpha)
    (tab-bar-change-tab-group "old")
    (tab-bar-project-select alpha)
    (should-not (funcall tab-bar-tab-group-function (tab-bar--current-tab)))))

(ert-deftest tab-bar-project-test-select-outside-projects-errs ()
  "A directory of no project gets no tab."
  (tab-bar-project-tests--with-projects (alpha)
    (should-error (tab-bar-project-select temporary-file-directory)
                  :type 'user-error)))

(defun tab-bar-project-tests--groups ()
  "Return the (NAME . GROUP) of each tab."
  (mapcar (lambda (tab)
            (cons (alist-get 'name tab) (alist-get 'group tab)))
          (funcall tab-bar-tabs-function)))

(defun tab-bar-project-tests--group (project)
  "Return the group \"other\" of the gamma PROJECT, else \"grp\"."
  (if (string-match-p "gamma" (project-root project)) "other" "grp"))

(ert-deftest tab-bar-project-test-single-tab-no-group ()
  "A tab alone in its group has none; the second one groups both.
Closing one ungroups the tab left alone, after the close."
  (tab-bar-project-tests--with-projects (alpha beta gamma)
    (let ((tab-bar-project-group-single-tabs nil)
          (tab-bar-project-group-function #'tab-bar-project-tests--group))
      (tab-bar-project-select alpha)
      (tab-bar-project-select gamma)
      (should (equal (cdr (tab-bar-project-tests--groups))
                     '(("alpha") ("gamma"))))
      (tab-bar-project-select beta)
      (should (equal (cdr (tab-bar-project-tests--groups))
                     '(("alpha" . "grp") ("beta" . "grp") ("gamma"))))
      (tab-bar-close-tab)
      (should (equal (alist-get "alpha" (tab-bar-project-tests--groups)
                                nil nil #'equal)
                     "grp"))
      (accept-process-output nil 0.001)
      (should (equal (cdr (tab-bar-project-tests--groups))
                     '(("alpha") ("gamma")))))))

(ert-deftest tab-bar-project-test-new-tab-last ()
  "A new project tab goes last, out of the group it is opened from."
  (tab-bar-project-tests--with-projects (alpha beta gamma)
    (let ((tab-bar-project-group-single-tabs nil)
          (tab-bar-project-group-function #'tab-bar-project-tests--group))
      (tab-bar-project-select alpha)
      (tab-bar-project-select beta)
      (tab-bar-project-select alpha)
      (tab-bar-project-select gamma)
      (should (equal (cdr (tab-bar-project-tests--groups))
                     '(("alpha" . "grp") ("beta" . "grp") ("gamma"))))
      (should (equal (tab-bar-project-root) gamma)))))

(ert-deftest tab-bar-project-test-single-tab-no-group-runs-group-hook ()
  "A group change in place still runs the other hook members."
  (tab-bar-project-tests--with-projects (alpha)
    (let* ((tab-bar-project-group-single-tabs nil)
           (tab-bar-project-group-function (lambda (_project) "grp"))
           (runs 0)
           (tab-bar-tab-post-change-group-functions
            (cons (lambda (_tab) (incf runs))
                  tab-bar-tab-post-change-group-functions)))
      (tab-bar-project-select alpha)
      (should (= runs 1)))))

(ert-deftest tab-bar-project-test-single-tab-no-group-close-group ()
  "`tab-bar-close-group-tabs' closes the whole group."
  (tab-bar-project-tests--with-projects (alpha beta)
    (let ((tab-bar-project-group-single-tabs nil)
          (tab-bar-project-group-function (lambda (_project) "grp")))
      (tab-bar-project-select alpha)
      (tab-bar-project-select beta)
      (tab-bar-close-group-tabs "grp")
      (accept-process-output nil 0.001)
      (should (= 1 (tab-bar-project-tests--tab-count))))))

(ert-deftest tab-bar-project-test-tab-of-directory-is-innermost ()
  "The tab of a directory is that of the innermost root containing it."
  (tab-bar-project-tests--with-projects (outer)
    (let* ((inner (file-name-as-directory (expand-file-name "inner" outer)))
           (project-find-functions
            (list (tab-bar-project-tests--finder (list inner outer)))))
      (make-directory inner t)
      (tab-bar-project-select outer)
      (tab-bar-project-select inner)
      (should (equal (tab-bar-project-root
                      (tab-bar-project-tab (expand-file-name "x/" inner)))
                     inner))
      (should (equal (tab-bar-project-root
                      (tab-bar-project-tab (expand-file-name "y/" outer)))
                     outer))
      (should-not (tab-bar-project-tab temporary-file-directory))
      (should-not (tab-bar-project-tab-p
                   (seq-find (lambda (tab) (equal (tab-bar-project-root tab) outer))
                             (funcall tab-bar-tabs-function))
                   inner)))))

(ert-deftest tab-bar-project-test-tab-contains-subdirectories ()
  "A tab contains the directories under its root, not those of others."
  (tab-bar-project-tests--with-projects (alpha beta)
    (tab-bar-project-select alpha)
    (let ((tab (tab-bar--current-tab-find)))
      (should (tab-bar-project-contains-p tab (expand-file-name "x/" alpha)))
      (should-not (tab-bar-project-contains-p tab beta)))))

(ert-deftest tab-bar-project-test-buffer-of-no-project-gets-tab-project ()
  "Only the buffer's own directory, and only outside projects, falls back."
  (tab-bar-project-tests--with-projects (alpha beta)
    (tab-bar-project-select alpha)
    (let ((project-find-functions
           (append project-find-functions (list #'tab-bar-project-try-tab))))
      (let ((default-directory temporary-file-directory))
        (should (equal (project-root (project-current)) alpha)))
      (let ((default-directory beta))
        (should (equal (project-root (project-current)) beta)))
      (should-not (project-current nil temporary-file-directory)))))

(ert-deftest tab-bar-project-test-prompted-project-selects-tab ()
  "A project chosen at the prompt gets its tab selected."
  (tab-bar-project-tests--with-projects (alpha)
    (cl-letf (((symbol-function 'project-prompt-project-dir)
               (lambda (&rest _) alpha)))
      (let ((project-prompter #'project-prompt-project-dir))
        (add-function :filter-return project-prompter
                      #'tab-bar-project--select-prompted)
        (let ((default-directory temporary-file-directory))
          (should (equal (project-root (project-current t)) alpha)))
        (should (equal (tab-bar-project-root) alpha))))))

(ert-deftest tab-bar-project-test-prompted-non-project-passes-through ()
  "A directory without a project chosen at the prompt is returned as is."
  (tab-bar-project-tests--with-projects (alpha)
    (ert-with-temp-directory dir
      (should (equal (tab-bar-project--select-prompted dir) dir)))))

(defvar tab-bar-project-tests--runs 0
  "Calls of `tab-bar-project-tests--command'.")

(defun tab-bar-project-tests--command ()
  "Count a call, as a `project-switch-commands' stand-in."
  (interactive)
  (incf tab-bar-project-tests--runs))

(ert-deftest tab-bar-project-test-switch-dispatches-in-new-tab-only ()
  "Switching dispatches in a new tab and only selects an existing one."
  (tab-bar-project-tests--with-projects (alpha)
    (let ((tab-bar-project-tests--runs 0)
          (project-switch-commands #'tab-bar-project-tests--command))
      (tab-bar-project-switch-project alpha)
      (should (= tab-bar-project-tests--runs 1))
      (tab-bar-select-tab 1)
      (tab-bar-project-switch-project alpha)
      (should (= tab-bar-project-tests--runs 1))
      (should (equal (tab-bar-project-root) alpha)))))

(ert-deftest tab-bar-project-test-kill-buffers-closes-tab-when-killed ()
  "The tab closes when the buffers are killed, not when that is declined."
  (tab-bar-project-tests--with-projects (alpha)
    (tab-bar-project-select alpha)
    (let ((default-directory alpha))
      (cl-letf (((symbol-function 'project-kill-buffers) #'ignore))
        (tab-bar-project-kill-buffers)
        (should (= 2 (tab-bar-project-tests--tab-count))))
      (cl-letf (((symbol-function 'project-kill-buffers) #'always))
        (tab-bar-project-kill-buffers)
        (should (= 1 (tab-bar-project-tests--tab-count)))
        (should-not (tab-bar-project-root))))))

(defmacro tab-bar-project-tests--with-working-trees (directory &rest body)
  "Run BODY with DIRECTORY bound to git working tree fixtures.
They are made at run time: git does not track a path with a `.git'
component."
  (declare (indent 1))
  `(ert-with-temp-directory ,directory
     (dolist (fixture '(("linked/.git" . "gitdir: /repos/proj/.git/worktrees/feature\n")
                        ("bare-linked/.git" . "gitdir: /repos/proj.git/worktrees/feature\n")
                        ("relative/.git" . "gitdir: ../main/.git/worktrees/relative\n")
                        ;; A main working tree: `.git' is a directory.
                        ("main/.git/HEAD" . "ref: refs/heads/main\n")))
       (let ((file (expand-file-name (car fixture) ,directory)))
         (make-directory (file-name-directory file) t)
         (write-region (cdr fixture) nil file nil 'silent)))
     ,@body))

(ert-deftest tab-bar-project-test-repository-from-dotgit-file ()
  "A linked working tree gives its repository, other directories themselves."
  (tab-bar-project-tests--with-working-trees fx
    (let ((main (expand-file-name "main/" fx)))
      (should (equal (tab-bar-project--repository
                      (expand-file-name "linked/" fx))
                     "/repos/proj/"))
      (should (equal (tab-bar-project--repository
                      (expand-file-name "bare-linked/" fx))
                     "/repos/proj.git/"))
      (should (equal (tab-bar-project--repository
                      (expand-file-name "relative/" fx))
                     main))
      (should (equal (tab-bar-project--repository main) main))
      (should (equal (tab-bar-project--repository (directory-file-name main))
                     main))
      (should (equal (tab-bar-project--repository fx) fx)))))

(ert-deftest tab-bar-project-test-group-by-repository-names-the-repository ()
  "Working trees of one repository share its name, without `.git'."
  (tab-bar-project-tests--with-working-trees fx
    (dolist (case '(("linked/" . "proj") ("bare-linked/" . "proj")
                    ("main/" . "main")))
      (should (equal (tab-bar-project-group-by-repository
                      (cons 'transient (expand-file-name (car case) fx)))
                     (cdr case))))))

;;; tab-bar-project-tests.el ends here
