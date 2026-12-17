;;; tab-bar-project.el --- A tab-bar tab per project -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "31.1"))
;; Keywords: convenience, frames, vc
;; URL: https://github.com/rynffoll/emacs

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; One tab-bar tab per project.  A project tab stores its root in the
;; `tab-bar-project-root' tab parameter, which desktop saves.  Its name
;; and group are set on creation by `tab-bar-project-name-function'
;; and `tab-bar-project-group-function', through the tab-bar commands
;; so their hooks run.  `tab-bar-project-group-by-repository' groups
;; the git working trees of a repository, and
;; `tab-bar-project-tab-name-format-group' shortens tab names in a
;; group.  A group comes with its second tab and goes with the last but
;; one, unless `tab-bar-project-group-single-tabs' is non-nil.  Tabs
;; are looked up in the selected frame.
;;
;; `tab-bar-project-mode' remaps `project-switch-project' and
;; `project-kill-buffers' to this package's commands, selects the tab of
;; a project chosen at the `project-prompter' prompt, and gives a buffer
;; outside any project, such as *scratch*, its tab's project.  A buffer
;; in another project keeps its own.
;;
;; The remapping affects key bindings only: Lisp callers of
;; `project-switch-project', e.g. `vc-working-tree-switch-project', get
;; no tab and should call `tab-bar-project-switch-project'.

;;; Code:

(require 'tab-bar)
(require 'project)
(require 'seq)
(require 'subr-x)


(defgroup tab-bar-project nil
  "A tab-bar tab per project."
  :group 'tab-bar
  :prefix "tab-bar-project-")

(defcustom tab-bar-project-name-function #'project-name
  "Function returning the name of a new project tab.
Called with one argument, PROJECT.  The default honors `project-vc-name'."
  :type 'function
  :group 'tab-bar-project)

(defcustom tab-bar-project-group-function nil
  "Function returning the group of a new project tab, or nil for none.
Called with one argument, PROJECT.  `tab-bar-project-group-by-repository'
puts the git working trees of a repository in one group."
  :type '(choice (const :tag "No group" nil) function)
  :group 'tab-bar-project)

(defcustom tab-bar-project-main-tab-name "main"
  "Name shown for the main working tree of a repository.
That is a project tab named as its group; see
`tab-bar-project-tab-name-format-group'."
  :type 'string
  :group 'tab-bar-project)

(defcustom tab-bar-project-group-single-tabs nil
  "If non-nil, group a project tab even when it is alone in its group.
If nil, a group comes with its second tab and goes with the last but
one."
  :type 'boolean
  :group 'tab-bar-project)


(defmacro tab-bar-project--with-groups-in-place (&rest body)
  "Run BODY with tab group changes that do not move the tab."
  (declare (indent 0) (debug t))
  ;; Not nil: other members, e.g. a tab tree, refresh on a change.
  `(let ((tab-bar-tab-post-change-group-functions
          (remq #'tab-bar-move-tab-to-group
                tab-bar-tab-post-change-group-functions)))
     ,@body))

(defvar tab-bar-project--prompting nil
  "Non-nil while a command of this package prompts for a project.")

(defun tab-bar-project--root (project)
  "Return PROJECT's root as an absolute directory name."
  (file-name-as-directory (expand-file-name (project-root project))))

(defvar tab-bar-project--repository-cache (make-hash-table :test #'equal)
  "Repository directory of each root.")

(defvar tab-bar-project--group-cache (make-hash-table :test #'equal)
  "(FUNCTION . ROOT) -> the group FUNCTION gives the project at ROOT.")

(defun tab-bar-project--repository (root)
  "Return the git repository directory of working tree ROOT.
ROOT itself, unless ROOT is a linked working tree."
  (with-memoization (gethash root tab-bar-project--repository-cache)
    ;; PERF: Parse the `.git' file; no git subprocess.
    (let ((dotgit (expand-file-name ".git" root)))
      ;; A directory name, so ROOT with or without a trailing slash
      ;; gives the same result.
      (file-name-as-directory
       (or (and (file-regular-p dotgit)
                (with-temp-buffer
                  (ignore-errors (insert-file-contents dotgit))
                  (goto-char (point-min))
                  (when (re-search-forward
                         "gitdir: \\(.+?\\)/\\(?:\\.git/\\)?worktrees/" nil t)
                    ;; Handle "git worktree add --relative-paths".
                    (expand-file-name (match-string 1) root))))
           root)))))

;;;###autoload
(defun tab-bar-project-group-by-repository (project)
  "Return the name of the repository PROJECT is a working tree of.
For `tab-bar-project-group-function'."
  (let ((name (file-name-nondirectory
               (directory-file-name
                (tab-bar-project--repository (project-root project))))))
    ;; A bare repository `proj.git' gives the group `proj'.
    (string-remove-suffix ".git" name)))

;;;###autoload
(defun tab-bar-project-tab-name-format-group (name tab _i)
  "Remove TAB's group and \"_\" after it from the start of NAME.
E.g. \"app_feature\" in the group \"app\" becomes \"feature\", and
\"app\" becomes `tab-bar-project-main-tab-name'.  Other than project
tabs keep NAME.  For `tab-bar-tab-name-format-functions', before
`tab-bar-tab-name-format-truncated'."
  (let ((group (and (tab-bar-project-root tab)
                    (funcall tab-bar-tab-group-function tab))))
    (cond ((not group) name)
          ((equal name group) tab-bar-project-main-tab-name)
          (t (string-remove-prefix (concat group "_") name)))))

;;;###autoload
(defun tab-bar-project-root (&optional tab)
  "Return the project root of TAB, the current tab by default, or nil."
  (alist-get 'tab-bar-project-root
             (or tab (tab-bar--current-tab-find))))

;;;###autoload
(defun tab-bar-project-contains-p (tab dir)
  "Return non-nil if TAB's project root contains directory DIR.
DIR is a directory name, as `default-directory'."
  (when-let* ((root (tab-bar-project-root tab)))
    ;; PERF: Expand DIR only if needed: `expand-file-name' scans
    ;; `file-name-handler-alist', and callers may test every tab on
    ;; each redisplay.
    (string-prefix-p root (if (string-prefix-p "/" dir)
                              dir
                            (expand-file-name dir)))))

;;;###autoload
(defun tab-bar-project-tab (dir &optional tabs)
  "Return the tab of directory DIR in TABS, or nil.
That is the tab whose project root contains DIR, the innermost if
several do.  TABS defaults to those of the selected frame or, in a
child frame, its parent's."
  (let (best)
    (dolist (tab (or tabs
                     (funcall tab-bar-tabs-function
                              (or (frame-parent) (selected-frame)))))
      (when (and (tab-bar-project-contains-p tab dir)
                 (or (not best)
                     (> (length (tab-bar-project-root tab))
                        (length (tab-bar-project-root best)))))
        (setq best tab)))
    best))

;;;###autoload
(defun tab-bar-project-tab-p (tab dir)
  "Return non-nil if TAB is the tab of directory DIR.
See `tab-bar-project-tab'.  For `tab-bar-status-tab-predicate'."
  ;; PERF: The cheap test first: most tabs do not contain DIR.
  (and (tab-bar-project-contains-p tab dir)
       (equal (tab-bar-project-root tab)
              (tab-bar-project-root (tab-bar-project-tab dir)))))

(defun tab-bar-project--tab-index (root)
  "Return the index of the tab with project ROOT in the selected frame."
  (seq-position (funcall tab-bar-tabs-function) root
                (lambda (tab root) (equal (tab-bar-project-root tab) root))))

(defun tab-bar-project--project (dir)
  "Return the project in DIR, ignoring the tab's own project."
  (let ((project-find-functions
         (remq #'tab-bar-project-try-tab project-find-functions)))
    (project-current nil dir)))

;;;###autoload
(defun tab-bar-project-select (dir)
  "Select the tab of the project in DIR, creating it if needed.
Return non-nil if the tab was created."
  (let* ((project (or (tab-bar-project--project dir)
                      (user-error "No project in %s" dir)))
         (root (tab-bar-project--root project)))
    (if-let* ((index (tab-bar-project--tab-index root)))
        (progn (tab-bar-select-tab (1+ index)) nil)
      (tab-bar-project--new-tab project root)
      t)))

(defun tab-bar-project--new-tab (project root)
  "Create and select the tab of PROJECT, whose root is ROOT."
  ;; Rightmost: a grouped tab is moved to its group anyway.
  (let ((tab-bar-new-tab-to 'rightmost))
    (tab-bar-new-tab))
  (let* ((group (and tab-bar-project-group-function
                     (funcall tab-bar-project-group-function project)))
         ;; Before the new tab gets its root: not a peer of itself.
         (peers (and group (not tab-bar-project-group-single-tabs)
                     (tab-bar-project--group-tabs group))))
    (setf (alist-get 'tab-bar-project-root (cdr (tab-bar--current-tab-find)))
          root)
    (tab-bar-rename-tab (funcall tab-bar-project-name-function project))
    ;; Not moved: a peer would become a new group at the end.
    (tab-bar-project--with-groups-in-place
      (dolist (tab peers)
        (unless (alist-get 'group tab)
          (tab-bar-change-tab-group group (1+ (tab-bar--tab-index tab))))))
    (if (and group (or peers tab-bar-project-group-single-tabs))
        (tab-bar-change-tab-group group)
      ;; Also clears a group inherited per `tab-bar-new-tab-group'; not
      ;; moved next to the ungrouped tabs.
      (tab-bar-project--with-groups-in-place
        (tab-bar-change-tab-group "")))))

(defun tab-bar-project--root-group (root)
  "Return the group of the project at ROOT, or nil.
Per `tab-bar-project-group-function'."
  ;; PERF: Finding a project walks the file system.
  (with-memoization (gethash (cons tab-bar-project-group-function root)
                             tab-bar-project--group-cache)
    (when-let* ((project (tab-bar-project--project root)))
      (funcall tab-bar-project-group-function project))))

(defun tab-bar-project--group-tabs (group)
  "Return the project tabs in GROUP or, without a group, of a project in it."
  (seq-filter (lambda (tab)
                (when-let* ((root (tab-bar-project-root tab)))
                  (equal (or (alist-get 'group tab)
                             (tab-bar-project--root-group root))
                         group)))
              (funcall tab-bar-tabs-function)))

(defun tab-bar-project--ungroup-after-close (tab _last-tab-p)
  "Ungroup the tab left alone in its group by closing TAB.
For `tab-bar-tab-pre-close-functions'."
  (when-let* (((not tab-bar-project-group-single-tabs))
              (group (alist-get 'group tab))
              ((tab-bar-project-root tab)))
    ;; After the close: `tab-bar-close-group-tabs' closes by group.
    (run-at-time 0 nil #'tab-bar-project--ungroup-single group (selected-frame))))

(defun tab-bar-project--ungroup-single (group frame)
  "Ungroup the project tab alone in GROUP on FRAME, if any."
  (when (frame-live-p frame)
    (with-selected-frame frame
      (let ((tabs (seq-filter (lambda (tab) (equal (alist-get 'group tab) group))
                              (funcall tab-bar-tabs-function))))
        (when (and (length= tabs 1) (tab-bar-project-root (car tabs)))
          (tab-bar-project--with-groups-in-place
            (tab-bar-change-tab-group "" (1+ (tab-bar--tab-index (car tabs))))))))))


;;;###autoload
(defun tab-bar-project-switch-project (dir)
  "Switch to the tab of the project in DIR.
A tab created for it also runs `project-switch-project' for DIR."
  (interactive (let ((tab-bar-project--prompting t))
                 (list (funcall project-prompter))))
  (when (tab-bar-project-select dir)
    (project-switch-project dir)))

;;;###autoload
(defun tab-bar-project-kill-buffers ()
  "Kill the current project's buffers, then close its tab."
  (interactive)
  (let* ((project (let ((tab-bar-project--prompting t))
                    (project-current t)))
         (root (tab-bar-project--root project)))
    (when (project-kill-buffers nil project)
      (when-let* ((index (tab-bar-project--tab-index root)))
        (tab-bar-close-tab (1+ index))))))


(defun tab-bar-project--select-prompted (dir)
  "Select the tab of the project DIR chosen at a prompt; return DIR.
A DIR without a project is left to `project-current', which makes a
transient project of it."
  (when (and (not tab-bar-project--prompting)
             dir
             (tab-bar-project--project dir))
    (tab-bar-project-select dir))
  dir)

(defun tab-bar-project-try-tab (dir)
  "Return the current tab's project if DIR is the current buffer's directory.
For `project-find-functions', after the other members."
  ;; Last member, so only a buffer outside any project reaches it.  Any
  ;; other DIR comes from a caller asking whether DIR is a project.
  (when-let* ((root (tab-bar-project-root))
              ((equal (file-name-as-directory (expand-file-name dir))
                      (file-name-as-directory
                       (expand-file-name default-directory)))))
    (tab-bar-project--project root)))

(defvar-keymap tab-bar-project-mode-map
  :doc "Keymap for `tab-bar-project-mode'."
  "<remap> <project-switch-project>" #'tab-bar-project-switch-project
  "<remap> <project-kill-buffers>" #'tab-bar-project-kill-buffers)

;;;###autoload
(define-minor-mode tab-bar-project-mode
  "Keep a tab-bar tab per project.
Remap `project-switch-project' and `project-kill-buffers' to
`tab-bar-project-switch-project' and `tab-bar-project-kill-buffers'.
Select the tab of a project chosen at the `project-prompter' prompt.
Give a buffer that belongs to no project its tab's project.  Ungroup
the tab left alone in its group by a close, unless
`tab-bar-project-group-single-tabs' is non-nil."
  :global t
  :group 'tab-bar-project
  (if tab-bar-project-mode
      (progn
        (add-function :filter-return project-prompter
                      #'tab-bar-project--select-prompted)
        (add-hook 'project-find-functions #'tab-bar-project-try-tab 90)
        (add-hook 'tab-bar-tab-pre-close-functions
                  #'tab-bar-project--ungroup-after-close))
    (remove-function project-prompter #'tab-bar-project--select-prompted)
    (remove-hook 'project-find-functions #'tab-bar-project-try-tab)
    (remove-hook 'tab-bar-tab-pre-close-functions
                 #'tab-bar-project--ungroup-after-close)))

(provide 'tab-bar-project)
;;; tab-bar-project.el ends here
