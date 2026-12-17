;;; package-report.el --- Installed-package × archive report  -*- lexical-binding: t; -*-

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "31.1"))
;; Keywords: tools
;; URL: https://github.com/rynffoll/emacs

;;; Commentary:

;; `M-x package-report' shows each installed package across the configured
;; archives: the install target, the pin, the available upgrades and the
;; lag of the latest tag.  It writes the data of `package-report-data', as
;; JSON, into the sibling `template.html' and opens the result.

;;; Code:

(require 'package)
(require 'package-vc)
(require 'lisp-mnt)
(require 'seq)
(require 'color)

(defconst package-report--dir
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory holding this file and its sibling `template.html'.")

(defconst package-report--file
  (expand-file-name (locate-user-emacs-file ".cache/package-report.html"))
  "Path of the generated report HTML, which `package-report' then opens.")

;;; Theme colors

(defun package-report--color (face attr fallback)
  "Return FACE's ATTR color as a string, or FALLBACK when unavailable."
  (let ((c (face-attribute face attr nil t)))
    (if (and (stringp c) (color-defined-p c)) c fallback)))

(defun package-report--theme-css ()
  "Return a CSS `:root' block with the colors of the current theme."
  (let* ((base   (package-report--color 'default :background "#ffffff"))
         (ink    (package-report--color 'default :foreground "#1b1e24"))
         (accent (package-report--color 'font-lock-keyword-face :foreground "#7c5cbf"))
         (warn   (package-report--color 'warning :foreground "#c67a10"))
         (pick   (package-report--color 'font-lock-function-name-face :foreground "#2f6fda"))
         (base-rgb (color-name-to-rgb base))
         ;; blend COLOR over the background: RATIO of COLOR, (1-RATIO) of base
         (bl (lambda (color ratio)
               (apply #'color-rgb-to-hex
                      (append (color-blend (color-name-to-rgb color) base-rgb ratio)
                              '(2))))))
    (format
     ":root {
  --bg: %s; --panel: %s;
  --ink: %s; --ink-soft: %s; --ink-faint: %s;
  --line: %s; --line-strong: %s;
  --accent: %s; --accent-soft: %s;
  --warn: %s; --warn-soft: %s;
  --pick-soft: %s;
  --mono: ui-monospace, monospace;
  --sans: system-ui, sans-serif;
  color-scheme: %s;
}"
     base (funcall bl ink 0.07)          ; --bg (theme bg), --panel (raised card)
     ink (funcall bl ink 0.62) (funcall bl ink 0.42)   ; ink / soft / faint
     (funcall bl ink 0.14) (funcall bl ink 0.24)       ; line / line-strong
     accent (funcall bl accent 0.14)                   ; accent / soft
     warn (funcall bl warn 0.16)                        ; warn / soft
     (funcall bl pick 0.16)                            ; pick-soft
     (if (color-dark-p base-rgb) "dark" "light"))))    ; color-scheme (native controls)

;;; Tag lag

(defun package-report--git-lines (&rest args)
  "Return the stdout lines of git ARGS run in `default-directory'.
Return nil if git exits non-zero."
  (with-temp-buffer
    ;; Discard stderr: a warning must not become the first line.
    (when (= 0 (apply #'call-process "git" nil (list t nil) nil args))
      (split-string (buffer-string) "\n" t))))

(defun package-report--git-ok-p (&rest args)
  "Run git ARGS in `default-directory'; return t if it exits 0."
  (= 0 (apply #'call-process "git" nil nil nil args)))

;; Not in the checkout of a package: the user can work in it.
(defconst package-report--repo-cache-dir
  (expand-file-name "package-report/repos/" (locate-user-emacs-file ".cache/"))
  "Directory of the cached clones and the fetch markers of vc packages.")

(defconst package-report--repo-refresh-interval (* 6 60 60)
  "Minimum seconds between two `git fetch' runs for one package.")

(defun package-report--marker-stale-p (marker)
  "Return t if MARKER (a timestamp file) is stale or was never written."
  (or (not (file-exists-p marker))
      (> (- (float-time) (float-time (file-attribute-modification-time
                                       (file-attributes marker))))
         package-report--repo-refresh-interval)))

(defun package-report--touch-marker (marker)
  "Record MARKER's mtime as now, creating it (and its directory) if needed."
  (make-directory (file-name-directory marker) t)
  (write-region "" nil marker nil 'silent))

(defun package-report--repo-dir (name)
  "Return the cache directory for archive package NAME's mirror clone."
  (expand-file-name (symbol-name name) package-report--repo-cache-dir))

(defun package-report--repo-stale-p (dir)
  "Return t if the clone in DIR is due for a fetch or a new attempt."
  (package-report--marker-stale-p (expand-file-name ".package-report-fetched" dir)))

(defun package-report--touch-fetched (dir)
  "Record DIR's clone as just attempted, for `package-report--repo-stale-p'."
  (package-report--touch-marker (expand-file-name ".package-report-fetched" dir)))

(defun package-report--vc-fetch-marker (name)
  "Return the fetch marker file of vc package NAME."
  (expand-file-name (format "%s.vc-fetched" name) package-report--repo-cache-dir))

(defun package-report--lag-stats (base target &optional base-epoch)
  "Return how far BASE trails TARGET, as an alist.
BASE and TARGET are git revisions in `default-directory'.  `commits' is
the number of commits of TARGET that BASE lacks; `days' and `dayshuman'
are the age of BASE.  BASE-EPOCH is the commit time of BASE, if known."
  (let* ((commits (string-to-number
                    (car (package-report--git-lines "rev-list" "--count"
                                                     (concat base ".." target)))))
         (epoch (or base-epoch
                    (string-to-number
                     (car (package-report--git-lines "log" "-1" "--format=%ct" base)))))
         (days (floor (/ (- (float-time) epoch) 86400.0)))
         (dayshuman (if (zerop days) "today" (format-seconds "%Y %D%z" (* days 86400)))))
    (list (cons 'commits commits) (cons 'days days) (cons 'dayshuman dayshuman))))

(defun package-report--commit-lag-in (dir commit)
  "Return how far COMMIT trails HEAD in the repository DIR.
The value is as for `package-report--tag-lag-in', with a :null `tag'.
Return nil if DIR does not have COMMIT."
  (let ((default-directory dir))
    (when (package-report--git-ok-p "cat-file" "-e" (concat commit "^{commit}"))
      (cons (cons 'tag :null) (package-report--lag-stats commit "HEAD")))))

(defun package-report--tag-lag-in (dir)
  "Return how far the latest tag in the git repo at DIR trails its HEAD.
Return an alist (tag . TAG) (commits . N) (days . N) (dayshuman . STR),
or nil when DIR carries no tags."
  (let ((default-directory dir))
    (when-let* ((line (car (package-report--git-lines
                             "for-each-ref" "refs/tags" "--sort=-creatordate"
                             "--format=%(refname:short) %(creatordate:unix)"
                             "--count=1")))
                (parts (split-string line " "))
                (tag (car parts))
                ((not (string-empty-p tag))))
      (cons (cons 'tag tag)
            (package-report--lag-stats tag "HEAD" (string-to-number (cadr parts)))))))

(defun package-report--head-lag-in (dir)
  "Return how far HEAD trails `origin/HEAD' in the repository DIR.
The value is as for `package-report--tag-lag-in', with a :null `tag'.
Return nil if `origin/HEAD' does not resolve."
  (let ((default-directory dir))
    (when (package-report--git-ok-p "rev-parse" "--verify" "-q" "origin/HEAD")
      (cons (cons 'tag :null) (package-report--lag-stats "HEAD" "origin/HEAD")))))

(defun package-report--vc-tag-lag (desc)
  "Return the tag lag of DESC, the descriptor of a vc package.
Fetch first, at most once per `package-report--repo-refresh-interval'.
Without tags, use `package-report--head-lag-in'."
  (when-let* ((dir (package-desc-dir desc))
              ((file-directory-p (expand-file-name ".git" dir))))
    (let ((marker (package-report--vc-fetch-marker (package-desc-name desc))))
      (when (package-report--marker-stale-p marker)
        (package-report--touch-marker marker)
        (let ((default-directory dir))
          (ignore-errors (call-process "git" nil nil nil "fetch" "--quiet" "--tags")))))
    (or (package-report--tag-lag-in dir)
        (package-report--head-lag-in dir))))

(defun package-report--repo-usable-p (dir)
  "Return t if DIR holds a valid (bare mirror) git repo."
  (file-exists-p (expand-file-name "HEAD" dir)))

(defconst package-report--elpa-monorepos
  (list (list "\\`https?://elpa\\.gnu\\.org/"
              "https://git.savannah.gnu.org/git/emacs/elpa.git" "externals/%s")
        (list "\\`https?://elpa\\.nongnu\\.org/"
              "https://git.savannah.gnu.org/git/emacs/nongnu.git" "elpa/%s"))
  "List of (URL-REGEXP REPOSITORY-URL BRANCH-FORMAT) for ELPA packages.
An archive URL that matches URL-REGEXP is a description page, not a git
remote.  The source is a branch of REPOSITORY-URL: BRANCH-FORMAT with
the package name.")

(defun package-report--clone-target (name url)
  "Return (REPOSITORY-URL . BRANCH) to clone for archive package NAME.
BRANCH is nil, for the whole repository at URL, unless URL matches an
entry of `package-report--elpa-monorepos'."
  (or (seq-some (pcase-lambda (`(,rx ,repo ,branch-fmt))
                  (and (string-match-p rx url)
                       (cons repo (format branch-fmt name))))
                package-report--elpa-monorepos)
      (cons url nil)))

(defun package-report--ensure-repo (dir url branch)
  "Clone or fetch URL in DIR; return non-nil if the repository is usable.
If BRANCH is non-nil, clone only that branch.  Try a failed clone again
only after `package-report--repo-refresh-interval'."
  (cond
   ((package-report--repo-usable-p dir)
    (or (not (package-report--repo-stale-p dir))
        (let ((default-directory dir))
          (package-report--touch-fetched dir)
          (= 0 (call-process "git" nil nil nil "fetch" "--quiet")))))
   ((and (file-directory-p dir) (not (package-report--repo-stale-p dir)))
    nil)
   (t
    ;; `git clone' refuses a non-empty directory: write the marker after
    ;; it, also after a failure, to delay the next attempt.
    (when (file-directory-p dir) (delete-directory dir t))
    (make-directory (file-name-parent-directory dir) t)
    (let ((ok (= 0 (apply #'call-process "git" nil nil nil "clone" "--quiet"
                          (append (if branch
                                      (list "--bare" "--single-branch" "--branch" branch)
                                    (list "--mirror"))
                                  (list "--filter=blob:none" url dir))))))
      (make-directory dir t)
      (package-report--touch-fetched dir)
      ok))))

(defun package-report--archive-tag-lag (name url commit)
  "Return the tag lag of archive package NAME, from a cached clone of URL.
Without tags, measure from COMMIT, the `:commit' of the package.
Return nil if URL is empty or git fails."
  (when (and url (not (string-empty-p url)))
    (let* ((dir (package-report--repo-dir name))
           (target (package-report--clone-target name url)))
      (when (package-report--ensure-repo dir (car target) (cdr target))
        ;; Tags first: COMMIT shows only the age of the archive's build.
        (or (package-report--tag-lag-in dir)
            (and commit (package-report--commit-lag-in dir commit)))))))

;;; Data collection

(defun package-report-data ()
  "Return the report data as (:cols ARCHIVES :packages PACKAGES).
A package is an alist with symbol keys, for `json-serialize'.  `kind'
is \"vc\", \"archive\" or \"local\"; `pick' is the archive that package.el
installs from; `ver' is an alist of archives and versions.  The packages
of `user-lisp-directory' are local and come last."
  (let* ((cols (mapcar #'car package-archives))
         ;; Canonical "an upgrade is available" set — the same one
         ;; `package-upgrade-all' acts on; excludes vc and built-ins.
         (upgradeable (package--upgradeable-packages))
         ;; Installed via package.el (archive + vc), in sorted-name order.
         (archive-pkgs
          (mapcar
           (lambda (name)
             (let* ((desc (package-get-descriptor name 'installed))
                    (vc-p (package-vc-p desc))
                    (descs (cdr (assq name package-archive-contents)))
                    ;; archive-contents descs are sorted by (priority . version):
                    ;; the first one is what package.el would actually install.
                    (pick (car descs))
                    (url (or (alist-get :url (and pick (package-desc-extras pick)))
                             (alist-get :url (package-desc-extras desc))
                             ""))
                    (pin (or (alist-get name package-pinned-packages) ""))
                    (commit (and pick (alist-get :commit (package-desc-extras pick))))
                    (taglag (if vc-p
                                (package-report--vc-tag-lag desc)
                              (package-report--archive-tag-lag name url commit)))
                    ;; `descs' is sorted: the first one of an archive is its latest.
                    (ver (seq-keep
                          (lambda (arch)
                            (when-let* ((d (seq-find
                                            (lambda (d)
                                              (equal (package-desc-archive d) arch))
                                            descs)))
                              (cons (intern arch)
                                    (package-version-join (package-desc-version d)))))
                          cols)))
               `((name . ,(symbol-name name))
                 (kind . ,(if vc-p "vc" "archive"))
                 (installed . ,(package-version-join (package-desc-version desc)))
                 (pick . ,(if pick (package-desc-archive pick) ""))
                 (url . ,url)
                 (pin . ,pin)
                 ;; outdated: package.el has a newer archive version available.
                 (outdated . ,(if (memq name upgradeable) t :false))
                 ;; empty ver/taglag (nil) serializes as {}
                 (ver . ,ver)
                 (taglag . ,taglag))))
           (sort (mapcar #'car package-alist) #'string<)))
         ;; Hand-written local packages (Emacs 31+ user-lisp/), in dir order.
         (local-pkgs
          (when (file-directory-p user-lisp-directory)
            (seq-keep
             (lambda (dir)
               (when-let* (((file-directory-p dir))
                           (els (directory-files dir nil "\\.el\\'")))
                 (let* ((name (file-name-nondirectory dir))
                        (main (expand-file-name
                               (if (member (concat name ".el") els)
                                   (concat name ".el")
                                 (car els))
                               dir))
                        (version (with-temp-buffer
                                   (insert-file-contents main)
                                   (or (lm-package-version) ""))))
                   `((name . ,name)
                     (kind . "local")
                     (installed . ,version)
                     (pick . "")
                     (url . "")
                     (pin . "")
                     (outdated . :false)
                     (ver . ())
                     (taglag . ())))))
             (directory-files user-lisp-directory t "^[^.]")))))
    (list :cols cols :packages (append archive-pkgs local-pkgs))))

;;; HTML

(defun package-report--fill (template alist)
  "Replace each __TOKEN__ in TEMPLATE by its value in ALIST, in one pass.
Unknown tokens are left as-is; inserted values are not re-scanned."
  (replace-regexp-in-string
   "__[A-Z]+__"
   (lambda (m) (or (cdr (assoc m alist)) m))
   template t t))

(defun package-report--build ()
  "Write the report to `package-report--file'."
  (let* ((data (package-report-data))
         (packages (plist-get data :packages))
         (json (json-serialize
                (list (cons 'cols (vconcat (plist-get data :cols)))
                      (cons 'packages (vconcat packages)))))
         (tpl (expand-file-name "template.html" package-report--dir))
         (template (with-temp-buffer (insert-file-contents tpl) (buffer-string)))
         (html (package-report--fill
                template `(("__DATA__"  . ,json)
                           ("__THEME__" . ,(package-report--theme-css))
                           ("__DATE__"  . ,(format-time-string "%Y-%m-%d %H:%M"))))))
    (make-directory (file-name-directory package-report--file) t)
    (with-temp-file package-report--file (insert html))))

;;;###autoload
(defun package-report ()
  "Build the package × archive report and show it in a browser.
Refreshes archive contents first so the report reflects the latest data.
Uses `xwidget-webkit' when available, otherwise the system browser."
  (interactive)
  (package-refresh-contents)
  (package-report--build)
  (let ((browse-url-browser-function
         (if (and (display-graphic-p) (featurep 'xwidget-internal))
             #'xwidget-webkit-browse-url
           browse-url-browser-function)))
    (browse-url-of-file package-report--file)))

(provide 'package-report)
;;; package-report.el ends here
