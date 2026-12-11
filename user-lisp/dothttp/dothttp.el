;;; dothttp.el --- JetBrains-style HTTP client  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev
;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "31.1"))
;; Keywords: comm, tools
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

;; HTTP client for .http files compatible with JetBrains HTTP Client.
;; gRPC support via optional `dothttp-grpc' extension.
;; Backends: curl (HTTP), grpcurl (gRPC).  Response processing via jq.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'project)
(require 'json-ts-mode)

(declare-function dothttp-jq-process "dothttp-jq")
(defvar dothttp-jq-executable)


;;; Customization

(defgroup dothttp nil
  "JetBrains-style HTTP/gRPC client."
  :group 'tools)

(defcustom dothttp-curl-executable "curl"
  "Name of the curl program."
  :type 'string)

(defcustom dothttp-timeout 30
  "Default request timeout in seconds."
  :type 'integer)

(defcustom dothttp-large-response-threshold (* 2 1024 1024)
  "Maximum size in characters of a response body to format.
Larger bodies are shown in `fundamental-mode'."
  :type 'natnum)

(defcustom dothttp-response-display-alist
  '((side . bottom) (window-height . 0.4))
  "Display parameters for `display-buffer-in-side-window'."
  :type 'alist)


;;; Variables

(defvar dothttp--global-variables (make-hash-table :test #'equal)
  "Global variables set by `jq-set' directives.")

(defvar-local dothttp--current-environment nil
  "Active environment name, or nil.")

(defvar-local dothttp--current-process nil
  "Running request process, or nil.")

(defvar dothttp-backend-alist nil
  "Alist mapping method to backend plist.
Each plist: (:executable SYMBOL :build-args FUNCTION :raw-response BOOL).
Methods not listed use curl.")



;;; Faces

(defface dothttp-method
  '((t :inherit font-lock-keyword-face))
  "Face for HTTP methods.")

(defface dothttp-variable
  '((t :inherit font-lock-constant-face))
  "Face for {{variable}} references.")

(defface dothttp-dynamic-variable
  '((t :inherit font-lock-function-name-face))
  "Face for {{$dynamicVariable}} references.")

(defface dothttp-separator
  '((t :inherit font-lock-comment-delimiter-face))
  "Face for ### request separators.")

(defface dothttp-tag
  '((t :inherit font-lock-builtin-face))
  "Face for @name, @proto and other tag directives.")

(defface dothttp-url
  '((t :inherit font-lock-string-face))
  "Face for request URLs.")

(defface dothttp-header-name
  '((t :inherit font-lock-variable-name-face))
  "Face for header names.")

(defface dothttp-header-value
  '((t :inherit font-lock-string-face))
  "Face for header values.")

(defface dothttp-comment
  '((t :inherit font-lock-comment-face))
  "Face for comments.")

(defface dothttp-handler
  '((t :inherit font-lock-doc-face))
  "Face for jq handler lines.")


;;; Font Lock

(defvar dothttp-methods
  '("GET" "POST" "PUT" "PATCH" "DELETE" "HEAD" "OPTIONS" "TRACE")
  "Supported HTTP methods.
Extensions add methods via `add-to-list' then call `dothttp-rebuild-font-lock'.")

(defconst dothttp-tags
  '("@name" "@no-redirect" "@proto" "@action" "@plaintext")
  "Supported tags in comment directives.")

(defun dothttp--build-font-lock-keywords ()
  "Return the font-lock keywords for the current `dothttp-methods'."
  `(("^###.*$" (0 'dothttp-separator t))
    (,(concat "^" (regexp-opt dothttp-methods t) "\\s-+\\(.+\\)$")
     (1 'dothttp-method)
     (2 'dothttp-url))
    ("^\\([A-Za-z][A-Za-z0-9-]*\\):\\s-*\\(.*\\)$"
     (1 'dothttp-header-name)
     (2 'dothttp-header-value))
    ("{{\\([^}]+\\)}}" (0 'dothttp-variable t))
    ("{{\\(\\$[^}]+\\)}}" (0 'dothttp-dynamic-variable t))
    ;; Comment lines.  Tree-sitter fontification removes the syntactic
    ;; comment faces.
    ("^#\\(?:[ \t@]\\|$\\).*" (0 'dothttp-comment t))
    (,(concat "^#\\s-*\\(" (regexp-opt dothttp-tags) "\\)")
     (1 'dothttp-tag t))
    ;; Inline comments in headers.
    ("^[A-Za-z][A-Za-z0-9-]*:[ \t]*.*?\\([ \t]+#.*\\)$"
     (1 'dothttp-comment t))
    ("^>\\s-+jq\\(?:-set\\)?\\s-+.*$" . 'dothttp-handler)))

(defvar dothttp-font-lock-keywords (dothttp--build-font-lock-keywords)
  "Font lock keywords for `dothttp-mode'.")

(defvar dothttp--method-re
  (concat "^" (regexp-opt dothttp-methods) "\\s-+")
  "Regexp matching HTTP method at beginning of line.")

(defvar dothttp--body-end-re
  (concat "^\\(?:###\\|>[ \t]+jq\\)\\|" dothttp--method-re)
  "Regexp matching the end of a request body region.")

(defun dothttp-rebuild-font-lock ()
  "Rebuild regexps and font-lock after `dothttp-methods' changes."
  (setq dothttp--method-re
        (concat "^" (regexp-opt dothttp-methods) "\\s-+"))
  (setq dothttp--body-end-re
        (concat "^\\(?:###\\|>[ \t]+jq\\)\\|" dothttp--method-re))
  (setq dothttp-font-lock-keywords
        (dothttp--build-font-lock-keywords)))


;;; Imenu

(defvar dothttp-imenu-generic-expression
  '(("Request" "^###\\s-*\\(.+\\)$" 1)
    ("Named" "^#\\s-*@name\\s-+\\(.+\\)$" 1))
  "Imenu expressions for `dothttp-mode'.")


;;; Major Mode

(defvar-keymap dothttp-mode-map
  :doc "Keymap for `dothttp-mode'."
  "C-c C-c" #'dothttp-send-request
  "C-c C-k" #'dothttp-kill-request
  "C-c C-e" #'dothttp-select-environment
  "C-c C-r" #'dothttp-show-response
  "C-c C-n" #'dothttp-next-request
  "C-c C-p" #'dothttp-previous-request)

(defvar dothttp-mode-syntax-table
  (let ((st (make-syntax-table prog-mode-syntax-table)))
    (modify-syntax-entry ?\n ">" st)
    st)
  "Syntax table for `dothttp-mode'.")

(defun dothttp--syntax-propertize (start end)
  "Mark # as comment start between START and END.
Only matches `# ' (space/tab), `#@' (tags), and `#' at EOL.
Skips `###' separators and stray `#' inside request bodies."
  (goto-char start)
  (while (re-search-forward "^#\\(?:[ \t@]\\|$\\)" end t)
    (put-text-property (match-beginning 0) (1+ (match-beginning 0))
                       'syntax-table (string-to-syntax "<"))))

;;;###autoload
(define-derived-mode dothttp-mode prog-mode "HTTP"
  "Major mode for editing JetBrains-style .http files."
  (setq-local mode-name '("HTTP" (:eval (when dothttp--current-environment
                                          (format "[%s]" dothttp--current-environment)))))
  (setq-local font-lock-defaults '(dothttp-font-lock-keywords))
  (setq-local comment-start "# ")
  (setq-local imenu-generic-expression dothttp-imenu-generic-expression)
  (setq-local syntax-propertize-function #'dothttp--syntax-propertize)
  (dothttp--setup-treesit))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.http\\'" . dothttp-mode))


;;; Parser

(defun dothttp--parse-meta (line)
  "Parse # @key value from LINE into (KEY . VALUE) or nil."
  (when (string-match "^#\\s-*@\\(\\w+\\)\\s-*\\(.*\\)$" line)
    (let ((key (intern (match-string 1 line)))
          (val (string-trim (match-string 2 line))))
      (cons key (if (string-empty-p val) t val)))))

(defun dothttp--try-parse-jq (line)
  "Parse > jq handler from LINE.
Return (:jq-set . (VAR . EXPR)), (:jq-expr . EXPR), or nil."
  (cond
   ((string-match "^>\\s-+jq-set\\s-+\\(\\S-+\\)\\s-+\\(.*\\)$" line)
    (cons :jq-set (cons (match-string 1 line) (string-trim (match-string 2 line)))))
   ((string-match "^>\\s-+jq\\s-+\\(.*\\)$" line)
    (cons :jq-expr (string-trim (match-string 1 line))))))

(defun dothttp--parse-request-at-bounds (beg end)
  "Return the request between BEG and END as a plist, or nil."
  (let ((lines (split-string (buffer-substring-no-properties beg end) "\n"))
        (state :pre)
        name method url headers body-lines meta jq-expr jq-set)
    (dolist (line lines)
      (let ((jq (and (not (eq state :pre)) (dothttp--try-parse-jq line))))
        (if jq
            (pcase (car jq)
              (:jq-set
               (when jq-set
                 (message "dothttp: warning: multiple jq-set handlers, using last"))
               (setq jq-set (cdr jq)))
              (:jq-expr
               (when jq-expr
                 (message "dothttp: warning: multiple jq handlers, using last"))
               (setq jq-expr (cdr jq))))
          (pcase state
            (:pre
             (cond
              ((string-match-p "^\\s-*$" line) nil)
              ((string-match "^###\\s-*\\(.*\\)$" line)
               (let ((n (string-trim (match-string 1 line))))
                 (unless (string-empty-p n) (setq name n))))
              ((string-match "^#\\s-*@" line)
               (when-let* ((m (dothttp--parse-meta line)))
                 (when (eq (car m) 'name) (setq name (cdr m)))
                 (push m meta)))
              ((string-match-p "^#" line) nil)
              ((string-match dothttp--method-re line)
               (setq method (string-trim-right (match-string 0 line)))
               (setq url (string-trim (substring line (match-end 0))))
               (setq state :headers))))
            (:headers
             (cond
              ((string-match-p "^\\s-*$" line)
               (setq state :body))
              ((string-match-p "^#" line) nil)
              ;; URL continuation: indented line before any headers
              ((and (null headers) (string-match "^\\s-+\\(\\S-.*\\)$" line))
               (setq url (concat url (string-trim (match-string 1 line)))))
              ((string-match "^\\([A-Za-z][A-Za-z0-9-]*\\):\\s-*\\(.*\\)$" line)
               (let ((hdr-name (match-string 1 line))
                     (val (string-trim (match-string 2 line))))
                 (when (string-match "[ \t]+#" val)
                   (setq val (string-trim-right (substring val 0 (match-beginning 0)))))
                 (push (cons hdr-name val) headers)))
              (t (push line body-lines)
                 (setq state :body))))
            (:body
             (push line body-lines))))))
    (when method
      ;; Strip trailing blank/comment lines from body
      (while (and body-lines
                  (let ((l (string-trim (car body-lines))))
                    (or (string-empty-p l) (string-prefix-p "#" l))))
        (setq body-lines (cdr body-lines)))
      (let ((body (string-trim (mapconcat #'identity (nreverse body-lines) "\n"))))
        (list :name name
              :method method
              :url url
              :headers (nreverse headers)
              :body (unless (string-empty-p body) body)
              :meta (nreverse meta)
              :jq-expr jq-expr
              :jq-set jq-set
              :bounds (cons beg end))))))

(defun dothttp--request-bounds-at-point ()
  "Return (BEG . END) of the request block at point."
  (save-excursion
    (let ((beg (if (re-search-backward "^###" nil t)
                   (line-beginning-position)
                 (point-min))))
      (goto-char (line-end-position))
      (let ((end (if (re-search-forward "^###" nil t)
                     (line-beginning-position)
                   (point-max))))
        (cons beg end)))))

(defun dothttp--parse-request-at-point ()
  "Return the request at point as a plist."
  (let* ((bounds (dothttp--request-bounds-at-point))
         (req (dothttp--parse-request-at-bounds (car bounds) (cdr bounds))))
    (unless req
      (user-error "No valid request found at point"))
    req))


;;; Tree-sitter

(defun dothttp--body-ranges (_beg _end)
  "Set the ranges of the JSON parser to the request bodies.
Ignore BEG and END: the ranges cover the whole buffer."
  (let ((ranges nil))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward dothttp--method-re nil t)
        (forward-line 1)
        ;; Skip non-blank lines (headers, comments, URL continuations)
        (while (and (not (eobp))
                    (not (looking-at-p "^[ \t]*$")))
          (forward-line 1))
        ;; Skip blank separator line(s)
        (while (and (not (eobp))
                    (looking-at-p "^[ \t]*$"))
          (forward-line 1))
        (let ((body-beg (point))
              (body-end (if (re-search-forward dothttp--body-end-re nil t)
                            (prog1 (match-beginning 0)
                              (goto-char (match-beginning 0)))
                          (point-max))))
          ;; Trim trailing blank lines
          (save-excursion
            (goto-char body-end)
            (skip-chars-backward " \t\n" body-beg)
            (unless (= (point) body-beg)
              (setq body-end (min body-end (line-beginning-position 2)))))
          (when (< body-beg body-end)
            (push (cons body-beg body-end) ranges)))))
    (treesit-parser-set-included-ranges
     (treesit-parser-create 'json)
     (or (nreverse ranges)
         (and (< (point-min) (point-max))
              `((,(point-min) . ,(1+ (point-min)))))))))

(defun dothttp--fontify-syntactically (beg end &optional loudly)
  "Fontify comments via syntax table and JSON bodies via tree-sitter.
BEG, END, and LOUDLY are passed to both fontifiers."
  (font-lock-default-fontify-syntactically beg end loudly)
  (treesit-font-lock-fontify-region beg end loudly))

(defun dothttp--indent-line ()
  "Indent current line: JSON rules in body regions, default elsewhere."
  (if (treesit-node-at (save-excursion (back-to-indentation) (point)) 'json)
      (treesit-indent)
    (indent-relative)))

(defun dothttp--refontify-changed (ranges _parser)
  "Mark RANGES, changed by a JSON reparse, for refontification."
  (with-silent-modifications
    (pcase-dolist (`(,beg . ,end) ranges)
      (put-text-property beg end 'fontified nil))))

(defun dothttp--setup-treesit ()
  "Set up tree-sitter JSON injection for body regions."
  (setq-local treesit-primary-parser (treesit-parser-create 'json))
  (treesit-parser-add-notifier treesit-primary-parser
                               #'dothttp--refontify-changed)
  (setq-local treesit-range-settings
              (treesit-range-rules #'dothttp--body-ranges))
  (setq-local treesit-font-lock-settings
              json-ts-mode--font-lock-settings)
  (setq-local treesit-font-lock-feature-list
              '((constant number pair string)
                (escape-sequence)
                (bracket delimiter error)))
  (setq-local font-lock-fontify-syntactically-function
              #'dothttp--fontify-syntactically)
  (setq-local treesit-simple-indent-rules json-ts--indent-rules)
  (setq-local indent-line-function #'dothttp--indent-line)
  (treesit-font-lock-recompute-features))


;;; Environment & Variables

(defun dothttp--project-root ()
  "Return the project root directory, or `default-directory'."
  (or (when-let* ((proj (project-current)))
        (project-root proj))
      default-directory))

(defun dothttp--load-env-files ()
  "Return the merged environments of the http-client.env.json files."
  (let ((root (dothttp--project-root))
        (result (make-hash-table :test #'equal)))
    (dolist (dir (if (file-equal-p default-directory root)
                     (list root)
                   (list root default-directory)))
      (dolist (file '("http-client.env.json" "http-client.private.env.json"))
        (let ((path (expand-file-name file dir)))
          (when (file-exists-p path)
            (let ((data (with-temp-buffer
                          (insert-file-contents path)
                          (json-parse-buffer :object-type 'hash-table))))
              (maphash
               (lambda (env vars)
                 (let ((existing (gethash env result (make-hash-table :test #'equal))))
                   (maphash (lambda (k v) (puthash k v existing)) vars)
                   (puthash env existing result)))
               data))))))
    result))

(defun dothttp--env-names ()
  "Return the names of the environments."
  (let ((envs (dothttp--load-env-files))
        names)
    (maphash (lambda (k _v) (push k names)) envs)
    (nreverse names)))

(defun dothttp--random-string (length chars)
  "Return a random string of LENGTH characters from CHARS."
  (let ((len (length chars)))
    (apply #'string (cl-loop repeat length collect (aref chars (random len))))))

(defun dothttp--gen-uuid ()
  "Return a random UUID v4."
  (format "%04x%04x-%04x-%04x-%04x-%04x%04x%04x"
          (random 65536) (random 65536) (random 65536)
          (logior (ash 4 12) (random 4096))
          (logior #x8000 (random 16384))
          (random 65536) (random 65536) (random 65536)))

(defun dothttp--gen-timestamp ()
  "Return the UNIX timestamp."
  (format-time-string "%s"))

(defun dothttp--gen-iso-timestamp ()
  "Return the ISO 8601 timestamp."
  (format-time-string "%FT%T%z"))

(defun dothttp--gen-random-int ()
  "Return a random integer in [0, 1000)."
  (number-to-string (random 1000)))

(defun dothttp--gen-random-email ()
  "Return a random email address."
  (format "%s@%s.example.com"
          (dothttp--random-string 8 "abcdefghijklmnopqrstuvwxyz")
          (dothttp--random-string 5 "abcdefghijklmnopqrstuvwxyz")))

(defun dothttp--gen-random-integer (from to)
  "Return a random integer in [FROM, TO).
FROM and TO are strings."
  (let ((from (string-to-number from))
        (to (string-to-number to)))
    (number-to-string (+ from (random (- to from))))))

(defun dothttp--gen-random-float (from to)
  "Return a random float in [FROM, TO).
FROM and TO are strings."
  (let ((from (string-to-number from))
        (to (string-to-number to)))
    (number-to-string (+ from (* (- to from) (/ (float (random 1000000)) 1000000))))))

(defun dothttp--make-random-string-generator (chars)
  "Return a generator function for random strings from CHARS."
  (lambda (length)
    (dothttp--random-string (string-to-number length) chars)))

(defconst dothttp--dynamic-variable-alist
  `(("$uuid"                . dothttp--gen-uuid)
    ("$random.uuid"         . dothttp--gen-uuid)
    ("$timestamp"           . dothttp--gen-timestamp)
    ("$isoTimestamp"        . dothttp--gen-iso-timestamp)
    ("$randomInt"           . dothttp--gen-random-int)
    ("$random.email"        . dothttp--gen-random-email)
    ("$random.integer"      . dothttp--gen-random-integer)
    ("$random.float"        . dothttp--gen-random-float)
    ("$random.alphabetic"   . ,(dothttp--make-random-string-generator
                                "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"))
    ("$random.alphanumeric" . ,(dothttp--make-random-string-generator
                                "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789_"))
    ("$random.hexadecimal"  . ,(dothttp--make-random-string-generator
                                "0123456789abcdef")))
  "Alist mapping dynamic variable names to generator functions.
Each function takes the string arguments of the variable.")

(defun dothttp--dynamic-variable (name)
  "Return the value of dynamic variable NAME, or nil if unknown."
  (when-let* (((string-match "\\`\\(\\$[^(]+\\)\\(?:(\\(.*\\))\\)?\\'" name))
              (fn (alist-get (match-string 1 name)
                             dothttp--dynamic-variable-alist
                             nil nil #'string=)))
    (condition-case nil
        (apply fn (and (match-beginning 2)
                       (split-string (match-string 2 name) "," t "\\s-*")))
      ((wrong-number-of-arguments args-out-of-range)
       (user-error "Invalid arguments: %s" name)))))

(defun dothttp--resolve-variable (name env-data)
  "Return the value of variable NAME as a string.
Look in the `jq-set' variables, the current environment in ENV-DATA,
then the dynamic variables."
  (let ((value (or (gethash name dothttp--global-variables)
                   (when-let* ((env dothttp--current-environment)
                               (env-vars (gethash env env-data)))
                     (gethash name env-vars))
                   (dothttp--dynamic-variable name)
                   (user-error "Undefined variable: %s" name))))
    (if (stringp value)
        value
      (decode-coding-string (json-serialize value) 'utf-8))))

(defun dothttp--interpolate (str env-data)
  "Replace {{variable}} references in STR using ENV-DATA."
  (when str
    (replace-regexp-in-string
     "{{\\([^}]+\\)}}"
     (lambda (match)
       (save-match-data
         (dothttp--resolve-variable (match-string 1 match) env-data)))
     str t t)))

(defun dothttp--resolve-request (req)
  "Return a copy of REQ with all {{variables}} interpolated."
  (let ((env-data (dothttp--load-env-files))
        (resolved (copy-sequence req)))
    (plist-put resolved :url (dothttp--interpolate (plist-get req :url) env-data))
    (plist-put resolved :body (dothttp--interpolate (plist-get req :body) env-data))
    (plist-put resolved :headers
               (mapcar (lambda (h)
                         (cons (car h) (dothttp--interpolate (cdr h) env-data)))
                       (plist-get req :headers)))
    resolved))


;;; Curl Command Builder

(defun dothttp--header-args (headers)
  "Return the -H arguments of curl and grpcurl for HEADERS.
HEADERS is an alist of (NAME . VALUE)."
  (mapcan (lambda (header)
            (list "-H" (format "%s: %s" (car header) (cdr header))))
          headers))

(defun dothttp--build-curl-args (req)
  "Return the curl arguments for resolved request REQ."
  (let ((body (plist-get req :body)))
    `("-s" "-i" "-X" ,(plist-get req :method)
      ,@(unless (alist-get 'no-redirect (plist-get req :meta)) '("-L"))
      "-m" ,(number-to-string dothttp-timeout)
      ,@(dothttp--header-args (plist-get req :headers))
      ;; Not -d: it reads a body that starts with @ as a file name.
      ,@(and body (list "--data-raw" body))
      ,(plist-get req :url))))



;;; Response Processing

(defun dothttp--response-buffer-name ()
  "Return the per-project response buffer name."
  (project-prefixed-buffer-name "dothttp-response"))

(defun dothttp--last-header-block (headers)
  "Return the header block of the last response in HEADERS."
  (let ((pos (cl-search "\n\n" headers :from-end t)))
    (if pos (substring headers (+ pos 2)) headers)))

(defun dothttp--extract-content-type (block)
  "Return the Content-Type in header BLOCK, or nil."
  (let ((case-fold-search t))
    (when (string-match "^content-type:\\s-*\\([^\n;]+\\)" block)
      (string-trim (downcase (match-string 1 block))))))

(defun dothttp--split-response (output)
  "Split HTTP response OUTPUT into (HEADERS . BODY).
HEADERS has the header blocks of all responses, including redirects."
  (let ((pos 0) header-end)
    ;; The body can contain blank lines: stop at the first block that
    ;; does not start with "HTTP/".
    (while (and (eq t (compare-strings "HTTP/" nil nil output pos (+ pos 5)))
                (string-match "\r?\n\r?\n" output pos))
      (setq header-end (match-beginning 0)
            pos (match-end 0)))
    (if header-end
        (cons (substring output 0 header-end)
              (substring output pos))
      (cons nil output))))

(defun dothttp--response-mode (content-type action raw-p exit-code)
  "Return the major mode for a response.
CONTENT-TYPE, ACTION, RAW-P and EXIT-CODE select it."
  (cond
   ((or (not (zerop exit-code))
        (member action '("describe" "list")))
    #'fundamental-mode)
   (raw-p #'json-ts-mode)
   ((null content-type) #'fundamental-mode)
   ((string-match-p "json\\|javascript" content-type) #'json-ts-mode)
   ((string-match-p "xml" content-type) #'xml-mode)
   ((string-match-p "html" content-type) #'html-mode)
   (t #'fundamental-mode)))

(defun dothttp--format-header-line (status elapsed body exit-code)
  "Return the header line for STATUS, ELAPSED time, BODY and EXIT-CODE."
  (let* ((status-code (when (and status
                                 (string-match "\\`HTTP/[0-9.]+ \\([0-9]+\\)" status))
                        (string-to-number (match-string 1 status))))
         (status-face (cond
                       ((not (zerop exit-code)) 'error)
                       ((null status-code) 'success)
                       ((< status-code 300) 'success)
                       ((< status-code 400) 'warning)
                       (t 'error))))
    (list " "
          (propertize (or status "Response") 'face status-face)
          (format " | %dms | %d bytes"
                  (round (* elapsed 1000))
                  (if body (string-bytes body) 0)))))

(defvar-keymap dothttp-response-mode-map
  "q" #'quit-window)

(define-minor-mode dothttp-response-mode
  "Minor mode for the dothttp response buffer.")

(defun dothttp--display-response-buffer (buffer)
  "Display BUFFER in a side window; return the window."
  (display-buffer buffer `(display-buffer-in-side-window
                           ,@dothttp-response-display-alist)))

(defun dothttp--insert-commented (&rest strings)
  "Insert STRINGS and comment them out, if the mode has comments."
  (let ((start (point)))
    (apply #'insert strings)
    (when comment-start
      (comment-region start (point)))))

(defun dothttp--display-response (req output elapsed exit-code)
  "Display response OUTPUT for resolved REQ in the response buffer."
  (let* ((method (plist-get req :method))
         (url (plist-get req :url))
         (backend (alist-get method dothttp-backend-alist nil nil #'string=))
         (raw-p (and backend (plist-get backend :raw-response)))
         (split (if raw-p (cons nil output) (dothttp--split-response output)))
         (headers (and (car split) (string-replace "\r" "" (car split))))
         (body (cdr split))
         (block (and headers (dothttp--last-header-block headers)))
         (status (and block (string-match "\\`HTTP/.*" block)
                      (match-string 0 block)))
         (content-type (and block (dothttp--extract-content-type block)))
         (action (alist-get 'action (plist-get req :meta)))
         (mode (if (> (length body) dothttp-large-response-threshold)
                   #'fundamental-mode
                 (dothttp--response-mode content-type action raw-p exit-code)))
         (buf (get-buffer-create (plist-get req :response-buffer)))
         (jq-output (when (and body (zerop exit-code)
                               (or (plist-get req :jq-expr)
                                   (plist-get req :jq-set)))
                      (require 'dothttp-jq)
                      (dothttp-jq-process req body))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        ;; Mode hooks can be slow: do not run them again.
        (unless (and (eq major-mode mode) dothttp-response-mode)
          (funcall mode)
          (dothttp-response-mode))
        (when (fboundp 'evil-local-set-key)
          (evil-local-set-key 'normal "q" #'quit-window))
        (dothttp--insert-commented method " " url "\n")
        (when (plist-get req :show-request)
          (apply #'dothttp--insert-commented
                 (mapcar (pcase-lambda (`(,name . ,value))
                           (format "%s: %s\n" name value))
                         (plist-get req :headers)))
          (when (plist-get req :body)
            (insert "\n" (plist-get req :body) "\n")))
        (insert "\n")
        (when headers
          (dothttp--insert-commented headers "\n")
          (insert "\n"))
        (when body
          (let ((body-start (point)))
            (insert body)
            (when (and (string-match-p "\\`\\s-*[{[]" body)
                       (eq mode #'json-ts-mode))
              ;; The text is new: skip the diff in `replace-region-contents'.
              (let ((json-pretty-print-max-secs 0))
                (ignore-errors
                  (json-pretty-print body-start (point-max)))))))
        (unless (eq (char-before (point-max)) ?\n)
          (goto-char (point-max))
          (insert "\n"))
        (goto-char (point-max))
        (pcase-dolist (`(,comment . ,result) jq-output)
          (insert "\n")
          (dothttp--insert-commented comment "\n")
          (when result
            (insert result "\n")))
        (goto-char (point-min))
        (setq-local header-line-format
                    (dothttp--format-header-line status elapsed body exit-code))
        (setq buffer-read-only t)))
    (dothttp--display-response-buffer buf)))


;;; Async Execution

(defun dothttp--send (req)
  "Send resolved request REQ asynchronously."
  (let* ((req (append (list :response-buffer (dothttp--response-buffer-name)) req))
         (method (plist-get req :method))
         (backend (alist-get method dothttp-backend-alist nil nil #'string=))
         (executable (if backend
                         (symbol-value (plist-get backend :executable))
                       dothttp-curl-executable))
         (url (plist-get req :url))
         (name (plist-get req :name))
         (args (if backend
                   (funcall (plist-get backend :build-args) req)
                 (dothttp--build-curl-args req)))
         (source-buf (current-buffer))
         (start-time (current-time)))
    (unless (executable-find executable)
      (user-error "Executable not found: %s" executable))
    (when (or (plist-get req :jq-expr) (plist-get req :jq-set))
      (require 'dothttp-jq)
      (unless (executable-find dothttp-jq-executable)
        (user-error "Executable not found: %s" dothttp-jq-executable)))
    (message "dothttp: sending %s %s..." method url)
    (let ((output-buf (generate-new-buffer " *dothttp-output*")))
      (setq dothttp--current-process
            (make-process
             :name (format "dothttp: %s %s" method (or name url))
             :buffer output-buf
             :command (cons executable args)
             :connection-type 'pipe
             :sentinel
             (lambda (proc _event)
               (when (memq (process-status proc) '(exit signal))
                 (when (buffer-live-p source-buf)
                   (with-current-buffer source-buf
                     (setq dothttp--current-process nil)))
                 (if (process-get proc 'dothttp-cancelled)
                     (kill-buffer output-buf)
                   (let* ((elapsed (float-time (time-since start-time)))
                          (output (with-current-buffer output-buf
                                    (buffer-string)))
                          (exit-code (process-exit-status proc)))
                     (kill-buffer output-buf)
                     (dothttp--display-response req output elapsed exit-code)
                     (if (zerop exit-code)
                         (message "dothttp: %s — done (%.2fs)"
                                  (or name "Request") elapsed)
                       (message "dothttp: %s — failed (exit %d, %.2fs)"
                                (or name "Request") exit-code elapsed)))))))))))


;;; Interactive Commands

;;;###autoload
(defun dothttp-send-request (show-request)
  "Send request at point.  With SHOW-REQUEST prefix arg, include request in output."
  (interactive "P")
  (when (and dothttp--current-process (process-live-p dothttp--current-process))
    (unless (y-or-n-p (format "Request `%s' is running.  Cancel it?"
                              (process-name dothttp--current-process)))
      (user-error "Aborted"))
    (dothttp-kill-request))
  (let ((req (dothttp--resolve-request (dothttp--parse-request-at-point))))
    (when show-request
      (setq req (plist-put req :show-request t)))
    (dothttp--send req)))

(defun dothttp-kill-request ()
  "Cancel the running request."
  (interactive)
  (if (and dothttp--current-process (process-live-p dothttp--current-process))
      (progn
        (process-put dothttp--current-process 'dothttp-cancelled t)
        (delete-process dothttp--current-process)
        (setq dothttp--current-process nil)
        (message "dothttp: request cancelled"))
    (message "dothttp: no running request")))

(defun dothttp-select-environment ()
  "Select or clear the active environment."
  (interactive)
  (let* ((envs (dothttp--env-names))
         (env (completing-read
               (if dothttp--current-environment
                   (format "Environment (current: %s, empty to clear): "
                           dothttp--current-environment)
                 "Environment: ")
               envs nil nil)))
    (setq dothttp--current-environment (unless (string-empty-p env) env))
    (force-mode-line-update)
    (if dothttp--current-environment
        (message "dothttp: environment set to '%s'" dothttp--current-environment)
      (message "dothttp: environment cleared"))))

(defun dothttp-next-request (&optional n)
  "Move to the start of the next request.
With prefix argument N, move to the Nth next request; a negative N
moves backward."
  (interactive "p")
  (setq n (or n 1))
  (if (> n 0) (end-of-line) (beginning-of-line))
  (if (re-search-forward dothttp--method-re nil t n)
      (goto-char (match-beginning 0))
    (goto-char (if (> n 0) (point-max) (point-min)))
    (message "No more requests")))

(defun dothttp-previous-request (&optional n)
  "Move to the start of the previous request.
With prefix argument N, move to the Nth previous request."
  (interactive "p")
  (dothttp-next-request (- (or n 1))))

(defvar-keymap dothttp-navigation-repeat-map
  :doc "Repeat map for request navigation."
  :repeat t
  "n" #'dothttp-next-request
  "p" #'dothttp-previous-request)

(defun dothttp-show-response ()
  "Display the response buffer."
  (interactive)
  (if-let* ((buf (get-buffer (dothttp--response-buffer-name)))
            (win (dothttp--display-response-buffer buf)))
      (select-window win)
    (message "No response buffer")))

(defun dothttp-clear-variables ()
  "Clear all global variables set by jq-set."
  (interactive)
  (clrhash dothttp--global-variables)
  (message "dothttp: global variables cleared"))

(provide 'dothttp)
;;; dothttp.el ends here
