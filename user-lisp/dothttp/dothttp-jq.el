;;; dothttp-jq.el --- jq response processing for dothttp  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;;; Commentary:

;; Process HTTP/gRPC responses with jq expressions.
;; Supports `> jq EXPR' for filtering and `> jq-set VAR EXPR' for
;; storing results as global variables.

;;; Code:

(require 'dothttp nil t)


;;; Customization

(defcustom dothttp-jq-executable "jq"
  "Path to jq executable."
  :group 'dothttp
  :type 'string)


;;; Processing

(defun dothttp-jq--run (body expr &rest flags)
  "Run jq EXPR on BODY with FLAGS.
Return (t . OUTPUT) on success, or (nil . ERROR-MESSAGE)."
  (let ((stderr (make-temp-file "dothttp-jq")))
    (unwind-protect
        (with-temp-buffer
          (insert body)
          (let ((status (apply #'call-process-region (point-min) (point-max)
                               dothttp-jq-executable t (list t stderr) nil
                               `(,@flags ,expr))))
            (if (eql status 0)
                (cons t (string-remove-suffix "\n" (buffer-string)))
              (erase-buffer)
              (insert-file-contents stderr)
              (cons nil (format "jq error (%s): %s"
                                status (string-trim (buffer-string)))))))
      (delete-file stderr))))

(defun dothttp-jq-process (req body)
  "Apply the jq directives of REQ to response BODY.
Store the `jq-set' result as a global variable.  Return a list
of (COMMENT . RESULT), one for each directive.  RESULT is nil when
there is nothing to show outside the comment."
  (let ((expr (plist-get req :jq-expr))
        (jq-set (plist-get req :jq-set))
        results)
    (when expr
      (pcase-let ((`(,ok . ,output) (dothttp-jq--run body expr))
                  (label (format "jq %s" expr)))
        (push (if ok
                  (cons label output)
                (list (concat label "\n" output)))
              results)))
    (when jq-set
      (pcase-let* ((`(,var . ,set-expr) jq-set)
                   (`(,ok . ,output) (dothttp-jq--run body set-expr "-r" "-c")))
        (push (list
               (format "jq-set %s %s\n%s" var set-expr
                       (cond
                        ((not ok) output)
                        ((member output '("" "null"))
                         (format "no value, %s not changed" var))
                        ((string-search "\n" output)
                         (format "multiple lines, %s not changed" var))
                        (t (puthash var output dothttp--global-variables)))))
              results)))
    (nreverse results)))

(provide 'dothttp-jq)
;;; dothttp-jq.el ends here
