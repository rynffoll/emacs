;;; mise-env-ghostel.el --- ghostel support for mise-env  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;;; Commentary:

;; Give programs in ghostel terminals the mise variables of their
;; directory.  ghostel starts local processes in its native module,
;; where the advice of `mise-env-mode' has no effect.

;;; Code:

(require 'mise-env)

(defvar ghostel-identity)

;;;###autoload
(defun mise-env-ghostel ()
  "Add the mise variables to a new ghostel process.
Skip interactive shells: they load the variables themselves.
For `ghostel-pre-spawn-hook'."
  (when (and mise-env-mode
             (not (eq (alist-get 'kind ghostel-identity) 'term)))
    (setq process-environment (mise-env--environment))))

(provide 'mise-env-ghostel)
;;; mise-env-ghostel.el ends here
