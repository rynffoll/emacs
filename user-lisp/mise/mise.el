;;; mise.el --- Support for mise  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "32.1"))
;; Keywords: tools

;;; Commentary:

;; Definitions shared by `mise-mode' and `mise-env'.

;;; Code:

(defgroup mise nil
  "Support for mise."
  :group 'tools)

(defcustom mise-program "mise"
  "Name of the mise program."
  :type 'string)

;; See https://mise.jdx.dev/configuration.html#mise-toml
;;;###autoload
(defconst mise-config-wildcards
  '("mise*.toml" ".mise*.toml" ".config/mise*.toml"
    "mise/config*.toml" ".mise/config*.toml" ".config/mise/config*.toml"
    "mise/conf.d/*.toml" ".mise/conf.d/*.toml" ".config/mise/conf.d/*.toml")
  "Wildcards for the mise config files of a project.")

;;;###autoload
(defconst mise-config-regexp
  (concat "/\\(?:"
          (mapconcat (lambda (wildcard)
                       (string-replace "\\*" "[^/]*" (regexp-quote wildcard)))
                     mise-config-wildcards "\\|")
          "\\)\\'")
  "Regexp that matches the absolute names of mise config files.")

;;;###autoload
(add-to-list 'auto-mode-alist (cons mise-config-regexp 'mise-mode))

(provide 'mise)
;;; mise.el ends here
