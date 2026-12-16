;;; mise-mode.el --- Major mode for mise config files  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;;; Commentary:

;; `toml-ts-mode' under its own name, so that hooks and Eglot can tell
;; mise config files from other TOML files.

;;; Code:

(require 'mise)
(require 'toml-ts-mode)

;;;###autoload
(define-derived-mode mise-mode toml-ts-mode "Mise"
  "Major mode for mise config files.")

(provide 'mise-mode)
;;; mise-mode.el ends here
