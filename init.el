;;; init.el --- Initialization -*- lexical-binding: t; no-byte-compile: t -*-

(setq user-full-name "Ruslan Kamashev"
      user-login-name "rynffoll"
      user-mail-address "rynffoll@gmail.com")

(use-package use-package
  :ensure nil
  :init
  (setq use-package-always-defer t)
  (setq use-package-always-ensure t)
  (setq use-package-hook-name-suffix nil)
  (setq use-package-enable-imenu-support t)
  (setq use-package-compute-statistics t)
  (setq use-package-expand-minimally t))

(use-package package
  :ensure nil
  :init
  (setq package-review-policy (not noninteractive))
  (setq package-retention-policy t)
  (setq package-archives
        '(("gnu"             . "https://elpa.gnu.org/packages/")
          ("nongnu"          . "https://elpa.nongnu.org/nongnu/")
          ("melpa-releases"  . "https://releases.melpa.org/packages/")
          ("gnu-devel"       . "https://elpa.gnu.org/devel/")
          ("nongnu-devel"    . "https://elpa.nongnu.org/nongnu-devel/")
          ("melpa-snapshots" . "https://snapshots.melpa.org/packages/"))))

(use-package gnu-elpa-keyring-update)

(use-package try)

(defgroup +feature-flags nil
  "Feature flags for this configuration."
  :group 'convenience)

(defcustom +with-evil t
  "Enable Evil integration."
  :type 'boolean
  :group '+feature-flags)

(defcustom +with-icons t
  "Enable icon integrations."
  :type 'boolean
  :group '+feature-flags)

(use-package emacs
  :ensure nil
  :init
  (setq confirm-kill-emacs 'y-or-n-p))

(use-package compile
  :ensure nil
  :init
  (setq compilation-scroll-output 'first-error))

(use-package ansi-color
  :disabled ;; replaced by ghostel
  :ensure nil
  :hook
  (compilation-filter-hook . ansi-color-compilation-filter))

(use-package time
  :ensure nil
  :init
  (setq zoneinfo-style-world-list
        '(("America/Mexico_City" "🇲🇽 Mexico City")
          ("America/Bagota"      "🇨🇴 Bogota")
          ("UTC"                 "🕒 UTC")
          ("Europe/Madrid"       "🇪🇸 Barcelona")
          ("Europe/Moscow"       "🇷🇺 Moscow")
          ("Asia/Nicosia"        "🇨🇾 Cyprus")
          ("Asia/Yerevan"        "🇦🇲 Yerevan")
          ("Asia/Almaty"         "🇰🇿 Almaty")))
  (setq world-clock-time-format "%z %R	%a %d %b (%Z)")
  (setq world-clock-sort-order "%FT%T"))

(use-package calendar
  :ensure nil
  :init
  (setq calendar-date-style 'iso)
  (setq calendar-week-start-day 1))

(use-package gcmh
  :unless (fboundp 'igc-info) ;; Emacs 32?
  :init
  (setq gcmh-idle-delay 'auto)
  (setq gcmh-auto-idle-delay-factor 10)
  (setq gcmh-high-cons-threshold (* 64 1024 1024)) ;; 64mb
  :hook
  (emacs-startup-hook . gcmh-mode))

(use-package async
  :hook
  (after-init-hook . async-bytecomp-package-mode)
  (dired-mode-hook . dired-async-mode))

(use-package server
  :ensure nil
  :hook
  (after-init-hook . server-start))

(use-package repeat
  :ensure nil
  :hook
  (after-init-hook . repeat-mode))

(use-package which-key
  :ensure nil
  :init
  (setq which-key-popup-type 'minibuffer)
  (setq which-key-dont-use-unicode nil)
  :hook
  (after-init-hook . which-key-mode))

(use-package evil
  :if +with-evil
  :demand
  :preface
  (defun +save-and-kill-buffer ()
    (interactive)
    (save-buffer)
    (kill-buffer))
  (defun +evil-hide-cursor ()
    "Hide evil's cursors in the current buffer.
For mode hooks of buffers that do not show point."
    (setq-local evil-normal-state-cursor '(nil)
                evil-motion-state-cursor '(nil)
                evil-emacs-state-cursor  '(nil)
                evil-collection-ultra-scroll-hide-cursor-states nil))
  :init
  (setq evil-want-keybinding nil)
  (setq evil-motion-state-cursor 'box)  ;; █
  (setq evil-visual-state-cursor 'box)  ;; █
  (setq evil-normal-state-cursor 'box)  ;; █
  (setq evil-insert-state-cursor 'bar)  ;; ⎸
  (setq evil-emacs-state-cursor  'hbar) ;; _
  (setq evil-symbol-word-search t)
  ;; (setq evil-move-beyond-eol nil)
  ;; (setq evil-move-cursor-back t)
  (setq evil-undo-system 'undo-redo)
  :config
  (evil-ex-define-cmd "q"  'kill-current-buffer)
  (evil-ex-define-cmd "wq" '+save-and-kill-buffer)
  (evil-mode t))

(use-package general
  :config
  (general-create-definer +leader-def
    :states '(normal visual insert emacs motion)
    :keymaps 'override
    :prefix "SPC"
    :global-prefix "M-SPC")
  (general-create-definer +local-leader-def
    :states '(normal visual insert emacs motion)
    :keymaps 'override
    :prefix "SPC m"
    :global-prefix "M-SPC m")
  (+leader-def
    ""    '(nil :wk "leader")

    ":"   'execute-extended-command
    "."   'find-file
    ","   'switch-to-buffer

    "0"   'dired-side-jump
    "1"   'winum-select-window-1
    "2"   'winum-select-window-2
    "3"   'winum-select-window-3
    "4"   'winum-select-window-4
    "5"   'winum-select-window-5
    "6"   'winum-select-window-6
    "7"   'winum-select-window-7
    "8"   'winum-select-window-8
    "9"   'winum-select-window-9

    "b"   '(:ignore t :wk "buffer")
    "bb"  'switch-to-buffer
    "bk"  'kill-current-buffer
    "bK"  'kill-buffer-and-window
    "bn"  'evil-buffer-new
    "br"  'revert-buffer
    "bR"  'rename-buffer
    "bs"  'scratch-buffer
    "bl"  'list-buffers
    "bi"  'ibuffer

    "c"   '(:ignore t :wk "code")
    "c="  'apheleia-format-buffer

    "d"   '(:keymap dape-global-map :package dape :wk "debug")

    "e"   '(:ignore t :wk "emacs")
    "ed"  'iqa-find-user-init-directory
    "ee"  'iqa-find-user-init-file
    "ec"  'iqa-find-user-custom-file
    "er"  'iqa-reload-user-init-file
    "eR"  'restart-emacs

    "f"   '(:ignore t :wk "file")
    "fl"  'find-library
    "fr"  'recentf-open-files
    "ft"  'dired-side-toggle
    "ff"  'dired-side-follow-file
    "fR"  'crux-rename-file-and-buffer
    "fD"  'crux-delete-file-and-buffer
    "fg"  'magit-file-dispatch

    "F"   '(:ignore t :wk "frame")
    "Ff"  'select-frame-by-name
    "Fn"  'make-frame-command
    "Fc"  'delete-frame
    "FC"  'delete-other-frames
    "Fo"  'other-frame
    "Fb"  'switch-to-buffer-other-frame
    "FM"  'toggle-frame-maximized
    "FF"  'toggle-frame-fullscreen
    "F["  'ns-prev-frame
    "F]"  'ns-next-frame

    "g"   '(:ignore t :wk "git")
    "g."  'magit-dispatch
    "gf"  'magit-file-dispatch
    "gg"  'magit-status
    "g SPC" 'popbuf-frame-magit-status
    "gL"  'git-link-dispatch
    "gt"  'git-timemachine

    "h"   '(:keymap help-map :package help :wk "help")

    "i"   '(:ignore t :wk "insert")
    "it"  'tempel-insert

    "j"   '(:ignore t :wk "jump") ;; TODO: goto-map (M-g)
    "ji"  'imenu
    "jc"  'avy-goto-char
    "jw"  'avy-goto-word-0
    "jW"  'avy-goto-word-1
    "jl"  'avy-goto-line
    "jL"  'avy-goto-end-of-line

    "o"   '(:ignore t :wk "open")
    "oc"  'customize-group
    "ol"  'link-hint-open-link
    "ot"  'ghostel
    "op"  'proced
    "or"  '+rebased
    "oa"  'org-agenda
    "ox"  'org-capture

    "p"   '(:keymap project-prefix-map :package project :wk "project")

    "s"   '(:ignore t :wk "search") ;; TODO: search-map (M-s)
    "sb"  'consult-line
    "sg"  'consult-ripgrep

    "S"   '(:ignore t :wk "session")
    "Ss"  'desktop-save-in-desktop-dir
    "Sr"  'desktop-read

    "TAB" '(:keymap tab-prefix-map :wk "tab-bar")

    "SPC"     '(:ignore t :wk "popbuf")
    "SPC a"   '+popbuf-frame-tab-bar-tree-agents
    "SPC g"   'popbuf-frame-magit-status
    "SPC TAB" '+popbuf-frame-tab-bar-tree

    "t"   '(:ignore t :wk "toggle")
    "tc"  'colorful-mode
    "tf"  'focus-mode
    "ti"  'highlight-indent-guides-mode
    "tl"  'hl-line-mode
    "tL"  'global-hl-line-mode
    "tn"  'display-line-numbers-mode
    "ts"  'jinx-mode
    "tt"  'load-theme
    "tT"  'toggle-truncate-lines
    "tw"  'whitespace-mode
    "tz"  'olivetti-mode
    "tb"  'breadcrumb-mode
    "tM"  'mode-line-invisible-mode
    )
  (+local-leader-def
    ""    '(nil :wk "local leader")))

(use-package evil-collection
  :if +with-evil
  :demand
  :after evil
  :general
  ( :keymaps 'evil-collection-unimpaired-mode-map :states 'normal
    "[d"    'diff-hl-previous-hunk
    "]d"    'diff-hl-next-hunk
    "[ TAB" 'tab-previous
    "] TAB" 'tab-next)
  :init
  (setq evil-collection-binding-overrides
        '((repl-submit  :state insert)
          (repl-newline :state normal)))
  (setq evil-collection-magit-want-horizontal-movement t)
  :config
  (evil-collection-init))

(use-package evil-commentary
  :if +with-evil
  :hook
  (after-init-hook . evil-commentary-mode))

(use-package evil-surround
  :if +with-evil
  :hook
  (after-init-hook . global-evil-surround-mode))

(use-package evil-org
  :if +with-evil
  :init
  (setq evil-org-key-theme '(todo textobjects insert navigation heading))
  :hook
  (org-mode-hook . evil-org-mode))

(use-package evil-org-agenda
  :if +with-evil
  :ensure evil-org
  :demand
  :after org-agenda
  :config
  (evil-org-agenda-set-keys))

(use-package evil-mc
  :if +with-evil
  :hook
  (after-init-hook . global-evil-mc-mode))

(use-package evil-terminal-cursor-changer
  :if +with-evil
  :unless (display-graphic-p)
  :init
  (setq evil-terminal-cursor-changer-use-color t)
  (setq evil-terminal-cursor-changer-use-blink nil)
  :hook
  (after-init-hook . evil-terminal-cursor-changer-activate))

(use-package mule
  :ensure nil
  :init
  (setq default-input-method 'russian-computer))

(use-package char-fold
  :ensure nil
  :init
  (setq char-fold-symmetric t)
  (setq search-default-mode #'char-fold-to-regexp))

(use-package reverse-im
  :general
  (evil-normal-state-map "C-х" 'evil-force-normal-state)
  (evil-insert-state-map "C-х" 'evil-normal-state)
  (evil-visual-state-map "C-х" 'evil-exit-visual-state)
  :init
  (setq reverse-im-cache-file (locate-user-emacs-file "reverse-im-cache.el"))
  (setq reverse-im-char-fold t)
  (setq reverse-im-read-char-advice-function #'reverse-im-read-char-exclude)
  (setq reverse-im-input-methods '("russian-computer"))
  :hook
  (after-init-hook . reverse-im-mode))

(use-package free-keys)

(use-package xt-mouse
  :unless (display-graphic-p)
  :ensure nil
  :hook
  (after-init-hook . xterm-mouse-mode))

(use-package disp-table
  :ensure nil
  :config
  (standard-display-unicode-special-glyphs)
  ;; Invisible lines indicator (ellipsis): ... -> …
  (set-display-table-slot standard-display-table
                          'selective-display (vector (make-glyph-code ?… 'shadow)))
  ;; Page delimiter (form feed): ^L -> ───
  (aset standard-display-table
        ?\f (make-vector (default-value 'fill-column) (make-glyph-code ?─ 'shadow)))
  :hook
  (after-init-hook . prettify-special-glyphs-mode))

(use-package system-taskbar
  :ensure nil
  :hook
  (after-init-hook . system-taskbar-mode))

(use-package macos-notifications
  :vc (:url "https://github.com/dakra/macos-notifications" :rev :newest)
  :if (featurep 'ns))

(use-package emacs
  :ensure nil
  :init
  (setq scroll-preserve-screen-position t)
  (setq scroll-conservatively 10) ;; recenter past 10 lines
  (setq hscroll-step 1)
  (setq fast-but-imprecise-scrolling t)
  (setq redisplay-skip-fontification-on-input t))

(use-package ultra-scroll
  :if (display-graphic-p)
  :hook
  (after-init-hook . ultra-scroll-mode))

(use-package mouse
  :ensure nil
  :hook
  (after-init-hook . context-menu-mode))

(use-package ligature
  :if (display-graphic-p)
  :config
  (ligature-set-ligatures
   'prog-mode
   '("|||>" "<|||" "<==>" "<!--" "####" "~~>" "***" "||=" "||>"
     ":::" "::=" "=:=" "===" "==>" "=!=" "=>>" "=<<" "=/=" "!=="
     "!!." ">=>" ">>=" ">>>" ">>-" ">->" "->>" "-->" "---" "-<<"
     "<~~" "<~>" "<*>" "<||" "<|>" "<$>" "<==" "<=>" "<=<" "<->"
     "<--" "<-<" "<<=" "<<-" "<<<" "<+>" "</>" "###" "#_(" "..<"
     "..." "+++" "/==" "///" "_|_" "www" "&&" "^=" "~~" "~@" "~="
     "~>" "~-" "**" "*>" "*/" "||" "|}" "|]" "|=" "|>" "|-" "{|"
     "[|" "]#" "::" ":=" ":>" ":<" "$>" "==" "=>" "!=" "!!" ">:"
     ">=" ">>" ">-" "-~" "-|" "->" "--" "-<" "<~" "<*" "<|" "<:"
     "<$" "<=" "<>" "<-" "<<" "<+" "</" "#{" "#[" "#:" "#=" "#!"
     "##" "#(" "#?" "#_" "%%" ".=" ".-" ".." ".?" "+>" "++" "?:"
     "?=" "?." "??" ";;" "/*" "/=" "/>" "//" "__" "~~" "(*" "*)"
     "\\\\" "://"))
  :hook
  (after-init-hook . global-ligature-mode))

(use-package show-font)

(use-package nerd-icons
  :if +with-icons
  :config
  (when (and (display-graphic-p)
             (not (member "Symbols Nerd Font Mono" (font-family-list))))
    (nerd-icons-install-fonts)))

(use-package bindings
  :ensure nil
  :init
  ;; (setq mode-line-right-align-edge 'right-fringe)
  (setq mode-line-collapse-minor-modes t)
  (setq mode-line-percent-position nil) ;; move percent to `mode-line-position-column-line-format'
  ;; (setq mode-line-position-column-line-format '("%l:%c:%p"))
  ;; (setq mode-line-position-column-line-format '("%l:%c:" (-3 "%p")))
  (setq mode-line-position-column-line-format '("%l:%c"))
  ;; (setq mode-line-compact t) ;; breaks right-align spacing
  (setq mode-line-modes-delimiters nil)
  )

(use-package doom-modeline
  :disabled ;; replaced by modeline-x
  :init
  (setq doom-modeline-icon +with-icons)
  (setq doom-modeline-modal-icon +with-icons)
  (setq doom-modeline-buffer-encoding 'nondefault)
  (setq doom-modeline-buffer-file-name-style 'buffer-name)
  (setq doom-modeline-check 'simple)
  (setq doom-modeline-unicode-number nil)
  (setq doom-modeline-workspace-name nil)
  ;; :hook
  ;; (after-init-hook . doom-modeline-mode)
  )

(use-package modeline-x
  :ensure nil
  :demand t
  :init
  (setq-default mode-line-format
                '("%e"
                  popbuf-frame-mode-line-format
                  popbuf-side-mode-line-format
                  " "
                  ;; (winum-mode modeline-x-winum)
                  (winum-mode modeline-x-winum-icon)
                  " "
                  ;; (evil-mode modeline-x-evil-state-tag)
                  (evil-mode modeline-x-evil-state-icon)
                  " "
                  modeline-x-buffer-identification
                  " "
                  modeline-x-position
                  " "
                  mode-line-format-right-align
                  modeline-x-debug
                  " "
                  modeline-x-misc-info
                  (flymake-mode modeline-x-flymake)
                  " "
                  (vc-mode modeline-x-vc)
                  " "
                  modeline-x-major-mode-icon
                  " "
                  mode-line-modes))
  :config
  (modeline-x-reset))

(use-package emacs
  :ensure nil
  :preface
  (defun +format-input-method ()
    (when-let* ((im (cond
                     (current-input-method
                      current-input-method-title)
                     ((and (bound-and-true-p evil-local-mode)
                           (bound-and-true-p evil-input-method))
                      ;; (INPUT-METHOD LANGUAGE-ENV ACTIVATE-FUNC TITLE DESCRIPTION ARGS...)
                      ;; (0            1            2             3     4           5   ...)
                      (nth 3 (assoc evil-input-method input-method-alist))))))
      (concat " " (propertize im 'face 'bold) " ")))
  :config
  (add-to-list 'global-mode-string '(:eval (+format-input-method))))

(use-package breadcrumb
  :hook
  (after-init-hook . breadcrumb-mode))

(use-package spacious-padding
  :if (display-graphic-p))

(use-package olivetti
  :init
  (setq olivetti-body-width 0.6))

(use-package blinker
  :ensure nil
  :init
  (setq blinker-blend 0.2))

(defun +custom-faces (&rest _)
  "Reapply custom face attributes after theme load."
  (custom-set-faces
   `(mode-line
     ((t (:height 0.9 :box (:line-width 3 :style nil :color ,(face-attribute 'mode-line :background nil 'default))))))
   `(mode-line-active
     ((t (:height 0.9 :box (:line-width 3 :style nil :color ,(face-attribute 'mode-line-active :background nil 'default))))))
   `(mode-line-inactive
     ((t (:height 0.9 :box (:line-width 3 :style nil :color ,(face-attribute 'mode-line-inactive :background nil 'default))))))
   ;; do not change header-line height because it breaks alignment in proced, profile-report, etc.
   ;; '(header-line                    ((t (:height 0.9))))
   ;; '(header-line-inactive           ((t (:height 0.9))))
   '(evil-ex-substitute-matches     ((t (:inherit diff-removed :foreground unspecified :background unspecified :strike-through t))))
   '(evil-ex-substitute-replacement ((t (:inherit diff-added   :foreground unspecified :background unspecified :underline nil))))
   '(diredfl-dir-name               ((t (:bold t))))
   '(tab-line-tab-special           ((t (:slant normal))))
   '(vundo-highlight                ((t (:inherit success :foreground unspecified))))
   '(vundo-last-saved               ((t (:inherit error   :foreground unspecified))))
   '(vundo-saved                    ((t (:inherit warning :foreground unspecified))))
   '(eros-result-overlay-face       ((t (:inherit shadow :box t))))
   '(cider-result-overlay-face      ((t (:inherit shadow :box t))))
   '(org-tag                        ((t (:inherit shadow :foreground unspecified :background unspecified :bold nil))))
   ;; '(org-block-begin-line           ((t (:underline nil))))
   ;; '(org-block-end-line             ((t (:overline nil))))
   '(dape-breakpoint-face           ((t (:inherit error))))
   ))

(add-hook 'enable-theme-functions #'+custom-faces)

(use-package modus-themes
  ;; :ensure nil
  :init
  (setq modus-themes-bold-constructs t)
  (setq modus-themes-italic-constructs t)
  (setq modus-themes-common-palette-overrides
        '(;; (bg-region bg-cyan-intense)
          ;; (cursor fg-main)
          (fg-region unspecified)
          (bg-prose-block-delimiter bg-inactive)
          (fg-prose-block-delimiter fg-dim)
          (bg-prose-block-contents bg-dim)
          (fringe unspecified)
          (border-mode-line-active unspecified)
          (border-mode-line-inactive unspecified)
          )))

(use-package modus-catppuccin
  :vc (:url "https://gitlab.com/magus/modus-catppuccin.git" :rev :newest))

(use-package ef-themes)

(use-package doric-themes)

(use-package doom-themes
  :config
  (doom-themes-org-config))

(setq +theme-alist '((default . modus-operandi-tinted)
                     (light   . modus-operandi-tinted)
                     (dark    . ef-dream)))

(defun +theme-change (appearance)
  "Load theme, taking current system APPEARANCE into consideration."
  (when-let* ((theme (alist-get appearance +theme-alist)))
    (mapc #'disable-theme custom-enabled-themes)
    (load-theme theme :no-confirm)))

(defun +theme-toggle ()
  "Toggle between light and dark themes."
  (interactive)
  (if (memq (alist-get 'dark +theme-alist) custom-enabled-themes)
      (+theme-change 'light)
    (+theme-change 'dark)))

(if (and (display-graphic-p)
         (eq window-system 'ns)
         (boundp 'ns-system-appearance-change-functions))
    (add-hook 'ns-system-appearance-change-functions #'+theme-change)
  (load-theme (alist-get 'default +theme-alist) :no-confirm))

(use-package frame
  :ensure nil
  :preface
  (defun +reset-frame-parameters ()
    "Reset frame parameters to default values."
    (interactive)
    (modify-frame-parameters
     nil
     (seq-filter (lambda (param)
                   (memq (car param) '(left top width height)))
                 default-frame-alist)))
  (defun +reset-child-frames (frame)
    "Delete the child frames of FRAME when its `fullscreen' changes.
This is a workaround for packages with child frames, such as corfu and
popbuf-frame.  On macOS, a child frame stays on the Space where it was
made.  After the deletion, the packages make new child frames on the
current Space.

The `+last-fullscreen' parameter of FRAME holds the last known value
of `fullscreen'.  Use this function on `window-size-change-functions'.

Related issues:
- URL `https://github.com/minad/corfu/issues/583'
- URL `https://github.com/minad/corfu/discussions/584'"
    (let ((fullscreen (frame-parameter frame 'fullscreen)))
      (unless (equal fullscreen (frame-parameter frame '+last-fullscreen))
        (set-frame-parameter frame '+last-fullscreen fullscreen)
        (dolist (child (frame-list))
          (when (eq (frame-parent child) frame)
            (delete-frame child))))))
  :init
  (setq window-divider-default-right-width 1)
  :config
  (blink-cursor-mode -1)
  :hook
  (after-init-hook . window-divider-mode)
  (window-size-change-functions . +reset-child-frames))

(use-package fringe
  :if (display-graphic-p)
  :ensure nil
  :init
  (setf (cdr (assq 'continuation fringe-indicator-alist))
        '(nil nil) ;; no continuation indicators
        ;; '(nil right-curly-arrow) ;; right indicator only
        ;; '(left-curly-arrow nil) ;; left indicator only
        ;; '(left-curly-arrow right-curly-arrow) ;; default
        ))

(use-package tab-bar
  :ensure nil
  :general
  (tab-prefix-map
   "TAB" 'tab-recent
   "0" 'tab-recent
   "1" 'tab-bar-select-tab
   "2" 'tab-bar-select-tab
   "3" 'tab-bar-select-tab
   "4" 'tab-bar-select-tab
   "5" 'tab-bar-select-tab
   "6" 'tab-bar-select-tab
   "7" 'tab-bar-select-tab
   "8" 'tab-bar-select-tab
   "9" 'tab-last
   "." 'tab-switch
   "n" 'tab-new
   "[" 'tab-previous
   "]" 'tab-next
   ">" 'tab-move
   "<" 'tab-bar-move-tab-backward
   "c" 'tab-close
   "C" 'tab-close-other)
  (evil-window-map
   "u" 'tab-bar-history-back
   "U" 'tab-bar-history-forward)
  :init
  (setq tab-bar-format '(;; tab-bar-separator
                         ;; tab-bar-format-menu-bar
                         tab-bar-theme-separator
                         tab-bar-format-tabs-groups
                         tab-bar-color-bar-separator
                         tab-bar-format-align-right
                         tab-bar-format-global
                         tab-bar-theme-separator))
  (setq tab-bar-close-button-show nil)
  (setq tab-bar-new-tab-choice "*scratch*")
  (setq tab-bar-tab-hints t)
  (setq tab-bar-tab-name-truncated-max 24)
  ;; (setq tab-bar-separator " ")
  (setq tab-bar-separator "")
  (setq tab-bar-auto-width nil)
  (setq tab-bar-tab-name-format-functions
        '(tab-bar-project-tab-name-format-group ; remove the group name (emacs -> main, emacs_PROJ-1 -> PROJ-1)
          tab-bar-tab-name-format-truncated     ; truncate a long tab name, see `tab-bar-tab-name-truncated-max'
          tab-bar-status-tab-name-format        ; add the status indicators after the tab name
          tab-bar-tree-tab-name-format-hints    ; show the tab hints, see `tab-bar-tab-hints'
          tab-bar-tree-tab-name-format-marker   ; show › or ⌵ in the tree, see `tab-bar-tree-fold-markers'
          tab-bar-tab-name-format-close-button  ; show the close button, see `tab-bar-close-button-show'
          tab-bar-theme-tab-name-format-padding ; add the padding, see `tab-bar-theme-tab-name-padding'
          tab-bar-color-bar-tab-name-format     ; add the color bar before the tab name
          tab-bar-tab-name-format-face          ; apply the tab face, see `tab-bar-tab-face-function'
          tab-bar-tab-name-format-mouse-face    ; apply the `mouse-face', see `tab-bar-tab-highlight'
          ))
  :hook
  (after-init-hook . tab-bar-mode)
  (after-init-hook . tab-bar-history-mode))

(use-package tab-bar-project
  :ensure nil
  :init
  (setq tab-bar-project-group-function #'tab-bar-project-group-by-repository)
  :hook
  (after-init-hook . tab-bar-project-mode))

(use-package tab-bar-status
  :ensure nil
  :general
  (tab-prefix-map
   "!" 'tab-bar-status-switch-to-tab
   "*" 'tab-bar-status-toggle)
  :init
  (setq tab-bar-tree-tab-nodes-function #'tab-bar-status-tab-messages)
  :config
  (add-to-list 'global-mode-string 'tab-bar-status-mode-line t)
  :hook
  (tab-bar-status-change-hook . tab-bar-tree-update)
  (tab-bar-status-blink-hook . tab-bar-tree-update-header-line))

(use-package tab-bar-status-system-taskbar
  :ensure nil
  :hook
  (after-init-hook . tab-bar-status-system-taskbar-mode))

(use-package tab-bar-theme
  :ensure nil
  :init
  (setq tab-bar-theme-height 0.9)
  (setq tab-bar-theme-tab-colors t)
  (setq tab-bar-theme-tab-inactive-blend 0.8)
  (setq tab-bar-theme-tab-group-background-shift -0.06)
  (setq tab-bar-theme-tab-group-format-functions
        '(tab-bar-tree-tab-group-format-hints
          tab-bar-status-tab-group-format
          tab-bar-theme-tab-group-format-padding
          tab-bar-theme-tab-group-format-fold
          tab-bar-color-bar-tab-group-format
          ;; Last: its face goes under all parts.
          tab-bar-theme-tab-group-format-face))
  (setq tab-bar-theme-tab-color-key-function #'tab-bar-project-root)
  :hook
  (after-init-hook . tab-bar-theme-mode))

(use-package tab-bar-color-bar
  :ensure nil
  :init
  (setq tab-bar-color-bar-color-function #'tab-bar-theme-tab-color))

(use-package tab-bar-tree
  :ensure nil
  :preface
  (defun +winum-assign-9-to-tab-bar-tree ()
    "Return 9 in a `tab-bar-tree' window."
    (when (derived-mode-p 'tab-bar-tree-buffer-mode) 9))
  (defun +popbuf-frame-tab-bar-tree ()
    "Toggle the tab tree in a `popbuf-frame'."
    (interactive)
    (popbuf-frame #'tab-bar-tree-render '((width . 48)
                                          (window-parameters (mode-line-format)
                                                             (tab-line-format)))))
  (defun +tab-bar-tree-icon ()
    "Return the tree toggle icon."
    (require 'nerd-icons)
    (concat (nerd-icons-mdicon "nf-md-tab")
            ;; Terminals: the icon covers the next cell.
            (propertize " " 'display '(when (display-graphic-p) . ""))))
  :init
  (add-to-list 'tab-bar-format #'tab-bar-tree-format-button)
  :general
  (tab-prefix-map
   "SPC" '+popbuf-frame-tab-bar-tree)
  ( :keymaps 'tab-bar-tree-buffer-mode-map :states 'normal
    "RET" 'tab-bar-tree-select
    "TAB" 'tab-bar-tree-toggle-fold
    "gr" 'tab-bar-tree-refresh)
  :config
  (with-eval-after-load 'winum
    (add-to-list 'winum-assign-functions #'+winum-assign-9-to-tab-bar-tree))
  (setq tab-bar-tree-button (+tab-bar-tree-icon))
  (setq tab-bar-tree-current-tab-background-function
        #'tab-bar-theme-tab-tint)
  (setq tab-bar-tree-header-format '(tab-bar-color-bar-strut
                                     tab-bar-tree-format-button
                                     tab-bar-tree-header-format-title
                                     tab-bar-tree-header-format-align-right
                                     tab-bar-format-global
                                     tab-bar-theme-separator))
  ;; Not the input method hooks: they run before evil updates
  ;; `evil-input-method'.
  (advice-add 'toggle-input-method :after #'tab-bar-tree-update-header-line)
  (advice-add 'set-input-method :after #'tab-bar-tree-update-header-line)
  :hook
  (tab-bar-tree-buffer-mode-hook . +evil-hide-cursor))

(use-package per-tab-group-theme
  :disabled
  :ensure nil
  :hook
  (after-init-hook . per-tab-group-theme-mode))

(use-package tab-line
  :ensure nil
  :init
  (setq tab-line-close-button-show nil)
  (setq tab-line-new-button-show nil)
  (setq tab-line-tab-name-function #'tab-line-tab-name-truncated-buffer)
  (setq tab-line-tabs-buffer-group-function #'tab-line-tabs-buffer-group-by-project)
  (setq tab-line-separator " ")
  ;; :hook
  ;; (after-init-hook . global-tab-line-mode)
  )

(use-package tab-line-theme
  :ensure nil
  :init
  (setq tab-line-theme-height 0.9)
  (setq tab-line-theme-tab-name-padding "")
  :hook
  (after-init-hook . tab-line-theme-mode))

(use-package tab-line-nerd-icons
  :if +with-icons
  :hook
  (after-init-hook . tab-line-nerd-icons-global-mode))

(use-package window
  :ensure nil
  :init
  ;; Left and right side windows occupy full frame height:
  ;;
  ;;   nil (default)           t
  ;;   ┌──────────────────┐    ┌────┬─────────┬────┐
  ;;   │       top        │    │    │   top   │    │
  ;;   ├────┬────────┬────┤    │    ├─────────┤    │
  ;;   │left│  main  │rght│    │left│  main   │rght│
  ;;   ├────┴────────┴────┤    │    ├─────────┤    │
  ;;   │      bottom      │    │    │ bottom  │    │
  ;;   └──────────────────┘    └────┴─────────┴────┘
  (setq window-sides-vertical t)
  (setq display-buffer-alist
        '(((or (derived-mode . help-mode)
               (derived-mode . helpful-mode)
               (derived-mode . compilation-mode)
               (derived-mode . comint-mode)
               "\\`\\*Man "
               "\\`\\*wclock\\*\\'"
               "\\`\\*compilation\\*\\'"
               "\\`\\*vc-git "
               "\\`\\* docker")
           (popbuf-side-display-buffer))
          ((derived-mode . proced-mode)
           (display-buffer-same-window))))
  :general
  (evil-window-map
   "m" 'maximize-window
   "M" 'minimize-window))

(use-package popbuf
  :ensure nil
  :preface
  (defun +popbuf-ghostel ()
    (interactive)
    (if (project-current)
        (ghostel-project)
      (ghostel))))

(use-package popbuf-project
  :ensure nil
  :init
  (setq popbuf-key-function #'popbuf-project-key))

(use-package popbuf-frame
  :ensure nil
  :demand t
  :general
  ("C-`" 'popbuf-frame
   "C-~" 'popbuf-frame-pin)
  :init
  (setq popbuf-frame-default-buffer #'+popbuf-ghostel)
  :config
  (add-to-list 'popbuf-frame-parameters
               '(window-parameters (mode-line-format . none))))

(use-package popbuf-frame-magit
  :ensure nil
  :hook
  (magit-mode-hook . popbuf-frame-magit-setup)
  :config
  (add-to-list 'popbuf-frame-magit-frame-parameters
               '(window-parameters (mode-line-format) (tab-line-format))))

(use-package popbuf-side
  :ensure nil
  :general
  ("M-`" 'popbuf-side
   "M-~" 'popbuf-side-pin)
  :init
  (setq popbuf-side-default-buffer #'+popbuf-ghostel)
  :config
  (add-to-list 'popbuf-side-display-alist
               '(window-parameters (mode-line-format . none))))

(use-package winum
  :init
  (setq winum-scope 'frame-local)
  (setq winum-auto-setup-mode-line nil)
  :hook
  (after-init-hook . winum-mode))

(use-package uniquify
  :ensure nil
  :init
  (setq uniquify-buffer-name-style 'forward))

(use-package buff-menu ;; see list-buffers
  :ensure nil
  :init
  (setq Buffer-menu-group-by '(Buffer-menu-group-by-root))
  (setq Buffer-menu-group-sort-by 'Buffer-menu-group-sort-alphabetically)
  (setq Buffer-menu-human-readable-sizes t))

(use-package ibuffer
  :ensure nil
  :general
  ([remap list-buffers] 'ibuffer)
  :init
  (setq ibuffer-human-readable-size t)
  (setq ibuffer-default-sorting-mode 'major-mode))

(use-package nerd-icons-ibuffer
  :if +with-icons
  :hook
  (ibuffer-mode-hook . nerd-icons-ibuffer-mode))

(use-package persistent-scratch
  :init
  (setq persistent-scratch-backup-file-name-format "%Y-%m-%d")
  (setq persistent-scratch-backup-directory
        (expand-file-name "persistent-scratch" user-emacs-directory))
  :hook
  (after-init-hook . persistent-scratch-setup-default))

(use-package desktop
  :ensure nil
  :init
  (setq desktop-path `(,user-emacs-directory))
  (setq desktop-load-locked-desktop 'check-pid)
  :config
  (dolist (mode '(git-commit-mode))
    (add-to-list 'desktop-modes-not-to-save mode)))

(use-package savehist
  :ensure nil
  :hook
  (after-init-hook . savehist-mode))

(use-package saveplace
  :ensure nil
  :hook
  (after-init-hook . save-place-mode))

(use-package recentf
  :ensure nil
  :init
  (setq recentf-max-saved-items 300)
  :hook
  (after-init-hook . recentf-mode))

(use-package undo-fu-session
  :init
  (setq undo-fu-session-incompatible-files '("/COMMIT_EDITMSG\\'" "/git-rebase-todo\\'"))
  :hook
  (after-init-hook . undo-fu-session-global-mode))

(use-package vundo
  :general
  ("C-x u" 'vundo)
  :config
  (setq vundo-compact-display t)
  (setq vundo-glyph-alist vundo-unicode-symbols))

(use-package emacs
  :ensure nil
  :init
  (setq completion-ignore-case t)
  (setq read-buffer-completion-ignore-case t)
  (setq enable-recursive-minibuffers t)
  (setq tab-always-indent 'complete)
  (setq text-mode-ispell-word-completion nil)
  (setq read-extended-command-predicate #'command-completion-default-include-p)
  (setq minibuffer-prompt-properties
        '(read-only t cursor-intangible t face minibuffer-prompt))
  :hook
  (minibuffer-setup-hook . cursor-intangible-mode))

(use-package nerd-icons-completion
  :if +with-icons
  :hook
  (vertico-mode-hook    . nerd-icons-completion-mode)
  (marginalia-mode-hook . nerd-icons-completion-marginalia-setup))

(use-package consult
  :general
  ([remap bookmark-jump]                 'consult-bookmark)
  ([remap goto-line]                     'consult-goto-line)
  ([remap imenu]                         'consult-imenu)
  ([remap locate]                        'consult-locate)
  ([remap load-theme]                    'consult-theme)
  ([remap man]                           'consult-man)
  ([remap recentf-open-files]            'consult-recent-file)
  ([remap switch-to-buffer]              'consult-buffer)
  ([remap switch-to-buffer-other-window] 'consult-buffer-other-window)
  ([remap switch-to-buffer-other-frame]  'consult-buffer-other-frame)
  ([remap yank-pop]                      'consult-yank-pop)
  ([remap project-find-regexp]           'consult-ripgrep)
  :init
  (setq register-preview-delay 0)
  (advice-add #'register-preview :override #'consult-register-window)
  :config
  ;; In a project, `consult-buffer' opens narrowed to project buffers.
  (consult-customize consult-buffer :initial-narrow (and (project-current) ?p)))

(use-package consult-xref
  :ensure consult
  :init
  (setq xref-show-xrefs-function #'consult-xref)
  (setq xref-show-definitions-function #'consult-xref))

(use-package nerd-icons-xref
  :if +with-icons
  :hook
  (after-init-hook . nerd-icons-xref-mode))

(use-package consult-dir
  :general
  ([remap list-directory] 'consult-dir))

(use-package marginalia
  :general
  (minibuffer-local-map
   "M-A" 'marginalia-cycle)
  :config
  ;; Tabs with a status: annotate as tabs; nerd-icons-completion puts the
  ;; indicator in front.
  (add-to-list 'marginalia-annotators
               '(tab-bar-status-tab marginalia-annotate-tab builtin none))
  :hook
  (after-init-hook . marginalia-mode))

(use-package vertico
  :general
  (vertico-map
   "C-j" 'vertico-next
   "C-k" 'vertico-previous)
  :init
  (setq vertico-cycle t)
  :hook
  (after-init-hook . vertico-mode))

(use-package vertico-directory
  :ensure vertico
  :general
  (vertico-map
   "DEL" 'vertico-directory-delete-char))

(use-package vertico-mouse
  :ensure vertico
  :hook
  (after-init-hook . vertico-mouse-mode))

(use-package orderless
  :init
  (setq completion-styles '(orderless basic))
  (setq completion-category-overrides '((file (styles . (partial-completion)))))
  (setq completion-pcm-leading-wildcard t))

(use-package corfu
  :general
  ("M-S-SPC" 'completion-at-point)
  :init
  (setq corfu-auto t)
  (setq corfu-cycle t)
  (setq corfu-min-width 40)
  :hook
  (after-init-hook . global-corfu-mode))

(use-package corfu-echo
  :ensure corfu
  :hook
  (after-init-hook . corfu-echo-mode))

(use-package corfu-popupinfo
  :ensure corfu
  :init
  (setq corfu-popupinfo-delay nil)
  :hook
  (after-init-hook . corfu-popupinfo-mode))

(use-package corfu-history
  :ensure corfu
  :hook
  (after-init-hook . corfu-history-mode))

(use-package corfu-mouse
  :ensure corfu
  :hook
  (after-init-hook . corfu-mouse-mode))

(use-package kind-icon
  :unless +with-icons
  :after corfu
  :demand
  :preface
  (defun +kind-icon-reset-cache (_theme)
    (kind-icon-reset-cache))
  :init
  (setq kind-icon-default-face 'corfu-default)
  (setq kind-icon-blend-background t)
  (setq kind-icon-use-icons nil)
  :config
  (add-to-list 'corfu-margin-formatters #'kind-icon-margin-formatter)
  :hook
  (enable-theme-functions . +kind-icon-reset-cache))

(use-package nerd-icons-corfu
  :if +with-icons
  :after corfu
  :init
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

(use-package cape
  :general
  ("C-c p" 'cape-prefix-map)
  :hook
  (completion-at-point-functions . cape-dabbrev)
  (completion-at-point-functions . cape-file)
  (completion-at-point-functions . cape-elisp-block))

(use-package embark
  :general
  ("C-;" #'embark-act)
  (help-map
   "B" #'embark-bindings)
  :init
  (setq prefix-help-command #'embark-prefix-help-command)
  :config
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

(use-package embark-consult)

(use-package tempel
  :preface
  (defun +tempel-setup-capf ()
    (setq-local completion-at-point-functions
                (cons #'tempel-expand completion-at-point-functions)))
  :general
  ("M-+" 'tempel-complete)
  (tempel-map
   "TAB" 'tempel-next)
  :hook
  (conf-mode-hook . +tempel-setup-capf)
  (prog-mode-hook . +tempel-setup-capf)
  (text-mode-hook . +tempel-setup-capf)
  (after-init-hook . global-tempel-abbrev-mode))

(use-package tempel-collection)

(use-package files
  :ensure nil
  :init
  (setq require-final-newline t)
  (setq make-backup-files nil)
  (setq auto-save-default nil))

(use-package autorevert
  :ensure nil
  :init
  (setq auto-revert-avoid-polling t)
  (setq global-auto-revert-non-file-buffers t)
  :hook
  (after-init-hook . global-auto-revert-mode))

(use-package iqa
  :preface
  (defun +iqa-find-file-project (file)
    (tab-bar-project-select (file-name-directory file))
    (find-file file))
  :init
  (setq iqa-find-file-function #'+iqa-find-file-project)
  (setq iqa-user-init-file (locate-user-emacs-file "config.org")))

(use-package epg-config
  :ensure nil
  :init
  (setq epg-pinentry-mode 'loopback))

(use-package project
  :ensure nil
  :general
  (project-prefix-map
   "m" 'magit-project-status
   "b" 'consult-project-buffer
   "B" 'project-list-buffers)
  :init
  (setq project-buffers-viewer 'project-list-buffers-ibuffer)
  (setq project-kill-buffers-display-buffer-list t)
  (setq project-switch-commands
        '((project-find-file "Find file")
          (project-find-regexp "Find regexp")
          (project-find-dir "Find directory")
          (magit-project-status "Magit")))
  (setq project-vc-extra-root-markers '(".project")))

(use-package disproject
  :general
  (project-prefix-map
   "." 'disproject-dispatch))

(use-package projection
  :general
  (project-prefix-map
   "P" '(:keymap projection-map :package projection-map :wk "projection"))
  :config
  (put 'projection-commands-configure-project 'safe-local-variable #'stringp)
  (put 'projection-commands-build-project     'safe-local-variable #'stringp)
  (put 'projection-commands-test-project      'safe-local-variable #'stringp)
  (put 'projection-commands-run-project       'safe-local-variable #'stringp)
  (put 'projection-commands-package-project   'safe-local-variable #'stringp)
  (put 'projection-commands-install-project   'safe-local-variable #'stringp)
  :hook
  (after-init-hook . global-projection-hook-mode))

(use-package projection-multi
  :general
  (project-prefix-map
   "RET" 'projection-multi-compile))

(use-package projection-multi-embark
  :after embark projection-multi
  :demand t
  :config
  (projection-multi-embark-setup-command-map))

(use-package project-x
  :ensure nil
  :demand t
  :general
  (project-prefix-map
   "l" #'project-x-open-layout)
  :init
  (setq project-x-layouts
        '(("dired-side + magit-status"  . (dired-side-toggle magit-project-status))
          ("magit-status + claude-code" . (magit-project-status claude-code-ide-resume))))
  :config
  (add-to-list 'project-switch-commands '(project-x-open-layout "Layout") t))

(use-package dired
  :ensure nil
  :init
  ;; -l     use a long listing format
  ;;
  ;; -A, --almost-all
  ;;        do not list implied . and ..
  ;;
  ;; -G, --no-group
  ;;        in a long listing, don't print group names
  ;;
  ;; -F, --classify[=WHEN]
  ;;        append indicator (one of */=>@|) to entries WHEN
  ;;
  ;; -h, --human-readable
  ;;        with -l and -s, print sizes like 1K 234M 2G etc.
  ;;
  ;; --sort=WORD
  ;;        change default 'name' sort to WORD: none (-U), size (-S), time
  ;;        (-t), version (-v), extension (-X), name, width
  ;;
  ;; --group-directories-first
  ;;        group directories before files
  ;;
  ;; --time-style=TIME_STYLE
  ;;        time/date format with -l; see TIME_STYLE below
  ;;
  (setq dired-listing-switches "-lAGFhv --group-directories-first --time-style=long-iso")
  (setq dired-auto-revert-buffer #'dired-directory-changed-p)
  (setq dired-dwim-target t)
  (setq dired-recursive-copies 'always)
  (setq dired-recursive-deletes 'always)
  (setq dired-hide-details-hide-symlink-targets nil)
  (setq dired-mouse-drag-files t)
  (setq mouse-drag-and-drop-region-cross-program t)
  (setq dired-free-space nil)
  (setq dired-hide-details-hide-absolute-location t)
  (setq dired-create-destination-dirs-on-trailing-dirsep t)
  :hook
  (dired-mode-hook . dired-hide-details-mode))

(use-package dired-aux
  :ensure nil
  :init
  (setq dired-vc-rename-file t)
  (setq dired-create-destination-dirs 'ask))

(use-package dired-x
  :ensure nil
  :after dired
  :defer nil
  :general
  ( :keymaps 'dired-mode-map :states 'normal
    "M-." 'dired-omit-mode)
  :init
  (setq dired-omit-extensions nil)
  :config
  ;; Make dired-omit-mode hide all "dotfiles"
  (setq dired-omit-files
        (concat dired-omit-files "\\|^\\..*$")))

(use-package dired-subtree
  :demand t
  :after dired
  :general
  (dired-mode-map
   "<backtab>" 'dired-subtree-cycle)
  :init
  (setq dired-subtree-use-backgrounds nil)
  ;; Tabs scale with `text-scale-adjust', plain spaces don't.
  ;; Avoid artifacts when `dired-subtree' is used together with `nerd-icons-dired' and scaled fonts.
  (when +with-icons
    (setq dired-subtree-line-prefix "\t\t")))

(use-package diredfl
  :hook
  (dired-mode-hook . diredfl-mode))

(use-package nerd-icons-dired
  :if +with-icons
  :hook
  (dired-mode-hook . nerd-icons-dired-mode)
  (dired-subtree-after-insert-hook . nerd-icons-dired--refresh))

(use-package dired-git-info
  :general
  ( :keymaps 'dired-mode-map :states 'normal
    ")" 'dired-git-info-mode)
  :init
  (setq dgi-auto-hide-details-p nil))

(use-package dired-side
  :ensure nil
  :preface
  (defun +dired-side-custom-face ()
    (face-remap-add-relative 'default :height 0.9))
  (defun +dired-side-point-at-file (file)
    "Reveal FILE in sidebar by expanding subtrees along the path."
    (when (and file (fboundp 'dired-subtree--is-expanded-p))
      ;; HACK: suppress diff-hl per-insert updates to avoid concurrent
      ;; git processes (index.lock conflict); call diff-hl-dired-update
      ;; once at the end instead
      (goto-char (point-min))
      (let* ((dired-subtree-after-insert-hook
              (remq '+diff-hl-dired-update dired-subtree-after-insert-hook))
             (root (dired-current-directory))
             (relative (file-relative-name file root))
             (parts (split-string relative "/" t))
             (path root))
        (dolist (part parts)
          (setq path (file-name-concat path part))
          (when (dired-goto-file-1 part (expand-file-name path) nil)
            (let ((pos (point)))
              (when (and (file-directory-p path)
                         (not (dired-subtree--is-expanded-p)))
                (dired-subtree-cycle))
              (setq path (file-name-as-directory path))
              (goto-char pos)))))
      (when (bound-and-true-p diff-hl-dired-mode)
        (diff-hl-dired-update))
      (when (bound-and-true-p nerd-icons-dired-mode)
        (nerd-icons-dired--refresh))))
  (defun +winum-assign-0-to-dired-side ()
    "Return 0 for the `dired-side' window."
    (when (and (bound-and-true-p dired-side-mode)
               (window-parameter (selected-window) 'window-side))
      0))
  :init
  (setq dired-side-follow-file-function #'+dired-side-point-at-file)
  :config
  (with-eval-after-load 'winum
    (add-to-list 'winum-assign-functions #'+winum-assign-0-to-dired-side))
  :hook
  (dired-side-mode-hook . dired-hide-details-mode)
  (dired-side-mode-hook . mode-line-invisible-mode)
  (dired-side-mode-hook . +dired-side-custom-face))

(use-package exec-path-from-shell
  :if (or (memq window-system '(mac ns x)) (daemonp))
  :demand
  :init
  (setq exec-path-from-shell-arguments '("-l"))
  :config
  (exec-path-from-shell-initialize)
  ;; Reevaluate after PATH is set
  (custom-reevaluate-setting 'insert-directory-program))

(use-package with-editor
  :general
  ([remap shell-command]       'with-editor-shell-command)
  ([remap async-shell-command] 'with-editor-async-shell-command)
  :hook
  (shell-mode-hook   . with-editor-export-editor)
  (term-exec-hook    . with-editor-export-editor)
  (eshell-mode-hook  . with-editor-export-editor)
  (ghostel-pre-spawn-hook . with-editor-export-editor))

(use-package list-environment)

(use-package help
  :ensure nil
  :general
  (help-map
   "F" 'describe-face))

(use-package helpful
  :general
  ([remap describe-command]             'helpful-command)
  ([remap describe-key]                 'helpful-key)
  ([remap describe-variable]            'helpful-variable)
  ([remap describe-function]            'helpful-callable)
  ([remap Info-goto-emacs-command-node] 'helpful-function)
  (help-map
   "." 'helpful-at-point))

(use-package emacs
  :ensure nil
  :init
  (setq-default tab-width 4)
  (setq-default indent-tabs-mode nil))

(use-package delsel
  :ensure nil
  :general
  ("C-c C-g" 'minibuffer-keyboard-quit)
  :hook
  (after-init-hook . delete-selection-mode))

(use-package simple
  :ensure nil
  :hook
  (after-init-hook . column-number-mode))

(use-package prog-mode
  :ensure nil
  :hook
  (after-init-hook . global-prettify-symbols-mode))

(use-package so-long
  :ensure nil
  :hook
  (after-init-hook . global-so-long-mode))

(use-package hungry-delete
  :hook
  (after-init-hook . global-hungry-delete-mode))

(use-package elec-pair
  :ensure nil
  :hook
  (after-init-hook . electric-pair-mode))

(use-package focus)

(use-package display-line-numbers
  :ensure nil
  :init
  (setq display-line-numbers-width-start t))

(use-package hideshow
  :ensure nil
  :init
  (setq hs-show-indicators t)
  (setq hs-allow-nesting t)
  :hook
  (prog-mode-hook . hs-minor-mode)
  (conf-mode-hook . hs-minor-mode)
  (yaml-ts-mode-hook . hs-minor-mode))

(use-package apheleia
  :hook
  (after-init-hook . apheleia-global-mode))

(use-package hl-line
  :ensure nil
  :hook
  (after-init-hook . global-hl-line-mode))

(use-package pulsar
  :disabled
  :hook
  (after-init-hook . pulsar-global-mode))

(use-package paren
  :ensure nil
  :init
  (setq show-paren-when-point-inside-paren t)
  (setq show-paren-when-point-in-periphery t)
  :hook
  (after-init-hook . show-paren-mode))

(use-package paren-face
  :hook
  (after-init-hook . global-paren-face-mode))

(use-package colorful-mode)

(use-package highlight-indent-guides
  :init
  (setq highlight-indent-guides-method 'character)
  (setq highlight-indent-guides-responsive 'top))

(use-package hl-todo
  :init
  (setq hl-todo-highlight-punctuation ":")
  ;; stolen from doom-emacs
  (setq hl-todo-keyword-faces
        '(;; For reminders to change or add something at a later date.
          ("TODO" warning bold)
          ;; For code (or code paths) that are broken, unimplemented, or slow,
          ;; and may become bigger problems later.
          ("FIXME" error bold)
          ;; For code that needs to be revisited later, either to upstream it,
          ;; improve it, or address non-critical issues.
          ("REVIEW" font-lock-keyword-face bold)
          ;; For code smells where questionable practices are used
          ;; intentionally, and/or is likely to break in a future update.
          ("HACK" font-lock-constant-face bold)
          ;; For sections of code that just gotta go, and will be gone soon.
          ;; Specifically, this means the code is deprecated, not necessarily
          ;; the feature it enables.
          ("DEPRECATED" font-lock-doc-face bold)
          ;; Extra keywords commonly found in the wild, whose meaning may vary
          ;; from project to project.
          ("NOTE" success bold)
          ("BUG" error bold)
          ("XXX" font-lock-constant-face bold)))
  :hook
  (after-init-hook . global-hl-todo-mode))

(use-package eros
  :hook
  (emacs-lisp-mode-hook . eros-mode))

(use-package anzu
  ;; :init
  ;; (setq anzu-cons-mode-line-p nil)
  :hook
  (after-init-hook . global-anzu-mode))

(use-package evil-anzu
  :if +with-evil
  :demand
  :after evil anzu)

(use-package jinx
  :general
  ([remap ispell-word] 'jinx-correct)
  :init
  (setq jinx-languages "ru en es")
  :hook
  (text-mode-hook       . jinx-mode)
  (org-mode-hook        . jinx-mode)
  ;; (prog-mode-hook       . jinx-mode)
  (git-commit-mode-hook . jinx-mode))

(use-package flymake
  :ensure nil
  :general
  (project-prefix-map
   "D" 'flymake-show-project-diagnostics)
  :init
  (setq flymake-fringe-indicator-position 'right-fringe)
  (setq flymake-margin-indicator-position 'right-margin)
  (setq flymake-suppress-zero-counters t)
  (setq flymake-inline-diagnostics '((current-line . fancy)
                                     (t . short)))
  :hook
  (text-mode-hook . flymake-mode)
  (conf-mode-hook . flymake-mode)
  (prog-mode-hook . flymake-mode))

(use-package xref
  :ensure nil
  :init
  (setq xref-search-program 'ripgrep)
  :hook
  (after-init-hook . global-xref-mouse-mode))

(use-package avy
  :init
  (setq avy-background t))

(use-package link-hint)

(use-package ghostel
  :preface
  (defun +ghostel-switch-to-buffer (buffer)
    "Switch to terminal BUFFER in its project's tab."
    (when (buffer-live-p buffer)
      (condition-case nil
          (tab-bar-project-select (buffer-local-value 'default-directory buffer))
        (user-error nil))             ; not in a project: stay in this tab
      (if-let* ((win (get-buffer-window buffer)))
          (select-window win)
        (pop-to-buffer buffer))))
  (defun +ghostel-notify-macos (title body)
    ;; Needs a GUI Emacs.app frame; a click shows the terminal.
    (when (and (fboundp 'macos-notifications-notify)
               (seq-some (lambda (f) (eq (window-system f) 'ns)) (frame-list)))
      (let* ((title (if (seq-empty-p title) (buffer-name) title))
             (p (project-current))
             (summary (if p (concat (project-name p) ": " title) title)))
        (macos-notifications-notify
         :title summary :body body
         :on-action (let ((buffer (current-buffer)))
                      (lambda (_id _key)
                        (+ghostel-switch-to-buffer buffer)
                        (select-frame-set-input-focus (selected-frame))))))))
  (defun +ghostel-notify-taskbar (_title _body)
    (when (fboundp 'system-taskbar-attention)
      (system-taskbar-attention 'critical)))
  :init
  (setq ghostel-shell "/opt/homebrew/bin/fish")
  (setq ghostel-macos-login-shell nil)
  (setq ghostel-keymap-exceptions
        '("C-c" "C-x" "C-u" "C-h" "M-x" "M-:" "C-\\" ;; default
          "M-`" "M-~" ;; popbuf-side
          ))
  (setq ghostel-notification-functions '(+ghostel-notify-taskbar
                                         +ghostel-notify-macos))
  (setq ghostel-status-mode-line-labels 'words) ;; emoji make the mode line taller
  :config
  (add-to-list 'ghostel-eval-cmds '("magit-status-setup-buffer" magit-status-setup-buffer)))

(use-package ghostel-project
  :ensure nil
  :after project
  :demand t
  :general
  (project-prefix-map
   "t" 'ghostel-project)
  :config
  (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t)
  (add-to-list 'project-kill-buffer-conditions '(derived-mode . ghostel-mode)))

(use-package ghostel-compile
  :ensure nil
  :hook
  (after-init-hook . ghostel-compile-global-mode))

(use-package ghostel-shell-command
  :ensure nil
  :hook
  (after-init-hook . ghostel-shell-command-global-mode))

(use-package ghostel-comint
  :ensure nil
  :hook
  (after-init-hook . ghostel-comint-global-mode))

(use-package ghostel-eshell
  :ensure nil
  :hook
  (eshell-load-hook . ghostel-eshell-visual-command-mode))

(use-package ghostel-org
  :ensure nil
  :after org)

(use-package evil-ghostel
  :hook
  (ghostel-mode-hook . evil-ghostel-mode))

(use-package consult-ghostel
  :general
  (project-prefix-map
   "T" 'consult-ghostel-project)
  (ghostel-semi-char-mode-map
   "C-c h" 'consult-ghostel-history)
  :hook
  (after-init-hook . consult-ghostel-mode))

(use-package tab-bar-ghostel
  :ensure nil
  :hook
  (after-init-hook . tab-bar-ghostel-mode))

(use-package vc
  :ensure nil
  :init
  (setq vc-handled-backends '(Git))
  (setq vc-async-checkin t)
  (setq vc-allow-async-diff t)
  (setq vc-display-status 'no-backend))

(use-package ediff
  :ensure nil
  :init
  (setq ediff-window-setup-function 'ediff-setup-windows-plain)
  (setq ediff-split-window-function 'split-window-horizontally)
  :hook
  (ediff-prepare-buffer-hook . outline-show-all)
  (ediff-quit-hook . tab-bar-history-back))

(use-package magit
  :init
  (setq magit-define-global-key-bindings 'recommended)
  (setq magit-display-buffer-function 'magit-display-buffer-same-window-except-diff-v1)
  (setq magit-repository-directories `((,user-emacs-directory . 0)
                                       ("~/Developer/"        . 2)))
  (setq magit-clone-default-directory "~/Developer/")
  (setq magit-diff-refine-hunk t)
  (setq magit-process-apply-ansi-colors t)
  (when +with-icons
    (setq magit-format-file-function #'magit-format-file-nerd-icons))
  :config
  ;; https://github.com/magit/magit/issues/3230#issuecomment-339900039
  (magit-add-section-hook 'magit-status-sections-hook
                          'magit-insert-unpushed-to-upstream
                          'magit-insert-unpushed-to-upstream-or-recent
                          'replace))

(use-package magit-blame
  :ensure magit
  :config
  (add-to-list
   'magit-blame-styles
   '(margin
     (margin-format    . ("%C %a%f"))
     (time-format      . "%F")
     (margin-width     . 32)
     (margin-face      . magit-blame-margin)
     (margin-body-face . (magit-blame-dimmed))
     (show-message     . t))))

(use-package magit-worktree
  :ensure magit
  :preface
  (defun +magit-diff-visit-directory (orig-fn directory &optional other-window)
    "Switch to DIRECTORY as its own project when visited via a worktree
command, instead of merely showing its status inline.
Advises `magit-diff-visit-directory'."
    (if (and (memq this-command '(magit-worktree-checkout
                                  magit-worktree-branch
                                  magit-worktree-move
                                  magit-worktree-status))
             (not (equal (magit-toplevel directory) (magit-toplevel))))
        (let ((project-switch-commands #'magit-project-status))
          (tab-bar-project-switch-project directory))
      (funcall orig-fn directory other-window)))
  :config
  (advice-add 'magit-diff-visit-directory :around #'+magit-diff-visit-directory)
  (magit-add-section-hook 'magit-status-sections-hook
                          'magit-insert-worktrees nil t))

(use-package magit-clone
  :ensure magit
  :preface
  (defun +magit-clone-switch-project ()
    "Switch to the freshly cloned repository as its own project.
`default-directory' is let-bound to it by `magit-post-clone-hook'."
    (let ((project-switch-commands #'magit-project-status))
      (tab-bar-project-switch-project default-directory)))
  :hook
  (magit-post-clone-hook . +magit-clone-switch-project))

(use-package git-modes
  :mode ("/.dockerignore\\'" . gitignore-mode))

(use-package diff-hl
  :preface
  (defun +diff-hl-fringe-bmp-empty (_type _pos) 'diff-hl-bmp-empty)
  ;; https://github.com/dgutov/diff-hl/issues/116#issuecomment-1573253134
  (let* ((width 4)
         (bitmap (vector (1- (expt 2 width)))))
    (define-fringe-bitmap '+diff-hl-bmp-thin bitmap 1 width '(top t)))
  (defun +diff-hl-fringe-bmp-thin (_type _pos) '+diff-hl-bmp-thin)
  (defun +diff-hl-update-faces (&optional _theme)
    "Adapt diff-hl faces for fringe bitmap rendering.
Fringe bitmaps use the face foreground color, not background.
Move each face's background color to foreground and clear the
background so our thin bitmap displays the indicator color correctly.
Covers both working-tree faces and reference-revision faces."
    (when (display-graphic-p)
      (dolist (face '(diff-hl-insert
                      diff-hl-delete
                      diff-hl-change
                      diff-hl-reference-insert
                      diff-hl-reference-delete
                      diff-hl-reference-change))
        (when-let* ((bg (face-background face nil t)))
          (set-face-foreground face bg) ;; fg -> bg
          (set-face-background face nil) ;; bg -> nil (transparent)
          ))))
  :init
  (setq diff-hl-disable-on-remote t)
  (setq diff-hl-update-async 'thread)
  (setq diff-hl-draw-borders nil)
  (setq diff-hl-margin-symbols-alist
        '((insert . " ") (delete . " ") (change . " ")
          (unknown . " ") (ignored . " ") (reference . " ")))
  ;; (setq diff-hl-fringe-bmp-function #'+diff-hl-fringe-bmp-empty)
  (setq diff-hl-fringe-bmp-function #'+diff-hl-fringe-bmp-thin)
  (setq diff-hl-fringe-flat-bmp '+diff-hl-bmp-thin)
  :hook
  (after-init-hook . global-diff-hl-mode)
  (after-init-hook . global-diff-hl-show-hunk-mouse-mode)
  (magit-post-refresh-hook . diff-hl-magit-post-refresh)
  (diff-hl-mode-hook . +diff-hl-update-faces)
  (enable-theme-functions . +diff-hl-update-faces))

(use-package diff-hl-flydiff
  :disabled
  :ensure diff-hl
  :init
  (setq diff-hl-flydiff-delay 0.5)
  :hook
  (diff-hl-mode-hook . diff-hl-flydiff-mode))

(use-package diff-hl-dired
  :ensure diff-hl
  :preface
  (defun +diff-hl-dired-update ()
    (when (and (bound-and-true-p diff-hl-dired-mode)
               (memq this-command '(dired-subtree-insert
                                    dired-subtree-toggle
                                    dired-subtree-cycle)))
      (diff-hl-dired-update)))
  :init
  (setq diff-hl-dired-extra-indicators nil)
  ;; (setq diff-hl-dired-fringe-bmp-function #'+diff-hl-fringe-bmp-empty)
  (setq diff-hl-dired-fringe-bmp-function #'+diff-hl-fringe-bmp-thin)
  :config
  ;; diff-hl overlays are zero-width (point, point) and survive `delete-region'
  ;; — they leak onto the next visible line. Remove them before subtree deletion.
  (define-advice dired-subtree-remove (:before () clean-diff-hl-overlays)
    "Remove diff-hl overlays in subtree region before deletion."
    (when (bound-and-true-p diff-hl-dired-mode)
      (-when-let (ov (dired-subtree--get-ov))
        (diff-hl-remove-overlays (overlay-start ov) (overlay-end ov)))))
  :hook
  (dired-mode-hook . diff-hl-dired-mode-unless-remote)
  (dired-subtree-after-insert-hook . +diff-hl-dired-update)
  (diff-hl-dired-mode-hook . +diff-hl-update-faces))

(use-package git-link)

(use-package difftastic
  :hook
  (after-init-hook . difftastic-bindings-mode))

(use-package git-timemachine)

(use-package org
  :ensure nil
  :init
  (setq org-modules nil)

  (setq org-directory "~/Org")

  ;; (setq org-startup-folded 'overview)
  (setq org-startup-indented t)
  (setq org-insert-heading-respect-content t)
  (setq org-hide-leading-stars t)

  (setq org-agenda-files '("todo.org"))
  (setq org-agenda-inhibit-startup t)
  (setq org-agenda-skip-unavailable-files t)

  (setq org-auto-align-tags nil)
  (setq org-tags-column 0)

  (setq org-pretty-entities t)
  ;; (setq org-hide-emphasis-markers t)
  (setq org-use-sub-superscripts '{}) ;; allow _ and ^ characters to sub/super-script strings but only when string is wrapped in braces

  (setq org-use-fast-todo-selection 'expert)
  (setq org-todo-keywords '((sequence
                             "TODO(t)"
                             "STARTED(s)"
                             "NEXT(n)"
                             "WAITING(w)"
                             "HOLD(h)"
                             "|"
                             "DONE(d)"
                             "OBSOLETE(o)"
                             "CANCELLED(c)")))

  (setq org-log-done 'time)

  (setq org-startup-with-link-previews t)

  (setq org-fontify-whole-heading-line t)
  (setq org-fontify-done-headline nil)

  (setq org-imenu-depth 6))

(use-package org-archive
  :ensure org
  :init
  (setq org-archive-location (concat org-directory "/archive.org::datetree/"))
  (setq org-archive-file-header-format nil))

(use-package org-refile
  :ensure org
  :preface
  ;; https://github.com/progfolio/.emacs.d#refile
  (defun +org-files-list ()
    "Returns a list of the file names for currently open Org files"
    (delq nil
          (mapcar (lambda (buffer)
                    (when-let* ((file-name (buffer-file-name buffer))
                                (directory (file-name-directory file-name)))
                      (unless (string-suffix-p "archives/" directory)
                        file-name)))
                  (org-buffer-list 'files t))))
  :init
  (setq org-refile-targets `((org-agenda-files :maxlevel . 3)
                             (+org-files-list  :maxlevel . 3)))
  (setq org-refile-use-outline-path 'file)
  (setq org-outline-path-complete-in-steps nil)
  (setq org-refile-allow-creating-parent-nodes 'confirm)
  (setq org-refile-use-cache t))

(use-package ol
  :ensure org
  :preface
  ;; source: https://gist.github.com/kim366/8abe978cc295b027df636b218862758e
  (defun +org-link-get-title (link &optional description)
    (cond
     ((string-match-p "^http" link)
      (with-temp-buffer
        (url-insert-file-contents link)
        (goto-char (point-min))
        (search-forward-regexp (rx "<title" (* (not (any ">"))) ">" (group (*? anything)) "</title>"))
        (match-string 1)))))
  :init
  (setq org-link-make-description-function #'+org-link-get-title))

(use-package org-src
  :ensure org
  :init
  (setq org-src-window-setup 'current-window)
  (setq org-src-content-indentation 0)
  :config
  ;; Fontify Org src blocks with the -ts modes from treesit's catalog.
  (pcase-dolist (`(,base . ,ts) treesit-major-mode-remap-alist)
    (add-to-list 'org-src-lang-modes
                 (cons (string-remove-suffix "-mode" (symbol-name base))
                       (intern (string-remove-suffix "-mode" (symbol-name ts))))))
  (dolist (pair '(("json" . json-ts) ("toml" . toml-ts) ("js" . js-ts)))
    (add-to-list 'org-src-lang-modes pair)))

(use-package org-agenda
  :ensure org
  :init
  (setq org-agenda-window-setup 'current-window)
  (setq org-agenda-tags-column 0))

(use-package org-capture
  :ensure org
  :init
  (setq org-capture-templates
        `(("j" "Journal")
          ("jj" "Journal note" entry
           (file+olp+datetree ,(expand-file-name "journal.org" org-directory))
           "* %<%H:%M> - %^{Title|untitled} :journal:\n\n%?\n\n"
           :empty-lines 1)
          ("jm" "Meeting note" entry
           (file+olp+datetree ,(expand-file-name "journal.org" org-directory))
           "* %<%H:%M> - %^{Title|untitled} :meeting:\n\n%?\n\n"
           :empty-lines 1 :clock-in t :clock-resume t)
          )))

(use-package org-faces
  :ensure org
  :init
  (setq org-fontify-quote-and-verse-blocks t)
  (setq org-priority-faces
        '((?A . (:inherit (bold error)))
          (?B . (:inherit (bold warning)))
          (?C . (:inherit (bold success)))))
  ;; TODO: simplify
  (setq org-todo-keyword-faces
        '(("STARTED"   . (:inherit (bold font-lock-constant-face org-todo)))
          ("NEXT"      . (:inherit (bold font-lock-constant-face org-todo)))
          ("WAITING"   . (:inherit (bold warning org-todo)))
          ("HOLD"      . (:inherit (bold warning org-todo)))
          ("OBSOLETE"  . (:inherit (bold shadow org-todo)))
          ("CANCELLED" . (:inherit (bold shadow org-todo))))))

(use-package toc-org
  :init
  (setq toc-org-max-depth 6)
  :hook
  (org-mode-hook . toc-org-enable))

(use-package ob-core
  :ensure org
  :preface
  (defun +org-babel-add-lang (lang)
    "Enable LANG in `org-babel-load-languages'.
  Use instead of `org-babel-do-load-languages' to avoid
  overwriting `org-babel-load-languages'."
    (add-to-list 'org-babel-load-languages (cons lang t))
    (org-babel-do-load-languages 'org-babel-load-languages org-babel-load-languages))
  :init
  ;; built-in languages, for external use `+org-babel-add-lang'
  (setq org-babel-load-languages
        '((emacs-lisp . t)
          (shell      . t)
          (plantuml   . t)))
  (setq org-babel-results-keyword "results")
  :hook
  (org-babel-after-execute-hook . org-link-preview-refresh))

(use-package ob-tangle
  :ensure org
  :init
  (add-to-list 'safe-local-variable-values '(after-save-hook . org-babel-tangle)))

(use-package ob-plantuml
  :ensure nil
  :init
  (setq org-plantuml-exec-mode 'plantuml))

(use-package verb
  :general
  (org-mode-map
   "C-c C-r" '(:keymap verb-command-map :package verb :wk "verb"))
  :init
  (setq verb-auto-kill-response-buffers t)
  (setq verb-json-use-mode 'json-ts-mode)
  :config
  (+org-babel-add-lang 'verb))

(use-package org-crypt
  :ensure org
  :after org
  :demand t
  :init
  (setq org-tags-exclude-from-inheritance '("crypt"))
  ;; GPG key to use for encryption
  ;; Either the Key ID or set to nil to use symmetric encryption.
  (setq org-crypt-key nil)
  :config
  (org-crypt-use-before-save-magic))

(use-package deft
  :general
  ( :keymaps 'deft-mode-map :states 'normal
    "gr" 'deft-refresh)
  :init
  (setq deft-directory (concat org-directory "/deft/"))
  (setq deft-extensions '("org"))
  (setq deft-use-filter-string-for-filename t)
  (setq deft-auto-save-interval 0) ;; disable
  (setq deft-file-naming-rules ;; kebab-case
        '((noslash . "-")
          (nospace . "-")
          (case-fn . downcase))))

(use-package eglot
  :ensure nil
  :general
  (+local-leader-def :keymaps 'eglot-mode-map
    "=" 'eglot-format
    "f" '(:ignore t :wk "find")
    "f." 'xref-find-by-kind
    "h" '(:ignore t :wk "hierarchy")
    "hc" 'eglot-show-call-hierarchy
    "ht" 'eglot-show-type-hierarchy)
  :init
  (setq eglot-autoshutdown t)
  (setq eglot-sync-connect nil)
  (setq eglot-extend-to-xref t)
  (setq eglot-events-buffer-config '(:size 0 :format full)))

(use-package consult-eglot
  :general
  (+local-leader-def :keymaps 'eglot-mode-map
    "fs" 'consult-eglot-symbols))

(use-package consult-eglot-embark
  :after consult-eglot embark
  :demand t
  :config
  (consult-eglot-embark-mode))

(use-package dape
  :init
  (setq dape-buffer-window-arrangement 'gud)
  (setq dape-breakpoint-margin-string "●")
  :config
  (dape-breakpoint-global-mode)
  :hook
  (kill-emacs-hook . dape-breakpoint-save)
  (after-init-hook . dape-breakpoint-load))

(use-package mason
  :hook
  (after-init-hook . mason-ensure))

(use-package treesit
  :ensure nil
  :init
  (setq treesit-font-lock-level 4)
  (setq treesit-enabled-modes t))

(use-package refactor
  :ensure nil
  :general
  (+local-leader-def :keymaps '(prog-mode-map eglot-mode-map)
    "a" 'refactor
    "R" 'refactor-rename))

(use-package elisp-mode
  :ensure nil
  :init
  (setq elisp-fontify-semantically t))

(use-package highlight-defined
  :init
  (setq highlight-defined-face-use-itself t)
  :hook
  (emacs-lisp-mode-hook . highlight-defined-mode))

(use-package highlight-quoted
  :hook
  (emacs-lisp-mode-hook . highlight-quoted-mode))

(use-package macrostep
  :general
  (+local-leader-def :keymaps 'emacs-lisp-mode-map
    "m" 'macrostep-expand))

(use-package elisp-def
  :general
  (+local-leader-def :keymaps 'emacs-lisp-mode-map
    "d" 'elisp-def))

(use-package package-lint)

(use-package package-lint-flymake
  :hook
  (emacs-lisp-mode-hook . package-lint-flymake-setup))

(use-package clojure-ts-mode)

(use-package cider
  :general
  (+local-leader-def :keymaps 'clojure-ts-mode-map
    "c" '(:ignore t           :wk "connect")
    "cc" '(cider-jack-in      :wk "jack-in")
    "cj" '(cider-jack-in-clj  :wk "jack-in-clj")
    "cs" '(cider-jack-in-cljs :wk "jack-in-cljs")
    "cC" '(cider-connect      :wk "connect")
    "cR" '(cider-restart      :wk "restart")
    "cQ" '(cider-quit         :wk "quit")

    "b" '(:ignore t           :wk "buffer")
    "bs" 'cider-scratch

    "=" '(cider-format-buffer :wk "format"))
  :init
  (setq cider-eldoc-display-context-dependent-info t)
  :hook
  (clojure-ts-mode-hook . cider-mode))

(use-package clj-refactor
  :disabled
  :general
  (+local-leader-def :keymaps 'clojure-ts-mode-map
    "R" '(hydra-cljr-help-menu/body :wk "refactor"))
  :hook
  (clojure-ts-mode-hook . clj-refactor-mode))

(use-package eglot-java
  :hook
  (java-ts-mode-hook . eglot-java-mode))

(use-package jarchive
  :hook
  (after-init-hook . jarchive-mode))

(use-package go-ts-mode
  :ensure nil
  :init
  (setq go-ts-indent-offset 4)
  :config
  (put 'go-ts-mode-build-tags 'safe-local-variable #'listp)
  :hook
  (go-ts-mode-hook . eglot-ensure))

(use-package makefile-executor
  :general
  (+local-leader-def :keymaps 'makefile-mode-map
    "e" 'makefile-executor-execute-target)
  :hook
  (makefile-mode-hook . makefile-executor-mode))

(use-package plantuml-mode
  :general
  (+local-leader-def :keymaps 'plantuml-mode-map
    "p" '(plantuml-preview :wk "preview"))
  :init
  (setq plantuml-output-type (if (display-images-p) "png" "txt"))
  (setq plantuml-default-exec-mode 'executable))

(use-package sql
  :ensure nil
  :general
  (+local-leader-def :keymaps 'sql-mode-map
    "c" '(:ignore t :wk "connect")
    "cc" '(sql-connect :wk "connect")

    "e" '(:ignore t :wk "eval")
    "ee" '(sql-send-paragraph :wk "paragraph")
    "el" '(sql-send-line-and-next :wk "line and next")
    "eb" '(sql-send-buffer :wk "buffer")
    "er" '(sql-send-region :wk "region")
    "es" '(sql-send-string :wk "string")

    "l" '(:ignore t :wk "list")
    "la" '(sql-list-all :wk "all")
    "lt" '(sql-list-table :wk "table"))
  :init
  (setq sql-connection-alist '((pg-local
                                (sql-product 'postgres)
                                (sql-port 5432)
                                (sql-server "localhost")
                                (sql-user "postgres")
                                (sql-password "postgres")
                                (sql-database "postgres")))))

(use-package markdown-ts-mode
  :ensure nil
  :init
  (setq markdown-ts-inline-images t))

(use-package markdown-ts-mode-x
  :ensure nil
  :hook
  (markdown-ts-mode-hook . markdown-ts-toc-update-before-save-mode))

(use-package grip-mode
  :general
  (+local-leader-def :keymaps 'markdown-ts-mode-map
    "p" 'grip-mode))

(use-package json-ts-mode
  :ensure nil
  :mode ("\\.json\\'" . json-ts-mode)
  :general
  (+local-leader-def :keymaps 'json-ts-mode-map
    "=" '(json-pretty-print-buffer :wk "format")))

(use-package yaml-ts-mode
  :ensure nil
  :preface
  ;; TODO: move to evil-collection
  (defun +yaml-ts-mode-set-evil-shift-width ()
    (setq-local evil-shift-width yaml-ts-indent-offset))
  :init
  (setq yaml-ts-mode-yamllint-options
        '("-d" "{extends: relaxed, rules: {line-length: {max: 120}}}"))
  :hook
  (yaml-ts-mode-hook . +yaml-ts-mode-set-evil-shift-width))

(use-package lua-ts-mode
  :ensure nil
  :mode ("\\.lua\\'" . lua-ts-mode)
  :interpreter ("\\<lua\\(?:jit\\)?" . lua-ts-mode)
  :hook
  (lua-ts-mode-hook . eglot-ensure))

(use-package executable
  :ensure nil
  :hook
  (after-save-hook . executable-make-buffer-file-executable-if-script-p))

(use-package fish-mode)

(use-package vimrc-mode)

(use-package ssh-config-mode)

(use-package protobuf-mode)

(use-package dockerfile-ts-mode
  :ensure nil
  :mode ("\\(?:Dockerfile\\(?:\\..*\\)?\\|\\.[Dd]ockerfile\\)\\'" . dockerfile-ts-mode))

(use-package toml-ts-mode
  :ensure nil
  :init
  (add-to-list 'major-mode-remap-alist '(conf-toml-mode . toml-ts-mode)))

(use-package editorconfig
  :ensure nil
  :hook
  (after-init-hook . editorconfig-mode))

(use-package docker)

(use-package jinja2-mode
  :mode "\\.j2\\'")

(use-package ansible-vault-with-editor
  :disabled
  :vc (:url "https://github.com/rynffoll/ansible-vault-with-editor" :rev :newest)
  :general
  (+local-leader-def :keymaps 'yaml-ts-mode-map
    "e" '(ansible-vault-with-editor-edit :wk "edit")
    "E" '(ansible-vault-with-editor-encrypt :wk "encrypt")
    "D" '(ansible-vault-with-editor-decrypt :wk "decrypt")))

(use-package mise-mode
  :ensure nil
  :hook
  (mise-mode-hook . eglot-ensure)
  :config
  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs
                 `((mise-mode :language-id "toml") ,mise-program "lsp"))))

(use-package mise-env
  :ensure nil
  :hook
  (after-init-hook . mise-env-mode))

(use-package mise-env-ghostel
  :ensure nil
  :hook
  (ghostel-pre-spawn-hook . mise-env-ghostel))

(use-package proced
  :ensure nil
  :init
  (setq proced-enable-color-flag t)
  (setq proced-auto-update-flag 'visible))

(use-package proced-narrow
  :general
  (proced-mode-map
   "M-n" 'proced-narrow))

(use-package disk-usage)

(use-package daemons)

(use-package keycast
  :init
  (setq keycast-tab-bar-location 'tab-bar-format-global)
  (setq keycast-tab-bar-format "%K")
  (setq keycast-tab-bar-minimal-width 2))

(use-package dothttp
  :ensure nil
  :mode ("\\.http\\'" . dothttp-mode))

(use-package dothttp-grpc
  :ensure nil
  :demand t
  :after dothttp)

(use-package flamegraph)

(use-package review
  :ensure nil
  :demand t
  :preface
  (defun +review-flymake-in-eglot ()
    "Add `review-flymake' to Eglot's buffer-local Flymake backends."
    (when (eglot-managed-p)
      (add-hook 'flymake-diagnostic-functions #'review-flymake nil t)))
  :general
  (+leader-def
    "r"  '(:ignore t :wk "review")
    "rn" 'review-note
    "re" 'review-edit
    "ro" 'review-open
    "rs" 'review-send)
  :init
  (setq review-send-function #'claude-code-ide-send-prompt)
  :config
  (with-eval-after-load 'claude-code-ide-transient
    (transient-define-prefix +review-menu ()
      "Code review menu."
      ["Review"
       ("s" "Send" review-send)])
    (transient-append-suffix 'claude-code-ide-menu 'claude-code-ide-debug-menu
      '("R" "Code Review" +review-menu)))
  (with-eval-after-load 'org-capture
    (add-to-list 'org-capture-templates review-capture-template t))
  (add-hook 'flymake-diagnostic-functions #'review-flymake)
  ;; review.org wires its own save/revert hooks via a -*- cookie; whitelist them
  (add-to-list 'safe-local-variable-values
               '(after-save-hook . review-after-review-change))
  (add-to-list 'safe-local-variable-values
               '(after-revert-hook . review-after-review-change))
  :hook
  (eglot-managed-mode-hook . +review-flymake-in-eglot))

(defun +rebased ()
  "Open the current project root in the Rebased Git client."
  (interactive)
  (let ((root (expand-file-name
               (if-let* ((proj (project-current)))
                   (project-root proj)
                 default-directory))))
    (start-process "rebased" nil "open" "-na" "Rebased" "--args" root)
    (message "Opening Rebased in %s…" root)))

(use-package package-report
  :ensure nil)

(use-package gptel
  :general
  (+local-leader-def :keymaps 'gptel-mode-map
    "." 'gptel-menu)
  (embark-general-map
   "." #'gptel-menu)
  :init
  (setq gptel-default-mode 'org-mode)
  (setq gptel-model 'gpt-5-mini)
  (setq gptel-backend (gptel-make-gh-copilot "Copilot"))
  :hook
  (gptel-post-stream-hook . gptel-auto-scroll)
  (gptel-post-response-functions . gptel-end-of-response))

;; https://github.com/doomemacs/modules/blob/main/modules/tools/llm/packages.el
(use-package gptel-magit
  :vc (:url "https://github.com/ArthurHeymans/gptel-magit" :rev :newest)
  :hook
  (magit-mode-hook . gptel-magit-install))

(use-package claude-code-ide
  :vc (:url "https://github.com/manzaltu/claude-code-ide.el" :rev :newest)
  :general
  (project-prefix-map
   "a" 'claude-code-ide-menu)
  :preface
  (defvar +claude-code-ide-consult-buffer
    `( :name     "Claude Code"
       :narrow   (?c . "Claude Code")
       :hidden   t
       :category buffer
       :face     consult-buffer
       :history  buffer-name-history
       :state    ,#'consult--buffer-state
       :items
       ,(lambda () (consult--buffer-query
                    :sort 'visibility
                    :predicate #'claude-code-ide--session-buffer-p
                    :as #'consult--buffer-pair)))
    "Claude Code agent buffers, for `consult-buffer'.")
  (defvar +claude-code-ide-consult-project-buffer
    `( :name   "Project Claude Code"
       :narrow (?C . "Project Claude Code")
       :items
       ,(lambda () (consult--buffer-query
                    :sort 'visibility
                    :directory 'project
                    :predicate #'claude-code-ide--session-buffer-p
                    :as #'consult--buffer-pair))
       ,@+claude-code-ide-consult-buffer)
    "Like `+claude-code-ide-consult-buffer' but only this project's agents.")
  :init
  (setq claude-code-ide-terminal-backend 'ghostel)
  (setq claude-code-ide-use-side-window nil)
  (setq claude-code-ide-show-claude-window-in-ediff nil)
  ;; (setq claude-code-ide-switch-tab-on-ediff nil) ;; it doesn't work (the same tab names)
  (setq claude-code-ide-use-ide-diff nil) ;; it's not useful in my config, switch back doesn't work
  (setq claude-code-ide-share-opened-file nil)
  (add-to-list 'project-switch-commands '(claude-code-ide-menu "Claude Code") t)
  :config
  (claude-code-ide-emacs-tools-setup)
  (with-eval-after-load 'consult
    (add-to-list 'consult-buffer-sources '+claude-code-ide-consult-buffer t)
    (add-to-list 'consult-buffer-sources '+claude-code-ide-consult-project-buffer t)))

(use-package tab-bar-tree-agents
  :ensure nil
  :preface
  (defun +popbuf-frame-tab-bar-tree-agents ()
    "Toggle the agent tree in a `popbuf-frame'."
    (interactive)
    (popbuf-frame #'tab-bar-tree-agents-render
                  '((window-parameters (mode-line-format) (tab-line-format)))))
  (defun +tab-bar-tree-agents-icon (name)
    "Return the codicon NAME as an agent tree icon."
    (require 'nerd-icons)
    (concat (nerd-icons-codicon name)
            ;; Terminals: the icon covers the next cell.
            (propertize " " 'display '(when (display-graphic-p) . ""))))
  :config
  (setq tab-bar-tree-agents-tab-color-function #'tab-bar-theme-tab-color)
  (setq tab-bar-tree-agents-icon (+tab-bar-tree-agents-icon "nf-cod-copilot"))
  (setq tab-bar-tree-agents-status-icons
        (mapcar (pcase-lambda (`(,status . ,name))
                  (cons status (+tab-bar-tree-agents-icon name)))
                '((error . "nf-cod-copilot_error")
                  (blocked . "nf-cod-copilot_blocked")
                  (flag . "nf-cod-copilot_warning")
                  (working . "nf-cod-copilot_in_progress")
                  (done . "nf-cod-copilot_success")
                  (idle . "nf-cod-copilot_snooze")))))

(use-package tab-bar-tree-agents-claude
  :ensure nil
  :after tab-bar-tree-agents
  :demand t
  :config
  (setq tab-bar-tree-agents-backend tab-bar-tree-agents-claude-backend))

(use-package copilot
  :general
  (copilot-completion-map
   "C-j" 'copilot-next-completion
   "C-k" 'copilot-previous-completion
   "C-n" 'copilot-next-completion
   "C-p" 'copilot-previous-completion)
  :init
  (setq copilot-indent-offset-warning-disable t)
  :hook
  ;; (after-init-hook . global-copilot-mode)
  (prog-mode-hook . copilot-mode)
  (conf-mode-hook . copilot-mode)
  (git-commit-mode-hook . copilot-mode)
  (yaml-ts-mode-hook . copilot-mode))

(use-package crux)

(use-package string-inflection)
