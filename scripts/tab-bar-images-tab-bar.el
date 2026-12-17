;;; tab-bar-images-tab-bar.el --- Draw the image of the tabs of the config -*- lexical-binding: t; -*-

;;; Commentary:

;; Draws images/tab-bar.svg.
;; Load it in the running Emacs, e.g. with `make images'.

;;; Code:

(load (expand-file-name "tab-bar-images" (file-name-directory load-file-name))
      nil t)

(defconst tab-bar-images--tab-bar
  '("tab-bar"
    (tab-bar-tree-button
     "tabs"
     (("●¹" working) (" ●³" done) (" ⚑¹" error))
     "header: tab-bar-tree-header-format, a summary from tab-bar-status")
    ((tab 0 (("  " pad) ("1 *scratch*" fg))
          "tab: color bar, tab-bar-color-bar-tab-name-format")
     (current 0 (("⌵ " marker) ("2 emacs " 15) ("●" working))
              "current tab: status indicator, tab-bar-status-tab-name-format")
     (node 2 (("  " pad) ("1 shell still running" node))
           "node, a message: tab-bar-status-tab-messages, here from ghostel")
     (tab 0 (("  " pad) ("3 notes " 5) ("⚑" error))
          "tab with a mark: a status set by hand, tab-bar-status-toggle")
     (group 0 (("⌵ " marker) ("project-a" 14))
            "group: a repo, tab-bar-project-group-function")
     (tab 2 (("  " pad) ("4 main " 13) ("●" done))
          "in a group: short name, tab-bar-project-tab-name-format-group")
     (tab 2 (("› " marker) ("5 PROJ-123 " 16) ("●" done)) nil)
     (tab 2 (("  " pad) ("6 PROJ-456" 5)) nil)
     (group 0 (("› " marker) ("7 project-b " 2) ("●¹" done))
            "folded group: its counts, tab-bar-status-tab-group-format")
     (tab 0 (("  " pad) ("9 dotfiles" 3)) nil))
    nil nil nil)
  "The tab-bar card: the packages of the config in the tree.")

(tab-bar-images-write "images/tab-bar.svg" tab-bar-images--tab-bar)

;;; tab-bar-images-tab-bar.el ends here
