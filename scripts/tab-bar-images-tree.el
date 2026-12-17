;;; tab-bar-images-tree.el --- Draw the image of tab-bar-tree -*- lexical-binding: t; -*-

;;; Commentary:

;; Draws user-lisp/tab-bar-tree/images/tab-bar-tree.svg.
;; Load it in the running Emacs, e.g. with `make images'.

;;; Code:

(load (expand-file-name "tab-bar-images" (file-name-directory load-file-name))
      nil t)

(defconst tab-bar-images--tree
  '("tab-bar-tree"
    (tab-bar-tree-button
     "tabs"
     (("●¹" working) (" ●³" done) (" ⚑¹" error))
     "header: tab-bar-tree-header-format, its title and a summary")
    ((tab 0 (("  " pad) ("1 *scratch*" fg)) nil)
     (current 0 (("⌵ " marker) ("2 emacs " 15) ("●" working))
              "current tab: filled, tab-bar-tree-current-tab-background-function")
     (node 2 (("  " pad) ("1 shell still running" node))
           "node, a string: (:label STRING), here from tab-bar-status")
     (tab 0 (("  " pad) ("3 notes " 5) ("⚑" error)) nil)
     (group 0 (("⌵ " marker) ("project-a" 14))
            "group: tab-bar-tab-group-format-function")
     (tab 2 (("  " pad) ("4 main " 13) ("●" done))
          "in a group: short name, tab-bar-project-tab-name-format-group")
     (tab 2 (("⌵ " marker) ("5 PROJ-123 " 16) ("●" done))
          "tab with nodes: fold marker, tab-bar-tree-tab-name-format-marker")
     (node 4 (("⌵ " marker) ("claude" node))
           "node: :label, :key, :folded, :children")
     (node 4 (("    " pad) ("Edit cart.el" node))
           "node under a node: indented by tab-bar-tree--node-step")
     (tab 2 (("  " pad) ("6 PROJ-456" 5)) nil)
     (group 0 (("› " marker) ("7 project-b " 2) ("●¹" done))
            "folded group: its tabs hidden")
     (tab 0 (("  " pad) ("9 dotfiles" 3)) nil))
    (("tab" "tab-bar-tree-fold (tab . NAME), tab-bar-tree (tab . I): RET selects")
     ("group" "tab-bar-tree-fold (group . NAME): TAB folds")
     ("node" "tab-bar-tree-fold (node . KEY), else its parent's; :action on RET")
     ("node" "face tab-bar-tree-node; nodes start at X, the tab label's x")
     ("bars" "tab-bar-color-bar: the tab's color; thick on the current tab"))
    "tab-bar-tree-tab-nodes-function (TAB I) →"
    ("(:folded nil"
     " :children ((:key a :label \"claude\" :folded nil"
     "             :children (\"Edit cart.el\"))))")))

(tab-bar-images-write
 "user-lisp/tab-bar-tree/images/tab-bar-tree.svg"
 tab-bar-images--tree)

;;; tab-bar-images-tree.el ends here
