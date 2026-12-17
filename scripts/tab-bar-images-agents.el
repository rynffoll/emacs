;;; tab-bar-images-agents.el --- Draw the image of tab-bar-tree-agents -*- lexical-binding: t; -*-

;;; Commentary:

;; Draws user-lisp/tab-bar-tree-agents/images/tab-bar-tree-agents.svg.
;; Load it in the running Emacs, e.g. with `make images'.

;;; Code:

(load (expand-file-name "tab-bar-images" (file-name-directory load-file-name))
      nil t)

(defconst tab-bar-images--agents
  '("tab-bar-tree-agents"
    ((tab-bar-tree-agents-status-icons . working)
     "agents"
     (("●¹" working) (" ●⁴" done))
     "header: the most urgent status's icon, counts of sessions")
    ((tab 0 (("  " pad) ("1 *scratch*" fg)) nil)
     (current 0 (("⌵ " marker) ("2 emacs" 15))
              "tab, several sessions: a node each")
     (node 2 (("› " marker) ("emacs" 15) ("●" done 15)
              ("Emacs doctor skill" message 16.71)
              ("master  opus-5-5" node right))
           "session: name · status · title, italic · branch model")
     (node 2 (("› " marker) ("emacs:test" 15) ("●" working 15)
              ("1 shell still running" text 16.71)
              ("master  opus-5-5" node right))
           "a second session: emacs:test, from *claude-code[emacs:test]*")
     (tab 0 (("› " marker) ("3 notes" 5) ("·" idle 15)
             ("Release notes draft" message 16.71) ("opus-5-5" node right))
          "tab, 1 session: on its line, tab-bar-tree-agents--tab-name-format")
     (group 0 (("⌵ " marker) ("project-a" 14)) nil)
     (tab 2 (("› " marker) ("4 main" 13) ("●" done 15)
             ("Merge PROJ-456 into stable" message 16.71)
             ("PROJ-456  opus-5-5" node right))
          nil)
     (tab 2 (("⌵ " marker) ("5 PROJ-123" 16) ("●" done 15)
             ("Drop the test reports job" message 16.71)
             ("PROJ-123  opus-5-5" node right))
          "open: the session's events")
     (node 4 (("12:01:05" node 6.43) ("●" done 15) ("Edit" text 16.71)
              ("ci.yml" text 27.11))
           "event: time · status · tool, 12 columns · label")
     (node 4 (("12:00:40" node 6.43) ("·" idle 15) ("Read" text 16.71)
              ("ci.yml" text 27.11))
           nil)
     (tab 2 (("› " marker) ("6 PROJ-456" 5) ("·" idle 15)
             ("Feature flags" message 16.71) ("PROJ-456  opus-5-5" node right))
          nil)
     (group 0 (("› " marker) ("7 project-b" 2) ("●¹" done 15))
            "folded group: its counts"))
    (("columns" "x :time :status :message :end — tab-bar-tree-agents--layout")
     ("session" "tab-bar-tree-agents-session BUFFER: RET visits, TAB its events")
     ("folded" "a folded tab with sessions: the most urgent, \"name: message ⁺N\"")
     ("data" "tab-bar-tree-agents-backend: :buffers :name :transcript :parse"))
    "tab-bar-tree-agents-render → tab-bar-tree-render with"
    ("tab-bar-tree-tab-nodes-function   tab-bar-tree-agents--tab-nodes"
     "tab-bar-tab-name-format-function  tab-bar-tree-agents--tab-name-format"
     "tab-bar-tree-title, header-format tab-bar-tree-agents--with-settings")))

(tab-bar-images-write
 "user-lisp/tab-bar-tree-agents/images/tab-bar-tree-agents.svg"
 tab-bar-images--agents)

;;; tab-bar-images-agents.el ends here
