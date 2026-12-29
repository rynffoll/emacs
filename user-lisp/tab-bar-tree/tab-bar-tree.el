;;; tab-bar-tree.el --- The tab bar's tabs as a tree in a side window -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ruslan Kamashev

;; Author: Ruslan Kamashev
;; Version: 0.1
;; Package-Requires: ((emacs "32.1"))
;; Keywords: convenience, frames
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

;; Prototype.  Shows the tab bar's tabs in a fixed-width side window,
;; one per line, grouped by tab group.  You can fold groups, tabs with
;; nodes, and nodes.
;;
;; Labels come from `tab-bar-tab-name-format-function' and
;; `tab-bar-tab-group-format-function', so the tree shows the same
;; hints, marks, indicators and colors as the tab bar.
;;
;; `tab-bar-tree-mode' shows the tree and hides the tab bar.  The
;; tree's header line replaces the tab bar; it is built from
;; `tab-bar-tree-header-format' as the tab bar is from `tab-bar-format'.

;;; Code:

(require 'tab-bar)
(require 'face-remap)

(defgroup tab-bar-tree nil
  "The tab bar's tabs as a tree in a side window."
  :group 'tab-bar
  :prefix "tab-bar-tree-")

(defcustom tab-bar-tree-display-alist
  '((side . left) (slot . -100) (window-width . 32))
  "Display parameters for `display-buffer-in-side-window'.
`window-width', in columns, is applied on every render.  A tree window
is not created on a frame narrower than twice that width."
  :type 'alist
  :group 'tab-bar-tree)

(defcustom tab-bar-tree-tab-background nil
  "Non-nil means labels keep the background of their faces.
If nil, labels use the default background.  Then only the indicator and
`tab-bar-tree-current-tab-background-function' mark the current tab.
Takes effect on the next render, e.g. \\[tab-bar-tree-refresh]."
  :type 'boolean
  :group 'tab-bar-tree)

(defcustom tab-bar-tree-current-tab-background-function nil
  "Function returning the background of the current tab's line, or nil.
Called with TAB and I, as `tab-bar-tab-name-format-function'.  The
background spans the window width.  A nil value of the option or of the
function means no background."
  :type '(choice (const :tag "None" nil) function)
  :group 'tab-bar-tree)

(defcustom tab-bar-tree-tab-nodes-function nil
  "Function returning the nodes shown under a tab.
Called with TAB and I, as `tab-bar-tab-name-format-function'.  Returns
a list of nodes.  A node is a plist, or a string for (:label STRING):

  :label       its text, or a function returning it, called when the
               line is drawn
  :key         identifies it for folding
  :children    nodes under it, folded with it if it has a :key
  :folded      non-nil if it is folded by default
  :properties  text properties of its line
  :action      function called by `tab-bar-tree-select' on its line

Instead of a list, it can return (:children NODES :folded FOLDED).
FOLDED non-nil folds the tab by default.  Put
`tab-bar-tree-tab-name-format-marker' in
`tab-bar-tab-name-format-functions' to show the tab's fold marker.
Call `tab-bar-tree-update' when the nodes change."
  :type '(choice (const :tag "None" nil) function)
  :group 'tab-bar-tree)

(defface tab-bar-tree-node '((t :inherit shadow :height 0.8))
  "Face of the lines of nodes under a tab.
See `tab-bar-tree-tab-nodes-function'."
  :group 'tab-bar-tree)

(defcustom tab-bar-tree-title "tabs"
  "Title of the tree, shown by `tab-bar-tree-header-format-title'.
A string in the `shadow' face, or a function with no arguments that
returns the string."
  :type '(choice string function)
  :group 'tab-bar-tree)

(defcustom tab-bar-tree-header-format '(tab-bar-tree-format-button
                                        tab-bar-separator
                                        tab-bar-tree-header-format-group
                                        tab-bar-tree-header-format-align-right
                                        tab-bar-format-global)
  "Template for the items of the tree's header line.
As in `tab-bar-format', each item is a function returning a string, a
list of menu-item elements, or nil.  Functions are called in the buffer
of the frame's selected window.  Items after
`tab-bar-tree-header-format-align-right' are right-aligned.  The header
line is rebuilt on each render and by `tab-bar-tree-update-header-line'."
  :type 'hook
  :options '(tab-bar-tree-format-button
             tab-bar-tree-header-format-title
             tab-bar-tree-header-format-group
             tab-bar-tree-header-format-group-truncated
             tab-bar-separator
             tab-bar-tree-header-format-align-right
             tab-bar-format-global)
  :initialize #'custom-initialize-default
  :set (lambda (sym val)
         (set-default sym val)
         (tab-bar-tree-update-header-line))
  :group 'tab-bar-tree)

(defcustom tab-bar-tree-button "≡"
  "Label of the button that toggles `tab-bar-tree-mode'.
Used by `tab-bar-tree-format-button'."
  :type 'string
  :group 'tab-bar-tree)

(defcustom tab-bar-tree-refresh-commands
  '(tab-bar-rename-tab)
  "Commands that modify a tab in place; the tree is refreshed after each.
Other tab changes are caught by tab-bar hooks and advice on
`tab-bar-tabs-set'.  Read when the mode is enabled."
  :type '(repeat function)
  :group 'tab-bar-tree)

(defvar tab-bar-tree--hook-alist
  '((tab-bar-tab-post-select-functions tab-bar-tree--show)
    ;; The automatic name of the current tab follows its selected window.
    (window-buffer-change-functions tab-bar-tree--window-change)
    (window-selection-change-functions tab-bar-tree--window-change)
    (tab-bar-tab-post-open-functions tab-bar-tree--show)
    (tab-bar-tab-post-change-group-functions tab-bar-tree--show)
    ;; Label colors depend on the theme.
    (enable-theme-functions tab-bar-tree--theme-changed)
    (disable-theme-functions tab-bar-tree--theme-changed)
    (after-make-frame-functions tab-bar-tree--after-make-frame))
  "List of (HOOK FUNCTION) entries added by the mode.
They go after the hook's other functions, e.g.
`tab-bar-move-tab-to-group' or one clearing a mark.")

(defvar tab-bar-tree-buffer-name "*tab-bar-tree*"
  "Base name of the tree buffers.
A frame's tree buffer name ends in its `frame-id'.")

(defvar-local tab-bar-tree--frame nil
  "Frame whose tabs the tree buffer shows.")
;; Survives a repeated call of `tab-bar-tree-buffer-mode' in the buffer.
(put 'tab-bar-tree--frame 'permanent-local t)

(defvar-local tab-bar-tree--toggled nil
  "Fold keys of the groups, tabs and nodes not in their default state.")

(defvar-local tab-bar-tree-render-function #'tab-bar-tree-render
  "Function rendering the tree buffer, called in its frame.
Folding and `tab-bar-tree-refresh' call it.")

(defconst tab-bar-tree-fold-markers '("› " . "⌵ ")
  "Fold markers of tabs and nodes: (FOLDED . OPEN).")

;; PERF: No text properties: they slow down the next formatters.
(defconst tab-bar-tree--no-marker
  (make-string (string-width (car tab-bar-tree-fold-markers)) ?\s)
  "Blank as wide as a fold marker, for tabs that do not fold.")

(defvar tab-bar-tree--nodes nil
  "Alist of tab numbers and (:children NODES :open OPEN), while rendering.")

(defvar tab-bar-tree--hint-format nil
  "Format string for padded tab numbers, while rendering, or nil.")

(defvar tab-bar-tree-render-window nil
  "Window the tree buffer is rendered for, while rendering, or nil.
The window can be on an invisible frame, e.g. that of a popup.")

(defvar-local tab-bar-tree--stale nil
  "Non-nil if an update skipped the buffer while it was hidden.")

(defvar-local tab-bar-tree--rendered-width nil
  "Body width in pixels of the window the buffer was rendered for.")

(defvar-local tab-bar-tree--tab-name nil
  "Name of the current tab at the last render.")

(defun tab-bar-tree--buffer-name (&optional frame)
  "Return the name of FRAME's tree buffer."
  (format "%s<%d>" tab-bar-tree-buffer-name (frame-id frame)))

(defun tab-bar-tree--buffer (&optional frame)
  "Return FRAME's tree buffer, creating it if needed."
  (let ((name (tab-bar-tree--buffer-name frame)))
    (or (get-buffer name)
        (with-current-buffer (get-buffer-create name)
          (tab-bar-tree-buffer-mode)
          (setq tab-bar-tree--frame (or frame (selected-frame)))
          (add-hook 'after-delete-frame-functions #'tab-bar-tree--after-delete-frame)
          (current-buffer)))))

(defun tab-bar-tree-buffers ()
  "Return the tree buffers of all frames."
  ;; PERF: By name, not a scan of all buffers: it runs on each blink.
  (seq-keep (lambda (frame) (get-buffer (tab-bar-tree--buffer-name frame)))
            (frame-list)))

(defvar-keymap tab-bar-tree-buffer-mode-map
  :doc "Keymap for `tab-bar-tree-buffer-mode'."
  :parent special-mode-map
  "RET"     #'tab-bar-tree-select
  "TAB"     #'tab-bar-tree-toggle-fold
  ;; Keep `mouse-drag-region' from selecting the tree window on press.
  "<down-mouse-1>" #'ignore
  "<mouse-1>" #'tab-bar-tree-select
  ;; Keep a double click from toggling a group twice.
  "<double-mouse-1>" #'ignore
  "<triple-mouse-1>" #'ignore
  "n"       #'next-line
  "p"       #'previous-line
  "g"       #'tab-bar-tree-refresh)

(defun tab-bar-tree--leave-window ()
  "Select the most recently used window other than the tree window.
`get-mru-window' skips the tree window because it is dedicated,
`no-other-window' and selected."
  (when-let* ((other (get-mru-window nil nil t t)))
    (select-window other)))

(defun tab-bar-tree-select (&optional event)
  "Select the tab, fold the group or run the action of the current line.
If EVENT is a mouse event, act on the clicked line instead."
  (interactive (list last-input-event))
  (let* ((position (and (mouse-event-p event) (event-start event)))
         (window (if position (posn-window position) (selected-window)))
         (buffer (window-buffer window))
         ;; Read the properties at line start, wherever point is.
         (bol (with-selected-window window
                (when position (goto-char (posn-point position)))
                (pos-bol)))
         (line (get-text-property bol 'tab-bar-tree buffer))
         (action (get-text-property bol 'tab-bar-tree-action buffer))
         (tab-p (eq (car-safe line) 'tab))
         (frame (buffer-local-value 'tab-bar-tree--frame buffer)))
    (if action
        (with-selected-window window
          (funcall action))
      (cond
       ;; In a child frame, e.g. a popup, selecting a tab dismisses the tree.
       ((frame-parent (window-frame window))
        (when tab-p
          (quit-window nil window)
          (select-frame-set-input-focus frame)))
       ;; Leave the tree first, else the old tab saves it as selected.  A
       ;; group toggle from the keyboard keeps focus.
       ((and (eq window (selected-window)) (or position tab-p))
        (tab-bar-tree--leave-window)))
      (with-selected-frame frame
        (pcase line
          (`(tab . ,i) (tab-bar-select-tab i))
          (`(group . ,group)
           ;; After a click, another buffer is current.
           (with-current-buffer buffer
             (tab-bar-tree-toggle-fold (cons 'group group)))))))))

(defun tab-bar-tree--render-buffer ()
  "Render the current tree buffer, in its frame."
  (let ((buffer (current-buffer)))
    ;; Selecting the frame makes its window's buffer current.
    (with-selected-frame tab-bar-tree--frame
      (with-current-buffer buffer
        (funcall tab-bar-tree-render-function)))))

(defun tab-bar-tree-folded-p (key &optional default)
  "Return non-nil if KEY is folded in the current tree buffer.
KEY is (group . NAME), (tab . NAME) or (node . ID), ID a node's :key.
DEFAULT non-nil means KEY is folded unless toggled."
  (xor default (member key tab-bar-tree--toggled)))

(defun tab-bar-tree-tab-open-p (i)
  "Return non-nil if the nodes under the tab at number I are shown.
Valid only while rendering."
  (plist-get (alist-get i tab-bar-tree--nodes) :open))

(defun tab-bar-tree--tab-key (tab)
  "Return the fold key of TAB."
  (cons 'tab (alist-get 'name tab)))

(defun tab-bar-tree-toggle-fold (key)
  "Fold KEY in the current tree buffer, or unfold it if folded.
KEY is as for `tab-bar-tree-folded-p'.  Interactively, KEY is the fold
key of the current line: that of its group, tab or node, or of the
node's parent."
  (interactive (list (get-text-property (pos-bol) 'tab-bar-tree-fold)))
  (when key
    (setq tab-bar-tree--toggled
          (if (member key tab-bar-tree--toggled)
              (delete key tab-bar-tree--toggled)
            (cons key tab-bar-tree--toggled)))
    (tab-bar-tree--render-buffer)))

;;;###autoload
(defun tab-bar-tree-tab-name-format-marker (name _tab i)
  "Return NAME after the fold marker of the tab at number I, in a tree.
A tab without nodes gets a blank as wide as the marker.
For `tab-bar-tab-name-format-functions', after the hints."
  (if-let* ((node (alist-get i tab-bar-tree--nodes)))
      (concat (if (plist-get node :children)
                  (tab-bar-tree--marker (plist-get node :open))
                tab-bar-tree--no-marker)
              name)
    name))

;;;###autoload
(defun tab-bar-tree-tab-name-format-hints (name tab i)
  "Return NAME after the number I of TAB, if `tab-bar-tab-hints' is non-nil.
In a tree, pad the number on the left to the width of the largest one.
For `tab-bar-tab-name-format-functions', in place of
`tab-bar-tab-name-format-hints'."
  (if tab-bar-tree--hint-format
      (concat (format tab-bar-tree--hint-format i) name)
    (tab-bar-tab-name-format-hints name tab i)))

;;;###autoload
(defun tab-bar-tree-tab-group-format-hints (name _tab i &optional _current-p)
  "Return NAME of a folded group after the padded number I, in a tree.
For `tab-bar-theme-tab-group-format-functions', first."
  (if tab-bar-tree--hint-format
      (concat (format tab-bar-tree--hint-format i) name)
    name))

(defun tab-bar-tree--marker (open)
  "Return the fold marker, open if OPEN is non-nil."
  (propertize (if open (cdr tab-bar-tree-fold-markers) (car tab-bar-tree-fold-markers))
              'face 'shadow
              'tab-bar-tree-marker t))

(defun tab-bar-tree--tab-node (tab i)
  "Return the nodes of TAB at number I as (:children NODES :folded FOLDED).
That is the value of `tab-bar-tree-tab-nodes-function', in one form."
  (let ((items (funcall tab-bar-tree-tab-nodes-function tab i)))
    (if (keywordp (car-safe items))
        items
      (list :children items))))

(defun tab-bar-tree-align-to (x)
  "Return a space that aligns the text after it to X pixels."
  (propertize " " 'display `(space :align-to (,x))))

(defun tab-bar-tree-node-text-width (string)
  "Return the width of STRING in pixels, as the text of a node.
The face `tab-bar-tree-node' is under the faces of STRING."
  (let ((string (copy-sequence string)))
    (add-face-text-property 0 (length string) 'tab-bar-tree-node t string)
    (string-pixel-width string (current-buffer))))

(defun tab-bar-tree--node-step ()
  "Return the indentation of child nodes in pixels: a marker's width."
  (tab-bar-tree-node-text-width (car tab-bar-tree-fold-markers)))

(defun tab-bar-tree-indentation ()
  "Return the indentation of a grouped tab: a space as wide as a fold marker."
  (propertize (tab-bar-tree-align-to
               (string-pixel-width (car tab-bar-tree-fold-markers)
                                   (current-buffer)))
              ;; For `tab-bar-tree--node-x'.
              'tab-bar-tree-marker t))

(defun tab-bar-tree--node-x (line)
  "Return the x in pixels after the fold marker of tab line LINE.
Without a marker, return the x after the indentation."
  (string-pixel-width
   (substring line 0 (or (previous-single-property-change
                          (length line) 'tab-bar-tree-marker line)
                         0))
   (current-buffer)))

(defun tab-bar-tree-child-x (line)
  "Return the x in pixels of the node text under tab line LINE.
LINE includes the indentation of a grouped tab."
  (+ (tab-bar-tree--node-x line) (tab-bar-tree--node-step)))

(defun tab-bar-tree--format-children (children x parent-key)
  "Return the lines of the nodes CHILDREN at X pixels, each after a newline.
PARENT-KEY is the fold key of the lines of nodes that do not fold."
  (let ((text-x (+ x (tab-bar-tree--node-step))))
    (mapconcat
     (lambda (child)
       (let* ((child (if (stringp child) (list :label child) child))
              (label (plist-get child :label))
              (children (plist-get child :children))
              (action (plist-get child :action))
              (fold-key (and (plist-get child :key) children
                             (cons 'node (plist-get child :key))))
              (open (and fold-key
                         (not (tab-bar-tree-folded-p fold-key
                                                     (plist-get child :folded)))))
              (line (concat (tab-bar-tree-align-to (if fold-key x text-x))
                            (and fold-key (tab-bar-tree--marker open))
                            (if (functionp label) (funcall label) label))))
         (add-face-text-property 0 (length line) 'tab-bar-tree-node t line)
         (add-text-properties 0 (length line)
                              `( tab-bar-tree-fold ,(or fold-key parent-key)
                                 ,@(and action `( tab-bar-tree-action ,action
                                                  mouse-face highlight))
                                 ,@(plist-get child :properties))
                              line)
         (concat "\n" line
                 (when open
                   (tab-bar-tree--format-children children text-x fold-key)))))
     children)))

(defun tab-bar-tree-group-open-p (group)
  "Return non-nil if GROUP, a group name or nil, shows its tabs."
  (not (and group (tab-bar-tree-folded-p (cons 'group group)))))

(defun tab-bar-tree--group-string (tab i current-p open-p)
  "Return the group label of TAB at index I.
Pass CURRENT-P to `tab-bar-tab-group-format-function' directly, and
OPEN-P as the value of `tab-bar-show-inactive-group-tabs', which it
reads."
  (let ((tab-bar-show-inactive-group-tabs open-p)
        ;; `tab-bar-tree-tab-group-format-hints' adds the number.
        (tab-bar-tab-hints nil)
        (tab-bar-tree--hint-format (and (not open-p) tab-bar-tree--hint-format)))
    (funcall tab-bar-tab-group-format-function tab i current-p)))

(defun tab-bar-tree--line-id ()
  "Return the tab or group and the fold key of the current line."
  ;; By number, not name: an automatic name follows the buffer.
  (let ((pos (pos-bol)))
    (cons (get-text-property pos 'tab-bar-tree)
          (get-text-property pos 'tab-bar-tree-fold))))

(defun tab-bar-tree--window-places ()
  "Return the places of the points of the current buffer's windows.
A place is (WINDOW ID N COLUMN LINE): the `tab-bar-tree--line-id' of
the point's line, the number of lines with ID before it, the column of
point and the line number."
  (mapcar (lambda (window)
            (save-excursion
              (goto-char (window-point window))
              (let ((id (tab-bar-tree--line-id))
                    (column (- (point) (pos-bol)))
                    (line 1)
                    (n 0))
                (while (zerop (forward-line -1))
                  (incf line)
                  (when (equal (tab-bar-tree--line-id) id)
                    (incf n)))
                (list window id n column line))))
          (get-buffer-window-list nil nil t)))

(defun tab-bar-tree--restore-window-places (places)
  "Move the window points back to their PLACES.
PLACES is as `tab-bar-tree--window-places' returns.  A place whose ID
is gone keeps its line number."
  (pcase-dolist (`(,window ,id ,n ,column ,line) places)
    (when (window-live-p window)
      (let ((pos (save-excursion
                   (goto-char (point-min))
                   (let (found)
                     (while (and (>= n 0) (not (eobp)))
                       (when (equal (tab-bar-tree--line-id) id)
                         (setq found (point)
                               n (1- n)))
                       (forward-line 1))
                     (if found
                         (goto-char found)
                       (goto-char (point-min))
                       (forward-line (1- line))))
                   (min (+ (point) column) (pos-eol)))))
        ;; PERF: Setting a window's point redisplays it.
        (unless (eql pos (window-point window))
          (set-window-point window pos))))))

(defun tab-bar-tree--set-contents (source)
  "Replace the contents of the current buffer with the string SOURCE.
Keep the overlays and markers of unchanged text.  Keep each window
point on its line."
  (let ((inhibit-read-only t))
    (save-restriction
      (widen)
      (let ((old (buffer-string)))
        ;; PERF: Most renders change nothing, many only properties.
        (unless (equal-including-properties old source)
          (let ((places (tab-bar-tree--window-places)))
            (unless (string= old source)
              (tab-bar-tree--replace-text source))
            ;; Unchanged text keeps its old properties: take SOURCE's.
            (let ((inhibit-modification-hooks t)
                  (intervals (object-intervals source)))
              (if intervals
                  (pcase-dolist (`(,beg ,end ,properties) intervals)
                    (set-text-properties (1+ beg) (1+ end) properties))
                (set-text-properties (point-min) (point-max) nil)))
            ;; The new properties have the line ids.
            (tab-bar-tree--restore-window-places places)))))))

(defun tab-bar-tree--replace-text (source)
  "Replace the text of the current buffer with that of string SOURCE.
Keep the overlays and markers of unchanged text."
  ;; Overlays keep their extent in lines and their end column: text
  ;; inserted into one, e.g. that of `hl-line-mode', does not stretch it.
  (let ((empty (= (point-min) (point-max)))
        (extents (mapcar (lambda (overlay)
                           (let ((start (overlay-start overlay))
                                 (end (overlay-end overlay)))
                             (list overlay
                                   (- (line-number-at-pos end)
                                      (line-number-at-pos start))
                                   (save-excursion
                                     (goto-char end)
                                     (current-column)))))
                         (overlays-in (point-min) (point-max)))))
    (replace-region-contents (point-min) (point-max) source)
    ;; Point at the end of empty text stays at the end of SOURCE.
    (when empty
      (goto-char (point-min)))
    (pcase-dolist (`(,overlay ,lines ,column) extents)
      (when (overlay-buffer overlay)
        (move-overlay overlay (overlay-start overlay)
                      (save-excursion
                        (goto-char (overlay-start overlay))
                        (forward-line lines)
                        (move-to-column column)
                        (point)))))))

;;;###autoload
(defun tab-bar-tree-render ()
  "Render the selected frame's tree and return its buffer.
Usable for display outside the side window too, e.g. in a child frame."
  (let* ((buf (tab-bar-tree--buffer))
         (tabs (funcall tab-bar-tabs-function))
         (tab (assq 'current-tab tabs))
         (current-group (funcall tab-bar-tab-group-function tab)))
    (with-current-buffer buf
      ;; Remap first: labels, nodes and the header line are measured
      ;; with the buffer's faces.
      (tab-bar-tree--remap-faces)
      (let* ((tab-bar-tree--nodes nil)
             (tab-bar-tree--hint-format
              (and tab-bar-tab-hints
                   (format "%%%dd " (length (number-to-string (length tabs))))))
             ;; Also on an invisible frame, as for a popup.
             (tab-bar-tree-render-window (get-buffer-window buf t))
             (indentation (tab-bar-tree-indentation))
             (previous-group nil)
             (i 0)
             lines)
        ;; Before any label: a label may be built for another tab, e.g.
        ;; to measure it.
        (when tab-bar-tree-tab-nodes-function
          (seq-do-indexed
           (lambda (tab index)
             (when (tab-bar-tree-group-open-p
                    (funcall tab-bar-tab-group-function tab))
               (let* ((i (1+ index))
                      (node (tab-bar-tree--tab-node tab i))
                      (children (plist-get node :children))
                      (open (and children
                                 (not (tab-bar-tree-folded-p
                                       (tab-bar-tree--tab-key tab)
                                       (plist-get node :folded))))))
                 (push (list i :children children :open open)
                       tab-bar-tree--nodes))))
           tabs))
        (setq tab-bar-tree--tab-name (alist-get 'name tab))
        (dolist (tab tabs)
          (setq i (1+ i))
          (let* ((group (funcall tab-bar-tab-group-function tab))
                 (open-p (tab-bar-tree-group-open-p group)))
            (unless (equal group previous-group)
              (setq previous-group group)
              (when group
                (push (concat (propertize (tab-bar-tree--group-string
                                           ;; Label a folded current group
                                           ;; as an inactive one.
                                           tab i (and open-p (equal group current-group))
                                           open-p)
                                          'tab-bar-tree (cons 'group group)
                                          'tab-bar-tree-fold (cons 'group group)
                                          'mouse-face 'highlight)
                              "\n")
                      lines)))
            (when open-p
              (let* ((node (alist-get i tab-bar-tree--nodes))
                     (children (plist-get node :children))
                     (key (and children (tab-bar-tree--tab-key tab)))
                     (label (propertize
                             (funcall tab-bar-tab-name-format-function tab i)
                             'mouse-face 'highlight))
                     (head (propertize (if group (concat indentation label) label)
                                       'tab-bar-tree-fold key))
                     (body (and (plist-get node :open)
                                (tab-bar-tree--format-children
                                 ;; PERF: Measured only for nodes shown.
                                 children (tab-bar-tree--node-x head) key)))
                     ;; `tab-bar-tree' covers the indentation and nodes,
                     ;; so RET works there.
                     (line (concat (propertize (concat head body)
                                               'tab-bar-tree (cons 'tab i))
                                   "\n")))
                (when-let* (((eq (car tab) 'current-tab))
                            (fn tab-bar-tree-current-tab-background-function)
                            (color (funcall fn tab i)))
                  ;; Include the newline: the background extends to the window
                  ;; edge.  It covers the label's own background.
                  (add-face-text-property 0 (1+ (length head))
                                          `(:background ,color :extend t)
                                          nil line))
                (push line lines)))))
        (tab-bar-tree--set-contents (apply #'concat (nreverse lines)))
        (setq tab-bar-tree--stale nil
              tab-bar-tree--rendered-width
              (and tab-bar-tree-render-window
                   (window-body-width tab-bar-tree-render-window t))))
      (tab-bar-tree--set-header-line))
    buf))

(defun tab-bar-tree--header-format-list (format-list)
  "Return the labels of the items of FORMAT-LIST, concatenated.
FORMAT-LIST is `tab-bar-tree-header-format' or part of it."
  (mapconcat #'tab-bar-tree--menu-item (tab-bar-format-list format-list)))

(defun tab-bar-tree--menu-item (item)
  "Return the label of tab bar menu ITEM.
Make the label a button if ITEM binds a command."
  (pcase-let ((`(,_ menu-item ,label ,binding . ,props) item))
    (if (and (commandp binding) (not (eq binding 'ignore)))
        (propertize label
                    'keymap (define-keymap
                              ;; Bind the press, as `tab-bar-mouse-down-1'
                              ;; does: the layout shifts under the mouse.
                              "<header-line> <down-mouse-1>" binding
                              "<header-line> <mouse-1>" #'ignore)
                    'help-echo (plist-get props :help))
      label)))

(defvar-local tab-bar-tree--header-line nil
  "The tree's header line, from `tab-bar-tree-header-format'.
A list (LEFT LEFT-WIDTH REST REST-WIDTH), widths in pixels: REST is
what follows `tab-bar-tree-header-format-align-right', or nil.")

(defconst tab-bar-tree--header-line-format
  '(:eval (string-replace "%" "%%" (tab-bar-tree--header-fit))))
(put 'tab-bar-tree--header-line-format 'risky-local-variable t)

(defun tab-bar-tree--header-fit ()
  "Return the header line fitted to the selected window.
Truncate its left part so that the right-aligned rest fits after it."
  ;; A header line is evaluated with its window selected.
  (pcase-let ((`(,left ,left-width ,rest ,rest-width)
               tab-bar-tree--header-line))
    (if rest
        (let* ((width (window-body-width nil t))
               ;; Half a column for the gap between them.
               (room (- width (/ (frame-char-width) 2) rest-width)))
          (concat
           ;; PERF: Truncation measures again and again; most headers fit.
           (if (<= left-width room)
               left
             (tab-bar-tree--truncate left room))
           (tab-bar-tree--align-right rest-width width)
           rest))
      left)))

(defun tab-bar-tree--truncate (string pixels)
  "Return STRING cut to fit PIXELS, with an ellipsis."
  ;; Not `truncate-string-pixelwise': it shows its work buffer in the
  ;; selected window, the one being redisplayed here.
  (let ((pixels (- pixels (string-pixel-width "…" (current-buffer))))
        (low 0)
        (high (length string)))
    (while (< low high)
      (let ((mid (/ (+ low high 1) 2)))
        (if (<= (string-pixel-width (substring string 0 mid) (current-buffer))
                pixels)
            (setq low mid)
          (setq high (1- mid)))))
    (concat (substring string 0 low) "…")))

(defun tab-bar-tree--set-header-line ()
  "Set the tree buffer's header line from `tab-bar-tree-header-format'.
Call the items in the buffer of the frame's selected window or, if that
is a minibuffer window, of the window the minibuffer was entered from."
  (let ((window (frame-selected-window))
        (align (memq 'tab-bar-tree-header-format-align-right
                     tab-bar-tree-header-format))
        left rest)
    (when (window-minibuffer-p window)
      (setq window (or (minibuffer-selected-window) window)))
    (with-current-buffer (window-buffer window)
      (setq left (tab-bar-tree--header-format-list
                  (butlast tab-bar-tree-header-format (length align)))
            rest (and align (tab-bar-tree--header-format-list (cdr align)))))
    (tab-bar-tree--header-face left)
    (when rest
      (tab-bar-tree--header-face rest))
    (setq tab-bar-tree--header-line
          (list left (string-pixel-width left (current-buffer))
                rest (and rest (string-pixel-width rest (current-buffer)))))))

(defun tab-bar-tree--align-right (rest-width width)
  "Return a space aligning REST-WIDTH pixels to the right of WIDTH."
  ;; Not `mode-line-format-right-align': it only measures what follows
  ;; it in `mode-line-format'.
  (propertize " " 'display
              ;; `right' is broken on a terminal next to another window
              ;; (bug#59620).
              (if (window-system)
                  `(space :align-to (- right (,rest-width)))
                `(space :align-to (,(- width rest-width))))))

(defun tab-bar-tree-header-format-align-right ()
  "Align the rest of the header line items to the right.
An item for `tab-bar-tree-header-format', as `tab-bar-format-align-right'
for `tab-bar-format'."
  ;; A marker: the header line is split at it.
  nil)

(defun tab-bar-tree-header-format-title ()
  "Return the title of the tree, see `tab-bar-tree-title'.
An item for `tab-bar-tree-header-format'."
  (concat " " (if (functionp tab-bar-tree-title)
                  (funcall tab-bar-tree-title)
                (propertize tab-bar-tree-title 'face 'shadow))))

(defun tab-bar-tree-header-format-group ()
  "Return the current tab's group as \"group:NAME\", or \"group:none\".
An item for `tab-bar-tree-header-format'."
  ;; Same format as `marginalia-annotate-tab'.
  (propertize (format "group:%s"
                      (or (funcall tab-bar-tab-group-function
                                   (assq 'current-tab
                                         (funcall tab-bar-tabs-function)))
                          'none))
              'face 'shadow))

(defun tab-bar-tree-header-format-group-truncated ()
  "Return `tab-bar-tree-header-format-group' truncated as a tab name.
See `tab-bar-tab-name-format-truncated'.  An item for
`tab-bar-tree-header-format'."
  (tab-bar-tab-name-format-truncated
   (tab-bar-tree-header-format-group) nil nil))

(defun tab-bar-tree--header-face (string)
  "Add the `header-line' face to STRING."
  (add-face-text-property 0 (length string) 'header-line t string))

(defun tab-bar-tree--width ()
  "Return the tree window's width in columns."
  (alist-get 'window-width tab-bar-tree-display-alist))

(defvar-local tab-bar-tree--remap-cookies nil
  "Face remapping cookies added by `tab-bar-tree--remap-faces'.")

(defvar-local tab-bar-tree--remap-key nil
  "Last remapped attributes, as (LABELS-BACKGROUND HEADER-BACKGROUND HEIGHT).")

(defvar tab-bar-tree--faces
  '(tab-bar tab-bar-tab tab-bar-tab-inactive tab-bar-tab-ungrouped
    tab-bar-tab-group-current tab-bar-tab-group-inactive)
  "Faces whose background is remapped to the default background.")

(defun tab-bar-tree--remap-faces ()
  "Remap the tree buffer's faces to match the tab bar.
Text gets the tab bar's height; the header line, which replaces the tab
bar, also gets its background.  Label backgrounds follow
`tab-bar-tree-tab-background'.  Remap only when these attributes change."
  (let* ((labels (unless tab-bar-tree-tab-background
                   (face-background 'default nil 'default)))
         ;; Copied, not inherited: `tab-bar' is remapped here too.
         (header (face-background 'tab-bar nil 'default))
         (height (face-attribute 'tab-bar :height nil 'default))
         (key (list labels header height)))
    (unless (equal key tab-bar-tree--remap-key)
      (mapc #'face-remap-remove-relative tab-bar-tree--remap-cookies)
      (setq tab-bar-tree--remap-cookies
            ;; All three: themes may style the active and inactive header
            ;; lines directly rather than by inheritance.
            (cons (face-remap-add-relative 'default :height height)
                  (mapcar (lambda (face)
                            (face-remap-add-relative face :background header
                                                     :height height))
                          '(header-line header-line-active
                            header-line-inactive)))
            tab-bar-tree--remap-key key
            ;; Its widths are of the old faces.
            tab-bar-tree--header-line nil)
      (when labels
        (dolist (face tab-bar-tree--faces)
          (push (face-remap-add-relative face :background labels)
                tab-bar-tree--remap-cookies))))))

;; desktop.el loads this file for the mode.
;;;###autoload
(define-derived-mode tab-bar-tree-buffer-mode special-mode "TabTree"
  "Major mode for the tab tree buffer."
  :interactive nil
  ;; Rendered, not edited.
  (buffer-disable-undo)
  (setq cursor-type nil
        truncate-lines t
        mode-line-format nil
        header-line-format 'tab-bar-tree--header-line-format)
  ;; Lines are truncated, so no margins or right fringe.  A narrow left
  ;; fringe keeps labels off the window edge.
  (setq-local left-fringe-width 4
              right-fringe-width 0
              left-margin-width 0
              right-margin-width 0)
  ;; Without a right fringe, a truncated line ends in the truncation
  ;; glyph: an ellipsis, as for tab names.
  (let ((table (if standard-display-table
                   (copy-sequence standard-display-table)
                 (make-display-table))))
    (set-display-table-slot table 'truncation
                            (make-glyph-code ?… 'tab-bar-tree-node))
    (setq buffer-display-table table))
  ;; No horizontal scrolling in a narrow window, as in
  ;; `speedbar-window-mode'.
  (setq-local auto-hscroll-mode nil)
  (add-hook 'window-buffer-change-functions #'tab-bar-tree--window-shown nil t)
  (add-hook 'window-size-change-functions #'tab-bar-tree--window-shown nil t)
  ;; Else the side windows show another buffer:
  ;; `tab-bar-tree--delete-window' keeps them while the mode is on.
  (add-hook 'kill-buffer-hook #'tab-bar-tree--delete-side-windows nil t))

(defvar tab-bar-tree-mode)

(defun tab-bar-tree--delete-window (window)
  "Delete WINDOW if `tab-bar-tree-mode' is off.
Value of the `delete-window' window parameter.  Allows deleting a tree
window restored from a configuration saved while the mode was on."
  (unless tab-bar-tree-mode
    (tab-bar-tree--force-delete-window window)))

(defvar tab-bar-tree--window-parameters
  '((no-other-window . t)
    (no-delete-other-windows . t)
    (delete-window . tab-bar-tree--delete-window))
  "Parameters of the tree window.")

(defvar tab-bar-tree--persistent-parameters nil
  "Parameters the mode added to `window-persistent-parameters'.")

(defvar tab-bar-tree--tab-bar-show nil
  "List of the `tab-bar-show' that the mode replaced, or nil.")

(defvar tab-bar-tree--advised nil
  "Functions the mode advised to re-render the tree.")

(defun tab-bar-tree--display (buffer)
  "Show BUFFER in the selected frame's tree window and return the window.
Reapply width, parameters and dedication to a reused window: a window
restored from a desktop file or a tab's `ws' has no parameters, and
`quit-restore-window' may undedicate it."
  (with-current-buffer buffer
    (setq-local window-size-fixed 'width))
  (when-let* ((window (display-buffer-in-side-window
                       buffer
                       `(,@tab-bar-tree-display-alist
                         ;; `side', not t: `quit-restore-window' deletes
                         ;; a window dedicated with t outright.
                         (dedicated . side)
                         (window-parameters
                          . ,tab-bar-tree--window-parameters))))
              ;; Pixelwise: a tab's window configuration may restore a
              ;; width off by less than a column.
              (delta (- (* (tab-bar-tree--width) (frame-char-width))
                        (window-pixel-width window))))
    (unless (zerop delta)
      ;; IGNORE t: a side window sharing the column, e.g. `dired-side',
      ;; also fixes its width; the tree sets the column width.
      (window-resize window delta t t t))
    window))

(defvar tab-bar-tree--updating nil
  "Non-nil while the tree is being drawn.
Prevents recursion: the first read of a frame's tabs runs
`tab-bar-tab-post-open-functions'.")

(defun tab-bar-tree--windows ()
  "Return the selected frame's tree windows.
They may show another frame's tree buffer, e.g. after `clone-frame'."
  (seq-filter (lambda (window)
                (eq (buffer-local-value 'major-mode (window-buffer window))
                    'tab-bar-tree-buffer-mode))
              (window-list nil 'nomini)))

(defun tab-bar-tree--show (&rest _)
  "Show the tree in the selected frame if it can hold one; return its window.
Return nil while a tree is being drawn, on a child, minibuffer-only or
unsplittable frame, or on one too narrow for a new tree window."
  (unless (or tab-bar-tree--updating
              (frame-parent)
              (eq (frame-parameter nil 'minibuffer) 'only)
              (frame-parameter nil 'unsplittable)
              (and (not (tab-bar-tree--windows))
                   (< (frame-width) (* 2 (tab-bar-tree--width)))))
    (let ((tab-bar-tree--updating t))
      (tab-bar-tree--display (tab-bar-tree-render)))))

(defun tab-bar-tree-update-buffer (buffer)
  "Re-render the tree BUFFER if a visible window shows it.
The window may be in another frame, e.g. a child frame."
  ;; PERF: Render only: redisplaying the buffer in its window redraws
  ;; the whole frame.
  (unless tab-bar-tree--updating
    (with-current-buffer buffer
      (if (get-buffer-window nil 'visible)
          (let ((tab-bar-tree--updating t))
            (tab-bar-tree--render-buffer))
        ;; Rendered when shown, by `tab-bar-tree--window-shown'.
        (setq tab-bar-tree--stale t)))))

(defun tab-bar-tree--update-frame (&rest _)
  "Re-render the selected frame's tree if a visible window shows it."
  (when-let* ((buffer (get-buffer (tab-bar-tree--buffer-name))))
    (tab-bar-tree-update-buffer buffer)))

(defun tab-bar-tree--window-shown (window)
  "Render the tree in WINDOW if it is stale or WINDOW's width changed.
For `window-buffer-change-functions' and `window-size-change-functions'."
  ;; Also run, with the tree current, for a window that stopped showing
  ;; it.
  (when (and (eq (window-buffer window) (current-buffer))
             (or tab-bar-tree--stale
                 (not (eql (window-body-width window t)
                           tab-bar-tree--rendered-width))))
    (tab-bar-tree--render-buffer)))

;;;###autoload
(defun tab-bar-tree-update (&rest _)
  "Re-render the trees shown in all frames.
For use as a hook function or advice when tab labels or nodes change.
Arguments are ignored."
  (mapc #'tab-bar-tree-update-buffer (tab-bar-tree-buffers)))

(defvar tab-bar-tree--name-timer nil
  "Timer of a pending render for a changed tab name, or nil.")

(defun tab-bar-tree--window-change (frame)
  "Re-render FRAME's tree if the current tab's automatic name changed.
For window change hooks.  They run during redisplay, so the render is
deferred to a timer."
  ;; PERF: Cheapest checks first; most calls end before the name.
  (when-let* (((not tab-bar-tree--name-timer))
              ((eq frame (selected-frame)))
              ((not (alist-get 'explicit-name
                               (assq 'current-tab (frame-parameter frame 'tabs)))))
              (buffer (get-buffer (tab-bar-tree--buffer-name frame)))
              ((not (eq (window-buffer) buffer)))
              ((get-buffer-window buffer t))
              ((not (equal (funcall tab-bar-tab-name-function)
                           (buffer-local-value 'tab-bar-tree--tab-name buffer)))))
    (setq tab-bar-tree--name-timer
          (run-with-timer 0 nil #'tab-bar-tree--name-changed frame))))

(defun tab-bar-tree--name-changed (frame)
  "Re-render FRAME's tree after a tab name change."
  (setq tab-bar-tree--name-timer nil)
  (when (frame-live-p frame)
    (with-selected-frame frame
      (tab-bar-tree--update-frame))))

(defun tab-bar-tree--theme-changed (theme)
  "Re-render the trees of all frames after THEME is enabled or disabled."
  ;; `enable-theme' also enables the `user' theme each time.
  (unless (eq theme 'user)
    (tab-bar-tree-update)))

(defun tab-bar-tree--after-make-frame (frame)
  "Show the tree in FRAME once it is set up."
  ;; Deferred: `clone-frame' copies the windows after this hook, and with
  ;; them a tree window showing the original frame's buffer.
  (run-with-timer 0 nil #'tab-bar-tree--show-frame frame))

(defun tab-bar-tree--show-frame (frame)
  "Show the tree in FRAME if it is live."
  (when (frame-live-p frame)
    (with-selected-frame frame
      (tab-bar-tree--show))))

(defun tab-bar-tree--after-delete-frame (frame)
  "Kill the tree buffers of FRAME, with any base name."
  (dolist (buffer (buffer-list))
    (when (eq (buffer-local-value 'tab-bar-tree--frame buffer) frame)
      (kill-buffer buffer))))

;;;###autoload
(defun tab-bar-tree-update-header-line (&rest _)
  "Rebuild the tree header lines of all frames.
For use as a hook function or advice when `tab-bar-tree-header-format'
items change.  Arguments are ignored."
  (mapc #'tab-bar-tree-update-buffer-header-line (tab-bar-tree-buffers)))

(defun tab-bar-tree-update-buffer-header-line (buffer)
  "Rebuild the header line of the tree BUFFER."
  (if (get-buffer-window buffer 'visible)
      (with-selected-frame (buffer-local-value 'tab-bar-tree--frame buffer)
        (with-current-buffer buffer
          (tab-bar-tree--set-header-line)
          (force-mode-line-update)))
    ;; PERF: Rebuilt when shown, by `tab-bar-tree--window-shown'.
    (setf (buffer-local-value 'tab-bar-tree--stale buffer) t)))

;;;###autoload
(defun tab-bar-tree-refresh ()
  "Re-render the tree, showing it if hidden.
In a tree buffer, render that buffer with `tab-bar-tree-render-function'."
  (interactive)
  (if (derived-mode-p 'tab-bar-tree-buffer-mode)
      (tab-bar-tree--render-buffer)
    (tab-bar-tree--show)))

;;;###autoload
(defun tab-bar-tree-get-focus ()
  "Select the tree window, showing it first if needed.
Clicks in the tree do not select its window."
  (interactive)
  (when-let* ((window (tab-bar-tree--show)))
    (select-window window)))

(defun tab-bar-tree--force-delete-window (window)
  "Delete WINDOW, ignoring its `delete-window' parameter."
  (let ((ignore-window-parameters t))
    (delete-window window)))

(defun tab-bar-tree--delete-side-windows ()
  "Delete the side windows showing the current buffer.
Run from `kill-buffer-hook'.  Other windows, e.g. a child frame's sole
window, are left to `kill-buffer'."
  (dolist (window (get-buffer-window-list (current-buffer) nil t))
    (when (window-parameter window 'window-side)
      (tab-bar-tree--force-delete-window window))))

(defun tab-bar-tree--restore-windows (function frame windows type)
  "Delete tree windows among WINDOWS, then call FUNCTION.
FUNCTION gets FRAME, the remaining windows and TYPE.
Around advice for the function `tab-bar-select-restore-windows': tabs
saved while the mode was on show tree buffers killed by turning it off.
It has no effect if the option of that name has a non-default value.
Match by buffer name: a killed buffer has no mode, and a window restored
from `ws' has no parameters."
  (funcall function frame
           (seq-remove
            (pcase-lambda (`(,window ,buffer))
              (when (string-prefix-p tab-bar-tree-buffer-name
                                     (if (bufferp buffer)
                                         (buffer-last-name buffer)
                                       buffer))
                (when (window-live-p window)
                  (tab-bar-tree--force-delete-window window))
                t))
            windows)
           type))

;;;###autoload
(defun tab-bar-tree-format-button ()
  "Return the tab bar button that toggles `tab-bar-tree-mode'.
An item for `tab-bar-format' and `tab-bar-tree-header-format'."
  `((tab-bar-tree menu-item ,(concat " " tab-bar-tree-button)
                  tab-bar-tree-mode :help "Toggle the tab tree")))

;;;###autoload
(define-minor-mode tab-bar-tree-mode
  "Show the tabs of the tab bar as a tree in a side window.
The tab bar is hidden while the mode is on."
  :global t
  (pcase-dolist (`(,hook ,function) tab-bar-tree--hook-alist)
    (if tab-bar-tree-mode
        (add-hook hook function t)
      (remove-hook hook function)))
  ;; Closing and moving tabs run no hook but end in `tab-bar-tabs-set'.
  ;; Remove what was advised, not what the option holds now.
  (dolist (symbol tab-bar-tree--advised)
    (advice-remove symbol #'tab-bar-tree--update-frame))
  (setq tab-bar-tree--advised
        (and tab-bar-tree-mode
             (cons 'tab-bar-tabs-set tab-bar-tree-refresh-commands)))
  (dolist (symbol tab-bar-tree--advised)
    (advice-add symbol :after #'tab-bar-tree--update-frame))
  (if tab-bar-tree-mode
      (progn
        ;; Value t: kept in window states (e.g. by
        ;; `window-toggle-side-windows'), not in desktop files.
        (dolist (parameter (mapcar #'car tab-bar-tree--window-parameters))
          (unless (assq parameter window-persistent-parameters)
            (push (cons parameter t) window-persistent-parameters)
            (push parameter tab-bar-tree--persistent-parameters)))
        ;; Kept when the mode is off: tabs still reference killed tree buffers.
        (advice-add 'tab-bar-select-restore-windows :around
                    #'tab-bar-tree--restore-windows)
        (unless tab-bar-tree--tab-bar-show
          (setq tab-bar-tree--tab-bar-show (list tab-bar-show)))
        ;; `setopt': the :set of `tab-bar-show' applies it to every frame.
        (setopt tab-bar-show nil)
        (mapc #'tab-bar-tree--show-frame (frame-list)))
    (dolist (parameter tab-bar-tree--persistent-parameters)
      (setq window-persistent-parameters
            (assq-delete-all parameter window-persistent-parameters)))
    (setq tab-bar-tree--persistent-parameters nil)
    ;; Leave the tree window first: advice on `kill-buffer' may only bury
    ;; the current buffer.
    (when (derived-mode-p 'tab-bar-tree-buffer-mode)
      (tab-bar-tree--leave-window))
    ;; Other tabs drop the tree window on selection, see
    ;; `tab-bar-tree--restore-windows'.
    (mapc #'kill-buffer (tab-bar-tree-buffers))
    (when tab-bar-tree--tab-bar-show
      (setopt tab-bar-show (pop tab-bar-tree--tab-bar-show)))))


;;; Desktop

(eval-when-compile (require 'desktop))

;;;###autoload
(defun tab-bar-tree-desktop-after-read ()
  "Apply the value of `tab-bar-tree-mode' from a desktop file.
desktop.el only sets the variable.  For `desktop-after-read-hook'."
  (tab-bar-tree-mode (if tab-bar-tree-mode 1 -1)))

;;;###autoload
(with-eval-after-load 'desktop
  (add-to-list 'desktop-globals-to-save 'tab-bar-tree-mode)
  (add-hook 'desktop-after-read-hook #'tab-bar-tree-desktop-after-read))

(defun tab-bar-tree-desktop-save-buffer (_dirname)
  "Return the desktop data of the current tree buffer, its render function.
Set `desktop-save-buffer' to this function in a tree that a tab shows, but
not in a popup or in the tree of `tab-bar-tree-mode'."
  tab-bar-tree-render-function)

(defun tab-bar-tree-restore-desktop-buffer (_file-name name function)
  "Render a tree with FUNCTION and return its buffer.
Return nil if its name is not NAME: that tree was of another frame."
  (let ((buffer (funcall function)))
    (with-current-buffer buffer
      (setq-local desktop-save-buffer #'tab-bar-tree-desktop-save-buffer))
    (and (equal (buffer-name buffer) name) buffer)))

(add-to-list 'desktop-buffer-mode-handlers
             '(tab-bar-tree-buffer-mode . tab-bar-tree-restore-desktop-buffer))

(provide 'tab-bar-tree)
;;; tab-bar-tree.el ends here
