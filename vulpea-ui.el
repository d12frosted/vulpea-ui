;;; vulpea-ui.el --- Sidebar infrastructure and widget framework for vulpea notes -*- lexical-binding: t; -*-

;; Copyright (C) 2024-2026 Boris Buliga
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Author: Boris Buliga <boris@d12frosted.io>
;; Maintainer: Boris Buliga <boris@d12frosted.io>
;; URL: https://github.com/d12frosted/vulpea-ui
;; Version: 1.2.0
;; Package-Requires: ((emacs "29.1") (vulpea "2.5.0") (vui "1.3.0"))
;; Keywords: outlines hypermedia

;; This file is NOT part of GNU Emacs.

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

;; vulpea-ui provides a customizable sidebar that displays contextual
;; information about the currently focused vulpea note, along with a
;; set of default widgets and an API for creating custom widgets.
;;
;; Features:
;; - Per-frame sidebar with configurable position and size
;; - Widget system built on vui components
;; - Default widgets: outline, backlinks, unlinked mentions, forward
;;   links, stats
;; - Easy API for creating custom widgets
;; - Standalone views: schema dashboard, collection view (a sortable
;;   table over a filtered set of notes with marks and bulk actions)
;;
;; Usage:
;;   (require 'vulpea-ui)
;;   (vulpea-ui-sidebar-open)
;;
;; Or add to hooks:
;;   (add-hook 'org-mode-hook #'vulpea-ui-sidebar-open)

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'map)
(require 'subr-x)
(require 'org-element)
(require 'transient)
(require 'vulpea)
(require 'vulpea-mentions)
(require 'vui)
(require 'vui-components)


;;; Custom variables

(defgroup vulpea-ui nil
  "Sidebar infrastructure and widget framework for vulpea notes."
  :group 'vulpea
  :prefix "vulpea-ui-")

(defcustom vulpea-ui-sidebar-position 'right
  "Position of the sidebar in the frame.
One of `left', `right', `top', or `bottom'."
  :type '(choice (const :tag "Left" left)
          (const :tag "Right" right)
          (const :tag "Top" top)
          (const :tag "Bottom" bottom))
  :group 'vulpea-ui)

(defcustom vulpea-ui-sidebar-size 0.33
  "Size of the sidebar window.
This is the width when `vulpea-ui-sidebar-position' is \\='left or
\\='right, or the height when it is \\='top or \\='bottom.  It can be an
integer, a floating-point number, and more.  See the window height and
window width entries of Info node `(elisp) Buffer Display Action
Alists'."
  :type '(choice (float :tag "Fraction of frame (0.0-1.0)")
                 (integer :tag "Total lines or columns")
                 (cons :tag "Body size"
                       (choice (const body-lines) (const body-columns))
                       integer)
                 (function :tag "Window-adjusting function"))
  :group 'vulpea-ui)

(defcustom vulpea-ui-default-widget-collapsed nil
  "Default collapsed state for all widgets.
When non-nil, widgets start collapsed.  A widget registered with
:collapsed (see `vulpea-ui-register-widget' and
`vulpea-ui-widget-set') uses that instead."
  :type 'boolean
  :group 'vulpea-ui)

(defcustom vulpea-ui-outline-max-depth nil
  "Maximum heading depth for the outline widget.
When nil, show all heading levels."
  :type '(choice (const :tag "Unlimited" nil)
          (integer :tag "Max depth"))
  :group 'vulpea-ui)

(defcustom vulpea-ui-sidebar-auto-hide t
  "Whether to auto-hide sidebar when switching to non-vulpea buffers.
When non-nil, sidebar is hidden when the main window displays a
non-vulpea buffer, and shown again when returning to a vulpea note.
When nil, sidebar remains visible with stale content."
  :type 'boolean
  :group 'vulpea-ui)

(defcustom vulpea-ui-link-types '("id")
  "Link types treated as note-to-note links.

Links of these types participate in the backlinks and links widgets,
link statistics, and collection backlink counts.  The destination of
a link of a listed type must be a note ID.  For example, add
\"denote\" if your collection uses denote: links whose identifiers
double as note IDs.

Counting backlinks over more than one type requires a vulpea version
where `vulpea-db-query-backlink-counts' accepts a list of types."
  :type '(repeat string)
  :group 'vulpea-ui)

(defun vulpea-ui--note-link-p (link)
  "Return non-nil when LINK's type is in `vulpea-ui-link-types'."
  (member (plist-get link :type) vulpea-ui-link-types))

(defun vulpea-ui--link-types-query-arg ()
  "Return `vulpea-ui-link-types' as a link-type query argument.
A single type collapses to a plain string, which every vulpea
version understands; multiple types are passed through as a list."
  (if (cdr vulpea-ui-link-types)
      vulpea-ui-link-types
    (car vulpea-ui-link-types)))

(defcustom vulpea-ui-backlinks-show-preview t
  "Whether to show content preview in backlinks widget.
When non-nil, shows a snippet of text around each backlink mention."
  :type 'boolean
  :group 'vulpea-ui)

(defcustom vulpea-ui-backlinks-prose-chars-before 30
  "Number of characters to show before link in prose previews."
  :type 'integer
  :group 'vulpea-ui)

(defcustom vulpea-ui-backlinks-prose-chars-after 50
  "Number of characters to show after link in prose previews."
  :type 'integer
  :group 'vulpea-ui)

(defcustom vulpea-ui-backlinks-header-body-chars 80
  "Number of characters of body text to show for header previews.
A link inside a heading line is previewed with an excerpt of the text
under that heading rather than the heading title, since the title is
already shown as the group label above the mention.  The excerpt
covers the heading's own section only (planning lines and drawers are
skipped, child headings are never included) and is cut at this many
characters.  When the section has no body text the heading title is
shown as before.  Set to nil to always show the heading title."
  :type '(choice (const :tag "Heading title only" nil)
          (integer :tag "Characters of body text"))
  :group 'vulpea-ui)

(defcustom vulpea-ui-backlinks-note-filter #'identity
  "Function to filter which notes appear in backlinks.
Called with a vulpea-note and should return non-nil to include it."
  :type 'function
  :group 'vulpea-ui)

(defcustom vulpea-ui-backlinks-context-types t
  "Context types to display in backlinks widget.
Either t for all types, or a list of allowed types:
meta, header, table, list, quote, code, footnote, prose."
  :type '(choice (const :tag "All types" t)
          (repeat :tag "Selected types"
           (choice (const meta)
            (const header)
            (const table)
            (const list)
            (const quote)
            (const code)
            (const footnote)
            (const prose))))
  :group 'vulpea-ui)

(defcustom vulpea-ui-backlinks-sort nil
  "How to sort backlinks in the widget.
nil means no sorting (order from database query).
`title-asc' means sort alphabetically by note title (A-Z).
`title-desc' means sort reverse alphabetically by note title (Z-A).
A function means use it as comparator (receives two group plists
with :file-note, :path, and :mentions)."
  :type '(choice (const :tag "No sorting" nil)
          (const :tag "By title A-Z" title-asc)
          (const :tag "By title Z-A" title-desc)
          (function :tag "Custom comparator"))
  :group 'vulpea-ui)

(defcustom vulpea-ui-unlinked-mentions-note-filter #'identity
  "Function to filter which notes appear in the unlinked mentions widget.
Called with the mentioning vulpea-note and should return non-nil to
include it.  This is a presentation-only filter; to exclude notes from
the search itself (collection-wide) use `vulpea-mentions-note-filter'.
A common recipe is to hide notes carrying a particular tag, e.g.

  (setq vulpea-ui-unlinked-mentions-note-filter
        (lambda (note)
          (not (member \"index\" (vulpea-note-tags note)))))"
  :type 'function
  :group 'vulpea-ui)

(defcustom vulpea-ui-outgoing-mentions-note-filter #'identity
  "Function to filter which notes appear in the outgoing mentions widget.
Called with the candidate vulpea-note (the note you could link to) and
should return non-nil to include it.  This is a presentation-only filter;
to exclude notes from the search itself (collection-wide) use
`vulpea-mentions-note-filter'.  A common recipe is to hide notes carrying
a particular tag, e.g.

  (setq vulpea-ui-outgoing-mentions-note-filter
        (lambda (note)
          (not (member \"index\" (vulpea-note-tags note)))))"
  :type 'function
  :group 'vulpea-ui)

(defcustom vulpea-ui-fast-parse nil
  "Obsolete; parse buffers always skip mode hooks now.
Running user mode hooks in throwaway parse buffers was both a
performance drain and a correctness hazard: with the documented
recipe (`vulpea-ui-sidebar-open' on `org-mode-hook') every parse
re-entered the sidebar machinery from a temp buffer (see
vulpea-ui#63).  Org-element parsing does not depend on mode hooks."
  :type 'boolean
  :group 'vulpea-ui)

(make-obsolete-variable 'vulpea-ui-fast-parse
                        "parse buffers always skip mode hooks."
                        "1.3.0")

(defcustom vulpea-ui-auto-refresh t
  "Automatically refresh sidebar content.
When non-nil, the sidebar will refresh:
- After database content changes (full refresh for backlinks/links;
  on a vulpea without `vulpea-db-updated-functions', after saving a
  buffer instead)
- After idle time (buffer-derived state: stats, outline, and
  narrowing changes, see `vulpea-ui-respect-narrowing')"
  :type 'boolean
  :group 'vulpea-ui)

(defcustom vulpea-ui-auto-refresh-delay 1.5
  "Delay in seconds before auto-refreshing on idle.
Only used when `vulpea-ui-auto-refresh' is non-nil."
  :type 'number
  :group 'vulpea-ui)

(defcustom vulpea-ui-respect-narrowing t
  "Whether the sidebar follows narrowing in the displayed note's buffer.
When non-nil and the buffer visiting the note is narrowed (for
example with `org-narrow-to-subtree'), buffer-derived widgets (outline,
stats) cover only the accessible portion, and the backlinks widget
shows only links targeting IDs inside the restriction.  When nil, the
sidebar always reflects the whole file.

Narrowing has no change hook, so the sidebar notices a narrow or widen
on the next refresh - the idle timer when `vulpea-ui-auto-refresh' is
enabled, or a manual `vulpea-ui-sidebar-refresh'."
  :type 'boolean
  :group 'vulpea-ui)


;;; Context

(vui-defcontext vulpea-ui-note nil
  "The current vulpea note being displayed in the sidebar.")

(vui-defcontext vulpea-ui-scope nil
  "The narrowing scope of the displayed note's buffer, or nil.
Computed once per render pass by the sidebar root (from
`vulpea-ui-narrowing-scope') and provided to every widget, so widgets
share one scope instead of each rescanning the buffer.  Nil when the
buffer is widened or `vulpea-ui-respect-narrowing' is disabled.

Custom widgets consume it with `use-vulpea-ui-scope' and should
include the value in their `vui-use-memo' dependencies, so their data
recomputes when the user narrows or widens; see the README for a
recipe.")

(vui-defcontext vulpea-ui--widget-entry nil
  "Registry entry of the sidebar widget being rendered, or nil.
Provided around each widget by `vulpea-ui-sidebar-content', so the
`vulpea-ui-widget' wrapper applies the widget's registered settings
\(such as :collapsed) without the widget passing them along.  Nil
outside the sidebar.")


;;; Widget Registry

(defvar vulpea-ui--widget-registry (make-hash-table :test 'eq)
  "Registry of widgets available for the sidebar.
Keys are widget symbols, values are plists with:
  :component - the vui component symbol
  :predicate - function taking note, returns non-nil if widget shows
  :order - numeric order for sorting (lower = earlier)
  :collapsed - initial collapse state, present only when set")

(defun vulpea-ui-register-widget (name &rest props)
  "Register a widget NAME with properties PROPS.

NAME is a symbol identifying the widget.

PROPS is a plist with:
  :component - (required) symbol naming the vui component
  :predicate - (optional) function (note) -> bool, widget shown when true
  :order - (optional) numeric order, default 100
  :collapsed - (optional) non-nil to start the widget collapsed, nil to
               start it expanded; when absent, the widget follows
               `vulpea-ui-default-widget-collapsed'

Example:
  (vulpea-ui-register-widget \\='journal-nav
    :component \\='vulpea-journal-widget-nav
    :predicate #\\='vulpea-journal-note-p
    :order 50)"
  (let ((component (plist-get props :component))
        (predicate (plist-get props :predicate))
        (order (or (plist-get props :order) 100)))
    (unless component
      (error "Widget %s requires :component" name))
    (puthash name
             (append (list :component component
                           :predicate predicate
                           :order order)
                     ;; An explicit nil means "start expanded", so
                     ;; store :collapsed whenever it is given.
                     (when (plist-member props :collapsed)
                       (list :collapsed (plist-get props :collapsed))))
             vulpea-ui--widget-registry)))

(defun vulpea-ui-unregister-widget (name)
  "Remove widget NAME from the registry."
  (remhash name vulpea-ui--widget-registry))

(defun vulpea-ui-widget-set (name prop value)
  "Set property PROP to VALUE for widget NAME."
  (when-let* ((widget (gethash name vulpea-ui--widget-registry)))
    (puthash name (plist-put widget prop value) vulpea-ui--widget-registry)))

(defun vulpea-ui--get-widgets-for-note (note)
  "Return registry entries of the widgets to display for NOTE.
Each entry is the widget's registry plist with :name prepended.
Widgets are filtered by predicate and sorted by order."
  (let ((widgets nil))
    ;; Collect applicable widgets
    (maphash
     (lambda (name props)
       (let ((predicate (plist-get props :predicate)))
         (when (or (null predicate)
                   (funcall predicate note))
           (push (cl-list* :name name props) widgets))))
     vulpea-ui--widget-registry)
    ;; Sort by order
    (sort widgets (lambda (a b)
                    (< (plist-get a :order)
                       (plist-get b :order))))))


;;; Faces

(defface vulpea-ui-widget-header-face
  '((t :inherit bold))
  "Face for widget headers."
  :group 'vulpea-ui)

(defface vulpea-ui-widget-count-face
  '((t :inherit shadow))
  "Face for widget item counts."
  :group 'vulpea-ui)

(defface vulpea-ui-outline-heading-face
  '((t :inherit shadow))
  "Face for headings in the outline widget."
  :group 'vulpea-ui)

(defface vulpea-ui-task-title-face
  '((t :inherit link))
  "Face for task titles in the tasks widget.
The keyword uses the face Org gives it (see `org-todo-keyword-faces'),
and the priority uses `org-priority'."
  :group 'vulpea-ui)

(defface vulpea-ui-stats-face
  '((t :inherit shadow))
  "Face for statistics text."
  :group 'vulpea-ui)

(defface vulpea-ui-backlink-preview-face
  '((t :inherit shadow))
  "Face for backlink preview text."
  :group 'vulpea-ui)

(defface vulpea-ui-backlink-heading-face
  '((t :inherit shadow))
  "Face for backlink heading path."
  :group 'vulpea-ui)

(defface vulpea-ui-backlink-meta-key-face
  '((t :inherit (shadow bold)))
  "Face for meta block keys in backlink previews."
  :group 'vulpea-ui)

(defface vulpea-ui-backlink-meta-value-face
  '((t :inherit shadow))
  "Face for meta block values in backlink previews."
  :group 'vulpea-ui)

(defface vulpea-ui-backlink-context-face
  '((t :inherit shadow))
  "Face for context type indicators (§, •, >, etc.) in backlink previews."
  :group 'vulpea-ui)

(defface vulpea-ui-backlink-target-face
  '((t :inherit (shadow italic)))
  "Face for the → target annotation on heading-targeted backlinks."
  :group 'vulpea-ui)

(defface vulpea-ui-mention-context-face
  '((t :inherit shadow))
  "Face for the context line of an unlinked mention."
  :group 'vulpea-ui)

(defface vulpea-ui-mention-action-face
  '((t :inherit link :underline nil))
  "Face for the action buttons in the mention widgets."
  :group 'vulpea-ui)


;;; Major mode

(defvar vulpea-ui-sidebar-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "q") #'vulpea-ui-sidebar-close)
    (define-key map (kbd "g") #'vulpea-ui-sidebar-refresh)
    map)
  "Keymap for `vulpea-ui-sidebar-mode'.")

(define-derived-mode vulpea-ui-sidebar-mode vui-mode "vulpea-ui"
  "Major mode for the vulpea-ui sidebar buffer.
\\{vulpea-ui-sidebar-mode-map}"
  :group 'vulpea-ui
  (setq-local truncate-lines t)
  (when (fboundp 'mode-line-invisible-mode)
    (mode-line-invisible-mode 1)))


;;; Sidebar state (frame-local)

(defvar vulpea-ui--sidebar-instances (make-hash-table :test 'eq)
  "Hash table mapping frames to their sidebar vui instances.")

(defvar vulpea-ui--sidebar-auto-hidden (make-hash-table :test 'eq)
  "Hash table tracking frames where sidebar was auto-hidden.")

(defvar vulpea-ui--rendering nil
  "Non-nil when sidebar is currently rendering.
Used to prevent re-entry during render.")

(defvar vulpea-ui--idle-timer nil
  "Timer for auto-refreshing sidebar on idle.")

(defvar-local vulpea-ui--refresh-generation 0
  "Counter bumped on each explicit sidebar refresh.
Async widgets fold this into their `vui-use-async' cache key so that a
manual or save-triggered refresh (`vulpea-ui-sidebar-refresh', which
invalidates memos) re-runs them, while an idle soft-refresh
\(`vui-update-props', which does not bump it) reuses the cached result.")

(defun vulpea-ui--sidebar-buffer-name (&optional frame)
  "Return the sidebar buffer name for FRAME.
If FRAME is nil, use the selected frame."
  (let ((frame (or frame (selected-frame))))
    (format "*vulpea-ui-sidebar:%s*" (or (frame-parameter frame 'window-id) ""))))

(defun vulpea-ui--get-sidebar-buffer (&optional frame)
  "Get the sidebar buffer for FRAME, or nil if it doesn't exist."
  (get-buffer (vulpea-ui--sidebar-buffer-name frame)))

(defun vulpea-ui--get-sidebar-window (&optional frame)
  "Get the sidebar window for FRAME, or nil if it doesn't exist."
  (let ((buf (vulpea-ui--get-sidebar-buffer frame)))
    (when buf
      (get-buffer-window buf frame))))

(defun vulpea-ui--sidebar-visible-p (&optional frame)
  "Return non-nil if the sidebar is visible in FRAME."
  (vulpea-ui--get-sidebar-window frame))


;;; Window management

(defun vulpea-ui--display-buffer-params ()
  "Return `display-buffer' parameters for the sidebar."
  (let ((side vulpea-ui-sidebar-position)
        (size vulpea-ui-sidebar-size))
    `((side . ,side)
      (slot . 0)
      (window-width . ,(if (memq side '(left right)) size nil))
      (window-height . ,(if (memq side '(top bottom)) size nil))
      (window-parameters . ((no-delete-other-windows . t)
                            (dedicated . t)
                            (no-other-window . nil))))))

(defun vulpea-ui--ensure-side-slot (slots side)
  "Return SLOTS with SIDE guaranteed at least one available slot.
SLOTS is a value shaped like `window-sides-slots': a list of four
elements limiting the number of side windows on the left, top, right
and bottom of a frame.  A nil element means an unlimited number of
slots and is left untouched.  A numeric element below one is raised to
one so `display-buffer-in-side-window' will not refuse to create the
sidebar window.  SIDE is one of `left', `top', `right' or `bottom'.
The input SLOTS is not modified."
  (let ((idx (pcase side
               ('left 0) ('top 1) ('right 2) ('bottom 3)
               (_ (error "Invalid side: %S" side))))
        (slots (copy-sequence slots)))
    (let ((cur (nth idx slots)))
      (when (and (numberp cur) (< cur 1))
        (setf (nth idx slots) 1)))
    slots))

(defun vulpea-ui--create-sidebar-window (buffer)
  "Create a sidebar window for BUFFER using side window mechanics.
The configured side is guaranteed at least one slot in a local copy of
`window-sides-slots', so the sidebar is still displayed when the user
has disabled side windows on that side.  Otherwise
`display-buffer-in-side-window' would return nil and the sidebar
buffer would clobber the selected window."
  (let ((window-sides-slots
         (vulpea-ui--ensure-side-slot window-sides-slots
                                      vulpea-ui-sidebar-position)))
    (display-buffer-in-side-window buffer (vulpea-ui--display-buffer-params))))

(defun vulpea-ui--main-window-p (window)
  "Return non-nil when WINDOW is a live main window.
A main window is a live, non-minibuffer window that is not a side
window."
  (and (window-live-p window)
       (not (window-parameter window 'window-side))
       (not (window-minibuffer-p window))))

(defun vulpea-ui--get-main-window (&optional frame)
  "Get the most recently used main window in FRAME.
A main window is a live, non-minibuffer window that is neither the
sidebar nor any other side window.  Side windows created via
`display-buffer-in-side-window' (e.g. a *Help* buffer pinned to a side
by the user's `display-buffer-alist') are skipped: they are never the
main editing window, so focusing one must not be mistaken for switching
away from the vulpea note.  Treating such a window as the main one made
`vulpea-ui--on-buffer-change' auto-hide and then re-show the sidebar on
every focus change, which under `window-combination-resize' steadily
shrank the note window (see vulpea-ui#36).

When no main window is selected (the sidebar itself is), the fallback
picks the main window with the highest `window-use-time' - the one the
user was just editing.  Walking `window-list' in cyclic order instead
made the topmost window win, so with two stacked note windows focusing
the sidebar flipped its context to the first buffer (see
vulpea-ui#57)."
  (let* ((frame (or frame (selected-frame)))
         (sidebar-win (vulpea-ui--get-sidebar-window frame))
         (selected (frame-selected-window frame))
         (mainp (lambda (win)
                  (and (not (eq win sidebar-win))
                       (vulpea-ui--main-window-p win)))))
    ;; Prefer the currently selected window if it's a valid main window
    (if (and selected (funcall mainp selected))
        selected
      ;; Fallback to the most recently used valid window
      (or (car (sort (seq-filter mainp (window-list frame nil))
                     (lambda (a b)
                       (> (window-use-time a) (window-use-time b)))))
          (frame-first-window frame)))))


;;; Content tracking

(defvar-local vulpea-ui--current-note nil
  "The vulpea note currently being displayed in the sidebar.")

(defun vulpea-ui--get-note-from-buffer (buffer)
  "Get the vulpea note anchoring the sidebar for BUFFER, or nil.
Prefers the file-level note, regardless of the entry at point, so the
whole-file widgets (outline, backlinks, stats) stay file-scoped.  When
the file has no file-level ID - a heading-only file, where only
headings carry IDs - falls back to the earliest heading-level note by
position, so the sidebar still anchors on the file and the schema widget
can report on its headings.  The fallback only runs when there is no
file-level ID, so files with one behave exactly as before."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (derived-mode-p 'org-mode)
        (let ((file-id (save-excursion
                         (goto-char (point-min))
                         (org-entry-get nil "ID"))))
          (if file-id
              ;; File has a file-level ID: resolve it, or nil when the DB
              ;; has not caught up yet.  Never fall through to a heading -
              ;; that would anchor the whole-file widgets on a heading and
              ;; break their file scope.  The gate is the ID's presence in
              ;; the buffer, not whether the DB currently resolves it.
              (vulpea-db-get-by-id file-id)
            ;; Heading-only file (IDs only on headings): anchor on the
            ;; earliest note by position, so the sidebar still lights up.
            ;; Match vulpea's stored path convention (`expand-file-name',
            ;; not a truename) so the query finds the file's notes.
            (when (and buffer-file-name
                       (fboundp 'vulpea-db-query-by-file-path))
              (car (sort (vulpea-db-query-by-file-path
                          (expand-file-name buffer-file-name))
                         (lambda (a b)
                           (< (or (vulpea-note-pos a) 0)
                              (or (vulpea-note-pos b) 0))))))))))))

(defun vulpea-ui--should-update-p (note)
  "Return non-nil if sidebar should update for NOTE."
  (and note
       (not (equal (vulpea-note-id note)
                   (when vulpea-ui--current-note
                     (vulpea-note-id vulpea-ui--current-note))))))

(defvar vulpea-ui--scheduled-syncs (make-hash-table :test 'eq)
  "Frames with a sidebar sync waiting for the command loop, mapped to the timer.
See `vulpea-ui--schedule-sync'.")

(defun vulpea-ui--on-buffer-change (&optional frame)
  "Schedule a sidebar sync for FRAME once redisplay is done.
Called from `window-buffer-change-functions' and
`window-selection-change-functions' with the frame whose windows
changed.  The hook only schedules; `vulpea-ui--sync-sidebar' does the
work when the command loop runs the timer.

The sync creates or deletes the side window, which resizes the main
windows.  Done here, inside the window change functions, that resize
would be folded into the state Emacs records at the end of the same
run, so no later redisplay would notice it: any mode laying itself
out from those hooks (visual-fill-column sizing its margins, say)
would stay one layout behind on every switch (vulpea-ui#75).  From a
timer, the resize is an ordinary change the next redisplay reports to
every hook.  One timer per frame, so a redisplay calling this hook
twice (it sits on two hooks) still yields a single sync."
  ;; Skip minibuffer interactions and re-entry during render
  (unless (or (minibufferp) vulpea-ui--rendering)
    (let ((frame (if (frame-live-p frame) frame (selected-frame))))
      ;; The hook is global once any frame has a sidebar; frames
      ;; without one have nothing to sync.
      (when (vulpea-ui--get-sidebar-buffer frame)
        (vulpea-ui--schedule-sync frame)))))

(defun vulpea-ui--schedule-sync (frame)
  "Arrange for `vulpea-ui--sync-sidebar' to run for FRAME after redisplay.
A frame with a sync already pending is left alone."
  (unless (gethash frame vulpea-ui--scheduled-syncs)
    (puthash frame
             (run-with-timer 0 nil #'vulpea-ui--run-scheduled-sync frame)
             vulpea-ui--scheduled-syncs)))

(defun vulpea-ui--run-scheduled-sync (frame)
  "Timer function for `vulpea-ui--schedule-sync': sync FRAME's sidebar.
Everything is recomputed here rather than decided at hook time; the
frame or its sidebar may be gone by now."
  (remhash frame vulpea-ui--scheduled-syncs)
  (when (and (frame-live-p frame) (not vulpea-ui--rendering))
    (vulpea-ui--sync-sidebar frame)))

(defun vulpea-ui--cancel-scheduled-syncs ()
  "Drop every pending sidebar sync."
  (maphash (lambda (_frame timer) (cancel-timer timer))
           vulpea-ui--scheduled-syncs)
  (clrhash vulpea-ui--scheduled-syncs))

(defun vulpea-ui--sync-sidebar (frame)
  "Bring FRAME's sidebar in line with the buffer in its main window.
Auto-hides the sidebar when the main window left a note for a
non-note buffer, shows it again when a note is back, and re-renders
when the note changed.  Runs from the timer armed by
`vulpea-ui--on-buffer-change', never from the window change functions
themselves; see there for why."
  (let* ((sidebar-buf (vulpea-ui--get-sidebar-buffer frame))
         (auto-hidden-p (gethash frame vulpea-ui--sidebar-auto-hidden)))
    (when sidebar-buf
      (let* ((main-win (vulpea-ui--get-main-window frame))
             (main-buf (when main-win (window-buffer main-win)))
             (note (vulpea-ui--get-note-from-buffer main-buf))
             ;; Only auto-hide if we previously had a note displayed
             (had-note (buffer-local-value 'vulpea-ui--current-note sidebar-buf))
             (visible (vulpea-ui--sidebar-visible-p frame))
             ;; Compare IDs directly (had-note is from sidebar buffer)
             (same-note (and note had-note
                             (equal (vulpea-note-id note)
                                    (vulpea-note-id had-note)))))
        (cond
         ;; Non-vulpea buffer: auto-hide if enabled AND we had a note before
         ((and (null note)
               had-note
               vulpea-ui-sidebar-auto-hide
               visible)
          (vulpea-ui--hide-sidebar-window frame)
          (puthash frame t vulpea-ui--sidebar-auto-hidden))
         ;; Vulpea buffer and was auto-hidden: show again
         ((and note auto-hidden-p)
          (remhash frame vulpea-ui--sidebar-auto-hidden)
          (vulpea-ui--show-sidebar-window frame)
          ;; Only re-render if note actually changed
          (unless same-note
            (vulpea-ui--render-sidebar note frame)))
         ;; Vulpea buffer and visible: update if needed
         ((and note visible (not same-note))
          (vulpea-ui--render-sidebar note frame)))))))

(defun vulpea-ui--hide-sidebar-window (&optional frame)
  "Hide the sidebar window in FRAME without killing the buffer.
Only an actual side window is deleted.  When the sidebar buffer is
displayed in a regular window (for example because it could not be
shown in a side window), the window is left untouched rather than
risking deletion of a main or sole window."
  (let ((win (vulpea-ui--get-sidebar-window frame)))
    (when (and (window-live-p win)
               (window-parameter win 'window-side))
      (delete-window win))))

(defun vulpea-ui--show-sidebar-window (&optional frame)
  "Show the sidebar window in FRAME."
  (let ((buf (vulpea-ui--get-sidebar-buffer frame)))
    (when (and buf (not (vulpea-ui--sidebar-visible-p frame)))
      (vulpea-ui--create-sidebar-window buf))))

(defvar vulpea-ui--db-refresh-pending nil
  "Non-nil when the database changed while the extraction worker was busy.
Flushed into a single refresh when the worker goes idle, so a bulk
sync produces one refresh instead of thousands.")

(defun vulpea-ui--setup-hooks ()
  "Set up hooks for sidebar content tracking."
  (add-hook 'window-buffer-change-functions #'vulpea-ui--on-buffer-change)
  (add-hook 'window-selection-change-functions #'vulpea-ui--on-buffer-change)
  ;; Auto-refresh hooks
  (when vulpea-ui-auto-refresh
    (if (boundp 'vulpea-db-updated-functions)
        ;; vulpea with the data-changed hook: refresh when the
        ;; database actually changes, which covers synchronous
        ;; updates, worker applies and removals.  A save on its own
        ;; changes no database content (the sync catches up later),
        ;; and buffer-derived widgets ride the idle timer, so
        ;; `after-save-hook' has nothing left to signal.
        (add-hook 'vulpea-db-updated-functions #'vulpea-ui--on-db-updated)
      ;; Older vulpea: a save is the only signal for synchronous
      ;; updates, even though it fires before the database catches up
      (add-hook 'after-save-hook #'vulpea-ui--on-save))
    ;; Async extraction (vulpea 2.6+): flush deferred refreshes when
    ;; the worker drains (and, without the data-changed hook, refresh
    ;; when background results land in the database)
    (when (boundp 'vulpea-db-worker-done-functions)
      (add-hook 'vulpea-db-worker-done-functions
                #'vulpea-ui--on-worker-done))
    (vulpea-ui--start-idle-timer)))

(defun vulpea-ui--teardown-hooks ()
  "Remove hooks for sidebar content tracking."
  (remove-hook 'window-buffer-change-functions #'vulpea-ui--on-buffer-change)
  (remove-hook 'window-selection-change-functions #'vulpea-ui--on-buffer-change)
  (vulpea-ui--cancel-scheduled-syncs)
  ;; Auto-refresh hooks
  (remove-hook 'after-save-hook #'vulpea-ui--on-save)
  (when (boundp 'vulpea-db-updated-functions)
    (remove-hook 'vulpea-db-updated-functions #'vulpea-ui--on-db-updated))
  (when (boundp 'vulpea-db-worker-done-functions)
    (remove-hook 'vulpea-db-worker-done-functions
                 #'vulpea-ui--on-worker-done))
  (setq vulpea-ui--db-refresh-pending nil)
  (vulpea-ui--stop-idle-timer))

(defun vulpea-ui--start-idle-timer ()
  "Start the idle timer for auto-refresh."
  (vulpea-ui--stop-idle-timer)
  (setq vulpea-ui--idle-timer
        (run-with-idle-timer vulpea-ui-auto-refresh-delay t
                             #'vulpea-ui--on-idle)))

(defun vulpea-ui--stop-idle-timer ()
  "Stop the idle timer for auto-refresh."
  (when vulpea-ui--idle-timer
    (cancel-timer vulpea-ui--idle-timer)
    (setq vulpea-ui--idle-timer nil)))

(defun vulpea-ui--on-save ()
  "Handle buffer save - refresh sidebar if visible.
Only installed on a vulpea without `vulpea-db-updated-functions': it
fires before the database catches up with the save, so the refresh
reads pre-save data.  With the data-changed hook available the
refresh waits for `vulpea-ui--on-db-updated' instead."
  (when (and (vulpea-ui--sidebar-visible-p)
             (vulpea-ui--get-note-from-buffer (current-buffer)))
    (vulpea-ui-sidebar-refresh)))

(defun vulpea-ui--on-db-updated (_path _count)
  "Refresh the sidebar after database content for a file changed.
Runs on `vulpea-db-updated-functions', vulpea's single data-changed
signal: synchronous updates (`vulpea-db-update-file', including saves
through `vulpea-utils-with-note-sync'), results landing from the
extraction worker, and removals.  The hook runs after the write
transaction commits, so the refresh reads the new content - unlike
`after-save-hook', which fires before the database update and showed
stale data (vulpea-ui#62).

PATH is ignored: a change in any file can affect what the sidebar
shows for the displayed note (backlinks, mentions), so the refresh is
not filtered by path.  Bulk operations run the hook once per file;
the refresh is deferred while the extraction worker is busy and
flushed once when the burst drains."
  (setq vulpea-ui--db-refresh-pending t)
  (vulpea-ui--flush-db-refresh))

(defun vulpea-ui--on-worker-done (_path status _count)
  "Flush a deferred sidebar refresh when the extraction worker drains.
On a vulpea with `vulpea-db-updated-functions' this is purely a
lifecycle signal: data changes mark the refresh pending in
`vulpea-ui--on-db-updated', and this handler only flushes it when
the burst that deferred it ends with a reply that changes no
data (stamped, stale) and thus announces nothing.  On an older
vulpea without the data-changed hook, replies with STATUS `applied'
or `missing' are also the only database change signal, so they mark
the refresh pending here."
  (unless (boundp 'vulpea-db-updated-functions)
    (when (memq status '(applied missing))
      (setq vulpea-ui--db-refresh-pending t)))
  (vulpea-ui--flush-db-refresh))

(defun vulpea-ui--flush-db-refresh ()
  "Refresh the sidebar for a pending database change, unless deferred.
While the extraction worker is busy the refresh stays pending - a
bulk sync coalesces into a single refresh when the burst drains.
The pending flag clears even when no sidebar is visible, so it does
not leak a stale refresh into the next database change."
  (when (and vulpea-ui--db-refresh-pending
             (or (not (fboundp 'vulpea-db-worker-busy-p))
                 (not (vulpea-db-worker-busy-p))))
    (setq vulpea-ui--db-refresh-pending nil)
    (when (vulpea-ui--sidebar-visible-p)
      (vulpea-ui-sidebar-refresh))))

(defun vulpea-ui--on-idle ()
  "Handle idle timeout - soft refresh preserving memos.
Only widgets whose deps changed (e.g. `buffer-modified-tick' for
stats and outline) will recompute."
  (when (vulpea-ui--sidebar-visible-p)
    (let* ((frame (selected-frame))
           (main-win (vulpea-ui--get-main-window frame))
           (main-buf (when main-win (window-buffer main-win)))
           (note (vulpea-ui--get-note-from-buffer main-buf))
           (instance (gethash frame vulpea-ui--sidebar-instances)))
      (when (and note instance
                 (vui-instance-buffer instance)
                 (buffer-live-p (vui-instance-buffer instance)))
        (with-current-buffer (vui-instance-buffer instance)
          (setq vulpea-ui--current-note note))
        (vui-update-props instance (list :note note))))))


;;; Utility functions

(defun vulpea-ui--setup-org-mode ()
  "Set up `org-mode' for parsing.
Mode hooks are always delayed: these buffers exist only to be read by
org-element, and running the user's `org-mode-hook' in them would run
arbitrary user setup in throwaway buffers - including
`vulpea-ui-sidebar-open' itself when it is on that hook, re-entering
the sidebar machinery from a temp buffer (see vulpea-ui#63).
All startup actions (inline images, LaTeX previews, visibility
cycling) are inhibited since these buffers are used only for
parsing.  Using `org-inhibit-startup' prevents `org-mode' from
processing buffer-level #+STARTUP keywords (e.g. inlineimages)
which would otherwise override let-bound variable suppression."
  (let ((org-inhibit-startup t))
    (delay-mode-hooks (org-mode))))

(defun vulpea-ui-clean-org-markup (text)
  "Clean `org-mode' markup from TEXT for display purposes.

This function removes or simplifies various `org-mode' constructs:

- Links: [[url][title]] becomes title, [[url]] becomes url
- Drawers: :PROPERTIES:...:END: blocks are removed
- Metadata: #+TITLE:, #+FILETAGS:, etc. lines are removed
- Whitespace: multiple spaces/tabs are collapsed to single space

Returns the cleaned string, or nil if TEXT is nil."
  (when text
    (let ((result text))
      ;; Remove drawers (:PROPERTIES:...:END:, :LOGBOOK:...:END:, etc.)
      (setq result (replace-regexp-in-string
                    "^[ \t]*:[A-Z_]+:[ \t]*\n\\(?:.*\n\\)*?[ \t]*:END:[ \t]*\n?"
                    ""
                    result))
      ;; Remove metadata lines (#+TITLE:, #+FILETAGS:, etc.)
      (setq result (replace-regexp-in-string
                    "^[ \t]*#\\+[A-Za-z_]+:.*\n?"
                    ""
                    result))
      ;; Replace [[link][description]] with description (any link type)
      (setq result (replace-regexp-in-string
                    "\\[\\[\\([^]]+\\)\\]\\[\\([^]]+\\)\\]\\]"
                    "\\2"
                    result))
      ;; Replace bare [[link]] with the link target
      ;; For id: links, remove them; for URLs, keep the URL
      (setq result (replace-regexp-in-string
                    "\\[\\[id:[^]]+\\]\\]"
                    ""
                    result))
      (setq result (replace-regexp-in-string
                    "\\[\\[\\([^]]+\\)\\]\\]"
                    "\\1"
                    result))
      ;; Clean up multiple spaces/tabs
      (setq result (replace-regexp-in-string "[ \t]+" " " result))
      ;; Clean up multiple newlines (but keep paragraph breaks)
      (setq result (replace-regexp-in-string "\n\\{3,\\}" "\n\n" result))
      (string-trim result))))

(defun vulpea-ui-current-note ()
  "Get the current note from context.
For use within widget components."
  (use-vulpea-ui-note))

(defun vulpea-ui-visit-note (note)
  "Navigate to NOTE in the main window, preserving sidebar layout."
  (when note
    (let ((main-win (vulpea-ui--get-main-window)))
      (when main-win
        (select-window main-win)
        (find-file (vulpea-note-path note))
        (when (> (vulpea-note-level note) 0)
          (goto-char (vulpea-note-pos note)))))))

(defun vulpea-ui-follow-link-at-point ()
  "Follow the link or item under point."
  (interactive)
  (vui-activate))

(defun vulpea-ui-widget-toggle-at-point ()
  "Toggle the widget collapse state at point."
  (interactive)
  (vulpea-ui-follow-link-at-point))


;;; Widget wrapper component

(defun vulpea-ui--widget-collapsed-p (entry)
  "Return non-nil if the widget registered as ENTRY should start collapsed.
ENTRY is a registry plist, or nil for a widget outside the sidebar.
Its :collapsed wins when set, even to nil; otherwise
`vulpea-ui-default-widget-collapsed' decides."
  (if (plist-member entry :collapsed)
      (plist-get entry :collapsed)
    vulpea-ui-default-widget-collapsed))

(vui-defcomponent vulpea-ui-widget (title count)
  "Standard widget wrapper with collapsible header.
TITLE is the widget title string.
COUNT is an optional count to display in the header.
CHILDREN (implicit) is a function returning the widget content.

The widget starts collapsed as its registration says (see
`vulpea-ui-register-widget'), falling back to
`vulpea-ui-default-widget-collapsed'."
  :render
  (let ((display-title (if count
                           (format "%s (%s)" title count)
                         title))
        (entry (vui-use-context vulpea-ui--widget-entry-context)))
    (vui-collapsible
      :title display-title
      :initially-expanded (not (vulpea-ui--widget-collapsed-p entry))
      :title-face 'vulpea-ui-widget-header-face
      :key title
      :indent 2
      (when children
        (funcall children)))))


;;; Shared components

(vui-defcomponent vulpea-ui-note-link (note on-click)
  "Clickable link component for a vulpea note.
NOTE is the vulpea-note struct.
ON-CLICK is an optional callback (defaults to `vulpea-ui-visit-note')."
  :render
  (when note
    (vui-button (or (vulpea-note-title note) "(untitled)")
      :on-click (lambda ()
                  (funcall (or on-click #'vulpea-ui-visit-note) note))
      :help-echo nil)))

(vui-defcomponent vulpea-ui-note-preview (note max-lines strip-drawers strip-metadata)
  "Rendered preview of note content.
NOTE is the vulpea-note struct.
MAX-LINES limits the preview length (default: 10).
STRIP-DRAWERS removes property drawers (default: t).
STRIP-METADATA removes #+TITLE, #+FILETAGS, etc. (default: t)."
  :render
  (let* ((max-lines (or max-lines 10))
         (strip-drawers (if (null strip-drawers) t strip-drawers))
         (strip-metadata (if (null strip-metadata) t strip-metadata))
         (content (vulpea-ui--get-note-preview note max-lines strip-drawers strip-metadata)))
    (when content
      (vui-text content))))

(defun vulpea-ui--get-note-preview (note max-lines strip-drawers strip-metadata)
  "Get preview text for NOTE.
MAX-LINES limits the number of lines.
STRIP-DRAWERS removes property drawers when non-nil.
STRIP-METADATA removes org metadata lines when non-nil."
  (when (and note (vulpea-note-path note))
    (let ((path (vulpea-note-path note)))
      (with-temp-buffer
        (insert-file-contents path)
        (goto-char (vulpea-note-pos note))
        ;; Skip the heading line itself if it's a heading note
        (when (> (vulpea-note-level note) 0)
          (forward-line 1))
        (let ((lines nil)
              (count 0))
          (while (and (< count max-lines)
                      (not (eobp)))
            (let ((line (buffer-substring-no-properties
                         (line-beginning-position)
                         (line-end-position))))
              ;; Filter lines based on settings
              (unless (or (and strip-drawers
                               (or (string-match-p "^[ \t]*:PROPERTIES:$" line)
                                   (string-match-p "^[ \t]*:END:$" line)
                                   (string-match-p "^[ \t]*:[A-Z_]+:.*$" line)))
                          (and strip-metadata
                               (string-match-p "^#\\+" line))
                          (string-empty-p (string-trim line)))
                (push line lines)
                (cl-incf count)))
            (forward-line 1))
          (when lines
            (string-join (nreverse lines) "\n")))))))


;;; Narrowing scope

(defun vulpea-ui--restriction-key (buf)
  "Return BUF's active restriction as a (BEG . END) cons, or nil.
Nil when BUF is not narrowed, not live, or when
`vulpea-ui-respect-narrowing' is disabled.  Used as a memo dependency
so buffer-derived widgets recompute when the restriction changes."
  (when (and vulpea-ui-respect-narrowing (buffer-live-p buf))
    (with-current-buffer buf
      (when (buffer-narrowed-p)
        (cons (point-min) (point-max))))))

(defun vulpea-ui-narrowing-scope (note)
  "Return the narrowing scope for NOTE's visiting buffer, or nil.
Non-nil only when `vulpea-ui-respect-narrowing' is enabled and an
org buffer visiting NOTE's file is narrowed.  The scope is a plist
with :beg and :end (the restriction bounds) and :ids, the IDs of the
entries inside the restriction in document order: the entry at the
restriction start plus every heading below it.  IDs outside the
restriction never enter the scope - narrowing to a subtree drops the
file-level ID, so links targeting the file as a whole fall out of a
subtree-scoped view.

The sidebar root calls this once per render pass and provides the
result as the `vulpea-ui-scope' context; widgets should consume the
context via `use-vulpea-ui-scope' rather than calling this directly."
  (when (and vulpea-ui-respect-narrowing note (vulpea-note-path note))
    (let ((buf (find-buffer-visiting (vulpea-note-path note))))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (when (and (buffer-narrowed-p) (derived-mode-p 'org-mode))
            (let (ids)
              (save-excursion
                (goto-char (point-min))
                ;; The entry containing the restriction start.  When
                ;; the restriction starts mid-entry its heading sits
                ;; outside the accessible portion and no ID is found -
                ;; the scope then holds only the headings below.
                (when-let* ((id (ignore-errors (org-entry-get nil "ID"))))
                  (push id ids))
                (while (outline-next-heading)
                  (when-let* ((id (org-entry-get nil "ID")))
                    (push id ids))))
              (list :beg (point-min) :end (point-max)
                    :ids (delete-dups (nreverse ids))))))))))


;;; Stats widget

(vui-defcomponent vulpea-ui-widget-stats ()
  "Widget displaying statistics about the current note."
  :render
  (let ((note (use-vulpea-ui-note)))
    (when note
      (let* ((note-buf (when (vulpea-note-path note)
                         (find-buffer-visiting (vulpea-note-path note))))
             (tick (when note-buf (buffer-modified-tick note-buf)))
             (scope (use-vulpea-ui-scope))
             (stats (vui-use-memo (note tick scope)
                      (vulpea-ui--compute-stats note)))
             (chars (plist-get stats :chars))
             (words (plist-get stats :words))
             (links (plist-get stats :links)))
        (vui-component 'vulpea-ui-widget
          :title "Stats"
          :children
          (lambda ()
            (vui-text
                (format "%s chars · %s words · %d links"
                        (vulpea-ui--format-number chars)
                        (vulpea-ui--format-number words)
                        links)
              :face 'vulpea-ui-stats-face)))))))

(defun vulpea-ui--compute-stats (note)
  "Compute statistics for NOTE.
Returns a plist with :chars, :words, and :links.
If the note's file is open in a buffer, reads from buffer for live
stats; a narrowed buffer contributes only its accessible portion (see
`vulpea-ui-respect-narrowing'), with the link count filtered by
position to match.  Otherwise reads from disk."
  (if (and note (vulpea-note-path note))
      (let ((path (vulpea-note-path note))
            (links (seq-filter #'vulpea-ui--note-link-p
                               (vulpea-note-links note)))
            (existing-buf (find-buffer-visiting (vulpea-note-path note))))
        (let* ((restriction (vulpea-ui--restriction-key existing-buf))
               (content (if existing-buf
                            (with-current-buffer existing-buf
                              (if restriction
                                  (buffer-substring-no-properties (point-min) (point-max))
                                (save-restriction
                                  (widen)
                                  (buffer-substring-no-properties (point-min) (point-max)))))
                          (with-temp-buffer
                            (insert-file-contents path)
                            (buffer-substring-no-properties (point-min) (point-max)))))
               (links (if restriction
                          (seq-filter (lambda (link)
                                        (let ((pos (plist-get link :pos)))
                                          (and pos
                                               (>= pos (car restriction))
                                               (< pos (cdr restriction)))))
                                      links)
                        links))
               (chars (length content))
               (words (length (split-string content "\\W+" t))))
          (list :chars chars :words words :links (length links))))
    (list :chars 0 :words 0 :links 0)))

(defun vulpea-ui--format-number (n)
  "Format number N with thousands separators."
  (let ((s (number-to-string n)))
    (if (< n 1000)
        s
      (let ((result nil)
            (i 0))
        (dolist (c (reverse (string-to-list s)))
          (when (and (> i 0) (= (mod i 3) 0))
            (push ?, result))
          (push c result)
          (cl-incf i))
        (apply #'string result)))))


;;; Outline widget

(vui-defcomponent vulpea-ui-widget-outline ()
  "Widget displaying the heading structure of the current note."
  :render
  (let ((note (use-vulpea-ui-note)))
    (when note
      (let* ((note-buf (when (vulpea-note-path note)
                         (find-buffer-visiting (vulpea-note-path note))))
             (tick (when note-buf (buffer-modified-tick note-buf)))
             (scope (use-vulpea-ui-scope))
             (headings (vui-use-memo (note tick scope)
                         (vulpea-ui--parse-headings note))))
        (vui-component 'vulpea-ui-widget
          :title "Outline"
          :count (length headings)
          :children
          (lambda ()
            (if headings
                (seq-map
                 (lambda (heading)
                   (vulpea-ui--render-outline-heading heading note))
                 headings)
              (vui-muted "No headings"))))))))

(defun vulpea-ui--heading-archived-p (hl archive-tag)
  "Return non-nil if HL or any of its ancestors has ARCHIVE-TAG."
  (let ((current hl)
        (archived nil))
    (while (and current (not archived))
      (when (member archive-tag (org-element-property :tags current))
        (setq archived t))
      (setq current (org-element-property :parent current)))
    archived))

(defun vulpea-ui--parse-headings (note)
  "Parse headings from NOTE using org-element.
Returns a list of plists with :title, :level, and :pos.
When the buffer visiting NOTE's file is narrowed (and
`vulpea-ui-respect-narrowing' is enabled), only the accessible
portion is parsed; :pos values always point into the widened file, so
jumping from the outline lands on the heading regardless of
narrowing."
  (when (and note (vulpea-note-path note))
    (let ((path (vulpea-note-path note))
          (max-depth vulpea-ui-outline-max-depth)
          (existing-buf (find-buffer-visiting (vulpea-note-path note)))
          (offset 0))
      (with-temp-buffer
        (if existing-buf
            (insert (with-current-buffer existing-buf
                      (if (vulpea-ui--restriction-key existing-buf)
                          (progn
                            (setq offset (1- (point-min)))
                            (buffer-substring-no-properties (point-min) (point-max)))
                        (save-restriction
                          (widen)
                          (buffer-substring-no-properties (point-min) (point-max))))))
          (insert-file-contents path))
        (vulpea-ui--setup-org-mode)
        (let ((headings nil)
              (archive-tag org-archive-tag))
          (org-element-map (org-element-parse-buffer 'headline) 'headline
            (lambda (hl)
              (let ((level (org-element-property :level hl))
                    (title (vulpea-ui--clean-org-links
                            (org-element-property :raw-value hl)))
                    (pos (org-element-property :begin hl)))
                (when (and (not (vulpea-ui--heading-archived-p hl archive-tag))
                           (or (null max-depth) (<= level max-depth)))
                  (push (list :title title :level level :pos (+ offset pos))
                        headings)))))
          (nreverse headings))))))

(defun vulpea-ui--render-outline-heading (heading note)
  "Render a single HEADING for outline widget.
NOTE is the parent note for navigation."
  (let* ((title (plist-get heading :title))
         (level (plist-get heading :level))
         (pos (plist-get heading :pos))
         ;; Indent based on level: level 1 = 0, level 2 = 5, etc.
         (indent (* (1- level) 5)))
    (vui-vstack
     :indent indent
     (vui-button (concat "· " title)
       :face 'vulpea-ui-outline-heading-face
       :no-decoration t
       :on-click (lambda ()
                   (vulpea-ui--jump-to-position note pos))
       :help-echo nil))))

(defun vulpea-ui--jump-to-position (note pos)
  "Jump to position POS in NOTE's file.
The buffer is widened when POS is outside its restriction, and the
heading is revealed along with its outline path."
  (when (and note pos)
    (let ((main-win (vulpea-ui--get-main-window)))
      (when main-win
        (select-window main-win)
        (find-file (vulpea-note-path note))
        (unless (<= (point-min) pos (point-max))
          (widen))
        (goto-char pos)
        (org-fold-reveal)
        (org-fold-show-entry)
        (recenter)))))


;;; Tasks widget

(vui-defcomponent vulpea-ui-widget-tasks ()
  "Widget listing the open tasks of the current note.
A task is a heading with a todo keyword that is not a done one.  Tasks
nest under the tasks above them in the outline.  Clicking a title jumps
to the task, clicking its keyword changes the state with `org-todo',
the same as \\[org-todo] on the heading.  The widget is absent when the
note has no open tasks.  When the note's buffer is narrowed (and
`vulpea-ui-respect-narrowing' is enabled), only the tasks inside the
restriction are listed."
  :state ((revision 0))
  :render
  (let ((note (use-vulpea-ui-note)))
    (when note
      (let* ((note-buf (when (vulpea-note-path note)
                         (find-buffer-visiting (vulpea-note-path note))))
             (tick (when note-buf (buffer-modified-tick note-buf)))
             (scope (use-vulpea-ui-scope))
             (tasks (vui-use-memo (note tick scope)
                      (vulpea-ui--parse-tasks note scope))))
        (when tasks
          (vui-component 'vulpea-ui-widget
            :title "Tasks"
            :count (vulpea-ui--scoped-count-display
                    (length tasks) (length tasks) scope)
            :children
            (lambda ()
              (seq-map
               (lambda (task)
                 (vulpea-ui--render-task
                  task note
                  ;; Re-render now rather than on the next idle refresh,
                  ;; so the list and the positions in it are current.
                  (lambda () (vui-set-state :revision #'1+))))
               tasks))))))))

(defconst vulpea-ui--todo-state-variables
  '(org-todo-keywords-1 org-not-done-keywords org-done-keywords
    org-todo-kwd-alist org-todo-sets org-todo-heads
    org-todo-regexp org-not-done-regexp org-not-done-heading-regexp
    org-todo-line-regexp org-todo-line-tags-regexp
    org-complex-heading-regexp org-complex-heading-regexp-format)
  "Buffer-local variables in which Org keeps a buffer's todo keywords.
`vulpea-ui--parse-tasks' copies them from the note's buffer, so the
parse agrees with `org-todo' there.")

(defun vulpea-ui--task-hidden-p (hl archive-tag)
  "Return non-nil if HL is in an archived or commented subtree.
ARCHIVE-TAG is the archive tag.  HL and its ancestors are checked."
  (seq-some (lambda (el)
              (or (org-element-property :commentedp el)
                  (member archive-tag (org-element-property :tags el))))
            (org-element-lineage hl nil t)))

(defun vulpea-ui--parse-tasks (note &optional scope)
  "Return the open tasks in NOTE's file, in document order.
A task is a heading with a todo keyword that is not a done one,
outside archived and commented subtrees.  The buffer visiting the file
is read when there is one, so unsaved edits count and the todo
keywords are the ones Org uses in that buffer.
With SCOPE (see `vulpea-ui-narrowing-scope'), only the tasks inside
the restriction are returned.

Each task is a plist with :title, :keyword, :priority (a character or
nil), :pos (the heading start in the widened buffer), :depth (how many
of the returned tasks it is nested under) and :index (how many earlier
tasks have the same title, so title and index tell tasks apart)."
  (when (and note (vulpea-note-path note))
    (let* ((path (vulpea-note-path note))
           (buf (find-buffer-visiting path))
           (beg (plist-get scope :beg))
           (end (plist-get scope :end)))
      (with-temp-buffer
        ;; Parse the whole file even when narrowed: #+TODO lines above
        ;; the restriction still define the keywords.  The scope filters
        ;; the result instead, and positions need no offset.
        (if buf
            (insert (with-current-buffer buf
                      (save-restriction
                        (widen)
                        (buffer-substring-no-properties
                         (point-min) (point-max)))))
          (insert-file-contents path))
        ;; Keywords can come from a #+SETUPFILE given relative to the note.
        (setq default-directory (file-name-directory path))
        (vulpea-ui--setup-org-mode)
        ;; A visited note's tasks are the ones `org-todo' sees there, so
        ;; take its keywords as computed in that buffer rather than
        ;; recomputing them from the text.
        (when buf
          (dolist (var vulpea-ui--todo-state-variables)
            (when (local-variable-p var buf)
              (set (make-local-variable var) (buffer-local-value var buf)))))
        (let ((archive-tag org-archive-tag)
              (shown (make-hash-table :test 'eq))
              (seen (make-hash-table :test 'equal))
              (tasks nil))
          (org-element-map (org-element-parse-buffer 'headline) 'headline
            (lambda (hl)
              (let ((pos (org-element-property :begin hl)))
                (when (and (eq (org-element-property :todo-type hl) 'todo)
                           (or (null scope) (and (<= beg pos) (< pos end)))
                           (not (vulpea-ui--task-hidden-p hl archive-tag)))
                  (let* ((title (vulpea-ui--clean-org-links
                                 (org-element-property :raw-value hl)))
                         (index (gethash title seen 0)))
                    (puthash hl t shown)
                    (puthash title (1+ index) seen)
                    (push (list :title title
                                :keyword (org-element-property :todo-keyword hl)
                                :priority (org-element-property :priority hl)
                                :pos pos
                                :depth (seq-count (lambda (parent)
                                                    (gethash parent shown))
                                                  (org-element-lineage hl))
                                :index index)
                          tasks))))))
          (nreverse tasks))))))

(defun vulpea-ui--priority-string (priority)
  "Return PRIORITY, as parsed by org-element, as written in its cookie.
Org 9.8 parses a numeric priority to the number and provides
`org-priority-to-string' to turn it back; older Org parses every
cookie to its character.  A value Org does not consider valid shows
as its character instead of signaling an error."
  (if (and (fboundp 'org-priority-valid-value-p)
           (fboundp 'org-priority-to-string)
           (org-priority-valid-value-p priority t))
      (org-priority-to-string priority)
    (char-to-string priority)))

(defun vulpea-ui--render-task (task note on-change)
  "Render TASK of NOTE as a row: keyword, priority, then title.
The row is indented by the task's depth.  Clicking the keyword changes
the state (see `vulpea-ui--task-change-state') and then calls
ON-CHANGE; clicking the title jumps to the task."
  (let* ((title (plist-get task :title))
         (keyword (plist-get task :keyword))
         (priority (plist-get task :priority))
         (id (list title (plist-get task :index)))
         (state-key (cons 'vulpea-ui-task-state id)))
    (vui-vstack
     :indent (* 2 (plist-get task :depth))
     (vui-hstack
      (vui-button keyword
        :key state-key
        :face (org-get-todo-face keyword)
        :no-decoration t
        :on-click (lambda ()
                    (vulpea-ui--task-change-state note task state-key)
                    (funcall on-change))
        :help-echo "Change the state with org-todo")
      (when priority
        (vui-text (format "[#%s]" (vulpea-ui--priority-string priority))
                  :face 'org-priority))
      (vui-button (if (string-empty-p title) "(untitled)" title)
        :key (cons 'vulpea-ui-task id)
        :face 'vulpea-ui-task-title-face
        :no-decoration t
        :on-click (lambda () (vulpea-ui--task-jump note task))
        :help-echo nil)))))

(defmacro vulpea-ui--with-task-buffer (note &rest body)
  "Run BODY in the buffer visiting NOTE's file, visiting it if needed.
The buffer stays narrowed when `vulpea-ui-respect-narrowing' is on, as
the widget then lists only the tasks inside the restriction.  With it
off every task is listed, so BODY runs widened."
  (declare (indent 1) (debug t))
  `(with-current-buffer (find-file-noselect (vulpea-note-path ,note))
     (save-restriction
       (unless vulpea-ui-respect-narrowing
         (widen))
       ,@body)))

(defun vulpea-ui--task-at (pos title)
  "Return the start of the open task titled TITLE at POS, or nil.
Tasks in archived or commented subtrees do not count, as in
`vulpea-ui--parse-tasks'."
  (save-excursion
    (goto-char pos)
    (when (and (org-at-heading-p)
               (org-entry-is-todo-p)
               (not (org-in-archived-heading-p))
               (not (org-in-commented-heading-p)))
      (let ((heading (org-element-at-point)))
        (when (equal (vulpea-ui--clean-org-links
                      (org-element-property :raw-value heading))
                     title)
          (org-element-property :begin heading))))))

(defun vulpea-ui--task-locate (task)
  "Return the start of TASK's heading in the current buffer, or nil.
TASK comes from `vulpea-ui--parse-tasks'.  Its :pos is trusted only
while the heading there is still an open task with the same title,
because an edit since the last render moves headings around.
Otherwise the open task with that title nearest to :pos is taken.
Only the accessible portion of the buffer is searched; see
`vulpea-ui--with-task-buffer'."
  (let ((title (plist-get task :title))
        (pos (plist-get task :pos)))
    (or (and (<= (point-min) pos) (< pos (point-max))
             (vulpea-ui--task-at pos title))
        (save-excursion
          (goto-char (point-min))
          (let ((best nil))
            (while (re-search-forward org-outline-regexp-bol nil t)
              (when-let* ((start (vulpea-ui--task-at (match-beginning 0) title)))
                (when (or (null best)
                          (< (abs (- start pos)) (abs (- best pos))))
                  (setq best start))))
            best)))))

(defun vulpea-ui--task-change-state (note task &optional key)
  "Change the todo state of TASK in NOTE's file with `org-todo'.
The change is what \\[org-todo] does on the heading, so custom
keywords, repeaters and logging work as usual.  KEY is the key of the
pressed button, and point is moved onto it first: when the task is
closed and its row goes away, vui then lands on the nearest row still
there.  Return non-nil when the task was found."
  (when (and key (fboundp 'vui-goto-key))
    (vui-goto-key key))
  (vulpea-ui--with-task-buffer note
    (if-let* ((pos (vulpea-ui--task-locate task)))
        (progn
          (save-excursion
            (goto-char pos)
            ;; A region left active in the note would make `org-todo'
            ;; act on its headings instead of this one.
            (let ((org-loop-over-headlines-in-active-region nil))
              (org-todo)))
          t)
      (message "vulpea-ui: %s is no longer an open task"
               (plist-get task :title))
      nil)))

(defun vulpea-ui--task-jump (note task)
  "Jump to TASK of NOTE in the main window.
The heading is located as for a state change, falling back to the
position from the last render."
  (vulpea-ui--jump-to-position
   note
   (or (vulpea-ui--with-task-buffer note
         (vulpea-ui--task-locate task))
       (plist-get task :pos))))


;;; Backlinks widget

(vui-defcomponent vulpea-ui-widget-backlinks ()
  "Widget displaying notes that link to the current note.
Groups backlinks by file and shows heading context with optional
previews.  When the note's buffer is narrowed (and
`vulpea-ui-respect-narrowing' is enabled), only backlinks targeting
IDs inside the restriction are shown, and the header count carries a
narrowed marker."
  :render
  (let ((note (use-vulpea-ui-note)))
    (when note
      (let* ((scope (use-vulpea-ui-scope))
             (result (vui-use-memo (note scope)
                       (vulpea-ui--get-grouped-backlinks note scope)))
             (groups (plist-get result :groups))
             (filtered-count (plist-get result :filtered-count))
             (total-count (plist-get result :total-count))
             (count-display (vulpea-ui--scoped-count-display
                             filtered-count total-count scope)))
        (vui-component 'vulpea-ui-widget
          :title "Backlinks"
          :count count-display
          :children
          (lambda ()
            (if groups
                (vui-vstack
                 :spacing 1
                 (seq-map #'vulpea-ui--render-backlink-group groups))
              (vui-muted "No backlinks"))))))))

(defun vulpea-ui--scoped-count-display (filtered total scope)
  "Format a widget header count that may be narrowing-scoped.
FILTERED and TOTAL are the item counts after and before presentation
filtering; widgets without such filtering pass the same number twice.
A non-nil SCOPE (see `vulpea-ui-narrowing-scope') appends a narrowed
marker so a shrunken list reads as scoped, not as missing items."
  (let ((base (if (= filtered total)
                  (format "%d" filtered)
                (format "%d/%d" filtered total))))
    (if scope (concat base " · narrowed") base)))

(defun vulpea-ui--get-grouped-backlinks (note &optional scope)
  "Get backlinks to NOTE grouped by file.
Backlinks may target any ID living in NOTE's file: the file-level ID
or a heading-level one, so links to a heading show up alongside links
to the file itself.  A non-nil SCOPE (a narrowing scope plist, see
`vulpea-ui--narrowing-scope') restricts the targets to its :ids, so a
narrowed buffer shows only backlinks into the accessible portion.
Returns a plist with :groups, :filtered-count, and :total-count.
Each group has :file-note, :path, and :mentions.
Each mention has :heading-path, :pos, :preview, and - when the link
targets an ID other than NOTE's - the :target-title of that note.
Applies `vulpea-ui-backlinks-note-filter' and
`vulpea-ui-backlinks-context-types'."
  (if (null note)
      (list :groups nil :filtered-count 0 :total-count 0)
    (let* ((target-id (vulpea-note-id note))
           (scope-ids (plist-get scope :ids))
           (in-scope (lambda (id) (or (null scope) (member id scope-ids))))
           ;; Every note in the file - the file-level note plus any
           ;; heading carrying its own ID - is a valid link target.
           (file-notes (when (vulpea-note-path note)
                         (vulpea-db-query-by-file-path
                          (vulpea-note-path note))))
           (titles-by-id (make-hash-table :test 'equal)))
      (dolist (fn file-notes)
        (when (funcall in-scope (vulpea-note-id fn))
          (puthash (vulpea-note-id fn) (vulpea-note-title fn) titles-by-id)))
      ;; The anchor note is a target even when the DB has not indexed
      ;; its file yet (or the path query returns nothing).
      (when (funcall in-scope target-id)
        (puthash target-id (vulpea-note-title note) titles-by-id))
      (let* ((backlinks (when (> (hash-table-count titles-by-id) 0)
                          (vulpea-db-query-by-links-some
                           (hash-table-keys titles-by-id))))
             ;; Group backlinks by file path
             (by-path (make-hash-table :test 'equal))
             (total-count 0))
        ;; Collect all mentions grouped by path (deduplicate by position)
        (let ((seen-positions (make-hash-table :test 'equal)))
          (dolist (bl backlinks)
            (let* ((path (vulpea-note-path bl))
                   (links (vulpea-note-links bl))
                   ;; Find links pointing to any of our targets
                   (target-links (seq-filter
                                  (lambda (link)
                                    (and (vulpea-ui--note-link-p link)
                                         (gethash (plist-get link :dest)
                                                  titles-by-id)))
                                  links)))
              (dolist (link target-links)
                (let* ((pos (plist-get link :pos))
                       (dest (plist-get link :dest))
                       (key (cons path pos)))
                  ;; Only add if we haven't seen this path+position combo
                  (unless (gethash key seen-positions)
                    (puthash key t seen-positions)
                    (cl-incf total-count)
                    (push (list :pos pos
                                :source-note bl
                                :target-id dest
                                ;; Annotate mentions that target another
                                ;; note in the file (i.e. a heading)
                                :target-title (unless (equal dest target-id)
                                                (gethash dest titles-by-id)))
                          (gethash path by-path))))))))
        ;; Batch fetch file-level notes
        (let* ((paths (hash-table-keys by-path))
               (file-notes (when paths
                             (vulpea-db-query-by-file-paths paths 0)))
               (file-notes-by-path (make-hash-table :test 'equal)))
          ;; Index file notes by path
          (dolist (fn file-notes)
            (puthash (vulpea-note-path fn) fn file-notes-by-path))
          ;; Build grouped result with filtering
          (let ((result nil)
                (filtered-count 0))
            (dolist (path paths)
              (let* ((file-note (gethash path file-notes-by-path))
                     ;; Apply note filter
                     (note-allowed (funcall vulpea-ui-backlinks-note-filter file-note)))
                (when note-allowed
                  (let* ((mentions (gethash path by-path))
                         ;; Sort mentions by position
                         (sorted-mentions (seq-sort
                                           (lambda (a b)
                                             (< (plist-get a :pos) (plist-get b :pos)))
                                           mentions))
                         ;; Enrich mentions with heading context and preview
                         ;; (context type filtering now happens inside this function)
                         (enriched (vulpea-ui--enrich-backlink-mentions
                                    path sorted-mentions)))
                    (when enriched
                      (cl-incf filtered-count (length enriched))
                      (push (list :file-note file-note
                                  :path path
                                  :mentions enriched)
                            result))))))
            ;; Sort groups according to configuration
            (list :groups (vulpea-ui--sort-backlink-groups result)
                  :filtered-count filtered-count
                  :total-count total-count)))))))

(defun vulpea-ui--sort-backlink-groups (groups)
  "Sort GROUPS according to `vulpea-ui-backlinks-sort'."
  (pcase vulpea-ui-backlinks-sort
    ('nil groups)
    ('title-asc (seq-sort (lambda (a b)
                            (string< (or (vulpea-note-title (plist-get a :file-note)) "")
                                     (or (vulpea-note-title (plist-get b :file-note)) "")))
                          groups))
    ('title-desc (seq-sort (lambda (a b)
                             (string> (or (vulpea-note-title (plist-get a :file-note)) "")
                                      (or (vulpea-note-title (plist-get b :file-note)) "")))
                           groups))
    ((pred functionp) (seq-sort vulpea-ui-backlinks-sort groups))
    (_ groups)))

(defun vulpea-ui--enrich-backlink-mentions (path mentions)
  "Enrich MENTIONS with heading context and preview from file at PATH.
Each mention carries its own :target-id (the ID the link points to),
which centers the prose preview on that link, and optionally a
:target-title that is passed through to the result.
Filters by `vulpea-ui-backlinks-context-types' BEFORE expensive operations.
Deduplicates mentions with identical heading-path, preview text and
target."
  (when (and path mentions)
    (with-temp-buffer
      (insert-file-contents path)
      (vulpea-ui--setup-org-mode)
      ;; First pass: detect context types (cheap) and filter early
      (let* ((mentions-with-type
              (seq-map
               (lambda (mention)
                 (let* ((pos (plist-get mention :pos))
                        (line (save-excursion
                                (goto-char pos)
                                (buffer-substring-no-properties
                                 (line-beginning-position)
                                 (line-end-position))))
                        (context-type (vulpea-ui--detect-context-type pos line)))
                   (append (list :context-type context-type) mention)))
               mentions))
             ;; Filter by context type BEFORE expensive operations
             (filtered
              (if (eq vulpea-ui-backlinks-context-types t)
                  mentions-with-type
                (seq-filter
                 (lambda (m)
                   (memq (plist-get m :context-type)
                         vulpea-ui-backlinks-context-types))
                 mentions-with-type))))
        ;; Only parse headings if we have any filtered mentions
        (when filtered
          (let ((headings (vulpea-ui--parse-all-headings))
                (seen (make-hash-table :test 'equal))
                (result nil))
            (dolist (mention filtered)
              (let* ((pos (plist-get mention :pos))
                     (target-title (plist-get mention :target-title))
                     (heading-path (vulpea-ui--find-heading-path headings pos))
                     (preview (when vulpea-ui-backlinks-show-preview
                                (vulpea-ui--extract-preview
                                 pos (plist-get mention :target-id))))
                     ;; Create dedup key from heading-path, preview text
                     ;; and target
                     (preview-text (when preview (plist-get preview :text)))
                     (dedup-key (list heading-path preview-text target-title)))
                ;; Only add if we haven't seen this heading+preview combo
                (unless (gethash dedup-key seen)
                  (puthash dedup-key t seen)
                  (push (list :pos pos
                              :heading-path heading-path
                              :preview preview
                              :target-title target-title)
                        result))))
            (nreverse result)))))))

(defun vulpea-ui--parse-all-headings ()
  "Parse all headings in current buffer.
Returns list of (:title :level :begin :end) plists sorted by position."
  (let ((headings nil)
        (archive-tag org-archive-tag))
    (org-element-map (org-element-parse-buffer 'headline) 'headline
      (lambda (hl)
        (unless (vulpea-ui--heading-archived-p hl archive-tag)
          (push (list :title (org-element-property :raw-value hl)
                      :level (org-element-property :level hl)
                      :begin (org-element-property :begin hl)
                      :end (org-element-property :end hl))
                headings))))
    (seq-sort (lambda (a b) (< (plist-get a :begin) (plist-get b :begin)))
              headings)))

(defun vulpea-ui--find-heading-path (headings pos)
  "Find the heading path for position POS given HEADINGS.
Returns a list of heading titles from outermost to innermost."
  (let ((path nil)
        (current-level 0))
    (dolist (h headings)
      (let ((begin (plist-get h :begin))
            (end (plist-get h :end))
            (level (plist-get h :level))
            (title (plist-get h :title)))
        (when (and (<= begin pos) (< pos end))
          ;; This heading contains our position
          (cond
           ;; New top-level heading, reset path
           ((= level 1)
            (setq path (list title)
                  current-level 1))
           ;; Deeper heading, add to path
           ((> level current-level)
            (setq path (append path (list title))
                  current-level level))
           ;; Same or shallower level, replace at this level
           ((<= level current-level)
            (setq path (append (seq-take path (1- level)) (list title))
                  current-level level))))))
    path))

(defun vulpea-ui--extract-preview (pos target-id)
  "Extract preview info around POS in current buffer.
TARGET-ID is the ID of the note being linked to.
Returns a plist with :type and type-specific content:
  - :type meta    -> :key :value
  - :type header  -> :text
  - :type table   -> :text
  - :type list    -> :text
  - :type quote   -> :text
  - :type code    -> :text
  - :type footnote -> :text
  - :type prose   -> :text"
  (save-excursion
    (goto-char pos)
    (let* ((line (buffer-substring-no-properties
                  (line-beginning-position)
                  (line-end-position)))
           (context-type (vulpea-ui--detect-context-type pos line)))
      (pcase context-type
        ('meta (vulpea-ui--extract-meta pos line))
        ('header (vulpea-ui--extract-header pos line))
        ('table (vulpea-ui--extract-table pos))
        ('list (vulpea-ui--extract-list line))
        ('quote (vulpea-ui--extract-quote line))
        ('code (vulpea-ui--extract-code line))
        ('footnote (vulpea-ui--extract-footnote line))
        (_ (vulpea-ui--extract-prose pos target-id))))))

(defun vulpea-ui--detect-context-type (pos line)
  "Detect the context type at POS given LINE content."
  (cond
   ;; Meta block: - key :: value
   ((string-match-p "^[ \t]*- [^:]+[ \t]+::" line) 'meta)
   ;; Header: starts with *
   ((string-match-p "^\\*+ " line) 'header)
   ;; Table: starts with |
   ((string-match-p "^[ \t]*|" line) 'table)
   ;; Quote block: check if inside #+BEGIN_QUOTE
   ((vulpea-ui--inside-block-p pos "QUOTE") 'quote)
   ;; Code/src block
   ((or (vulpea-ui--inside-block-p pos "SRC")
        (vulpea-ui--inside-block-p pos "EXAMPLE"))
    'code)
   ;; Footnote: [fn:...]
   ((string-match-p "^\\[fn:" line) 'footnote)
   ;; List item (non-meta): - item or + item or 1. item
   ((string-match-p "^[ \t]*[-+*] [^:]" line) 'list)
   ((string-match-p "^[ \t]*[0-9]+[.)] " line) 'list)
   ;; Default: prose
   (t 'prose)))

(defun vulpea-ui--inside-block-p (pos block-type)
  "Return non-nil if POS is inside a block of BLOCK-TYPE."
  (save-excursion
    (goto-char pos)
    (let ((case-fold-search t)
          (begin-re (format "^[ \t]*#\\+BEGIN_%s" block-type))
          (end-re (format "^[ \t]*#\\+END_%s" block-type)))
      (and (re-search-backward begin-re nil t)
           (progn
             (re-search-forward end-re nil t)
             (> (point) pos))))))

(defun vulpea-ui--extract-meta (_pos line)
  "Extract meta block info from LINE."
  (when (string-match "^[ \t]*- \\([^:]+\\)[ \t]+:: *\\(.*\\)$" line)
    (let ((key (string-trim (match-string 1 line)))
          (value (vulpea-ui--clean-org-links (match-string 2 line))))
      (list :type 'meta :key key :value value))))

(defun vulpea-ui--extract-header (pos line)
  "Extract header info for a link at POS inside heading LINE.
The preview text is an excerpt of the heading's body (see
`vulpea-ui-backlinks-header-body-chars'), falling back to the heading
title when the body is empty or excerpts are disabled."
  (when (string-match "^\\*+ \\(.*\\)$" line)
    ;; Read the title before the excerpt search clobbers match data.
    (let ((title (vulpea-ui--clean-org-links (match-string 1 line))))
      (list :type 'header
            :text (or (when vulpea-ui-backlinks-header-body-chars
                        (vulpea-ui--heading-body-excerpt
                         pos vulpea-ui-backlinks-header-body-chars))
                      title)))))

(defun vulpea-ui--heading-body-excerpt (pos chars)
  "Return up to CHARS characters of body text of the heading at POS.
The body is the text between the heading's metadata (planning line,
property and other drawers) and its first child heading or the next
heading, whichever comes first, collapsed to a single line.  Returns
nil when there is no body text."
  (save-excursion
    (goto-char pos)
    (when (org-at-heading-p)
      (org-end-of-meta-data t)
      (let* ((start (point))
             ;; Metadata skipping stops on the next heading line when
             ;; the section has no body; that heading is not body text.
             (end (if (org-at-heading-p)
                      start
                    (save-excursion
                      (or (outline-next-heading) (point-max)))))
             (raw (buffer-substring-no-properties start (max start end)))
             (text (string-trim
                    (replace-regexp-in-string
                     "[ \t\n]+" " "
                     (or (vulpea-ui--clean-org-links raw) "")))))
        (cond
         ((string-empty-p text) nil)
         ((> (length text) chars)
          (concat (string-trim (substring text 0 chars)) "..."))
         (t text))))))

(defun vulpea-ui--extract-table (pos)
  "Extract table cell info around POS."
  (save-excursion
    (goto-char pos)
    (let ((line (buffer-substring-no-properties
                 (line-beginning-position)
                 (line-end-position))))
      ;; Find which cell contains the link
      (let ((cells (split-string line "|" t "[ \t]*")))
        (list :type 'table
              :text (vulpea-ui--clean-org-links
                     (string-join cells " | ")))))))

(defun vulpea-ui--extract-list (line)
  "Extract list item info from LINE."
  (let ((text (replace-regexp-in-string
               "^[ \t]*[-+*] \\|^[ \t]*[0-9]+[.)] "
               ""
               line)))
    (list :type 'list
          :text (vulpea-ui--clean-org-links (string-trim text)))))

(defun vulpea-ui--extract-quote (line)
  "Extract quote info from LINE."
  (list :type 'quote
        :text (vulpea-ui--clean-org-links (string-trim line))))

(defun vulpea-ui--extract-code (line)
  "Extract code/example info from LINE."
  (list :type 'code
        :text (string-trim line)))

(defun vulpea-ui--extract-footnote (line)
  "Extract footnote info from LINE."
  (let ((text (replace-regexp-in-string "^\\[fn:[^]]*\\] *" "" line)))
    (list :type 'footnote
          :text (vulpea-ui--clean-org-links (string-trim text)))))

(defun vulpea-ui--extract-prose (pos target-id)
  "Extract prose context around POS for link to TARGET-ID."
  (save-excursion
    (goto-char pos)
    ;; Find the paragraph boundaries
    (let* ((para-start (save-excursion
                         (backward-paragraph)
                         (skip-chars-forward " \t\n")
                         (point)))
           (para-end (save-excursion
                       (forward-paragraph)
                       (point)))
           (para-text (buffer-substring-no-properties para-start para-end))
           ;; Find the link position within paragraph
           (link-re (format "\\[\\[id:%s\\]\\(?:\\[[^]]*\\]\\)?\\]" target-id))
           (link-start (when (string-match link-re para-text)
                         (match-beginning 0)))
           (link-end (when link-start (match-end 0))))
      (if link-start
          ;; Extract context around the link (including the link itself)
          (let* ((context-start (max 0 (- link-start vulpea-ui-backlinks-prose-chars-before)))
                 (context-end (min (length para-text)
                                   (+ link-end vulpea-ui-backlinks-prose-chars-after)))
                 (context-text (substring para-text context-start context-end))
                 ;; Clean links and add ellipsis
                 (clean-text (vulpea-ui--clean-org-links context-text))
                 (ellipsis-before (if (> context-start 0) "..." ""))
                 (ellipsis-after (if (< context-end (length para-text)) "..." "")))
            (list :type 'prose
                  :text (format "%s%s%s"
                                ellipsis-before
                                (string-trim clean-text)
                                ellipsis-after)))
        ;; Fallback: just get the line
        (list :type 'prose
              :text (vulpea-ui--clean-org-links
                     (string-trim
                      (buffer-substring-no-properties
                       (line-beginning-position)
                       (line-end-position)))))))))

(defun vulpea-ui--clean-org-links (text)
  "Clean org link syntax from TEXT.
This is an internal wrapper around `vulpea-ui-clean-org-markup'."
  (vulpea-ui-clean-org-markup text))

(defun vulpea-ui--render-backlink-group (group)
  "Render a backlink GROUP with file note and mentions."
  (let* ((file-note (plist-get group :file-note))
         (mentions (plist-get group :mentions))
         (path (plist-get group :path))
         ;; Group mentions by heading path
         (grouped (vulpea-ui--group-mentions-by-heading mentions)))
    (vui-vstack
     :spacing 0
     ;; File-level note link
     (if file-note
         (vui-component 'vulpea-ui-note-link :note file-note)
       (vui-muted (file-name-nondirectory path)))
     ;; Mentions grouped by heading
     (when grouped
       (vui-vstack
        :spacing 1
        :indent 2
        (seq-map (lambda (hg) (vulpea-ui--render-heading-group hg path))
                 grouped))))))

(defun vulpea-ui--group-mentions-by-heading (mentions)
  "Group MENTIONS by their heading path.
Returns list of (:heading-path :depth :mentions) plists."
  (let ((groups (make-hash-table :test 'equal))
        (order nil))
    (dolist (m mentions)
      (let* ((heading-path (plist-get m :heading-path))
             (key (or heading-path 'file-level)))
        (unless (gethash key groups)
          (push key order))
        (push m (gethash key groups))))
    ;; Build result in original order
    (seq-map (lambda (key)
               (list :heading-path (if (eq key 'file-level) nil key)
                     :depth (if (eq key 'file-level) 0 (length key))
                     :mentions (nreverse (gethash key groups))))
             (nreverse order))))

(defun vulpea-ui--render-heading-group (hg path)
  "Render a heading group HG from file at PATH."
  (let* ((heading-path (plist-get hg :heading-path))
         (depth (plist-get hg :depth))
         (mentions (plist-get hg :mentions))
         ;; Extra indent for nested headings (2 per level after first)
         (heading-indent (if (> depth 1) (* (1- depth) 2) 0))
         ;; Only show the last heading in the path (cleaned of org links)
         (display-heading (when heading-path
                            (vulpea-ui--clean-org-links (car (last heading-path))))))
    (vui-vstack
     :spacing 0
     :indent heading-indent
     ;; Heading text (if any) - bold, not clickable
     (when display-heading
       (vui-text display-heading :face 'vulpea-ui-backlink-heading-face))
     ;; Mentions under this heading
     (vui-vstack
      :spacing 0
      :indent (if display-heading 2 0)
      (seq-map (lambda (m) (vulpea-ui--render-backlink-mention m path))
               mentions)))))

(defun vulpea-ui--render-backlink-mention (mention path)
  "Render a single backlink MENTION from file at PATH.
Renders the preview as a clickable button to jump to the mention.
A mention that targets a heading-level ID of the current note carries
a :target-title, rendered as a muted → suffix after the preview."
  (let* ((preview (plist-get mention :preview))
         (pos (plist-get mention :pos))
         (target-title (plist-get mention :target-title)))
    (when preview
      (vulpea-ui--render-preview-button preview path pos target-title))))

(defun vulpea-ui--render-preview-button (preview path pos &optional target-title)
  "Render PREVIEW as a clickable button to jump to PATH at POS.
When TARGET-TITLE is non-nil, append a muted → TARGET-TITLE suffix
indicating which heading of the current note the mention targets."
  (let ((type (plist-get preview :type))
        (on-click (lambda () (vulpea-ui--jump-to-file-position path pos))))
    (let* ((indicator (pcase type
                        ('meta "⊢")
                        ('header "§")
                        ('table "▤")
                        ('list "·")
                        ('quote ">")
                        ('code "λ")
                        ('footnote "†")
                        (_ nil)))
           (text (pcase type
                   ('meta (concat (plist-get preview :key) ": "
                                  (or (plist-get preview :value) "")))
                   (_ (or (plist-get preview :text) ""))))
           (button (vui-button text
                     :face 'vulpea-ui-backlink-preview-face
                     :no-decoration t
                     :on-click on-click
                     :help-echo nil))
           (suffix (when target-title
                     (vui-text (concat "→ " (vulpea-ui--clean-org-links
                                             target-title))
                               :face 'vulpea-ui-backlink-target-face))))
      (if (or indicator suffix)
          (apply #'vui-hstack
                 :spacing 1
                 (delq nil
                       (list
                        (when indicator
                          (vui-text indicator
                                    :face 'vulpea-ui-backlink-context-face))
                        button
                        suffix)))
        button))))

(defun vulpea-ui--jump-to-file-position (path pos)
  "Jump to position POS in file at PATH."
  (when (and path pos)
    (let ((main-win (vulpea-ui--get-main-window)))
      (when main-win
        (select-window main-win)
        (find-file path)
        (goto-char pos)
        (org-fold-show-entry)
        (recenter)))))


;;; Forward links widget

(vui-defcomponent vulpea-ui-widget-links ()
  "Widget displaying notes that the current note links to.
When the note's buffer is narrowed (and `vulpea-ui-respect-narrowing'
is enabled), only links positioned inside the restriction are shown,
and the header count carries a narrowed marker."
  :render
  (let ((note (use-vulpea-ui-note)))
    (when note
      (let* ((scope (use-vulpea-ui-scope))
             (forward-links (vui-use-memo (note scope)
                              (vulpea-ui--get-forward-links note scope))))
        (vui-component 'vulpea-ui-widget
          :title "Links"
          :count (vulpea-ui--scoped-count-display
                  (length forward-links) (length forward-links) scope)
          :children
          (lambda ()
            (if forward-links
                (vui-vstack
                 :spacing 0
                 (seq-map
                  (lambda (link-info)
                    (let ((link-note (plist-get link-info :note))
                          (count (plist-get link-info :count)))
                      (vui-hstack
                       :spacing 1
                       (vui-component 'vulpea-ui-note-link :note link-note)
                       (vui-text (format "(%d)" count)
                         :face 'vulpea-ui-widget-count-face))))
                  forward-links))
              (vui-muted "No links"))))))))

(defun vulpea-ui--get-forward-links (note &optional scope)
  "Get all notes linked from NOTE's file with counts.
Collects links from all headings in the file, not just the current
note.  A non-nil SCOPE (a narrowing scope plist, see
`vulpea-ui-narrowing-scope') keeps only links whose position falls
inside the restriction, so a narrowed buffer shows only what the
accessible portion links to.  Positions come from the database, so
unsaved edits can shift them until the next sync.
Returns a list of plists with :note and :count, sorted by title."
  (when note
    (let* ((path (vulpea-note-path note))
           ;; Get all notes in this file (file-level and all headings)
           (file-notes (vulpea-db-query-by-file-paths (list path)))
           ;; Collect all links from all notes
           (all-links (seq-mapcat #'vulpea-note-links file-notes))
           ;; Filter to note-to-note links (see `vulpea-ui-link-types')
           (id-links (seq-filter #'vulpea-ui--note-link-p all-links))
           (id-links (if scope
                         (let ((beg (plist-get scope :beg))
                               (end (plist-get scope :end)))
                           (seq-filter (lambda (link)
                                         (let ((pos (plist-get link :pos)))
                                           (and pos (>= pos beg) (< pos end))))
                                       id-links))
                       id-links))
           ;; Count occurrences of each destination ID
           (id-counts (make-hash-table :test 'equal)))
      (dolist (link id-links)
        (let ((dest (plist-get link :dest)))
          (puthash dest (1+ (gethash dest id-counts 0)) id-counts)))
      ;; Fetch notes and build result with counts
      (let* ((ids (hash-table-keys id-counts))
             (notes (when ids (vulpea-db-query-by-ids ids)))
             (result (seq-map (lambda (n)
                                (list :note n
                                      :count (gethash (vulpea-note-id n) id-counts)))
                              notes)))
        ;; Sort by title
        (seq-sort (lambda (a b)
                    (string< (or (vulpea-note-title (plist-get a :note)) "")
                             (or (vulpea-note-title (plist-get b :note)) "")))
                  result)))))


;;; Unlinked mentions widget

(defconst vulpea-ui--unlinked-mentions-title "Unlinked Mentions"
  "Title of the unlinked mentions widget.
`vulpea-ui-widget' keys its collapsible by title, so this string is
also the cursor anchor that `vulpea-ui--ignore-mentions-action' jumps
to, and `vulpea-ui--unignore-mentions-action' when it removes the last
ignored note; sharing one constant keeps them from drifting apart.")

(vui-defcomponent vulpea-ui-widget-unlinked-mentions ()
  "Widget displaying notes that mention the current note without linking.

An unlinked mention is a place where another note writes this note's
title or one of its aliases as plain text, with no `id:' link pointing
back.  The search is delegated to `vulpea-note-unlinked-mentions-async'
\(ripgrep-backed) and runs asynchronously, so the widget shows a loading
state and fills in when the results arrive.  Results are cached until the
note changes or the sidebar is refreshed via `vulpea-ui-sidebar-refresh'.

This is the sidebar's first asynchronous widget; it relies on ripgrep
being available on `exec-path' and reports gracefully when it is not."
  :render
  (let ((note (use-vulpea-ui-note)))
    (when note
      (let* ((last-ref (vui-use-ref nil))
             (result (vui-use-async
                         (list (vulpea-note-id note)
                               vulpea-ui--refresh-generation)
                       (apply-partially
                        #'vulpea-note-unlinked-mentions-async note)))
             (status (plist-get result :status))
             (fresh (when (eq status 'ready)
                      (vulpea-ui--filter-mentions
                       (plist-get result :data)
                       vulpea-ui-unlinked-mentions-note-filter)))
             (decision (vulpea-ui--mentions-display-data
                        status (vulpea-note-id note) fresh last-ref))
             (state (car decision))
             (data (cdr decision)))
        (vui-component 'vulpea-ui-widget
          :title vulpea-ui--unlinked-mentions-title
          :count (when (eq state 'shown) (length data))
          :children
          (lambda ()
            (pcase state
              ('shown (vulpea-ui--render-unlinked-mentions-body data note))
              ('error
               (vui-muted (format "Unavailable: %s"
                                  (plist-get result :error))))
              (_ (vui-muted "Searching…")))))))))

(defun vulpea-ui--render-unlinked-mentions-body (data note)
  "Render incoming mention DATA as grouped context lines for NOTE."
  (let ((groups (vulpea-ui--group-mentions data)))
    (if groups
        (vui-vstack
         :spacing 1
         (seq-map (lambda (group)
                    (vulpea-ui--render-mention-group group note))
                  groups))
      (vui-muted "No unlinked mentions"))))

(defun vulpea-ui--filter-mentions (mentions filter)
  "Return MENTIONS whose :note satisfies FILTER.
FILTER is a predicate on a `vulpea-note'.  Mentions with a nil :note are
dropped, since they cannot be grouped or acted on."
  (seq-filter (lambda (m)
                (let ((note (plist-get m :note)))
                  (and note (funcall filter note))))
              mentions))

(defun vulpea-ui--mentions-display-data (status note-id fresh last-ref)
  "Decide which mention data to render and keep LAST-REF in sync.

STATUS is the `vui-use-async' status for NOTE-ID.  FRESH is the freshly
loaded, already-filtered data, meaningful when STATUS is `ready'.
LAST-REF is a ref (a cons, see `vui-use-ref') holding (NOTE-ID . DATA)
from the previous successful render.

Returns one of:
  (shown . DATA)  render DATA - the fresh data on `ready', or the cached
                  data for the same note while a re-scan is `pending', so
                  the list (and point) stay put instead of blanking to the
                  loading state and throwing point to the top;
  (error)         render the error state;
  (loading)       render the loading state (nothing cached for this note).

Cached data is reused only for a matching NOTE-ID, so switching notes
never briefly shows another note's mentions."
  (pcase status
    ('ready
     (setcar last-ref (cons note-id fresh))
     (cons 'shown fresh))
    ('error '(error))
    (_ (let ((prev (car last-ref)))
         (if (and prev (equal (car prev) note-id))
             (cons 'shown (cdr prev))
           '(loading))))))

(defun vulpea-ui--group-mentions (mentions)
  "Group MENTIONS by their mentioning note.

MENTIONS is the list resolved by `vulpea-note-unlinked-mentions-async':
each is a plist with :note (the mentioning `vulpea-note'), :path, :line,
and :context.

Returns a list of group plists, one per mentioning note, each with
:note, :path, and :mentions - a list of (:line :context) plists kept in
their original order.  The groups are sorted by note title, then by
path: the scan reports files in no fixed order, and the list should not
reshuffle each time it is re-scanned."
  (let ((meta (make-hash-table :test 'equal))
        (lists (make-hash-table :test 'equal))
        (order nil))
    (dolist (m mentions)
      (let* ((note (plist-get m :note))
             (id (and note (vulpea-note-id note))))
        (when id
          (unless (gethash id meta)
            (push id order)
            (puthash id (list :note note :path (plist-get m :path)) meta))
          (push (list :line (plist-get m :line)
                      :context (plist-get m :context))
                (gethash id lists)))))
    (sort (mapcar (lambda (id)
                    (let ((info (gethash id meta)))
                      (list :note (plist-get info :note)
                            :path (plist-get info :path)
                            :mentions (nreverse (gethash id lists)))))
                  order)
          (lambda (a b)
            (let ((title-a (or (vulpea-note-title (plist-get a :note)) ""))
                  (title-b (or (vulpea-note-title (plist-get b :note)) "")))
              (if (string= title-a title-b)
                  (string< (or (plist-get a :path) "")
                           (or (plist-get b :path) ""))
                (string< title-a title-b)))))))

(defun vulpea-ui--render-mention-group (group source-note)
  "Render a mention GROUP: the mentioning note link and its context lines.

For each note link, there is a \"link all\" button, which turns every
mention below into a link to SOURCE-NOTE, and an ignore button, which
adds the mentioning note id to the value of
`vulpea-mentions-per-note-ignore-property-key' in SOURCE-NOTE."
  (let ((note (plist-get group :note))
        (path (plist-get group :path))
        (mentions (plist-get group :mentions)))
    (vui-vstack
     :spacing 0
     (if note
         (let ((key (list 'link-mentions path)))
           (vui-hstack
            (vui-component 'vulpea-ui-note-link :note note)
            (vui-button "link all"
              :key key
              :face 'vulpea-ui-mention-action-face
              :on-click (lambda ()
                          (vulpea-ui--link-incoming-action
                           source-note note path mentions key))
              :help-echo "Insert id: links for every mention below")
            (vui-button "ignore"
              :face 'vulpea-ui-mention-action-face
              :on-click (lambda ()
                          (vulpea-ui--ignore-mentions-action source-note note))
              :help-echo "Ignore mentions from this note.")))
       (vui-muted (file-name-nondirectory path)))
     (vui-vstack
      :spacing 0
      :indent 2
      (seq-map (lambda (m)
                 (vulpea-ui--render-mention m path source-note note))
               mentions)))))

(defun vulpea-ui--render-mention (mention path source-note note)
  "Render a single MENTION from PATH as a context line with a link action.
The leading button turns the mention, which NOTE makes in the file at
PATH, into an =id:= link to SOURCE-NOTE; clicking the context that
follows jumps to the mention's line in the main window."
  (let* ((line (plist-get mention :line))
         (context (plist-get mention :context))
         (key (list 'link-mention path line)))
    (vui-hstack
     (vui-button "link"
       :key key
       :face 'vulpea-ui-mention-action-face
       :on-click (lambda ()
                   (vulpea-ui--link-incoming-action
                    source-note note path (list mention) key))
       :help-echo "Insert an id: link at this mention")
     (vui-button context
       :face 'vulpea-ui-mention-context-face
       :no-decoration t
       :on-click (lambda () (vulpea-ui--jump-to-file-line path line))
       :help-echo nil))))

(defun vulpea-ui--jump-to-file-line (path line)
  "Jump to LINE in the file at PATH in the main window."
  (when (and path line)
    (let ((main-win (vulpea-ui--get-main-window)))
      (when main-win
        (select-window main-win)
        (find-file path)
        (goto-char (point-min))
        (forward-line (1- line))
        (org-fold-show-entry)
        (recenter)))))

(defun vulpea-ui--ignore-mentions-action (note from-note)
  "Ignore mentions of NOTE from FROM-NOTE.
Intended as the \"ignore\" button action for an incoming-mention group."
  (when (fboundp 'vui-goto-key)
    (vui-goto-key vulpea-ui--unlinked-mentions-title))
  (vulpea-mentions-ignore-from note from-note)
  (message "vulpea-ui: ignored mentions of %s from %s"
           (vulpea-note-title note)
           (vulpea-note-title from-note)))

;;; Outgoing mentions widget

(vui-defcomponent vulpea-ui-widget-outgoing-mentions ()
  "Widget displaying notes the current note mentions but does not link to.

An outgoing unlinked mention is a place where this note writes another
note's title or alias as plain text, with no `id:' link to it - a note
you may want to link out to.  The search is delegated to
`vulpea-buffer-unlinked-mentions-async' (ripgrep-backed) and runs over
the note's live buffer, so unsaved edits are included.  Like the unlinked
mentions widget it loads asynchronously, showing a loading state until
results arrive, and caches them until the note changes or the sidebar is
refreshed via `vulpea-ui-sidebar-refresh'.

It relies on ripgrep being available on `exec-path' and reports
gracefully when it is not, or when the note's file is not visited in a
buffer."
  :render
  (let ((note (use-vulpea-ui-note)))
    (when note
      (let* ((path (vulpea-note-path note))
             (buffer (and path (find-buffer-visiting path)))
             (last-ref (vui-use-ref nil))
             (result (vui-use-async
                         (list (vulpea-note-id note)
                               vulpea-ui--refresh-generation)
                       (lambda (resolve reject)
                         (if (buffer-live-p buffer)
                             (with-current-buffer buffer
                               (vulpea-buffer-unlinked-mentions-async
                                resolve reject))
                           (funcall reject "note buffer is not open")))))
             (status (plist-get result :status))
             (fresh (when (eq status 'ready)
                      (vulpea-ui--filter-mentions
                       (plist-get result :data)
                       vulpea-ui-outgoing-mentions-note-filter)))
             (decision (vulpea-ui--mentions-display-data
                        status (vulpea-note-id note) fresh last-ref))
             (state (car decision))
             (data (cdr decision)))
        (vui-component 'vulpea-ui-widget
          :title "Outgoing Mentions"
          :count (when (eq state 'shown) (length data))
          :children
          (lambda ()
            (pcase state
              ('shown (vulpea-ui--render-outgoing-mentions-body data path))
              ('error
               (vui-muted (format "Unavailable: %s"
                                  (plist-get result :error))))
              (_ (vui-muted "Searching…")))))))))

(defun vulpea-ui--render-outgoing-mentions-body (data path)
  "Render outgoing mention DATA as grouped suggestions for PATH."
  (let ((groups (vulpea-ui--group-outgoing-mentions data)))
    (if groups
        (vui-vstack
         :spacing 1
         (seq-map (lambda (group)
                    (vulpea-ui--render-outgoing-group group path))
                  groups))
      (vui-muted "No outgoing mentions"))))

(defun vulpea-ui--group-outgoing-mentions (mentions)
  "Group outgoing MENTIONS by the candidate note they could link to.

MENTIONS is the list resolved by `vulpea-buffer-unlinked-mentions-async':
each is a plist with :note (a candidate `vulpea-note' to link to), :line,
:context, and :matched.  All matches are positions in the current note's
own file.

Returns a list of group plists, one per candidate note in first-encounter
order, each with :note and :mentions - a list of (:line :context) plists
kept in their original order.  Mentions without a candidate note are
skipped, and entries that share a note, line and context are
de-duplicated (upstream emits one entry per matched term, so a note's
title and alias hitting the same line would otherwise appear twice)."
  (let ((notes (make-hash-table :test 'equal))
        (lists (make-hash-table :test 'equal))
        (order nil))
    (dolist (m mentions)
      (let* ((note (plist-get m :note))
             (id (and note (vulpea-note-id note))))
        (when id
          (unless (gethash id notes)
            (push id order)
            (puthash id note notes))
          (push (list :line (plist-get m :line)
                      :context (plist-get m :context))
                (gethash id lists)))))
    (mapcar (lambda (id)
              (list :note (gethash id notes)
                    :mentions (delete-dups (nreverse (gethash id lists)))))
            (nreverse order))))

(defun vulpea-ui--render-outgoing-mention (mention note source-path)
  "Render one outgoing MENTION line with a link action.
The leading button converts the occurrence into an =id:= link to NOTE;
the context that follows jumps to the occurrence in SOURCE-PATH."
  (let ((line (plist-get mention :line))
        (context (plist-get mention :context)))
    (vui-hstack
     (vui-button "link"
       :face 'vulpea-ui-mention-action-face
       :on-click (lambda ()
                   (vulpea-ui--link-mention-action source-path line note))
       :help-echo "Insert an id: link at this mention")
     (vui-button context
       :face 'vulpea-ui-mention-context-face
       :no-decoration t
       :on-click (lambda () (vulpea-ui--jump-to-file-line source-path line))
       :help-echo nil))))

(defun vulpea-ui--render-outgoing-group (group source-path)
  "Render an outgoing mention GROUP.

The candidate note is shown as a link to visit it, with a \"link all\"
action that links every occurrence below.  SOURCE-PATH is the current
note's file, where each context line lives and where clicking it jumps to."
  (let ((note (plist-get group :note))
        (mentions (plist-get group :mentions)))
    (vui-vstack
     :spacing 0
     (vui-hstack
      (vui-component 'vulpea-ui-note-link :note note)
      (vui-button "link all"
        :face 'vulpea-ui-mention-action-face
        :on-click (lambda ()
                    (vulpea-ui--link-group-action source-path note mentions))
        :help-echo "Insert id: links for every occurrence below"))
     (vui-vstack
      :spacing 0
      :indent 2
      (seq-map (lambda (m)
                 (vulpea-ui--render-outgoing-mention m note source-path))
               mentions)))))


;;; Linking unlinked mentions

(defun vulpea-ui--link-mention-action (path line note)
  "Link occurrences of NOTE on LINE of the file at PATH.
Edits the note's buffer in place and reports the outcome.  Deliberately
does not refresh the sidebar: a refresh re-scans and would reset point to
the top, making it tedious to link several mentions in a row, so point is
left where it is and you press =g= when you want the list to catch up.  A
no-op (e.g. the buffer changed since the scan) is reported instead.
Intended as a mention button action."
  (let ((buffer (and path (find-buffer-visiting path))))
    (if (not (buffer-live-p buffer))
        (message "vulpea-ui: note buffer is not open")
      (let ((n (vulpea-mentions-link buffer line note)))
        (if (zerop n)
            (message "vulpea-ui: nothing to link here; press g to refresh")
          (message
           "vulpea-ui: linked %d occurrence%s of %s (press g to refresh)"
           n (if (= n 1) "" "s") (vulpea-note-title note)))))))

(defun vulpea-ui--link-group-action (path note mentions)
  "Link every MENTIONS line for NOTE in the file at PATH.
Sums the occurrences linked across all lines and reports the total.  Like
`vulpea-ui--link-mention-action' it leaves the sidebar unrefreshed so
point is preserved; press =g= to update the list.  Intended as the \"link
all\" button action for an outgoing-mention group."
  (let ((buffer (and path (find-buffer-visiting path))))
    (if (not (buffer-live-p buffer))
        (message "vulpea-ui: note buffer is not open")
      (let ((total 0))
        (dolist (m mentions)
          (cl-incf total (vulpea-mentions-link
                          buffer (plist-get m :line) note)))
        (if (zerop total)
            (message "vulpea-ui: nothing to link for %s; press g to refresh"
                     (vulpea-note-title note))
          (message
           "vulpea-ui: linked %d occurrence%s of %s (press g to refresh)"
           total (if (= total 1) "" "s") (vulpea-note-title note)))))))

(defun vulpea-ui--link-mentions-in-file (path mentions note)
  "Convert plain-text MENTIONS of NOTE in the file at PATH to links.
MENTIONS are (:line :context) plists, as an incoming mention group holds
them.

An incoming mention lives in another note's file, which is often not
open, and the scan that found it reads files from disk.  So the edit is
saved and the database synced right away: that is what makes the mention
drop out of the list on the sidebar refresh that follows.  A buffer that
already has unsaved changes is edited but left unsaved, since saving it
would also write changes that have nothing to do with the link.

The lines are line numbers in the file, so they are resolved with the
buffer widened, and a clean buffer that is behind the file is reverted
first.  Each line is linked only if it still reads as its :context (see
`vulpea-mentions-link'), and a file that is gone links nothing.

A buffer opened here stays open after an edit, which keeps the edit
undoable, and is killed again when there was nothing to link.

Return (COUNT . UNSAVED): the number of occurrences linked, and non-nil
UNSAVED when the buffer had unsaved changes and so was not saved."
  (if (not (file-exists-p path))
      (list 0)
    (let* ((visiting (find-buffer-visiting path))
           (unsaved (and visiting (buffer-modified-p visiting)))
           (buffer (or visiting (find-file-noselect path)))
           (count 0))
      (with-current-buffer buffer
        (unless (or unsaved (verify-visited-file-modtime buffer))
          (revert-buffer t t t))
        (save-restriction
          (widen)
          (dolist (mention mentions)
            (cl-incf count (vulpea-mentions-link
                            buffer (plist-get mention :line) note
                            (plist-get mention :context)))))
        (when (and (> count 0) (not unsaved))
          (save-buffer)))
      (cond
       ((and (> count 0) (not unsaved))
        (vulpea-db-update-file path))
       ((and (zerop count) (not visiting))
        (kill-buffer buffer)))
      (cons count unsaved))))

(defun vulpea-ui--link-incoming-action (note from-note path mentions key)
  "Link MENTIONS of NOTE in the file of FROM-NOTE at PATH.
KEY is the key of the pressed button, and point is moved onto it first.
A saved edit is followed by a sidebar refresh that drops the linked
lines, and with point on a button vui lands on the nearest row still
there instead of the top of the sidebar.  Intended as the \"link\" and
\"link all\" button action for an incoming mention."
  (when (fboundp 'vui-goto-key)
    (vui-goto-key key))
  (let* ((result (vulpea-ui--link-mentions-in-file path mentions note))
         (count (car result))
         (unsaved (cdr result))
         (from (if from-note
                   (vulpea-note-title from-note)
                 (file-name-nondirectory path)))
         (what (if (zerop count)
                   (format "nothing to link in %s" from)
                 (format "linked %d mention%s of %s in %s"
                         count (if (= count 1) "" "s")
                         (vulpea-note-title note) from))))
    (cond
     (unsaved
      (message "vulpea-ui: %s, which has unsaved changes; %s"
               what "save it to update the list"))
     ((zerop count)
      (message "vulpea-ui: %s: %s"
               what "the line changed or the mention is not plain text"))
     (t (message "vulpea-ui: %s" what)))))

;;; Ignored notes widget

(defconst vulpea-ui--ignored-notes-title "Ignored Notes"
  "Title of the ignored notes widget.

`vulpea-ui-widget' keys its collapsible by title, so this string is also
the cursor anchor that `vulpea-ui--unignore-mentions-action' jumps to;
sharing one constant keeps the two from drifting apart.")

(vui-defcomponent vulpea-ui-widget-ignored-notes ()
  "Widget displaying notes whose mentions to this note are ignored.
The widget is absent when the note ignores nothing."
  :render
  (when-let* ((note (use-vulpea-ui-note)))
    (let ((ignored-notes (vui-use-memo (note)
                           (sort (vulpea-mentions-ignored-notes note)
                                 (lambda (a b)
                                   (string< (or (vulpea-note-title a) "")
                                            (or (vulpea-note-title b) "")))))))
      (when ignored-notes
        (vui-component 'vulpea-ui-widget
          :title vulpea-ui--ignored-notes-title
          :count (length ignored-notes)
          :children
          (lambda ()
            (vui-vstack
             :spacing 0
             (seq-map (lambda (ignored-note)
                        (vui-hstack
                         (vui-component 'vulpea-ui-note-link :note ignored-note)
                         (vui-button "unignore"
                           :face 'vulpea-ui-mention-action-face
                           :on-click (lambda ()
                                       (vulpea-ui--unignore-mentions-action
                                        note ignored-note
                                        (null (cdr ignored-notes))))
                           :help-echo "Unignore mentions from this note.")))
                      ignored-notes))))))))

(defun vulpea-ui--unignore-mentions-action (note from-note &optional last)
  "Unignore mentions of NOTE from FROM-NOTE.

Intended as the \"unignore\" button action for an ignored note.  Point
moves to the ignored notes widget head, which outlives the row through
the refresh that follows.  When FROM-NOTE is the LAST ignored note, the
widget goes away with it, so point moves to the unlinked mentions
widget head instead, where FROM-NOTE shows up again."
  (when (fboundp 'vui-goto-key)
    (vui-goto-key (if last
                      vulpea-ui--unlinked-mentions-title
                    vulpea-ui--ignored-notes-title)))
  (vulpea-mentions-unignore-from note from-note)
  (message "vulpea-ui: unignored mentions of %s from %s"
           (vulpea-note-title note)
           (vulpea-note-title from-note)))

;;; Root component

(vui-defcomponent vulpea-ui-sidebar-content ()
  "Content component for the sidebar (uses context).
Each widget renders inside a provider of its registry entry, which
`vulpea-ui-widget' reads for per-widget settings such as :collapsed."
  :render
  (let ((note (use-vulpea-ui-note)))
    (if note
        (let ((widgets (vulpea-ui--get-widgets-for-note note)))
          (vui-vstack
           :spacing 1
           (seq-map (lambda (widget)
                      (let ((component (plist-get widget :component)))
                        (vulpea-ui--widget-entry-provider widget
                          (vui-component component :key component))))
                    widgets)))
      (vui-muted "No vulpea note selected"))))

(vui-defcomponent vulpea-ui-sidebar-root (note)
  "Root component for the sidebar with NOTE and narrowing scope context.
The narrowing scope is computed here, once per render pass, and shared
with every widget through the `vulpea-ui-scope' context."
  :render
  (vulpea-ui-note-provider note
    (vulpea-ui-scope-provider (vulpea-ui-narrowing-scope note)
      (vui-component 'vulpea-ui-sidebar-content))))


;;; Rendering

(defun vulpea-ui--render-sidebar (note &optional frame)
  "Render the sidebar with NOTE as context in FRAME.
Does nothing when FRAME has no live sidebar window.  Mounting calls
`switch-to-buffer', so rendering without a side window would take over
whatever window is selected; bailing out keeps the sidebar from
clobbering an unrelated buffer."
  (let* ((vulpea-ui--rendering t)  ; Prevent re-entry
         (frame (or frame (selected-frame)))
         (sidebar-win (vulpea-ui--get-sidebar-window frame)))
    (when (window-live-p sidebar-win)
      (let* ((buf-name (vulpea-ui--sidebar-buffer-name frame))
             (buf (get-buffer-create buf-name))
             (original-window (selected-window))
             (existing-instance (gethash frame vulpea-ui--sidebar-instances)))
        ;; Select sidebar window before mount (vui-mount calls switch-to-buffer)
        (select-window sidebar-win t)
        (with-current-buffer buf
          (if (and existing-instance
                   (vui-instance-buffer existing-instance)
                   (buffer-live-p (vui-instance-buffer existing-instance)))
              ;; Reuse existing instance - update props, preserve memos
              (vui-update-props existing-instance (list :note note))
            ;; Mount fresh - first render or instance was lost
            (let ((new-instance
                   (vui-mount
                    (vui-component 'vulpea-ui-sidebar-root :note note)
                    buf-name)))
              (puthash frame new-instance vulpea-ui--sidebar-instances)))
          ;; Set current note AFTER render (vui-mount kills local variables)
          (setq vulpea-ui--current-note note)
          (goto-char (point-min)))
        ;; Restore original window
        (when (window-live-p original-window)
          (select-window original-window t))))))


;;; Commands

(defun vulpea-ui--buffer-main-window (buffer)
  "Return the first main window showing BUFFER, or nil.
All visible frames are considered."
  (seq-find #'vulpea-ui--main-window-p
            (get-buffer-window-list buffer nil 'visible)))

(defun vulpea-ui--open-sidebar-in-frame (frame)
  "Open or show the sidebar in FRAME and render the current context."
  (with-selected-frame frame
    (let* ((buf-name (vulpea-ui--sidebar-buffer-name frame))
           (buf (get-buffer-create buf-name)))
      ;; Set up the buffer
      (with-current-buffer buf
        (unless (derived-mode-p 'vulpea-ui-sidebar-mode)
          (vulpea-ui-sidebar-mode)))
      ;; Create window if not visible
      (unless (vulpea-ui--sidebar-visible-p frame)
        (vulpea-ui--create-sidebar-window buf))
      ;; Set up hooks
      (vulpea-ui--setup-hooks)
      ;; Initial render with current note
      (let* ((main-win (vulpea-ui--get-main-window frame))
             (main-buf (when main-win (window-buffer main-win)))
             (note (vulpea-ui--get-note-from-buffer main-buf)))
        (vulpea-ui--render-sidebar note frame)))))

(defun vulpea-ui--open-on-display (window)
  "Open the sidebar for a parked buffer newly shown in WINDOW.
Added buffer-locally to `window-buffer-change-functions' by
`vulpea-ui-sidebar-open' when called from a buffer that no main
window displays; redisplay then calls it with each window newly
showing the buffer.  A side or minibuffer window (a preview) keeps
the open parked; a main window unparks it and performs it, in that
window's frame, once the command loop runs the timer.  Because the
hook is buffer-local, a parked buffer costs nothing while it stays
hidden, and the deferral simply dies with the buffer.

The open itself is not done here: creating the side window resizes
the frame's main windows, and a resize made inside the window change
functions is invisible to every other hook on them (see
`vulpea-ui--on-buffer-change')."
  (when (vulpea-ui--main-window-p window)
    (with-current-buffer (window-buffer window)
      (remove-hook 'window-buffer-change-functions
                   #'vulpea-ui--open-on-display t))
    (run-with-timer 0 nil #'vulpea-ui--open-deferred (window-frame window))))

(defun vulpea-ui--open-deferred (frame)
  "Timer function for `vulpea-ui--open-on-display': open the sidebar in FRAME.
When FRAME has grown a sidebar in the meantime, the tracking machinery
\(`vulpea-ui--on-buffer-change') picks the note up from the same
redisplay; opening again would render twice."
  (when (and (frame-live-p frame)
             (not vulpea-ui--rendering)
             (not (vulpea-ui--get-sidebar-buffer frame)))
    (vulpea-ui--open-sidebar-in-frame frame)))

;;;###autoload
(defun vulpea-ui-sidebar-open (&optional force)
  "Open or show the vulpea-ui sidebar.

Safe to put on `org-mode-hook'.  When called from a buffer that no
main window displays - as mode hooks are during `find-file-noselect',
including preview machinery like dired-preview (vulpea-ui#63) - the
open is deferred until the buffer is actually shown in a main window,
and never happens for buffers that only appear in side windows or are
killed unseen.  Hook calls from internal buffers or the minibuffer
are dropped entirely.

The sidebar opens in the frame whose main window shows the buffer;
interactive calls, and calls with FORCE non-nil, open immediately in
the selected frame regardless of what the current buffer is.  No
call opens anything during a render: a parse buffer entering
`org-mode' runs this very hook again, and that re-entry must be
inert."
  (interactive (list :interactive))
  (cond
   ;; Mid-render re-entry: never open, not even forced.
   (vulpea-ui--rendering nil)
   ;; An explicit command opens in the selected frame, no questions
   ;; asked; likewise a call from the sidebar's own buffer.
   ((or force (derived-mode-p 'vulpea-ui-sidebar-mode))
    (vulpea-ui--open-sidebar-in-frame (selected-frame)))
   ;; Hook calls from internal buffers or the minibuffer never
   ;; warrant a sidebar, now or later.
   ((or (minibufferp) (string-prefix-p " " (buffer-name)))
    nil)
   ;; A buffer some main window shows: open in that window's frame.
   ((let ((win (vulpea-ui--buffer-main-window (current-buffer))))
      (when win
        (vulpea-ui--open-sidebar-in-frame (window-frame win))
        t)))
   ;; Not displayed yet: park the open in the buffer; it fires when
   ;; (and if) redisplay puts the buffer in a main window.
   (t
    (add-hook 'window-buffer-change-functions
              #'vulpea-ui--open-on-display nil t))))

;;;###autoload
(defun vulpea-ui-sidebar-close ()
  "Close the vulpea-ui sidebar in the current frame."
  (interactive)
  (let* ((frame (selected-frame))
         (buf (vulpea-ui--get-sidebar-buffer frame)))
    (vulpea-ui--hide-sidebar-window frame)
    (when buf
      (kill-buffer buf))
    ;; Clean up state.  Parked opens in undisplayed buffers are left
    ;; alone deliberately: with the `org-mode-hook' recipe any newly
    ;; visited note reopens the sidebar anyway, so a parked buffer
    ;; behaves exactly like a future visit.
    (remhash frame vulpea-ui--sidebar-instances)
    (remhash frame vulpea-ui--sidebar-auto-hidden)
    ;; Teardown hooks if no more sidebars
    (when (hash-table-empty-p vulpea-ui--sidebar-instances)
      (vulpea-ui--teardown-hooks))))

;;;###autoload
(defun vulpea-ui-sidebar-toggle ()
  "Toggle the vulpea-ui sidebar visibility in the current frame."
  (interactive)
  (if (vulpea-ui--sidebar-visible-p)
      (vulpea-ui-sidebar-close)
    ;; An explicit toggle must open no matter which window is
    ;; selected; the display gate is for hook calls only.
    (vulpea-ui-sidebar-open :force)))

;;;###autoload
(defun vulpea-ui-sidebar-refresh ()
  "Force refresh the sidebar, invalidating all caches."
  (interactive)
  (let* ((frame (selected-frame))
         (main-win (vulpea-ui--get-main-window frame))
         (main-buf (when main-win (window-buffer main-win)))
         (note (vulpea-ui--get-note-from-buffer main-buf))
         (instance (gethash frame vulpea-ui--sidebar-instances)))
    (when (and note instance
               (vui-instance-buffer instance)
               (buffer-live-p (vui-instance-buffer instance)))
      (with-current-buffer (vui-instance-buffer instance)
        (setq vulpea-ui--current-note note)
        (cl-incf vulpea-ui--refresh-generation))
      (vui-update instance (list :note note)))))


;;; Backlink count overlays

;; The idea comes from `org-roam-count-overlay-mode' by agzam:
;; https://github.com/agzam/.doom.d/blob/0553149b3a290dfd2382d8da4a5ce4c09824e5e6/modules/custom/org/autoload/org-roam-helpers.el#L151

(defconst vulpea-ui--superscript-digits
  ["⁰" "¹" "²" "³" "⁴" "⁵" "⁶" "⁷" "⁸" "⁹"]
  "Unicode superscript digits, indexed by the digit they render.")

(defun vulpea-ui-backlink-count-superscript (count)
  "Render COUNT, a non-negative integer, as Unicode superscript digits."
  (mapconcat (lambda (char)
               (aref vulpea-ui--superscript-digits (- char ?0)))
             (number-to-string count) ""))

(defcustom vulpea-ui-backlink-count-format
  #'vulpea-ui-backlink-count-superscript
  "Function rendering a backlink count for display in a note buffer.
Called with the count, a positive integer, and returns the string to
show right after the node title, or nil to leave that node
unannotated.  The result is displayed in
`vulpea-ui-backlink-count-face'; faces the function applies itself
take precedence."
  :type 'function
  :group 'vulpea-ui)

(defcustom vulpea-ui-backlink-count-targets '(notes links)
  "What `vulpea-ui-backlink-count-mode' annotates with a count.
A list of symbols.  `notes' annotates the notes of the buffer itself,
after the `#+title:' value and after each ID-carrying heading, with
the number of links pointing at them.  `links' annotates every note
link with the count of the note it points at, so a mention shows how
connected the thing mentioned is."
  :type '(set (const :tag "Notes in this buffer" notes)
              (const :tag "Links to other notes" links))
  :group 'vulpea-ui)

(defface vulpea-ui-backlink-count-face
  '((t :inherit shadow))
  "Face for backlink counts shown in a note buffer."
  :group 'vulpea-ui)

(defvar vulpea-ui--backlink-count-cache nil
  "Cached backlink counts as a cons of link types and a count table.
Nil when nothing is cached.  Dropped whenever the database changes,
and rebuilt when `vulpea-ui-link-types' no longer matches the types
the table was built with.")

(defvar vulpea-ui--backlink-count-refresh-pending nil
  "Non-nil when a database change still owes the counts a redraw.")

(defun vulpea-ui--backlink-counts ()
  "Return the note ID -> backlink count table, reading the cache first.
The counts cover `vulpea-ui-link-types'.  The whole table comes from a
single query, which is what makes annotating a buffer full of nodes
cheap.  On a vulpea without `vulpea-db-query-backlink-counts' the
table is empty, so no counts are shown."
  (let ((types (vulpea-ui--link-types-query-arg)))
    (unless (equal (car-safe vulpea-ui--backlink-count-cache) types)
      (setq vulpea-ui--backlink-count-cache nil))
    (unless vulpea-ui--backlink-count-cache
      (setq vulpea-ui--backlink-count-cache
            (cons types
                  (if (fboundp 'vulpea-db-query-backlink-counts)
                      (vulpea-db-query-backlink-counts types)
                    (make-hash-table :test 'equal)))))
    (cdr vulpea-ui--backlink-count-cache)))

(defun vulpea-ui--backlink-count-title-anchor (limit)
  "Return the position after the `#+title:' value before LIMIT, or nil.
Trailing whitespace stays out, so the count sits right after the last
character of the title."
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search t))
      (when (re-search-forward "^[ \t]*#\\+title:[ \t]*\\(.*?\\)[ \t]*$"
                               limit t)
        (match-end 1)))))

(defun vulpea-ui--backlink-count-heading-anchor ()
  "Return the position after the title of the heading at point, or nil.
Tags stay to the right of the count, and so do the keyword and
priority to its left."
  (when (org-match-line org-complex-heading-regexp)
    (or (match-end 4)
        (match-beginning 5)
        (line-end-position))))

(defun vulpea-ui--backlink-count-note-anchors ()
  "Return where a backlink count attaches for each node in this buffer.
The result is a list of (POSITION . ID) conses in document order: the
file-level node, when the file carries both an ID and a `#+title:',
followed by every heading carrying an ID.  The whole file is walked,
so narrowing hides no counts."
  (when (derived-mode-p 'org-mode)
    (save-excursion
      (save-restriction
        (widen)
        (let ((anchors nil)
              (first-heading (save-excursion
                               (goto-char (point-min))
                               (if (outline-next-heading)
                                   (point)
                                 (point-max)))))
          ;; File-level node.  A file opening on a heading has none:
          ;; reading an ID at `point-min' would pick up the heading's.
          (goto-char (point-min))
          (unless (org-at-heading-p)
            (when-let* ((id (org-entry-get nil "ID"))
                        (pos (vulpea-ui--backlink-count-title-anchor
                              first-heading)))
              (push (cons pos id) anchors)))
          ;; Heading-level nodes.  A file can open on a heading, so
          ;; the walk starts at point-min rather than at the next
          ;; heading below it.
          (goto-char (point-min))
          (unless (org-at-heading-p)
            (outline-next-heading))
          (while (and (not (eobp)) (org-at-heading-p))
            (when-let* ((id (org-entry-get nil "ID"))
                        (pos (vulpea-ui--backlink-count-heading-anchor)))
              (push (cons pos id) anchors))
            (outline-next-heading))
          (nreverse anchors))))))

(defun vulpea-ui--backlink-count-link-anchors ()
  "Return where a backlink count attaches for each link in this buffer.
The result is a list of (POSITION . ID) conses in document order, one
per link of a type in `vulpea-ui-link-types', anchored right after the
link so the count follows its description.  A note mentioned twice is
annotated twice, and the whole file is walked, so narrowing hides no
counts."
  (when (derived-mode-p 'org-mode)
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (let ((anchors nil))
          (while (re-search-forward org-link-bracket-re nil t)
            (let* ((link (match-string-no-properties 1))
                   (colon (string-search ":" link)))
              (when (and colon
                         (member (substring link 0 colon)
                                 vulpea-ui-link-types))
                (push (cons (match-end 0) (substring link (1+ colon)))
                      anchors))))
          (nreverse anchors))))))

(defun vulpea-ui--backlink-count-anchors ()
  "Return every backlink count anchor of this buffer, in document order.
What is collected follows `vulpea-ui-backlink-count-targets'."
  (sort (append (when (memq 'notes vulpea-ui-backlink-count-targets)
                  (vulpea-ui--backlink-count-note-anchors))
                (when (memq 'links vulpea-ui-backlink-count-targets)
                  (vulpea-ui--backlink-count-link-anchors)))
        #'car-less-than-car))

(defun vulpea-ui--backlink-count-remove-overlays ()
  "Delete every backlink count overlay in the current buffer."
  (save-restriction
    (widen)
    (dolist (ov (overlays-in (point-min) (point-max)))
      (when (overlay-get ov 'vulpea-ui-backlink-count)
        (delete-overlay ov)))))

(defun vulpea-ui--backlink-count-make-overlay (pos count)
  "Show COUNT at POS and return the overlay, or nil when nothing is drawn.
`vulpea-ui-backlink-count-format' may render COUNT as nil or an empty
string to leave the node unannotated.  The overlay is empty and its
front advances, so text typed at the end of the title lands before the
count rather than inside it."
  (when-let* ((label (funcall vulpea-ui-backlink-count-format count))
              ((not (string-empty-p label))))
    (let ((label (copy-sequence label))
          (ov (make-overlay pos pos nil t nil)))
      (add-face-text-property 0 (length label)
                              'vulpea-ui-backlink-count-face t label)
      (overlay-put ov 'vulpea-ui-backlink-count count)
      (overlay-put ov 'priority 1)
      (overlay-put ov 'after-string label)
      ov)))

(defun vulpea-ui--backlink-count-apply (counts)
  "Rebuild the backlink count overlays of this buffer from COUNTS.
COUNTS is a note ID -> count table.  Nodes nothing links to, and nodes
missing from the table, are left unannotated."
  (vulpea-ui--backlink-count-remove-overlays)
  (pcase-dolist (`(,pos . ,id) (vulpea-ui--backlink-count-anchors))
    (let ((count (gethash id counts 0)))
      (when (> count 0)
        (vulpea-ui--backlink-count-make-overlay pos count)))))

(defun vulpea-ui--backlink-count-buffers ()
  "Return the live buffers with `vulpea-ui-backlink-count-mode' on."
  (seq-filter (lambda (buffer)
                (buffer-local-value 'vulpea-ui-backlink-count-mode buffer))
              (buffer-list)))

(defun vulpea-ui--backlink-count-refresh-buffers ()
  "Redraw the counts of every buffer showing them, from one count table.
Nothing is queried while no buffer shows counts."
  (when-let* ((buffers (vulpea-ui--backlink-count-buffers))
              (counts (vulpea-ui--backlink-counts)))
    (dolist (buffer buffers)
      (with-current-buffer buffer
        (vulpea-ui--backlink-count-apply counts)))))

;;;###autoload
(defun vulpea-ui-backlink-count-refresh ()
  "Re-read the backlink counts from the database and redraw them.
An escape hatch: the counts follow database changes on their own."
  (interactive)
  (setq vulpea-ui--backlink-count-cache nil)
  (vulpea-ui--backlink-count-refresh-buffers))

(defun vulpea-ui--backlink-count-flush ()
  "Redraw the counts for a pending database change, unless deferred.
While the extraction worker is busy the redraw stays pending, so a
bulk sync coalesces into a single redraw when the burst drains."
  (when (and vulpea-ui--backlink-count-refresh-pending
             (or (not (fboundp 'vulpea-db-worker-busy-p))
                 (not (vulpea-db-worker-busy-p))))
    (setq vulpea-ui--backlink-count-refresh-pending nil)
    (vulpea-ui-backlink-count-refresh)))

(defun vulpea-ui--backlink-count-on-db-updated (_path _count)
  "Redraw the counts after database content changed.
PATH is ignored: a link written anywhere changes the count of the note
it points at, whichever file that note lives in."
  (setq vulpea-ui--backlink-count-refresh-pending t)
  (vulpea-ui--backlink-count-flush))

(defun vulpea-ui--backlink-count-on-worker-done (_path status _count)
  "Flush a deferred count redraw when the extraction worker drains.
On a vulpea with `vulpea-db-updated-functions' this is a lifecycle
signal only.  Without it, replies with STATUS `applied' or `missing'
are themselves the database change signal."
  (unless (boundp 'vulpea-db-updated-functions)
    (when (memq status '(applied missing))
      (setq vulpea-ui--backlink-count-refresh-pending t)))
  (vulpea-ui--backlink-count-flush))

(defun vulpea-ui--backlink-count-on-save ()
  "Redraw the counts after a save.
Only installed on a vulpea without `vulpea-db-updated-functions': it
fires before the database catches up with the save, so the counts can
lag one save behind."
  (vulpea-ui-backlink-count-refresh))

(defun vulpea-ui--backlink-count-setup-hooks ()
  "Install the hooks keeping the counts in sync with the database."
  (if (boundp 'vulpea-db-updated-functions)
      ;; What links to a note is decided by other files, so the
      ;; database - not a save of this buffer - is the signal.
      (add-hook 'vulpea-db-updated-functions
                #'vulpea-ui--backlink-count-on-db-updated)
    (add-hook 'after-save-hook #'vulpea-ui--backlink-count-on-save))
  (when (boundp 'vulpea-db-worker-done-functions)
    (add-hook 'vulpea-db-worker-done-functions
              #'vulpea-ui--backlink-count-on-worker-done))
  (add-hook 'after-revert-hook #'vulpea-ui--backlink-count-on-revert nil t))

(defun vulpea-ui--backlink-count-teardown-hooks ()
  "Remove the count hooks, once no buffer is left showing counts."
  (remove-hook 'after-save-hook #'vulpea-ui--backlink-count-on-save)
  (when (boundp 'vulpea-db-updated-functions)
    (remove-hook 'vulpea-db-updated-functions
                 #'vulpea-ui--backlink-count-on-db-updated))
  (when (boundp 'vulpea-db-worker-done-functions)
    (remove-hook 'vulpea-db-worker-done-functions
                 #'vulpea-ui--backlink-count-on-worker-done))
  (setq vulpea-ui--backlink-count-refresh-pending nil))

;;;###autoload
(define-minor-mode vulpea-ui-backlink-count-mode
  "Annotate the notes of this buffer, and its links, with backlink counts.

The count of the file-level note is drawn after its `#+title:' value
and the count of each ID-carrying heading after the heading text; every
link to a note is followed by the count of the note it points at, so a
mention shows how connected the thing mentioned is.  See
`vulpea-ui-backlink-count-targets' to annotate only one of the two.

Counts are overlays - the file on disk is untouched.  Only notes
something links to are annotated, and narrowing hides no counts.

Counts follow the database rather than saves of this buffer, since
what links to a note is decided by other files.  See
`vulpea-ui-backlink-count-format' and `vulpea-ui-backlink-count-face'
for how a count reads, `vulpea-ui-link-types' for which links are
counted, and `vulpea-ui-backlink-count-refresh' to redraw by hand.

Use `vulpea-ui-backlink-count-global-mode' to turn this on in every
note.

The idea comes from `org-roam-count-overlay-mode' by agzam."
  :lighter nil
  :group 'vulpea-ui
  (cond
   ((not vulpea-ui-backlink-count-mode)
    (vulpea-ui--backlink-count-remove-overlays)
    (remove-hook 'after-revert-hook #'vulpea-ui--backlink-count-on-revert t)
    (unless (vulpea-ui--backlink-count-buffers)
      (vulpea-ui--backlink-count-teardown-hooks)))
   ((not (derived-mode-p 'org-mode))
    (setq vulpea-ui-backlink-count-mode nil)
    (user-error "Backlink counts are only shown in `org-mode' buffers"))
   (t
    (vulpea-ui--backlink-count-setup-hooks)
    (vulpea-ui--backlink-count-apply (vulpea-ui--backlink-counts)))))

(defun vulpea-ui--backlink-count-on-revert ()
  "Redraw the counts of this buffer after it was reverted.
Reverting re-runs the major mode, which drops every buffer-local
value; the mode variable and this hook entry are permanent locals so
the counts come back instead of being left behind at stale positions."
  (when vulpea-ui-backlink-count-mode
    (vulpea-ui--backlink-count-apply (vulpea-ui--backlink-counts))))

(put 'vulpea-ui-backlink-count-mode 'permanent-local t)
(put 'vulpea-ui--backlink-count-on-revert 'permanent-local-hook t)

(defun vulpea-ui--backlink-count-turn-on ()
  "Turn `vulpea-ui-backlink-count-mode' on in a file-visiting note buffer."
  (when (and (derived-mode-p 'org-mode) buffer-file-name)
    (vulpea-ui-backlink-count-mode 1)))

;;;###autoload
(define-globalized-minor-mode vulpea-ui-backlink-count-global-mode
  vulpea-ui-backlink-count-mode
  vulpea-ui--backlink-count-turn-on
  :group 'vulpea-ui)


;;; Schema health widget

(defcustom vulpea-ui-schema-health-ok-glyph "✓"
  "Glyph shown when the current note conforms to its schema(s).
A short string; the default is portable across fonts and terminals.
Set it to a nerd-font or all-the-icons glyph if you prefer."
  :type 'string
  :group 'vulpea-ui)

(defcustom vulpea-ui-schema-health-issue-glyph "✗"
  "Glyph shown in the summary line when the note violates its schema(s)."
  :type 'string
  :group 'vulpea-ui)

(defcustom vulpea-ui-schema-health-bullet "●"
  "Bullet shown before each individual schema violation."
  :type 'string
  :group 'vulpea-ui)

(defface vulpea-ui-schema-health-ok-face
  '((t :inherit success))
  "Face for the schema widget's healthy status line."
  :group 'vulpea-ui)

(defface vulpea-ui-schema-health-error-face
  '((t :inherit error))
  "Face for structural schema violations (missing, wrong type, bad ref)."
  :group 'vulpea-ui)

(defface vulpea-ui-schema-health-warning-face
  '((t :inherit warning))
  "Face for value schema violations (disallowed, failed check, bad target)."
  :group 'vulpea-ui)

(defface vulpea-ui-schema-health-field-face
  '((t :inherit bold))
  "Face for the field name of a schema violation."
  :group 'vulpea-ui)

(defface vulpea-ui-schema-health-message-face
  '((t :inherit shadow))
  "Face for the reason text of a schema violation."
  :group 'vulpea-ui)

(defface vulpea-ui-schema-health-action-face
  '((t :inherit link :underline nil))
  "Face for the quick-fix action buttons of schema violations."
  :group 'vulpea-ui)

(defface vulpea-ui-schema-health-note-face
  '((t :inherit bold))
  "Face for a note's title in the schema widget's per-file breakdown."
  :group 'vulpea-ui)

(declare-function vulpea-db-query-by-file-path "vulpea-db-query"
                  (file-path &optional level))

(defun vulpea-ui--schema-note-health (note)
  "Return schema health for a single NOTE, or nil when no schema is applicable.
The result is a plist with :note, :schemas (the applicable schema names)
and :violations (a list of `vulpea-violation' across them)."
  (when note
    (when-let* ((schemas (vulpea-schema-applicable note)))
      (list :note note
            :schemas schemas
            :violations (vulpea-schema-note-violations note)))))

(defun vulpea-ui--schema-file-notes (path)
  "Return every indexed note in the file at PATH, or nil.
Includes the file-level note and all heading-level notes, so the schema
widget can report on the whole file rather than only the note at point."
  (when (and path (fboundp 'vulpea-db-query-by-file-path))
    (vulpea-db-query-by-file-path path)))

(defun vulpea-ui--schema-file-health (notes)
  "Return a schema-health breakdown for NOTES (all notes in one file).
Keeps only the notes a schema applies to, ordered by buffer position so
the file-level note comes first and headings follow in document order.
The result is a plist:
  :entries       per-note health plists (see `vulpea-ui--schema-note-health')
  :violated      the entries that carry violations, in the same order
  :healthy-count number of schema-matching notes with no violations
  :issue-count   total number of violations across every entry"
  (let* ((entries (delq nil (mapcar #'vulpea-ui--schema-note-health notes)))
         (entries (sort entries
                        (lambda (a b)
                          (< (or (vulpea-note-pos (plist-get a :note)) 0)
                             (or (vulpea-note-pos (plist-get b :note)) 0)))))
         (violated (seq-filter (lambda (e) (plist-get e :violations)) entries))
         (issue-count (apply #'+ (mapcar (lambda (e)
                                           (length (plist-get e :violations)))
                                         entries))))
    (list :entries entries
          :violated violated
          :healthy-count (- (length entries) (length violated))
          :issue-count issue-count)))

(defun vulpea-ui--schema-violation-severity (type)
  "Return `error' or `warning' for a violation of TYPE.
A missing field, a wrong type or a broken reference is structural and
returns `error'; a value problem returns `warning'."
  (if (memq type '(missing-required wrong-type invalid-reference))
      'error
    'warning))

(defun vulpea-ui--schema-type-noun (type)
  "Return a human phrase naming the expected value TYPE."
  (pcase type
    ('number "a number")
    ('symbol "a symbol")
    ('note "a note")
    ('link "a link")
    (_ "a string")))

(defun vulpea-ui--schema-violation-reason (violation note)
  "Return a terse, field-free reason for VIOLATION on NOTE.
Resolves the violated field's spec to phrase the reason precisely - the
allowed values for a disallowed value, the expected type for a wrong
type - otherwise falls back to the violation's own message."
  (let* ((schema (ignore-errors
                   (vulpea-schema-get (vulpea-violation-schema violation))))
         (field (and schema
                     (cl-find (vulpea-violation-field violation)
                              (vulpea-schema-fields schema)
                              :key (lambda (f) (plist-get f :key))
                              :test #'equal))))
    (pcase (vulpea-violation-type violation)
      ('missing-required "required")
      ('wrong-type (format "expected %s"
                           (vulpea-ui--schema-type-noun (plist-get field :type))))
      ('invalid-reference "missing note")
      ('invalid-target "wrong target tags")
      ('disallowed-value
       (let ((allowed (let ((one-of (plist-get field :one-of)))
                        (if (functionp one-of) (funcall one-of note) one-of))))
         (if allowed
             (format "not one of %s"
                     (mapconcat (lambda (x) (format "%s" x)) allowed "/"))
           (format "invalid value %s" (vulpea-violation-value violation)))))
      (_ (or (vulpea-violation-message violation) "invalid")))))

(defun vulpea-ui--schema-note-end (note)
  "Return the end of NOTE's own section in the current buffer.
This bounds where NOTE's metadata and fields can live: the file's zeroth
section for a file-level note (up to its first heading), or a heading's
body up to its first child heading otherwise.  It deliberately stops
before any child heading - meta there belongs to the child note, not to
NOTE - so a missing-field target never leaks into a sub-heading.  Assumes
the current buffer is NOTE's file."
  (save-excursion
    (goto-char (vulpea-note-pos note))
    (if (> (vulpea-note-level note) 0)
        ;; A heading's own section runs to its first child heading, or to
        ;; the end of its subtree when it has none.  Every heading inside
        ;; the subtree is necessarily a child (deeper), so the first one
        ;; found after the heading line marks the section end.
        (let ((subtree-end (save-excursion (org-end-of-subtree t t) (point))))
          (forward-line 1)
          (if (re-search-forward "^\\*+ " subtree-end t)
              (line-beginning-position)
            subtree-end))
      (if (re-search-forward "^\\*+ " nil t)
          (line-beginning-position)
        (point-max)))))

(defun vulpea-ui--schema-meta-position (note)
  "Return where NOTE's metadata lives, or where it would be inserted.
With existing metadata, the first metadata line; otherwise the point
after NOTE's heading, property drawer and keywords, before its body.
Returns NOTE's own position when its file is not visited."
  (let* ((path (vulpea-note-path note))
         (buf (and path (find-buffer-visiting path))))
    (if (not buf)
        (vulpea-note-pos note)
      (with-current-buffer buf
        (save-excursion
          (goto-char (vulpea-note-pos note))
          (let ((end (vulpea-ui--schema-note-end note)))
            (if (re-search-forward "^[ \t]*-[ \t]+[^\n]+?[ \t]+::" end t)
                (line-beginning-position)
              (goto-char (vulpea-note-pos note))
              (when (> (vulpea-note-level note) 0)
                (forward-line 1))
              (when (looking-at-p "^[ \t]*:PROPERTIES:")
                (when (re-search-forward "^[ \t]*:END:[ \t]*$" end t)
                  (forward-line 1)))
              (while (and (< (point) end) (looking-at-p "^[ \t]*#\\+"))
                (forward-line 1))
              (point))))))))

(defun vulpea-ui--schema-violation-position (violation note)
  "Return a position in NOTE's file to jump to for VIOLATION.
A value violation goes to the offending field's line - the line carrying
the violated value when VIOLATION names one, so distinct occurrences of a
multi-value field resolve to distinct lines instead of all landing on the
first.  A missing field (which has no line yet) goes to NOTE's metadata
block, or to where metadata would be inserted."
  (let* ((path (vulpea-note-path note))
         (buf (and path (find-buffer-visiting path)))
         (field (vulpea-violation-field violation))
         (value (vulpea-violation-value violation)))
    (or
     (when (and buf field
                (not (eq (vulpea-violation-type violation) 'missing-required)))
       (with-current-buffer buf
         (save-excursion
           (let* ((start (vulpea-note-pos note))
                  (end (vulpea-ui--schema-note-end note))
                  (field-re (format "^[ \t]*-[ \t]+%s[ \t]+::"
                                    (regexp-quote field))))
             (or
              ;; Prefer the line carrying the offending value.
              (when value
                (goto-char start)
                (and (re-search-forward
                      (format "%s[ \t]*%s[ \t]*$" field-re
                              (regexp-quote (format "%s" value)))
                      end t)
                     (line-beginning-position)))
              ;; Fall back to the first occurrence of the field.
              (progn
                (goto-char start)
                (when (re-search-forward field-re end t)
                  (line-beginning-position))))))))
     (vulpea-ui--schema-meta-position note))))

(declare-function vulpea-schema-fix-violation "vulpea" (violation &optional bound))

(defun vulpea-ui--schema-fix-violation-action (note violation)
  "Fix VIOLATION on NOTE, persist the change, and refresh the sidebar.
Prompt for a corrected value, write it to NOTE's file (scoped to NOTE's
heading when it is one), re-index, and re-render.  In the per-file
breakdown, anchor point on NOTE's title row before refreshing, so when
the fixed violation clears vui's cursor restoration lands on that note
\(when it keeps other issues) or the nearest surviving row (when its
title vanishes with its last issue).  In single-note mode there is no
title row to anchor; vui's own tree recovery keeps point on a surviving
row there.  Do nothing when the prompt is skipped or NOTE's buffer is not
visiting a file."
  (when-let* ((path (vulpea-note-path note))
              (buf (find-buffer-visiting path)))
    (when (with-current-buffer buf
            (vulpea-schema-fix-violation
             violation
             (when (> (vulpea-note-level note) 0)
               (vulpea-note-pos note))))
      (with-current-buffer buf (save-buffer))
      (vulpea-db-update-file path)
      (when (fboundp 'vui-goto-key)
        (vui-goto-key (list 'schema-note (vulpea-note-id note))))
      (vulpea-ui-sidebar-refresh))))

(defun vulpea-ui--render-schema-violation (violation note index)
  "Render one row for VIOLATION on NOTE at per-note INDEX.
The row is a severity bullet, an optional quick-fix button, the field
name as a button that jumps to the offending field, and a terse reason.
NOTE's id, the field, the type and INDEX key the buttons so point keeps
its identity across a re-render even when several notes - or several
same-field violations on one note - are listed together."
  (let* ((face (if (eq (vulpea-ui--schema-violation-severity
                        (vulpea-violation-type violation))
                       'error)
                   'vulpea-ui-schema-health-error-face
                 'vulpea-ui-schema-health-warning-face))
         (note-id (vulpea-note-id note))
         (field (vulpea-violation-field violation))
         (type (vulpea-violation-type violation)))
    (apply
     #'vui-hstack
     (delq
      nil
      (list
       (vui-text vulpea-ui-schema-health-bullet :face face)
       (when (fboundp 'vulpea-schema-fix-violation)
         (vui-button "fix"
           :face 'vulpea-ui-schema-health-action-face
           :key (list 'fix note-id field type index)
           :on-click (lambda ()
                       (vulpea-ui--schema-fix-violation-action note violation))
           :help-echo "Prompt for a value and fix this violation"))
       (vui-button (or field "")
         :face 'vulpea-ui-schema-health-field-face
         :no-decoration t
         :key (list 'field note-id field type index)
         :help-echo nil
         :on-click (lambda ()
                     (vulpea-ui--jump-to-position
                      note
                      (vulpea-ui--schema-violation-position violation note))))
       (vui-text (vulpea-ui--schema-violation-reason violation note)
         :face 'vulpea-ui-schema-health-message-face))))))

(defun vulpea-ui--render-schema-note-entry (entry show-title)
  "Render one violated ENTRY (a per-note health plist).
With SHOW-TITLE, prepend the note's title as a jump button, so the
per-file breakdown names which note each block belongs to; without it,
render just the schema line and violation rows (the single-note look).
The title button is keyed on the note so point can be anchored to it."
  (let* ((note (plist-get entry :note))
         (schemas (plist-get entry :schemas))
         (violations (plist-get entry :violations))
         (names (mapconcat #'symbol-name schemas ", "))
         (summary (vui-text
                   (format "%s %s · %d issue%s"
                           vulpea-ui-schema-health-issue-glyph names
                           (length violations)
                           (if (= (length violations) 1) "" "s"))
                   :face 'vulpea-ui-schema-health-error-face))
         (rows (seq-map-indexed
                (lambda (v i) (vulpea-ui--render-schema-violation v note i))
                violations))
         (title (when show-title
                  (vui-button (or (vulpea-note-title note) "(untitled)")
                    :face 'vulpea-ui-schema-health-note-face
                    :no-decoration t
                    :key (list 'schema-note (vulpea-note-id note))
                    :help-echo "Jump to this note"
                    :on-click (lambda () (vulpea-ui-visit-note note))))))
    (apply #'vui-vstack (delq nil (append (list title summary) rows)))))

(vui-defcomponent vulpea-ui-widget-schema-health ()
  "Widget reporting schema health for every note in the current file.
Covers the file-level note and each heading-level note a schema applies
to.  With a single such note it reads as one status line plus its
violations; with several it breaks the file down per note - the
file-level note first, then headings in document order - each under its
own title, so a violation on a heading is never hidden behind the
file-level note.  A trailing count summarises any notes that are clean.
Renders nothing when the file carries no schema-bearing note."
  :render
  (let ((note (use-vulpea-ui-note)))
    (when note
      (let* ((path (vulpea-note-path note))
             (note-buf (when path (find-buffer-visiting path)))
             (tick (when note-buf (buffer-modified-tick note-buf)))
             (health (vui-use-memo (note tick vulpea-ui--refresh-generation)
                       (vulpea-ui--schema-file-health
                        (vulpea-ui--schema-file-notes path))))
             (entries (plist-get health :entries)))
        (when entries
          (let* ((violated (plist-get health :violated))
                 (issue-count (plist-get health :issue-count))
                 (healthy-count (plist-get health :healthy-count))
                 (multi (> (length entries) 1)))
            (vui-component 'vulpea-ui-widget
              :title "Schema"
              :count (when (> issue-count 0) issue-count)
              :children
              (lambda ()
                (cond
                 ;; Nothing wrong anywhere in the file.
                 ((null violated)
                  (vui-text
                   (if multi
                       (format "%s %d notes · healthy"
                               vulpea-ui-schema-health-ok-glyph (length entries))
                     (format "%s %s · healthy"
                             vulpea-ui-schema-health-ok-glyph
                             (mapconcat #'symbol-name
                                        (plist-get (car entries) :schemas) ", ")))
                   :face 'vulpea-ui-schema-health-ok-face))
                 ;; Single schema-bearing note: the classic per-note view.
                 ((not multi)
                  (vulpea-ui--render-schema-note-entry (car violated) nil))
                 ;; Several notes in the file: break it down per note.
                 (t
                  (apply
                   #'vui-vstack
                   :spacing 1
                   (vui-text
                    (format "%s %d note%s · %d issue%s"
                            vulpea-ui-schema-health-issue-glyph
                            (length violated) (if (= (length violated) 1) "" "s")
                            issue-count (if (= issue-count 1) "" "s"))
                    :face 'vulpea-ui-schema-health-error-face)
                   (append
                    (seq-map (lambda (e)
                               (vulpea-ui--render-schema-note-entry e t))
                             violated)
                    (when (> healthy-count 0)
                      (list (vui-muted
                             (format "%s %d note%s healthy"
                                     vulpea-ui-schema-health-ok-glyph
                                     healthy-count
                                     (if (= healthy-count 1) "" "s")))))))))))))))))


;;; Built-in widget registration

(vulpea-ui-register-widget 'stats
                           :component 'vulpea-ui-widget-stats
                           :order 100)

(vulpea-ui-register-widget 'schema-health
                           :component 'vulpea-ui-widget-schema-health
                           ;; Feature-detect only; the widget itself hides
                           ;; (renders nothing) when the file has no
                           ;; schema-bearing note, and it looks at every note
                           ;; in the file, not just the one anchoring the
                           ;; sidebar - so an applicable-schema check on that
                           ;; one note would wrongly hide it for heading-only
                           ;; schema files.
                           :predicate (lambda (_note)
                                        (fboundp 'vulpea-schema-note-violations))
                           :order 150)

(vulpea-ui-register-widget 'outline
                           :component 'vulpea-ui-widget-outline
                           :order 200)

;; No predicate: the widget itself renders nothing when the note has
;; no open tasks.
(vulpea-ui-register-widget 'tasks
                           :component 'vulpea-ui-widget-tasks
                           :order 250)

(vulpea-ui-register-widget 'backlinks
                           :component 'vulpea-ui-widget-backlinks
                           :order 300)

(vulpea-ui-register-widget 'unlinked-mentions
                           :component 'vulpea-ui-widget-unlinked-mentions
                           :order 350)

(vulpea-ui-register-widget 'links
                           :component 'vulpea-ui-widget-links
                           :order 400)

(vulpea-ui-register-widget 'outgoing-mentions
                           :component 'vulpea-ui-widget-outgoing-mentions
                           :order 450)

(vulpea-ui-register-widget 'ignored-notes
                           :component 'vulpea-ui-widget-ignored-notes
                           :order 475)

;;; Schema dashboard

(declare-function vulpea-schema-collection-health "vulpea-schema" (&optional notes))

(defface vulpea-ui-schema-dashboard-schema-face
  '((t :inherit bold))
  "Face for a schema name in the schema dashboard."
  :group 'vulpea-ui)

(defun vulpea-ui-schema-dashboard--rank (health)
  "Return a sort rank for HEALTH: 0 needs attention, 1 covered, 2 unused."
  (cond ((> (vulpea-schema-health-invalid health) 0) 0)
        ((> (vulpea-schema-health-covered health) 0) 1)
        (t 2)))

(defun vulpea-ui-schema-dashboard--sort (healths)
  "Order HEALTHS for display: needs-attention first, unused last, then by name."
  (sort (copy-sequence healths)
        (lambda (a b)
          (let ((ra (vulpea-ui-schema-dashboard--rank a))
                (rb (vulpea-ui-schema-dashboard--rank b)))
            (if (= ra rb)
                (string< (symbol-name (vulpea-schema-health-schema a))
                         (symbol-name (vulpea-schema-health-schema b)))
              (< ra rb))))))

(defun vulpea-ui-schema-dashboard--status-text (health)
  "Return the status string shown to the right of HEALTH's schema name."
  (let ((covered (vulpea-schema-health-covered health))
        (invalid (vulpea-schema-health-invalid health)))
    (cond
     ((= covered 0) "unused")
     ((= invalid 0)
      (format "%d %s · all valid" covered (if (= covered 1) "note" "notes")))
     (t (format "%d %s · %d invalid"
                covered (if (= covered 1) "note" "notes") invalid)))))

(defun vulpea-ui-schema-dashboard--status-face (health)
  "Return the face for HEALTH's status string."
  (let ((covered (vulpea-schema-health-covered health))
        (invalid (vulpea-schema-health-invalid health)))
    (cond
     ((= covered 0) 'shadow)
     ((= invalid 0) 'vulpea-ui-schema-health-ok-face)
     (t 'vulpea-ui-schema-health-error-face))))

(defun vulpea-ui-schema-dashboard--includes-text (health)
  "Return HEALTH's include-relationship line, or nil when it has none."
  (let ((inc (vulpea-schema-health-includes health))
        (by (vulpea-schema-health-included-by health)))
    (cond
     ((and inc by)
      (format "includes %s · included by %s"
              (mapconcat #'symbol-name inc ", ")
              (mapconcat #'symbol-name by ", ")))
     (inc (format "includes %s" (mapconcat #'symbol-name inc ", ")))
     (by (format "included by %s" (mapconcat #'symbol-name by ", ")))
     (t nil))))

(defun vulpea-ui-schema-dashboard--summary-text (healths)
  "Return the collection summary line for HEALTHS."
  (let ((n (length healths))
        (flagged (cl-count-if (lambda (h) (> (vulpea-schema-health-invalid h) 0))
                              healths)))
    (format "%d %s · %s"
            n (if (= n 1) "schema" "schemas")
            (if (= flagged 0) "all healthy"
              (format "%d with issues" flagged)))))

(defun vulpea-ui-schema-dashboard--width ()
  "Return the dashboard window's body width for right-aligned headers.
Fall back to `fill-column' when the dashboard is not shown in a window."
  (let ((win (get-buffer-window (current-buffer) t)))
    (if win (window-body-width win) fill-column)))

(defconst vulpea-ui-schema-dashboard-buffer-name "*vulpea schema*"
  "Name of the schema dashboard buffer.")

(defun vulpea-ui-schema-dashboard--visit-field (note violation)
  "Show NOTE and move point to VIOLATION's field, returning its buffer."
  (when-let* ((path (vulpea-note-path note))
              (buf (find-file-noselect path)))
    (pop-to-buffer buf)
    (with-current-buffer buf
      (goto-char (vulpea-ui--schema-violation-position violation note)))
    buf))

(defun vulpea-ui-schema-dashboard--fix-violation (note violation)
  "Show NOTE at VIOLATION's field, fix it, then refresh the dashboard.
Pop the note for context only while the prompt is open, then restore the
previous window layout so you land back on the dashboard.  Before the
refresh, put point on NOTE's own row so vui has a widget to recover from:
clicking the fix button with the mouse does not move point, so it may sit
on a non-widget line (the summary at the top), and vui would faithfully
keep it there instead of following the note.  Anchored on the note, vui's
cursor restoration lands on the nearest surviving row once the fix clears
the note away, the next note or the previous one when this was the
section's last.  Do nothing when the prompt is skipped."
  (let ((windows (current-window-configuration)))
    (when-let* ((buf (vulpea-ui-schema-dashboard--visit-field note violation)))
      (let ((fixed (with-current-buffer buf
                     (vulpea-schema-fix-violation
                      violation
                      (when (> (vulpea-note-level note) 0)
                        (vulpea-note-pos note))))))
        (when fixed
          (with-current-buffer buf (save-buffer))
          (vulpea-db-update-file (vulpea-note-path note)))
        (set-window-configuration windows)
        (when fixed
          (when-let* ((dashboard (get-buffer vulpea-ui-schema-dashboard-buffer-name)))
            (with-current-buffer dashboard
              (vui-goto-key (list (vulpea-violation-schema violation)
                                  (vulpea-note-id note)))))
          (vulpea-ui-schema-dashboard-refresh))))))

(defun vulpea-ui-schema-dashboard--render-violation (schema note violation index)
  "Render one VIOLATION row for NOTE under SCHEMA: bullet, fix, field, reason.
INDEX is the violation's position among NOTE's violations.  SCHEMA, the
violation's field and type, and INDEX go into the fix and field buttons'
keys, so each row keeps a stable cursor identity that is unique across
the whole buffer: SCHEMA separates a note invalid under two schemas, and
INDEX separates two violations that share a field and type (a multi-value
field can fail its `:one-of' more than once).  See `vui--widget-identity'."
  (let* ((face (if (eq (vulpea-ui--schema-violation-severity
                        (vulpea-violation-type violation))
                       'error)
                   'vulpea-ui-schema-health-error-face
                 'vulpea-ui-schema-health-warning-face))
         (note-id (vulpea-note-id note))
         (field (vulpea-violation-field violation))
         (type (vulpea-violation-type violation)))
    (apply
     #'vui-hstack
     (delq
      nil
      (list
       (vui-text vulpea-ui-schema-health-bullet :face face)
       (when (fboundp 'vulpea-schema-fix-violation)
         (vui-button "fix"
           :face 'vulpea-ui-schema-health-action-face
           :key (list 'fix schema note-id field type index)
           :on-click (lambda ()
                       (vulpea-ui-schema-dashboard--fix-violation note violation))
           :help-echo "Show the note and fix this violation"))
       (vui-button (or field "")
         :face 'vulpea-ui-schema-health-field-face
         :no-decoration t
         :key (list 'field schema note-id field type index)
         :help-echo nil
         :on-click (lambda ()
                     (vulpea-ui-schema-dashboard--visit-field note violation)))
       (vui-text (vulpea-ui--schema-violation-reason violation note)
         :face 'vulpea-ui-schema-health-message-face))))))

(vui-defcomponent vulpea-ui-schema-dashboard-note (entry schema)
  "One invalid note in the dashboard, collapsible to its violations.
ENTRY is a (note . violations) pair and SCHEMA is the owning schema,
threaded in so this note's toggle and its violation buttons stay
globally unique when the same note is invalid under more than one
schema.  Built on `vui-collapsible', which owns the collapsed state and
gives the toggle a stable cursor identity; the note starts collapsed and
its count keeps right-aligning to the window edge via `:header-width'."
  :render
  (let* ((note (car entry))
         (violations (cdr entry))
         (count (length violations)))
    (vui-collapsible
     :title (or (vulpea-note-title note) "(untitled)")
     :header-right (vui-text
                    (format "%d %s" count (if (= count 1) "issue" "issues"))
                    :face 'vulpea-ui-schema-health-message-face)
     :header-width #'vulpea-ui-schema-dashboard--width
     :key (list schema (vulpea-note-id note))
     (seq-map-indexed
      (lambda (v i)
        (vulpea-ui-schema-dashboard--render-violation schema note v i))
      violations))))

(vui-defcomponent vulpea-ui-schema-dashboard-section (entry)
  "One schema's section in the dashboard.
ENTRY is a `vulpea-schema-health'.  Built on `vui-collapsible': the
header toggles the schema's invalid notes and a schema with violations
starts expanded.  The toggle carries the schema symbol as its key, so
its cursor identity is stable across the ▶/▼ flip and unique in the
buffer; the status keeps right-aligning to the window edge via
`:header-width'."
  :render
  (let* ((schema (vulpea-schema-health-schema entry))
         (invalid (vulpea-schema-health-invalid entry))
         (includes (vulpea-ui-schema-dashboard--includes-text entry)))
    (vui-collapsible
     :title (symbol-name schema)
     :title-face 'vulpea-ui-schema-dashboard-schema-face
     :header-right (vui-text (vulpea-ui-schema-dashboard--status-text entry)
                             :face (vulpea-ui-schema-dashboard--status-face entry))
     :header-width #'vulpea-ui-schema-dashboard--width
     :indent 4
     :initially-expanded (> invalid 0)
     :key schema
     (when includes
       (vui-text includes :face 'vulpea-ui-schema-health-message-face))
     (seq-map (lambda (h)
                (vui-component 'vulpea-ui-schema-dashboard-note
                               :entry h
                               :schema schema
                               :key (list schema (vulpea-note-id (car h)))))
              (vulpea-schema-health-invalid-notes entry)))))

(vui-defcomponent vulpea-ui-schema-dashboard-root (health)
  "Root of the schema dashboard.
HEALTH is a list of `vulpea-schema-health', already sorted for display."
  :render
  (vui-vstack
   :spacing 1
   (vui-vstack
    :spacing 0
    (vui-text "Schema health" :face 'vulpea-ui-widget-header-face)
    (vui-text (vulpea-ui-schema-dashboard--summary-text health)
              :face 'shadow))
   (vui-vstack
    :spacing 0
    (seq-map (lambda (h)
               (vui-component 'vulpea-ui-schema-dashboard-section
                              :entry h
                              :key (vulpea-schema-health-schema h)))
             health))))

(defvar vulpea-ui-schema-dashboard-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "g") #'vulpea-ui-schema-dashboard-refresh)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `vulpea-ui-schema-dashboard-mode'.")

(define-derived-mode vulpea-ui-schema-dashboard-mode vui-mode "vulpea-schema"
  "Major mode for the vulpea schema health dashboard.
\\{vulpea-ui-schema-dashboard-mode-map}"
  :group 'vulpea-ui
  (setq-local truncate-lines t))

(defvar-local vulpea-ui-schema-dashboard--instance nil
  "The vui instance mounted in the schema dashboard buffer.")

(defun vulpea-ui-schema-dashboard--render ()
  "Compute schema health and (re-)render the dashboard buffer.
Always targets `vulpea-ui-schema-dashboard-buffer-name', so it is safe to
call from any buffer - in particular from a fix action while the note's
own buffer is current, where rendering against the current buffer would
mount a second dashboard into it."
  (when-let* ((buf (get-buffer vulpea-ui-schema-dashboard-buffer-name)))
    (with-current-buffer buf
      (let ((health (vulpea-ui-schema-dashboard--sort
                     (vulpea-schema-collection-health))))
        (if (and vulpea-ui-schema-dashboard--instance
                 (vui-instance-buffer vulpea-ui-schema-dashboard--instance)
                 (buffer-live-p (vui-instance-buffer
                                 vulpea-ui-schema-dashboard--instance)))
            (vui-update vulpea-ui-schema-dashboard--instance (list :health health))
          (setq vulpea-ui-schema-dashboard--instance
                (vui-mount (vui-component 'vulpea-ui-schema-dashboard-root
                                          :health health)
                           vulpea-ui-schema-dashboard-buffer-name))
          ;; right-aligned counts depend on the window width, reflow on resize
          (when (fboundp 'vui-rerender-on-resize)
            (vui-rerender-on-resize)))))))

(defun vulpea-ui-schema-dashboard-refresh ()
  "Recompute schema health and re-render the dashboard."
  (interactive)
  (vulpea-ui-schema-dashboard--render))

;;;###autoload
(defun vulpea-ui-schema-dashboard ()
  "Open the vulpea schema health dashboard.
List every registered schema with how many notes it covers and how many
are invalid; expand a schema to see its invalid notes and jump to them.
Press \\<vulpea-ui-schema-dashboard-mode-map>\\[vulpea-ui-schema-dashboard-refresh] to refresh."
  (interactive)
  (unless (fboundp 'vulpea-schema-collection-health)
    (user-error "This vulpea has no schema engine (need a newer vulpea)"))
  (let ((buf (get-buffer-create vulpea-ui-schema-dashboard-buffer-name)))
    (with-current-buffer buf
      (unless (derived-mode-p 'vulpea-ui-schema-dashboard-mode)
        (vulpea-ui-schema-dashboard-mode)))
    (switch-to-buffer buf)
    (vulpea-ui-schema-dashboard--render)))

;;; Collection view

(defcustom vulpea-ui-collection-views nil
  "Alist of saved collection views.
Each element is (NAME . SPEC) where NAME is a string and SPEC is a
plist with the keys:

  :filter   - filter plist, see `vulpea-ui-collection--note-matches-p'
  :columns  - list of column descriptors, see
              `vulpea-ui-collection--normalize-column'
  :sort     - initial `tabulated-list-sort-key', e.g. (\"Title\" . nil)"
  :type '(alist :key-type string :value-type plist)
  :group 'vulpea-ui)

(defcustom vulpea-ui-collection-default-columns 'adaptive
  "Columns used by collection views that do not specify their own.
The default, `adaptive', derives the columns from the notes being
shown, so empty columns never appear: title always, context when
heading-level notes are present, a meta column for every key the
filter conditions on, tags and todo when some note carries them, and
the backlink count.  Set an explicit list of
column descriptors to always use those instead."
  :type '(choice (const :tag "Derive from the data" adaptive)
                 (repeat sexp))
  :group 'vulpea-ui)

(defcustom vulpea-ui-collection-live-filter-delay 0.3
  "Seconds of idle typing before the live title filter updates the view.
Each update of `vulpea-ui-collection-filter-by-title' re-queries and
re-renders the whole table, so waiting for a pause in typing keeps
large collections responsive.  When nil, the title filter is not live:
it applies once, on RET."
  :type '(choice (const :tag "Apply on RET only" nil)
                 (number :tag "Idle seconds"))
  :group 'vulpea-ui)

(defcustom vulpea-ui-collection-buffer-name-format "*vulpea-collection: %s*"
  "Format of collection buffer names.
A `format' string where %s stands for the name of the view, so the
label can be shortened or moved after the name: \"VC: %s\" or
\"%s - VC\".  Every view gets a buffer of its own because its name is
part of the buffer name; a format without %s makes all views share
one buffer."
  :type 'string
  :group 'vulpea-ui)

(defface vulpea-ui-collection-tags-face
  '((t :inherit shadow))
  "Face for the tags column in collection views."
  :group 'vulpea-ui)

(defface vulpea-ui-collection-date-face
  '((t :inherit shadow))
  "Face for date columns in collection views."
  :group 'vulpea-ui)

(defface vulpea-ui-collection-context-face
  '((t :inherit shadow))
  "Face for the context, file and aliases columns in collection views."
  :group 'vulpea-ui)

(defface vulpea-ui-collection-todo-face
  '((t :inherit org-todo))
  "Face for the todo and priority columns in collection views."
  :group 'vulpea-ui)

(defface vulpea-ui-collection-marked-face
  '((t :inherit warning))
  "Face layered over every cell of a marked row in collection views."
  :group 'vulpea-ui)

(defvar-local vulpea-ui-collection--view nil
  "The view spec rendered in this collection buffer.")

(defvar-local vulpea-ui-collection--marked nil
  "Hash table of marked note ids in this collection buffer.
Marks are keyed by note id, so they survive sorting and re-querying.")

(defvar-local vulpea-ui-collection--note-table nil
  "Hash table mapping note id to `vulpea-note' for the current entries.")

(defvar-local vulpea-ui-collection--ctx nil
  "Per-refresh context data (e.g. backlink counts) for cell rendering.")

;;;; Filtering and querying

(defun vulpea-ui-collection--note-property (note key)
  "Return the value of property KEY on NOTE, or nil.
Keys compare case-insensitively, the way org treats property names
\(vulpea stores them upcased)."
  (cdr (assoc-string key (vulpea-note-properties note) t)))

(defun vulpea-ui-collection--note-matches-p (note filter)
  "Return non-nil when NOTE satisfies FILTER.
FILTER is a plist; every present condition must hold:

  :tags-all   - list of tags NOTE must all have
  :tags-any   - list of tags of which NOTE must have at least one
  :tags-none  - list of tags NOTE must not have
  :links-all  - list of note ids NOTE must link to, all of them
  :links-any  - list of note ids NOTE must link to at least one of
  :level      - heading level NOTE must have (0 for file-level)
  :directory  - absolute directory prefix, or a relative directory
                that must appear as a component of the note's path
  :title      - regexp the note title must match
  :todo       - todo state NOTE must have
  :meta       - alist of (KEY . VALUE) conditions; VALUE t means the
                key must merely be present
  :properties - alist of (KEY . VALUE) conditions on the property
                drawer, same shape as :meta; keys are case-insensitive
  :predicate  - function called with NOTE, must return non-nil

The :body condition (file content match) and the :source
candidate-pool function are applied by
`vulpea-ui-collection--query', not here."
  (let ((tags (vulpea-note-tags note))
        (path (vulpea-note-path note)))
    (and (let ((all (plist-get filter :tags-all)))
           (seq-every-p (lambda (tag) (member tag tags)) all))
         (let ((any (plist-get filter :tags-any)))
           (or (null any)
               (seq-some (lambda (tag) (member tag tags)) any)))
         (let ((none (plist-get filter :tags-none)))
           (not (seq-some (lambda (tag) (member tag tags)) none)))
         (let ((all (plist-get filter :links-all))
               (any (plist-get filter :links-any)))
           (or (and (null all) (null any))
               (let ((dests (mapcar (lambda (link) (plist-get link :dest))
                                    (vulpea-note-links note))))
                 (and (seq-every-p (lambda (id) (member id dests)) all)
                      (or (null any)
                          (seq-some (lambda (id) (member id dests)) any))))))
         (let ((level (plist-get filter :level)))
           (or (null level) (= level (vulpea-note-level note))))
         (let ((dir (plist-get filter :directory)))
           (or (null dir)
               (if (file-name-absolute-p dir)
                   (string-prefix-p (file-name-as-directory
                                     (expand-file-name dir))
                                    path)
                 (string-match-p
                  (concat "/" (regexp-quote (directory-file-name dir)) "/")
                  path))))
         (let ((re (plist-get filter :title)))
           (or (null re) (string-match-p re (vulpea-note-title note))))
         (let ((todo (plist-get filter :todo)))
           (or (null todo) (equal todo (vulpea-note-todo note))))
         (seq-every-p
          (lambda (condition)
            (let ((values (cdr (assoc (car condition)
                                      (vulpea-note-meta note)))))
              (if (eq (cdr condition) t)
                  values
                (member (cdr condition) values))))
          (plist-get filter :meta))
         (seq-every-p
          (lambda (condition)
            (let ((value (vulpea-ui-collection--note-property
                          note (car condition))))
              (if (eq (cdr condition) t)
                  value
                (equal (cdr condition) value))))
          (plist-get filter :properties))
         (let ((pred (plist-get filter :predicate)))
           (or (null pred) (funcall pred note))))))

(defun vulpea-ui-collection--property-condition-label (condition)
  "Return the query token for property CONDITION, a (KEY . VALUE) pair."
  (format "prop:%s=%s" (car condition)
          (if (eq (cdr condition) t) "*" (cdr condition))))

(defun vulpea-ui-collection--filter-description (filter)
  "Return a short human-readable summary of FILTER.
Empty string when FILTER has no conditions."
  (let (parts)
    (dolist (tag (plist-get filter :tags-all))
      (push (concat "#" tag) parts))
    (dolist (tag (plist-get filter :tags-any))
      (push (concat "#" tag "?") parts))
    (dolist (tag (plist-get filter :tags-none))
      (push (concat "-#" tag) parts))
    (dolist (id (plist-get filter :links-all))
      (push (concat "links:" id) parts))
    (dolist (id (plist-get filter :links-any))
      (push (concat "links:" id "?") parts))
    (when-let* ((level (plist-get filter :level)))
      (push (format "level:%d" level) parts))
    (when-let* ((dir (plist-get filter :directory)))
      (push (concat "dir:" dir) parts))
    (when-let* ((re (plist-get filter :title)))
      (push (concat "title:" re) parts))
    (when-let* ((re (plist-get filter :body)))
      (push (concat "body:" re) parts))
    (when-let* ((todo (plist-get filter :todo)))
      (push (concat "todo:" todo) parts))
    (dolist (condition (plist-get filter :meta))
      (push (if (eq (cdr condition) t)
                (format "%s:*" (car condition))
              (format "%s:%s" (car condition) (cdr condition)))
            parts))
    (dolist (condition (plist-get filter :properties))
      (push (vulpea-ui-collection--property-condition-label condition)
            parts))
    (when (plist-get filter :predicate)
      (push "predicate" parts))
    (when (plist-get filter :source)
      (push "source" parts))
    (string-join (nreverse parts) " ")))

(defconst vulpea-ui-collection--links-self "self"
  "Id in a links condition that stands for the note holding a dynamic block.")

(defun vulpea-ui-collection--links-self-p (filter)
  "Return non-nil when a links condition of FILTER names \"self\"."
  (or (member vulpea-ui-collection--links-self (plist-get filter :links-all))
      (member vulpea-ui-collection--links-self (plist-get filter :links-any))))

(defun vulpea-ui-collection--resolve-links-self (filter id)
  "Return a copy of FILTER with \"self\" in links conditions replaced by ID."
  (let ((filter (copy-sequence filter)))
    (dolist (key '(:links-all :links-any))
      (when (plist-get filter key)
        (setq filter
              (plist-put filter key
                         (mapcar (lambda (dest)
                                   (if (equal dest vulpea-ui-collection--links-self)
                                       id
                                     dest))
                                 (plist-get filter key))))))
    filter))

(defun vulpea-ui-collection--query (filter)
  "Return all notes matching FILTER.
The cheapest applicable database entry point narrows the candidate
set, then `vulpea-ui-collection--note-matches-p' applies the full
FILTER in memory.  Links conditions come first among the entry
points, as the notes linking to a given note are usually few.
A :source function (called with no arguments,
returning notes) replaces the database entry point entirely - it
lets a view sit over any note-returning query, e.g.
`vulpea-db-query-orphan-notes' - with the rest of FILTER applied on
top.

The id \"self\" in a links condition stands for the note holding a
dynamic block, so it is only valid there and signals a `user-error'
here; `org-dblock-write:vulpea-collection' resolves it first."
  (when (vulpea-ui-collection--links-self-p filter)
    (user-error "The links:self condition only works in a dynamic block"))
  (let ((notes (cond
                ((plist-get filter :source)
                 (funcall (plist-get filter :source)))
                ((plist-get filter :links-all)
                 (vulpea-db-query-by-links-every
                  (plist-get filter :links-all)))
                ((plist-get filter :links-any)
                 (vulpea-db-query-by-links-some
                  (plist-get filter :links-any)))
                ((plist-get filter :tags-all)
                 (vulpea-db-query-by-tags-every
                  (plist-get filter :tags-all)))
                ((plist-get filter :tags-any)
                 (vulpea-db-query-by-tags-some
                  (plist-get filter :tags-any)))
                ((and (plist-get filter :properties)
                      (fboundp 'vulpea-db-query-by-property))
                 (let ((condition (car (plist-get filter :properties))))
                   (if (eq (cdr condition) t)
                       (vulpea-db-query-by-property-key
                        (upcase (car condition)))
                     (vulpea-db-query-by-property
                      (upcase (car condition)) (cdr condition)))))
                ((and (plist-get filter :directory)
                      (fboundp 'vulpea-db-query-by-directory))
                 (vulpea-db-query-by-directory
                  (plist-get filter :directory)))
                (t (vulpea-db-query))))
        (matched nil))
    (setq matched
          (seq-filter (lambda (note)
                        (vulpea-ui-collection--note-matches-p note filter))
                      notes))
    (if-let* ((body (plist-get filter :body)))
        (vulpea-ui-collection--filter-by-body matched body)
      matched)))

(defun vulpea-ui-collection--paths-matching-body (paths regexp)
  "Return the subset of PATHS whose content matches REGEXP.
Uses ripgrep in chunks when available (so the argument list stays
within limits on large collections), otherwise searches from Emacs,
which is slower but always works."
  (if (executable-find "rg")
      (let (matching)
        (dolist (chunk (seq-partition paths 400))
          (with-temp-buffer
            (apply #'call-process "rg" nil t nil
                   "--files-with-matches" "--no-messages"
                   "--regexp" regexp chunk)
            (setq matching
                  (nconc matching
                         (split-string (buffer-string) "\n" t)))))
        matching)
    (seq-filter (lambda (path)
                  (when (file-readable-p path)
                    (with-temp-buffer
                      (insert-file-contents path)
                      (goto-char (point-min))
                      (re-search-forward regexp nil t))))
                paths)))

(defun vulpea-ui-collection--filter-by-body (notes regexp)
  "Keep the NOTES whose file content matches REGEXP.
Matching is at the file level: a heading note matches when its file
does."
  (let ((matching (make-hash-table :test 'equal)))
    (dolist (path (vulpea-ui-collection--paths-matching-body
                   (seq-uniq (mapcar #'vulpea-note-path notes))
                   regexp))
      (puthash path t matching))
    (seq-filter (lambda (note)
                  (gethash (vulpea-note-path note) matching))
                notes)))

;;;; Columns

(defconst vulpea-ui-collection--columns
  '((title "Title" 48)
    (context "Context" 36)
    (tags "Tags" 24)
    (meta nil 14)
    (property nil 14)
    (fn nil 14)
    (todo "Todo" 8)
    (priority "Pri" 4)
    (scheduled "Scheduled" 10)
    (deadline "Deadline" 10)
    (created "Created" 10)
    (modified "Modified" 10)
    (links "Links" 6)
    (backlinks "Backlinks" 9)
    (aliases "Aliases" 20)
    (file "File" 20))
  "Column defaults: (ID NAME WIDTH) per column type.
A nil NAME means the column is named after its key (meta and
property columns) or its explicit name (computed columns).")

(defun vulpea-ui-collection--normalize-column (col)
  "Normalize column descriptor COL into a plist.
COL is a symbol from `vulpea-ui-collection--columns', or a list
\(SYMBOL [KEY] [KEYWORD VALUE]...) where KEY names the field for meta
and property columns and the keywords :name and :width override the
defaults.  A computed column is (fn NAME FUNCTION [KEYWORD VALUE]...):
FUNCTION is called with each note and returns the cell (a string, or
any value, formatted; nil for an empty cell).
The result is a plist with :id, :key, :name, :width and, for computed
columns, :function."
  (let* ((col (if (listp col) col (list col)))
         (id (car col))
         (key (when (and (cdr col) (not (keywordp (cadr col))))
                (cadr col)))
         (fn (when (eq id 'fn) (nth 2 col)))
         (overrides (cond (fn (nthcdr 3 col))
                          (key (cddr col))
                          (t (cdr col))))
         (defaults (alist-get id vulpea-ui-collection--columns))
         (name (or (plist-get overrides :name)
                   (car defaults)
                   key
                   (capitalize (symbol-name id))))
         (width (or (plist-get overrides :width) (cadr defaults) 12)))
    (append (list :id id :key key :name name :width width
                  :explicit-width (and (plist-member overrides :width) t))
            (when fn (list :function fn)))))

(defun vulpea-ui-collection--format-time (value)
  "Format timestamp VALUE as an ISO date string.
VALUE may be nil (empty string), a string (its date part, org
timestamp brackets stripped) or a time value (formatted as
%Y-%m-%d)."
  (cond ((null value) "")
        ((stringp value)
         (let ((s (string-trim value "[<[]+" "[]>]+")))
           (substring s 0 (min 10 (length s)))))
        (t (format-time-string "%Y-%m-%d" value))))

(defun vulpea-ui-collection--time-sort-key (value)
  "Return a sort key for timestamp VALUE, time of day included.
VALUE is what `vulpea-ui-collection--format-time' takes.  The key is
\"YYYY-MM-DD HH:MM:SS\", or \"YYYY-MM-DD\" without a time of day, so
keys compare correctly as strings and a day without a time sorts
before the same day with one.  Org brackets, weekdays and repeaters
are dropped.  A string without a date is its own key."
  (cond ((null value) "")
        ((stringp value)
         (if (string-match
              (concat "\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)"
                      "\\(?:[ T]\\(?:[[:alpha:]]+[. ]*\\)?"
                      "\\([0-9]\\{1,2\\}\\):\\([0-9]\\{2\\}\\)"
                      "\\(?::\\([0-9]\\{2\\}\\)\\)?\\)?")
              value)
             (let ((date (match-string 1 value))
                   (hour (match-string 2 value)))
               (if hour
                   (format "%s %02d:%s:%s" date (string-to-number hour)
                           (match-string 3 value)
                           (or (match-string 4 value) "00"))
                 date))
           value))
        (t (format-time-string "%Y-%m-%d %H:%M:%S" value))))

(defun vulpea-ui-collection--time-cell (value)
  "Return the cell for timestamp VALUE: its date, keyed by its time.
The cell shows `vulpea-ui-collection--format-time' and carries
`vulpea-ui-collection--time-sort-key' in the
`vulpea-ui-collection-sort-key' text property, read by
`vulpea-ui-collection--time-sorter'."
  (let ((cell (vulpea-ui-collection--format-time value)))
    (if (string-empty-p cell)
        cell
      (propertize cell 'vulpea-ui-collection-sort-key
                  (vulpea-ui-collection--time-sort-key value)))))

(defconst vulpea-ui-collection--column-faces
  '((tags . vulpea-ui-collection-tags-face)
    (context . vulpea-ui-collection-context-face)
    (file . vulpea-ui-collection-context-face)
    (aliases . vulpea-ui-collection-context-face)
    (todo . vulpea-ui-collection-todo-face)
    (priority . vulpea-ui-collection-todo-face)
    (scheduled . vulpea-ui-collection-date-face)
    (deadline . vulpea-ui-collection-date-face)
    (created . vulpea-ui-collection-date-face)
    (modified . vulpea-ui-collection-date-face))
  "Face per column id for collection cells.")

(defun vulpea-ui-collection--column-value (note col &optional ctx)
  "Return the display string for NOTE in normalized column COL.
CTX is a plist with per-refresh data; :backlinks carries the hash
table of backlink counts keyed by note id.  Secondary columns carry
the faces from `vulpea-ui-collection--column-faces'."
  (let ((value (vulpea-ui-collection--column-raw-value note col ctx))
        (face (alist-get (plist-get col :id)
                         vulpea-ui-collection--column-faces)))
    (if (string-empty-p value)
        value
      ;; the full value survives truncation as a tooltip
      (apply #'propertize value
             'help-echo (substring-no-properties value)
             (when face (list 'face face))))))

(defun vulpea-ui-collection--column-raw-value (note col ctx)
  "Return the unfaced display string for NOTE in normalized column COL.
CTX is the per-refresh data plist.  Time columns show a date and keep
the full timestamp for sorting, see `vulpea-ui-collection--time-cell'."
  (pcase (plist-get col :id)
    ('title (or (vulpea-note-title note) ""))
    ('tags (string-join (vulpea-note-tags note) " "))
    ('meta (string-join (cdr (assoc (plist-get col :key)
                                    (vulpea-note-meta note)))
                        ", "))
    ('property (or (vulpea-ui-collection--note-property
                    note (plist-get col :key))
                   ""))
    ('fn (let ((value (funcall (plist-get col :function) note)))
           (cond ((null value) "")
                 ((stringp value) value)
                 (t (format "%s" value)))))
    ('context (if (> (vulpea-note-level note) 0)
                  (string-join
                   (delq nil (cons (vulpea-note-file-title note)
                                   (vulpea-note-outline-path note)))
                   " > ")
                ""))
    ('todo (or (vulpea-note-todo note) ""))
    ('priority (let ((priority (vulpea-note-priority note)))
                 (cond ((null priority) "")
                       ((characterp priority)
                        (vulpea-ui--priority-string priority))
                       (t (format "%s" priority)))))
    ('scheduled (vulpea-ui-collection--time-cell
                 (vulpea-note-scheduled note)))
    ('deadline (vulpea-ui-collection--time-cell
                (vulpea-note-deadline note)))
    ('aliases (string-join (vulpea-note-aliases note) ", "))
    ('created (vulpea-ui-collection--time-cell
               (vulpea-note-created-at note)))
    ('modified (vulpea-ui-collection--time-cell
                (vulpea-note-modified-at note)))
    ('links (number-to-string (length (vulpea-note-links note))))
    ('backlinks (if-let* ((counts (plist-get ctx :backlinks)))
                    (number-to-string
                     (gethash (vulpea-note-id note) counts 0))
                  ""))
    ('file (file-name-nondirectory (vulpea-note-path note)))
    (_ "")))

(defun vulpea-ui-collection--numeric-sorter (index)
  "Return a sort predicate comparing entry column INDEX numerically."
  (lambda (a b)
    (< (string-to-number (aref (cadr a) index))
       (string-to-number (aref (cadr b) index)))))

(defun vulpea-ui-collection--time-sorter (index)
  "Return a sort predicate comparing time column INDEX by full timestamp.
Cells show only a date, so the comparison uses their
`vulpea-ui-collection-sort-key' property, see
`vulpea-ui-collection--time-cell'; a cell without one compares by its
text."
  (cl-flet ((key (entry)
              (let ((cell (aref (cadr entry) index)))
                (or (and (not (string-empty-p cell))
                         (get-text-property
                          0 'vulpea-ui-collection-sort-key cell))
                    cell))))
    (lambda (a b)
      (string< (key a) (key b)))))

(defun vulpea-ui-collection--todo-keywords ()
  "Return the todo keywords, todo-type ones first, then done ones.
Each group keeps the order of the keyword definitions.  Org keeps
them in buffer-local variables that only an org buffer sets, so
outside one they are computed from `org-todo-keywords' in a scratch
org buffer.  Inside one, its own keywords are used, including any
#+TODO line."
  (if (derived-mode-p 'org-mode)
      (append org-not-done-keywords org-done-keywords)
    (with-temp-buffer
      (delay-mode-hooks (org-mode))
      (append org-not-done-keywords org-done-keywords))))

(defun vulpea-ui-collection--todo-sorter (index)
  "Return a sort predicate comparing todo column INDEX in org order.
Todo-type states come first and done states after them, each in
keyword order; unknown states come after the known ones, empty cells
last.  The keywords are looked up on first use, in the buffer being
sorted, see `vulpea-ui-collection--todo-keywords'."
  (let (order loaded)
    (lambda (a b)
      (unless loaded
        (setq order (vulpea-ui-collection--todo-keywords)
              loaded t))
      (cl-flet ((rank (entry)
                  (let ((state (aref (cadr entry) index)))
                    (cond ((string-empty-p state) most-positive-fixnum)
                          ((seq-position order state #'string=))
                          (t (1- most-positive-fixnum))))))
        (< (rank a) (rank b))))))

(defun vulpea-ui-collection--column-width (col index entries)
  "Return the width for normalized COL, the column at ENTRIES' INDEX.
Without ENTRIES, or when COL carries an explicit width, the declared
width is used as-is; otherwise the column is fitted to its longest
cell, with the declared width acting as a cap and the header always
fitting."
  (let ((width (plist-get col :width)))
    (if (or (plist-get col :explicit-width) (null entries))
        width
      (let ((longest 0))
        (dolist (entry entries)
          (setq longest (max longest
                             (string-width (aref (cadr entry) index)))))
        (min width
             (max (+ (string-width (plist-get col :name)) 2)
                  (1+ longest)))))))

(defun vulpea-ui-collection--format (columns &optional entries)
  "Build `tabulated-list-format' for COLUMNS.
A one-character mark column is prepended; count columns sort
numerically, todo states in keyword order, time columns by their full
timestamp, everything else as strings.  With ENTRIES, columns
without an explicit width are fitted to their content."
  (apply #'vector
         (list "" 1 nil)
         (seq-map-indexed
          (lambda (col idx)
            (let ((col (vulpea-ui-collection--normalize-column col)))
              (list (plist-get col :name)
                    (vulpea-ui-collection--column-width col (1+ idx) entries)
                    (pcase (plist-get col :id)
                      ((or 'links 'backlinks)
                       (vulpea-ui-collection--numeric-sorter (1+ idx)))
                      ('todo (vulpea-ui-collection--todo-sorter (1+ idx)))
                      ((or 'created 'modified 'scheduled 'deadline)
                       (vulpea-ui-collection--time-sorter (1+ idx)))
                      (_ t)))))
          columns)))

(defun vulpea-ui-collection--entry (note cols marked ctx)
  "Build the tabulated-list entry for NOTE.
COLS are normalized columns, MARKED the hash table of marked note
ids, CTX the per-refresh data plist.  Every cell of a marked row is
layered with `vulpea-ui-collection-marked-face'."
  (let* ((id (vulpea-note-id note))
         (marked-p (gethash id marked))
         (vec (apply #'vector
                     (if marked-p "*" " ")
                     (mapcar (lambda (col)
                               (vulpea-ui-collection--column-value
                                note col ctx))
                             cols))))
    (when marked-p
      (dotimes (i (length vec))
        (let ((cell (copy-sequence (aref vec i))))
          (add-face-text-property 0 (length cell)
                                  'vulpea-ui-collection-marked-face
                                  t cell)
          (aset vec i cell))))
    (list id vec)))

(defun vulpea-ui-collection--entries (notes columns marked ctx)
  "Build tabulated-list entries for NOTES with COLUMNS.
MARKED is the hash table of marked note ids; CTX carries per-refresh
data for `vulpea-ui-collection--column-value'.  Each entry is keyed by
the note id."
  (let ((cols (mapcar #'vulpea-ui-collection--normalize-column columns)))
    (mapcar (lambda (note)
              (vulpea-ui-collection--entry note cols marked ctx))
            notes)))

;;;; Mode

(defvar vulpea-ui-collection-mark-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "m") #'vulpea-ui-collection-mark-regexp)
    (define-key map (kbd "t") #'vulpea-ui-collection-mark-by-tag)
    map)
  "Keymap for bulk marking in `vulpea-ui-collection-mode'.")

(defvar vulpea-ui-collection-column-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "a") #'vulpea-ui-collection-add-column)
    (define-key map (kbd "k") #'vulpea-ui-collection-remove-column)
    map)
  "Keymap for column management in `vulpea-ui-collection-mode'.")

(defvar vulpea-ui-collection-filter-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "t") #'vulpea-ui-collection-filter-by-tag)
    (define-key map (kbd "T") #'vulpea-ui-collection-filter-exclude-tag)
    (define-key map (kbd "L") #'vulpea-ui-collection-filter-by-links)
    (define-key map (kbd "s") #'vulpea-ui-collection-filter-by-title)
    (define-key map (kbd "g") #'vulpea-ui-collection-filter-by-body)
    (define-key map (kbd "d") #'vulpea-ui-collection-filter-by-directory)
    (define-key map (kbd "m") #'vulpea-ui-collection-filter-by-meta)
    (define-key map (kbd "p") #'vulpea-ui-collection-filter-by-property)
    (define-key map (kbd "l") #'vulpea-ui-collection-filter-by-level)
    (define-key map (kbd "k") #'vulpea-ui-collection-filter-remove-condition)
    (define-key map (kbd "/") #'vulpea-ui-collection-filter-clear)
    map)
  "Keymap for filter refinement in `vulpea-ui-collection-mode'.")

(defvar vulpea-ui-collection-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'vulpea-ui-collection-visit)
    (define-key map (kbd "o") #'vulpea-ui-collection-visit-other-window)
    (define-key map (kbd "C-o") #'vulpea-ui-collection-preview)
    (define-key map (kbd "SPC") #'vulpea-ui-collection-show-row)
    (define-key map (kbd "m") #'vulpea-ui-collection-mark)
    (define-key map (kbd "u") #'vulpea-ui-collection-unmark)
    (define-key map (kbd "U") #'vulpea-ui-collection-unmark-all)
    (define-key map (kbd "t") #'vulpea-ui-collection-toggle-marks)
    (define-key map (kbd "+") #'vulpea-ui-collection-add-tag)
    (define-key map (kbd "-") #'vulpea-ui-collection-remove-tag)
    (define-key map (kbd "e") #'vulpea-ui-collection-quick-edit)
    (define-key map (kbd "E") #'vulpea-ui-collection-remove-meta)
    (define-key map (kbd "T") #'vulpea-ui-collection-set-todo)
    (define-key map (kbd "D") #'vulpea-ui-collection-delete)
    (define-key map (kbd "x") #'vulpea-ui-collection-apply)
    (define-key map (kbd "y") #'vulpea-ui-collection-copy-links)
    (define-key map (kbd "Y") #'vulpea-ui-collection-export)
    (define-key map (kbd "d") #'vulpea-ui-collection-dired)
    (define-key map (kbd "Z") #'vulpea-ui-collection-undo)
    (define-key map (kbd "G") #'vulpea-ui-collection-group-by)
    (define-key map (kbd "=") #'vulpea-ui-collection-narrow-at-point)
    (define-key map (kbd "w") #'vulpea-ui-collection-save-view)
    (define-key map (kbd "g") #'vulpea-ui-collection-refresh)
    (define-key map (kbd "/") vulpea-ui-collection-filter-map)
    (define-key map (kbd "c") vulpea-ui-collection-column-map)
    (define-key map (kbd "%") vulpea-ui-collection-mark-map)
    (define-key map (kbd "?") #'vulpea-ui-collection-menu)
    map)
  "Keymap for `vulpea-ui-collection-mode'.")

(define-derived-mode vulpea-ui-collection-mode tabulated-list-mode
  "vulpea-collection"
  "Major mode for vulpea collection views.
An Airtable-like table over a filtered set of notes: sortable columns,
dired-style marks and bulk actions on the selection.
\\{vulpea-ui-collection-mode-map}"
  :group 'vulpea-ui
  (setq-local vulpea-ui-collection--marked (make-hash-table :test 'equal))
  (setq-local vulpea-ui-collection--note-table
              (make-hash-table :test 'equal))
  (setq-local mode-line-process
              '((:eval (vulpea-ui-collection--mode-line-info))))
  (hl-line-mode 1)
  (setq-local revert-buffer-function
              (lambda (&rest _) (vulpea-ui-collection-refresh)))
  (setq-local bookmark-make-record-function
              #'vulpea-ui-collection--bookmark-record)
  (add-hook 'window-buffer-change-functions
            #'vulpea-ui-collection--on-displayed nil t)
  (when (boundp 'vulpea-db-updated-functions)
    (add-hook 'vulpea-db-updated-functions
              #'vulpea-ui-collection--on-db-updated))
  (when (boundp 'vulpea-db-worker-done-functions)
    (add-hook 'vulpea-db-worker-done-functions
              #'vulpea-ui-collection--on-worker-done)))

(defvar-local vulpea-ui-collection--aggregates nil
  "Cached aggregate summary for the current entries, or nil.
Computed once per refresh so the mode line does not recompute it on
every redisplay.")

(defun vulpea-ui-collection--aggregates (notes columns)
  "Return a summary of numeric meta columns over NOTES, or nil.
For every meta column of COLUMNS whose non-empty values all parse as
numbers, the average is reported - the summary row for e.g. a rating
column."
  (let (parts)
    (dolist (col (mapcar #'vulpea-ui-collection--normalize-column columns))
      (when (eq (plist-get col :id) 'meta)
        (let* ((key (plist-get col :key))
               (values (delq nil
                             (mapcar (lambda (note)
                                       (vulpea-note-meta-get note key))
                                     notes)))
               (numbers (mapcar (lambda (value)
                                  (and (string-match-p
                                        "\\`-?[0-9]+\\(\\.[0-9]+\\)?\\'"
                                        value)
                                       (string-to-number value)))
                                values)))
          (when (and numbers (not (memq nil numbers)))
            (push (format "%s avg %.1f" key
                          (/ (apply #'+ numbers)
                             (float (length numbers))))
                  parts)))))
    (when parts (string-join (nreverse parts) ", "))))

(defvar-local vulpea-ui-collection--total nil
  "Total number of notes in the collection, captured at refresh.")

(defun vulpea-ui-collection--mode-line-info ()
  "Return the mode line suffix: counts, filter and aggregates.
The total appears only when the filter actually narrows, so an
unfiltered view reads :4231, a narrowed one :142/4231."
  (let ((notes (length tabulated-list-entries))
        (marked (hash-table-count vulpea-ui-collection--marked))
        (filter (vulpea-ui-collection--filter-description
                 (plist-get vulpea-ui-collection--view :filter))))
    (concat (if (and vulpea-ui-collection--total
                     (/= vulpea-ui-collection--total notes))
                (format ":%d/%d" notes vulpea-ui-collection--total)
              (format ":%d" notes))
            (when (> marked 0) (format " (%d marked)" marked))
            (unless (string-empty-p filter)
              (concat " [" (truncate-string-to-width filter 40 nil nil "...")
                      "]"))
            (when vulpea-ui-collection--aggregates
              (concat " {" vulpea-ui-collection--aggregates "}")))))

(defun vulpea-ui-collection--context (columns)
  "Compute per-refresh context data needed by COLUMNS.
Backlink counts are fetched with a single grouped query only when a
backlinks column is present."
  (when (and (seq-some (lambda (col)
                         (eq (plist-get
                              (vulpea-ui-collection--normalize-column col)
                              :id)
                             'backlinks))
                       columns)
             (fboundp 'vulpea-db-query-backlink-counts))
    (list :backlinks (vulpea-db-query-backlink-counts
                      (vulpea-ui--link-types-query-arg)))))

(defvar-local vulpea-ui-collection--adaptive-columns nil
  "Columns derived at the last refresh for a view without :columns.")

(defun vulpea-ui-collection--adaptive-columns (notes &optional filter)
  "Derive default columns from NOTES: only columns the data can fill.
Title and the backlink count always show; context appears when
heading-level notes are present, tags and todo when some note
carries them.  Every meta and property key FILTER conditions on gets
a column, so a view filtered by a field shows that field."
  (append '(title)
          (when (seq-some (lambda (note) (> (vulpea-note-level note) 0))
                          notes)
            '(context))
          (mapcar (lambda (key) (list 'meta key))
                  (seq-uniq (mapcar #'car (plist-get filter :meta))))
          (mapcar (lambda (key) (list 'property key))
                  (seq-uniq (mapcar #'car (plist-get filter :properties))
                            #'string-equal-ignore-case))
          (when (seq-some #'vulpea-note-tags notes) '(tags))
          (when (seq-some #'vulpea-note-todo notes) '(todo))
          '(backlinks)))

(defun vulpea-ui-collection--view-columns ()
  "Return the column descriptors of the current view.
A view without :columns falls back to
`vulpea-ui-collection-default-columns'; with the `adaptive' default
the columns derived at the last refresh apply."
  (or (plist-get vulpea-ui-collection--view :columns)
      (if (eq vulpea-ui-collection-default-columns 'adaptive)
          (or vulpea-ui-collection--adaptive-columns '(title backlinks))
        vulpea-ui-collection-default-columns)))

(defvar-local vulpea-ui-collection--computed-widths nil
  "Alist of column name to last computed (auto-fitted) width.
Lets a refresh tell a hand-resized column apart from an auto-sized
one, so user adjustments survive.")

(defun vulpea-ui-collection--update-format (columns)
  "Install the fitted format for COLUMNS, keeping user width tweaks.
A column whose current width differs from the last computed one was
resized by hand (e.g. `tabulated-list-widen-current-column'); that
width is kept for as long as the column stays."
  (let* ((computed (vulpea-ui-collection--format
                    columns tabulated-list-entries))
         (fresh (mapcar (lambda (col) (cons (car col) (nth 1 col)))
                        (append computed nil))))
    (dolist (col (append computed nil))
      (when-let* ((current (seq-find (lambda (old)
                                       (equal (car old) (car col)))
                                     (append tabulated-list-format nil)))
                  (last-width (cdr (assoc (car col)
                                          vulpea-ui-collection--computed-widths))))
        (when (and (numberp (nth 1 current))
                   (/= (nth 1 current) last-width))
          (setf (nth 1 col) (nth 1 current)))))
    (setq vulpea-ui-collection--computed-widths fresh)
    ;; adaptive columns can drop the column the sort points at
    (when (and tabulated-list-sort-key
               (not (seq-some (lambda (col)
                                (equal (car col)
                                       (car tabulated-list-sort-key)))
                              (append computed nil))))
      (setq tabulated-list-sort-key nil))
    (setq tabulated-list-format computed)
    (tabulated-list-init-header)))

(defun vulpea-ui-collection--group-entries (entries group-by)
  "Group ENTRIES by the GROUP-BY column's value of their notes.
Returns the format of the variable `tabulated-list-groups': a list
of (NAME ENTRY...) with groups sorted by name and counts in the
name.  Rows with an empty value land in \"(none)\"."
  (let ((col (vulpea-ui-collection--normalize-column group-by))
        (groups (make-hash-table :test 'equal))
        names)
    (dolist (entry entries)
      (let* ((note (gethash (car entry) vulpea-ui-collection--note-table))
             (value (if note
                        (vulpea-ui-collection--column-raw-value
                         note col vulpea-ui-collection--ctx)
                      ""))
             (name (if (string-empty-p value) "(none)" value)))
        (unless (gethash name groups) (push name names))
        (puthash name (cons entry (gethash name groups)) groups)))
    (mapcar (lambda (name)
              (let ((group (nreverse (gethash name groups))))
                (cons (format "%s (%d)" name (length group)) group)))
            (sort names #'string<))))

(defun vulpea-ui-collection-group-by (column)
  "Group the view's rows by COLUMN; \"none\" ungroups.
COLUMN is a column name (interactively, with completion over the
view's columns) or a column descriptor from Lisp.  Grouping needs the
tabulated-list support that arrived in Emacs 30."
  (interactive
   (list (progn
           (unless (boundp 'tabulated-list-groups)
             (user-error "Grouping needs Emacs 30 or newer"))
           (completing-read
            "Group by (none to ungroup): "
            (cons "none"
                  (mapcar (lambda (col)
                            (plist-get
                             (vulpea-ui-collection--normalize-column col)
                             :name))
                          (vulpea-ui-collection--view-columns)))
            nil t))))
  (unless (boundp 'tabulated-list-groups)
    (user-error "Grouping needs Emacs 30 or newer"))
  (let ((descriptor
         (cond ((and (stringp column) (equal column "none")) nil)
               ((stringp column)
                (seq-find (lambda (col)
                            (equal (plist-get
                                    (vulpea-ui-collection--normalize-column
                                     col)
                                    :name)
                                   column))
                          (vulpea-ui-collection--view-columns)))
               (t column))))
    (setq vulpea-ui-collection--view
          (plist-put (copy-sequence vulpea-ui-collection--view)
                     :group-by descriptor))
    (vulpea-ui-collection-refresh)))

(defun vulpea-ui-collection-refresh ()
  "Re-query the view and re-render, keeping the marked set and point."
  (interactive)
  (let* ((notes (vulpea-ui-collection--query
                 (plist-get vulpea-ui-collection--view :filter)))
         (columns (progn
                    (when (and (eq vulpea-ui-collection-default-columns
                                   'adaptive)
                               (not (plist-get vulpea-ui-collection--view
                                               :columns)))
                      (setq vulpea-ui-collection--adaptive-columns
                            (vulpea-ui-collection--adaptive-columns
                             notes
                             (plist-get vulpea-ui-collection--view
                                        :filter))))
                    (vulpea-ui-collection--view-columns)))
         (ctx (vulpea-ui-collection--context columns)))
    (setq vulpea-ui-collection--ctx ctx)
    (setq vulpea-ui-collection--total
          (and (fboundp 'vulpea-db-count-notes)
               (ignore-errors (vulpea-db-count-notes))))
    (setq vulpea-ui-collection--aggregates
          (vulpea-ui-collection--aggregates notes columns))
    (clrhash vulpea-ui-collection--note-table)
    (dolist (note notes)
      (puthash (vulpea-note-id note) note
               vulpea-ui-collection--note-table))
    (setq tabulated-list-entries
          (vulpea-ui-collection--entries
           notes columns vulpea-ui-collection--marked ctx))
    (vulpea-ui-collection--update-format columns)
    (when (boundp 'tabulated-list-groups)
      (setq tabulated-list-groups
            (when-let* ((group-by (plist-get vulpea-ui-collection--view
                                             :group-by)))
              (vulpea-ui-collection--group-entries
               tabulated-list-entries group-by))))
    (tabulated-list-print t)
    (when (null tabulated-list-entries)
      (let ((inhibit-read-only t))
        (save-excursion
          (goto-char (point-max))
          (insert (propertize
                   (substitute-command-keys
                    (concat "No notes match this filter.  "
                            "\\[vulpea-ui-collection-filter-clear] clears it, "
                            "\\[vulpea-ui-collection-menu] lists every command."))
                   'face 'shadow)))))))

(defvar vulpea-ui-collection--db-refresh-pending nil
  "Non-nil when the database changed while the extraction worker was busy.")

(defvar-local vulpea-ui-collection--stale nil
  "Non-nil when the database changed while this buffer was not displayed.
The buffer re-queries when it is shown again instead of on every
change nobody sees.")

(defun vulpea-ui-collection--on-db-updated (_path _count)
  "Refresh visible collection buffers after database content changed.
Mirrors `vulpea-ui--on-db-updated': runs on vulpea's data-changed
hook, after the write transaction commits, so the re-query reads the
new content.  The refresh is deferred while the extraction worker is
busy (bulk syncs) and flushed once when the burst drains."
  (setq vulpea-ui-collection--db-refresh-pending t)
  (vulpea-ui-collection--flush-db-refresh))

(defun vulpea-ui-collection--on-worker-done (_path status _count)
  "Flush a deferred collection refresh when the extraction worker drains.
Mirrors `vulpea-ui--on-worker-done': with vulpea's data-changed hook
available this only flushes what `vulpea-ui-collection--on-db-updated'
marked pending; on an older vulpea, replies with STATUS `applied' or
`missing' are also the only database change signal, so they mark the
refresh pending here."
  (unless (boundp 'vulpea-db-updated-functions)
    (when (memq status '(applied missing))
      (setq vulpea-ui-collection--db-refresh-pending t)))
  (vulpea-ui-collection--flush-db-refresh))

(defun vulpea-ui-collection--flush-db-refresh ()
  "Re-query collection buffers for a pending change, unless deferred.
While the extraction worker is busy the refresh stays pending, so a
bulk sync coalesces into one refresh when the burst drains.  Buffers
not shown in any window are only marked stale - they re-query when
displayed, so a bulk sync does not run one query per hidden view."
  (when (and vulpea-ui-collection--db-refresh-pending
             (or (not (fboundp 'vulpea-db-worker-busy-p))
                 (not (vulpea-db-worker-busy-p))))
    (setq vulpea-ui-collection--db-refresh-pending nil)
    (dolist (buf (buffer-list))
      (with-current-buffer buf
        (when (derived-mode-p 'vulpea-ui-collection-mode)
          (if (get-buffer-window buf 'visible)
              (vulpea-ui-collection-refresh)
            (setq vulpea-ui-collection--stale t)))))))

(defun vulpea-ui-collection--on-displayed (window)
  "Re-query a stale collection buffer once it is shown in WINDOW.
Runs on the buffer-local `window-buffer-change-functions'; WINDOW is
nil when called outside that hook."
  (with-current-buffer (if (windowp window)
                           (window-buffer window)
                         (current-buffer))
    (when (and (derived-mode-p 'vulpea-ui-collection-mode)
               vulpea-ui-collection--stale)
      (setq vulpea-ui-collection--stale nil)
      (vulpea-ui-collection-refresh))))

;;;; Marks

(defun vulpea-ui-collection--rebuilt-row (id fallback)
  "Return a fresh entry vector for note ID, FALLBACK when it is unknown.
The row is rebuilt from the note so the marked face covers (or leaves)
every cell; FALLBACK only gets its mark cell fixed."
  (if-let* ((note (gethash id vulpea-ui-collection--note-table)))
      (cadr (vulpea-ui-collection--entry
             note
             (mapcar #'vulpea-ui-collection--normalize-column
                     (vulpea-ui-collection--view-columns))
             vulpea-ui-collection--marked
             vulpea-ui-collection--ctx))
    (let ((vec (copy-sequence fallback)))
      (aset vec 0 (if (gethash id vulpea-ui-collection--marked) "*" " "))
      vec)))

(defun vulpea-ui-collection--sync-marks ()
  "Sync all rows with the marked set and re-print the table.
Used by whole-table operations; a single mark goes through
`vulpea-ui-collection--set-mark-at-point' instead, which touches only
its own row."
  (dolist (entry tabulated-list-entries)
    (setcar (cdr entry)
            (vulpea-ui-collection--rebuilt-row (car entry) (cadr entry))))
  (tabulated-list-print t))

(defun vulpea-ui-collection--set-mark-at-point (on)
  "Set the mark of the row at point to ON, re-printing only that row.
Re-printing the whole table on every mark is unusable on large
collections, so the entry vector is swapped (marks still survive
sorting) and the buffer line is rewritten in place."
  (when-let* ((id (tabulated-list-get-id))
              (entry (assoc id tabulated-list-entries)))
    (if on
        (puthash id t vulpea-ui-collection--marked)
      (remhash id vulpea-ui-collection--marked))
    (let ((new (vulpea-ui-collection--rebuilt-row id (cadr entry)))
          (inhibit-read-only t)
          (pos (line-beginning-position)))
      (setcar (cdr entry) new)
      (delete-region pos (min (point-max) (1+ (line-end-position))))
      (goto-char pos)
      (tabulated-list-print-entry id new)
      (goto-char pos))))

(defun vulpea-ui-collection--mark-region (on)
  "Set the mark of every row the region touches to ON."
  (let ((beg (region-beginning))
        (end (region-end)))
    (deactivate-mark)
    (save-excursion
      (goto-char beg)
      (while (< (point) end)
        (when-let* ((id (tabulated-list-get-id)))
          (if on
              (puthash id t vulpea-ui-collection--marked)
            (remhash id vulpea-ui-collection--marked)))
        (forward-line 1))))
  (vulpea-ui-collection--sync-marks))

(defun vulpea-ui-collection-mark ()
  "Mark the note at point and move to the next line.
With an active region, mark every row the region touches instead."
  (interactive)
  (if (use-region-p)
      (vulpea-ui-collection--mark-region t)
    (vulpea-ui-collection--set-mark-at-point t)
    (forward-line 1)))

(defun vulpea-ui-collection-unmark ()
  "Unmark the note at point and move to the next line.
With an active region, unmark every row the region touches instead."
  (interactive)
  (if (use-region-p)
      (vulpea-ui-collection--mark-region nil)
    (vulpea-ui-collection--set-mark-at-point nil)
    (forward-line 1)))

(defun vulpea-ui-collection-mark-regexp (regexp)
  "Mark every note in the view whose title matches REGEXP."
  (interactive (list (read-regexp "Mark titles matching: ")))
  (let ((count 0))
    (dolist (entry tabulated-list-entries)
      (when-let* ((note (gethash (car entry)
                                 vulpea-ui-collection--note-table)))
        (when (string-match-p regexp (or (vulpea-note-title note) ""))
          (puthash (car entry) t vulpea-ui-collection--marked)
          (setq count (1+ count)))))
    (vulpea-ui-collection--sync-marks)
    (message "Marked %d note(s)" count)))

(defun vulpea-ui-collection-mark-by-tag (tag)
  "Mark every note in the view carrying TAG."
  (interactive
   (list (vulpea-ui-collection--read-tag "Mark notes tagged: ")))
  (let ((count 0))
    (dolist (entry tabulated-list-entries)
      (when-let* ((note (gethash (car entry)
                                 vulpea-ui-collection--note-table)))
        (when (member tag (vulpea-note-tags note))
          (puthash (car entry) t vulpea-ui-collection--marked)
          (setq count (1+ count)))))
    (vulpea-ui-collection--sync-marks)
    (message "Marked %d note(s)" count)))

(defun vulpea-ui-collection-unmark-all ()
  "Unmark all notes."
  (interactive)
  (clrhash vulpea-ui-collection--marked)
  (vulpea-ui-collection--sync-marks))

(defun vulpea-ui-collection-toggle-marks ()
  "Invert the mark of every note currently in the view."
  (interactive)
  (dolist (entry tabulated-list-entries)
    (let ((id (car entry)))
      (if (gethash id vulpea-ui-collection--marked)
          (remhash id vulpea-ui-collection--marked)
        (puthash id t vulpea-ui-collection--marked))))
  (vulpea-ui-collection--sync-marks))

(defun vulpea-ui-collection--notes-for-action ()
  "Return the notes to act on.
The marked notes when any are marked, otherwise the note at point."
  (let (notes)
    (maphash (lambda (id _)
               (when-let* ((note (gethash id
                                          vulpea-ui-collection--note-table)))
                 (push note notes)))
             vulpea-ui-collection--marked)
    (or notes
        (when-let* ((id (tabulated-list-get-id))
                    (note (gethash id vulpea-ui-collection--note-table)))
          (list note)))))

;;;; Filter refinement

(defun vulpea-ui-collection--filter-put (filter key value)
  "Return a copy of FILTER with KEY set to VALUE."
  (plist-put (copy-sequence filter) key value))

(defun vulpea-ui-collection--filter-add-to (filter key value)
  "Return a copy of FILTER with VALUE appended to the list at KEY."
  (vulpea-ui-collection--filter-put
   filter key (append (plist-get filter key) (list value))))

(defun vulpea-ui-collection--set-filter (filter)
  "Install FILTER as the current view's filter and re-query."
  (setq vulpea-ui-collection--view
        (plist-put (copy-sequence vulpea-ui-collection--view)
                   :filter filter))
  (vulpea-ui-collection-refresh))

(defun vulpea-ui-collection--current-filter ()
  "Return the current view's filter."
  (plist-get vulpea-ui-collection--view :filter))

(defun vulpea-ui-collection-filter-by-tag ()
  "Narrow the view to notes carrying one more tag."
  (interactive)
  (vulpea-ui-collection--set-filter
   (vulpea-ui-collection--filter-add-to
    (vulpea-ui-collection--current-filter)
    :tags-all (vulpea-ui-collection--read-tag "Require tag: "))))

(defun vulpea-ui-collection-filter-exclude-tag ()
  "Narrow the view to notes not carrying a tag."
  (interactive)
  (vulpea-ui-collection--set-filter
   (vulpea-ui-collection--filter-add-to
    (vulpea-ui-collection--current-filter)
    :tags-none (vulpea-ui-collection--read-tag "Exclude tag: "))))

(defun vulpea-ui-collection-filter-by-links ()
  "Narrow the view to notes linking to a note picked with `vulpea-select'."
  (interactive)
  (let ((note (vulpea-select "Links to note: " :require-match t)))
    (unless (vulpea-note-id note)
      (user-error "No note selected"))
    (vulpea-ui-collection--set-filter
     (vulpea-ui-collection--filter-add-to
      (vulpea-ui-collection--current-filter)
      :links-all (vulpea-note-id note)))))

(defvar-local vulpea-ui-collection--live-filter-timer nil
  "Pending live title filter update.
See `vulpea-ui-collection-live-filter-delay'.")

(defun vulpea-ui-collection--cancel-live-filter ()
  "Cancel the pending live title filter update, if any."
  (when vulpea-ui-collection--live-filter-timer
    (cancel-timer vulpea-ui-collection--live-filter-timer)
    (setq vulpea-ui-collection--live-filter-timer nil)))

(defun vulpea-ui-collection-filter-by-title ()
  "Narrow the view to notes whose title matches a regexp.
The table updates as you type, once typing pauses for
`vulpea-ui-collection-live-filter-delay' seconds, or only on RET when
that is nil.  Quitting the minibuffer restores the previous filter.
Empty input drops the title condition."
  (interactive)
  (let* ((buffer (current-buffer))
         (original (vulpea-ui-collection--current-filter))
         (applied (or (plist-get original :title) ""))
         (apply-input
          (lambda (input)
            (unless (equal input applied)
              (with-current-buffer buffer
                (vulpea-ui-collection--set-filter
                 (vulpea-ui-collection--filter-put
                  original :title (unless (string-empty-p input) input))))
              (setq applied input))))
         (update
          (lambda (minibuffer)
            (with-current-buffer buffer
              (setq vulpea-ui-collection--live-filter-timer nil))
            (when (buffer-live-p minibuffer)
              ;; a half-typed regexp like "[" must not kill the session
              (condition-case nil
                  (funcall apply-input
                           (with-current-buffer minibuffer
                             (minibuffer-contents-no-properties)))
                (error nil)))))
         (schedule
          (lambda (minibuffer)
            (with-current-buffer buffer
              (vulpea-ui-collection--cancel-live-filter)
              (setq vulpea-ui-collection--live-filter-timer
                    (run-with-idle-timer
                     vulpea-ui-collection-live-filter-delay nil
                     update minibuffer)))))
         (setup
          (lambda ()
            (let ((minibuffer (current-buffer)))
              (add-hook 'after-change-functions
                        (lambda (&rest _) (funcall schedule minibuffer))
                        nil t)))))
    (unwind-protect
        (condition-case nil
            (funcall apply-input
                     (minibuffer-with-setup-hook
                         (if vulpea-ui-collection-live-filter-delay
                             setup
                           #'ignore)
                       (read-string (if vulpea-ui-collection-live-filter-delay
                                        "Narrow titles (live): "
                                      "Narrow titles: ")
                                    (plist-get original :title))))
          (quit (funcall apply-input (or (plist-get original :title) ""))))
      (with-current-buffer buffer
        (vulpea-ui-collection--cancel-live-filter)))))

(defun vulpea-ui-collection-filter-by-directory ()
  "Narrow the view to notes under a directory.
An absolute directory matches as a path prefix, a relative one as a
path component.  Empty input drops the condition."
  (interactive)
  (let ((dir (read-string "Directory (absolute or relative): "
                          (plist-get (vulpea-ui-collection--current-filter)
                                     :directory))))
    (vulpea-ui-collection--set-filter
     (vulpea-ui-collection--filter-put
      (vulpea-ui-collection--current-filter)
      :directory (unless (string-empty-p dir) dir)))))

(defun vulpea-ui-collection-filter-by-body ()
  "Narrow the view to notes whose file content matches a regexp.
Matching is at the file level (a heading note matches when its file
does) and uses ripgrep when available, so plain words are the safest
input.  Empty input drops the condition."
  (interactive)
  (let ((re (read-string "Content regexp: "
                         (plist-get (vulpea-ui-collection--current-filter)
                                    :body))))
    (vulpea-ui-collection--set-filter
     (vulpea-ui-collection--filter-put
      (vulpea-ui-collection--current-filter)
      :body (unless (string-empty-p re) re)))))

(defun vulpea-ui-collection-filter-by-meta ()
  "Narrow the view on a metadata field.
Empty value means the field must merely be present."
  (interactive)
  (let* ((key (vulpea-ui-collection--read-meta-key "Meta key: "))
         (value (read-string (format "Value for %s (empty for presence): "
                                     key)))
         (filter (vulpea-ui-collection--current-filter)))
    (vulpea-ui-collection--set-filter
     (vulpea-ui-collection--filter-put
      filter :meta
      (append (plist-get filter :meta)
              (list (cons key (if (string-empty-p value) t value))))))))

(defun vulpea-ui-collection-filter-by-property ()
  "Narrow the view on a property from the notes' property drawers.
Empty value means the property must merely be present."
  (interactive)
  (let* ((key (upcase (completing-read
                       "Property: "
                       (vulpea-ui-collection--known-property-keys))))
         (value (read-string
                 (format "Value for %s (empty for presence): " key)))
         (filter (vulpea-ui-collection--current-filter)))
    (vulpea-ui-collection--set-filter
     (vulpea-ui-collection--filter-put
      filter :properties
      (append (plist-get filter :properties)
              (list (cons key (if (string-empty-p value) t value))))))))

(defun vulpea-ui-collection-filter-by-level ()
  "Narrow the view to notes of a given level.
Level 0 keeps file-level notes only; \"any\" drops the condition."
  (interactive)
  (let ((level (completing-read "Level (any, 0 for file-level, 1, ...): "
                                '("any" "0" "1" "2" "3"))))
    (vulpea-ui-collection--set-filter
     (vulpea-ui-collection--filter-put
      (vulpea-ui-collection--current-filter)
      :level (unless (equal level "any")
               (string-to-number level))))))

(defun vulpea-ui-collection--filter-conditions (filter)
  "Return an alist of condition label to (KEY . VALUE) for FILTER.
Labels match `vulpea-ui-collection--filter-description'; the cdr
identifies the condition for `vulpea-ui-collection--filter-remove'."
  (let (conditions)
    (dolist (tag (plist-get filter :tags-all))
      (push (cons (concat "#" tag) (cons :tags-all tag)) conditions))
    (dolist (tag (plist-get filter :tags-any))
      (push (cons (concat "#" tag "?") (cons :tags-any tag)) conditions))
    (dolist (tag (plist-get filter :tags-none))
      (push (cons (concat "-#" tag) (cons :tags-none tag)) conditions))
    (dolist (id (plist-get filter :links-all))
      (push (cons (concat "links:" id) (cons :links-all id)) conditions))
    (dolist (id (plist-get filter :links-any))
      (push (cons (concat "links:" id "?") (cons :links-any id))
            conditions))
    (when-let* ((level (plist-get filter :level)))
      (push (cons (format "level:%d" level) (cons :level nil)) conditions))
    (when-let* ((dir (plist-get filter :directory)))
      (push (cons (concat "dir:" dir) (cons :directory nil)) conditions))
    (when-let* ((re (plist-get filter :title)))
      (push (cons (concat "title:" re) (cons :title nil)) conditions))
    (when-let* ((re (plist-get filter :body)))
      (push (cons (concat "body:" re) (cons :body nil)) conditions))
    (when-let* ((todo (plist-get filter :todo)))
      (push (cons (concat "todo:" todo) (cons :todo nil)) conditions))
    (dolist (condition (plist-get filter :meta))
      (push (cons (if (eq (cdr condition) t)
                      (format "%s:*" (car condition))
                    (format "%s:%s" (car condition) (cdr condition)))
                  (cons :meta condition))
            conditions))
    (dolist (condition (plist-get filter :properties))
      (push (cons (vulpea-ui-collection--property-condition-label condition)
                  (cons :properties condition))
            conditions))
    (when (plist-get filter :predicate)
      (push (cons "predicate" (cons :predicate nil)) conditions))
    (when (plist-get filter :source)
      (push (cons "source" (cons :source nil)) conditions))
    (nreverse conditions)))

(defun vulpea-ui-collection--filter-remove (filter key &optional value)
  "Return a copy of FILTER without one condition.
KEY names the condition; for the list-valued keys (tags, links, meta
and properties) VALUE picks the element to drop, scalar keys are
cleared entirely."
  (pcase key
    ((or :tags-all :tags-any :tags-none :links-all :links-any :meta
         :properties)
     (vulpea-ui-collection--filter-put
      filter key (remove value (plist-get filter key))))
    (_ (vulpea-ui-collection--filter-put filter key nil))))

(defun vulpea-ui-collection-filter-remove-condition ()
  "Remove a single condition from the current filter."
  (interactive)
  (let ((conditions (vulpea-ui-collection--filter-conditions
                     (vulpea-ui-collection--current-filter))))
    (unless conditions (user-error "The filter has no conditions"))
    (let* ((label (completing-read "Remove condition: "
                                   (mapcar #'car conditions)
                                   nil t))
           (condition (cdr (assoc label conditions))))
      (vulpea-ui-collection--set-filter
       (vulpea-ui-collection--filter-remove
        (vulpea-ui-collection--current-filter)
        (car condition)
        (cdr condition))))))

(defun vulpea-ui-collection-narrow-at-point ()
  "Add a filter condition from the cell at point.
On a tags cell, require one of the note's tags; on a meta or
property cell, require that key to have the cell's value; on a todo
cell, require the state; on a context or file cell, scope to the
note's directory.  Other columns cannot narrow."
  (interactive)
  (let ((col (vulpea-ui-collection--column-at-point))
        (note (vulpea-ui-collection--note-at-point))
        (filter (vulpea-ui-collection--current-filter)))
    (unless (and col note) (user-error "Nothing to narrow by here"))
    (pcase (plist-get col :id)
      ('tags
       (let ((tags (vulpea-note-tags note)))
         (unless tags (user-error "The note has no tags"))
         (vulpea-ui-collection--set-filter
          (vulpea-ui-collection--filter-add-to
           filter :tags-all
           (if (cdr tags)
               (completing-read "Narrow to tag: " tags nil t)
             (car tags))))))
      ('meta
       (let* ((key (plist-get col :key))
              (values (vulpea-note-meta-get-list note key)))
         (unless values (user-error "The note has no %s" key))
         (vulpea-ui-collection--set-filter
          (vulpea-ui-collection--filter-put
           filter :meta
           (append (plist-get filter :meta)
                   (list (cons key
                               (if (cdr values)
                                   (completing-read
                                    (format "Narrow to %s: " key)
                                    values nil t)
                                 (car values)))))))))
      ('property
       (let* ((key (upcase (plist-get col :key)))
              (value (vulpea-ui-collection--note-property note key)))
         (unless value (user-error "The note has no %s property" key))
         (vulpea-ui-collection--set-filter
          (vulpea-ui-collection--filter-put
           filter :properties
           (append (plist-get filter :properties)
                   (list (cons key value)))))))
      ('todo
       (let ((state (vulpea-note-todo note)))
         (unless state (user-error "The note has no todo state"))
         (vulpea-ui-collection--set-filter
          (vulpea-ui-collection--filter-put filter :todo state))))
      ((or 'context 'file)
       (vulpea-ui-collection--set-filter
        (vulpea-ui-collection--filter-put
         filter :directory
         (directory-file-name
          (file-name-directory (vulpea-note-path note))))))
      (id (user-error "Cannot narrow by %s" id)))))

(defun vulpea-ui-collection-filter-clear ()
  "Drop every filter condition and show the whole collection."
  (interactive)
  (vulpea-ui-collection--set-filter nil))

;;;; Column management

(defun vulpea-ui-collection--known-meta-keys ()
  "Return the metadata keys present on the notes currently in the view."
  (let (keys)
    (maphash (lambda (_ note)
               (dolist (item (vulpea-note-meta note))
                 (push (car item) keys)))
             vulpea-ui-collection--note-table)
    (seq-uniq keys)))

(defun vulpea-ui-collection--known-property-keys ()
  "Return the property keys present on the notes currently in the view."
  (let (keys)
    (maphash (lambda (_ note)
               (dolist (item (vulpea-note-properties note))
                 (push (car item) keys)))
             vulpea-ui-collection--note-table)
    (seq-uniq keys)))

(defun vulpea-ui-collection--available-columns ()
  "Return an alist of column display name to column descriptor.
Built-in columns plus a meta:KEY column for every metadata key and a
prop:KEY column for every property key found on the notes currently
in the view."
  (append
   (mapcar (lambda (id) (cons (symbol-name id) id))
           '(title context tags todo priority scheduled deadline
             created modified links backlinks aliases file))
   (mapcar (lambda (key) (cons (format "meta:%s" key) (list 'meta key)))
           (vulpea-ui-collection--known-meta-keys))
   (mapcar (lambda (key) (cons (format "prop:%s" key) (list 'property key)))
           (vulpea-ui-collection--known-property-keys))))

(defun vulpea-ui-collection--set-columns (columns)
  "Install COLUMNS on the current view and re-render.
The sort key is dropped when it points at a column that is gone."
  (setq vulpea-ui-collection--view
        (plist-put (copy-sequence vulpea-ui-collection--view)
                   :columns columns))
  (setq tabulated-list-format (vulpea-ui-collection--format columns))
  (when (and tabulated-list-sort-key
             (not (seq-some
                   (lambda (col)
                     (equal (car tabulated-list-sort-key)
                            (plist-get
                             (vulpea-ui-collection--normalize-column col)
                             :name)))
                   columns)))
    (setq tabulated-list-sort-key nil))
  (tabulated-list-init-header)
  (vulpea-ui-collection-refresh))

(defun vulpea-ui-collection-add-column (column)
  "Append COLUMN to the current view.
Interactively, complete over the built-in columns and the meta and
property keys of the notes in the view; free input is treated as a
meta key, or as a property key when it starts with prop:."
  (interactive
   (list (let* ((available (vulpea-ui-collection--available-columns))
                (name (completing-read "Add column: " available)))
           (cond ((cdr (assoc name available)))
                 ((string-prefix-p "prop:" name)
                  (list 'property (string-remove-prefix "prop:" name)))
                 (t (list 'meta (string-remove-prefix "meta:" name)))))))
  (vulpea-ui-collection--set-columns
   (append (vulpea-ui-collection--view-columns) (list column))))

(defun vulpea-ui-collection-remove-column (name)
  "Remove the column named NAME from the current view."
  (interactive
   (list (completing-read
          "Remove column: "
          (mapcar (lambda (col)
                    (plist-get (vulpea-ui-collection--normalize-column col)
                               :name))
                  (vulpea-ui-collection--view-columns))
          nil t)))
  (vulpea-ui-collection--set-columns
   (seq-remove
    (lambda (col)
      (equal (plist-get (vulpea-ui-collection--normalize-column col) :name)
             name))
    (vulpea-ui-collection--view-columns))))

;;;; Actions

(defvar-local vulpea-ui-collection--undo nil
  "One-level undo record for the last batch edit in this buffer.
A plist with :description and :thunk; the thunk replays the inverse
operation.  Deleting files clears it - that cannot be undone.")

(defun vulpea-ui-collection--record-undo (description thunk)
  "Remember THUNK as the inverse of the batch edit DESCRIPTION."
  (setq vulpea-ui-collection--undo
        (list :description description :thunk thunk)))

(defun vulpea-ui-collection-undo ()
  "Undo the last batch edit made from this buffer (one level)."
  (interactive)
  (let ((record vulpea-ui-collection--undo))
    (unless record (user-error "Nothing to undo"))
    (setq vulpea-ui-collection--undo nil)
    (funcall (plist-get record :thunk))
    (message "Undone: %s" (plist-get record :description))
    (vulpea-ui-collection-refresh)))

(defun vulpea-ui-collection--meta-restore-thunk (notes key)
  "Return a thunk restoring KEY's current values on NOTES.
Captured before a batch edit; calling the thunk writes the old
values back, removing the key where it was absent."
  (let ((old (mapcar (lambda (note)
                       (cons note (vulpea-note-meta-get-list note key)))
                     notes)))
    (lambda ()
      (dolist (item old)
        (let ((note (car item))
              (values (cdr item)))
          (if values
              (vulpea-meta-set note key
                               (if (cdr values) values (car values)))
            (vulpea-meta-remove note key)))))))

(defun vulpea-ui-collection--require (fn)
  "Signal a user error unless FN is available in this vulpea."
  (unless (fboundp fn)
    (user-error "This vulpea has no `%s' (need a newer vulpea)" fn)))

(defun vulpea-ui-collection--read-tag (prompt)
  "Read a tag with PROMPT, completing over known tags when possible."
  (let ((tags (when (fboundp 'vulpea-db-query-tags)
                (ignore-errors (vulpea-db-query-tags)))))
    (completing-read prompt tags)))

(defun vulpea-ui-collection--read-meta-key (prompt)
  "Read a meta key with PROMPT, completing over the selection's keys."
  (let ((keys (seq-uniq
               (mapcan (lambda (note)
                         (mapcar #'car (vulpea-note-meta note)))
                       (vulpea-ui-collection--notes-for-action)))))
    (completing-read prompt keys)))

(defun vulpea-ui-collection--read-function (prompt)
  "Read the name of an existing function with PROMPT."
  (intern (completing-read prompt obarray #'fboundp t)))

(defun vulpea-ui-collection--confirm (action notes)
  "Ask before applying ACTION to NOTES; return non-nil to proceed.
ACTION is the leading part of the question, e.g. \"Add tag x to\".
The prompt lists the affected notes so a bulk edit is never a
surprise; a single-note edit applies without asking."
  (or (null (cdr notes))
      (yes-or-no-p
       (format "%s %d note(s) (%s%s)? "
               action
               (length notes)
               (string-join
                (seq-take (mapcar #'vulpea-note-title notes) 5) ", ")
               (if (> (length notes) 5) ", ..." "")))))

(defun vulpea-ui-collection-add-tag ()
  "Add a tag to the marked notes (or the note at point)."
  (interactive)
  (vulpea-ui-collection--require 'vulpea-tags-batch-add)
  (let ((notes (vulpea-ui-collection--notes-for-action)))
    (unless notes (user-error "No notes selected"))
    (let ((tag (vulpea-ui-collection--read-tag "Add tag: ")))
      (when (vulpea-ui-collection--confirm
             (format "Add tag %s to" tag) notes)
        (let ((affected (seq-remove
                         (lambda (note) (member tag (vulpea-note-tags note)))
                         notes)))
          (vulpea-tags-batch-add notes tag)
          (vulpea-ui-collection--record-undo
           (format "add tag %s" tag)
           (lambda ()
             (when affected (vulpea-tags-batch-remove affected tag)))))
        (message "Added tag %s to %d note(s)" tag (length notes))
        (vulpea-ui-collection-refresh)))))

(defun vulpea-ui-collection-remove-tag ()
  "Remove a tag from the marked notes (or the note at point)."
  (interactive)
  (vulpea-ui-collection--require 'vulpea-tags-batch-remove)
  (let ((notes (vulpea-ui-collection--notes-for-action)))
    (unless notes (user-error "No notes selected"))
    (let ((tag (completing-read
                "Remove tag: "
                (seq-uniq (mapcan (lambda (note)
                                    (copy-sequence (vulpea-note-tags note)))
                                  notes)))))
      (when (vulpea-ui-collection--confirm
             (format "Remove tag %s from" tag) notes)
        (let ((affected (seq-filter
                         (lambda (note) (member tag (vulpea-note-tags note)))
                         notes)))
          (vulpea-tags-batch-remove notes tag)
          (vulpea-ui-collection--record-undo
           (format "remove tag %s" tag)
           (lambda ()
             (when affected (vulpea-tags-batch-add affected tag)))))
        (message "Removed tag %s from %d note(s)" tag (length notes))
        (vulpea-ui-collection-refresh)))))

(defun vulpea-ui-collection-set-meta ()
  "Set a metadata field on the marked notes (or the note at point)."
  (interactive)
  (vulpea-ui-collection--require 'vulpea-meta-batch-set)
  (let ((notes (vulpea-ui-collection--notes-for-action)))
    (unless notes (user-error "No notes selected"))
    (let* ((key (vulpea-ui-collection--read-meta-key "Set meta key: "))
           (value (read-string (format "Value for %s: " key))))
      (when (vulpea-ui-collection--confirm
             (format "Set %s to %s on" key value) notes)
        (let ((undo (vulpea-ui-collection--meta-restore-thunk notes key)))
          (vulpea-meta-batch-set notes key value)
          (vulpea-ui-collection--record-undo
           (format "set %s" key) undo))
        (message "Set %s on %d note(s)" key (length notes))
        (vulpea-ui-collection-refresh)))))

(defun vulpea-ui-collection--column-at-point ()
  "Return the normalized descriptor of the view column at point, if any.
Uses the column name that `tabulated-list-mode' stamps on every cell."
  (when-let* ((name (get-text-property (point)
                                       'tabulated-list-column-name)))
    (seq-find (lambda (col) (equal (plist-get col :name) name))
              (mapcar #'vulpea-ui-collection--normalize-column
                      (vulpea-ui-collection--view-columns)))))

(defun vulpea-ui-collection--edit-tags-at-point ()
  "Rewrite the tags of the note at point, prefilled with the current ones."
  (vulpea-ui-collection--require 'vulpea-tags-set)
  (let ((note (vulpea-ui-collection--note-at-point)))
    (unless note (user-error "No note at point"))
    (let ((tags (completing-read-multiple
                 "Tags: "
                 (when (fboundp 'vulpea-db-query-tags)
                   (ignore-errors (vulpea-db-query-tags)))
                 nil nil
                 (string-join (vulpea-note-tags note) ","))))
      (let ((old (vulpea-note-tags note)))
        (apply #'vulpea-tags-set note tags)
        (vulpea-ui-collection--record-undo
         (format "tags of %s" (vulpea-note-title note))
         (lambda () (apply #'vulpea-tags-set note old))))
      (message "Set tags of %s" (vulpea-note-title note))
      (vulpea-ui-collection-refresh))))

(defun vulpea-ui-collection--edit-meta (key)
  "Read a value for meta KEY and set it on the selection.
The prompt is prefilled from the note at point."
  (vulpea-ui-collection--require 'vulpea-meta-batch-set)
  (let ((notes (vulpea-ui-collection--notes-for-action)))
    (unless notes (user-error "No notes selected"))
    (let ((value (read-string
                  (format "Value for %s: " key)
                  (when-let* ((note (vulpea-ui-collection--note-at-point)))
                    (vulpea-note-meta-get note key)))))
      (when (vulpea-ui-collection--confirm
             (format "Set %s to %s on" key value) notes)
        (let ((undo (vulpea-ui-collection--meta-restore-thunk notes key)))
          (vulpea-meta-batch-set notes key value)
          (vulpea-ui-collection--record-undo
           (format "set %s" key) undo))
        (message "Set %s on %d note(s)" key (length notes))
        (vulpea-ui-collection-refresh)))))

(defun vulpea-ui-collection--note-set-property (note key value)
  "Set property KEY to VALUE in NOTE's property drawer and save.
VALUE nil or empty removes the property.  Works for file-level notes
\(the drawer before the first heading) and heading notes alike."
  (with-current-buffer (find-file-noselect (vulpea-note-path note))
    (org-with-wide-buffer
     (vulpea-ui-collection--goto-entry note)
     (if (or (null value) (string-empty-p value))
         (org-entry-delete (point) key)
       (org-entry-put (point) key value)))
    (save-buffer)))

(defun vulpea-ui-collection--edit-property (key)
  "Read a value for property KEY and set it on the selection.
The prompt is prefilled from the note at point; empty input removes
the property.  Undoable with \\[vulpea-ui-collection-undo]."
  (let ((notes (vulpea-ui-collection--notes-for-action)))
    (unless notes (user-error "No notes selected"))
    (let ((value (read-string
                  (format "Value for %s (empty to remove): " key)
                  (when-let* ((note (vulpea-ui-collection--note-at-point)))
                    (vulpea-ui-collection--note-property note key)))))
      (when (vulpea-ui-collection--confirm
             (if (string-empty-p value)
                 (format "Remove %s from" key)
               (format "Set %s to %s on" key value))
             notes)
        (let ((old (mapcar (lambda (note)
                             (cons note (vulpea-ui-collection--note-property
                                         note key)))
                           notes)))
          (dolist (note notes)
            (vulpea-ui-collection--note-set-property note key value))
          (vulpea-ui-collection--record-undo
           (format "set %s" key)
           (lambda ()
             (dolist (item old)
               (vulpea-ui-collection--note-set-property
                (car item) key (cdr item))))))
        (message "Set %s on %d note(s)" key (length notes))
        (vulpea-ui-collection-refresh)))))

(defun vulpea-ui-collection-quick-edit ()
  "Edit the field of the column at point.
On the tags column, rewrite the tags of the note at point with
completion, prefilled.  On a meta or property column, read a value
for that key - prefilled from the note at point - and set it on the
selection.  Anywhere else, fall back to
`vulpea-ui-collection-set-meta'."
  (interactive)
  (let ((col (vulpea-ui-collection--column-at-point)))
    (pcase (plist-get col :id)
      ('tags (vulpea-ui-collection--edit-tags-at-point))
      ('meta (vulpea-ui-collection--edit-meta (plist-get col :key)))
      ('property (vulpea-ui-collection--edit-property
                  (plist-get col :key)))
      (_ (vulpea-ui-collection-set-meta)))))

(defun vulpea-ui-collection-remove-meta ()
  "Remove a metadata field from the marked notes (or the note at point)."
  (interactive)
  (vulpea-ui-collection--require 'vulpea-meta-batch-remove)
  (let ((notes (vulpea-ui-collection--notes-for-action)))
    (unless notes (user-error "No notes selected"))
    (let ((key (vulpea-ui-collection--read-meta-key "Remove meta key: ")))
      (when (vulpea-ui-collection--confirm
             (format "Remove %s from" key) notes)
        (let ((undo (vulpea-ui-collection--meta-restore-thunk notes key)))
          (vulpea-meta-batch-remove notes key)
          (vulpea-ui-collection--record-undo
           (format "remove %s" key) undo))
        (message "Removed %s from %d note(s)" key (length notes))
        (vulpea-ui-collection-refresh)))))

(defun vulpea-ui-collection--goto-entry (note)
  "Move point to NOTE's entry in the current (widened) org buffer.
The entry is found by its ID: the stored position goes stale as soon
as an earlier edit in a batch touched the same file.  Falls back to
the stored position when the ID is not in the buffer."
  (goto-char (or (org-find-property "ID" (vulpea-note-id note))
                 (vulpea-note-pos note))))

(defun vulpea-ui-collection--note-set-todo (note state)
  "Set NOTE's todo STATE in its file and save.
STATE nil or empty clears the state.  Only heading-level notes can
carry one; returns non-nil when the note was updated."
  (when (> (vulpea-note-level note) 0)
    (with-current-buffer (find-file-noselect (vulpea-note-path note))
      (org-with-wide-buffer
       (vulpea-ui-collection--goto-entry note)
       (org-todo (if (or (null state) (string-empty-p state))
                     'none
                   state)))
      (save-buffer))
    t))

(defun vulpea-ui-collection-set-todo ()
  "Set a todo state on the selection's heading-level notes.
File-level notes cannot carry a state and are skipped.  The state is
read with completion over the todo keywords, see
`vulpea-ui-collection--todo-keywords'; empty input clears it.
Undoable with \\[vulpea-ui-collection-undo]."
  (interactive)
  (let* ((notes (vulpea-ui-collection--notes-for-action))
         (headings (seq-filter (lambda (note)
                                 (> (vulpea-note-level note) 0))
                               notes)))
    (unless headings (user-error "No heading-level notes selected"))
    (let ((state (completing-read "Todo state (empty to clear): "
                                  (vulpea-ui-collection--todo-keywords))))
      (when (vulpea-ui-collection--confirm
             (if (string-empty-p state)
                 "Clear the todo state of"
               (format "Set todo %s on" state))
             headings)
        (let ((old (mapcar (lambda (note)
                             (cons note (vulpea-note-todo note)))
                           headings)))
          (dolist (note headings)
            (vulpea-ui-collection--note-set-todo note state))
          (vulpea-ui-collection--record-undo
           "set todo state"
           (lambda ()
             (dolist (item old)
               (vulpea-ui-collection--note-set-todo
                (car item) (cdr item))))))
        (when (< (length headings) (length notes))
          (message "Skipped %d file-level note(s)"
                   (- (length notes) (length headings))))
        (vulpea-ui-collection-refresh)))))

(defun vulpea-ui-collection-delete ()
  "Delete the files of the marked file-level notes, with confirmation.
Heading-level notes are skipped; deleting a heading in place is not
supported yet.  The database is updated immediately when vulpea's sync
machinery is available, otherwise the file watcher picks the removal
up on its own."
  (interactive)
  (let* ((notes (vulpea-ui-collection--notes-for-action))
         (files (seq-filter (lambda (note)
                              (= 0 (vulpea-note-level note)))
                            notes))
         (skipped (- (length notes) (length files))))
    (unless files (user-error "No file-level notes selected"))
    (when (yes-or-no-p
           (format "Delete %d note file(s) (%s)? "
                   (length files)
                   (string-join
                    (seq-take (mapcar #'vulpea-note-title files) 5)
                    ", ")))
      (dolist (note files)
        (let ((path (vulpea-note-path note)))
          (delete-file path)
          (when (fboundp 'vulpea-db-sync--handle-removed-file)
            (vulpea-db-sync--handle-removed-file path))
          (remhash (vulpea-note-id note) vulpea-ui-collection--marked)))
      (setq vulpea-ui-collection--undo nil)
      (when (> skipped 0)
        (message "Skipped %d heading-level note(s)" skipped))
      (vulpea-ui-collection-refresh))))

(defun vulpea-ui-collection-apply ()
  "Apply a function to the marked notes (or the note at point).
The function is called once with the list of selected notes."
  (interactive)
  (let ((notes (vulpea-ui-collection--notes-for-action)))
    (unless notes (user-error "No notes selected"))
    (let ((fn (vulpea-ui-collection--read-function "Apply function: ")))
      (funcall fn notes)
      (vulpea-ui-collection-refresh))))

(defun vulpea-ui-collection--notes-for-export ()
  "Return the notes to copy or export.
The marked notes when any are marked, otherwise every note in the
view, in display order."
  (let ((marked (delq nil
                      (mapcar (lambda (entry)
                                (when (gethash (car entry)
                                               vulpea-ui-collection--marked)
                                  (gethash (car entry)
                                           vulpea-ui-collection--note-table)))
                              tabulated-list-entries))))
    (or marked
        (delq nil
              (mapcar (lambda (entry)
                        (gethash (car entry)
                                 vulpea-ui-collection--note-table))
                      tabulated-list-entries)))))

(defun vulpea-ui-collection--link-string (note &optional description)
  "Return an org link to NOTE.
DESCRIPTION defaults to the note's title."
  (if (fboundp 'vulpea-utils-link-make-string)
      (vulpea-utils-link-make-string note description)
    (format "[[id:%s][%s]]"
            (vulpea-note-id note)
            (or description (vulpea-note-title note)))))

(defun vulpea-ui-collection--links-list (notes)
  "Return NOTES as an org list of links, one per line."
  (mapconcat (lambda (note)
               (concat "- " (vulpea-ui-collection--link-string note)))
             notes
             "\n"))

(defun vulpea-ui-collection-copy-links ()
  "Copy the selection to the kill ring as an org list of links.
The marked notes, or the whole view when nothing is marked."
  (interactive)
  (let ((notes (vulpea-ui-collection--notes-for-export)))
    (unless notes (user-error "Nothing to copy"))
    (kill-new (vulpea-ui-collection--links-list notes))
    (message "Copied %d link(s)" (length notes))))

(defun vulpea-ui-collection-export ()
  "Export the selection to an org buffer as a list of links.
The marked notes, or the whole view when nothing is marked."
  (interactive)
  (let ((notes (vulpea-ui-collection--notes-for-export))
        (name (or (plist-get vulpea-ui-collection--view :name)
                  "collection")))
    (unless notes (user-error "Nothing to export"))
    (let ((buffer (generate-new-buffer
                   (format "*vulpea-collection-export: %s*" name))))
      (with-current-buffer buffer
        (org-mode)
        (insert "#+title: " name "\n\n"
                (vulpea-ui-collection--links-list notes)
                "\n"))
      (pop-to-buffer buffer)
      (message "Exported %d note(s)" (length notes)))))

(declare-function dired-toggle-marks "dired" ())

(defun vulpea-ui-collection-dired ()
  "Open the selection's files in Dired, all pre-marked.
The marked notes, or the whole view when nothing is marked; heading
notes contribute their file once.  Dired brings the file operations
this view does not reimplement: batch rename, moving between
directories, wdired, shell commands."
  (interactive)
  (let ((notes (vulpea-ui-collection--notes-for-export)))
    (unless notes (user-error "Nothing to show in Dired"))
    (let ((files (seq-uniq (mapcar #'vulpea-note-path notes))))
      (dired (cons (or (file-name-directory (car files)) "/") files))
      (dired-toggle-marks))))

(defun vulpea-ui-collection--note-at-point ()
  "Return the note of the row at point, if any."
  (when-let* ((id (tabulated-list-get-id)))
    (gethash id vulpea-ui-collection--note-table)))

(defun vulpea-ui-collection--goto-note (note)
  "Move point to NOTE's position in the current buffer and reveal it."
  (widen)
  (goto-char (vulpea-note-pos note))
  (when (and (derived-mode-p 'org-mode)
             (fboundp 'org-fold-show-context))
    (org-fold-show-context)))

(defun vulpea-ui-collection-show-row ()
  "Show every column's full, untruncated value for the note at point."
  (interactive)
  (let ((note (vulpea-ui-collection--note-at-point)))
    (unless note (user-error "No note at point"))
    (message "%s"
             (mapconcat
              (lambda (col)
                (format "%s: %s"
                        (plist-get col :name)
                        (vulpea-ui-collection--column-raw-value
                         note col vulpea-ui-collection--ctx)))
              (mapcar #'vulpea-ui-collection--normalize-column
                      (vulpea-ui-collection--view-columns))
              "\n"))))

(defun vulpea-ui-collection-visit ()
  "Visit the note at point."
  (interactive)
  (when-let* ((note (vulpea-ui-collection--note-at-point)))
    (find-file (vulpea-note-path note))
    (vulpea-ui-collection--goto-note note)))

(defun vulpea-ui-collection-visit-other-window ()
  "Visit the note at point in another window."
  (interactive)
  (when-let* ((note (vulpea-ui-collection--note-at-point)))
    (find-file-other-window (vulpea-note-path note))
    (vulpea-ui-collection--goto-note note)))

(defun vulpea-ui-collection-preview ()
  "Display the note at point in another window without leaving the table."
  (interactive)
  (when-let* ((note (vulpea-ui-collection--note-at-point)))
    (let* ((buffer (find-file-noselect (vulpea-note-path note)))
           (window (display-buffer buffer
                                   '(nil (inhibit-same-window . t)))))
      (when (window-live-p window)
        (with-selected-window window
          (vulpea-ui-collection--goto-note note)
          (recenter))))))

;;;; Views

(defun vulpea-ui-collection--parse-query (input)
  "Parse INPUT into a filter plist.
The syntax mirrors `vulpea-ui-collection--filter-description', so the
filter summary shown in the mode line is itself a valid query:

  wine       - require the tag (a leading # is optional)
  #red?      - any-of tag
  -beer      - exclude the tag (-#beer works too)
  links:ID   - the note must link to the note with ID
  links:ID?  - any-of link target
  level:0    - heading level (0 for file-level)
  dir:PATH   - directory scope
  title:RE   - title regexp
  KEY:VALUE  - metadata equality
  KEY:*      - metadata key presence
  prop:KEY=VALUE - property drawer equality (keys case-insensitive)
  prop:KEY=*     - property presence

In a dynamic block, links:self stands for the note holding the
block.

Tokens are separated by spaces or commas.  A :predicate condition is
not expressible in this syntax."
  (let (all any none links-all links-any level dir title body todo meta
            props)
    (dolist (token (split-string input "[, ]+" t))
      (cond
       ((string-match "\\`links:\\([^?]+\\)\\?\\'" token)
        (push (match-string 1 token) links-any))
       ((string-match "\\`links:\\(.+\\)\\'" token)
        (push (match-string 1 token) links-all))
       ((string-match "\\`prop:\\([^=]+\\)=\\(.+\\)\\'" token)
        (let ((value (match-string 2 token)))
          (push (cons (upcase (match-string 1 token))
                      (if (equal value "*") t value))
                props)))
       ((string-match "\\`level:\\([0-9]+\\)\\'" token)
        (setq level (string-to-number (match-string 1 token))))
       ((string-match "\\`dir:\\(.+\\)\\'" token)
        (setq dir (match-string 1 token)))
       ((string-match "\\`title:\\(.+\\)\\'" token)
        (setq title (match-string 1 token)))
       ((string-match "\\`body:\\(.+\\)\\'" token)
        (setq body (match-string 1 token)))
       ((string-match "\\`todo:\\(.+\\)\\'" token)
        (setq todo (match-string 1 token)))
       ((string-match "\\`-#?\\(.+\\)\\'" token)
        (push (match-string 1 token) none))
       ((string-match "\\`#?\\([^?]+\\)\\?\\'" token)
        (push (match-string 1 token) any))
       ((string-match "\\`\\([^:#][^:]*\\):\\*\\'" token)
        (push (cons (match-string 1 token) t) meta))
       ((string-match "\\`\\([^:#][^:]*\\):\\(.+\\)\\'" token)
        (push (cons (match-string 1 token) (match-string 2 token)) meta))
       ((string-match "\\`#?\\(.+\\)\\'" token)
        (push (match-string 1 token) all))))
    (append
     (when all (list :tags-all (nreverse all)))
     (when any (list :tags-any (nreverse any)))
     (when none (list :tags-none (nreverse none)))
     (when links-all (list :links-all (nreverse links-all)))
     (when links-any (list :links-any (nreverse links-any)))
     (when level (list :level level))
     (when dir (list :directory dir))
     (when title (list :title title))
     (when body (list :body body))
     (when todo (list :todo todo))
     (when meta (list :meta (nreverse meta)))
     (when props (list :properties (nreverse props))))))

(defun vulpea-ui-collection--resolve-view (input)
  "Resolve INPUT into a view spec.
INPUT is the name of a saved view from `vulpea-ui-collection-views',
a query in the syntax of `vulpea-ui-collection--parse-query' (so
=wine -beer country:France= works straight from the prompt), or
empty for a view over the whole collection."
  (let ((input (string-trim input)))
    (cond
     ((string-empty-p input)
      (list :name "all" :sort '("Title")))
     ((cdr (assoc input vulpea-ui-collection-views))
      (append (list :name input)
              (cdr (assoc input vulpea-ui-collection-views))))
     (t
      (list :name input
            :filter (vulpea-ui-collection--parse-query input)
            :sort '("Title"))))))

;;;###autoload
(defun vulpea-ui-collection-notes (view)
  "Return the notes of collection VIEW without displaying it.
VIEW is what `vulpea-ui-collection' accepts - the name of a saved
view from `vulpea-ui-collection-views' or a query such as
=wine -beer country:France= - or a plist: a filter (the value of a
view's :filter) or a whole view spec carrying one.  Empty or nil
means every note.

The notes match exactly what the view would show, but come in
database order: :sort names a display column, so sort the result
yourself when order matters."
  (vulpea-ui-collection--query
   (cond
    ((stringp view)
     (plist-get (vulpea-ui-collection--resolve-view view) :filter))
    ((plist-member view :filter) (plist-get view :filter))
    (t view))))

(defun vulpea-ui-collection--column-with-width (col width)
  "Return descriptor COL with :width WIDTH pinned into it."
  (let* ((col (if (listp col) col (list col)))
         (key-p (and (cdr col) (not (keywordp (cadr col)))))
         (head (if key-p (list (car col) (cadr col)) (list (car col))))
         (overrides (copy-sequence (if key-p (cddr col) (cdr col)))))
    (append head (plist-put overrides :width width))))

(defun vulpea-ui-collection--columns-with-current-widths ()
  "Return the view's columns, hand-resized widths pinned in.
A column whose current width matches the last computed one stays
fluid (auto-fitted on every refresh); one the user resized keeps its
width as an explicit :width override."
  (let ((format (append tabulated-list-format nil)))
    (seq-map-indexed
     (lambda (col idx)
       (let* ((name (plist-get
                     (vulpea-ui-collection--normalize-column col)
                     :name))
              (current (nth (1+ idx) format))
              (computed (cdr (assoc name
                                    vulpea-ui-collection--computed-widths))))
         (if (and current computed
                  (numberp (nth 1 current))
                  (/= (nth 1 current) computed))
             (vulpea-ui-collection--column-with-width
              col (nth 1 current))
           col)))
     (vulpea-ui-collection--view-columns))))

(defun vulpea-ui-collection--persist-views ()
  "Persist `vulpea-ui-collection-views' via Customize when possible."
  (condition-case nil
      (customize-save-variable 'vulpea-ui-collection-views
                               vulpea-ui-collection-views)
    (error (message "Saved views changed for this session only"))))

(defun vulpea-ui-collection-save-view (name)
  "Save the current view configuration under NAME.
The filter, columns (with any hand-resized widths pinned in) and
current sort order are stored in `vulpea-ui-collection-views' and
persisted via Customize."
  (interactive
   (list (read-string "Save view as: "
                      (plist-get vulpea-ui-collection--view :name))))
  (unless (derived-mode-p 'vulpea-ui-collection-mode)
    (user-error "Not in a collection buffer"))
  (let ((spec (list :filter (plist-get vulpea-ui-collection--view :filter)
                    :columns (vulpea-ui-collection--columns-with-current-widths)
                    :sort tabulated-list-sort-key
                    :group-by (plist-get vulpea-ui-collection--view
                                         :group-by))))
    (setf (alist-get name vulpea-ui-collection-views nil nil #'equal) spec)
    (vulpea-ui-collection--persist-views)
    (message "Saved view %s" name)))

(defun vulpea-ui-collection-rename-view (name new-name)
  "Rename the saved view NAME to NEW-NAME."
  (interactive
   (let ((name (completing-read "Rename view: "
                                (mapcar #'car vulpea-ui-collection-views)
                                nil t)))
     (list name (read-string (format "Rename %s to: " name) name))))
  (let ((spec (cdr (assoc name vulpea-ui-collection-views))))
    (unless spec (user-error "No saved view named %s" name))
    (setq vulpea-ui-collection-views
          (assoc-delete-all name vulpea-ui-collection-views))
    (setf (alist-get new-name vulpea-ui-collection-views nil nil #'equal)
          spec)
    (vulpea-ui-collection--persist-views)
    (message "Renamed view %s to %s" name new-name)))

(defun vulpea-ui-collection-delete-view (name)
  "Delete the saved view NAME."
  (interactive
   (list (completing-read "Delete view: "
                          (mapcar #'car vulpea-ui-collection-views)
                          nil t)))
  (setq vulpea-ui-collection-views
        (assoc-delete-all name vulpea-ui-collection-views))
  (vulpea-ui-collection--persist-views)
  (message "Deleted view %s" name))

(declare-function bookmark-prop-get "bookmark" (bookmark prop))

(defun vulpea-ui-collection--bookmark-record ()
  "Return a bookmark record for the current collection view.
The :predicate condition is dropped, functions do not survive the
bookmark file; the current sort order and columns are captured."
  (let ((name (or (plist-get vulpea-ui-collection--view :name)
                  "collection")))
    `(,(format "vulpea-collection: %s" name)
      (view . ,(list :name name
                     :filter (vulpea-ui-collection--filter-put
                              (vulpea-ui-collection--current-filter)
                              :predicate nil)
                     :columns (vulpea-ui-collection--view-columns)
                     :sort tabulated-list-sort-key
                     :group-by (plist-get vulpea-ui-collection--view
                                          :group-by)))
      (handler . vulpea-ui-collection-bookmark-handler))))

;;;###autoload
(defun vulpea-ui-collection-bookmark-handler (record)
  "Open the collection view stored in bookmark RECORD."
  (require 'bookmark)
  (vulpea-ui-collection-open (bookmark-prop-get record 'view)))

(defun vulpea-ui-collection--menu-description ()
  "Return the headline of the collection menu."
  (let ((filter (vulpea-ui-collection--filter-description
                 (plist-get vulpea-ui-collection--view :filter))))
    (format "%s - %d notes - filter: %s"
            (or (plist-get vulpea-ui-collection--view :name) "collection")
            (length tabulated-list-entries)
            (if (string-empty-p filter) "none (all notes)" filter))))

(transient-define-prefix vulpea-ui-collection-menu ()
  "Every collection view command in one place."
  [:description vulpea-ui-collection--menu-description
   ["Filter"
    ("t" "require tag" vulpea-ui-collection-filter-by-tag :transient t)
    ("T" "exclude tag" vulpea-ui-collection-filter-exclude-tag
     :transient t)
    ("L" "links to note" vulpea-ui-collection-filter-by-links
     :transient t)
    ("s" "title regexp" vulpea-ui-collection-filter-by-title :transient t)
    ("b" "content regexp" vulpea-ui-collection-filter-by-body
     :transient t)
    ("d" "directory" vulpea-ui-collection-filter-by-directory
     :transient t)
    ("M" "meta field" vulpea-ui-collection-filter-by-meta :transient t)
    ("p" "property" vulpea-ui-collection-filter-by-property :transient t)
    ("l" "level" vulpea-ui-collection-filter-by-level :transient t)
    ("K" "remove condition" vulpea-ui-collection-filter-remove-condition
     :transient t)
    ("=" "narrow to value at point" vulpea-ui-collection-narrow-at-point
     :transient t)
    ("C" "clear" vulpea-ui-collection-filter-clear :transient t)]
   ["Columns"
    ("a" "add" vulpea-ui-collection-add-column :transient t)
    ("k" "remove" vulpea-ui-collection-remove-column :transient t)]
   ["Marks"
    ("m" "mark" vulpea-ui-collection-mark :transient t)
    ("u" "unmark" vulpea-ui-collection-unmark :transient t)
    ("U" "unmark all" vulpea-ui-collection-unmark-all :transient t)
    ("i" "invert" vulpea-ui-collection-toggle-marks :transient t)
    ("r" "mark by title regexp" vulpea-ui-collection-mark-regexp
     :transient t)
    ("#" "mark by tag" vulpea-ui-collection-mark-by-tag :transient t)]]
  [["Act on selection"
    ("+" "add tag" vulpea-ui-collection-add-tag)
    ("-" "remove tag" vulpea-ui-collection-remove-tag)
    ("e" "edit field at point" vulpea-ui-collection-quick-edit)
    ("E" "remove meta" vulpea-ui-collection-remove-meta)
    ("!" "set todo state" vulpea-ui-collection-set-todo)
    ("D" "delete" vulpea-ui-collection-delete)
    ("x" "apply function" vulpea-ui-collection-apply)
    ("y" "copy as links" vulpea-ui-collection-copy-links)
    ("Y" "export to org buffer" vulpea-ui-collection-export)
    ("d" "open in dired" vulpea-ui-collection-dired)
    ("Z" "undo last edit" vulpea-ui-collection-undo)]
   ["View"
    ("RET" "visit note" vulpea-ui-collection-visit)
    ("o" "visit other window" vulpea-ui-collection-visit-other-window)
    ("C-o" "preview" vulpea-ui-collection-preview :transient t)
    ("SPC" "show full row" vulpea-ui-collection-show-row)
    ("G" "group by column" vulpea-ui-collection-group-by :transient t)
    ("g" "refresh" vulpea-ui-collection-refresh)
    ("w" "save view" vulpea-ui-collection-save-view)
    ("v" "switch view" vulpea-ui-collection)
    ("R" "rename saved view" vulpea-ui-collection-rename-view
     :transient t)
    ("X" "delete saved view" vulpea-ui-collection-delete-view
     :transient t)]])

;;;###autoload
(defun vulpea-ui-collection-open (view)
  "Open a collection buffer for the VIEW spec.
VIEW is a plist with :name, :filter, :columns and :sort, see
`vulpea-ui-collection-views' for the format."
  (let* ((name (or (plist-get view :name) "collection"))
         (buf (get-buffer-create
               (format vulpea-ui-collection-buffer-name-format name))))
    (with-current-buffer buf
      (unless (derived-mode-p 'vulpea-ui-collection-mode)
        (vulpea-ui-collection-mode))
      (setq vulpea-ui-collection--view view)
      (setq tabulated-list-format
            (vulpea-ui-collection--format
             (vulpea-ui-collection--view-columns)))
      (setq tabulated-list-sort-key (plist-get view :sort))
      (tabulated-list-init-header)
      (vulpea-ui-collection-refresh))
    (switch-to-buffer buf)))

;;;; Org link type

(defun vulpea-ui-collection-link-open (query &optional _prefix)
  "Open the collection view for QUERY.
QUERY is a saved view name from `vulpea-ui-collection-views' or a
query in the syntax of `vulpea-ui-collection--parse-query'; empty
opens the whole collection."
  (vulpea-ui-collection query))

(defun vulpea-ui-collection-link-store ()
  "Store a link to the collection view in the current buffer.
The link carries the saved view's name when the view is saved,
otherwise the filter itself in query syntax - either way following
the link re-opens the live view."
  (when (derived-mode-p 'vulpea-ui-collection-mode)
    (let* ((name (plist-get vulpea-ui-collection--view :name))
           (query (if (assoc name vulpea-ui-collection-views)
                      name
                    (vulpea-ui-collection--filter-description
                     (vulpea-ui-collection--current-filter)))))
      (org-link-store-props
       :type "vulpea-collection"
       :link (concat "vulpea-collection:" query)
       :description (format "collection: %s" (or name "all")))
      t)))

(org-link-set-parameters "vulpea-collection"
                         :follow #'vulpea-ui-collection-link-open
                         :store #'vulpea-ui-collection-link-store)

;;;; Org dynamic block

(defun vulpea-ui-collection--dblock-cell (note col ctx &optional value)
  "Return NOTE's value for normalized column COL as an org table cell.
CTX is the per-refresh data plist; VALUE, when given, is the cell's
raw text, saving a second computation.  Titles become id links; a
column with an explicit :width is cut to it (a title only in its
description); pipes are escaped so a value cannot break the table.
The result is plain text, without text properties."
  (let* ((value (substring-no-properties
                 (or value
                     (vulpea-ui-collection--column-raw-value note col ctx))))
         (value (if (plist-get col :explicit-width)
                    (truncate-string-to-width
                     value (plist-get col :width) nil nil t)
                  value))
         (value (if (eq (plist-get col :id) 'title)
                    (vulpea-ui-collection--link-string note value)
                  value)))
    (replace-regexp-in-string "|" "\\\\vert{}" value)))

(defun vulpea-ui-collection--dblock-sort-key (sort)
  "Normalize dblock SORT into (NAME . REVERSE), or nil for no sorting.
SORT is a view's :sort, already in that form, or a bare column NAME
\(a string, or a symbol when written unquoted in the block)."
  (cond ((stringp sort) (list sort))
        ((and sort (symbolp sort)) (list (symbol-name sort)))
        (t sort)))

(defun vulpea-ui-collection--dblock-sort-columns (columns sort view notes)
  "Append the column SORT names to COLUMNS, unless it is there already.
The block sorts by that column without printing it.  The name is
looked up among the columns of VIEW (or the default ones), then the
built-in columns, then the meta and property keys of NOTES.  Signal a
`user-error' when it is none of these; with no NOTES there is nothing
to sort, so COLUMNS are left alone."
  (let ((name (car (vulpea-ui-collection--dblock-sort-key sort)))
        (view-columns (or (plist-get view :columns)
                          (unless (eq vulpea-ui-collection-default-columns
                                      'adaptive)
                            vulpea-ui-collection-default-columns))))
    (cl-flet ((named-p (col)
                (equal (plist-get (vulpea-ui-collection--normalize-column col)
                                  :name)
                       name)))
      (if (or (null name) (null notes) (seq-some #'named-p columns))
          columns
        (append
         columns
         (list
          (cond
           ((seq-find #'named-p view-columns))
           ((car (seq-find (lambda (def) (equal (nth 1 def) name))
                           vulpea-ui-collection--columns)))
           ((seq-some (lambda (note) (assoc name (vulpea-note-meta note)))
                      notes)
            (list 'meta name))
           ((seq-some (lambda (note)
                        (vulpea-ui-collection--note-property note name))
                      notes)
            (list 'property name))
           (t (user-error "Cannot sort by %S: no such column or field"
                          name)))))))))

(defun vulpea-ui-collection--dblock-sort (entries columns sort)
  "Sort dblock ENTRIES by SORT, the way the collection buffer does.
ENTRIES are (NOTE [MARK CELL...]) lists of raw cells for COLUMNS.
SORT is what `vulpea-ui-collection--dblock-sort-key' takes.  A name
that is not among COLUMNS leaves ENTRIES as they are."
  (let* ((sort (vulpea-ui-collection--dblock-sort-key sort))
         (format (vulpea-ui-collection--format columns))
         (index (seq-position format (car sort)
                              (lambda (col name) (equal (car col) name))))
         (pred (and index (nth 2 (aref format index)))))
    (if (not pred)
        entries
      (let ((pred (if (functionp pred)
                      pred
                    (lambda (a b)
                      (string< (aref (cadr a) index)
                               (aref (cadr b) index))))))
        (sort entries (if (cdr sort)
                          (lambda (a b) (funcall pred b a))
                        pred))))))

;;;###autoload
(defun org-dblock-write:vulpea-collection (params)
  "Write an org table for a collection view into a dynamic block.
PARAMS supports:

  :view NAME     - a saved view from `vulpea-ui-collection-views'
  :query STRING  - a query in the syntax of
                   `vulpea-ui-collection--parse-query'; links:self
                   names the note holding the block, so the same
                   block lists the notes linking to whichever note
                   it is placed in
  :columns LIST  - column descriptors, defaulting to the view's or
                   `vulpea-ui-collection-default-columns' (adaptive
                   columns are derived from the notes)
  :limit N       - keep at most N rows (applied after sorting)
  :sort SORT     - (COLUMN . REVERSE) or a bare COLUMN name,
                   defaulting to the view's :sort (by title for a
                   query or no view at all); COLUMN does not have to
                   be in the table, and can be a meta or property key

Rows are sorted like the collection buffer sorts them, though never
grouped, and a column with an explicit :width has longer cells cut
to it.

Example:

  #+BEGIN: vulpea-collection :query \"wine rating:*\"
  #+END:"
  (let* ((view (cond ((plist-get params :view)
                      (vulpea-ui-collection--resolve-view
                       (plist-get params :view)))
                     ((plist-get params :query)
                      (list :name (plist-get params :query)
                            :filter (vulpea-ui-collection--parse-query
                                     (plist-get params :query))
                            :sort '("Title")))
                     (t (list :name "all" :sort '("Title")))))
         (view (if (vulpea-ui-collection--links-self-p
                    (plist-get view :filter))
                   (plist-put
                    (copy-sequence view) :filter
                    (vulpea-ui-collection--resolve-links-self
                     (plist-get view :filter)
                     (or (org-entry-get nil "ID" t)
                         (user-error
                          "The links:self condition needs the block inside a note with an ID"))))
                 view))
         (notes (vulpea-ui-collection--query (plist-get view :filter)))
         (columns (or (plist-get params :columns)
                      (plist-get view :columns)
                      (if (eq vulpea-ui-collection-default-columns 'adaptive)
                          (vulpea-ui-collection--adaptive-columns
                           notes (plist-get view :filter))
                        vulpea-ui-collection-default-columns)))
         (cols (mapcar #'vulpea-ui-collection--normalize-column columns))
         ;; from here on COLUMNS may end with a column that only sorts;
         ;; COLS are the ones to print
         (columns (vulpea-ui-collection--dblock-sort-columns
                   columns
                   (or (plist-get params :sort) (plist-get view :sort))
                   view notes))
         (all-cols (mapcar #'vulpea-ui-collection--normalize-column columns))
         (ctx (vulpea-ui-collection--context columns))
         (entries
          (mapcar (lambda (note)
                    ;; cells keep their properties (time columns
                    ;; sort by them); `vulpea-ui-collection--dblock-cell'
                    ;; strips them on output
                    (list note
                          (apply #'vector ""
                                 (mapcar (lambda (col)
                                           (vulpea-ui-collection--column-raw-value
                                            note col ctx))
                                         all-cols))))
                  notes))
         (entries (vulpea-ui-collection--dblock-sort
                   entries columns
                   (or (plist-get params :sort) (plist-get view :sort))))
         (limit (let ((value (plist-get params :limit)))
                  (cond
                   ((null value) nil)
                   ((and (natnump value) (> value 0)) value)
                   ((and (stringp value)
                         (string-match-p "\\`0*[1-9][0-9]*\\'" value))
                    (string-to-number value))
                   (t (user-error
                       "Invalid :limit value %S (expected positive integer)"
                       value)))))
         (entries (if limit (seq-take entries limit) entries))
         (start (point)))
    (insert "| "
            (mapconcat (lambda (col) (plist-get col :name)) cols " | ")
            " |\n|-\n")
    (dolist (entry entries)
      (insert "| "
              (string-join
               (seq-map-indexed
                (lambda (col idx)
                  (vulpea-ui-collection--dblock-cell
                   (car entry) col ctx (aref (cadr entry) (1+ idx))))
                cols)
               " | ")
              " |\n"))
    (delete-char -1)
    (goto-char start)
    (org-table-align)))

;;;###autoload
(defun vulpea-ui-collection-insert-dblock ()
  "Insert a vulpea-collection dynamic block at point."
  (interactive)
  (org-create-dblock (list :name "vulpea-collection" :query ""))
  (org-update-dblock))

;; org is a hard dependency (via vulpea), so it is already loaded here
(when (fboundp 'org-dynamic-block-define)
  (org-dynamic-block-define "vulpea-collection"
                            #'vulpea-ui-collection-insert-dblock))

;;;; Collections sidebar widget

(vui-defcomponent vulpea-ui-widget-collections ()
  "Widget listing saved collection views as quick links."
  :render
  (when vulpea-ui-collection-views
    (vui-component 'vulpea-ui-widget
      :title "Collections"
      :children
      (lambda ()
        (vui-vstack
         :spacing 0
         (seq-map (lambda (entry)
                    (let ((name (car entry)))
                      (vui-button name
                                  :key name
                                  :on-click (lambda ()
                                              (vulpea-ui-collection name)))))
                  vulpea-ui-collection-views))))))

(vulpea-ui-register-widget 'collections
                           :component 'vulpea-ui-widget-collections
                           :predicate (lambda (_note)
                                        vulpea-ui-collection-views)
                           :order 500)

;;;###autoload
(defun vulpea-ui-collection (view)
  "Open a collection view over vulpea notes.
Interactively, VIEW is read with completion over the saved views in
`vulpea-ui-collection-views'; free input is treated as a
comma-separated list of tags.  From Lisp, VIEW may also be a view
spec plist, which is passed to `vulpea-ui-collection-open'."
  (interactive
   (list (completing-read
          "Collection (saved view, query, or empty for all notes): "
          (mapcar #'car vulpea-ui-collection-views))))
  (vulpea-ui-collection-open
   (if (stringp view)
       (vulpea-ui-collection--resolve-view view)
     view)))

(provide 'vulpea-ui)
;;; vulpea-ui.el ends here
