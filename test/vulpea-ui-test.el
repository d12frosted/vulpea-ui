;;; vulpea-ui-test.el --- Tests for vulpea-ui -*- lexical-binding: t; -*-

;; Copyright (C) 2024-2026 Boris Buliga
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Author: Boris Buliga <boris@d12frosted.io>

;;; Commentary:

;; ERT tests for vulpea-ui sidebar and widget functionality.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'vui)
(require 'vulpea-ui)

;;; Test helpers

(defun vulpea-ui-test--can-create-frames-p ()
  "Return non-nil if we can create frames (i.e., not in batch mode)."
  (and (not noninteractive)
       (display-graphic-p)))

(defmacro vulpea-ui-test--with-temp-frame (&rest body)
  "Execute BODY with a temporary frame, cleaning up afterwards.
In batch mode, execute BODY in the current frame instead."
  (declare (indent 0))
  `(if (vulpea-ui-test--can-create-frames-p)
       (let ((frame (make-frame '((visibility . nil)))))
         (unwind-protect
             (with-selected-frame frame
               ,@body)
           (delete-frame frame)))
     ;; In batch mode, just run in current context
     ,@body))

(defun vulpea-ui-test--make-mock-note (&optional id title properties)
  "Create a mock vulpea-note struct with ID, TITLE, and PROPERTIES."
  (let ((id (or id (format "test-%s" (random 10000))))
        (title (or title "Test Note")))
    (make-vulpea-note
     :id id
     :path (expand-file-name (format "/tmp/test-%s.org" id))
     :level 0
     :pos 1
     :title title
     :primary-title title
     :aliases nil
     :tags nil
     :links nil
     :properties properties
     :meta nil)))

(defmacro vulpea-ui-test--with-clean-registry (&rest body)
  "Run BODY with an empty widget registry, restoring state afterwards.
Each stored plist is deep-copied so destructive updates in BODY do not
leak into the saved snapshot."
  (declare (indent 0))
  `(let ((saved (let ((h (make-hash-table :test 'eq)))
                  (maphash (lambda (k v) (puthash k (copy-tree v) h))
                           vulpea-ui--widget-registry)
                  h)))
     (unwind-protect
         (progn
           (clrhash vulpea-ui--widget-registry)
           ,@body)
       (clrhash vulpea-ui--widget-registry)
       (maphash (lambda (k v) (puthash k v vulpea-ui--widget-registry))
                saved))))

(defmacro vulpea-ui-test--without-db-updated-hook (&rest body)
  "Run BODY as if vulpea had no `vulpea-db-updated-functions'.
Temporarily unbinds the variable so the legacy code paths - save and
worker-done driven refreshes - are exercised even when the loaded
vulpea provides the data-changed hook."
  (declare (indent 0) (debug t))
  (let ((saved (make-symbol "saved")))
    `(if (not (boundp 'vulpea-db-updated-functions))
         (progn ,@body)
       (let ((,saved (symbol-value 'vulpea-db-updated-functions)))
         (unwind-protect
             (progn (makunbound 'vulpea-db-updated-functions)
                    ,@body)
           (set 'vulpea-db-updated-functions ,saved))))))


;;; Configuration tests

(ert-deftest vulpea-ui-test-default-position ()
  "Test that default sidebar position is 'right."
  (should (eq vulpea-ui-sidebar-position 'right)))

(ert-deftest vulpea-ui-test-default-size ()
  "Test that default sidebar size is 0.33."
  (should (= vulpea-ui-sidebar-size 0.33)))

(ert-deftest vulpea-ui-test-default-collapsed ()
  "Test that widgets are not collapsed by default."
  (should-not vulpea-ui-default-widget-collapsed))

(ert-deftest vulpea-ui-test-default-auto-hide ()
  "Test that auto-hide is enabled by default."
  (should vulpea-ui-sidebar-auto-hide))


;;; Buffer naming tests

(ert-deftest vulpea-ui-test-buffer-name ()
  "Test sidebar buffer name generation."
  (let ((name (vulpea-ui--sidebar-buffer-name)))
    (should (stringp name))
    (should (string-prefix-p "*vulpea-ui-sidebar:" name))
    (should (string-suffix-p "*" name))))


;;; Sidebar visibility tests

(ert-deftest vulpea-ui-test-sidebar-initially-hidden ()
  "Test that sidebar is not visible initially."
  ;; When no sidebar buffer exists, should return nil
  (should-not (vulpea-ui--sidebar-visible-p)))


;;; Display buffer params tests

(ert-deftest vulpea-ui-test-display-params-right ()
  "Test display buffer params for right position."
  (let ((vulpea-ui-sidebar-position 'right)
        (vulpea-ui-sidebar-size 0.25))
    (let ((params (vulpea-ui--display-buffer-params)))
      (should (eq (alist-get 'side params) 'right))
      (should (= (alist-get 'window-width params) 0.25))
      (should (null (alist-get 'window-height params))))))

(ert-deftest vulpea-ui-test-display-params-bottom ()
  "Test display buffer params for bottom position."
  (let ((vulpea-ui-sidebar-position 'bottom)
        (vulpea-ui-sidebar-size 0.2))
    (let ((params (vulpea-ui--display-buffer-params)))
      (should (eq (alist-get 'side params) 'bottom))
      (should (= (alist-get 'window-height params) 0.2))
      (should (null (alist-get 'window-width params))))))


;;; Side slot guarantee tests

(ert-deftest vulpea-ui-test-ensure-side-slot-raises-disabled ()
  "A disabled side (zero slots) is raised to a single slot."
  (should (equal (vulpea-ui--ensure-side-slot '(1 0 0 1) 'right)
                 '(1 0 1 1)))
  (should (equal (vulpea-ui--ensure-side-slot '(0 0 0 0) 'left)
                 '(1 0 0 0)))
  (should (equal (vulpea-ui--ensure-side-slot '(0 0 0 0) 'bottom)
                 '(0 0 0 1))))

(ert-deftest vulpea-ui-test-ensure-side-slot-keeps-positive ()
  "A side that already allows slots is left untouched."
  (should (equal (vulpea-ui--ensure-side-slot '(1 2 3 4) 'right)
                 '(1 2 3 4))))

(ert-deftest vulpea-ui-test-ensure-side-slot-keeps-unlimited ()
  "A nil (unlimited) side is left untouched."
  (should (equal (vulpea-ui--ensure-side-slot '(nil nil nil nil) 'right)
                 '(nil nil nil nil))))

(ert-deftest vulpea-ui-test-ensure-side-slot-does-not-mutate ()
  "The original list is not modified in place."
  (let ((slots (list 1 0 0 1)))
    (vulpea-ui--ensure-side-slot slots 'right)
    (should (equal slots '(1 0 0 1)))))

(ert-deftest vulpea-ui-test-create-sidebar-window-when-side-disabled ()
  "Sidebar window is created even when its side is disabled.
With `window-sides-slots' forbidding side windows on the configured
side, `vulpea-ui--create-sidebar-window' must still produce a real
side window rather than returning nil (see vulpea-journal#21)."
  (let ((window-sides-slots '(1 0 0 1))   ; right side disabled
        (vulpea-ui-sidebar-position 'right))
    (save-window-excursion
      (let* ((buf (get-buffer-create " *vulpea-ui-test-sidebar*"))
             (win (vulpea-ui--create-sidebar-window buf)))
        (unwind-protect
            (progn
              (should (window-live-p win))
              (should (eq (window-parameter win 'window-side) 'right)))
          (when (window-live-p win) (ignore-errors (delete-window win)))
          (when (buffer-live-p buf) (kill-buffer buf)))))))


;;; Sidebar window teardown tests

(ert-deftest vulpea-ui-test-hide-sidebar-window-keeps-non-side-window ()
  "Hiding leaves a non-side window alone instead of deleting it.
When the sidebar buffer is displayed in a regular (here sole) window,
`vulpea-ui--hide-sidebar-window' must be a no-op rather than signalling
\"Attempt to delete ... sole ordinary window\" (see vulpea-journal#21)."
  (save-window-excursion
    (let ((buf (get-buffer-create (vulpea-ui--sidebar-buffer-name))))
      (unwind-protect
          (progn
            (switch-to-buffer buf)
            (let ((win (selected-window)))
              ;; Precondition: sidebar buffer shown in a non-side window.
              (should (eq (vulpea-ui--get-sidebar-window) win))
              (should-not (window-parameter win 'window-side))
              ;; Hiding must neither error nor delete the window.
              (vulpea-ui--hide-sidebar-window)
              (should (window-live-p win))
              (should (eq (window-buffer win) buf))))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest vulpea-ui-test-hide-sidebar-window-deletes-side-window ()
  "Hiding deletes an actual side window."
  (save-window-excursion
    (let* ((buf (get-buffer-create (vulpea-ui--sidebar-buffer-name)))
           (win (display-buffer-in-side-window
                 buf '((side . right) (slot . 0)))))
      (unwind-protect
          (progn
            (should (window-live-p win))
            (should (eq (window-parameter win 'window-side) 'right))
            (vulpea-ui--hide-sidebar-window)
            (should-not (window-live-p win)))
        (when (window-live-p win) (ignore-errors (delete-window win)))
        (when (buffer-live-p buf) (kill-buffer buf))))))


;;; Main window detection tests

(ert-deftest vulpea-ui-test-get-main-window-skips-other-side-windows ()
  "`vulpea-ui--get-main-window' never returns a non-sidebar side window.
A *Help*-style side window (here on the left, as produced by a
`display-buffer-alist' entry) must not be treated as the main window even
when it is selected.  Otherwise focusing it makes
`vulpea-ui--on-buffer-change' believe the user left the vulpea note and
triggers an auto-hide/show thrash that, under `window-combination-resize',
shrinks the note window on every switch (see
https://github.com/d12frosted/vulpea-ui/issues/36)."
  (save-window-excursion
    (let* ((main-buf (get-buffer-create " *vulpea-ui-test-main*"))
           (side-buf (get-buffer-create " *vulpea-ui-test-side*"))
           main-win side-win)
      (unwind-protect
          (progn
            ;; A plain main window holding the note buffer.
            (switch-to-buffer main-buf)
            (setq main-win (selected-window))
            (should-not (window-parameter main-win 'window-side))
            ;; A left side window, like *Help* via `display-buffer-alist'.
            (setq side-win (display-buffer-in-side-window
                            side-buf '((side . left) (slot . 0))))
            (should (eq (window-parameter side-win 'window-side) 'left))
            ;; Even with the side window selected, the main window wins.
            (select-window side-win)
            (should (eq (vulpea-ui--get-main-window) main-win)))
        (when (window-live-p side-win) (ignore-errors (delete-window side-win)))
        (when (buffer-live-p main-buf) (kill-buffer main-buf))
        (when (buffer-live-p side-buf) (kill-buffer side-buf))))))

(ert-deftest vulpea-ui-test-get-main-window-prefers-mru ()
  "`vulpea-ui--get-main-window' picks the most recently used main window.
With two stacked main windows, working in the bottom one and then
focusing the sidebar must keep the bottom window as the main window.
The old fallback walked `window-list' in cyclic order, so the top
window always won and the sidebar flipped to the wrong note (see
https://github.com/d12frosted/vulpea-ui/issues/57)."
  (save-window-excursion
    (let* ((buf-a (get-buffer-create " *vulpea-ui-test-top*"))
           (buf-b (get-buffer-create " *vulpea-ui-test-bottom*"))
           (sidebar-buf (get-buffer-create (vulpea-ui--sidebar-buffer-name)))
           top-win bottom-win sidebar-win)
      (unwind-protect
          (progn
            (delete-other-windows)
            (switch-to-buffer buf-a)
            (setq top-win (selected-window)
                  bottom-win (split-window-below))
            (set-window-buffer bottom-win buf-b)
            (setq sidebar-win (display-buffer-in-side-window
                               sidebar-buf '((side . right) (slot . 0))))
            ;; The user works in the bottom window, then focuses the
            ;; sidebar.  The bottom window is the most recently used
            ;; main window and must stay the anchor.
            (select-window bottom-win)
            (select-window sidebar-win)
            (should (eq (vulpea-ui--get-main-window) bottom-win))
            ;; And the other way around: work in the top window last.
            (select-window bottom-win)
            (select-window top-win)
            (select-window sidebar-win)
            (should (eq (vulpea-ui--get-main-window) top-win)))
        (when (window-live-p sidebar-win)
          (ignore-errors (delete-window sidebar-win)))
        (dolist (buf (list buf-a buf-b sidebar-buf))
          (when (buffer-live-p buf) (kill-buffer buf)))))))


;;; Sidebar render tests

(ert-deftest vulpea-ui-test-render-sidebar-without-window-is-noop ()
  "Rendering without a live sidebar window leaves the selected window alone.
`vui-mount' calls `switch-to-buffer', so rendering with no side window
must not run and take over an unrelated window (see vulpea-journal#21)."
  (save-window-excursion
    (let ((main-buf (get-buffer-create " *vulpea-ui-test-main*")))
      (unwind-protect
          (progn
            (switch-to-buffer main-buf)
            ;; Precondition: no sidebar window exists for this frame.
            (should-not (vulpea-ui--get-sidebar-window))
            ;; Rendering must neither hijack the window nor create the buffer.
            (vulpea-ui--render-sidebar nil)
            (should (eq (window-buffer (selected-window)) main-buf))
            (should-not (vulpea-ui--get-sidebar-buffer)))
        (when (buffer-live-p main-buf) (kill-buffer main-buf))
        (let ((sb (vulpea-ui--get-sidebar-buffer)))
          (when (and sb (buffer-live-p sb)) (kill-buffer sb)))))))


;;; Number formatting tests

(ert-deftest vulpea-ui-test-format-number-small ()
  "Test number formatting for small numbers."
  (should (equal (vulpea-ui--format-number 0) "0"))
  (should (equal (vulpea-ui--format-number 1) "1"))
  (should (equal (vulpea-ui--format-number 999) "999")))

(ert-deftest vulpea-ui-test-format-number-thousands ()
  "Test number formatting for thousands."
  (should (equal (vulpea-ui--format-number 1000) "1,000"))
  (should (equal (vulpea-ui--format-number 1234) "1,234"))
  (should (equal (vulpea-ui--format-number 12345) "12,345"))
  (should (equal (vulpea-ui--format-number 123456) "123,456")))

(ert-deftest vulpea-ui-test-format-number-millions ()
  "Test number formatting for millions."
  (should (equal (vulpea-ui--format-number 1000000) "1,000,000"))
  (should (equal (vulpea-ui--format-number 1234567) "1,234,567")))


;;; Stats computation tests

(ert-deftest vulpea-ui-test-compute-stats-nil ()
  "Test stats computation with nil note."
  (let ((stats (vulpea-ui--compute-stats nil)))
    (should (= (plist-get stats :chars) 0))
    (should (= (plist-get stats :words) 0))
    (should (= (plist-get stats :links) 0))))

(ert-deftest vulpea-ui-test-compute-stats-with-file ()
  "Test stats computation with actual file."
  (let* ((temp-file (make-temp-file "vulpea-ui-test" nil ".org"))
         (note (make-vulpea-note
                :id "test-stats"
                :path temp-file
                :level 0
                :pos 1
                :title "Test"
                :primary-title "Test"
                :aliases nil
                :tags nil
                :links nil
                :properties nil
                :meta nil)))
    (unwind-protect
        (progn
          (with-temp-file temp-file
            (insert "Hello world test content"))
          (let ((stats (vulpea-ui--compute-stats note)))
            (should (> (plist-get stats :chars) 0))
            (should (> (plist-get stats :words) 0))
            (should (= (plist-get stats :links) 0))))
      (delete-file temp-file))))


;;; Link type configuration tests

(defun vulpea-ui-test--make-linked-note (id title path links)
  "Create a note with ID, TITLE, PATH and LINKS for link-type tests."
  (make-vulpea-note
   :id id
   :path path
   :level 0
   :pos 1
   :title title
   :primary-title title
   :aliases nil
   :tags nil
   :links links
   :properties nil
   :meta nil))

(ert-deftest vulpea-ui-test-link-types-default ()
  "Only id: links carry the note graph by default."
  (should (equal vulpea-ui-link-types '("id"))))

(ert-deftest vulpea-ui-test-compute-stats-respects-link-types ()
  "Stats count links of every configured type, and only those."
  (let* ((temp-file (make-temp-file "vulpea-ui-test" nil ".org"))
         (note (vulpea-ui-test--make-linked-note
                "test-stats-types" "Test" temp-file
                '((:type "id" :dest "a" :pos 10)
                  (:type "denote" :dest "20250828T131843" :pos 20)
                  (:type "https" :dest "//example.com" :pos 30)))))
    (unwind-protect
        (progn
          (with-temp-file temp-file
            (insert "content"))
          (let ((vulpea-ui-link-types '("id")))
            (should (= (plist-get (vulpea-ui--compute-stats note) :links) 1)))
          (let ((vulpea-ui-link-types '("id" "denote")))
            (should (= (plist-get (vulpea-ui--compute-stats note) :links) 2))))
      (delete-file temp-file))))

(ert-deftest vulpea-ui-test-forward-links-respect-link-types ()
  "Forward links include destinations of every configured type."
  (let* ((src (vulpea-ui-test--make-linked-note
               "src" "Source" "/tmp/vulpea-ui-test-src.org"
               '((:type "id" :dest "a" :pos 10)
                 (:type "denote" :dest "b" :pos 20)
                 (:type "https" :dest "//example.com" :pos 30))))
         (note-a (vulpea-ui-test--make-linked-note
                  "a" "A" "/tmp/vulpea-ui-test-a.org" nil))
         (note-b (vulpea-ui-test--make-linked-note
                  "b" "B" "/tmp/vulpea-ui-test-b.org" nil)))
    (cl-letf (((symbol-function 'vulpea-db-query-by-file-paths)
               (lambda (&rest _) (list src)))
              ((symbol-function 'vulpea-db-query-by-ids)
               (lambda (ids)
                 (seq-filter (lambda (n) (member (vulpea-note-id n) ids))
                             (list note-a note-b)))))
      (let ((vulpea-ui-link-types '("id")))
        (should (equal (mapcar (lambda (r) (vulpea-note-id (plist-get r :note)))
                               (vulpea-ui--get-forward-links src))
                       '("a"))))
      (let ((vulpea-ui-link-types '("id" "denote")))
        (should (equal (mapcar (lambda (r) (vulpea-note-id (plist-get r :note)))
                               (vulpea-ui--get-forward-links src))
                       '("a" "b")))))))

(ert-deftest vulpea-ui-test-grouped-backlinks-respect-link-types ()
  "Backlink mentions are collected for every configured link type."
  (let* ((target (vulpea-ui-test--make-linked-note
                  "target" "Target" "/tmp/vulpea-ui-test-target.org" nil))
         (bl (vulpea-ui-test--make-linked-note
              "bl" "Backlinker" "/tmp/vulpea-ui-test-bl.org"
              '((:type "denote" :dest "target" :pos 42)))))
    (cl-letf (((symbol-function 'vulpea-db-query-by-file-path)
               (lambda (&rest _) (list target)))
              ((symbol-function 'vulpea-db-query-by-links-some)
               (lambda (&rest _) (list bl)))
              ((symbol-function 'vulpea-db-query-by-file-paths)
               (lambda (&rest _) (list bl)))
              ((symbol-function 'vulpea-ui--enrich-backlink-mentions)
               (lambda (_path mentions) mentions)))
      (let ((vulpea-ui-link-types '("id")))
        (should (= (plist-get (vulpea-ui--get-grouped-backlinks target)
                              :total-count)
                   0)))
      (let ((vulpea-ui-link-types '("id" "denote")))
        (let ((result (vulpea-ui--get-grouped-backlinks target)))
          (should (= (plist-get result :total-count) 1))
          (should (= (plist-get result :filtered-count) 1)))))))

(ert-deftest vulpea-ui-test-grouped-backlinks-include-heading-targets ()
  "Backlinks pointing at heading-level IDs of the file are collected.
The query covers every ID in the file, a mention targeting a heading
carries the heading's title as :target-title, and a mention targeting
the anchor note itself carries none ([[https://github.com/d12frosted/vulpea-ui/issues/60][#60]])."
  (let* ((target (vulpea-ui-test--make-linked-note
                  "target" "Target" "/tmp/vulpea-ui-test-target.org" nil))
         (heading (make-vulpea-note
                   :id "target-h"
                   :path "/tmp/vulpea-ui-test-target.org"
                   :level 1
                   :pos 100
                   :title "Tasks"
                   :primary-title "Tasks"))
         (bl (vulpea-ui-test--make-linked-note
              "bl" "Backlinker" "/tmp/vulpea-ui-test-bl.org"
              '((:type "id" :dest "target-h" :pos 42)
                (:type "id" :dest "target" :pos 84))))
         (queried-ids nil))
    (cl-letf (((symbol-function 'vulpea-db-query-by-file-path)
               (lambda (&rest _) (list target heading)))
              ((symbol-function 'vulpea-db-query-by-links-some)
               (lambda (ids &rest _) (setq queried-ids ids) (list bl)))
              ((symbol-function 'vulpea-db-query-by-file-paths)
               (lambda (&rest _) (list bl)))
              ((symbol-function 'vulpea-ui--enrich-backlink-mentions)
               (lambda (_path mentions) mentions)))
      (let* ((result (vulpea-ui--get-grouped-backlinks target))
             (group (car (plist-get result :groups)))
             (mentions (plist-get group :mentions)))
        (should (member "target" queried-ids))
        (should (member "target-h" queried-ids))
        (should (= (plist-get result :total-count) 2))
        ;; Mentions are sorted by position: heading target first
        (should (equal (plist-get (car mentions) :target-title) "Tasks"))
        (should (null (plist-get (cadr mentions) :target-title)))))))

(ert-deftest vulpea-ui-test-enrich-backlink-mentions-keep-target ()
  "Enrichment preserves :target-title and previews the mention's own dest."
  (let ((temp-file (make-temp-file "vulpea-ui-test" nil ".org")))
    (unwind-protect
        (progn
          (with-temp-file temp-file
            (insert "some prose around [[id:target-h][Tasks link]] here\n"))
          (let* ((mentions (list (list :pos 19
                                       :target-id "target-h"
                                       :target-title "Tasks")))
                 (enriched (vulpea-ui--enrich-backlink-mentions
                            temp-file mentions)))
            (should (= (length enriched) 1))
            (should (equal (plist-get (car enriched) :target-title) "Tasks"))
            (let ((preview (plist-get (car enriched) :preview)))
              (should preview)
              ;; The preview is centered on the link to the mention's own
              ;; dest, so the link description survives cleaning
              (should (string-match-p "Tasks link"
                                      (or (plist-get preview :text) ""))))))
      (delete-file temp-file))))

(ert-deftest vulpea-ui-test-render-preview-button-target-suffix ()
  "Preview buttons carry a → suffix only for heading-targeted mentions."
  (let ((preview (list :type 'prose :text "some text")))
    (should (string-match-p
             "→ Tasks"
             (format "%S" (vulpea-ui--render-preview-button
                           preview "/tmp/f.org" 1 "Tasks"))))
    (should-not (string-match-p
                 "→"
                 (format "%S" (vulpea-ui--render-preview-button
                               preview "/tmp/f.org" 1 nil))))))

;;; Header-type backlink previews (issue #73)

(defmacro vulpea-ui-test--with-org-buffer (content &rest body)
  "Run BODY in a temporary org buffer holding CONTENT."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,content)
     (vulpea-ui--setup-org-mode)
     (goto-char (point-min))
     ,@body))

(defun vulpea-ui-test--header-preview (content &optional chars)
  "Extract the preview for the link inside the first heading of CONTENT.
CHARS overrides `vulpea-ui-backlinks-header-body-chars' when non-nil."
  (vulpea-ui-test--with-org-buffer content
    (let ((vulpea-ui-backlinks-header-body-chars
           (or chars vulpea-ui-backlinks-header-body-chars)))
      (search-forward "[[id:target]")
      (vulpea-ui--extract-preview (match-beginning 0) "target"))))

(ert-deftest vulpea-ui-test-header-preview-shows-body ()
  "A link inside a heading previews the heading's body, not its title.
The title already appears as the heading group label, so repeating it
as the preview adds nothing ([[https://github.com/d12frosted/vulpea-ui/issues/73][#73]])."
  (let ((preview (vulpea-ui-test--header-preview
                  "* Call with [[id:target][vendor]] about renewal\nWe agreed on a 2 year term.\nPricing stays flat.\n")))
    (should (eq (plist-get preview :type) 'header))
    (should (equal (plist-get preview :text)
                   "We agreed on a 2 year term. Pricing stays flat."))))

(ert-deftest vulpea-ui-test-header-preview-truncates-body ()
  "The body excerpt is cut at the configured length with an ellipsis."
  (let ((preview (vulpea-ui-test--header-preview
                  "* Call with [[id:target][vendor]]\nThe quick brown fox jumps over the lazy dog again and again.\n"
                  19)))
    (should (equal (plist-get preview :text) "The quick brown fox..."))))

(ert-deftest vulpea-ui-test-header-preview-cleans-body-links ()
  "Links inside the body excerpt are reduced to their descriptions."
  (let ((preview (vulpea-ui-test--header-preview
                  "* Call with [[id:target][vendor]]\nSee [[id:other][the contract]] for details.\n")))
    (should (equal (plist-get preview :text)
                   "See the contract for details."))))

(ert-deftest vulpea-ui-test-header-preview-skips-metadata ()
  "Planning lines and drawers under the heading are not part of the body."
  (let ((preview (vulpea-ui-test--header-preview
                  (concat "* Call with [[id:target][vendor]]\n"
                          "SCHEDULED: <2026-03-14 Sat>\n"
                          ":PROPERTIES:\n:ID: abc\n:END:\n"
                          ":LOGBOOK:\nCLOCK: [2026-03-14 Sat 10:00]--[2026-03-14 Sat 11:00] =>  1:00\n:END:\n"
                          "Actual notes start here.\n"))))
    (should (equal (plist-get preview :text) "Actual notes start here."))))

(ert-deftest vulpea-ui-test-header-preview-stops-at-subheading ()
  "The excerpt covers the heading's own section and never its children."
  (let ((preview (vulpea-ui-test--header-preview
                  "* Call with [[id:target][vendor]]\nShort body.\n** Child\nChild content that must not leak.\n")))
    (should (equal (plist-get preview :text) "Short body."))))

(ert-deftest vulpea-ui-test-header-preview-empty-body-falls-back ()
  "With no body text the preview keeps the heading title.
Content of child headings is not pulled up to fill the gap."
  (let ((preview (vulpea-ui-test--header-preview
                  "* Call with [[id:target][vendor]]\n:PROPERTIES:\n:ID: abc\n:END:\n** Child\nChild content.\n")))
    (should (eq (plist-get preview :type) 'header))
    (should (equal (plist-get preview :text) "Call with vendor")))
  (let ((preview (vulpea-ui-test--header-preview
                  "* Call with [[id:target][vendor]]\n* Next heading\nOther content.\n")))
    (should (equal (plist-get preview :text) "Call with vendor"))))

(ert-deftest vulpea-ui-test-header-preview-disabled ()
  "A nil `vulpea-ui-backlinks-header-body-chars' keeps the old title preview."
  (let ((preview (vulpea-ui-test--with-org-buffer
                     "* Call with [[id:target][vendor]]\nBody text.\n"
                   (let ((vulpea-ui-backlinks-header-body-chars nil))
                     (search-forward "[[id:target]")
                     (vulpea-ui--extract-preview (match-beginning 0) "target")))))
    (should (equal (plist-get preview :text) "Call with vendor"))))

(ert-deftest vulpea-ui-test-enrich-header-mentions-preview-body ()
  "Enrichment previews the body for header mentions and still dedups.
Two links to the same note inside one heading collapse to one mention."
  (let ((temp-file (make-temp-file "vulpea-ui-test" nil ".org")))
    (unwind-protect
        (progn
          (with-temp-file temp-file
            (insert "* Call with [[id:target][vendor]] and [[id:target][them]]\nWe agreed on terms.\n"))
          (let* ((mentions (list (list :pos 13 :target-id "target")
                                 (list :pos 36 :target-id "target")))
                 (enriched (vulpea-ui--enrich-backlink-mentions
                            temp-file mentions)))
            (should (= (length enriched) 1))
            (should (equal (plist-get (car enriched) :heading-path)
                           '("Call with [[id:target][vendor]] and [[id:target][them]]")))
            (should (equal (plist-get (plist-get (car enriched) :preview) :text)
                           "We agreed on terms."))))
      (delete-file temp-file))))

(ert-deftest vulpea-ui-test-collection-context-respects-link-types ()
  "Collection backlink counts query the configured link types.
A single type is passed as a plain string for compatibility with
vulpea versions that predate list support."
  (let (captured)
    (cl-letf (((symbol-function 'vulpea-db-query-backlink-counts)
               (lambda (&optional link-type)
                 (setq captured link-type)
                 (make-hash-table :test 'equal))))
      (let ((vulpea-ui-link-types '("id")))
        (vulpea-ui-collection--context '(backlinks))
        (should (equal captured "id")))
      (let ((vulpea-ui-link-types '("id" "denote")))
        (vulpea-ui-collection--context '(backlinks))
        (should (equal captured '("id" "denote")))))))


;;; Narrowing scope tests

(defconst vulpea-ui-test--narrowing-content
  ":PROPERTIES:
:ID: file-id
:END:
#+title: Narrow Test

* Heading A
:PROPERTIES:
:ID: id-a
:END:
Alpha body with a few words.
* Heading B
:PROPERTIES:
:ID: id-b
:END:
Beta body.
** Child B1
:PROPERTIES:
:ID: id-b-child
:END:
Child body.
* Heading C
Plain heading without an id.
"
  "Org file content used by the narrowing tests.")

(defmacro vulpea-ui-test--with-narrowing-buffer (&rest body)
  "Visit a temp org file with the narrowing fixture and run BODY.
BODY runs with the visiting buffer current and `path' bound to the
file.  The buffer and file are cleaned up afterwards."
  (declare (indent 0))
  `(let ((path (make-temp-file "vulpea-ui-test-narrow" nil ".org")))
     (unwind-protect
         (progn
           (with-temp-file path
             (insert vulpea-ui-test--narrowing-content))
           (let ((buf (find-file-noselect path)))
             (unwind-protect
                 (with-current-buffer buf
                   ,@body)
               (kill-buffer buf))))
       (delete-file path))))

(defun vulpea-ui-test--narrow-to-heading-b ()
  "Narrow the current buffer to the Heading B subtree."
  (goto-char (point-min))
  (re-search-forward "^\\* Heading B")
  (org-narrow-to-subtree))

(defun vulpea-ui-test--narrowing-note (path)
  "Make a file-level note for the narrowing fixture at PATH."
  (make-vulpea-note
   :id "file-id" :path path :level 0 :pos 1
   :title "Narrow Test" :primary-title "Narrow Test"))

(ert-deftest vulpea-ui-test-respect-narrowing-default ()
  "Narrowing awareness is on by default."
  (should (eq vulpea-ui-respect-narrowing t)))

(ert-deftest vulpea-ui-test-narrowing-scope-widened ()
  "A widened buffer yields no narrowing scope."
  (vulpea-ui-test--with-narrowing-buffer
    (should (null (vulpea-ui-narrowing-scope
                   (vulpea-ui-test--narrowing-note path))))))

(ert-deftest vulpea-ui-test-narrowing-scope-subtree ()
  "Narrowing to a subtree scopes to its IDs, in document order.
The file-level ID and sibling IDs stay out; headings without an ID
contribute nothing."
  (vulpea-ui-test--with-narrowing-buffer
    (vulpea-ui-test--narrow-to-heading-b)
    (let ((scope (vulpea-ui-narrowing-scope
                  (vulpea-ui-test--narrowing-note path))))
      (should scope)
      (should (equal (plist-get scope :ids) '("id-b" "id-b-child")))
      (should (= (plist-get scope :beg) (point-min)))
      (should (= (plist-get scope :end) (point-max))))))

(ert-deftest vulpea-ui-test-narrowing-scope-disabled ()
  "Disabling `vulpea-ui-respect-narrowing' turns the scope off."
  (vulpea-ui-test--with-narrowing-buffer
    (vulpea-ui-test--narrow-to-heading-b)
    (let ((vulpea-ui-respect-narrowing nil))
      (should (null (vulpea-ui-narrowing-scope
                     (vulpea-ui-test--narrowing-note path)))))))

(ert-deftest vulpea-ui-test-narrowing-scope-no-buffer ()
  "A note whose file is not visited yields no scope."
  (should (null (vulpea-ui-narrowing-scope
                 (vulpea-ui-test--narrowing-note
                  "/tmp/vulpea-ui-test-not-visited.org")))))

(ert-deftest vulpea-ui-test-grouped-backlinks-scoped ()
  "A narrowing scope restricts backlinks to in-scope target IDs.
Only scoped IDs are queried, and mentions targeting a scoped heading
keep their :target-title annotation."
  (let* ((target (vulpea-ui-test--make-linked-note
                  "file-id" "Narrow Test" "/tmp/vulpea-ui-test-target.org" nil))
         (heading-a (make-vulpea-note
                     :id "id-a" :path "/tmp/vulpea-ui-test-target.org"
                     :level 1 :pos 50 :title "Heading A" :primary-title "Heading A"))
         (heading-b (make-vulpea-note
                     :id "id-b" :path "/tmp/vulpea-ui-test-target.org"
                     :level 1 :pos 100 :title "Heading B" :primary-title "Heading B"))
         (bl (vulpea-ui-test--make-linked-note
              "bl" "Backlinker" "/tmp/vulpea-ui-test-bl.org"
              '((:type "id" :dest "file-id" :pos 10)
                (:type "id" :dest "id-a" :pos 20)
                (:type "id" :dest "id-b" :pos 30))))
         (queried-ids nil))
    (cl-letf (((symbol-function 'vulpea-db-query-by-file-path)
               (lambda (&rest _) (list target heading-a heading-b)))
              ((symbol-function 'vulpea-db-query-by-links-some)
               (lambda (ids &rest _) (setq queried-ids ids) (list bl)))
              ((symbol-function 'vulpea-db-query-by-file-paths)
               (lambda (&rest _) (list bl)))
              ((symbol-function 'vulpea-ui--enrich-backlink-mentions)
               (lambda (_path mentions) mentions)))
      (let* ((scope (list :beg 100 :end 200 :ids '("id-b")))
             (result (vulpea-ui--get-grouped-backlinks target scope))
             (group (car (plist-get result :groups)))
             (mentions (plist-get group :mentions)))
        (should (equal queried-ids '("id-b")))
        (should (= (plist-get result :total-count) 1))
        (should (= (plist-get result :filtered-count) 1))
        (should (equal (plist-get (car mentions) :target-id) "id-b"))
        (should (equal (plist-get (car mentions) :target-title) "Heading B"))))))

(ert-deftest vulpea-ui-test-grouped-backlinks-scope-empty ()
  "A scope without IDs yields an empty result and queries nothing."
  (let ((target (vulpea-ui-test--make-linked-note
                 "file-id" "Narrow Test" "/tmp/vulpea-ui-test-target.org" nil))
        (queried nil))
    (cl-letf (((symbol-function 'vulpea-db-query-by-file-path)
               (lambda (&rest _) (list target)))
              ((symbol-function 'vulpea-db-query-by-links-some)
               (lambda (&rest _) (setq queried t) nil)))
      (let ((result (vulpea-ui--get-grouped-backlinks
                     target (list :beg 100 :end 200 :ids nil))))
        (should-not queried)
        (should (null (plist-get result :groups)))
        (should (= (plist-get result :total-count) 0))
        (should (= (plist-get result :filtered-count) 0))))))

(ert-deftest vulpea-ui-test-grouped-backlinks-nil-scope-unscoped ()
  "Without a scope the whole file's IDs are queried, as before."
  (let* ((target (vulpea-ui-test--make-linked-note
                  "file-id" "Narrow Test" "/tmp/vulpea-ui-test-target.org" nil))
         (heading-b (make-vulpea-note
                     :id "id-b" :path "/tmp/vulpea-ui-test-target.org"
                     :level 1 :pos 100 :title "Heading B" :primary-title "Heading B"))
         (queried-ids nil))
    (cl-letf (((symbol-function 'vulpea-db-query-by-file-path)
               (lambda (&rest _) (list target heading-b)))
              ((symbol-function 'vulpea-db-query-by-links-some)
               (lambda (ids &rest _) (setq queried-ids ids) nil)))
      (vulpea-ui--get-grouped-backlinks target)
      (should (member "file-id" queried-ids))
      (should (member "id-b" queried-ids)))))

(ert-deftest vulpea-ui-test-scoped-count-display ()
  "The count display marks a narrowed view."
  (should (equal (vulpea-ui--scoped-count-display 3 3 nil) "3"))
  (should (equal (vulpea-ui--scoped-count-display 1 3 nil) "1/3"))
  (should (equal (vulpea-ui--scoped-count-display 2 2 '(:ids ("id-b")))
                 "2 · narrowed"))
  (should (equal (vulpea-ui--scoped-count-display 1 2 '(:ids ("id-b")))
                 "1/2 · narrowed")))

(ert-deftest vulpea-ui-test-forward-links-scoped ()
  "A narrowing scope keeps only links positioned inside the restriction."
  (let* ((src (vulpea-ui-test--make-linked-note
               "src" "Source" "/tmp/vulpea-ui-test-src.org"
               '((:type "id" :dest "a" :pos 10)
                 (:type "id" :dest "b" :pos 150)
                 (:type "id" :dest "c" :pos 250))))
         (note-a (vulpea-ui-test--make-linked-note
                  "a" "A" "/tmp/vulpea-ui-test-a.org" nil))
         (note-b (vulpea-ui-test--make-linked-note
                  "b" "B" "/tmp/vulpea-ui-test-b.org" nil))
         (note-c (vulpea-ui-test--make-linked-note
                  "c" "C" "/tmp/vulpea-ui-test-c.org" nil)))
    (cl-letf (((symbol-function 'vulpea-db-query-by-file-paths)
               (lambda (&rest _) (list src)))
              ((symbol-function 'vulpea-db-query-by-ids)
               (lambda (ids)
                 (seq-filter (lambda (n) (member (vulpea-note-id n) ids))
                             (list note-a note-b note-c)))))
      ;; Scoped: only the link inside [100, 200) survives
      (should (equal (mapcar (lambda (r) (vulpea-note-id (plist-get r :note)))
                             (vulpea-ui--get-forward-links
                              src '(:beg 100 :end 200 :ids ("id-x"))))
                     '("b")))
      ;; No scope: everything, as before
      (should (equal (mapcar (lambda (r) (vulpea-note-id (plist-get r :note)))
                             (vulpea-ui--get-forward-links src))
                     '("a" "b" "c"))))))

(ert-deftest vulpea-ui-test-compute-stats-respects-narrowing ()
  "Stats cover only the restriction while narrowed.
Chars and words come from the accessible portion; links are filtered
by position.  Disabling `vulpea-ui-respect-narrowing' restores the
whole-file numbers."
  (vulpea-ui-test--with-narrowing-buffer
    (vulpea-ui-test--narrow-to-heading-b)
    (let* ((narrow-size (- (point-max) (point-min)))
           (in-pos (+ (point-min) 5))
           (note (make-vulpea-note
                  :id "file-id" :path path :level 0 :pos 1
                  :title "Narrow Test" :primary-title "Narrow Test"
                  :links (list (list :type "id" :dest "x" :pos 10)
                               (list :type "id" :dest "y" :pos in-pos)))))
      (let ((stats (vulpea-ui--compute-stats note)))
        (should (= (plist-get stats :chars) narrow-size))
        (should (= (plist-get stats :links) 1)))
      (let ((vulpea-ui-respect-narrowing nil))
        (let ((stats (vulpea-ui--compute-stats note)))
          (should (= (plist-get stats :chars)
                     (length vulpea-ui-test--narrowing-content)))
          (should (= (plist-get stats :links) 2)))))))

(ert-deftest vulpea-ui-test-parse-headings-respects-narrowing ()
  "The outline follows the restriction and keeps file positions.
While narrowed to a subtree only its headings appear, and their :pos
values point into the widened file, so jumping from the sidebar lands
on the right heading.  Disabling `vulpea-ui-respect-narrowing'
restores the whole-file outline."
  (vulpea-ui-test--with-narrowing-buffer
    (let ((heading-b-pos (save-excursion
                           (goto-char (point-min))
                           (re-search-forward "^\\* Heading B")
                           (match-beginning 0)))
          (note (vulpea-ui-test--narrowing-note path)))
      (vulpea-ui-test--narrow-to-heading-b)
      (let ((headings (vulpea-ui--parse-headings note)))
        (should (equal (mapcar (lambda (h) (plist-get h :title)) headings)
                       '("Heading B" "Child B1")))
        (should (= (plist-get (car headings) :pos) heading-b-pos)))
      (let ((vulpea-ui-respect-narrowing nil))
        (let ((headings (vulpea-ui--parse-headings note)))
          (should (equal (mapcar (lambda (h) (plist-get h :title)) headings)
                         '("Heading A" "Heading B" "Child B1" "Heading C"))))))))


;;; Narrowing scope context tests

(defvar vulpea-ui-test--seen-scope 'unset
  "Scope captured by `vulpea-ui-test--scope-probe' during render.")

(vui-defcomponent vulpea-ui-test--scope-probe ()
  "Probe widget capturing the narrowing scope context."
  :render
  (progn
    (setq vulpea-ui-test--seen-scope (use-vulpea-ui-scope))
    (vui-text "scope probe")))

(defmacro vulpea-ui-test--mount-sidebar-root (note &rest body)
  "Mount `vulpea-ui-sidebar-root' with NOTE and run BODY.
BODY runs with `output' bound to the rendered buffer text.  The
sidebar buffer is cleaned up afterwards.  Widgets must already be
registered (use `vulpea-ui-test--with-clean-registry' around this)."
  (declare (indent 1))
  `(let ((buf-name "*vulpea-ui-scope-test*"))
     (with-current-buffer (get-buffer-create buf-name)
       (vulpea-ui-sidebar-mode))
     (unwind-protect
         (progn
           (vui-mount (vui-component 'vulpea-ui-sidebar-root :note ,note)
                      buf-name)
           (let ((output (with-current-buffer buf-name
                           (buffer-substring-no-properties
                            (point-min) (point-max)))))
             (ignore output)
             ,@body))
       (when (get-buffer buf-name)
         (kill-buffer buf-name)))))

(ert-deftest vulpea-ui-test-narrowing-scope-is-public ()
  "The narrowing scope entry point is public API for custom widgets."
  (should (fboundp 'vulpea-ui-narrowing-scope))
  (should-not (fboundp 'vulpea-ui--narrowing-scope)))

(ert-deftest vulpea-ui-test-scope-context-provided ()
  "The sidebar root provides the narrowing scope as context."
  (vulpea-ui-test--with-clean-registry
    (vulpea-ui-register-widget 'scope-probe
                               :component 'vulpea-ui-test--scope-probe
                               :order 100)
    (let ((note (vulpea-ui-test--make-mock-note "scoped" "Scoped"))
          (marker '(:beg 10 :end 20 :ids ("id-x"))))
      (setq vulpea-ui-test--seen-scope 'unset)
      (cl-letf (((symbol-function 'vulpea-ui-narrowing-scope)
                 (lambda (_note) marker)))
        (vulpea-ui-test--mount-sidebar-root note
          (should (equal vulpea-ui-test--seen-scope marker)))))))

(ert-deftest vulpea-ui-test-scope-context-computed-once ()
  "The scope is computed once per render pass, however many widgets consume it."
  (vulpea-ui-test--with-clean-registry
    (vulpea-ui-register-widget 'probe-a
                               :component 'vulpea-ui-test--scope-probe
                               :order 100)
    (vulpea-ui-register-widget 'probe-b
                               :component 'vulpea-ui-test--scope-probe
                               :order 200)
    (let ((note (vulpea-ui-test--make-mock-note "scoped" "Scoped"))
          (calls 0))
      (cl-letf (((symbol-function 'vulpea-ui-narrowing-scope)
                 (lambda (_note) (cl-incf calls) nil)))
        (vulpea-ui-test--mount-sidebar-root note
          (should (= calls 1)))))))

(ert-deftest vulpea-ui-test-backlinks-widget-consumes-scope-context ()
  "The backlinks widget takes its scope from the context.
The provided scope reaches the grouping function and the header count
carries the narrowed marker."
  (vulpea-ui-test--with-clean-registry
    (vulpea-ui-register-widget 'backlinks
                               :component 'vulpea-ui-widget-backlinks
                               :order 100)
    (let ((note (vulpea-ui-test--make-mock-note "scoped" "Scoped"))
          (marker '(:beg 10 :end 20 :ids ("id-x")))
          (seen 'unset))
      (cl-letf (((symbol-function 'vulpea-ui-narrowing-scope)
                 (lambda (_note) marker))
                ((symbol-function 'vulpea-ui--get-grouped-backlinks)
                 (lambda (_note &optional scope)
                   (setq seen scope)
                   (list :groups nil :filtered-count 0 :total-count 0))))
        (vulpea-ui-test--mount-sidebar-root note
          (should (equal seen marker))
          (should (string-match-p "Backlinks (0 · narrowed)" output)))))))

(ert-deftest vulpea-ui-test-links-widget-consumes-scope-context ()
  "The links widget takes its scope from the context.
The provided scope reaches the collection function and the header
count carries the narrowed marker."
  (vulpea-ui-test--with-clean-registry
    (vulpea-ui-register-widget 'links
                               :component 'vulpea-ui-widget-links
                               :order 100)
    (let ((note (vulpea-ui-test--make-mock-note "scoped" "Scoped"))
          (marker '(:beg 10 :end 20 :ids ("id-x")))
          (seen 'unset))
      (cl-letf (((symbol-function 'vulpea-ui-narrowing-scope)
                 (lambda (_note) marker))
                ((symbol-function 'vulpea-ui--get-forward-links)
                 (lambda (_note &optional scope)
                   (setq seen scope)
                   nil)))
        (vulpea-ui-test--mount-sidebar-root note
          (should (equal seen marker))
          (should (string-match-p "Links (0 · narrowed)" output)))))))

(ert-deftest vulpea-ui-test-stats-widget-narrowed-through-context ()
  "A narrowed buffer flows through the context into the stats widget."
  (vulpea-ui-test--with-narrowing-buffer
    (vulpea-ui-test--narrow-to-heading-b)
    (let ((narrow-size (- (point-max) (point-min)))
          (note (vulpea-ui-test--narrowing-note path)))
      (vulpea-ui-test--with-clean-registry
        (vulpea-ui-register-widget 'stats
                                   :component 'vulpea-ui-widget-stats
                                   :order 100)
        (vulpea-ui-test--mount-sidebar-root note
          (should (string-match-p (format "%d chars" narrow-size)
                                  output)))))))


;;; Note preview tests

(ert-deftest vulpea-ui-test-get-preview-nil ()
  "Test preview generation with nil note."
  (should (null (vulpea-ui--get-note-preview nil 10 t t))))

(ert-deftest vulpea-ui-test-get-preview-with-file ()
  "Test preview generation with actual file."
  (let* ((temp-file (make-temp-file "vulpea-ui-test" nil ".org"))
         (note (make-vulpea-note
                :id "test-preview"
                :path temp-file
                :level 0
                :pos 1
                :title "Test"
                :primary-title "Test"
                :aliases nil
                :tags nil
                :links nil
                :properties nil
                :meta nil)))
    (unwind-protect
        (progn
          (with-temp-file temp-file
            (insert "First line\nSecond line\nThird line"))
          (let ((preview (vulpea-ui--get-note-preview note 10 t t)))
            (should (stringp preview))
            (should (string-match-p "First line" preview))))
      (delete-file temp-file))))


;;; Should update predicate tests

(ert-deftest vulpea-ui-test-should-update-nil ()
  "Test should-update with nil note."
  (let ((vulpea-ui--current-note nil))
    (should-not (vulpea-ui--should-update-p nil))))

(ert-deftest vulpea-ui-test-should-update-new-note ()
  "Test should-update with new note."
  (let ((vulpea-ui--current-note nil)
        (note (vulpea-ui-test--make-mock-note "new-id")))
    (should (vulpea-ui--should-update-p note))))

(ert-deftest vulpea-ui-test-should-update-same-note ()
  "Test should-update with same note."
  (let* ((note (vulpea-ui-test--make-mock-note "same-id"))
         (vulpea-ui--current-note note))
    (should-not (vulpea-ui--should-update-p note))))

(ert-deftest vulpea-ui-test-should-update-different-note ()
  "Test should-update with different note."
  (let* ((note1 (vulpea-ui-test--make-mock-note "id-1"))
         (note2 (vulpea-ui-test--make-mock-note "id-2"))
         (vulpea-ui--current-note note1))
    (should (vulpea-ui--should-update-p note2))))


;;; Outgoing mentions tests

(ert-deftest vulpea-ui-test-group-outgoing-mentions-empty ()
  "Grouping no outgoing mentions yields nil."
  (should-not (vulpea-ui--group-outgoing-mentions nil)))

(ert-deftest vulpea-ui-test-group-outgoing-mentions-single ()
  "A single outgoing mention yields one group with one context line."
  (let* ((note (vulpea-ui-test--make-mock-note "n1" "Note One"))
         (groups (vulpea-ui--group-outgoing-mentions
                  (list (list :note note :line 12 :context "see Note One"
                              :matched "Note One")))))
    (should (= (length groups) 1))
    (let ((g (car groups)))
      (should (eq (plist-get g :note) note))
      (should (equal (plist-get g :mentions)
                     (list (list :line 12 :context "see Note One")))))))

(ert-deftest vulpea-ui-test-group-outgoing-mentions-same-note ()
  "Multiple mentions of the same note are grouped, order preserved."
  (let* ((note (vulpea-ui-test--make-mock-note "n1" "Note One"))
         (groups (vulpea-ui--group-outgoing-mentions
                  (list (list :note note :line 3 :context "first")
                        (list :note note :line 9 :context "second")))))
    (should (= (length groups) 1))
    (should (equal (plist-get (car groups) :mentions)
                   (list (list :line 3 :context "first")
                         (list :line 9 :context "second"))))))

(ert-deftest vulpea-ui-test-group-outgoing-mentions-first-encounter-order ()
  "Groups follow the first-encounter order of candidate notes."
  (let* ((a (vulpea-ui-test--make-mock-note "a" "Alpha"))
         (b (vulpea-ui-test--make-mock-note "b" "Beta"))
         (groups (vulpea-ui--group-outgoing-mentions
                  (list (list :note b :line 1 :context "b1")
                        (list :note a :line 2 :context "a1")
                        (list :note b :line 3 :context "b2")))))
    (should (equal (mapcar (lambda (g) (vulpea-note-id (plist-get g :note)))
                           groups)
                   '("b" "a")))
    (should (equal (plist-get (nth 0 groups) :mentions)
                   (list (list :line 1 :context "b1")
                         (list :line 3 :context "b2"))))))

(ert-deftest vulpea-ui-test-group-outgoing-mentions-skips-noteless ()
  "Mentions without a candidate note are skipped."
  (let* ((note (vulpea-ui-test--make-mock-note "n1" "Note One"))
         (groups (vulpea-ui--group-outgoing-mentions
                  (list (list :note nil :line 1 :context "orphan")
                        (list :note note :line 2 :context "kept")))))
    (should (= (length groups) 1))
    (should (eq (plist-get (car groups) :note) note))))

(ert-deftest vulpea-ui-test-group-outgoing-mentions-dedups-same-line ()
  "Two terms matching one note on the same line collapse to one context line.
Upstream emits one entry per matched term, so a title and an alias both
hitting the same line yield identical :line/:context pairs differing only
in :matched - they must not render twice."
  (let* ((note (vulpea-ui-test--make-mock-note "n1" "Note One"))
         (groups (vulpea-ui--group-outgoing-mentions
                  (list (list :note note :line 6 :context "Note One aka NO"
                              :matched "Note One")
                        (list :note note :line 6 :context "Note One aka NO"
                              :matched "NO")))))
    (should (= (length groups) 1))
    (should (equal (plist-get (car groups) :mentions)
                   (list (list :line 6 :context "Note One aka NO"))))))

(ert-deftest vulpea-ui-test-group-outgoing-mentions-keeps-distinct-lines ()
  "Distinct lines for the same note are kept, in original order."
  (let* ((note (vulpea-ui-test--make-mock-note "n1" "Note One"))
         (groups (vulpea-ui--group-outgoing-mentions
                  (list (list :note note :line 3 :context "first")
                        (list :note note :line 3 :context "first")
                        (list :note note :line 8 :context "second")))))
    (should (= (length groups) 1))
    (should (equal (plist-get (car groups) :mentions)
                   (list (list :line 3 :context "first")
                         (list :line 8 :context "second"))))))


;;; Mention filter tests

(ert-deftest vulpea-ui-test-filter-mentions-identity-keeps-all ()
  "The default identity filter keeps every mention with a note."
  (let* ((a (vulpea-ui-test--make-mock-note "a" "Alpha"))
         (b (vulpea-ui-test--make-mock-note "b" "Beta"))
         (mentions (list (list :note a :line 1 :context "x")
                         (list :note b :line 2 :context "y"))))
    (should (equal (vulpea-ui--filter-mentions mentions #'identity) mentions))))

(ert-deftest vulpea-ui-test-filter-mentions-predicate ()
  "A predicate drops mentions whose note it rejects."
  (let* ((keep (vulpea-ui-test--make-mock-note "k" "Keep"))
         (skip (vulpea-ui-test--make-mock-note "s" "Skip"))
         (mentions (list (list :note keep :line 1 :context "x")
                         (list :note skip :line 2 :context "y")))
         (filtered (vulpea-ui--filter-mentions
                    mentions
                    (lambda (n) (not (equal (vulpea-note-title n) "Skip"))))))
    (should (= (length filtered) 1))
    (should (eq (plist-get (car filtered) :note) keep))))

(ert-deftest vulpea-ui-test-filter-mentions-drops-noteless ()
  "Mentions without a note are dropped even under identity."
  (let* ((a (vulpea-ui-test--make-mock-note "a" "Alpha"))
         (mentions (list (list :note nil :line 1 :context "x")
                         (list :note a :line 2 :context "y"))))
    (should (equal (vulpea-ui--filter-mentions mentions #'identity)
                   (list (list :note a :line 2 :context "y"))))))


;;; Mention link action tests

(vui-defcomponent vulpea-ui-test--outgoing-mention-wrap (mention note path)
  "Test wrapper rendering a single outgoing MENTION line."
  :render (vulpea-ui--render-outgoing-mention mention note path))

(vui-defcomponent vulpea-ui-test--outgoing-group-wrap (group path)
  "Test wrapper rendering an outgoing GROUP."
  :render (vulpea-ui--render-outgoing-group group path))

(ert-deftest vulpea-ui-test-render-outgoing-mention-link-before-context ()
  "The link button renders before the context text, not after it."
  (let ((note (make-vulpea-note :id "n1" :title "Cab"))
        (mention (list :line 2 :context "had Cab today")))
    (with-temp-buffer
      (vui-mount (vui-component 'vulpea-ui-test--outgoing-mention-wrap
                   :mention mention :note note :path "/tmp/x.org")
                 (buffer-name))
      (let ((s (buffer-substring-no-properties (point-min) (point-max))))
        (should (string-match-p "link" s))
        (should (string-match-p "had Cab today" s))
        (should (< (string-match "link" s)
                   (string-match "had Cab today" s)))))))

(ert-deftest vulpea-ui-test-link-action-does-not-refresh ()
  "Linking a single mention does not trigger a sidebar refresh.
A refresh would re-scan and reset point to the top of the sidebar."
  (let* ((dir (make-temp-file "vui-nr-" t))
         (f (expand-file-name "note.org" dir))
         (note (make-vulpea-note :id "tid" :title "Target"))
         (refreshed nil))
    (unwind-protect
        (progn
          (with-temp-file f (insert "Mention Target here.\n"))
          (let ((note-buf (find-file-noselect f)))
            (unwind-protect
                (cl-letf (((symbol-function 'vulpea-ui-sidebar-refresh)
                           (lambda () (setq refreshed t))))
                  (vulpea-ui--link-mention-action f 1 note)
                  (should-not refreshed)
                  (with-current-buffer note-buf
                    (should (string-match-p
                             (regexp-quote "[[id:tid][Target]]")
                             (buffer-string)))))
              (kill-buffer note-buf))))
      (delete-directory dir t))))

(ert-deftest vulpea-ui-test-link-action-cjk ()
  "A title inside text without spaces is linked (issue #88).
The scan finds 金阁寺 inside 又名金阁寺, so the link button has to too."
  (let* ((dir (make-temp-file "vui-cjk-" t))
         (f (expand-file-name "note.org" dir))
         (note (make-vulpea-note :id "tid" :title "金阁寺")))
    (unwind-protect
        (progn
          (with-temp-file f (insert "又名金阁寺。\n"))
          (let ((note-buf (find-file-noselect f)))
            (unwind-protect
                (progn
                  (vulpea-ui--link-mention-action f 1 note)
                  (should (equal (with-current-buffer note-buf
                                   (buffer-string))
                                 "又名[[id:tid][金阁寺]]。\n")))
              (with-current-buffer note-buf (set-buffer-modified-p nil))
              (kill-buffer note-buf))))
      (delete-directory dir t))))

(ert-deftest vulpea-ui-test-link-group-action-does-not-refresh ()
  "Linking a whole group does not trigger a sidebar refresh."
  (let* ((dir (make-temp-file "vui-nrg-" t))
         (f (expand-file-name "note.org" dir))
         (note (make-vulpea-note :id "tid" :title "Target"))
         (refreshed nil))
    (unwind-protect
        (progn
          (with-temp-file f (insert "Target a\nTarget b\n"))
          (let ((note-buf (find-file-noselect f)))
            (unwind-protect
                (cl-letf (((symbol-function 'vulpea-ui-sidebar-refresh)
                           (lambda () (setq refreshed t))))
                  (vulpea-ui--link-group-action
                   f note (list (list :line 1 :context "Target a")
                                (list :line 2 :context "Target b")))
                  (should-not refreshed)
                  (with-current-buffer note-buf
                    (let ((s (buffer-string)))
                      ;; The title "Target" links word-bounded, so " a"/" b"
                      ;; remain after each inserted link.
                      (should (string-match-p
                               (regexp-quote "[[id:tid][Target]] a") s))
                      (should (string-match-p
                               (regexp-quote "[[id:tid][Target]] b") s)))))
              (kill-buffer note-buf))))
      (delete-directory dir t))))

(ert-deftest vulpea-ui-test-link-action-keeps-sidebar-point ()
  "Linking from the sidebar leaves point where it was, not at the top."
  (let* ((dir (make-temp-file "vui-pt-" t))
         (f (expand-file-name "note.org" dir))
         (note (make-vulpea-note :id "tid" :title "Target"))
         (group (list :note note
                      :mentions (list (list :line 1 :context "Target one")
                                      (list :line 2 :context "Target two")))))
    (unwind-protect
        (progn
          (with-temp-file f (insert "Target one\nTarget two\n"))
          (let ((note-buf (find-file-noselect f)))
            (unwind-protect
                (with-temp-buffer
                  (vui-mount (vui-component 'vulpea-ui-test--outgoing-group-wrap
                               :group group :path f)
                             (buffer-name))
                  ;; Park point on the second mention's link button: skip the
                  ;; group's "link all" and the first mention's "link".
                  (goto-char (point-min))
                  (should (search-forward "link" nil t))
                  (should (search-forward "link" nil t))
                  (should (search-forward "link" nil t))
                  (let ((parked (point)))
                    (vulpea-ui--link-mention-action f 1 note)
                    (should (= (point) parked))
                    (should (/= (point) (point-min)))))
              (kill-buffer note-buf))))
      (delete-directory dir t))))


;;; Async display-state tests

(ert-deftest vulpea-ui-test-mentions-display-ready-updates-ref ()
  "A ready result shows the fresh data and caches it under its note id."
  (let ((ref (list nil)))
    (should (equal (vulpea-ui--mentions-display-data 'ready "n1" '(a b) ref)
                   '(shown a b)))
    (should (equal (car ref) '("n1" a b)))))

(ert-deftest vulpea-ui-test-mentions-display-pending-keeps-list ()
  "While re-scanning the same note, the previously loaded list stays shown.
This is what keeps point from jumping to the top on refresh."
  (let ((ref (list nil)))
    (vulpea-ui--mentions-display-data 'ready "n1" '(m1 m2) ref)
    (should (equal (vulpea-ui--mentions-display-data 'pending "n1" nil ref)
                   '(shown m1 m2)))))

(ert-deftest vulpea-ui-test-mentions-display-pending-other-note ()
  "Cached data is never reused for a different note."
  (let ((ref (list nil)))
    (vulpea-ui--mentions-display-data 'ready "n1" '(m1) ref)
    (should (equal (vulpea-ui--mentions-display-data 'pending "n2" nil ref)
                   '(loading)))))

(ert-deftest vulpea-ui-test-mentions-display-pending-first-load ()
  "With nothing cached, a pending result is the loading state."
  (let ((ref (list nil)))
    (should (equal (vulpea-ui--mentions-display-data 'pending "n1" nil ref)
                   '(loading)))))

(ert-deftest vulpea-ui-test-mentions-display-error ()
  "An error result is the error state regardless of any cache."
  (let ((ref (list '("n1" m1))))
    (should (equal (vulpea-ui--mentions-display-data 'error "n1" nil ref)
                   '(error)))))


;;; Mode tests

(ert-deftest vulpea-ui-test-mode-keymap ()
  "Test that sidebar mode has expected keybindings."
  (should (eq (lookup-key vulpea-ui-sidebar-mode-map (kbd "q"))
              'vulpea-ui-sidebar-close))
  (should (eq (lookup-key vulpea-ui-sidebar-mode-map (kbd "g"))
              'vulpea-ui-sidebar-refresh)))


;;; Integration tests (require display to be available)

(ert-deftest vulpea-ui-test-sidebar-open-close ()
  "Test opening and closing sidebar."
  :tags '(:integration)
  (skip-unless (vulpea-ui-test--can-create-frames-p))
  (vulpea-ui-test--with-temp-frame
    ;; Open sidebar
    (vulpea-ui-sidebar-open)
    (should (vulpea-ui--sidebar-visible-p))
    (should (vulpea-ui--get-sidebar-buffer))
    (should (vulpea-ui--get-sidebar-window))
    ;; Close sidebar
    (vulpea-ui-sidebar-close)
    (should-not (vulpea-ui--sidebar-visible-p))
    (should-not (vulpea-ui--get-sidebar-buffer))))

(ert-deftest vulpea-ui-test-sidebar-toggle ()
  "Test toggling sidebar."
  :tags '(:integration)
  (skip-unless (vulpea-ui-test--can-create-frames-p))
  (vulpea-ui-test--with-temp-frame
    ;; Initially hidden
    (should-not (vulpea-ui--sidebar-visible-p))
    ;; Toggle on
    (vulpea-ui-sidebar-toggle)
    (should (vulpea-ui--sidebar-visible-p))
    ;; Toggle off
    (vulpea-ui-sidebar-toggle)
    (should-not (vulpea-ui--sidebar-visible-p))))


;;; Org link cleaning tests

(ert-deftest vulpea-ui-test-clean-org-links-nil ()
  "Test cleaning nil text."
  (should (null (vulpea-ui--clean-org-links nil))))

(ert-deftest vulpea-ui-test-clean-org-links-no-links ()
  "Test cleaning text without links."
  (should (equal (vulpea-ui--clean-org-links "plain text") "plain text")))

(ert-deftest vulpea-ui-test-clean-org-links-with-description ()
  "Test cleaning link with description."
  (should (equal (vulpea-ui--clean-org-links "before [[id:123][Description]] after")
                 "before Description after")))

(ert-deftest vulpea-ui-test-clean-org-links-bare-link ()
  "Test cleaning bare link without description."
  (should (equal (vulpea-ui--clean-org-links "before [[id:123]] after")
                 "before after")))

(ert-deftest vulpea-ui-test-clean-org-links-multiple ()
  "Test cleaning multiple links."
  (should (equal (vulpea-ui--clean-org-links "[[id:1][One]] and [[id:2][Two]]")
                 "One and Two")))


;;; Org markup cleaning tests (public API)

(ert-deftest vulpea-ui-test-clean-org-markup-nil ()
  "Test cleaning nil text."
  (should (null (vulpea-ui-clean-org-markup nil))))

(ert-deftest vulpea-ui-test-clean-org-markup-plain-text ()
  "Test cleaning text without markup."
  (should (equal (vulpea-ui-clean-org-markup "plain text") "plain text")))

(ert-deftest vulpea-ui-test-clean-org-markup-link-with-description ()
  "Test cleaning link with description."
  (should (equal (vulpea-ui-clean-org-markup "see [[https://example.com][Example]]")
                 "see Example")))

(ert-deftest vulpea-ui-test-clean-org-markup-bare-url ()
  "Test cleaning bare URL link keeps the URL."
  (should (equal (vulpea-ui-clean-org-markup "visit [[https://example.com]]")
                 "visit https://example.com")))

(ert-deftest vulpea-ui-test-clean-org-markup-bare-id-link ()
  "Test cleaning bare id link removes it."
  (should (equal (vulpea-ui-clean-org-markup "see [[id:abc123]] here")
                 "see here")))

(ert-deftest vulpea-ui-test-clean-org-markup-drawer ()
  "Test cleaning property drawer."
  (should (equal (vulpea-ui-clean-org-markup
                  "before\n:PROPERTIES:\n:ID: abc\n:END:\nafter")
                 "before\nafter")))

(ert-deftest vulpea-ui-test-clean-org-markup-metadata ()
  "Test cleaning metadata lines."
  (should (equal (vulpea-ui-clean-org-markup
                  "#+TITLE: My Note\n#+FILETAGS: :tag1:tag2:\nContent here")
                 "Content here")))

(ert-deftest vulpea-ui-test-clean-org-markup-whitespace ()
  "Test cleaning multiple spaces."
  (should (equal (vulpea-ui-clean-org-markup "hello    world")
                 "hello world")))

(ert-deftest vulpea-ui-test-clean-org-markup-combined ()
  "Test cleaning combined markup."
  (should (equal (vulpea-ui-clean-org-markup
                  "#+TITLE: Test\n:PROPERTIES:\n:ID: x\n:END:\nSee [[id:y][Note]] for  details")
                 "See Note for details")))


;;; Context type detection tests

(ert-deftest vulpea-ui-test-detect-context-meta ()
  "Test detecting meta context."
  (should (eq (vulpea-ui--detect-context-type 1 "- key :: value")
              'meta)))

(ert-deftest vulpea-ui-test-detect-context-header ()
  "Test detecting header context."
  (should (eq (vulpea-ui--detect-context-type 1 "* Heading")
              'header))
  (should (eq (vulpea-ui--detect-context-type 1 "** Subheading")
              'header)))

(ert-deftest vulpea-ui-test-detect-context-table ()
  "Test detecting table context."
  (should (eq (vulpea-ui--detect-context-type 1 "| cell1 | cell2 |")
              'table)))

(ert-deftest vulpea-ui-test-detect-context-list ()
  "Test detecting list context."
  (should (eq (vulpea-ui--detect-context-type 1 "- item")
              'list))
  (should (eq (vulpea-ui--detect-context-type 1 "1. numbered")
              'list)))

(ert-deftest vulpea-ui-test-detect-context-prose ()
  "Test detecting prose context."
  (should (eq (vulpea-ui--detect-context-type 1 "Just regular text")
              'prose)))


;;; Backlinks sorting tests

(ert-deftest vulpea-ui-test-sort-backlinks-nil ()
  "Test sorting with nil configuration."
  (let ((vulpea-ui-backlinks-sort nil)
        (groups (list (list :file-note (vulpea-ui-test--make-mock-note "1" "Zebra"))
                      (list :file-note (vulpea-ui-test--make-mock-note "2" "Apple")))))
    (let ((sorted (vulpea-ui--sort-backlink-groups groups)))
      ;; Should remain in original order
      (should (equal (vulpea-note-title (plist-get (nth 0 sorted) :file-note)) "Zebra"))
      (should (equal (vulpea-note-title (plist-get (nth 1 sorted) :file-note)) "Apple")))))

(ert-deftest vulpea-ui-test-sort-backlinks-title-asc ()
  "Test sorting by title ascending."
  (let ((vulpea-ui-backlinks-sort 'title-asc)
        (groups (list (list :file-note (vulpea-ui-test--make-mock-note "1" "Zebra"))
                      (list :file-note (vulpea-ui-test--make-mock-note "2" "Apple")))))
    (let ((sorted (vulpea-ui--sort-backlink-groups groups)))
      (should (equal (vulpea-note-title (plist-get (nth 0 sorted) :file-note)) "Apple"))
      (should (equal (vulpea-note-title (plist-get (nth 1 sorted) :file-note)) "Zebra")))))

(ert-deftest vulpea-ui-test-sort-backlinks-title-desc ()
  "Test sorting by title descending."
  (let ((vulpea-ui-backlinks-sort 'title-desc)
        (groups (list (list :file-note (vulpea-ui-test--make-mock-note "1" "Apple"))
                      (list :file-note (vulpea-ui-test--make-mock-note "2" "Zebra")))))
    (let ((sorted (vulpea-ui--sort-backlink-groups groups)))
      (should (equal (vulpea-note-title (plist-get (nth 0 sorted) :file-note)) "Zebra"))
      (should (equal (vulpea-note-title (plist-get (nth 1 sorted) :file-note)) "Apple")))))


;;; Parse buffers must not run user mode hooks (issue #63)

(ert-deftest vulpea-ui-test-setup-org-mode-skips-mode-hooks ()
  "Test that parse buffers never run `org-mode-hook'.
Regression test for issue #63: with the documented recipe
\(`vulpea-ui-sidebar-open' on `org-mode-hook'), running user hooks in
throwaway parse buffers re-enters the sidebar machinery from a temp
buffer."
  (let* ((hook-ran nil)
         (probe (lambda () (setq hook-ran t))))
    (unwind-protect
        (progn
          (add-hook 'org-mode-hook probe)
          (with-temp-buffer
            (insert "* Heading\n")
            (vulpea-ui--setup-org-mode)
            (should (derived-mode-p 'org-mode)))
          (should-not hook-ran))
      (remove-hook 'org-mode-hook probe))))

(ert-deftest vulpea-ui-test-parse-headings-skips-mode-hooks ()
  "Test that parsing headings does not run `org-mode-hook'."
  (let* ((hook-ran nil)
         (probe (lambda () (setq hook-ran t)))
         (temp-file (make-temp-file "vulpea-ui-test" nil ".org"))
         (note (vulpea-ui-test--make-mock-note "test-hooks" "Test hooks")))
    (setf (vulpea-note-path note) temp-file)
    (unwind-protect
        (progn
          (with-temp-file temp-file
            (insert "* Heading One\nbody\n* Heading Two\nbody\n"))
          (add-hook 'org-mode-hook probe)
          (let ((headings (vulpea-ui--parse-headings note)))
            (should (= (length headings) 2)))
          (should-not hook-ran))
      (remove-hook 'org-mode-hook probe)
      (delete-file temp-file))))


;;; Deferred sidebar open (issue #63)

(defun vulpea-ui-test--deferred-p (buffer)
  "Return non-nil when BUFFER carries a parked sidebar open."
  (memq #'vulpea-ui--open-on-display
        (buffer-local-value 'window-buffer-change-functions buffer)))

(defun vulpea-ui-test--deferred-timers ()
  "Return the pending vulpea-ui layout timers."
  (seq-filter (lambda (timer)
                (memq (timer--function timer)
                      '(vulpea-ui--run-scheduled-sync
                        vulpea-ui--open-deferred)))
              timer-list))

(defun vulpea-ui-test--flush-deferred ()
  "Run every pending vulpea-ui layout timer now, as the command loop would."
  (dolist (timer (vulpea-ui-test--deferred-timers))
    (timer-event-handler timer)))

(ert-deftest vulpea-ui-test-main-window-p ()
  "Test the main-window predicate on ordinary and minibuffer windows."
  (should (vulpea-ui--main-window-p (frame-selected-window)))
  (should-not (vulpea-ui--main-window-p (minibuffer-window))))

(ert-deftest vulpea-ui-test-buffer-main-window ()
  "Test main-window lookup for displayed and hidden buffers."
  (let ((shown (window-buffer (frame-selected-window)))
        (hidden (generate-new-buffer "vulpea-ui-test-hidden.org")))
    (unwind-protect
        (progn
          (should (vulpea-ui--buffer-main-window shown))
          (should-not (vulpea-ui--buffer-main-window hidden)))
      (kill-buffer hidden))))

(ert-deftest vulpea-ui-test-sidebar-open-defers-for-undisplayed-buffer ()
  "Test that opening from an undisplayed buffer defers instead.
This is the `org-mode-hook' during `find-file-noselect' case: the
buffer enters `org-mode' before any window shows it (previews like
dired-preview, issue #63).  The deferral must live in the buffer, not
in global state, so it costs nothing while parked and dies with the
buffer."
  (let ((buf (generate-new-buffer "vulpea-ui-test-defer.org")))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (vulpea-ui-sidebar-open))
          (should-not (vulpea-ui--get-sidebar-buffer))
          (should (vulpea-ui-test--deferred-p buf))
          ;; No global machinery: the default hook value is untouched.
          (should-not (memq #'vulpea-ui--open-on-display
                            (default-value
                             'window-buffer-change-functions))))
      (kill-buffer buf))))

(ert-deftest vulpea-ui-test-sidebar-open-deferred-fires-when-displayed ()
  "Test that a deferred open happens once the buffer is displayed."
  (let ((buf (generate-new-buffer "vulpea-ui-test-defer.org"))
        (original (window-buffer (frame-selected-window))))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (vulpea-ui-sidebar-open))
          (should-not (vulpea-ui--get-sidebar-buffer))
          ;; Show the buffer in the main window and run the parked
          ;; hook with it, as redisplay would.
          (set-window-buffer (frame-selected-window) buf)
          (vulpea-ui--open-on-display (frame-selected-window))
          ;; The deferral is one-shot, and it unparks right away...
          (should-not (vulpea-ui-test--deferred-p buf))
          ;; ...but the open itself waits for the command loop, so the
          ;; window change functions never see the layout change.
          (should-not (vulpea-ui--get-sidebar-buffer))
          (vulpea-ui-test--flush-deferred)
          (should (vulpea-ui--get-sidebar-buffer)))
      (vulpea-ui-sidebar-close)
      (set-window-buffer (frame-selected-window) original)
      (kill-buffer buf))))

(ert-deftest vulpea-ui-test-sidebar-open-deferred-ignores-side-window ()
  "Test that showing a parked buffer in a side window opens nothing.
This is the dired-preview case: previews land in side windows and
must keep the open parked."
  (let ((buf (generate-new-buffer "vulpea-ui-test-defer.org"))
        (side-win nil))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (vulpea-ui-sidebar-open))
          (setq side-win (display-buffer-in-side-window
                          buf '((side . left) (slot . -1))))
          (skip-unless (window-live-p side-win))
          (vulpea-ui--open-on-display side-win)
          (should-not (vulpea-ui--get-sidebar-buffer))
          ;; Still parked for a later real visit.
          (should (vulpea-ui-test--deferred-p buf)))
      (when (window-live-p side-win)
        (delete-window side-win))
      (kill-buffer buf))))

(ert-deftest vulpea-ui-test-sidebar-open-skips-internal-buffers ()
  "Test that internal (space-named) buffers never open or defer."
  (let ((buf (generate-new-buffer " *vulpea-ui-test-internal*")))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (vulpea-ui-sidebar-open))
          (should-not (vulpea-ui--get-sidebar-buffer))
          (should-not (vulpea-ui-test--deferred-p buf)))
      (kill-buffer buf))))

(ert-deftest vulpea-ui-test-sidebar-open-interactive-opens-now ()
  "Test that an explicit interactive call opens without deferring.
The displayed-in-a-main-window gate is for hook calls; a user running
the command from an undisplayed buffer or a side window must not have
it silently swallowed."
  (let ((buf (generate-new-buffer "vulpea-ui-test-defer.org")))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (call-interactively #'vulpea-ui-sidebar-open))
          (should (vulpea-ui--get-sidebar-buffer))
          (should-not (vulpea-ui-test--deferred-p buf))
          (vulpea-ui-sidebar-close)
          ;; FORCE behaves the same for programmatic explicit calls
          ;; (e.g. `vulpea-ui-sidebar-toggle').
          (with-current-buffer buf
            (vulpea-ui-sidebar-open :force))
          (should (vulpea-ui--get-sidebar-buffer))
          (should-not (vulpea-ui-test--deferred-p buf)))
      (vulpea-ui-sidebar-close)
      (kill-buffer buf))))

(ert-deftest vulpea-ui-test-sidebar-open-noop-while-rendering ()
  "Test that re-entrant opens during a render are ignored.
Not even FORCE overrides this: the guard exists so a parse buffer
entering `org-mode' mid-render cannot recurse into the machinery."
  (let ((vulpea-ui--rendering t))
    (vulpea-ui-sidebar-open)
    (vulpea-ui-sidebar-open :force)
    (should-not (vulpea-ui--get-sidebar-buffer))))


(ert-deftest vulpea-ui-test-sidebar-open-deferred-skips-existing-sidebar ()
  "Test that a parked open does nothing once the frame has a sidebar.
The buffer-change hook that fires the parked open also drives the
tracking machinery, which picks the note up on its own; a second open
would render twice."
  (let ((buf (generate-new-buffer "vulpea-ui-test-defer.org"))
        (original (window-buffer (frame-selected-window)))
        (opens 0))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (vulpea-ui-sidebar-open))
          ;; The frame gets a sidebar before the parked open fires.
          (get-buffer-create (vulpea-ui--sidebar-buffer-name))
          (set-window-buffer (frame-selected-window) buf)
          (cl-letf (((symbol-function 'vulpea-ui--open-sidebar-in-frame)
                     (lambda (_frame) (cl-incf opens))))
            (vulpea-ui--open-on-display (frame-selected-window))
            (vulpea-ui-test--flush-deferred))
          (should (= opens 0))
          (should-not (vulpea-ui-test--deferred-p buf)))
      (set-window-buffer (frame-selected-window) original)
      (vulpea-ui-sidebar-close)
      (kill-buffer buf))))


;;; Deferred sidebar layout (issue #75)

(defmacro vulpea-ui-test--with-sidebar-buffer (note &rest body)
  "Run BODY with a sidebar buffer for the selected frame showing NOTE.
The buffer is created without a window; BODY decides whether to show
it.  Everything is torn down afterwards, pending timers included."
  (declare (indent 1))
  `(let ((sidebar-buf (get-buffer-create (vulpea-ui--sidebar-buffer-name))))
     (unwind-protect
         (progn
           (with-current-buffer sidebar-buf
             (setq vulpea-ui--current-note ,note))
           ,@body)
       (let ((win (get-buffer-window sidebar-buf)))
         (when (window-live-p win)
           (ignore-errors (delete-window win))))
       (vulpea-ui--teardown-hooks)
       (remhash (selected-frame) vulpea-ui--sidebar-auto-hidden)
       (kill-buffer sidebar-buf))))

(ert-deftest vulpea-ui-test-on-buffer-change-defers-auto-hide ()
  "Test that auto-hide leaves the window change functions untouched.
`vulpea-ui--on-buffer-change' runs from the window change functions,
and a window deleted there is folded into the state Emacs records at
the end of the same run, so modes laying themselves out from those
hooks (visual-fill-column) stay one layout behind (see
https://github.com/d12frosted/vulpea-ui/issues/75).  The hook must
only schedule; the sidebar window goes away once the command loop
runs the timer."
  (save-window-excursion
    (let ((other (generate-new-buffer " *vulpea-ui-test-other*")))
      (vulpea-ui-test--with-sidebar-buffer
          (vulpea-ui-test--make-mock-note "issue-75" "Issue 75")
        (unwind-protect
            (let ((vulpea-ui-sidebar-auto-hide t)
                  (frame (selected-frame)))
              (delete-other-windows)
              (switch-to-buffer other)
              (vulpea-ui--create-sidebar-window sidebar-buf)
              (should (vulpea-ui--sidebar-visible-p frame))
              ;; As redisplay would call it: a non-note buffer is in
              ;; the main window while the sidebar shows a note.
              (vulpea-ui--on-buffer-change frame)
              (should (vulpea-ui--sidebar-visible-p frame))
              (should-not (gethash frame vulpea-ui--sidebar-auto-hidden))
              (vulpea-ui-test--flush-deferred)
              (should-not (vulpea-ui--sidebar-visible-p frame))
              (should (gethash frame vulpea-ui--sidebar-auto-hidden))
              (should-not (vulpea-ui-test--deferred-timers)))
          (kill-buffer other))))))

(ert-deftest vulpea-ui-test-on-buffer-change-defers-auto-show ()
  "Test that re-showing an auto-hidden sidebar is deferred as well.
Creating the side window resizes the main window just like deleting it
does, so it has to wait for the command loop too."
  (save-window-excursion
    (let* ((note (vulpea-ui-test--make-mock-note "issue-75" "Issue 75"))
           (note-buf (generate-new-buffer "vulpea-ui-test-note.org")))
      (vulpea-ui-test--with-sidebar-buffer note
        (unwind-protect
            (let ((frame (selected-frame)))
              (delete-other-windows)
              (switch-to-buffer note-buf)
              (puthash frame t vulpea-ui--sidebar-auto-hidden)
              (cl-letf (((symbol-function 'vulpea-ui--get-note-from-buffer)
                         (lambda (buf) (when (eq buf note-buf) note))))
                (vulpea-ui--on-buffer-change frame)
                (should-not (vulpea-ui--sidebar-visible-p frame))
                (should (gethash frame vulpea-ui--sidebar-auto-hidden))
                (vulpea-ui-test--flush-deferred))
              (should (vulpea-ui--sidebar-visible-p frame))
              (should-not (gethash frame vulpea-ui--sidebar-auto-hidden)))
          (kill-buffer note-buf))))))

(ert-deftest vulpea-ui-test-on-buffer-change-coalesces-per-frame ()
  "Test that repeated hook calls arm a single timer per frame.
The hook sits on both `window-buffer-change-functions' and
`window-selection-change-functions', so one redisplay calls it twice."
  (vulpea-ui-test--with-sidebar-buffer nil
    (let ((frame (selected-frame)))
      (vulpea-ui--on-buffer-change frame)
      (vulpea-ui--on-buffer-change frame)
      (vulpea-ui--on-buffer-change frame)
      (should (= (length (vulpea-ui-test--deferred-timers)) 1))
      (vulpea-ui-test--flush-deferred)
      (should-not (vulpea-ui-test--deferred-timers))
      ;; Once fired, the next change arms a new one.
      (vulpea-ui--on-buffer-change frame)
      (should (= (length (vulpea-ui-test--deferred-timers)) 1)))))

(ert-deftest vulpea-ui-test-on-buffer-change-skips-frames-without-sidebar ()
  "Test that the hook arms nothing for a frame that has no sidebar.
The hook is global once any frame has a sidebar; frames without one
must not pay a timer per window change."
  (should-not (vulpea-ui--get-sidebar-buffer))
  (vulpea-ui--on-buffer-change (selected-frame))
  (should-not (vulpea-ui-test--deferred-timers)))

(ert-deftest vulpea-ui-test-scheduled-sync-survives-closed-sidebar ()
  "Test that a pending sync is harmless once the sidebar is gone.
The sidebar can be closed between the hook and the timer; the timer
must then do nothing rather than act on stale state."
  (let ((frame (selected-frame))
        (sidebar-buf (get-buffer-create (vulpea-ui--sidebar-buffer-name))))
    (vulpea-ui--on-buffer-change frame)
    (should (vulpea-ui-test--deferred-timers))
    (kill-buffer sidebar-buf)
    (vulpea-ui-test--flush-deferred)
    (should-not (vulpea-ui--get-sidebar-buffer))
    (should-not (vulpea-ui-test--deferred-timers))))

(ert-deftest vulpea-ui-test-teardown-cancels-scheduled-sync ()
  "Test that tearing the hooks down drops pending syncs with them."
  (let ((frame (selected-frame))
        (sidebar-buf (get-buffer-create (vulpea-ui--sidebar-buffer-name))))
    (unwind-protect
        (progn
          (vulpea-ui--on-buffer-change frame)
          (should (vulpea-ui-test--deferred-timers))
          (vulpea-ui--teardown-hooks)
          (should-not (vulpea-ui-test--deferred-timers)))
      (kill-buffer sidebar-buf))))


;;; Parse headings tests

(ert-deftest vulpea-ui-test-parse-headings-with-attachment-link ()
  "Test that parsing headings works with attachment links.
Regression test for issue #21: inline image previews in temp
buffers crash because `org-attach-id-dir' is relative and the
buffer has no filename."
  (let* ((temp-file (make-temp-file "vulpea-ui-test" nil ".org"))
         (note (make-vulpea-note
                :id "test-attach"
                :path temp-file
                :level 0
                :pos 1
                :title "Test with attachment"
                :primary-title "Test with attachment"
                :aliases nil
                :tags nil
                :links nil
                :properties nil
                :meta nil)))
    (unwind-protect
        (progn
          (with-temp-file temp-file
            (insert "#+startup: inlineimages\n"
                    "* Heading One\n"
                    "Some text with [[attachment:image.png]]\n"
                    "* Heading Two\n"
                    "More content\n"))
          (let ((headings (vulpea-ui--parse-headings note)))
            (should (= (length headings) 2))
            (should (equal (plist-get (nth 0 headings) :title) "Heading One"))
            (should (equal (plist-get (nth 1 headings) :title) "Heading Two"))))
      (delete-file temp-file))))

(ert-deftest vulpea-ui-test-parse-headings-cleans-org-markup ()
  "Test that heading titles are stripped of org markup.
Regression test for issue #20: outline headings were shown with
raw org markup such as links and emphasis."
  (let* ((temp-file (make-temp-file "vulpea-ui-test" nil ".org"))
         (note (make-vulpea-note
                :id "test-markup"
                :path temp-file
                :level 0
                :pos 1
                :title "Test with markup"
                :primary-title "Test with markup"
                :aliases nil
                :tags nil
                :links nil
                :properties nil
                :meta nil)))
    (unwind-protect
        (progn
          (with-temp-file temp-file
            (insert "* See [[id:abc123][Other Note]]\n"
                    "Some content\n"
                    "* Visit [[https://example.com][Example]] now\n"
                    "More content\n"))
          (let ((headings (vulpea-ui--parse-headings note)))
            (should (= (length headings) 2))
            (should (equal (plist-get (nth 0 headings) :title) "See Other Note"))
            (should (equal (plist-get (nth 1 headings) :title) "Visit Example now"))))
      (delete-file temp-file))))


;;; Tasks widget tests

(defconst vulpea-ui-test--tasks-content
  "#+title: Tasks Test
#+TODO: TODO NEXT | DONE CANCELLED

* TODO Write report
* DONE Old thing
* Plain heading
** NEXT Call Alice
* TODO [#A] Project :project:
** TODO Draft outline
** DONE Finished step
*** TODO Leftover under done
* Archived :ARCHIVE:
** TODO Hidden task
* TODO Write report
"
  "Org file content used by the tasks widget tests.
Six open tasks: keywords from the #+TODO line, a priority, nesting
under a task and under a done task, an archived subtree to skip, and
a duplicate title.")

(defconst vulpea-ui-test--three-tasks
  "* TODO First\n* TODO Second\n* TODO Third\n"
  "Three sibling tasks for the state change tests.")

(defmacro vulpea-ui-test--with-tasks-buffer (content &rest body)
  "Visit a temp org file holding CONTENT and run BODY in its buffer.
BODY sees `path', `buf' and `note', a file-level note for the file.
Org settings that change what `org-todo' does are pinned to their
defaults.  The buffer and file are cleaned up afterwards."
  (declare (indent 1))
  `(let ((org-todo-keywords '((sequence "TODO" "DONE")))
         (org-log-done nil)
         (org-use-fast-todo-selection nil)
         (path (make-temp-file "vulpea-ui-test-tasks" nil ".org")))
     (unwind-protect
         (progn
           (with-temp-file path
             (insert ,content))
           (let ((buf (find-file-noselect path))
                 (note (make-vulpea-note
                        :id "tasks-file" :path path :level 0 :pos 1
                        :title "Tasks Test" :primary-title "Tasks Test")))
             (unwind-protect
                 (with-current-buffer buf
                   (ignore note)
                   ,@body)
               (with-current-buffer buf
                 (set-buffer-modified-p nil))
               (kill-buffer buf))))
       (delete-file path))))

(defmacro vulpea-ui-test--with-sidebar (note &rest body)
  "Mount the sidebar root for NOTE and run BODY in the sidebar buffer.
`vui-render-delay' is off, so a button press re-renders right away.
Widgets must already be registered.  The previous buffer is current
again afterwards."
  (declare (indent 1))
  `(let ((vui-render-delay nil)
         (sidebar (get-buffer-create "*vulpea-ui-tasks-test*")))
     (with-current-buffer sidebar
       (vulpea-ui-sidebar-mode))
     (unwind-protect
         (save-current-buffer
           (vui-mount (vui-component 'vulpea-ui-sidebar-root :note ,note)
                      (buffer-name sidebar))
           (set-buffer sidebar)
           ,@body)
       (kill-buffer sidebar))))

(defun vulpea-ui-test--task-titles (tasks)
  "Return the titles of TASKS."
  (mapcar (lambda (task) (plist-get task :title)) tasks))

(defun vulpea-ui-test--indent-of (text)
  "Return the indentation of the line holding TEXT in the current buffer."
  (save-excursion
    (goto-char (point-min))
    (search-forward text)
    (current-indentation)))

(ert-deftest vulpea-ui-test-parse-tasks-open-only ()
  "Only headings with a keyword that is not a done one are tasks.
Done and plain headings are left out, and so is everything in an
archived subtree.  Keywords from the #+TODO line count."
  (vulpea-ui-test--with-tasks-buffer vulpea-ui-test--tasks-content
    (let ((tasks (vulpea-ui--parse-tasks note)))
      (should (equal (vulpea-ui-test--task-titles tasks)
                     '("Write report" "Call Alice" "Project" "Draft outline"
                       "Leftover under done" "Write report")))
      (should (equal (mapcar (lambda (task) (plist-get task :keyword)) tasks)
                     '("TODO" "NEXT" "TODO" "TODO" "TODO" "TODO"))))))

(ert-deftest vulpea-ui-test-parse-tasks-depth ()
  "A task's depth counts the tasks it is nested under.
Plain and done headings in between do not add to it."
  (vulpea-ui-test--with-tasks-buffer vulpea-ui-test--tasks-content
    (should (equal (mapcar (lambda (task) (plist-get task :depth))
                           (vulpea-ui--parse-tasks note))
                   '(0 0 0 1 1 0)))))

(ert-deftest vulpea-ui-test-parse-tasks-details ()
  "Tasks carry their priority, heading position and title index."
  (vulpea-ui-test--with-tasks-buffer vulpea-ui-test--tasks-content
    (let ((tasks (vulpea-ui--parse-tasks note)))
      (should (eq (plist-get (nth 2 tasks) :priority) ?A))
      (should-not (plist-get (nth 0 tasks) :priority))
      ;; The duplicate title is told apart by its index.
      (should (= (plist-get (nth 0 tasks) :index) 0))
      (should (= (plist-get (nth 5 tasks) :index) 1))
      (dolist (task tasks)
        (goto-char (plist-get task :pos))
        (should (looking-at-p
                 (concat "\\*+ [A-Z]+ .*"
                         (regexp-quote (plist-get task :title)))))))))

(ert-deftest vulpea-ui-test-parse-tasks-narrowed ()
  "With a scope only the tasks inside the restriction are returned.
The whole file is still parsed, so keywords from a #+TODO line above
the restriction are known, and positions stay file positions."
  (vulpea-ui-test--with-tasks-buffer vulpea-ui-test--tasks-content
    (goto-char (point-min))
    (re-search-forward "^\\* Plain heading")
    (org-narrow-to-subtree)
    (let* ((scope (vulpea-ui-narrowing-scope note))
           (tasks (vulpea-ui--parse-tasks note scope)))
      (should scope)
      (should (equal (vulpea-ui-test--task-titles tasks) '("Call Alice")))
      (goto-char (plist-get (car tasks) :pos))
      (should (looking-at-p "\\*\\* NEXT Call Alice")))))

(ert-deftest vulpea-ui-test-parse-tasks-unsaved-edits ()
  "Tasks come from the live buffer, so unsaved edits show up."
  (vulpea-ui-test--with-tasks-buffer "* TODO Saved\n"
    (goto-char (point-max))
    (insert "* TODO Unsaved\n")
    (should (equal (vulpea-ui-test--task-titles (vulpea-ui--parse-tasks note))
                   '("Saved" "Unsaved")))))

(ert-deftest vulpea-ui-test-parse-tasks-follow-buffer-keywords ()
  "Tasks follow the todo keywords Org uses in the note's buffer.
A #+TODO line added without refreshing Org does not count yet, as for
`org-todo' itself; once Org is refreshed it does, and the listed task
can change state."
  (vulpea-ui-test--with-tasks-buffer "* WAIT On hold\n* TODO Plain\n"
    (goto-char (point-min))
    (insert "#+TODO: WAIT | OVER\n")
    (should (equal (vulpea-ui-test--task-titles (vulpea-ui--parse-tasks note))
                   '("Plain")))
    (org-mode-restart)
    (let ((tasks (vulpea-ui--parse-tasks note)))
      (should (equal (vulpea-ui-test--task-titles tasks) '("On hold")))
      (should (vulpea-ui--task-change-state note (car tasks)))
      (should (string-match-p "^\\* OVER On hold" (buffer-string))))))

(ert-deftest vulpea-ui-test-parse-tasks-skip-commented ()
  "Commented headings and everything below them are not tasks."
  (vulpea-ui-test--with-tasks-buffer
      "* TODO COMMENT Commented\n* COMMENT Parent\n** TODO Child\n* TODO Real\n"
    (should (equal (vulpea-ui-test--task-titles (vulpea-ui--parse-tasks note))
                   '("Real")))))

(ert-deftest vulpea-ui-test-parse-tasks-unvisited-file ()
  "A file that no buffer visits is read from disk."
  (let ((path (make-temp-file "vulpea-ui-test-tasks" nil ".org")))
    (unwind-protect
        (progn
          (with-temp-file path
            (insert "* TODO On disk\n"))
          (should (equal (vulpea-ui-test--task-titles
                          (vulpea-ui--parse-tasks
                           (make-vulpea-note :id "x" :path path :level 0 :pos 1)))
                         '("On disk"))))
      (delete-file path))))

(ert-deftest vulpea-ui-test-task-locate ()
  "A task is found at its position, or by its title after an edit.
A task that is no longer open is not found."
  (vulpea-ui-test--with-tasks-buffer vulpea-ui-test--three-tasks
    (let ((second (nth 1 (vulpea-ui--parse-tasks note))))
      (should (= (vulpea-ui--task-locate second) (plist-get second :pos)))
      (goto-char (point-min))
      (insert "Some text above.\n")
      (goto-char (vulpea-ui--task-locate second))
      (should (looking-at-p "\\* TODO Second"))
      (re-search-forward "TODO" (line-end-position))
      (replace-match "DONE")
      (should-not (vulpea-ui--task-locate second)))))

(ert-deftest vulpea-ui-test-task-locate-duplicate-title ()
  "Of several tasks with one title, the one nearest the old position wins."
  (vulpea-ui-test--with-tasks-buffer
      "* TODO Same\nbody\n* TODO Other\n* TODO Same\n"
    (let ((later (nth 2 (vulpea-ui--parse-tasks note))))
      (goto-char (point-min))
      (insert "Shift.\n")
      (goto-char (vulpea-ui--task-locate later))
      (should (looking-at-p "\\* TODO Same"))
      (should (= (line-number-at-pos) 5)))))

(ert-deftest vulpea-ui-test-task-change-state ()
  "Changing a task's state runs `org-todo' on its heading."
  (vulpea-ui-test--with-tasks-buffer vulpea-ui-test--three-tasks
    (should (vulpea-ui--task-change-state
             note (nth 1 (vulpea-ui--parse-tasks note))))
    (should (equal (buffer-string)
                   "* TODO First\n* DONE Second\n* TODO Third\n"))))

(ert-deftest vulpea-ui-test-task-change-state-after-edit ()
  "An edit since the last render does not send the change elsewhere.
The stored position now lands on another heading; the task is found
by its title instead."
  (vulpea-ui-test--with-tasks-buffer vulpea-ui-test--three-tasks
    (let ((second (nth 1 (vulpea-ui--parse-tasks note))))
      (goto-char (point-min))
      (insert "* TODO Zeroth\n")
      (should (vulpea-ui--task-change-state note second))
      (should (equal (buffer-string)
                     (concat "* TODO Zeroth\n* TODO First\n"
                             "* DONE Second\n* TODO Third\n"))))))

(ert-deftest vulpea-ui-test-task-locate-skips-hidden-duplicates ()
  "Locating never lands on a same-titled task the list leaves out.
Archived and commented subtrees are not listed, so their tasks must
not be the ones that change."
  (vulpea-ui-test--with-tasks-buffer
      "* A :ARCHIVE:\n** TODO Same\n* COMMENT B\n** TODO Same\n* TODO Same\n"
    (let ((task (car (vulpea-ui--parse-tasks note))))
      (goto-char (point-min))
      (insert "Note.\n")
      (should (vulpea-ui--task-change-state note task))
      (should (equal (buffer-string)
                     (concat "Note.\n* A :ARCHIVE:\n** TODO Same\n"
                             "* COMMENT B\n** TODO Same\n* DONE Same\n"))))))

(ert-deftest vulpea-ui-test-task-change-state-outside-restriction ()
  "Without `vulpea-ui-respect-narrowing' every task is listed.
So a task outside the buffer's restriction must still change state."
  (vulpea-ui-test--with-tasks-buffer vulpea-ui-test--three-tasks
    (let ((vulpea-ui-respect-narrowing nil))
      (goto-char (point-min))
      (re-search-forward "^\\* TODO Second")
      (org-narrow-to-subtree)
      (let ((tasks (vulpea-ui--parse-tasks
                    note (vulpea-ui-narrowing-scope note))))
        (should (= (length tasks) 3))
        (should (vulpea-ui--task-change-state note (nth 2 tasks)))
        (widen)
        (should (equal (buffer-string)
                       "* TODO First\n* TODO Second\n* DONE Third\n"))))))

(ert-deftest vulpea-ui-test-task-change-state-ignores-region ()
  "An active region in the note's buffer does not redirect the change.
`org-todo' would otherwise act on every heading in the region."
  (vulpea-ui-test--with-tasks-buffer vulpea-ui-test--three-tasks
    (let ((transient-mark-mode t))
      (goto-char (point-min))
      (push-mark (point) t t)
      (forward-line 2)
      (should (vulpea-ui--task-change-state
               note (nth 2 (vulpea-ui--parse-tasks note))))
      (should (equal (buffer-string)
                     "* TODO First\n* TODO Second\n* DONE Third\n")))))

(ert-deftest vulpea-ui-test-task-change-state-linked-title ()
  "A title with a link is shown clean and still found for a change."
  (vulpea-ui-test--with-tasks-buffer "* TODO Call [[id:abc][Alice]]\n"
    (let ((task (car (vulpea-ui--parse-tasks note))))
      (should (equal (plist-get task :title) "Call Alice"))
      (should (vulpea-ui--task-change-state note task))
      (should (equal (buffer-string) "* DONE Call [[id:abc][Alice]]\n")))))

(ert-deftest vulpea-ui-test-parse-tasks-relative-setupfile ()
  "Keywords from a #+SETUPFILE given relative to the note count."
  (let* ((dir (make-temp-file "vulpea-ui-test-setup" t))
         (path (expand-file-name "note.org" dir))
         (default-directory temporary-file-directory))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "setup.org" dir)
            (insert "#+TODO: WAIT | OVER\n"))
          (with-temp-file path
            (insert "#+SETUPFILE: setup.org\n* WAIT On hold\n* OVER Finished\n"))
          (should (equal (vulpea-ui-test--task-titles
                          (vulpea-ui--parse-tasks
                           (make-vulpea-note :id "x" :path path :level 0 :pos 1)))
                         '("On hold"))))
      (delete-directory dir t))))

(ert-deftest vulpea-ui-test-task-jump-after-edit ()
  "A title click finds the task again after an edit moved it."
  (vulpea-ui-test--with-tasks-buffer vulpea-ui-test--three-tasks
    (let ((third (nth 2 (vulpea-ui--parse-tasks note)))
          (jumped nil))
      (goto-char (point-min))
      (insert "Some text above.\n")
      (cl-letf (((symbol-function 'vulpea-ui--jump-to-position)
                 (lambda (_note pos) (setq jumped pos))))
        (vulpea-ui--task-jump note third))
      (goto-char jumped)
      (should (looking-at-p "\\* TODO Third")))))

(ert-deftest vulpea-ui-test-jump-to-position-outside-restriction ()
  "Jumping to a heading outside the restriction widens to reach it."
  (vulpea-ui-test--with-tasks-buffer vulpea-ui-test--three-tasks
    (switch-to-buffer buf)
    (goto-char (point-min))
    (re-search-forward "^\\* TODO Third")
    (org-narrow-to-subtree)
    (cl-letf (((symbol-function 'vulpea-ui--get-main-window)
               (lambda (&rest _) (selected-window))))
      (vulpea-ui--jump-to-position note 1))
    (should (= (point) 1))
    (should (looking-at-p "\\* TODO First"))))

(ert-deftest vulpea-ui-test-jump-to-position-reveals-ancestors ()
  "Jumping to a folded heading shows its whole outline path."
  (vulpea-ui-test--with-tasks-buffer
      "* Parent\n** Sub\n*** TODO Deep\nbody\n* Other\n"
    (switch-to-buffer buf)
    (org-overview)
    (cl-letf (((symbol-function 'vulpea-ui--get-main-window)
               (lambda (&rest _) (selected-window))))
      (vulpea-ui--task-jump note (car (vulpea-ui--parse-tasks note))))
    (save-excursion
      (goto-char (point-min))
      (re-search-forward "^\\*\\* Sub")
      (should-not (org-invisible-p (match-beginning 0))))
    (should (looking-at-p "\\*\\*\\* TODO Deep"))))

(ert-deftest vulpea-ui-test-tasks-widget-numeric-priority ()
  "A numeric priority shows as its number."
  (vulpea-ui-test--with-tasks-buffer "* TODO [#1] Urgent\n"
    (let ((org-priority-highest 1)
          (org-priority-lowest 9)
          (org-priority-default 5))
      (org-mode-restart)
      (vulpea-ui-test--with-clean-registry
        (vulpea-ui-register-widget 'tasks :component 'vulpea-ui-widget-tasks)
        (vulpea-ui-test--with-sidebar note
          (should (string-match-p "TODO \\[#1\\] Urgent" (buffer-string))))))))

(ert-deftest vulpea-ui-test-task-change-state-gone ()
  "A task that is gone is left alone and reported."
  (vulpea-ui-test--with-tasks-buffer vulpea-ui-test--three-tasks
    (let ((second (nth 1 (vulpea-ui--parse-tasks note))))
      (goto-char (point-min))
      (re-search-forward "^\\* TODO Second\n")
      (replace-match "")
      (should-not (vulpea-ui--task-change-state note second))
      (should (equal (buffer-string) "* TODO First\n* TODO Third\n")))))

(ert-deftest vulpea-ui-test-tasks-widget-registered ()
  "The tasks widget is registered by default, right after the outline."
  (let ((entry (gethash 'tasks vulpea-ui--widget-registry)))
    (should (eq (plist-get entry :component) 'vulpea-ui-widget-tasks))
    (should (= (plist-get entry :order) 250))))

(ert-deftest vulpea-ui-test-tasks-widget-renders ()
  "The widget lists each task with its keyword, nested ones indented."
  (vulpea-ui-test--with-tasks-buffer vulpea-ui-test--tasks-content
    (vulpea-ui-test--with-clean-registry
      (vulpea-ui-register-widget 'tasks :component 'vulpea-ui-widget-tasks)
      (vulpea-ui-test--with-sidebar note
        (let ((text (buffer-substring-no-properties (point-min) (point-max))))
          (should (string-match-p "Tasks (6)" text))
          (should (string-match-p "NEXT Call Alice" text))
          (should (string-match-p "TODO \\[#A\\] Project" text))
          (should-not (string-match-p "Old thing" text))
          (should-not (string-match-p "Hidden task" text)))
        (should (= (vulpea-ui-test--indent-of "Write report")
                   (vulpea-ui-test--indent-of "Project")))
        (should (> (vulpea-ui-test--indent-of "Draft outline")
                   (vulpea-ui-test--indent-of "Project")))))))

(ert-deftest vulpea-ui-test-tasks-widget-hidden-without-tasks ()
  "A note without open tasks gets no tasks widget at all."
  (vulpea-ui-test--with-tasks-buffer "* DONE Finished\n* Plain\n"
    (vulpea-ui-test--with-clean-registry
      (vulpea-ui-register-widget 'tasks :component 'vulpea-ui-widget-tasks)
      (vulpea-ui-test--with-sidebar note
        (should-not (string-match-p "Tasks" (buffer-string)))))))

(ert-deftest vulpea-ui-test-tasks-widget-narrowed ()
  "Narrowed, the widget lists the restriction's tasks and says so."
  (vulpea-ui-test--with-tasks-buffer vulpea-ui-test--tasks-content
    (goto-char (point-min))
    (re-search-forward "^\\* TODO \\[#A\\] Project")
    (org-narrow-to-subtree)
    (vulpea-ui-test--with-clean-registry
      (vulpea-ui-register-widget 'tasks :component 'vulpea-ui-widget-tasks)
      (vulpea-ui-test--with-sidebar note
        (should (string-match-p "Tasks (3 · narrowed)" (buffer-string)))
        (should-not (string-match-p "Write report" (buffer-string)))))))

(ert-deftest vulpea-ui-test-tasks-widget-keyword-click ()
  "Clicking a keyword changes the state and updates the list right away.
The closed task's row goes away, and point lands on the row that took
its place instead of the top of the sidebar."
  (vulpea-ui-test--with-tasks-buffer vulpea-ui-test--three-tasks
    (vulpea-ui-test--with-clean-registry
      (vulpea-ui-register-widget 'tasks :component 'vulpea-ui-widget-tasks)
      (vulpea-ui-test--with-sidebar note
        (should (vui-goto-key '(vulpea-ui-task-state "Second" 0)))
        (vui-activate)
        (should (string-match-p "Tasks (2)" (buffer-string)))
        (should-not (string-match-p "Second" (buffer-string)))
        (should (equal (vui-element-get (vui-element-at) :vui-key)
                       '(vulpea-ui-task-state "Third" 0))))
      (should (equal (buffer-string)
                     "* TODO First\n* DONE Second\n* TODO Third\n")))))

(ert-deftest vulpea-ui-test-tasks-widget-keyword-click-point-elsewhere ()
  "Point lands on the next row even when it was not on the pressed button.
A mouse click does not move point, so the action moves it first."
  (vulpea-ui-test--with-tasks-buffer vulpea-ui-test--three-tasks
    (vulpea-ui-test--with-clean-registry
      (vulpea-ui-register-widget 'tasks :component 'vulpea-ui-widget-tasks)
      (vulpea-ui-test--with-sidebar note
        (let ((pos (vui-goto-key '(vulpea-ui-task-state "Second" 0))))
          (goto-char (point-max))
          (vui-activate pos))
        (should-not (string-match-p "Second" (buffer-string)))
        (should (equal (vui-element-get (vui-element-at) :vui-key)
                       '(vulpea-ui-task-state "Third" 0)))))))

(ert-deftest vulpea-ui-test-tasks-widget-title-click ()
  "Clicking a title jumps to the task's heading."
  (vulpea-ui-test--with-tasks-buffer vulpea-ui-test--three-tasks
    (let ((jumped nil))
      (cl-letf (((symbol-function 'vulpea-ui--jump-to-position)
                 (lambda (_note pos) (setq jumped pos))))
        (vulpea-ui-test--with-clean-registry
          (vulpea-ui-register-widget 'tasks :component 'vulpea-ui-widget-tasks)
          (vulpea-ui-test--with-sidebar note
            (should (vui-goto-key '(vulpea-ui-task "Third" 0)))
            (vui-activate))))
      (should jumped)
      (goto-char jumped)
      (should (looking-at-p "\\* TODO Third")))))

(defun vulpea-ui-test--face-at (text)
  "Return the face of the first occurrence of TEXT in the current buffer."
  (save-excursion
    (goto-char (point-min))
    (search-forward text)
    (get-text-property (match-beginning 0) 'face)))

(ert-deftest vulpea-ui-test-tasks-widget-title-face ()
  "Task titles use their own face, so they can be styled apart from links."
  (vulpea-ui-test--with-tasks-buffer vulpea-ui-test--three-tasks
    (vulpea-ui-test--with-clean-registry
      (vulpea-ui-register-widget 'tasks :component 'vulpea-ui-widget-tasks)
      (vulpea-ui-test--with-sidebar note
        (should (eq (vulpea-ui-test--face-at "Second")
                    'vulpea-ui-task-title-face))))))

(ert-deftest vulpea-ui-test-outline-widget-heading-face ()
  "Outline headings use the outline heading face."
  (vulpea-ui-test--with-tasks-buffer "* Alpha\n** Beta\n"
    (vulpea-ui-test--with-clean-registry
      (vulpea-ui-register-widget 'outline :component 'vulpea-ui-widget-outline)
      (vulpea-ui-test--with-sidebar note
        (should (eq (vulpea-ui-test--face-at "Beta")
                    'vulpea-ui-outline-heading-face))))))


;;; Widget registry tests

(defun vulpea-ui-test--widget-components (note)
  "Return the components of the widgets shown for NOTE, in display order."
  (mapcar (lambda (widget) (plist-get widget :component))
          (vulpea-ui--get-widgets-for-note note)))

(ert-deftest vulpea-ui-test-register-widget-stores-props ()
  "Registering a widget stores component, predicate and order."
  (vulpea-ui-test--with-clean-registry
    (vulpea-ui-register-widget 'w
                               :component 'w-component
                               :predicate #'identity
                               :order 42)
    (let ((props (gethash 'w vulpea-ui--widget-registry)))
      (should (eq (plist-get props :component) 'w-component))
      (should (eq (plist-get props :predicate) #'identity))
      (should (= (plist-get props :order) 42)))))

(ert-deftest vulpea-ui-test-register-widget-overwrites ()
  "Registering a widget twice overwrites the previous entry."
  (vulpea-ui-test--with-clean-registry
    (vulpea-ui-register-widget 'w :component 'first :order 100)
    (vulpea-ui-register-widget 'w :component 'second :order 200)
    (let ((props (gethash 'w vulpea-ui--widget-registry)))
      (should (eq (plist-get props :component) 'second))
      (should (= (plist-get props :order) 200)))))

(ert-deftest vulpea-ui-test-register-widget-stores-collapsed ()
  "An explicit :collapsed is stored, nil included; an absent one is not.
Nil starts the widget expanded whatever the global default says, so it
must stay distinguishable from not setting :collapsed at all."
  (vulpea-ui-test--with-clean-registry
    (vulpea-ui-register-widget 'folded :component 'c :collapsed t)
    (vulpea-ui-register-widget 'open :component 'c :collapsed nil)
    (vulpea-ui-register-widget 'plain :component 'c)
    (let ((folded (gethash 'folded vulpea-ui--widget-registry))
          (open (gethash 'open vulpea-ui--widget-registry))
          (plain (gethash 'plain vulpea-ui--widget-registry)))
      (should (eq (plist-get folded :collapsed) t))
      (should (plist-member open :collapsed))
      (should-not (plist-get open :collapsed))
      (should-not (plist-member plain :collapsed)))))

(ert-deftest vulpea-ui-test-unregister-widget ()
  "Unregistering removes the widget from the registry."
  (vulpea-ui-test--with-clean-registry
    (vulpea-ui-register-widget 'w :component 'w-component)
    (should (gethash 'w vulpea-ui--widget-registry))
    (vulpea-ui-unregister-widget 'w)
    (should-not (gethash 'w vulpea-ui--widget-registry))))

(ert-deftest vulpea-ui-test-widget-set-updates-prop ()
  "`vulpea-ui-widget-set' installs a property on an existing widget."
  (vulpea-ui-test--with-clean-registry
    (vulpea-ui-register-widget 'w :component 'w-component :order 100)
    (vulpea-ui-widget-set 'w :order 500)
    (should (= (plist-get (gethash 'w vulpea-ui--widget-registry) :order) 500))))

(ert-deftest vulpea-ui-test-widget-set-missing-widget ()
  "`vulpea-ui-widget-set' is a no-op when the widget is unknown."
  (vulpea-ui-test--with-clean-registry
    (vulpea-ui-widget-set 'missing :order 1)
    (should-not (gethash 'missing vulpea-ui--widget-registry))))

(ert-deftest vulpea-ui-test-widgets-for-note-no-predicate ()
  "A widget without a predicate is always shown."
  (vulpea-ui-test--with-clean-registry
    (vulpea-ui-register-widget 'w :component 'w-component)
    (should (memq 'w-component
                  (vulpea-ui-test--widget-components
                   (vulpea-ui-test--make-mock-note))))))

(ert-deftest vulpea-ui-test-widgets-for-note-predicate-filters ()
  "A widget with a predicate is shown only when the predicate passes."
  (vulpea-ui-test--with-clean-registry
    (vulpea-ui-register-widget 'w
                               :component 'w-component
                               :predicate (lambda (_note) nil))
    (should-not (memq 'w-component
                      (vulpea-ui-test--widget-components
                       (vulpea-ui-test--make-mock-note))))
    (vulpea-ui-widget-set 'w :predicate (lambda (_note) t))
    (should (memq 'w-component
                  (vulpea-ui-test--widget-components
                   (vulpea-ui-test--make-mock-note))))))

(ert-deftest vulpea-ui-test-widgets-for-note-ordering ()
  "Widgets are returned in ascending order of `:order'."
  (vulpea-ui-test--with-clean-registry
    (vulpea-ui-register-widget 'a :component 'a-component :order 300)
    (vulpea-ui-register-widget 'b :component 'b-component :order 100)
    (vulpea-ui-register-widget 'c :component 'c-component :order 200)
    (should (equal (vulpea-ui-test--widget-components
                    (vulpea-ui-test--make-mock-note))
                   '(b-component c-component a-component)))))

(ert-deftest vulpea-ui-test-widget-predicate-toggle-recipe ()
  "Per-note toggle recipe: a property on the note overrides a default variable.
Mirrors the example from the README."
  (vulpea-ui-test--with-clean-registry
    (let ((default-on nil))
      (vulpea-ui-register-widget 'w :component 'w-component)
      (vulpea-ui-widget-set
       'w :predicate
       (lambda (note)
         (if-let* ((props (vulpea-note-properties note))
                   (entry (assoc "SHOW_W" props)))
             (not (equal (cdr entry) "nil"))
           default-on)))
      ;; no property, variable nil -> hidden
      (should-not (memq 'w-component
                        (vulpea-ui-test--widget-components
                         (vulpea-ui-test--make-mock-note))))
      ;; no property, variable t -> shown
      (setq default-on t)
      (should (memq 'w-component
                    (vulpea-ui-test--widget-components
                     (vulpea-ui-test--make-mock-note))))
      ;; property "nil" overrides variable t -> hidden
      (should-not (memq 'w-component
                        (vulpea-ui-test--widget-components
                         (vulpea-ui-test--make-mock-note
                          nil nil '(("SHOW_W" . "nil"))))))
      ;; property "t" overrides variable nil -> shown
      (setq default-on nil)
      (should (memq 'w-component
                    (vulpea-ui-test--widget-components
                     (vulpea-ui-test--make-mock-note
                      nil nil '(("SHOW_W" . "t")))))))))


;;; Widget collapse tests

(vui-defcomponent vulpea-ui-test--collapse-alpha ()
  "Probe widget titled Alpha with the body \"Alpha body\"."
  :render
  (vui-component 'vulpea-ui-widget
    :title "Alpha"
    :children (lambda () (vui-text "Alpha body"))))

(vui-defcomponent vulpea-ui-test--collapse-beta ()
  "Probe widget titled Beta with the body \"Beta body\"."
  :render
  (vui-component 'vulpea-ui-widget
    :title "Beta"
    :children (lambda () (vui-text "Beta body"))))

(defun vulpea-ui-test--collapse-state (output title)
  "Return how the probe widget TITLE shows in OUTPUT.
An expanded widget has the ▼ header and its body, a collapsed one the
▶ header only; the result is `expanded', `collapsed', or nil when
OUTPUT matches neither."
  (let ((body (string-match-p (regexp-quote (concat title " body")) output)))
    (cond ((and body (string-match-p (regexp-quote (concat "▼ " title)) output))
           'expanded)
          ((and (not body) (string-match-p (regexp-quote (concat "▶ " title)) output))
           'collapsed))))

(ert-deftest vulpea-ui-test-widget-collapse-follows-global ()
  "Without :collapsed a widget follows `vulpea-ui-default-widget-collapsed'."
  (vulpea-ui-test--with-clean-registry
    (vulpea-ui-register-widget 'alpha :component 'vulpea-ui-test--collapse-alpha)
    (dolist (case '((nil . expanded) (t . collapsed)))
      (let ((vulpea-ui-default-widget-collapsed (car case)))
        (vulpea-ui-test--mount-sidebar-root (vulpea-ui-test--make-mock-note)
          (should (eq (vulpea-ui-test--collapse-state output "Alpha")
                      (cdr case))))))))

(ert-deftest vulpea-ui-test-widget-collapse-overrides-global ()
  "A widget's :collapsed wins over `vulpea-ui-default-widget-collapsed'.
Each widget applies its own setting, so one sidebar can mix both
states: :collapsed nil starts expanded even when the global says
collapsed, and the other way around."
  (vulpea-ui-test--with-clean-registry
    (vulpea-ui-register-widget 'alpha
                               :component 'vulpea-ui-test--collapse-alpha
                               :collapsed nil
                               :order 100)
    (vulpea-ui-register-widget 'beta
                               :component 'vulpea-ui-test--collapse-beta
                               :collapsed t
                               :order 200)
    (dolist (global '(nil t))
      (let ((vulpea-ui-default-widget-collapsed global))
        (vulpea-ui-test--mount-sidebar-root (vulpea-ui-test--make-mock-note)
          (should (eq (vulpea-ui-test--collapse-state output "Alpha") 'expanded))
          (should (eq (vulpea-ui-test--collapse-state output "Beta") 'collapsed)))))))

(ert-deftest vulpea-ui-test-widget-set-collapsed ()
  "`vulpea-ui-widget-set' changes :collapsed of a registered widget.
This is how a built-in or third-party widget gets its own default."
  (vulpea-ui-test--with-clean-registry
    (vulpea-ui-register-widget 'alpha :component 'vulpea-ui-test--collapse-alpha)
    (vulpea-ui-widget-set 'alpha :collapsed t)
    (let ((vulpea-ui-default-widget-collapsed nil))
      (vulpea-ui-test--mount-sidebar-root (vulpea-ui-test--make-mock-note)
        (should (eq (vulpea-ui-test--collapse-state output "Alpha")
                    'collapsed))))))

(ert-deftest vulpea-ui-test-widget-collapse-outside-sidebar ()
  "Outside the sidebar `vulpea-ui-widget' follows the global default.
There is no registry entry to read there, so nothing overrides it."
  (dolist (case '((nil . expanded) (t . collapsed)))
    (let ((vulpea-ui-default-widget-collapsed (car case))
          (buf-name "*vulpea-ui-collapse-test*"))
      (unwind-protect
          (progn
            (vui-mount (vui-component 'vulpea-ui-test--collapse-alpha) buf-name)
            (should (eq (vulpea-ui-test--collapse-state
                         (with-current-buffer buf-name
                           (buffer-substring-no-properties
                            (point-min) (point-max)))
                         "Alpha")
                        (cdr case))))
        (when (get-buffer buf-name)
          (kill-buffer buf-name))))))

(ert-deftest vulpea-ui-test-widget-collapse-keeps-toggle-across-notes ()
  "A widget toggled by hand keeps its state when the sidebar changes notes.
The registered :collapsed only seeds the widget when it mounts.
Re-rendering the sidebar for another note must reuse the widget, not
remount it back into its registered state."
  (vulpea-ui-test--with-clean-registry
    (vulpea-ui-register-widget 'alpha
                               :component 'vulpea-ui-test--collapse-alpha
                               :collapsed t)
    (let ((vui-render-delay nil)
          (buf-name "*vulpea-ui-collapse-test*"))
      (with-current-buffer (get-buffer-create buf-name)
        (vulpea-ui-sidebar-mode))
      (unwind-protect
          (let ((instance (vui-mount
                           (vui-component 'vulpea-ui-sidebar-root
                                          :note (vulpea-ui-test--make-mock-note
                                                 "note-a" "A"))
                           buf-name)))
            (with-current-buffer buf-name
              (goto-char (point-min))
              (search-forward "▶ Alpha")
              (vui-activate (match-beginning 0))
              (should (eq (vulpea-ui-test--collapse-state (buffer-string) "Alpha")
                          'expanded))
              (vui-update-props instance
                                (list :note (vulpea-ui-test--make-mock-note
                                             "note-b" "B")))
              (should (eq (vulpea-ui-test--collapse-state (buffer-string) "Alpha")
                          'expanded))))
        (when (get-buffer buf-name)
          (kill-buffer buf-name))))))


;;; Unlinked mentions grouping tests

(ert-deftest vulpea-ui-test-group-mentions-empty ()
  "Grouping an empty mention list yields nil."
  (should (null (vulpea-ui--group-mentions nil))))

(ert-deftest vulpea-ui-test-group-mentions-by-note ()
  "Mentions are grouped by mentioning note, and groups sorted by title.
The scan reports files in no fixed order, so the order of the input must
not show.  Mentions keep their order within a group and carry :line and
:context."
  (let* ((a (vulpea-ui-test--make-mock-note "id-a" "Note A"))
         (b (vulpea-ui-test--make-mock-note "id-b" "Note B"))
         (mentions (list
                    (list :note b :path "/b.org" :line 7 :context "only b")
                    (list :note a :path "/a.org" :line 3 :context "first a")
                    (list :note a :path "/a.org" :line 9 :context "second a")))
         (groups (vulpea-ui--group-mentions mentions)))
    ;; Two groups, by title: A then B
    (should (= (length groups) 2))
    (should (equal (vulpea-note-id (plist-get (nth 0 groups) :note)) "id-a"))
    (should (equal (plist-get (nth 0 groups) :path) "/a.org"))
    (should (equal (vulpea-note-id (plist-get (nth 1 groups) :note)) "id-b"))
    ;; A keeps both mentions in original order
    (let ((a-mentions (plist-get (nth 0 groups) :mentions)))
      (should (= (length a-mentions) 2))
      (should (= (plist-get (nth 0 a-mentions) :line) 3))
      (should (equal (plist-get (nth 0 a-mentions) :context) "first a"))
      (should (= (plist-get (nth 1 a-mentions) :line) 9))
      (should (equal (plist-get (nth 1 a-mentions) :context) "second a")))
    ;; B has its single mention
    (let ((b-mentions (plist-get (nth 1 groups) :mentions)))
      (should (= (length b-mentions) 1))
      (should (= (plist-get (nth 0 b-mentions) :line) 7))
      (should (equal (plist-get (nth 0 b-mentions) :context) "only b")))))

(ert-deftest vulpea-ui-test-group-mentions-same-title ()
  "Notes that share a title are ordered by path, so the order is stable."
  (let* ((x (vulpea-ui-test--make-mock-note "id-x" "Same"))
         (y (vulpea-ui-test--make-mock-note "id-y" "Same"))
         (in-order (list (list :note x :path "/1.org" :line 1 :context "x")
                         (list :note y :path "/2.org" :line 1 :context "y")))
         (ids (lambda (mentions)
                (mapcar (lambda (g) (vulpea-note-id (plist-get g :note)))
                        (vulpea-ui--group-mentions mentions)))))
    (should (equal (funcall ids in-order) '("id-x" "id-y")))
    (should (equal (funcall ids (reverse in-order)) '("id-x" "id-y")))))

(ert-deftest vulpea-ui-test-group-mentions-single-group ()
  "Multiple mentions from one note collapse into a single group."
  (let* ((a (vulpea-ui-test--make-mock-note "id-a" "Note A"))
         (mentions (list
                    (list :note a :path "/a.org" :line 1 :context "one")
                    (list :note a :path "/a.org" :line 2 :context "two")))
         (groups (vulpea-ui--group-mentions mentions)))
    (should (= (length groups) 1))
    (should (= (length (plist-get (nth 0 groups) :mentions)) 2))))


;;; Unlinked mentions widget render tests

(defmacro vulpea-ui-test--render-mentions (mentions-form &rest body)
  "Render the unlinked-mentions widget and run BODY with OUTPUT bound.

`vulpea-note-unlinked-mentions-async' is stubbed to resolve
synchronously with MENTIONS-FORM, so the whole async pipeline runs
deterministically with no ripgrep and no event loop.  OUTPUT is the
rendered sidebar buffer text.  The widget registry is isolated to the
unlinked-mentions widget for the duration of the render."
  (declare (indent 1))
  `(vulpea-ui-test--with-clean-registry
     (vulpea-ui-register-widget 'unlinked-mentions
                                :component 'vulpea-ui-widget-unlinked-mentions
                                :order 350)
     (let ((note (vulpea-ui-test--make-mock-note "tgt" "Target"))
           (buf-name "*vulpea-ui-mentions-test*"))
       (with-current-buffer (get-buffer-create buf-name)
         (vulpea-ui-sidebar-mode))
       (cl-letf (((symbol-function 'vulpea-note-unlinked-mentions-async)
                  (lambda (_note resolve _reject)
                    (funcall resolve ,mentions-form)
                    nil)))
         (unwind-protect
             (progn
               (vui-mount (vui-component 'vulpea-ui-sidebar-root :note note)
                          buf-name)
               (let ((output (with-current-buffer buf-name
                               (buffer-substring-no-properties
                                (point-min) (point-max)))))
                 ,@body))
           (when (get-buffer buf-name)
             (kill-buffer buf-name)))))))

(ert-deftest vulpea-ui-test-mentions-widget-ready ()
  "Resolved mentions render grouped under each mentioning note with a count."
  (let ((a (vulpea-ui-test--make-mock-note "id-a" "Note A"))
        (b (vulpea-ui-test--make-mock-note "id-b" "Note B")))
    (vulpea-ui-test--render-mentions
        (list (list :note a :path "/a.org" :line 3 :context "mentions Target here")
              (list :note a :path "/a.org" :line 9 :context "Target again")
              (list :note b :path "/b.org" :line 5 :context "a Target reference"))
      ;; Header shows the total number of mentions (not groups)
      (should (string-match-p "Unlinked Mentions (3)" output))
      ;; Both mentioning notes appear, with their context lines
      (should (string-match-p "Note A" output))
      (should (string-match-p "Note B" output))
      (should (string-match-p "mentions Target here" output))
      (should (string-match-p "Target again" output))
      (should (string-match-p "a Target reference" output)))))

(ert-deftest vulpea-ui-test-mentions-widget-empty ()
  "No mentions renders the empty-state message."
  (vulpea-ui-test--render-mentions nil
    (should (string-match-p "No unlinked mentions" output))))

(ert-deftest vulpea-ui-test-mentions-ignore-from ()
  "Render an ignore button for each mention group.
Pressing the button passes the note arguments to
`vulpea-mentions-ignore-from' in the expected order.  The point should
be placed at the Unlinked Mentions group after the on-click function
returns."
  (let ((a (vulpea-ui-test--make-mock-note "id-a" "Note A"))
        (b (vulpea-ui-test--make-mock-note "id-b" "Note B")))
    (vulpea-ui-test--render-mentions
        (list (list :note a :path "/a.org" :line 3 :context "mentions Target here")
              (list :note a :path "/a.org" :line 9 :context "Target again")
              (list :note b :path "/b.org" :line 5 :context "a Target reference"))
      (should (string-match-p (regexp-quote "[Note A] [link all] [ignore]")
                              output))
      (should (string-match-p (regexp-quote "[Note B] [link all] [ignore]")
                              output))
      (with-current-buffer buf-name
        (let ((calls nil)
              (last-message nil))
          (cl-letf (((symbol-function 'vulpea-mentions-ignore-from)
                     (lambda (note from-note)
                       (push (list (vulpea-note-id note)
                                   (vulpea-note-id from-note))
                             calls)))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (when fmt
                         (setq last-message (apply #'format fmt args)))
                       nil)))
            ;; Press Note A's ignore button (the first one in the buffer),
            ;; going through the button's own :on-click wiring.
            (let ((ignore-buttons
                   (seq-filter
                    (lambda (w)
                      (equal (vui-element-get w :vui-tag) "ignore"))
                    (vui--collect-widgets))))
              (should (= (length ignore-buttons) 2))
              (should (vui-activate
                       (car (vui-element-bounds (car ignore-buttons)))))))
          ;; The viewed note comes first, the mentioning note second.
          (should (equal calls '(("tgt" "id-a"))))
          (should (equal last-message
                         "vulpea-ui: ignored mentions of Target from Note A")))
        (let ((unlinked-mentions
               (seq-find
                (lambda (w)
                  (equal (vui-element-get w :vui-key)
                         vulpea-ui--unlinked-mentions-title))
                (vui--collect-widgets))))
          (should (= (point) (car (vui-element-bounds unlinked-mentions)))))))))

;;; Incoming mention link tests

(defmacro vulpea-ui-test--with-mention-file (content &rest body)
  "Run BODY with FILE bound to a temporary org file holding CONTENT.
`vulpea-db-update-file' is stubbed and the paths it was called with are
collected in SYNCED, most recent first.  The file, its directory and any
buffer visiting it are cleaned up afterwards."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "vui-in-" t))
          (file (expand-file-name "mentioning.org" dir))
          (synced nil))
     (unwind-protect
         (progn
           (with-temp-file file (insert ,content))
           (cl-letf (((symbol-function 'vulpea-db-update-file)
                      (lambda (path) (push path synced))))
             ,@body))
       (when-let* ((buf (find-buffer-visiting file)))
         (with-current-buffer buf (set-buffer-modified-p nil))
         (kill-buffer buf))
       (delete-directory dir t))))

(defun vulpea-ui-test--file-string (file)
  "Return the contents of FILE on disk."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defun vulpea-ui-test--mention (line context)
  "Return a mention plist for LINE reading CONTEXT, as the grouping keeps it."
  (list :line line :context context))

(ert-deftest vulpea-ui-test-link-mentions-in-file-saves-and-syncs ()
  "Linking in a file that is not open writes it to disk and syncs it.
The buffer opened for the edit stays around, so the edit can be undone."
  (let ((note (make-vulpea-note :id "tid" :title "Target")))
    (vulpea-ui-test--with-mention-file "Mention Target here.\n"
      (should-not (find-buffer-visiting file))
      (should (equal (vulpea-ui--link-mentions-in-file
                      file
                      (list (vulpea-ui-test--mention 1 "Mention Target here."))
                      note)
                     '(1)))
      (should (equal (vulpea-ui-test--file-string file)
                     "Mention [[id:tid][Target]] here.\n"))
      (should (equal synced (list file)))
      (should (find-buffer-visiting file)))))

(ert-deftest vulpea-ui-test-link-mentions-in-file-cjk ()
  "A title inside text without spaces is linked, as the scan finds it."
  (let ((note (make-vulpea-note :id "tid" :title "金阁寺")))
    (vulpea-ui-test--with-mention-file "又名金阁寺。\n"
      (should (equal (vulpea-ui--link-mentions-in-file
                      file
                      (list (vulpea-ui-test--mention 1 "又名金阁寺。"))
                      note)
                     '(1)))
      (should (equal (vulpea-ui-test--file-string file)
                     "又名[[id:tid][金阁寺]]。\n")))))

(ert-deftest vulpea-ui-test-link-mentions-in-file-several-lines ()
  "Several lines are linked with a single save and sync."
  (let ((note (make-vulpea-note :id "tid" :title "Target")))
    (vulpea-ui-test--with-mention-file "Target a\nnothing\nb Target\n"
      (should (equal (vulpea-ui--link-mentions-in-file
                      file
                      (list (vulpea-ui-test--mention 1 "Target a")
                            (vulpea-ui-test--mention 3 "b Target"))
                      note)
                     '(2)))
      (should (equal (vulpea-ui-test--file-string file)
                     "[[id:tid][Target]] a\nnothing\nb [[id:tid][Target]]\n"))
      (should (equal synced (list file))))))

(ert-deftest vulpea-ui-test-link-mentions-in-file-keeps-unsaved-buffer ()
  "A buffer with unsaved changes is edited but neither saved nor synced.
Saving it would write out changes that have nothing to do with the link."
  (let ((note (make-vulpea-note :id "tid" :title "Target")))
    (vulpea-ui-test--with-mention-file "Mention Target here.\n"
      (let ((buf (find-file-noselect file)))
        (with-current-buffer buf
          (goto-char (point-max))
          (insert "draft\n"))
        (should (equal (vulpea-ui--link-mentions-in-file
                        file
                        (list (vulpea-ui-test--mention 1 "Mention Target here."))
                        note)
                       '(1 . t)))
        (with-current-buffer buf
          (should (buffer-modified-p))
          (should (equal (buffer-string)
                         "Mention [[id:tid][Target]] here.\ndraft\n")))
        (should (equal (vulpea-ui-test--file-string file)
                       "Mention Target here.\n"))
        (should-not synced)))))

(ert-deftest vulpea-ui-test-link-mentions-in-file-unsaved-lines-moved ()
  "Unsaved edits that moved the lines never get another line linked.
The scan read the file, so its line numbers can point at other text in
the buffer.  Here line 2 of the file is line 3 of the buffer, and line 2
of the buffer mentions the target as well."
  (let ((note (make-vulpea-note :id "tid" :title "Target")))
    (vulpea-ui-test--with-mention-file "intro\nfirst Target\nsecond Target\n"
      (let ((buf (find-file-noselect file)))
        (with-current-buffer buf
          (goto-char (point-min))
          (insert "draft\n"))
        (should (equal (vulpea-ui--link-mentions-in-file
                        file
                        (list (vulpea-ui-test--mention 3 "second Target"))
                        note)
                       '(0 . t)))
        (with-current-buffer buf
          (should (equal (buffer-string)
                         "draft\nintro\nfirst Target\nsecond Target\n")))))))

(ert-deftest vulpea-ui-test-link-mentions-in-file-nothing-to-link ()
  "A stale line links nothing, so the file is neither saved nor synced.
The buffer opened to look at it is not left behind."
  (let ((note (make-vulpea-note :id "tid" :title "Target")))
    (vulpea-ui-test--with-mention-file "nothing here\n"
      (should (equal (vulpea-ui--link-mentions-in-file
                      file
                      (list (vulpea-ui-test--mention 1 "Mention Target here."))
                      note)
                     '(0)))
      (should (equal (vulpea-ui-test--file-string file) "nothing here\n"))
      (should-not synced)
      (should-not (find-buffer-visiting file)))))

(ert-deftest vulpea-ui-test-link-mentions-in-file-changed-on-disk ()
  "A file that changed after the scan does not get another line linked."
  (let ((note (make-vulpea-note :id "tid" :title "Target")))
    (vulpea-ui-test--with-mention-file "#+title: Target tips\n\nabout Target\n"
      (should (equal (vulpea-ui--link-mentions-in-file
                      file
                      (list (vulpea-ui-test--mention 1 "about Target"))
                      note)
                     '(0)))
      (should (equal (vulpea-ui-test--file-string file)
                     "#+title: Target tips\n\nabout Target\n"))
      (should-not synced))))

(ert-deftest vulpea-ui-test-link-mentions-in-file-missing-file ()
  "A file that is gone links nothing and leaves no buffer behind."
  (let* ((note (make-vulpea-note :id "tid" :title "Target"))
         (dir (make-temp-file "vui-in-" t))
         (file (expand-file-name "gone.org" dir)))
    (unwind-protect
        (progn
          (should (equal (vulpea-ui--link-mentions-in-file
                          file
                          (list (vulpea-ui-test--mention 1 "Target"))
                          note)
                         '(0)))
          (should-not (find-buffer-visiting file)))
      (delete-directory dir t))))

(ert-deftest vulpea-ui-test-link-mentions-in-file-narrowed-buffer ()
  "Lines count from the start of the file even in a narrowed buffer.
The restriction is still in place afterwards."
  (let ((note (make-vulpea-note :id "tid" :title "Target")))
    (vulpea-ui-test--with-mention-file "Target one\nmiddle\nlast line\n"
      (with-current-buffer (find-file-noselect file)
        (goto-char (point-min))
        (forward-line 2)
        (narrow-to-region (point) (point-max))
        (should (equal (vulpea-ui--link-mentions-in-file
                        file
                        (list (vulpea-ui-test--mention 1 "Target one"))
                        note)
                       '(1)))
        (should (equal (buffer-string) "last line\n")))
      (should (equal (vulpea-ui-test--file-string file)
                     "[[id:tid][Target]] one\nmiddle\nlast line\n")))))

(ert-deftest vulpea-ui-test-link-mentions-in-file-reverts-stale-buffer ()
  "A clean buffer that is behind the file is brought up to date first.
The scan read the file, so that is the text its lines refer to, and the
save must not put the old text back."
  (let ((note (make-vulpea-note :id "tid" :title "Target")))
    (vulpea-ui-test--with-mention-file "old line\n"
      (let ((buf (find-file-noselect file)))
        ;; The file changes behind the buffer's back.
        (with-temp-file file
          (insert "added elsewhere\nMention Target here.\n"))
        (set-file-times file (time-add (current-time) 5))
        (should-not (verify-visited-file-modtime buf))
        (should (equal (vulpea-ui--link-mentions-in-file
                        file
                        (list (vulpea-ui-test--mention 2 "Mention Target here."))
                        note)
                       '(1)))
        (should (equal (vulpea-ui-test--file-string file)
                       (concat "added elsewhere\n"
                               "Mention [[id:tid][Target]] here.\n")))
        (with-current-buffer buf
          (should-not (buffer-modified-p)))))))

(ert-deftest vulpea-ui-test-link-mentions-in-file-real-scan ()
  "With a real database and scan, a linked mention is no longer reported.
The mentioning note links to the target afterwards, which takes its other
mention off the list too."
  (skip-unless (executable-find "rg"))
  (let* ((dir (file-name-as-directory (make-temp-file "vui-scan-" t)))
         (vulpea-db-location (expand-file-name "vulpea.db" dir))
         (vulpea-db--connection nil)
         (notes (file-name-as-directory (expand-file-name "notes" dir)))
         (vulpea-db-sync-directories (list notes))
         (vulpea-mentions-exclude-linked t)
         (target-file (expand-file-name "target.org" notes))
         (a-file (expand-file-name "a.org" notes))
         (b-file (expand-file-name "b.org" notes))
         (updated nil)
         (on-update (lambda (path &rest _) (push path updated))))
    (cl-flet ((scan ()
                (let* ((done nil)
                       (result nil)
                       (proc (vulpea-note-unlinked-mentions-async
                              (vulpea-db-get-by-id "scan-target")
                              (lambda (r) (setq result r done t))
                              (lambda (e) (setq result (list 'error e) done t)))))
                  (with-timeout (10 (error "Scan timed out"))
                    (while (not done)
                      (accept-process-output proc 0.1)))
                  result)))
      (unwind-protect
          (progn
            (make-directory notes t)
            (with-temp-file target-file
              (insert ":PROPERTIES:\n:ID: scan-target\n:END:\n"
                      "#+title: Scan Target\n\nBody.\n"))
            (with-temp-file a-file
              (insert ":PROPERTIES:\n:ID: scan-a\n:END:\n#+title: Note A\n\n"
                      "First Scan Target here.\n\nAgain scan target there.\n"))
            (with-temp-file b-file
              (insert ":PROPERTIES:\n:ID: scan-b\n:END:\n#+title: Note B\n\n"
                      "Only one Scan Target.\n"))
            (vulpea-db)
            (cl-letf (((symbol-function 'lwarn) #'ignore))
              (dolist (f (list target-file a-file b-file))
                (vulpea-db-update-file f)))
            (let* ((before (scan))
                   (in-a (seq-filter
                          (lambda (m)
                            (equal (vulpea-note-id (plist-get m :note)) "scan-a"))
                          before))
                   (first (seq-find (lambda (m) (= (plist-get m :line) 6))
                                    in-a)))
              (should (= (length before) 3))
              (should (= (length in-a) 2))
              (should first)
              (when (boundp 'vulpea-db-updated-functions)
                (add-hook 'vulpea-db-updated-functions on-update))
              (should (equal (vulpea-ui--link-mentions-in-file
                              (plist-get first :path)
                              (list first)
                              (vulpea-db-get-by-id "scan-target"))
                             '(1)))
              (when (boundp 'vulpea-db-updated-functions)
                (should (= (length updated) 1)))
              (should (equal (mapcar (lambda (m)
                                       (vulpea-note-id (plist-get m :note)))
                                     (scan))
                             '("scan-b")))))
        (when (boundp 'vulpea-db-updated-functions)
          (remove-hook 'vulpea-db-updated-functions on-update))
        (when vulpea-db--connection (vulpea-db-close))
        (dolist (f (list target-file a-file b-file))
          (when-let* ((buf (find-buffer-visiting f)))
            (with-current-buffer buf (set-buffer-modified-p nil))
            (kill-buffer buf)))
        (delete-directory dir t)))))

(defun vulpea-ui-test--buttons-tagged (tag)
  "Return the buttons labelled TAG in the current buffer, in buffer order."
  (seq-filter (lambda (w) (equal (vui-element-get w :vui-tag) tag))
              (vui--collect-widgets)))

(defmacro vulpea-ui-test--with-link-stub (result &rest body)
  "Run BODY with `vulpea-ui--link-mentions-in-file' returning RESULT.
Each call is recorded in CALLS as (PATH MENTIONS TARGET-ID), most recent
first, and the last message is kept in LAST-MESSAGE."
  (declare (indent 1))
  `(let ((calls nil)
         (last-message nil))
     (cl-letf (((symbol-function 'vulpea-ui--link-mentions-in-file)
                (lambda (path mentions target)
                  (push (list path mentions (vulpea-note-id target)) calls)
                  ,result))
               ((symbol-function 'message)
                (lambda (fmt &rest args)
                  (when fmt
                    (setq last-message (apply #'format fmt args)))
                  nil)))
       ,@body)))

(ert-deftest vulpea-ui-test-mentions-link-button-before-context ()
  "Every context line of an incoming mention starts with a link button."
  (let ((a (vulpea-ui-test--make-mock-note "id-a" "Note A")))
    (vulpea-ui-test--render-mentions
        (list (list :note a :path "/a.org" :line 3 :context "mentions Target here")
              (list :note a :path "/a.org" :line 9 :context "Target again"))
      (should (string-match-p (regexp-quote "[link] mentions Target here")
                              output))
      (should (string-match-p (regexp-quote "[link] Target again") output)))))

(ert-deftest vulpea-ui-test-mentions-link-action ()
  "The link button links its own line in the mentioning file.
The viewed note is the link target, and point is left on the pressed
button so that it stays nearby once the refresh drops the line."
  (let ((a (vulpea-ui-test--make-mock-note "id-a" "Note A"))
        (b (vulpea-ui-test--make-mock-note "id-b" "Note B")))
    (vulpea-ui-test--render-mentions
        (list (list :note a :path "/a.org" :line 3 :context "mentions Target here")
              (list :note a :path "/a.org" :line 9 :context "Target again")
              (list :note b :path "/b.org" :line 5 :context "a Target reference"))
      (with-current-buffer buf-name
        (let* ((buttons (vulpea-ui-test--buttons-tagged "link"))
               (second (car (vui-element-bounds (nth 1 buttons)))))
          (should (= (length buttons) 3))
          (goto-char (point-min))
          (vulpea-ui-test--with-link-stub '(1)
            (should (vui-activate second))
            (should (equal calls
                           '(("/a.org"
                              ((:line 9 :context "Target again"))
                              "tgt"))))
            (should (equal last-message
                           "vulpea-ui: linked 1 mention of Target in Note A")))
          (should (= (point) second)))))))

(ert-deftest vulpea-ui-test-mentions-link-all-action ()
  "The link all button links every line of its group."
  (let ((a (vulpea-ui-test--make-mock-note "id-a" "Note A"))
        (b (vulpea-ui-test--make-mock-note "id-b" "Note B")))
    (vulpea-ui-test--render-mentions
        (list (list :note a :path "/a.org" :line 3 :context "mentions Target here")
              (list :note b :path "/b.org" :line 5 :context "a Target reference")
              (list :note a :path "/a.org" :line 9 :context "Target again"))
      (with-current-buffer buf-name
        (let* ((buttons (vulpea-ui-test--buttons-tagged "link all"))
               (first (car (vui-element-bounds (car buttons)))))
          (should (= (length buttons) 2))
          (goto-char (point-max))
          (vulpea-ui-test--with-link-stub '(2)
            (should (vui-activate first))
            (should (equal calls
                           '(("/a.org"
                              ((:line 3 :context "mentions Target here")
                               (:line 9 :context "Target again"))
                              "tgt"))))
            (should (equal last-message
                           "vulpea-ui: linked 2 mentions of Target in Note A")))
          (should (= (point) first)))))))

(ert-deftest vulpea-ui-test-mentions-link-point-survives-refresh ()
  "Point stays next to the linked mention when the refresh drops its group.
Point starts away from any button, as it is when a button is pressed
without point going there first (a middle click does that).  The stub
stands in for the save, the sync and the re-scan: the mentioning
note now links to the target, so its whole group is gone."
  (vulpea-ui-test--with-clean-registry
    (vulpea-ui-register-widget 'unlinked-mentions
                               :component 'vulpea-ui-widget-unlinked-mentions
                               :order 350)
    (let* ((vui-render-delay nil)
           (buf-name "*vulpea-ui-mentions-test*")
           (note (vulpea-ui-test--make-mock-note "tgt" "Target"))
           (a (vulpea-ui-test--make-mock-note "id-a" "Note A"))
           (b (vulpea-ui-test--make-mock-note "id-b" "Note B"))
           (c (vulpea-ui-test--make-mock-note "id-c" "Note C"))
           (mentions
            (list (list :note a :path "/a.org" :line 3 :context "first Target")
                  (list :note b :path "/b.org" :line 5 :context "second Target")
                  (list :note c :path "/c.org" :line 7 :context "third Target"))))
      (with-current-buffer (get-buffer-create buf-name)
        (vulpea-ui-sidebar-mode))
      (cl-letf (((symbol-function 'vulpea-note-unlinked-mentions-async)
                 (lambda (_note resolve _reject)
                   (funcall resolve mentions)
                   nil))
                ((symbol-function 'message) #'ignore))
        (unwind-protect
            (let ((instance (vui-mount
                             (vui-component 'vulpea-ui-sidebar-root :note note)
                             buf-name)))
              (with-current-buffer buf-name
                (cl-letf (((symbol-function 'vulpea-ui--link-mentions-in-file)
                           (lambda (path _mentions _target)
                             (setq mentions
                                   (seq-remove
                                    (lambda (m) (equal (plist-get m :path) path))
                                    mentions))
                             (cl-incf vulpea-ui--refresh-generation)
                             (vui-update instance (list :note note))
                             '(1))))
                  (goto-char (point-min))
                  (should (vui-activate
                           (car (vui-element-bounds
                                 (nth 1 (vulpea-ui-test--buttons-tagged
                                         "link")))))))
                (should-not (string-match-p "Note B" (buffer-string)))
                ;; Note B's rows are gone; point sits on Note C's, which
                ;; moved up into their place.
                (should (vui-element-at))
                (should (string-match-p
                         "Note C\\|third Target"
                         (buffer-substring-no-properties
                          (line-beginning-position) (line-end-position))))))
          (when (get-buffer buf-name)
            (kill-buffer buf-name)))))))

(ert-deftest vulpea-ui-test-mentions-link-action-unsaved ()
  "An edit left unsaved says so, since the list only updates on save."
  (let ((a (vulpea-ui-test--make-mock-note "id-a" "Note A")))
    (vulpea-ui-test--render-mentions
        (list (list :note a :path "/a.org" :line 3 :context "mentions Target here"))
      (with-current-buffer buf-name
        (vulpea-ui-test--with-link-stub '(1 . t)
          (should (vui-activate
                   (car (vui-element-bounds
                         (car (vulpea-ui-test--buttons-tagged "link"))))))
          (should (equal last-message
                         (concat "vulpea-ui: linked 1 mention of Target in"
                                 " Note A, which has unsaved changes;"
                                 " save it to update the list"))))))))

(ert-deftest vulpea-ui-test-mentions-link-action-nothing ()
  "A mention that cannot be linked reports that there was nothing to link."
  (let ((a (vulpea-ui-test--make-mock-note "id-a" "Note A")))
    (vulpea-ui-test--render-mentions
        (list (list :note a :path "/a.org" :line 3 :context "mentions Target here"))
      (with-current-buffer buf-name
        (vulpea-ui-test--with-link-stub '(0)
          (should (vui-activate
                   (car (vui-element-bounds
                         (car (vulpea-ui-test--buttons-tagged "link"))))))
          (should (equal last-message
                         (concat "vulpea-ui: nothing to link in Note A:"
                                 " the line changed or the mention is not"
                                 " plain text"))))))))

(ert-deftest vulpea-ui-test-mentions-link-action-nothing-unsaved ()
  "Nothing linked in a buffer with unsaved changes points at the save.
The file is what the list shows, so only saving brings the two in line."
  (let ((a (vulpea-ui-test--make-mock-note "id-a" "Note A")))
    (vulpea-ui-test--render-mentions
        (list (list :note a :path "/a.org" :line 3 :context "mentions Target here"))
      (with-current-buffer buf-name
        (vulpea-ui-test--with-link-stub '(0 . t)
          (should (vui-activate
                   (car (vui-element-bounds
                         (car (vulpea-ui-test--buttons-tagged "link"))))))
          (should (equal last-message
                         (concat "vulpea-ui: nothing to link in Note A,"
                                 " which has unsaved changes;"
                                 " save it to update the list"))))))))

;;; Ignored notes widget render tests

(defmacro vulpea-ui-test--render-ignored-notes (ignored-form &rest body)
  "Render the ignored-notes widget and run BODY with OUTPUT bound.

`vulpea-mentions-ignored-notes' is stubbed to return IGNORED-FORM, so
the widget renders deterministically with no database.  IGNORED-FORM
is evaluated on every call, so BODY can change what the stub answers
between renders.  OUTPUT is the rendered sidebar buffer text, INSTANCE the
mounted sidebar root, NOTE the note it mounts and BUF-NAME the buffer
holding it, so BODY can refresh the sidebar for another note.  The
widget registry is isolated to the ignored-notes widget for the
duration of the render."
  (declare (indent 1))
  `(vulpea-ui-test--with-clean-registry
     (vulpea-ui-register-widget 'ignored-notes
                                :component 'vulpea-ui-widget-ignored-notes
                                :order 475)
     (let ((note (vulpea-ui-test--make-mock-note "tgt" "Target"))
           (buf-name "*vulpea-ui-ignored-test*"))
       (with-current-buffer (get-buffer-create buf-name)
         (vulpea-ui-sidebar-mode))
       (cl-letf (((symbol-function 'vulpea-mentions-ignored-notes)
                  (lambda (_note) ,ignored-form)))
         (unwind-protect
             (let* ((instance
                     (vui-mount (vui-component 'vulpea-ui-sidebar-root
                                               :note note)
                                buf-name))
                    (output (with-current-buffer buf-name
                              (buffer-substring-no-properties
                               (point-min) (point-max)))))
               ,@body)
           (when (get-buffer buf-name)
             (kill-buffer buf-name)))))))

(ert-deftest vulpea-ui-test-ignored-notes-widget-lists ()
  "Ignored notes render as links with an unignore button, under a count."
  (let ((a (vulpea-ui-test--make-mock-note "id-a" "Note A"))
        (b (vulpea-ui-test--make-mock-note "id-b" "Note B")))
    (vulpea-ui-test--render-ignored-notes (list a b)
      ;; Header shows how many notes are ignored
      (should (string-match-p "Ignored Notes (2)" output))
      ;; Both ignored notes appear, each with its unignore button
      (should (string-match-p (regexp-quote "[Note A] [unignore]") output))
      (should (string-match-p (regexp-quote "[Note B] [unignore]") output)))))

(ert-deftest vulpea-ui-test-ignored-notes-widget-empty ()
  "A note that ignores nothing gets no ignored notes widget at all."
  (vulpea-ui-test--render-ignored-notes nil
    (should (string-empty-p (string-trim output)))))

(ert-deftest vulpea-ui-test-ignored-notes-unignore-from ()
  "Render an unignore button for each ignored note.
Pressing the button passes the note arguments to
`vulpea-mentions-unignore-from' in the expected order.  The point should
be placed at the Ignored Notes group after the on-click function
returns."
  (let ((a (vulpea-ui-test--make-mock-note "id-a" "Note A"))
        (b (vulpea-ui-test--make-mock-note "id-b" "Note B")))
    (vulpea-ui-test--render-ignored-notes (list a b)
      (should (string-match-p (regexp-quote "[Note A] [unignore]") output))
      (should (string-match-p (regexp-quote "[Note B] [unignore]") output))
      (with-current-buffer buf-name
        (let ((calls nil)
              (last-message nil))
          (cl-letf (((symbol-function 'vulpea-mentions-unignore-from)
                     (lambda (note from-note)
                       (push (list (vulpea-note-id note)
                                   (vulpea-note-id from-note))
                             calls)))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (when fmt
                         (setq last-message (apply #'format fmt args)))
                       nil)))
            ;; Press Note A's unignore button (the first one in the buffer),
            ;; going through the button's own :on-click wiring.
            (let ((unignore-buttons
                   (seq-filter
                    (lambda (w)
                      (equal (vui-element-get w :vui-tag) "unignore"))
                    (vui--collect-widgets))))
              (should (= (length unignore-buttons) 2))
              (should (vui-activate
                       (car (vui-element-bounds (car unignore-buttons)))))))
          ;; The viewed note comes first, the ignored note second.
          (should (equal calls '(("tgt" "id-a"))))
          (should (equal last-message
                         "vulpea-ui: unignored mentions of Target from Note A")))
        (let ((ignored-notes
               (seq-find
                (lambda (w)
                  (equal (vui-element-get w :vui-key)
                         vulpea-ui--ignored-notes-title))
                (vui--collect-widgets))))
          (should (= (point) (car (vui-element-bounds ignored-notes)))))))))

(ert-deftest vulpea-ui-test-ignored-notes-unignore-last-anchors-on-mentions ()
  "Unignoring the last ignored note moves point to the unlinked mentions head.
The ignored notes widget goes away with its last entry, so its own head
cannot hold point across the refresh that follows.  The unlinked
mentions head can, and it is where the note shows up again."
  (let* ((note (vulpea-ui-test--make-mock-note "tgt" "Target"))
         (ignored (list (vulpea-ui-test--make-mock-note "id-a" "Note A")))
         (buf-name "*vulpea-ui-ignored-test*")
         (vui-render-delay nil)
         (head-pos
          (lambda ()
            (when-let* ((head (seq-find
                               (lambda (w)
                                 (equal (vui-element-get w :vui-key)
                                        vulpea-ui--unlinked-mentions-title))
                               (vui--collect-widgets))))
              (car (vui-element-bounds head))))))
    (vulpea-ui-test--with-clean-registry
      (vulpea-ui-register-widget 'unlinked-mentions
                                 :component 'vulpea-ui-widget-unlinked-mentions
                                 :order 350)
      (vulpea-ui-register-widget 'ignored-notes
                                 :component 'vulpea-ui-widget-ignored-notes
                                 :order 475)
      (with-current-buffer (get-buffer-create buf-name)
        (vulpea-ui-sidebar-mode))
      (cl-letf (((symbol-function 'vulpea-note-unlinked-mentions-async)
                 (lambda (_note resolve _reject) (funcall resolve nil) nil))
                ((symbol-function 'vulpea-mentions-ignored-notes)
                 (lambda (_note) ignored))
                ((symbol-function 'vulpea-mentions-unignore-from)
                 (lambda (_note _from-note) (setq ignored nil)))
                ((symbol-function 'message) #'ignore))
        (unwind-protect
            (let ((instance (vui-mount (vui-component 'vulpea-ui-sidebar-root
                                                      :note note)
                                       buf-name)))
              (with-current-buffer buf-name
                (let ((button (seq-find
                               (lambda (w)
                                 (equal (vui-element-get w :vui-tag)
                                        "unignore"))
                               (vui--collect-widgets))))
                  (should (vui-activate (car (vui-element-bounds button)))))
                (should (= (point) (funcall head-pos)))
                ;; The refresh that follows the edit drops the widget,
                ;; and point stays on the head it was moved to.
                (vui-update instance (list :note note))
                (should-not (string-match-p "Ignored Notes" (buffer-string)))
                (should (= (point) (funcall head-pos)))))
          (when (get-buffer buf-name)
            (kill-buffer buf-name)))))))

(ert-deftest vulpea-ui-test-ignored-notes-widget-memo-follows-the-note ()
  "A soft refresh recomputes ignored notes only when the note changed.

An idle sidebar refresh goes through `vui-update-props', which keeps
memos: re-rendering for a note equal to the cached one serves the
cached list without asking the database again, while a note that
changed drops it.  MEMO-CONSULTS proves the refresh really re-rendered
the widget, so the no-recompute expectation cannot pass by accident."
  (let* ((a (vulpea-ui-test--make-mock-note "id-a" "Note A"))
         (b (vulpea-ui-test--make-mock-note "id-b" "Note B"))
         (c (vulpea-ui-test--make-mock-note "id-c" "Note C"))
         (ignored-calls 0)
         (ignored (list c a))
         (vui-render-delay nil))
    (vulpea-ui-test--render-ignored-notes
        ;; Stand-in for the lookup the widget performs: it answers from
        ;; IGNORED on every call and caches nothing, so a skipped call
        ;; is the memo's doing, not this stub's.
        (progn
          (cl-incf ignored-calls)
          ignored)
      (let ((rendered
             (lambda ()
               (with-current-buffer buf-name
                 (buffer-substring-no-properties (point-min) (point-max))))))
        (should (= ignored-calls 1))
        (should (string-match-p "Ignored Notes (2)" output))
        (let ((memo-consults 0)
              (orig (symbol-function 'vui--get-or-update-memo)))
          (cl-letf (((symbol-function 'vui--get-or-update-memo)
                     (lambda (&rest args)
                       (cl-incf memo-consults)
                       (apply orig args))))
            ;; The same note content again, as a fresh struct - what an
            ;; idle refresh passes after re-reading it from the
            ;; database.  The widget re-renders, but from the cache.
            (vui-update-props instance (list :note note))
            (should (> memo-consults 0))
            (should (= ignored-calls 1))
            (should (equal (funcall rendered) output))
            ;; The note changed, so the cached list must be dropped
            ;; and the fresh one rendered.
            (setq ignored (list b))
            (vui-update-props instance
                              (list :note (vulpea-ui-test--make-mock-note
                                           "tgt" "Target Changed")))
            (should (= ignored-calls 2))
            (should (string-match-p "Ignored Notes (1)" (funcall rendered)))
            (should (string-match-p (regexp-quote "[Note B] [unignore]")
                                    (funcall rendered)))
            (should-not (string-match-p "Note A" (funcall rendered)))))))))


;;; Schema health widget

(ert-deftest vulpea-ui-test-schema-health-no-schema ()
  "No applicable schema yields nil, so the widget hides."
  (let ((vulpea-schema--registry (make-hash-table :test 'eq)))
    (vulpea-schema-define 'wine
      :predicate (lambda (n) (member "wine" (vulpea-note-tags n)))
      :fields '((:key "name" :required t)))
    (should-not (vulpea-ui--schema-note-health
                 (make-vulpea-note :id "b" :title "B" :tags '("beer"))))
    (should-not (vulpea-ui--schema-note-health nil))))

(ert-deftest vulpea-ui-test-schema-health-conformant ()
  "A conformant note reports its schema and no violations."
  (let ((vulpea-schema--registry (make-hash-table :test 'eq)))
    (vulpea-schema-define 'wine
      :predicate (lambda (n) (member "wine" (vulpea-note-tags n)))
      :fields '((:key "name" :required t)))
    (let ((h (vulpea-ui--schema-note-health
              (make-vulpea-note :id "w" :title "W" :tags '("wine")
                                :meta '(("name" "Chablis"))))))
      (should (equal (plist-get h :schemas) '(wine)))
      (should-not (plist-get h :violations)))))

(ert-deftest vulpea-ui-test-schema-health-violations ()
  "A non-conformant note reports its violations."
  (let ((vulpea-schema--registry (make-hash-table :test 'eq)))
    (vulpea-schema-define 'wine
      :predicate (lambda (n) (member "wine" (vulpea-note-tags n)))
      :fields '((:key "name" :required t)
                (:key "colour" :type symbol :one-of (red white))))
    (let* ((h (vulpea-ui--schema-note-health
               (make-vulpea-note :id "w" :title "W" :tags '("wine")
                                 :meta '(("colour" "blue")))))
           (vs (plist-get h :violations)))
      (should (equal (plist-get h :schemas) '(wine)))
      (should (= (length vs) 2)))))

(ert-deftest vulpea-ui-test-schema-violation-severity ()
  "Structural problems are errors; value problems are warnings."
  (should (eq (vulpea-ui--schema-violation-severity 'missing-required) 'error))
  (should (eq (vulpea-ui--schema-violation-severity 'wrong-type) 'error))
  (should (eq (vulpea-ui--schema-violation-severity 'invalid-reference) 'error))
  (should (eq (vulpea-ui--schema-violation-severity 'disallowed-value) 'warning))
  (should (eq (vulpea-ui--schema-violation-severity 'invalid-value) 'warning))
  (should (eq (vulpea-ui--schema-violation-severity 'invalid-target) 'warning)))

(ert-deftest vulpea-ui-test-schema-violation-reason ()
  "Reason text is terse and field-spec aware."
  (let ((vulpea-schema--registry (make-hash-table :test 'eq)))
    (vulpea-schema-define 'wine
      :predicate (lambda (_n) t)
      :fields '((:key "name" :required t)
                (:key "colour" :type symbol :one-of (red white rose))
                (:key "vintage" :type number)))
    (let* ((note (make-vulpea-note :id "w" :title "W" :tags '("wine")
                                   :meta '(("colour" "blue") ("vintage" "old"))))
           (vs (vulpea-schema-validate note 'wine))
           (by-field (lambda (f) (cl-find f vs :key #'vulpea-violation-field
                                          :test #'equal))))
      (should (equal (vulpea-ui--schema-violation-reason
                      (funcall by-field "name") note)
                     "required"))
      (should (string-match-p
               "red/white/rose"
               (vulpea-ui--schema-violation-reason (funcall by-field "colour") note)))
      (should (string-match-p
               "number"
               (vulpea-ui--schema-violation-reason
                (funcall by-field "vintage") note))))))

(defmacro vulpea-ui-test--with-wine-note (content meta &rest body)
  "Visit a temp wine file of CONTENT; bind NOTE (level-0, META) and BUF.
Registers a `wine' schema requiring `name' and constraining `colour'."
  (declare (indent 2))
  `(let ((vulpea-schema--registry (make-hash-table :test 'eq))
         (file (make-temp-file "vulpea-ui-schema-" nil ".org")))
     (unwind-protect
         (progn
           (with-temp-file file (insert ,content))
           (vulpea-schema-define 'wine
             :predicate (lambda (_n) t)
             :fields '((:key "name" :required t)
                       (:key "colour" :type symbol :one-of (red white))))
           (let ((buf (find-file-noselect file))
                 (note (make-vulpea-note :id "w1" :title "Wine" :path file
                                         :level 0 :pos 1 :tags '("wine")
                                         :meta ,meta)))
             (unwind-protect (progn ,@body) (kill-buffer buf))))
       (when (file-exists-p file) (delete-file file)))))

(defun vulpea-ui-test--wine-violation (note field)
  "Return NOTE's wine-schema violation for FIELD."
  (cl-find field (vulpea-schema-validate note 'wine)
           :key #'vulpea-violation-field :test #'equal))

(ert-deftest vulpea-ui-test-schema-violation-position-value ()
  "A value violation points at its field's line."
  (vulpea-ui-test--with-wine-note
      ":PROPERTIES:\n:ID: w1\n:END:\n#+title: Wine\n#+filetags: :wine:\n\n- colour :: blue\n"
      '(("colour" "blue"))
    (with-current-buffer buf
      (goto-char (vulpea-ui--schema-violation-position
                  (vulpea-ui-test--wine-violation note "colour") note))
      (should (looking-at-p "^- colour ::")))))

(ert-deftest vulpea-ui-test-schema-violation-position-missing-with-meta ()
  "A missing field lands on the metadata block, not the top of the file."
  (vulpea-ui-test--with-wine-note
      ":PROPERTIES:\n:ID: w1\n:END:\n#+title: Wine\n#+filetags: :wine:\n\n- colour :: blue\n"
      '(("colour" "blue"))
    (with-current-buffer buf
      (let ((pos (vulpea-ui--schema-violation-position
                  (vulpea-ui-test--wine-violation note "name") note)))
        (should (> pos (point-min)))
        (goto-char pos)
        (should (looking-at-p "^- colour ::"))))))

(ert-deftest vulpea-ui-test-schema-violation-position-missing-no-meta ()
  "A missing field with no metadata yet lands after the note's header."
  (vulpea-ui-test--with-wine-note
      ":PROPERTIES:\n:ID: w1\n:END:\n#+title: Wine\n#+filetags: :wine:\n\nbody text\n"
      nil
    (with-current-buffer buf
      (let ((pos (vulpea-ui--schema-violation-position
                  (vulpea-ui-test--wine-violation note "name") note)))
        (should (> pos (point-min)))
        (goto-char pos)
        (should-not (looking-at-p "^\\(:\\|#\\+\\)"))))))

(ert-deftest vulpea-ui-test-schema-fix-violation-action ()
  "Fixing a violation persists the change, re-indexes, and refreshes."
  (vulpea-ui-test--with-wine-note
      ":PROPERTIES:\n:ID: w1\n:END:\n#+title: Wine\n#+filetags: :wine:\n\n- colour :: blue\n"
      '(("colour" "blue"))
    (let ((fixed nil) (reindexed nil) (refreshed nil) (saved nil))
      (cl-letf (((symbol-function 'vulpea-schema-fix-violation)
                 (lambda (v &optional _bound) (setq fixed v) "Chateau Test"))
                ((symbol-function 'vulpea-db-update-file)
                 (lambda (p) (setq reindexed p)))
                ((symbol-function 'vulpea-ui-sidebar-refresh)
                 (lambda () (setq refreshed t)))
                ((symbol-function 'save-buffer)
                 (lambda (&rest _) (setq saved t))))
        (vulpea-ui--schema-fix-violation-action
         note (vulpea-ui-test--wine-violation note "name"))
        (should fixed)
        (should saved)
        (should (equal reindexed (vulpea-note-path note)))
        (should refreshed)))))

(ert-deftest vulpea-ui-test-schema-fix-violation-action-skip ()
  "A cancelled fix persists nothing and does not refresh."
  (vulpea-ui-test--with-wine-note
      ":PROPERTIES:\n:ID: w1\n:END:\n#+title: Wine\n#+filetags: :wine:\n\n- colour :: blue\n"
      '(("colour" "blue"))
    (let ((reindexed nil) (refreshed nil) (saved nil))
      (cl-letf (((symbol-function 'vulpea-schema-fix-violation)
                 (lambda (_v &optional _bound) nil))
                ((symbol-function 'vulpea-db-update-file)
                 (lambda (_p) (setq reindexed t)))
                ((symbol-function 'vulpea-ui-sidebar-refresh)
                 (lambda () (setq refreshed t)))
                ((symbol-function 'save-buffer)
                 (lambda (&rest _) (setq saved t))))
        (vulpea-ui--schema-fix-violation-action
         note (vulpea-ui-test--wine-violation note "name"))
        (should-not saved)
        (should-not reindexed)
        (should-not refreshed)))))

(ert-deftest vulpea-ui-test-schema-fix-violation-action-writes-buffer ()
  "The action drives the real fixer to insert the missing field."
  (skip-unless (fboundp 'vulpea-schema-fix-violation))
  (vulpea-ui-test--with-wine-note
      ":PROPERTIES:\n:ID: w1\n:END:\n#+title: Wine\n#+filetags: :wine:\n\n- colour :: red\n"
      '(("colour" "red"))
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _) "Chateau Test"))
              ((symbol-function 'vulpea-db-update-file) #'ignore)
              ((symbol-function 'vulpea-ui-sidebar-refresh) #'ignore))
      (vulpea-ui--schema-fix-violation-action
       note (vulpea-ui-test--wine-violation note "name"))
      (with-current-buffer buf
        (goto-char (point-min))
        (should (re-search-forward "^- name :: Chateau Test" nil t))))))

;;; Schema dashboard

(ert-deftest vulpea-ui-test-schema-dashboard-sort ()
  "Schemas needing attention sort first, unused last, then by name."
  (let ((wine (vulpea-schema-health--create :schema 'wine :covered 5 :invalid 2))
        (apple (vulpea-schema-health--create :schema 'apple :covered 3 :invalid 1))
        (producer (vulpea-schema-health--create :schema 'producer :covered 5 :invalid 0))
        (region (vulpea-schema-health--create :schema 'region :covered 0 :invalid 0)))
    (should (equal (mapcar #'vulpea-schema-health-schema
                           (vulpea-ui-schema-dashboard--sort
                            (list producer region wine apple)))
                   '(apple wine producer region)))))

(ert-deftest vulpea-ui-test-schema-dashboard-status ()
  "Status text and face reflect covered and invalid counts."
  (let ((inv (vulpea-schema-health--create :schema 'w :covered 5 :invalid 2))
        (ok (vulpea-schema-health--create :schema 'w :covered 5 :invalid 0))
        (one (vulpea-schema-health--create :schema 'w :covered 1 :invalid 0))
        (unused (vulpea-schema-health--create :schema 'w :covered 0 :invalid 0)))
    (should (equal (vulpea-ui-schema-dashboard--status-text inv) "5 notes · 2 invalid"))
    (should (equal (vulpea-ui-schema-dashboard--status-text ok) "5 notes · all valid"))
    (should (equal (vulpea-ui-schema-dashboard--status-text one) "1 note · all valid"))
    (should (equal (vulpea-ui-schema-dashboard--status-text unused) "unused"))
    (should (eq (vulpea-ui-schema-dashboard--status-face inv)
                'vulpea-ui-schema-health-error-face))
    (should (eq (vulpea-ui-schema-dashboard--status-face ok)
                'vulpea-ui-schema-health-ok-face))
    (should (eq (vulpea-ui-schema-dashboard--status-face unused) 'shadow))))

(ert-deftest vulpea-ui-test-schema-dashboard-summary ()
  "The summary counts schemas and how many have issues."
  (let ((a (vulpea-schema-health--create :schema 'a :covered 5 :invalid 2))
        (b (vulpea-schema-health--create :schema 'b :covered 5 :invalid 0))
        (c (vulpea-schema-health--create :schema 'c :covered 0 :invalid 0)))
    (should (equal (vulpea-ui-schema-dashboard--summary-text (list a b c))
                   "3 schemas · 1 with issues"))
    (should (equal (vulpea-ui-schema-dashboard--summary-text (list b c))
                   "2 schemas · all healthy"))
    (should (equal (vulpea-ui-schema-dashboard--summary-text (list a))
                   "1 schema · 1 with issues"))))

(ert-deftest vulpea-ui-test-schema-dashboard-includes-text ()
  "Include relationships render both ways, or nil when absent."
  (let ((inc (vulpea-schema-health--create :schema 'wine :includes '(base-thing)))
        (by (vulpea-schema-health--create :schema 'base :included-by '(wine producer)))
        (both (vulpea-schema-health--create :schema 'mid :includes '(base)
                                            :included-by '(leaf)))
        (none (vulpea-schema-health--create :schema 'lonely)))
    (should (equal (vulpea-ui-schema-dashboard--includes-text inc)
                   "includes base-thing"))
    (should (equal (vulpea-ui-schema-dashboard--includes-text by)
                   "included by wine, producer"))
    (should (equal (vulpea-ui-schema-dashboard--includes-text both)
                   "includes base · included by leaf"))
    (should-not (vulpea-ui-schema-dashboard--includes-text none))))

(ert-deftest vulpea-ui-test-schema-dashboard-width ()
  "Width falls back to `fill-column' when the dashboard has no window."
  (with-temp-buffer
    (setq fill-column 72)
    (should (= (vulpea-ui-schema-dashboard--width) 72))))

(ert-deftest vulpea-ui-test-schema-dashboard-renders ()
  "The command builds a buffer listing schemas, counts, and invalid notes."
  (let ((vulpea-schema--registry (make-hash-table :test 'eq)))
    (vulpea-schema-define 'wine
      :predicate (lambda (n) (member "wine" (vulpea-note-tags n)))
      :fields '((:key "name" :required t)))
    (cl-letf (((symbol-function 'vulpea-db-query)
               (lambda (&rest _)
                 (list (make-vulpea-note :id "a" :title "Good Wine"
                                         :tags '("wine") :meta '(("name" "A")))
                       (make-vulpea-note :id "b" :title "Bad Wine"
                                         :tags '("wine") :meta nil)))))
      (save-window-excursion
        (unwind-protect
            (progn
              (vulpea-ui-schema-dashboard)
              (with-current-buffer "*vulpea schema*"
                (let ((text (buffer-substring-no-properties (point-min) (point-max))))
                  (should (string-match-p "Schema health" text))
                  (should (string-match-p "wine" text))
                  (should (string-match-p "1 invalid" text))
                  (should (string-match-p "Bad Wine" text)))))
          (when (get-buffer "*vulpea schema*")
            (kill-buffer "*vulpea schema*")))))))

(ert-deftest vulpea-ui-test-schema-dashboard-fix-violation ()
  "Fixing one violation from the dashboard persists, re-indexes, refreshes."
  (vulpea-ui-test--with-wine-note
      ":PROPERTIES:\n:ID: w1\n:END:\n#+title: Wine\n#+filetags: :wine:\n\n- colour :: blue\n"
      '(("colour" "blue"))
    (let ((fixed nil) (reindexed nil) (refreshed nil) (saved nil)
          (v (make-vulpea-violation :type 'disallowed-value :field "colour")))
      (cl-letf (((symbol-function 'pop-to-buffer) #'ignore)
                ((symbol-function 'vulpea-schema-fix-violation)
                 (lambda (vv &optional _bound) (setq fixed vv) "red"))
                ((symbol-function 'vulpea-db-update-file)
                 (lambda (p) (setq reindexed p)))
                ((symbol-function 'vulpea-ui-schema-dashboard-refresh)
                 (lambda () (setq refreshed t)))
                ((symbol-function 'save-buffer)
                 (lambda (&rest _) (setq saved t))))
        (vulpea-ui-schema-dashboard--fix-violation note v)
        (should (eq fixed v))
        (should saved)
        (should (equal reindexed (vulpea-note-path note)))
        (should refreshed)))))

(ert-deftest vulpea-ui-test-schema-dashboard-fix-violation-skip ()
  "A skipped fix persists nothing and does not refresh."
  (vulpea-ui-test--with-wine-note
      ":PROPERTIES:\n:ID: w1\n:END:\n#+title: Wine\n#+filetags: :wine:\n\n- colour :: blue\n"
      '(("colour" "blue"))
    (let ((reindexed nil) (refreshed nil) (saved nil)
          (v (make-vulpea-violation :type 'disallowed-value :field "colour")))
      (cl-letf (((symbol-function 'pop-to-buffer) #'ignore)
                ((symbol-function 'vulpea-schema-fix-violation)
                 (lambda (_v &optional _b) nil))
                ((symbol-function 'vulpea-db-update-file)
                 (lambda (_p) (setq reindexed t)))
                ((symbol-function 'vulpea-ui-schema-dashboard-refresh)
                 (lambda () (setq refreshed t)))
                ((symbol-function 'save-buffer)
                 (lambda (&rest _) (setq saved t))))
        (vulpea-ui-schema-dashboard--fix-violation note v)
        (should-not saved)
        (should-not reindexed)
        (should-not refreshed)))))

(ert-deftest vulpea-ui-test-schema-dashboard-fix-violation-writes ()
  "The dashboard fix drives the real fixer for one violation."
  (skip-unless (fboundp 'vulpea-schema-fix-violation))
  (vulpea-ui-test--with-wine-note
      ":PROPERTIES:\n:ID: w1\n:END:\n#+title: Wine\n#+filetags: :wine:\n\n- colour :: red\n"
      '(("colour" "red"))
    (cl-letf (((symbol-function 'pop-to-buffer) #'ignore)
              ((symbol-function 'read-string)
               (lambda (&rest _) "Chateau Test"))
              ((symbol-function 'vulpea-db-update-file) #'ignore)
              ((symbol-function 'vulpea-ui-schema-dashboard-refresh) #'ignore))
      (vulpea-ui-schema-dashboard--fix-violation
       note (car (vulpea-schema-validate note 'wine)))
      (with-current-buffer buf
        (goto-char (point-min))
        (should (re-search-forward "^- name :: Chateau Test" nil t))))))

(ert-deftest vulpea-ui-test-schema-dashboard-refresh-targets-buffer ()
  "Refreshing from another buffer updates the dashboard, not the caller."
  (let ((vulpea-schema--registry (make-hash-table :test 'eq)))
    (vulpea-schema-define 'wine
      :predicate (lambda (n) (member "wine" (vulpea-note-tags n)))
      :fields '((:key "name" :required t)))
    (cl-letf (((symbol-function 'vulpea-db-query)
               (lambda (&rest _)
                 (list (make-vulpea-note :id "b" :title "Bad Wine"
                                         :tags '("wine") :meta nil)))))
      (let ((other (get-buffer-create "*not-the-dashboard*")))
        (unwind-protect
            (save-window-excursion
              (vulpea-ui-schema-dashboard)
              (with-current-buffer other
                (insert "untouched")
                (vulpea-ui-schema-dashboard-refresh)
                (should (equal (buffer-string) "untouched"))
                (should-not vulpea-ui-schema-dashboard--instance))
              (with-current-buffer vulpea-ui-schema-dashboard-buffer-name
                (should vulpea-ui-schema-dashboard--instance)))
          (kill-buffer other)
          (when (get-buffer vulpea-ui-schema-dashboard-buffer-name)
            (kill-buffer vulpea-ui-schema-dashboard-buffer-name)))))))

(ert-deftest vulpea-ui-test-schema-dashboard-fix-keeps-note-buffer ()
  "Fixing from the dashboard leaves the note's own buffer an org buffer."
  (skip-unless (fboundp 'vulpea-schema-fix-violation))
  (vulpea-ui-test--with-wine-note
      ":PROPERTIES:\n:ID: w1\n:END:\n#+title: Wine\n#+filetags: :wine:\n\n- colour :: red\n"
      '(("colour" "red"))
    (cl-letf (((symbol-function 'vulpea-db-query) (lambda (&rest _) (list note)))
              ((symbol-function 'read-string) (lambda (&rest _) "Chateau Test"))
              ((symbol-function 'vulpea-db-update-file) #'ignore))
      (unwind-protect
          (save-window-excursion
            (vulpea-ui-schema-dashboard)
            (vulpea-ui-schema-dashboard--fix-violation
             note (car (vulpea-schema-validate note 'wine)))
            (should (buffer-live-p buf))
            (with-current-buffer buf
              (should (derived-mode-p 'org-mode))
              (should-not vulpea-ui-schema-dashboard--instance)))
        (when (get-buffer vulpea-ui-schema-dashboard-buffer-name)
          (kill-buffer vulpea-ui-schema-dashboard-buffer-name))))))

;;; Schema dashboard cursor identity

(defun vulpea-ui-test--dashboard-health ()
  "Build a two-schema health list that stresses key uniqueness.
`producer' and `wine' both flag note a (Chateau) for a missing `name',
so the same note and the same name/missing-required violation appear in
two sections (keys must separate them by schema).  `wine' also flags
Chateau's colour and gives note c (Rioja) two colour/disallowed-value
violations, which share a field and type within one section (keys must
separate them by their per-note index)."
  (let* ((chateau (make-vulpea-note :id "a" :title "Chateau"
                                    :path "/tmp/a.org" :level 0 :pos 1))
         (rioja (make-vulpea-note :id "c" :title "Rioja"
                                  :path "/tmp/c.org" :level 0 :pos 1))
         (mk (lambda (schema field type)
               (make-vulpea-violation :schema schema :field field :type type
                                      :note-id "x" :note-title "x")))
         (wine (vulpea-schema-health--create
                :schema 'wine :covered 3 :invalid 2
                :invalid-notes
                (list (cons chateau
                            (list (funcall mk 'wine "name" 'missing-required)
                                  (funcall mk 'wine "colour" 'disallowed-value)))
                      (cons rioja
                            (list (funcall mk 'wine "colour" 'disallowed-value)
                                  (funcall mk 'wine "colour" 'disallowed-value))))))
         (producer (vulpea-schema-health--create
                    :schema 'producer :covered 2 :invalid 1
                    :invalid-notes
                    (list (cons chateau
                                (list (funcall mk 'producer "name"
                                               'missing-required)))))))
    (vulpea-ui-schema-dashboard--sort (list wine producer))))

(defun vulpea-ui-test--expand-notes ()
  "Press every collapsed note toggle (▶ Chateau/Rioja) until all expand.
Bounded so a stuck render never spins forever."
  (let ((titles '("Chateau" "Rioja"))
        (guard 0))
    (catch 'done
      (while (< guard 20)
        (setq guard (1+ guard))
        (let ((pressed nil))
          (catch 'again
            (dolist (w (vui--collect-widgets))
              (let ((tag (vui-element-get w :vui-tag)))
                (when (and tag (string-prefix-p "▶ " tag)
                           (member (substring tag 2) titles))
                  (vui-activate (car (vui-element-bounds w)))
                  (setq pressed t)
                  (throw 'again nil)))))
          (unless pressed (throw 'done nil)))))))

(defmacro vulpea-ui-test--with-dashboard (&rest body)
  "Mount the dashboard root on the two-schema fixture, run BODY, clean up.
BODY runs in the dashboard buffer with all note toggles expanded and
`vui-render-delay' disabled so presses re-render synchronously."
  (declare (indent 0))
  `(let ((vui-render-delay nil)
         (fill-column 60))
     (unwind-protect
         (progn
           (vui-mount (vui-component 'vulpea-ui-schema-dashboard-root
                                     :health (vulpea-ui-test--dashboard-health))
                      "*vulpea schema test*")
           (with-current-buffer "*vulpea schema test*"
             (vulpea-ui-test--expand-notes)
             ,@body))
       (when (get-buffer "*vulpea schema test*")
         (kill-buffer "*vulpea schema test*")))))

(ert-deftest vulpea-ui-test-schema-dashboard-widget-keys ()
  "Every toggle and violation button carries a stable, globally-unique key.
Cursor restoration searches the whole buffer by a widget's `:vui-key', so
the keys have to be unique across sections, not merely within one."
  (vulpea-ui-test--with-dashboard
    (let ((keys (mapcar (lambda (w) (vui-element-get w :vui-key))
                        (vui--collect-widgets))))
      ;; Section toggles keyed by their schema symbol.
      (should (member 'wine keys))
      (should (member 'producer keys))
      ;; Note toggles keyed by (schema note-id); the shared note a gets a
      ;; distinct key under each schema.
      (should (member (list 'wine "a") keys))
      (should (member (list 'producer "a") keys))
      (should (member (list 'wine "c") keys))
      ;; Field buttons keyed by (field schema note-id field type index).
      ;; SCHEMA keeps a's name/missing-required distinct across sections.
      (should (member (list 'field 'wine "a" "name" 'missing-required 0) keys))
      (should (member (list 'field 'producer "a" "name" 'missing-required 0) keys))
      (should (member (list 'field 'wine "a" "colour" 'disallowed-value 1) keys))
      ;; Rioja's two colour/disallowed-value violations share a field and
      ;; type; the per-note INDEX is what keeps their keys apart.
      (should (member (list 'field 'wine "c" "colour" 'disallowed-value 0) keys))
      (should (member (list 'field 'wine "c" "colour" 'disallowed-value 1) keys))
      ;; Fix buttons mirror the field keys under a `fix' tag (when the fixer
      ;; is available, which is when the button renders at all).
      (when (fboundp 'vulpea-schema-fix-violation)
        (should (member (list 'fix 'wine "a" "name" 'missing-required 0) keys))
        (should (member (list 'fix 'producer "a" "name" 'missing-required 0) keys))
        (should (member (list 'fix 'wine "a" "colour" 'disallowed-value 1) keys))
        (should (member (list 'fix 'wine "c" "colour" 'disallowed-value 0) keys))
        (should (member (list 'fix 'wine "c" "colour" 'disallowed-value 1) keys)))
      ;; No interactive widget is left keyless, and no two share a key
      ;; (this is what would fail if the multi-value index were dropped).
      (should-not (memq nil keys))
      (should (= (length keys) (length (seq-uniq keys #'equal)))))))

(ert-deftest vulpea-ui-test-schema-dashboard-cursor-keeps-widget ()
  "Toggling a note keeps point on that toggle, not a same-label sibling.
Note a (Chateau) is invalid under both schemas, so two `▶ Chateau'
toggles exist.  Expanding wine's flips its label to `▼ Chateau'; without
a stable key, cursor restoration relocates point onto producer's
still-collapsed `▶ Chateau'."
  (let ((vui-render-delay nil)
        (fill-column 60))
    (unwind-protect
        (progn
          (vui-mount (vui-component 'vulpea-ui-schema-dashboard-root
                                    :health (vulpea-ui-test--dashboard-health))
                     "*vulpea schema test*")
          (with-current-buffer "*vulpea schema test*"
            (let* ((toggles (seq-filter
                             (lambda (w) (equal (vui-element-get w :vui-tag) "▶ Chateau"))
                             (vui--collect-widgets)))
                   (wine-chateau (car (last toggles))))
              ;; Two collapsed Chateau toggles, one per section.
              (should (= (length toggles) 2))
              ;; Park point on wine's Chateau toggle and expand it.
              (goto-char (car (vui-element-bounds wine-chateau)))
              (vui-activate)
              ;; Point rides the toggle we pressed: it is now expanded
              ;; (▼ Chateau), not producer's still-collapsed ▶ Chateau.
              (should (equal (vui-element-get (vui-element-at) :vui-tag)
                             "▼ Chateau")))))
      (when (get-buffer "*vulpea schema test*")
        (kill-buffer "*vulpea schema test*")))))

(ert-deftest vulpea-ui-test-schema-dashboard-cursor-survives-refresh ()
  "A refresh that drops rows above point keeps point on its own fix button.
This is the g-refresh / after-fix path: `vui-update' rebuilds the whole
buffer and rows above the target shift.  Every fix button shares the
label `fix', so only its key keeps point from sliding onto a sibling."
  (skip-unless (fboundp 'vulpea-schema-fix-violation)) ; no fix buttons otherwise
  (let ((vui-render-delay nil)
        (fill-column 60))
    (unwind-protect
        (let ((instance
               (vui-mount (vui-component 'vulpea-ui-schema-dashboard-root
                                         :health (vulpea-ui-test--dashboard-health))
                          "*vulpea schema test*")))
          (with-current-buffer "*vulpea schema test*"
            (vulpea-ui-test--expand-notes)
            ;; Fix buttons in buffer order: producer/Chateau/name (0),
            ;; wine/Chateau/name (1, our target), wine/Chateau/colour, then
            ;; Rioja's two.  Locate the target by POSITION, not by its key, so
            ;; a broken key makes this fail rather than silently skip.
            (let* ((fixes (seq-filter
                           (lambda (w) (equal (vui-element-get w :vui-tag) "fix"))
                           (vui--collect-widgets)))
                   (target (nth 1 fixes))
                   (target-key (list 'fix 'wine "a" "name" 'missing-required 0)))
              (should (equal (vui-element-get target :vui-key) target-key))
              ;; Park point on it, then refresh with producer gone so the rows
              ;; above it disappear.
              (goto-char (car (vui-element-bounds target)))
              (vui-update instance
                          (list :health
                                (seq-filter
                                 (lambda (h)
                                   (eq (vulpea-schema-health-schema h) 'wine))
                                 (vulpea-ui-test--dashboard-health))))
              ;; Point is still on the very same fix button, not another `fix'.
              (should (equal (vui-key-at)
                             target-key)))))
      (when (get-buffer "*vulpea schema test*")
        (kill-buffer "*vulpea schema test*")))))

;;; Schema dashboard point after a fix

(defun vulpea-ui-test--fix-health (where target-issues)
  "Wine health with a Target note among siblings; plus a trailing `zzz'.
WHERE places Target `middle' (Alpha, Target, Gamma) or `last' (Alpha,
Beta, Target).  Target carries TARGET-ISSUES vintage/wrong-type issues;
0 omits it, standing in for a note whose last issue was just fixed away."
  (let* ((note (lambda (id)
                 (make-vulpea-note :id id :title (concat "N-" id)
                                   :path (expand-file-name (format "/tmp/%s.org" id))
                                   :level 0 :pos 1)))
         (viols (lambda (n)
                  (make-list n (make-vulpea-violation
                                :schema 'wine :field "vintage" :type 'wrong-type
                                :note-id "x" :note-title "x"))))
         (entry (lambda (id n) (cons (funcall note id) (funcall viols n))))
         (target (and (> target-issues 0) (funcall entry "target" target-issues)))
         (notes (delq nil
                      (pcase where
                        ('middle (list (funcall entry "alpha" 1) target
                                       (funcall entry "gamma" 1)))
                        ('last (list (funcall entry "alpha" 1)
                                     (funcall entry "beta" 1) target))))))
    (vulpea-ui-schema-dashboard--sort
     (list (vulpea-schema-health--create
            :schema 'wine :covered 9 :invalid (length notes) :invalid-notes notes)
           (vulpea-schema-health--create :schema 'zzz :covered 2 :invalid 0)))))

(defun vulpea-ui-test--simulate-fix (instance where before after)
  "Stand on Target's toggle, refresh to health (WHERE AFTER), return where
point lands.  This mirrors `vulpea-ui-schema-dashboard--fix-violation',
which anchors point on the fixed note's toggle before refreshing and
leaves the landing to vui's cursor restoration."
  (ignore before)
  (goto-char (car (vui-element-bounds
                   (seq-find (lambda (w) (equal (vui-element-get w :vui-key)
                                                (list 'wine "target")))
                             (vui--collect-widgets)))))
  (vui-update instance (list :health (vulpea-ui-test--fix-health where after)))
  (vui-key-at))

(ert-deftest vulpea-ui-test-schema-dashboard-fix-lands-on-next-note ()
  "Fixing a middle note leaves point on the note that slid into its place.
When the note is fixed away, vui's cursor restoration lands on the
sibling now at its tree path: the next note."
  (let ((vui-render-delay nil) (fill-column 80)
        (bufname vulpea-ui-schema-dashboard-buffer-name))
    (unwind-protect
        (let ((instance (vui-mount
                         (vui-component 'vulpea-ui-schema-dashboard-root
                                        :health (vulpea-ui-test--fix-health 'middle 1))
                         bufname)))
          (with-current-buffer bufname
            (let ((landed (vulpea-ui-test--simulate-fix instance 'middle 1 0)))
              (should-not (= (point) (point-min)))
              (should (equal landed (list 'wine "gamma"))))))
      (when (get-buffer bufname) (kill-buffer bufname)))))

(ert-deftest vulpea-ui-test-schema-dashboard-fix-keeps-point-on-note ()
  "Fixing one of a note's several issues keeps point on that note.
The note survives the refresh with one fewer issue, so point on its
toggle is restored to the same toggle."
  (let ((vui-render-delay nil) (fill-column 80)
        (bufname vulpea-ui-schema-dashboard-buffer-name))
    (unwind-protect
        (let ((instance (vui-mount
                         (vui-component 'vulpea-ui-schema-dashboard-root
                                        :health (vulpea-ui-test--fix-health 'middle 2))
                         bufname)))
          (with-current-buffer bufname
            (should (equal (vulpea-ui-test--simulate-fix instance 'middle 2 1)
                           (list 'wine "target")))))
      (when (get-buffer bufname) (kill-buffer bufname)))))

(ert-deftest vulpea-ui-test-schema-dashboard-fix-last-note-moves-up ()
  "Fixing the section's last note moves point up to the previous note.
Target is wine's last note; once it is gone vui recovers to the previous
note in the same section (a longer shared path prefix) rather than down
into the trailing `zzz' section."
  (let ((vui-render-delay nil) (fill-column 80)
        (bufname vulpea-ui-schema-dashboard-buffer-name))
    (unwind-protect
        (let ((instance (vui-mount
                         (vui-component 'vulpea-ui-schema-dashboard-root
                                        :health (vulpea-ui-test--fix-health 'last 1))
                         bufname)))
          (with-current-buffer bufname
            (should (equal (vulpea-ui-test--simulate-fix instance 'last 1 0)
                           (list 'wine "beta")))))
      (when (get-buffer bufname) (kill-buffer bufname)))))

(ert-deftest vulpea-ui-test-schema-dashboard-fix-violation-repositions-point ()
  "The whole fix action leaves point on the previous note when it clears the
section's last note: the dashboard anchors point on the fixed note and vui
recovers from there.  Here point starts on the note, as after activating
the fix button from the keyboard."
  (skip-unless (fboundp 'vulpea-schema-fix-violation))
  (let ((vui-render-delay nil) (fill-column 80)
        (bufname vulpea-ui-schema-dashboard-buffer-name)
        (gone nil))
    (cl-letf (((symbol-function 'vulpea-schema-collection-health)
               (lambda (&rest _) (vulpea-ui-test--fix-health 'last (if gone 0 1))))
              ((symbol-function 'vulpea-ui-schema-dashboard--visit-field)
               (lambda (&rest _) (get-buffer-create "*fix-note*")))
              ((symbol-function 'vulpea-schema-fix-violation)
               (lambda (&rest _) (setq gone t) "2020"))
              ((symbol-function 'save-buffer) #'ignore)
              ((symbol-function 'vulpea-db-update-file) #'ignore))
      (unwind-protect
          (save-window-excursion
            (vulpea-ui-schema-dashboard)
            (with-current-buffer bufname
              ;; Stand on wine's last note, then fix its only issue away.
              (goto-char (car (vui-element-bounds
                               (seq-find (lambda (w) (equal (vui-element-get w :vui-key)
                                                            (list 'wine "target")))
                                         (vui--collect-widgets)))))
              (vulpea-ui-schema-dashboard--fix-violation
               (make-vulpea-note :id "target" :title "N-target"
                                 :path "/tmp/target.org" :level 0 :pos 1)
               (make-vulpea-violation :schema 'wine :field "vintage"
                                      :type 'wrong-type :note-id "target"))
              ;; wine's last note is gone; point moves up to the previous one.
              (should-not (= (point) (point-min)))
              (should (equal (vui-key-at)
                             (list 'wine "beta")))))
        (when (get-buffer bufname) (kill-buffer bufname))
        (when (get-buffer "*fix-note*") (kill-buffer "*fix-note*"))))))

(ert-deftest vulpea-ui-test-schema-dashboard-fix-violation-off-widget ()
  "Fixing still lands on the previous note when point was not on any widget.
Clicking the fix button with the mouse does not move point, so it can sit
on the summary line at the top when the refresh runs.  vui would keep that
non-widget line, dropping point to the top; the dashboard anchors point on
the fixed note first, so vui recovers to the previous note instead."
  (skip-unless (fboundp 'vulpea-schema-fix-violation))
  (let ((vui-render-delay nil) (fill-column 80)
        (bufname vulpea-ui-schema-dashboard-buffer-name)
        (gone nil))
    (cl-letf (((symbol-function 'vulpea-schema-collection-health)
               (lambda (&rest _) (vulpea-ui-test--fix-health 'last (if gone 0 1))))
              ((symbol-function 'vulpea-ui-schema-dashboard--visit-field)
               (lambda (&rest _) (get-buffer-create "*fix-note*")))
              ((symbol-function 'vulpea-schema-fix-violation)
               (lambda (&rest _) (setq gone t) "2020"))
              ((symbol-function 'save-buffer) #'ignore)
              ((symbol-function 'vulpea-db-update-file) #'ignore))
      (unwind-protect
          (save-window-excursion
            (vulpea-ui-schema-dashboard)
            (with-current-buffer bufname
              ;; A mouse click on the fix button does not move point: it sits
              ;; at point-min, off any widget, when the refresh runs.
              (goto-char (point-min))
              (vulpea-ui-schema-dashboard--fix-violation
               (make-vulpea-note :id "target" :title "N-target"
                                 :path "/tmp/target.org" :level 0 :pos 1)
               (make-vulpea-violation :schema 'wine :field "vintage"
                                      :type 'wrong-type :note-id "target"))
              (should-not (= (point) (point-min)))
              (should (equal (vui-key-at)
                             (list 'wine "beta")))))
        (when (get-buffer bufname) (kill-buffer bufname))
        (when (get-buffer "*fix-note*") (kill-buffer "*fix-note*"))))))

;;; Schema - heading-level notes

;; The file-level schema tests above never exercise a heading-level note
;; (every fixture is `:level 0').  These cover the heading paths - the
;; same class of scoping that vulpea#356/#357 fixed in vulpea itself:
;; scope must be the heading's subtree, not the whole file.

(defmacro vulpea-ui-test--with-heading-note (meta &rest body)
  "Visit a file whose FILE-level note is not wine but which holds a wine
HEADING; bind NOTE to that heading (level-1, META) and BUF.

The fixture is shaped like vulpea#356: a `journal' file with a `* Wine
:wine:' heading, a trailing sibling heading so the subtree end differs
from `point-max', and a file-level meta line so a file-scoped bug is
visible.  Registers a `wine' schema requiring `name', constraining
`colour'."
  (declare (indent 1))
  `(let ((vulpea-schema--registry (make-hash-table :test 'eq))
         (file (make-temp-file "vulpea-ui-schema-h-" nil ".org")))
     (unwind-protect
         (progn
           (with-temp-file file
             (insert ":PROPERTIES:\n:ID: file-1\n:END:\n"
                     "#+title: Journal\n#+filetags: :journal:\n\n"
                     "- note :: file level meta\n\n"
                     "* Wine :wine:\n"
                     ":PROPERTIES:\n:ID: w-head\n:END:\n"
                     "- colour :: blue\n\n"
                     "* Other :misc:\ntrailing text\n"))
           (vulpea-schema-define 'wine
             :predicate (lambda (n) (member "wine" (vulpea-note-tags n)))
             :fields '((:key "name" :required t)
                       (:key "colour" :type symbol :one-of (red white))))
           (let* ((buf (find-file-noselect file))
                  (pos (with-current-buffer buf
                         (save-excursion
                           (goto-char (point-min))
                           (re-search-forward "^\\* Wine")
                           (line-beginning-position))))
                  (note (make-vulpea-note :id "w-head" :title "Wine" :path file
                                          :level 1 :pos pos :tags '("wine")
                                          :meta ,meta)))
             (unwind-protect (progn ,@body) (kill-buffer buf))))
       (when (file-exists-p file) (delete-file file)))))

(ert-deftest vulpea-ui-test-schema-note-end-heading ()
  "A heading note's scope ends at its subtree, not `point-max'."
  (vulpea-ui-test--with-heading-note '(("colour" "blue"))
    (with-current-buffer buf
      (let ((end (vulpea-ui--schema-note-end note)))
        (should (> end (vulpea-note-pos note)))
        (should (< end (point-max)))
        (let ((sub (buffer-substring-no-properties (vulpea-note-pos note) end)))
          (should (string-match-p "colour :: blue" sub))
          (should-not (string-match-p "trailing text" sub)))))))

(ert-deftest vulpea-ui-test-schema-meta-position-heading ()
  "Metadata resolves to the heading's own meta, below its heading line."
  (vulpea-ui-test--with-heading-note '(("colour" "blue"))
    (with-current-buffer buf
      (goto-char (vulpea-ui--schema-meta-position note))
      (should (looking-at-p "^- colour ::"))
      (should (> (point) (vulpea-note-pos note))))))

(ert-deftest vulpea-ui-test-schema-violation-position-heading-missing ()
  "A missing field on a heading lands inside its subtree, not the file top."
  (vulpea-ui-test--with-heading-note '(("colour" "blue"))
    (with-current-buffer buf
      (let ((pos (vulpea-ui--schema-violation-position
                  (vulpea-ui-test--wine-violation note "name") note)))
        (should (>= pos (vulpea-note-pos note)))
        (should (< pos (vulpea-ui--schema-note-end note)))
        (goto-char pos)
        (should (looking-at-p "^- colour ::"))))))

(ert-deftest vulpea-ui-test-schema-violation-position-heading-value ()
  "A value violation on a heading points at that heading's field line."
  (vulpea-ui-test--with-heading-note '(("colour" "blue"))
    (with-current-buffer buf
      (goto-char (vulpea-ui--schema-violation-position
                  (vulpea-ui-test--wine-violation note "colour") note))
      (should (looking-at-p "^- colour ::"))
      (should (> (point) (vulpea-note-pos note))))))

(ert-deftest vulpea-ui-test-schema-note-end-stops-before-child ()
  "A heading's section ends at its first child, not at the subtree end.
Metadata under a child heading belongs to the child note, so it must be
out of the parent's scope."
  (let ((vulpea-schema--registry (make-hash-table :test 'eq))
        (file (make-temp-file "vulpea-ui-nested-" nil ".org")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert ":PROPERTIES:\n:ID: file-1\n:END:\n#+title: J\n\n"
                    "* Wine :wine:\n:PROPERTIES:\n:ID: w\n:END:\n"
                    "** Child\n- foo :: bar\n"))
          (vulpea-schema-define 'wine :predicate (lambda (_n) t)
            :fields '((:key "name" :required t)))
          (let* ((buf (find-file-noselect file))
                 (wpos (with-current-buffer buf
                         (save-excursion (goto-char (point-min))
                                         (re-search-forward "^\\* Wine")
                                         (line-beginning-position))))
                 (cpos (with-current-buffer buf
                         (save-excursion (goto-char (point-min))
                                         (re-search-forward "^\\*\\* Child")
                                         (line-beginning-position))))
                 (note (make-vulpea-note :id "w" :title "Wine" :path file
                                         :level 1 :pos wpos :tags '("wine"))))
            (unwind-protect
                (with-current-buffer buf
                  ;; scope ends at the child heading, excluding its meta
                  (should (<= (vulpea-ui--schema-note-end note) cpos))
                  ;; a missing field lands in the parent's own section, at
                  ;; or before the child boundary - never on the child's
                  ;; "- foo :: bar"
                  (let ((pos (vulpea-ui--schema-violation-position
                              (vulpea-ui-test--wine-violation note "name") note)))
                    (should (>= pos (vulpea-note-pos note)))
                    (should (<= pos cpos))
                    (goto-char pos)
                    (should-not (looking-at-p "^- foo"))))
              (kill-buffer buf))))
      (when (file-exists-p file) (delete-file file)))))

(ert-deftest vulpea-ui-test-schema-fix-violation-action-heading-writes ()
  "Fixing a heading note's missing field writes INTO the heading.
The vulpea-ui#356 analog: the field must land below the `* Wine'
heading and above the next heading, never at the top of the file."
  (skip-unless (fboundp 'vulpea-schema-fix-violation))
  (vulpea-ui-test--with-heading-note '(("colour" "blue"))
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Chateau Test"))
              ((symbol-function 'vulpea-db-update-file) #'ignore)
              ((symbol-function 'vulpea-ui-sidebar-refresh) #'ignore))
      (vulpea-ui--schema-fix-violation-action
       note (vulpea-ui-test--wine-violation note "name"))
      (with-current-buffer buf
        (let* ((body (buffer-string))
               (name-at (string-match "^- name :: Chateau Test" body))
               (wine-at (string-match "^\\* Wine" body))
               (other-at (string-match "^\\* Other" body)))
          (should name-at)
          (should (> name-at wine-at))
          (should (< name-at other-at)))))))

(ert-deftest vulpea-ui-test-schema-dashboard-fix-heading-writes ()
  "Fixing a heading note's missing field from the dashboard writes INTO it."
  (skip-unless (fboundp 'vulpea-schema-fix-violation))
  (vulpea-ui-test--with-heading-note '(("colour" "blue"))
    (cl-letf (((symbol-function 'pop-to-buffer) #'ignore)
              ((symbol-function 'read-string) (lambda (&rest _) "Chateau Test"))
              ((symbol-function 'vulpea-db-update-file) #'ignore)
              ((symbol-function 'vulpea-ui-schema-dashboard-refresh) #'ignore))
      (vulpea-ui-schema-dashboard--fix-violation
       note (vulpea-ui-test--wine-violation note "name"))
      (with-current-buffer buf
        (let* ((body (buffer-string))
               (name-at (string-match "^- name :: Chateau Test" body))
               (wine-at (string-match "^\\* Wine" body))
               (other-at (string-match "^\\* Other" body)))
          (should name-at)
          (should (> name-at wine-at))
          (should (< name-at other-at)))))))

(ert-deftest vulpea-ui-test-schema-sidebar-tracks-file-level ()
  "The sidebar anchors on the FILE-level note, even with point on a heading.
`vulpea-ui--get-note-from-buffer' reads the file-level ID regardless of
point, so the whole-file widgets (outline, backlinks, stats) stay
file-scoped.  The schema widget is no longer limited to that one note -
it breaks the whole file down from this note's path (see the per-file
breakdown tests) - but the sidebar's anchor is still the file note."
  (vulpea-ui-test--with-heading-note '(("colour" "blue"))
    (cl-letf (((symbol-function 'vulpea-db-get-by-id)
               (lambda (id) (make-vulpea-note :id id :title id))))
      (with-current-buffer buf
        (goto-char (vulpea-note-pos note))
        (forward-line 2)
        (let ((shown (vulpea-ui--get-note-from-buffer buf)))
          (should (equal (vulpea-note-id shown) "file-1"))
          (should-not (equal (vulpea-note-id shown) "w-head")))))))

;;; Schema - per-file breakdown (file + heading notes)

;; The schema widget reports on every note in the file, not just the one
;; anchoring the sidebar.  These cover the data layer (pure), the render
;; (single vs multi-note), the heading-only-file anchor, and the keyed
;; cursor identity that keeps point put across a fix.

(defmacro vulpea-ui-test--with-wine-schema (&rest body)
  "Run BODY with a fresh registry holding a `wine' schema.
`wine' applies to notes tagged \"wine\", requires `name', constrains
`colour' to red/white."
  (declare (indent 0))
  `(let ((vulpea-schema--registry (make-hash-table :test 'eq)))
     (vulpea-schema-define 'wine
       :predicate (lambda (n) (member "wine" (vulpea-note-tags n)))
       :fields '((:key "name" :required t)
                 (:key "colour" :type symbol :one-of (red white))))
     ,@body))

(defun vulpea-ui-test--wnote (id title pos level &optional tags meta)
  "A note at POS/LEVEL tagged TAGS (default wine) with META, in /tmp/wf.org."
  (make-vulpea-note :id id :title title :path "/tmp/wf.org"
                    :level level :pos pos
                    :tags (or tags '("wine")) :meta meta))

;; --- data layer: vulpea-ui--schema-file-health (pure) -----------------

(ert-deftest vulpea-ui-test-schema-file-health-empty ()
  "No notes yields an empty, zero-count breakdown."
  (let ((h (vulpea-ui--schema-file-health nil)))
    (should-not (plist-get h :entries))
    (should-not (plist-get h :violated))
    (should (= (plist-get h :healthy-count) 0))
    (should (= (plist-get h :issue-count) 0))))

(ert-deftest vulpea-ui-test-schema-file-health-filters-non-schema ()
  "Notes no schema applies to are dropped from the breakdown."
  (vulpea-ui-test--with-wine-schema
    (let* ((wine (vulpea-ui-test--wnote "w" "Wine" 1 0 '("wine") '(("name" "A"))))
           (misc (vulpea-ui-test--wnote "m" "Misc" 40 1 '("misc")))
           (h (vulpea-ui--schema-file-health (list wine misc)))
           (entries (plist-get h :entries)))
      (should (= (length entries) 1))
      (should (equal (vulpea-note-id (plist-get (car entries) :note)) "w")))))

(ert-deftest vulpea-ui-test-schema-file-health-sorts-by-pos ()
  "Entries are ordered by buffer position: file-level note first."
  (vulpea-ui-test--with-wine-schema
    (let* ((h2 (vulpea-ui-test--wnote "h2" "White" 80 1 '("wine") nil))
           (file (vulpea-ui-test--wnote "f" "Cellar" 1 0 '("wine") nil))
           (h1 (vulpea-ui-test--wnote "h1" "Red" 40 1 '("wine") nil))
           ;; Deliberately out of order on input.
           (h (vulpea-ui--schema-file-health (list h2 file h1)))
           (titles (mapcar (lambda (e) (vulpea-note-title (plist-get e :note)))
                           (plist-get h :entries))))
      (should (equal titles '("Cellar" "Red" "White"))))))

(ert-deftest vulpea-ui-test-schema-file-health-counts ()
  "Violated, healthy-count and issue-count reflect the whole file."
  (vulpea-ui-test--with-wine-schema
    (let* ((file (vulpea-ui-test--wnote "f" "Cellar" 1 0 '("wine")
                                        '(("name" "C") ("colour" "red"))))
           (h1 (vulpea-ui-test--wnote "h1" "Red" 40 1 '("wine") nil)) ; miss name
           (h2 (vulpea-ui-test--wnote "h2" "Blue" 80 1 '("wine")
                                      '(("colour" "blue"))))          ; miss name + bad colour
           (h (vulpea-ui--schema-file-health (list file h1 h2))))
      (should (= (length (plist-get h :entries)) 3))
      (should (= (length (plist-get h :violated)) 2))
      (should (= (plist-get h :healthy-count) 1))
      (should (= (plist-get h :issue-count) 3))
      ;; violated stays in document order
      (should (equal (mapcar (lambda (e) (vulpea-note-title (plist-get e :note)))
                             (plist-get h :violated))
                     '("Red" "Blue"))))))

(ert-deftest vulpea-ui-test-schema-file-health-multi-schema-note ()
  "A note matching two schemas reports both, with the union of violations."
  (let ((vulpea-schema--registry (make-hash-table :test 'eq)))
    (vulpea-schema-define 'wine
      :predicate (lambda (n) (member "wine" (vulpea-note-tags n)))
      :fields '((:key "name" :required t)))
    (vulpea-schema-define 'producer
      :predicate (lambda (n) (member "wine" (vulpea-note-tags n)))
      :fields '((:key "region" :required t)))
    (let* ((note (vulpea-ui-test--wnote "w" "Wine" 1 0 '("wine") nil))
           (h (vulpea-ui--schema-file-health (list note)))
           (entry (car (plist-get h :entries)))
           (schemas (plist-get entry :schemas)))
      (should (memq 'wine schemas))
      (should (memq 'producer schemas))
      (should (= (plist-get h :issue-count) 2)))))

;; --- data layer: vulpea-ui--schema-file-notes (DB wrapper) ------------

(ert-deftest vulpea-ui-test-schema-file-notes-query ()
  "The file-notes wrapper passes the path to the DB and returns its rows."
  (let ((seen nil)
        (rows (list (vulpea-ui-test--wnote "a" "A" 1 0))))
    (cl-letf (((symbol-function 'vulpea-db-query-by-file-path)
               (lambda (path &rest _) (setq seen path) rows)))
      (should (eq (vulpea-ui--schema-file-notes "/tmp/wf.org") rows))
      (should (equal seen "/tmp/wf.org"))
      ;; nil path never touches the DB
      (setq seen 'untouched)
      (should-not (vulpea-ui--schema-file-notes nil))
      (should (eq seen 'untouched)))))

;; --- render: mount the widget over a mocked file query ----------------

(vui-defcomponent vulpea-ui-test--schema-harness (note)
  "Mount only the schema-health widget under NOTE's context."
  :render
  (vulpea-ui-note-provider note
    (vui-component 'vulpea-ui-widget-schema-health)))

(defmacro vulpea-ui-test--with-schema-widget (notes anchor &rest body)
  "Mount the schema widget over NOTES (the mocked file-path query) with
ANCHOR as the sidebar note; run BODY in the widget buffer with the mount
INSTANCE bound.  A `wine' schema is registered."
  (declare (indent 2))
  `(vulpea-ui-test--with-wine-schema
     (let ((vui-render-delay nil)
           (bufname "*vulpea-ui schema widget test*"))
       (cl-letf (((symbol-function 'vulpea-db-query-by-file-path)
                  (lambda (&rest _) ,notes)))
         (unwind-protect
             (let ((instance
                    (vui-mount (vui-component 'vulpea-ui-test--schema-harness
                                              :note ,anchor)
                               bufname)))
               (ignore instance)
               (with-current-buffer bufname ,@body))
           (when (get-buffer bufname) (kill-buffer bufname)))))))

(ert-deftest vulpea-ui-test-schema-widget-single-note ()
  "One schema note in the file renders the classic per-note view."
  (let ((note (vulpea-ui-test--wnote "w" "Wine" 1 0 '("wine")
                                     '(("colour" "blue")))))
    (vulpea-ui-test--with-schema-widget (list note) note
      (let ((text (buffer-substring-no-properties (point-min) (point-max))))
        (should (string-match-p "Schema" text))
        (should (string-match-p "wine ·" text))       ; schema-name line
        (should (string-match-p "name" text))          ; the missing field
        (should-not (string-match-p "notes ·" text)))))) ; no multi summary

(ert-deftest vulpea-ui-test-schema-widget-multi-breakdown ()
  "File + violated headings render a per-note breakdown with titles."
  (let ((file (vulpea-ui-test--wnote "f" "Cellar" 1 0 '("wine")
                                     '(("name" "C") ("colour" "red"))))
        (h1 (vulpea-ui-test--wnote "h1" "Red" 40 1 '("wine") nil))
        (h2 (vulpea-ui-test--wnote "h2" "Blue" 80 1 '("wine")
                                   '(("colour" "blue")))))
    (vulpea-ui-test--with-schema-widget (list file h1 h2)
        (vulpea-ui-test--wnote "f" "Cellar" 1 0 '("wine")
                               '(("name" "C") ("colour" "red")))
      (let ((text (buffer-substring-no-properties (point-min) (point-max))))
        (should (string-match-p "2 notes · 3 issues" text))
        (should (string-match-p "Red" text))            ; violated heading title
        (should (string-match-p "Blue" text))           ; violated heading title
        (should (string-match-p "1 note healthy" text)) ; the clean file note
        (should-not (string-match-p "Cellar" text))))))  ; healthy note not expanded

(ert-deftest vulpea-ui-test-schema-widget-all-healthy ()
  "Several notes, all conformant, collapse to a healthy summary."
  (let ((file (vulpea-ui-test--wnote "f" "Cellar" 1 0 '("wine")
                                     '(("name" "C"))))
        (h1 (vulpea-ui-test--wnote "h1" "Red" 40 1 '("wine")
                                   '(("name" "R")))))
    (vulpea-ui-test--with-schema-widget (list file h1)
        (vulpea-ui-test--wnote "f" "Cellar" 1 0 '("wine") '(("name" "C")))
      (let ((text (buffer-substring-no-properties (point-min) (point-max))))
        (should (string-match-p "2 notes · healthy" text))
        (should-not (string-match-p "issue" text))))))

(ert-deftest vulpea-ui-test-schema-widget-hidden-when-no-schema ()
  "A file with no schema-bearing note renders nothing."
  (let ((note (vulpea-ui-test--wnote "m" "Misc" 1 0 '("misc"))))
    (vulpea-ui-test--with-schema-widget (list note) note
      (let ((text (buffer-substring-no-properties (point-min) (point-max))))
        (should-not (string-match-p "Schema" text))))))

(ert-deftest vulpea-ui-test-schema-widget-heading-titles-are-buttons ()
  "Each violated note title is a keyed jump button; violation buttons too."
  (let ((file (vulpea-ui-test--wnote "f" "Cellar" 1 0 '("wine")
                                     '(("name" "C") ("colour" "red"))))
        (h1 (vulpea-ui-test--wnote "h1" "Red" 40 1 '("wine") nil))
        (h2 (vulpea-ui-test--wnote "h2" "Blue" 80 1 '("wine") nil)))
    (vulpea-ui-test--with-schema-widget (list file h1 h2)
        (vulpea-ui-test--wnote "f" "Cellar" 1 0 '("wine")
                               '(("name" "C") ("colour" "red")))
      (let ((keys (mapcar (lambda (w) (vui-element-get w :vui-key))
                          (vui--collect-widgets))))
        ;; per-note title buttons
        (should (member (list 'schema-note "h1") keys))
        (should (member (list 'schema-note "h2") keys))
        ;; field + fix buttons keyed by note-id / field / type / index
        (should (member (list 'field "h1" "name" 'missing-required 0) keys))
        (when (fboundp 'vulpea-schema-fix-violation)
          (should (member (list 'fix "h1" "name" 'missing-required 0) keys)))
        ;; every key unique (what a dropped note-id or index would break)
        (let ((real (delq nil keys)))
          (should (= (length real) (length (seq-uniq real #'equal)))))))))

(ert-deftest vulpea-ui-test-schema-widget-cursor-survives-refresh ()
  "Dropping a note above point keeps point on its own fix button.
Only the note-id in the key keeps point from sliding to a same-labelled
`fix' button on another note when the rows above it disappear."
  (skip-unless (fboundp 'vulpea-schema-fix-violation))
  (vulpea-ui-test--with-wine-schema
    (let* ((vui-render-delay nil)
           (bufname "*vulpea-ui schema widget test*")
           (anchor (vulpea-ui-test--wnote "f" "Cellar" 1 0 '("wine")
                                          '(("name" "C") ("colour" "red"))))
           (h1 (vulpea-ui-test--wnote "h1" "Red" 40 1 '("wine") nil))
           (h2 (vulpea-ui-test--wnote "h2" "Blue" 80 1 '("wine") nil))
           (current (list anchor h1 h2)))
      (cl-letf (((symbol-function 'vulpea-db-query-by-file-path)
                 (lambda (&rest _) current)))
        (unwind-protect
            (let ((instance (vui-mount
                             (vui-component 'vulpea-ui-test--schema-harness
                                            :note anchor)
                             bufname)))
              (with-current-buffer bufname
                (let ((target (list 'fix "h2" "name" 'missing-required 0)))
                  ;; park point on h2's fix button
                  (goto-char (car (vui-element-bounds
                                   (seq-find (lambda (w)
                                               (equal (vui-element-get w :vui-key)
                                                      target))
                                             (vui--collect-widgets)))))
                  ;; h1 vanishes; rows above h2 shrink.  Bump the refresh
                  ;; generation so the widget's memo recomputes.
                  (setq current (list anchor h2))
                  (cl-incf vulpea-ui--refresh-generation)
                  (vui-update instance (list :note anchor))
                  ;; point still on h2's fix button, not h1's old slot
                  (should (equal (vui-key-at) target)))))
          (when (get-buffer bufname) (kill-buffer bufname)))))))

;; --- note resolution: heading-only files ------------------------------

(ert-deftest vulpea-ui-test-get-note-heading-only-file ()
  "A file with no file-level ID anchors on its earliest heading note.
Heading-only files (IDs only on headings) still light up the sidebar."
  (let ((file (make-temp-file "vulpea-ui-honly-" nil ".org")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "#+title: No File ID\n\n"
                    "* First :wine:\n:PROPERTIES:\n:ID: h1\n:END:\n"
                    "* Second :wine:\n:PROPERTIES:\n:ID: h2\n:END:\n"))
          (let ((buf (find-file-noselect file)))
            (unwind-protect
                (cl-letf (((symbol-function 'vulpea-db-query-by-file-path)
                           ;; return out of order to prove the sort
                           (lambda (&rest _)
                             (list (make-vulpea-note :id "h2" :title "Second"
                                                     :path file :level 1 :pos 60)
                                   (make-vulpea-note :id "h1" :title "First"
                                                     :path file :level 1 :pos 20)))))
                  (let ((note (vulpea-ui--get-note-from-buffer buf)))
                    (should note)
                    (should (equal (vulpea-note-id note) "h1")))) ; earliest by pos
              (kill-buffer buf))))
      (when (file-exists-p file) (delete-file file)))))

(ert-deftest vulpea-ui-test-get-note-file-level-unchanged ()
  "A file WITH a file-level ID still resolves the file note, not a heading.
The heading-only fallback must not disturb the common case."
  (let ((file (make-temp-file "vulpea-ui-fid-" nil ".org")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert ":PROPERTIES:\n:ID: file-1\n:END:\n#+title: Has ID\n\n"
                    "* Head :wine:\n:PROPERTIES:\n:ID: h1\n:END:\n"))
          (let ((buf (find-file-noselect file))
                (queried nil))
            (unwind-protect
                (cl-letf (((symbol-function 'vulpea-db-get-by-id)
                           (lambda (id) (make-vulpea-note :id id :title id)))
                          ((symbol-function 'vulpea-db-query-by-file-path)
                           (lambda (&rest _) (setq queried t) nil)))
                  (let ((note (vulpea-ui--get-note-from-buffer buf)))
                    (should (equal (vulpea-note-id note) "file-1"))
                    (should-not queried)))  ; fallback never ran
              (kill-buffer buf))))
      (when (file-exists-p file) (delete-file file)))))

(ert-deftest vulpea-ui-test-get-note-file-id-db-miss ()
  "A file-level ID the DB has not indexed yet resolves to nil, not a heading.
When a file carries a file-level =:ID:= but the DB lookup misses (a fresh
or unsynced note), the resolver must return nil - never fall through to
the heading query and mis-anchor the whole-file widgets on a heading."
  (let ((file (make-temp-file "vulpea-ui-miss-" nil ".org")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert ":PROPERTIES:\n:ID: file-1\n:END:\n#+title: Fresh\n\n"
                    "* Head :wine:\n:PROPERTIES:\n:ID: h1\n:END:\n"))
          (let ((buf (find-file-noselect file))
                (fell-through nil))
            (unwind-protect
                (cl-letf (((symbol-function 'vulpea-db-get-by-id)
                           (lambda (_id) nil)) ; DB has not caught up
                          ((symbol-function 'vulpea-db-query-by-file-path)
                           (lambda (&rest _)
                             (setq fell-through t)
                             (list (make-vulpea-note :id "h1" :title "Head"
                                                     :path file :level 1 :pos 40)))))
                  (should-not (vulpea-ui--get-note-from-buffer buf))
                  (should-not fell-through))
              (kill-buffer buf))))
      (when (file-exists-p file) (delete-file file)))))

(ert-deftest vulpea-ui-test-schema-violation-position-multi-value ()
  "Two disallowed values of one field resolve to their own distinct lines.
Without value-aware search both rows would jump to the first occurrence."
  (let ((vulpea-schema--registry (make-hash-table :test 'eq))
        (file (make-temp-file "vulpea-ui-mv-" nil ".org")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert ":PROPERTIES:\n:ID: file-1\n:END:\n#+title: J\n\n"
                    "* Wine :wine:\n:PROPERTIES:\n:ID: w\n:END:\n"
                    "- name :: X\n- colour :: blue\n- colour :: green\n"))
          (vulpea-schema-define 'wine :predicate (lambda (_n) t)
            :fields '((:key "name" :required t)
                      (:key "colour" :type symbol :one-of (red white))))
          (let* ((buf (find-file-noselect file))
                 (wpos (with-current-buffer buf
                         (save-excursion (goto-char (point-min))
                                         (re-search-forward "^\\* Wine")
                                         (line-beginning-position))))
                 (note (make-vulpea-note :id "w" :title "Wine" :path file
                                         :level 1 :pos wpos :tags '("wine")
                                         :meta '(("name" "X")
                                                 ("colour" "blue" "green"))))
                 (viols (seq-filter
                         (lambda (v) (equal (vulpea-violation-field v) "colour"))
                         (vulpea-schema-validate note 'wine)))
                 (val (lambda (v) (format "%s" (vulpea-violation-value v))))
                 (blue (cl-find "blue" viols :key val :test #'equal))
                 (green (cl-find "green" viols :key val :test #'equal)))
            (unwind-protect
                (with-current-buffer buf
                  (should (= (length viols) 2))
                  (should blue) (should green)
                  (let ((bpos (vulpea-ui--schema-violation-position blue note))
                        (gpos (vulpea-ui--schema-violation-position green note)))
                    (should-not (= bpos gpos))
                    (goto-char bpos) (should (looking-at-p "^- colour :: blue"))
                    (goto-char gpos) (should (looking-at-p "^- colour :: green"))))
              (kill-buffer buf))))
      (when (file-exists-p file) (delete-file file)))))

(ert-deftest vulpea-ui-test-schema-heading-at-point-max ()
  "A heading that ends the file: scope runs to `point-max', positions hold."
  (let ((vulpea-schema--registry (make-hash-table :test 'eq))
        (file (make-temp-file "vulpea-ui-eof-" nil ".org")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert ":PROPERTIES:\n:ID: file-1\n:END:\n#+title: J\n\n"
                    "* Wine :wine:\n:PROPERTIES:\n:ID: w\n:END:\n- colour :: blue\n"))
          (vulpea-schema-define 'wine :predicate (lambda (_n) t)
            :fields '((:key "name" :required t)
                      (:key "colour" :type symbol :one-of (red white))))
          (let* ((buf (find-file-noselect file))
                 (wpos (with-current-buffer buf
                         (save-excursion (goto-char (point-min))
                                         (re-search-forward "^\\* Wine")
                                         (line-beginning-position))))
                 (note (make-vulpea-note :id "w" :title "Wine" :path file
                                         :level 1 :pos wpos :tags '("wine")
                                         :meta '(("colour" "blue")))))
            (unwind-protect
                (with-current-buffer buf
                  (should (= (vulpea-ui--schema-note-end note) (point-max)))
                  (goto-char (vulpea-ui--schema-violation-position
                              (vulpea-ui-test--wine-violation note "colour") note))
                  (should (looking-at-p "^- colour :: blue"))
                  (let ((pos (vulpea-ui--schema-violation-position
                              (vulpea-ui-test--wine-violation note "name") note)))
                    (should (>= pos wpos))
                    (should (<= pos (point-max)))))
              (kill-buffer buf))))
      (when (file-exists-p file) (delete-file file)))))

(ert-deftest vulpea-ui-test-schema-widget-duplicate-titles ()
  "Two headings sharing a title stay distinct: keys are the note id, not title."
  (let ((h1 (vulpea-ui-test--wnote "id-1" "Red Wine" 40 1 '("wine") nil))
        (h2 (vulpea-ui-test--wnote "id-2" "Red Wine" 80 1 '("wine") nil)))
    (vulpea-ui-test--with-schema-widget (list h1 h2)
        (vulpea-ui-test--wnote "id-1" "Red Wine" 40 1 '("wine") nil)
      (let ((keys (mapcar (lambda (w) (vui-element-get w :vui-key))
                          (vui--collect-widgets))))
        (should (member (list 'schema-note "id-1") keys))
        (should (member (list 'schema-note "id-2") keys))
        (let ((real (delq nil keys)))
          (should (= (length real) (length (seq-uniq real #'equal)))))))))

;;; Schema - real database, end to end (the vulpea#356 shape)

;; The tests above mock the file-path query.  These index a real journal
;; file with two wine headings into a real temp DB and drive the whole
;; chain - query, health, render, fix - the way it runs in anger.

(defmacro vulpea-ui-test--with-indexed-wine-file (&rest body)
  "Index a journal file with two wine headings into a real temp DB.
Binds FILE (path), FILE-ID, RED-ID, WHITE-ID.  The file-level note is a
`journal' (matching no schema); `Red Wine' is invalid (missing name, bad
colour); `White Wine' is valid.  A `wine' schema is registered and the
DB is live for BODY, then everything is torn down."
  (declare (indent 0))
  `(let* ((vulpea-schema--registry (make-hash-table :test 'eq))
          (temp-db (make-temp-file "vulpea-ui-idb-" nil ".db"))
          (vulpea-db-location temp-db)
          (vulpea-db--connection nil)
          (file (make-temp-file "vulpea-ui-idb-" nil ".org"))
          (file-id "11111111-1111-1111-1111-111111111111")
          (red-id "22222222-2222-2222-2222-222222222222")
          (white-id "33333333-3333-3333-3333-333333333333"))
     (unwind-protect
         (progn
           (vulpea-schema-define 'wine
             :predicate (lambda (n) (member "wine" (vulpea-note-tags n)))
             :fields '((:key "name" :required t)
                       (:key "colour" :type symbol :one-of (red white))))
           (with-temp-file file
             (insert (format ":PROPERTIES:\n:ID: %s\n:END:\n" file-id)
                     "#+title: Journal\n#+filetags: :journal:\n\n"
                     (format "* Red Wine :wine:\n:PROPERTIES:\n:ID: %s\n:END:\n"
                             red-id)
                     "- colour :: blue\n\n"
                     (format "* White Wine :wine:\n:PROPERTIES:\n:ID: %s\n:END:\n"
                             white-id)
                     "- name :: Chablis\n- colour :: white\n"))
           (vulpea-db)
           (cl-letf (((symbol-function 'lwarn) #'ignore))
             (vulpea-db-update-file file))
           ,@body)
       (when vulpea-db--connection (vulpea-db-close))
       (when (get-file-buffer file) (kill-buffer (get-file-buffer file)))
       (when (file-exists-p temp-db) (delete-file temp-db))
       (when (file-exists-p file) (delete-file file)))))

(ert-deftest vulpea-ui-test-schema-real-db-indexes-headings ()
  "The DB indexes the file-level note and both heading-level notes."
  (vulpea-ui-test--with-indexed-wine-file
    (let ((notes (vulpea-db-query-by-file-path file)))
      (should (= (length notes) 3))
      (should (equal (sort (mapcar #'vulpea-note-level notes) #'<) '(0 1 1))))))

(ert-deftest vulpea-ui-test-schema-real-db-widget-breakdown ()
  "Anchored on the journal note, the widget surfaces the heading issues.
The journal file-level note matches no schema, yet the widget - keyed on
its file, not on that one note - still reports the wine headings.  This
is the vulpea#356 shape driven through the real widget and DB."
  (vulpea-ui-test--with-indexed-wine-file
    (let ((anchor (vulpea-db-get-by-id file-id))
          (vui-render-delay nil)
          (bufname "*vulpea-ui schema widget test*"))
      (should (equal (vulpea-note-tags anchor) '("journal")))
      (unwind-protect
          (progn
            (vui-mount (vui-component 'vulpea-ui-test--schema-harness :note anchor)
                       bufname)
            (with-current-buffer bufname
              (let ((text (buffer-substring-no-properties (point-min) (point-max))))
                (should (string-match-p "1 note · 2 issues" text))
                (should (string-match-p "Red Wine" text))
                (should (string-match-p "1 note healthy" text))
                (should-not (string-match-p "White Wine" text)))))
        (when (get-buffer bufname) (kill-buffer bufname))))))

(ert-deftest vulpea-ui-test-schema-real-db-fix-into-heading ()
  "Fixing from the widget writes the field into the heading's subtree.
Real DB, real fixer: `- name ::' must land between the two headings."
  (skip-unless (fboundp 'vulpea-schema-fix-violation))
  (vulpea-ui-test--with-indexed-wine-file
    (let* ((red (vulpea-db-get-by-id red-id))
           (viol (cl-find "name" (vulpea-schema-validate red 'wine)
                          :key #'vulpea-violation-field :test #'equal)))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Chateau Real"))
                ((symbol-function 'vulpea-ui-sidebar-refresh) #'ignore)
                ((symbol-function 'lwarn) #'ignore))
        (find-file-noselect file)
        (vulpea-ui--schema-fix-violation-action red viol))
      (with-current-buffer (find-file-noselect file)
        (revert-buffer t t)
        (let* ((body (buffer-string))
               (name-at (string-match "^- name :: Chateau Real" body))
               (red-at (string-match "^\\* Red Wine" body))
               (white-at (string-match "^\\* White Wine" body)))
          (should name-at)
          (should (> name-at red-at))
          (should (< name-at white-at)))))))

(ert-deftest vulpea-ui-test-db-updated-refresh-sees-fresh-note ()
  "The refresh triggered by a synchronous update reads post-update data.
The vulpea-ui#62 shape: the save-triggered refresh ran before
`vulpea-db-update-file' and captured the pre-update note, so a change
only showed up on the next manual refresh.  Driven through a real
database: the data-changed hook fires after the write commits, so
the title the refresh reads here is the new one."
  (skip-unless (boundp 'vulpea-db-updated-functions))
  (vulpea-ui-test--with-indexed-wine-file
    (let ((vulpea-db-updated-functions nil)
          (vulpea-ui--db-refresh-pending nil)
          (title-at-refresh nil))
      (cl-letf (((symbol-function 'vulpea-ui--sidebar-visible-p)
                 (lambda (&rest _) t))
                ((symbol-function 'vulpea-ui-sidebar-refresh)
                 (lambda ()
                   (setq title-at-refresh
                         (vulpea-note-title (vulpea-db-get-by-id file-id)))))
                ((symbol-function 'lwarn) #'ignore))
        (add-hook 'vulpea-db-updated-functions #'vulpea-ui--on-db-updated)
        (with-temp-file file
          (insert-file-contents file)
          (goto-char (point-min))
          (search-forward "#+title: Journal")
          (replace-match "#+title: Diary" t t))
        (vulpea-db-update-file file)
        (should (equal title-at-refresh "Diary"))))))

(ert-deftest vulpea-ui-db-updated-refreshes-when-idle ()
  "A database content change triggers a sidebar refresh.
The data-changed hook runs after the write transaction commits, so
the refresh reads the new content - unlike `after-save-hook', which
fires before `vulpea-db-update-file' and read stale data
\(vulpea-ui#62).  Removals (COUNT 0) refresh too: a deleted note must
drop from backlinks and mentions."
  (let ((refreshed 0)
        (vulpea-ui--db-refresh-pending nil))
    (cl-letf (((symbol-function 'vulpea-ui--sidebar-visible-p)
               (lambda (&rest _) t))
              ((symbol-function 'vulpea-ui-sidebar-refresh)
               (lambda () (cl-incf refreshed)))
              ((symbol-function 'vulpea-db-worker-busy-p)
               (lambda () nil)))
      (vulpea-ui--on-db-updated "/tmp/a.org" 3)
      (should (= 1 refreshed))
      ;; a removal changes data as well
      (vulpea-ui--on-db-updated "/tmp/b.org" 0)
      (should (= 2 refreshed)))))

(ert-deftest vulpea-ui-db-updated-coalesces-bulk-syncs ()
  "During a bulk sync, refreshes coalesce to one when the burst drains.
Bulk operations run the data-changed hook once per file; refreshing
per file during a 10k-note rebuild would be a refresh storm.  The
pending flag defers the refresh while the extraction worker is busy,
and the worker's done hook flushes it even when the burst's last
reply changes no data."
  (let ((refreshed 0)
        (busy t)
        (vulpea-ui--db-refresh-pending nil))
    (cl-letf (((symbol-function 'vulpea-ui--sidebar-visible-p)
               (lambda (&rest _) t))
              ((symbol-function 'vulpea-ui-sidebar-refresh)
               (lambda () (cl-incf refreshed)))
              ((symbol-function 'vulpea-db-worker-busy-p)
               (lambda () busy)))
      ;; Burst in progress: changes only mark pending
      (vulpea-ui--on-db-updated "/tmp/a.org" 1)
      (vulpea-ui--on-db-updated "/tmp/b.org" 1)
      (should (= 0 refreshed))
      (should vulpea-ui--db-refresh-pending)
      ;; Last reply of the burst changes no data, so the data-changed
      ;; hook stays silent: the done hook flushes the deferred refresh
      (setq busy nil)
      (vulpea-ui--on-worker-done "/tmp/c.org" 'unchanged nil)
      (should (= 1 refreshed))
      (should-not vulpea-ui--db-refresh-pending))))

(ert-deftest vulpea-ui-db-updated-ignores-when-sidebar-hidden ()
  "No sidebar, no refresh - but the pending flag must not leak."
  (let ((refreshed 0)
        (vulpea-ui--db-refresh-pending nil))
    (cl-letf (((symbol-function 'vulpea-ui--sidebar-visible-p)
               (lambda (&rest _) nil))
              ((symbol-function 'vulpea-ui-sidebar-refresh)
               (lambda () (cl-incf refreshed)))
              ((symbol-function 'vulpea-db-worker-busy-p)
               (lambda () nil)))
      (vulpea-ui--on-db-updated "/tmp/a.org" 1)
      (should (= 0 refreshed))
      (should-not vulpea-ui--db-refresh-pending))))

(ert-deftest vulpea-ui-worker-done-does-not-drive-refresh ()
  "With the data-changed hook available, worker done only flushes.
An applied reply is announced on `vulpea-db-updated-functions' right
before the done hook runs; if the done handler also marked data
dirty, a single worker apply would refresh twice."
  (skip-unless (boundp 'vulpea-db-updated-functions))
  (let ((refreshed 0)
        (vulpea-ui--db-refresh-pending nil))
    (cl-letf (((symbol-function 'vulpea-ui--sidebar-visible-p)
               (lambda (&rest _) t))
              ((symbol-function 'vulpea-ui-sidebar-refresh)
               (lambda () (cl-incf refreshed)))
              ((symbol-function 'vulpea-db-worker-busy-p)
               (lambda () nil)))
      (vulpea-ui--on-worker-done "/tmp/a.org" 'applied 1)
      (should (= 0 refreshed)))))

(ert-deftest vulpea-ui-worker-done-drives-refresh-on-legacy-vulpea ()
  "Without the data-changed hook, worker done drives refreshes.
On a vulpea before `vulpea-db-updated-functions', applied and missing
replies are the only database change signal."
  (vulpea-ui-test--without-db-updated-hook
    (let ((refreshed 0)
          (vulpea-ui--db-refresh-pending nil))
      (cl-letf (((symbol-function 'vulpea-ui--sidebar-visible-p)
                 (lambda (&rest _) t))
                ((symbol-function 'vulpea-ui-sidebar-refresh)
                 (lambda () (cl-incf refreshed)))
                ((symbol-function 'vulpea-db-worker-busy-p)
                 (lambda () nil)))
        (vulpea-ui--on-worker-done "/tmp/a.org" 'applied 3)
        (should (= 1 refreshed))
        ;; unchanged results do not change data: no refresh
        (vulpea-ui--on-worker-done "/tmp/b.org" 'unchanged nil)
        (should (= 1 refreshed))))))

(ert-deftest vulpea-ui-db-updated-hook-registration ()
  "Hook setup registers on the data-changed hook and skips save refresh.
With `vulpea-db-updated-functions' available, the database - not the
save - is the refresh signal, so `after-save-hook' gets no handler."
  (skip-unless (boundp 'vulpea-db-updated-functions))
  (let ((vulpea-db-updated-functions nil)
        (after-save-hook nil)
        (vulpea-ui-auto-refresh t))
    (cl-letf (((symbol-function 'vulpea-ui--start-idle-timer) #'ignore))
      (vulpea-ui--setup-hooks)
      (unwind-protect
          (progn
            (should (memq #'vulpea-ui--on-db-updated
                          vulpea-db-updated-functions))
            (should-not (memq #'vulpea-ui--on-save after-save-hook)))
        (vulpea-ui--teardown-hooks))
      (should-not (memq #'vulpea-ui--on-db-updated
                        vulpea-db-updated-functions)))))

(ert-deftest vulpea-ui-save-refresh-on-legacy-vulpea ()
  "Without the data-changed hook, hook setup falls back to save refresh.
An older vulpea gives no other signal for synchronous updates."
  (vulpea-ui-test--without-db-updated-hook
    (let ((after-save-hook nil)
          (vulpea-ui-auto-refresh t))
      (cl-letf (((symbol-function 'vulpea-ui--start-idle-timer) #'ignore))
        (vulpea-ui--setup-hooks)
        (unwind-protect
            (should (memq #'vulpea-ui--on-save after-save-hook))
          (vulpea-ui--teardown-hooks))
        (should-not (memq #'vulpea-ui--on-save after-save-hook))))))

(ert-deftest vulpea-ui-worker-hook-registration-guarded ()
  "Hook setup registers on the worker hook only when vulpea provides it.
Keeps vulpea-ui compatible with vulpea versions without async
extraction."
  (when (boundp 'vulpea-db-worker-done-functions)
    (let ((vulpea-db-worker-done-functions nil)
          (vulpea-ui-auto-refresh t))
      (cl-letf (((symbol-function 'vulpea-ui--start-idle-timer) #'ignore))
        (vulpea-ui--setup-hooks)
        (unwind-protect
            (should (memq #'vulpea-ui--on-worker-done
                          vulpea-db-worker-done-functions))
          (vulpea-ui--teardown-hooks))
        (should-not (memq #'vulpea-ui--on-worker-done
                          vulpea-db-worker-done-functions))))))

;;; Collection view tests

(cl-defun vulpea-ui-test--collection-note
    (&key (id "n1") (title "Note") (path "/notes/n1.org") (level 0)
          (pos 1) tags meta links created-at modified-at
          todo priority scheduled deadline aliases
          file-title outline-path properties)
  "Create a mock note for collection tests.
ID, TITLE, PATH, LEVEL, POS, TAGS, META, LINKS, CREATED-AT,
MODIFIED-AT, TODO, PRIORITY, SCHEDULED, DEADLINE, ALIASES,
FILE-TITLE, OUTLINE-PATH and PROPERTIES map to the `vulpea-note'
slots."
  (make-vulpea-note
   :id id :title title :primary-title title :path path :level level
   :pos pos :tags tags :meta meta :links links :properties properties
   :created-at created-at :modified-at modified-at
   :todo todo :priority priority :scheduled scheduled
   :deadline deadline :aliases aliases
   :file-title file-title :outline-path outline-path))

(ert-deftest vulpea-ui-collection-test-matches-empty-filter ()
  "An empty filter matches any note."
  (should (vulpea-ui-collection--note-matches-p
           (vulpea-ui-test--collection-note) nil)))

(ert-deftest vulpea-ui-collection-test-matches-tags ()
  "Tags conditions: all, any, none."
  (let ((note (vulpea-ui-test--collection-note :tags '("wine" "france"))))
    (should (vulpea-ui-collection--note-matches-p
             note '(:tags-all ("wine"))))
    (should (vulpea-ui-collection--note-matches-p
             note '(:tags-all ("wine" "france"))))
    (should-not (vulpea-ui-collection--note-matches-p
                 note '(:tags-all ("wine" "italy"))))
    (should (vulpea-ui-collection--note-matches-p
             note '(:tags-any ("beer" "wine"))))
    (should-not (vulpea-ui-collection--note-matches-p
                 note '(:tags-any ("beer"))))
    (should (vulpea-ui-collection--note-matches-p
             note '(:tags-none ("beer"))))
    (should-not (vulpea-ui-collection--note-matches-p
                 note '(:tags-none ("wine"))))))

(ert-deftest vulpea-ui-collection-test-matches-level ()
  "Level condition distinguishes file and heading notes."
  (let ((file-note (vulpea-ui-test--collection-note :level 0))
        (head-note (vulpea-ui-test--collection-note :level 2)))
    (should (vulpea-ui-collection--note-matches-p file-note '(:level 0)))
    (should-not (vulpea-ui-collection--note-matches-p head-note '(:level 0)))
    (should (vulpea-ui-collection--note-matches-p head-note '(:level 2)))))

(ert-deftest vulpea-ui-collection-test-matches-directory ()
  "Directory condition: absolute prefix and relative component."
  (let ((note (vulpea-ui-test--collection-note :path "/notes/wine/a.org")))
    (should (vulpea-ui-collection--note-matches-p
             note '(:directory "/notes/wine")))
    (should-not (vulpea-ui-collection--note-matches-p
                 note '(:directory "/notes/beer")))
    (should (vulpea-ui-collection--note-matches-p
             note '(:directory "wine")))
    (should-not (vulpea-ui-collection--note-matches-p
                 note '(:directory "beer")))))

(ert-deftest vulpea-ui-collection-test-matches-meta ()
  "Meta conditions: value equality and key presence."
  (let ((note (vulpea-ui-test--collection-note
               :meta '(("country" "France") ("grapes" "Syrah" "Viognier")))))
    (should (vulpea-ui-collection--note-matches-p
             note '(:meta (("country" . "France")))))
    (should (vulpea-ui-collection--note-matches-p
             note '(:meta (("grapes" . "Syrah")))))
    (should-not (vulpea-ui-collection--note-matches-p
                 note '(:meta (("country" . "Italy")))))
    (should (vulpea-ui-collection--note-matches-p
             note '(:meta (("country" . t)))))
    (should-not (vulpea-ui-collection--note-matches-p
                 note '(:meta (("region" . t)))))))

(ert-deftest vulpea-ui-collection-test-matches-title-and-predicate ()
  "Title regexp and custom predicate conditions."
  (let ((note (vulpea-ui-test--collection-note :title "Chateauneuf")))
    (should (vulpea-ui-collection--note-matches-p note '(:title "^Chateau")))
    (should-not (vulpea-ui-collection--note-matches-p note '(:title "^Bord")))
    (should (vulpea-ui-collection--note-matches-p
             note (list :predicate (lambda (n)
                                     (string-prefix-p "Ch" (vulpea-note-title n))))))
    (should-not (vulpea-ui-collection--note-matches-p
                 note (list :predicate #'ignore)))))

(ert-deftest vulpea-ui-collection-test-body-matching-fallback ()
  "Content matching works without ripgrep via the Emacs fallback."
  (let ((with-match (make-temp-file "vulpea-body" nil ".org"
                                    "notes about syrah grapes"))
        (without-match (make-temp-file "vulpea-body" nil ".org"
                                       "nothing to see")))
    (unwind-protect
        (cl-letf (((symbol-function 'executable-find) #'ignore))
          (should (equal (vulpea-ui-collection--paths-matching-body
                          (list with-match without-match) "syrah")
                         (list with-match)))
          (let* ((notes (list (vulpea-ui-test--collection-note
                               :id "n1" :path with-match)
                              (vulpea-ui-test--collection-note
                               :id "n2" :path without-match))))
            (should (equal (mapcar #'vulpea-note-id
                                   (vulpea-ui-collection--filter-by-body
                                    notes "syrah"))
                           '("n1")))))
      (delete-file with-match)
      (delete-file without-match))))

(ert-deftest vulpea-ui-collection-test-body-round-trip ()
  "The body: condition round-trips and is removable."
  (let ((filter '(:tags-all ("wine") :body "syrah")))
    (should (equal (vulpea-ui-collection--filter-description filter)
                   "#wine body:syrah"))
    (should (equal (vulpea-ui-collection--parse-query "#wine body:syrah")
                   filter))
    (should (assoc "body:syrah"
                   (vulpea-ui-collection--filter-conditions filter)))
    (should-not (plist-get (vulpea-ui-collection--filter-remove
                            filter :body)
                           :body))))

(ert-deftest vulpea-ui-collection-test-query-applies-body ()
  "The query narrows by content after the in-memory filter."
  (let ((wine (vulpea-ui-test--collection-note :id "w" :tags '("wine"))))
    (cl-letf (((symbol-function 'vulpea-db-query-by-tags-every)
               (lambda (_tags) (list wine)))
              ((symbol-function 'vulpea-ui-collection--filter-by-body)
               (lambda (notes regexp)
                 (should (equal regexp "syrah"))
                 (should (equal notes (list wine)))
                 nil)))
      (should-not (vulpea-ui-collection--query
                   '(:tags-all ("wine") :body "syrah"))))))

(ert-deftest vulpea-ui-collection-test-query-dispatch ()
  "The query uses the cheapest DB entry point, then filters in memory."
  (let ((wine (vulpea-ui-test--collection-note
               :id "w" :tags '("wine" "rated")))
        (beer (vulpea-ui-test--collection-note
               :id "b" :tags '("beer"))))
    (cl-letf (((symbol-function 'vulpea-db-query-by-tags-every)
               (lambda (_tags) (list wine beer))))
      (should (equal (list wine)
                     (vulpea-ui-collection--query
                      '(:tags-all ("wine") :tags-none ("beer"))))))
    (cl-letf (((symbol-function 'vulpea-db-query)
               (lambda (&optional _pred) (list wine beer))))
      (should (equal (list wine beer)
                     (vulpea-ui-collection--query nil))))))

(defmacro vulpea-ui-test--with-wine-and-beer (&rest body)
  "Run BODY with the database holding a wine and a beer note.
The notes are bound to `wine' and `beer'."
  (declare (indent 0))
  `(let ((wine (vulpea-ui-test--collection-note
                :id "w" :tags '("wine") :meta '(("country" "France"))))
         (beer (vulpea-ui-test--collection-note
                :id "b" :tags '("beer"))))
     (cl-letf (((symbol-function 'vulpea-db-query)
                (lambda (&optional _pred) (list wine beer)))
               ((symbol-function 'vulpea-db-query-by-tags-every)
                (lambda (tags)
                  (seq-filter (lambda (note)
                                (seq-every-p
                                 (lambda (tag)
                                   (member tag (vulpea-note-tags note)))
                                 tags))
                              (list wine beer)))))
       ,@body)))

(ert-deftest vulpea-ui-collection-test-notes-saved-view ()
  "A saved view name returns the notes its filter matches."
  (vulpea-ui-test--with-wine-and-beer
    (let ((vulpea-ui-collection-views
           '(("wines" . (:filter (:tags-all ("wine"))
                         :columns (title tags))))))
      (should (equal (vulpea-ui-collection-notes "wines") (list wine))))))

(ert-deftest vulpea-ui-collection-test-notes-query ()
  "A query string is parsed like the prompt's free input."
  (vulpea-ui-test--with-wine-and-beer
    (should (equal (vulpea-ui-collection-notes "-beer country:France")
                   (list wine)))
    (should (equal (vulpea-ui-collection-notes "beer") (list beer)))))

(ert-deftest vulpea-ui-collection-test-notes-everything ()
  "Empty input and nil both return every note."
  (vulpea-ui-test--with-wine-and-beer
    (should (equal (vulpea-ui-collection-notes "") (list wine beer)))
    (should (equal (vulpea-ui-collection-notes nil) (list wine beer)))))

(ert-deftest vulpea-ui-collection-test-notes-plist ()
  "A filter plist is used as is, a view spec through its :filter."
  (vulpea-ui-test--with-wine-and-beer
    (should (equal (vulpea-ui-collection-notes '(:tags-none ("wine")))
                   (list beer)))
    ;; a view spec, as stored in `vulpea-ui-collection-views', must
    ;; not read as an empty filter matching everything
    (should (equal (vulpea-ui-collection-notes
                    '(:filter (:tags-all ("wine")) :sort ("Title")))
                   (list wine)))))

(ert-deftest vulpea-ui-collection-test-adaptive-columns ()
  "Adaptive defaults show only columns the data can fill."
  ;; bare file-level notes: just identity and connectedness
  (should (equal (vulpea-ui-collection--adaptive-columns
                  (list (vulpea-ui-test--collection-note :id "n1")))
                 '(title backlinks)))
  ;; heading notes bring context, tags bring tags, todo brings todo
  (should (equal (vulpea-ui-collection--adaptive-columns
                  (list (vulpea-ui-test--collection-note
                         :id "n1" :level 2 :file-title "File"
                         :tags '("wine") :todo "TODO")))
                 '(title context tags todo backlinks))))

(ert-deftest vulpea-ui-collection-test-adaptive-columns-filter-meta ()
  "Meta keys the filter conditions on become adaptive columns."
  (should (equal (vulpea-ui-collection--adaptive-columns
                  (list (vulpea-ui-test--collection-note
                         :id "n1" :tags '("wine")))
                  '(:meta (("country" . "France")
                           ("rating" . t)
                           ("country" . "Italy"))))
                 '(title (meta "country") (meta "rating") tags backlinks)))
  ;; a filter without meta conditions changes nothing
  (should (equal (vulpea-ui-collection--adaptive-columns
                  (list (vulpea-ui-test--collection-note :id "n1"))
                  '(:tags-all ("wine")))
                 '(title backlinks))))

(ert-deftest vulpea-ui-collection-test-adaptive-refresh-filter-meta ()
  "Refreshing an adaptive view shows the columns its meta filter names."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (setq vulpea-ui-collection--view
          '(:name "test" :filter (:meta (("rating" . t)))))
    (let ((vulpea-ui-collection-default-columns 'adaptive))
      (cl-letf (((symbol-function 'vulpea-ui-collection--query)
                 (lambda (_filter)
                   (list (vulpea-ui-test--collection-note
                          :id "n1" :title "One")))))
        (vulpea-ui-collection-refresh)
        (should (equal (vulpea-ui-collection--view-columns)
                       '(title (meta "rating") backlinks)))))))

(ert-deftest vulpea-ui-collection-test-adaptive-refresh ()
  "A view without :columns derives them from the queried notes."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (setq vulpea-ui-collection--view '(:name "test"))
    (let ((vulpea-ui-collection-default-columns 'adaptive))
      (cl-letf (((symbol-function 'vulpea-ui-collection--query)
                 (lambda (_filter)
                   (list (vulpea-ui-test--collection-note
                          :id "n1" :title "One" :tags '("wine"))))))
        (vulpea-ui-collection-refresh)
        (should (equal (vulpea-ui-collection--view-columns)
                       '(title tags backlinks)))
        (should (equal (car (aref tabulated-list-format 2)) "Tags")))
      ;; the data changes, the columns follow
      (cl-letf (((symbol-function 'vulpea-ui-collection--query)
                 (lambda (_filter)
                   (list (vulpea-ui-test--collection-note
                          :id "n1" :title "One")))))
        (vulpea-ui-collection-refresh)
        (should (equal (vulpea-ui-collection--view-columns)
                       '(title backlinks)))))))

(ert-deftest vulpea-ui-collection-test-static-default-columns ()
  "An explicit default column list is honored as before."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (setq vulpea-ui-collection--view '(:name "test"))
    (let ((vulpea-ui-collection-default-columns '(title modified)))
      (should (equal (vulpea-ui-collection--view-columns)
                     '(title modified))))))

(ert-deftest vulpea-ui-collection-test-ad-hoc-views-sort-by-title ()
  "Ad-hoc and all-notes views come sorted by title."
  (should (equal (plist-get (vulpea-ui-collection--resolve-view "") :sort)
                 '("Title")))
  (should (equal (plist-get (vulpea-ui-collection--resolve-view "wine")
                            :sort)
                 '("Title")))
  ;; saved views keep their own sort
  (let ((vulpea-ui-collection-views
         '(("wines" . (:filter nil :sort ("Modified" . t))))))
    (should (equal (plist-get (vulpea-ui-collection--resolve-view "wines")
                              :sort)
                   '("Modified" . t)))))

(ert-deftest vulpea-ui-collection-test-source ()
  "A :source function provides the candidate pool; the rest filters it."
  (let ((wine (vulpea-ui-test--collection-note
               :id "w" :tags '("wine" "orphan")))
        (beer (vulpea-ui-test--collection-note
               :id "b" :tags '("beer" "orphan"))))
    (cl-letf (((symbol-function 'vulpea-ui-test--orphans)
               (lambda () (list wine beer))))
      (should (equal (vulpea-ui-collection--query
                      '(:source vulpea-ui-test--orphans))
                     (list wine beer)))
      (should (equal (vulpea-ui-collection--query
                      '(:source vulpea-ui-test--orphans
                        :tags-all ("wine")))
                     (list wine)))))
  (let ((filter '(:source ignore :tags-all ("wine"))))
    (should (string-match-p "source"
                            (vulpea-ui-collection--filter-description
                             filter)))
    (should (assoc "source"
                   (vulpea-ui-collection--filter-conditions filter)))
    (should-not (plist-get (vulpea-ui-collection--filter-remove
                            filter :source)
                           :source))))

(ert-deftest vulpea-ui-collection-test-normalize-column ()
  "Column descriptors normalize to plists with name and width."
  (let ((col (vulpea-ui-collection--normalize-column 'title)))
    (should (eq (plist-get col :id) 'title))
    (should (equal (plist-get col :name) "Title"))
    (should (numberp (plist-get col :width))))
  (let ((col (vulpea-ui-collection--normalize-column '(meta "country"))))
    (should (eq (plist-get col :id) 'meta))
    (should (equal (plist-get col :key) "country"))
    (should (equal (plist-get col :name) "country")))
  (let ((col (vulpea-ui-collection--normalize-column
              '(title :name "T" :width 60))))
    (should (equal (plist-get col :name) "T"))
    (should (= (plist-get col :width) 60))))

(ert-deftest vulpea-ui-collection-test-column-value ()
  "Column values render note slots as strings."
  (let ((note (vulpea-ui-test--collection-note
               :title "Note" :tags '("a" "b")
               :meta '(("country" "France" "Italy"))
               :links '((:dest "x" :type "id") (:dest "y" :type "id"))
               :created-at (encode-time 0 0 12 15 3 2025)
               :path "/notes/wine/n1.org")))
    (cl-flet ((value (col &optional ctx)
                (vulpea-ui-collection--column-value
                 note (vulpea-ui-collection--normalize-column col) ctx)))
      (should (equal (value 'title) "Note"))
      (should (equal (value 'tags) "a b"))
      (should (equal (value '(meta "country")) "France, Italy"))
      (should (equal (value '(meta "region")) ""))
      (should (equal (value 'links) "2"))
      (should (equal (value 'created) "2025-03-15"))
      (should (equal (value 'modified) ""))
      (should (equal (value 'file) "n1.org"))
      (let ((counts (make-hash-table :test 'equal)))
        (puthash "n1" 3 counts)
        (should (equal (value 'backlinks (list :backlinks counts)) "3"))
        (should (equal (value 'backlinks (list :backlinks (make-hash-table :test 'equal)))
                       "0"))))))

(ert-deftest vulpea-ui-collection-test-context-and-task-columns ()
  "Context, todo, priority, scheduled, deadline and aliases columns."
  (cl-flet ((value (note col)
              (vulpea-ui-collection--column-value
               note (vulpea-ui-collection--normalize-column col) nil)))
    (let ((heading (vulpea-ui-test--collection-note
                    :id "h1" :title "Tasks" :level 2
                    :file-title "Barberry Garden"
                    :outline-path '("Environment")
                    :todo "TODO" :priority ?A
                    :scheduled "<2026-07-10 Fri>"
                    :deadline "[2026-08-01 Sat]"
                    :aliases '("bg tasks")))
          (file-note (vulpea-ui-test--collection-note :id "f1")))
      (should (equal (value heading 'context) "Barberry Garden > Environment"))
      (should (equal (value file-note 'context) ""))
      (should (equal (value heading 'todo) "TODO"))
      (should (equal (value file-note 'todo) ""))
      (should (equal (value heading 'priority) "A"))
      (should (equal (value heading 'scheduled) "2026-07-10"))
      (should (equal (value heading 'deadline) "2026-08-01"))
      (should (equal (value heading 'aliases) "bg tasks")))))

(ert-deftest vulpea-ui-collection-test-numeric-priority-column ()
  "A numeric priority shows as its number, not as a control character.
Org 9.8 parses a cookie like [#1] to the integer 1."
  (skip-unless (fboundp 'org-priority-to-string))
  (cl-flet ((value (priority)
              (vulpea-ui-collection--column-value
               (vulpea-ui-test--collection-note
                :id "h1" :level 1 :todo "TODO" :priority priority)
               (vulpea-ui-collection--normalize-column 'priority) nil)))
    (should (equal (value 0) "0"))
    (should (equal (value 1) "1"))
    (should (equal (value 10) "10"))
    (should (equal (value ?A) "A"))))

(ert-deftest vulpea-ui-collection-test-invalid-priority-column ()
  "A priority Org does not consider valid still renders as a character."
  (should (equal (vulpea-ui--priority-string ?a) "a"))
  (should (equal (vulpea-ui-collection--column-value
                  (vulpea-ui-test--collection-note
                   :id "h1" :level 1 :todo "TODO" :priority ?a)
                  (vulpea-ui-collection--normalize-column 'priority) nil)
                 "a")))

(ert-deftest vulpea-ui-collection-test-column-faces ()
  "Secondary columns carry muted faces; the title stays plain."
  (cl-flet ((value (note col)
              (vulpea-ui-collection--column-value
               note (vulpea-ui-collection--normalize-column col) nil)))
    (let ((note (vulpea-ui-test--collection-note
                 :tags '("wine") :todo "TODO"
                 :modified-at (encode-time 0 0 12 15 3 2025))))
      (should (eq (get-text-property 0 'face (value note 'tags))
                  'vulpea-ui-collection-tags-face))
      (should (eq (get-text-property 0 'face (value note 'modified))
                  'vulpea-ui-collection-date-face))
      (should (eq (get-text-property 0 'face (value note 'todo))
                  'vulpea-ui-collection-todo-face))
      (should-not (get-text-property 0 'face (value note 'title))))))

(ert-deftest vulpea-ui-collection-test-marked-row-face ()
  "Marking adds the marked face to every cell of the row; unmarking removes it."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (vulpea-ui-collection-mark)
    (goto-char (point-min))
    (let ((title-cell (aref (tabulated-list-get-entry) 1)))
      (should (memq 'vulpea-ui-collection-marked-face
                    (ensure-list (get-text-property 0 'face title-cell)))))
    (vulpea-ui-collection-unmark)
    (goto-char (point-min))
    (let ((title-cell (aref (tabulated-list-get-entry) 1)))
      (should-not (memq 'vulpea-ui-collection-marked-face
                        (ensure-list
                         (get-text-property 0 'face title-cell)))))))

(ert-deftest vulpea-ui-collection-test-cell-help-echo ()
  "Every non-empty cell carries its full value as help-echo."
  (let ((note (vulpea-ui-test--collection-note :tags '("wine" "rated"))))
    (should (equal (get-text-property
                    0 'help-echo
                    (vulpea-ui-collection--column-value
                     note
                     (vulpea-ui-collection--normalize-column 'tags)
                     nil))
                   "wine rated"))))

(ert-deftest vulpea-ui-collection-test-show-row ()
  "SPC shows the full row as column: value lines."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note
             :id "n1" :title "One" :tags '("wine")))
    (vulpea-ui-test--collection-set-columns notes '(title tags))
    (let (shown)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (setq shown (apply #'format fmt args)))))
        (vulpea-ui-collection-show-row))
      (should (string-match-p "Title: One" shown))
      (should (string-match-p "Tags: wine" shown)))))

(ert-deftest vulpea-ui-collection-test-format ()
  "The tabulated-list format has a mark column plus one per descriptor."
  (let ((format (vulpea-ui-collection--format '(title tags))))
    (should (= (length format) 3))
    (should (equal (aref format 0) '("" 1 nil)))
    (should (equal (car (aref format 1)) "Title"))
    (should (equal (car (aref format 2)) "Tags"))))

(ert-deftest vulpea-ui-collection-test-auto-fit-widths ()
  "Widths fit the content, capped at the default; explicit widths win."
  (let ((marked (make-hash-table :test 'equal)))
    (let* ((entries (vulpea-ui-collection--entries
                     (list (vulpea-ui-test--collection-note :title "Short"))
                     '(title) marked nil))
           (format (vulpea-ui-collection--format '(title) entries)))
      (should (< (nth 1 (aref format 1)) 48))
      (should (>= (nth 1 (aref format 1)) (length "Title"))))
    (let* ((entries (vulpea-ui-collection--entries
                     (list (vulpea-ui-test--collection-note
                            :title (make-string 100 ?x)))
                     '(title) marked nil))
           (format (vulpea-ui-collection--format '(title) entries)))
      (should (= (nth 1 (aref format 1)) 48))
      (should (= (nth 1 (aref (vulpea-ui-collection--format
                               '((title :width 60)) entries)
                              1))
                 60)))))

(ert-deftest vulpea-ui-collection-test-user-width-survives-refresh ()
  "A hand-resized column keeps its width across format updates."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (vulpea-ui-collection--update-format '(title))
    (let ((auto (nth 1 (aref tabulated-list-format 1))))
      (setf (nth 1 (aref tabulated-list-format 1)) (+ auto 7))
      (vulpea-ui-collection--update-format '(title))
      (should (= (nth 1 (aref tabulated-list-format 1)) (+ auto 7))))))

(ert-deftest vulpea-ui-collection-test-empty-state ()
  "An empty result shows a hint instead of a blank buffer."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (cl-letf (((symbol-function 'vulpea-ui-collection--query)
               (lambda (_filter) nil)))
      (vulpea-ui-collection-refresh)
      (should (string-match-p "No notes match" (buffer-string))))))

(ert-deftest vulpea-ui-collection-test-entries ()
  "Entries are keyed by note id and reflect the marked set."
  (let* ((n1 (vulpea-ui-test--collection-note :id "n1" :title "One"))
         (n2 (vulpea-ui-test--collection-note :id "n2" :title "Two"))
         (marked (make-hash-table :test 'equal)))
    (puthash "n2" t marked)
    (let ((entries (vulpea-ui-collection--entries
                    (list n1 n2) '(title) marked nil)))
      (should (equal (mapcar #'car entries) '("n1" "n2")))
      (should (equal (aref (cadr (car entries)) 0) " "))
      (should (equal (aref (cadr (cadr entries)) 0) "*"))
      (should (equal (aref (cadr (car entries)) 1) "One")))))

(ert-deftest vulpea-ui-collection-test-parse-query ()
  "The query syntax covers tags, level, directory, title and meta."
  (should (equal (vulpea-ui-collection--parse-query "wine, rated")
                 '(:tags-all ("wine" "rated"))))
  (should (equal (vulpea-ui-collection--parse-query
                  "#wine #red? #white? -#beer level:0 dir:cellar title:^Ch country:France rating:*")
                 '(:tags-all ("wine")
                   :tags-any ("red" "white")
                   :tags-none ("beer")
                   :level 0
                   :directory "cellar"
                   :title "^Ch"
                   :meta (("country" . "France") ("rating" . t)))))
  (should (equal (vulpea-ui-collection--parse-query "-beer")
                 '(:tags-none ("beer")))))

(ert-deftest vulpea-ui-collection-test-query-round-trip ()
  "A filter's description parses back into the same filter."
  (let ((filter '(:tags-all ("wine")
                  :tags-any ("red")
                  :tags-none ("beer")
                  :level 0
                  :directory "cellar"
                  :title "^Ch"
                  :meta (("country" . "France") ("rating" . t)))))
    (should (equal (vulpea-ui-collection--parse-query
                    (vulpea-ui-collection--filter-description filter))
                   filter))))

(ert-deftest vulpea-ui-collection-test-resolve-view-query ()
  "Free input at the prompt is parsed as a query."
  (let ((vulpea-ui-collection-views nil))
    (let ((view (vulpea-ui-collection--resolve-view "wine level:0")))
      (should (equal (plist-get view :filter)
                     '(:tags-all ("wine") :level 0))))))

(ert-deftest vulpea-ui-collection-test-resolve-view ()
  "View resolution prefers saved views, falls back to a tags query."
  (let ((vulpea-ui-collection-views
         '(("wines" . (:filter (:tags-all ("wine"))
                       :columns (title tags))))))
    (let ((view (vulpea-ui-collection--resolve-view "wines")))
      (should (equal (plist-get view :name) "wines"))
      (should (equal (plist-get view :filter) '(:tags-all ("wine")))))
    (let ((view (vulpea-ui-collection--resolve-view "beer, ale")))
      (should (equal (plist-get (plist-get view :filter) :tags-all)
                     '("beer" "ale"))))))

(ert-deftest vulpea-ui-collection-test-resolve-view-empty ()
  "Empty or blank input resolves to a view over all notes."
  (dolist (input '("" "   "))
    (let ((view (vulpea-ui-collection--resolve-view input)))
      (should (equal (plist-get view :name) "all"))
      (should-not (plist-get view :filter)))))

(ert-deftest vulpea-ui-collection-test-filter-description ()
  "The filter summary is short and covers every condition kind."
  (should (equal (vulpea-ui-collection--filter-description nil) ""))
  (should (equal (vulpea-ui-collection--filter-description
                  '(:tags-all ("wine")
                    :tags-any ("red" "white")
                    :tags-none ("beer")
                    :level 0
                    :directory "cellar"
                    :title "^Ch"
                    :meta (("country" . "France") ("rating" . t))))
                 (concat "#wine #red? #white? -#beer level:0 dir:cellar"
                         " title:^Ch country:France rating:*"))))

(defun vulpea-ui-test--collection-set-columns (notes columns)
  "Re-render the current collection test buffer with NOTES and COLUMNS."
  (setq vulpea-ui-collection--view
        (list :name "test" :columns columns))
  (setq tabulated-list-entries
        (vulpea-ui-collection--entries
         notes columns vulpea-ui-collection--marked nil))
  (setq tabulated-list-format
        (vulpea-ui-collection--format columns tabulated-list-entries))
  (tabulated-list-init-header)
  (tabulated-list-print)
  (goto-char (point-min)))

(defmacro vulpea-ui-test--with-collection-buffer (notes &rest body)
  "Run BODY in a collection buffer populated with NOTES, no DB access."
  (declare (indent 1))
  `(with-temp-buffer
     (let ((notes ,notes))
       (vulpea-ui-collection-mode)
       (setq-local vulpea-ui-collection--view '(:name "test" :columns (title)))
       (dolist (n notes)
         (puthash (vulpea-note-id n) n vulpea-ui-collection--note-table))
       (setq tabulated-list-format (vulpea-ui-collection--format '(title)))
       (setq tabulated-list-entries
             (vulpea-ui-collection--entries
              notes '(title) vulpea-ui-collection--marked nil))
       (tabulated-list-init-header)
       (tabulated-list-print)
       (goto-char (point-min))
       ,@body)))

(ert-deftest vulpea-ui-collection-test-mark-unmark ()
  "Marking updates the marked set and the mark cell; unmark-all clears."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One")
            (vulpea-ui-test--collection-note :id "n2" :title "Two"))
    (vulpea-ui-collection-mark)
    (should (gethash "n1" vulpea-ui-collection--marked))
    ;; mark moves to the next line
    (should (equal (tabulated-list-get-id) "n2"))
    (goto-char (point-min))
    (should (equal (aref (tabulated-list-get-entry) 0) "*"))
    (vulpea-ui-collection-unmark)
    (should-not (gethash "n1" vulpea-ui-collection--marked))
    (goto-char (point-min))
    (vulpea-ui-collection-mark)
    (vulpea-ui-collection-unmark-all)
    (should (= 0 (hash-table-count vulpea-ui-collection--marked)))))

(ert-deftest vulpea-ui-collection-test-mark-updates-single-row ()
  "Marking rewrites only the row at point, leaving other lines alone."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One")
            (vulpea-ui-test--collection-note :id "n2" :title "Two"))
    (let ((second-line (save-excursion
                         (goto-char (point-min))
                         (forward-line 1)
                         (buffer-substring (point) (line-end-position)))))
      (vulpea-ui-collection-mark)
      (goto-char (point-min))
      (should (string-prefix-p "*" (buffer-substring
                                    (point) (line-end-position))))
      (forward-line 1)
      (should (equal (buffer-substring (point) (line-end-position))
                     second-line)))))

(ert-deftest vulpea-ui-collection-test-mark-no-full-reprint ()
  "A single mark must not re-print the whole table."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One")
            (vulpea-ui-test--collection-note :id "n2" :title "Two"))
    (cl-letf (((symbol-function 'tabulated-list-print)
               (lambda (&rest _) (error "Full re-print on mark"))))
      (vulpea-ui-collection-mark)
      (goto-char (point-min))
      (vulpea-ui-collection-unmark))
    (goto-char (point-min))
    (should (equal (aref (tabulated-list-get-entry) 0) " "))))

(ert-deftest vulpea-ui-collection-test-toggle-marks ()
  "Inverting marks flips every row."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One")
            (vulpea-ui-test--collection-note :id "n2" :title "Two"))
    (vulpea-ui-collection-mark)
    (vulpea-ui-collection-toggle-marks)
    (should-not (gethash "n1" vulpea-ui-collection--marked))
    (should (gethash "n2" vulpea-ui-collection--marked))))

(ert-deftest vulpea-ui-collection-test-mark-region ()
  "With an active region, m marks every row the region touches."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One")
            (vulpea-ui-test--collection-note :id "n2" :title "Two")
            (vulpea-ui-test--collection-note :id "n3" :title "Three"))
    (let ((transient-mark-mode t))
      (goto-char (point-min))
      (push-mark (point) t t)
      (forward-line 2)
      (vulpea-ui-collection-mark))
    (should (gethash "n1" vulpea-ui-collection--marked))
    (should (gethash "n2" vulpea-ui-collection--marked))
    (should-not (gethash "n3" vulpea-ui-collection--marked))))

(ert-deftest vulpea-ui-collection-test-mark-regexp-and-tag ()
  "Regexp marking matches titles; tag marking matches tags."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note
             :id "n1" :title "Wine note" :tags '("wine"))
            (vulpea-ui-test--collection-note
             :id "n2" :title "Beer note" :tags '("beer")))
    (vulpea-ui-collection-mark-regexp "^Wine")
    (should (gethash "n1" vulpea-ui-collection--marked))
    (should-not (gethash "n2" vulpea-ui-collection--marked))
    (vulpea-ui-collection-unmark-all)
    (vulpea-ui-collection-mark-by-tag "beer")
    (should (gethash "n2" vulpea-ui-collection--marked))
    (should-not (gethash "n1" vulpea-ui-collection--marked))))

(ert-deftest vulpea-ui-collection-test-notes-for-action ()
  "Actions target marked notes, falling back to the note at point."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One")
            (vulpea-ui-test--collection-note :id "n2" :title "Two"))
    (should (equal (mapcar #'vulpea-note-id
                           (vulpea-ui-collection--notes-for-action))
                   '("n1")))
    (vulpea-ui-collection-mark)
    (vulpea-ui-collection-mark)
    (should (equal (sort (mapcar #'vulpea-note-id
                                 (vulpea-ui-collection--notes-for-action))
                         #'string<)
                   '("n1" "n2")))))

(ert-deftest vulpea-ui-collection-test-add-tag-action ()
  "Adding a tag batches over the selection and refreshes."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One")
            (vulpea-ui-test--collection-note :id "n2" :title "Two"))
    (vulpea-ui-collection-mark)
    (vulpea-ui-collection-mark)
    (let (batched)
      (cl-letf (((symbol-function 'vulpea-tags-batch-add)
                 (lambda (notes tag) (setq batched (cons tag notes))))
                ((symbol-function 'vulpea-ui-collection-refresh) #'ignore)
                ((symbol-function 'yes-or-no-p) (lambda (_) t))
                ((symbol-function 'vulpea-ui-collection--read-tag)
                 (lambda (_prompt) "rated")))
        (vulpea-ui-collection-add-tag)
        (should (equal (car batched) "rated"))
        (should (= (length (cdr batched)) 2))))))

(ert-deftest vulpea-ui-collection-test-bulk-edit-aborts ()
  "A declined confirmation leaves the notes untouched.
Edits on more than one note ask first, listing the affected notes;
single-note edits apply without asking."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One")
            (vulpea-ui-test--collection-note :id "n2" :title "Two"))
    (vulpea-ui-collection-mark)
    (vulpea-ui-collection-mark)
    (let (batched prompt)
      (cl-letf (((symbol-function 'vulpea-tags-batch-add)
                 (lambda (notes tag) (setq batched (cons tag notes))))
                ((symbol-function 'vulpea-ui-collection-refresh) #'ignore)
                ((symbol-function 'yes-or-no-p)
                 (lambda (question) (setq prompt question) nil))
                ((symbol-function 'vulpea-ui-collection--read-tag)
                 (lambda (_prompt) "rated")))
        (vulpea-ui-collection-add-tag)
        (should-not batched)
        (should (string-match-p "2 note" prompt))
        (should (string-match-p "One" prompt))))))

(ert-deftest vulpea-ui-collection-test-delete-action ()
  "Delete removes files of file-level notes after confirmation."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note
             :id "n1" :title "One" :path "/notes/one.org" :level 0)
            (vulpea-ui-test--collection-note
             :id "n2" :title "Two" :path "/notes/two.org" :level 2))
    (vulpea-ui-collection-mark)
    (vulpea-ui-collection-mark)
    (let (deleted)
      (cl-letf (((symbol-function 'delete-file)
                 (lambda (path &optional _trash) (push path deleted)))
                ((symbol-function 'yes-or-no-p) (lambda (_) t))
                ((symbol-function 'vulpea-ui-collection-refresh) #'ignore)
                ((symbol-function 'vulpea-db-sync--handle-removed-file) #'ignore))
        (vulpea-ui-collection-delete)
        ;; only the file-level note is deleted; heading notes are skipped
        (should (equal deleted '("/notes/one.org")))))))

(ert-deftest vulpea-ui-collection-test-delete-aborts ()
  "Delete does nothing when the user does not confirm."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note
             :id "n1" :title "One" :path "/notes/one.org"))
    (let (deleted)
      (cl-letf (((symbol-function 'delete-file)
                 (lambda (path &optional _trash) (push path deleted)))
                ((symbol-function 'yes-or-no-p) (lambda (_) nil)))
        (vulpea-ui-collection-delete)
        (should-not deleted)))))

(ert-deftest vulpea-ui-collection-test-set-meta-action ()
  "Setting meta batches key and value over the selection."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (let (batched)
      (cl-letf (((symbol-function 'vulpea-meta-batch-set)
                 (lambda (notes key value) (setq batched (list notes key value))))
                ((symbol-function 'vulpea-ui-collection-refresh) #'ignore)
                ((symbol-function 'vulpea-ui-collection--read-meta-key)
                 (lambda (_prompt) "country"))
                ((symbol-function 'read-string)
                 (lambda (&rest _) "France")))
        (vulpea-ui-collection-set-meta)
        (should (equal (nth 1 batched) "country"))
        (should (equal (nth 2 batched) "France"))
        (should (= (length (nth 0 batched)) 1))))))

(ert-deftest vulpea-ui-collection-test-column-at-point ()
  "The column under point resolves to its view descriptor."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note
             :id "n1" :title "One" :meta '(("country" "France"))))
    (setq vulpea-ui-collection--view
          '(:name "test" :columns (title (meta "country"))))
    (setq tabulated-list-entries
          (vulpea-ui-collection--entries
           notes '(title (meta "country"))
           vulpea-ui-collection--marked nil))
    (setq tabulated-list-format
          (vulpea-ui-collection--format '(title (meta "country"))
                                        tabulated-list-entries))
    (tabulated-list-init-header)
    (tabulated-list-print)
    (goto-char (point-min))
    (search-forward "One")
    (goto-char (match-beginning 0))
    (should (eq (plist-get (vulpea-ui-collection--column-at-point) :id)
                'title))
    (search-forward "France")
    (goto-char (match-beginning 0))
    (let ((col (vulpea-ui-collection--column-at-point)))
      (should (eq (plist-get col :id) 'meta))
      (should (equal (plist-get col :key) "country")))))

(ert-deftest vulpea-ui-collection-test-quick-edit-meta ()
  "e on a meta column edits that key, prefilled from the note at point."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note
             :id "n1" :title "One" :meta '(("country" "France"))))
    (setq vulpea-ui-collection--view
          '(:name "test" :columns (title (meta "country"))))
    (setq tabulated-list-entries
          (vulpea-ui-collection--entries
           notes '(title (meta "country"))
           vulpea-ui-collection--marked nil))
    (setq tabulated-list-format
          (vulpea-ui-collection--format '(title (meta "country"))
                                        tabulated-list-entries))
    (tabulated-list-init-header)
    (tabulated-list-print)
    (goto-char (point-min))
    (search-forward "France")
    (goto-char (match-beginning 0))
    (let (batched initial)
      (cl-letf (((symbol-function 'vulpea-meta-batch-set)
                 (lambda (notes key value)
                   (setq batched (list notes key value))))
                ((symbol-function 'vulpea-ui-collection-refresh) #'ignore)
                ((symbol-function 'read-string)
                 (lambda (_prompt &optional init &rest _)
                   (setq initial init)
                   "Italy")))
        (vulpea-ui-collection-quick-edit)
        (should (equal initial "France"))
        (should (equal (nth 1 batched) "country"))
        (should (equal (nth 2 batched) "Italy"))))))

(ert-deftest vulpea-ui-collection-test-quick-edit-tags ()
  "e on the tags column rewrites the tags of the note at point."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note
             :id "n1" :title "One" :tags '("wine")))
    (setq vulpea-ui-collection--view
          '(:name "test" :columns (title tags)))
    (setq tabulated-list-entries
          (vulpea-ui-collection--entries
           notes '(title tags) vulpea-ui-collection--marked nil))
    (setq tabulated-list-format
          (vulpea-ui-collection--format '(title tags)
                                        tabulated-list-entries))
    (tabulated-list-init-header)
    (tabulated-list-print)
    (goto-char (point-min))
    (search-forward "wine")
    (goto-char (match-beginning 0))
    (let (set-args)
      (cl-letf (((symbol-function 'vulpea-tags-set)
                 (lambda (note &rest tags) (setq set-args (cons note tags))))
                ((symbol-function 'vulpea-ui-collection-refresh) #'ignore)
                ((symbol-function 'completing-read-multiple)
                 (lambda (&rest _) '("wine" "rated"))))
        (vulpea-ui-collection-quick-edit)
        (should (equal (cdr set-args) '("wine" "rated")))))))

(ert-deftest vulpea-ui-collection-test-undo-add-tag ()
  "Undo removes the added tag only from notes that gained it."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note
             :id "n1" :title "One" :tags '("rated"))
            (vulpea-ui-test--collection-note :id "n2" :title "Two"))
    (vulpea-ui-collection-mark)
    (vulpea-ui-collection-mark)
    (let (removed)
      (cl-letf (((symbol-function 'vulpea-tags-batch-add) #'ignore)
                ((symbol-function 'vulpea-tags-batch-remove)
                 (lambda (notes tag) (setq removed (cons tag notes))))
                ((symbol-function 'vulpea-ui-collection-refresh) #'ignore)
                ((symbol-function 'yes-or-no-p) (lambda (_) t))
                ((symbol-function 'vulpea-ui-collection--read-tag)
                 (lambda (_prompt) "rated")))
        (vulpea-ui-collection-add-tag)
        (vulpea-ui-collection-undo)
        ;; n1 already carried the tag, so only n2 is reverted
        (should (equal (car removed) "rated"))
        (should (equal (mapcar #'vulpea-note-id (cdr removed)) '("n2")))
        ;; one level only
        (should-error (vulpea-ui-collection-undo) :type 'user-error)))))

(ert-deftest vulpea-ui-collection-test-undo-set-meta ()
  "Undo restores the previous meta value, removing keys that were absent."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note
             :id "n1" :title "One" :meta '(("country" "France")))
            (vulpea-ui-test--collection-note :id "n2" :title "Two"))
    (vulpea-ui-collection-mark)
    (vulpea-ui-collection-mark)
    (let (restored removed)
      (cl-letf (((symbol-function 'vulpea-meta-batch-set) #'ignore)
                ((symbol-function 'vulpea-meta-set)
                 (lambda (note key value)
                   (push (list (vulpea-note-id note) key value) restored)))
                ((symbol-function 'vulpea-meta-remove)
                 (lambda (note key)
                   (push (list (vulpea-note-id note) key) removed)))
                ((symbol-function 'vulpea-ui-collection-refresh) #'ignore)
                ((symbol-function 'yes-or-no-p) (lambda (_) t))
                ((symbol-function 'vulpea-ui-collection--read-meta-key)
                 (lambda (_prompt) "country"))
                ((symbol-function 'read-string) (lambda (&rest _) "Italy")))
        (vulpea-ui-collection-set-meta)
        (vulpea-ui-collection-undo)
        (should (equal restored '(("n1" "country" "France"))))
        (should (equal removed '(("n2" "country"))))))))

(ert-deftest vulpea-ui-collection-test-matches-todo ()
  "The :todo condition matches the note's state."
  (let ((note (vulpea-ui-test--collection-note :todo "TODO")))
    (should (vulpea-ui-collection--note-matches-p note '(:todo "TODO")))
    (should-not (vulpea-ui-collection--note-matches-p
                 note '(:todo "DONE")))
    (should-not (vulpea-ui-collection--note-matches-p
                 (vulpea-ui-test--collection-note) '(:todo "TODO")))))

(ert-deftest vulpea-ui-collection-test-todo-round-trip ()
  "The :todo condition survives description, parsing and removal."
  (let ((filter '(:tags-all ("task") :todo "TODO")))
    (should (equal (vulpea-ui-collection--filter-description filter)
                   "#task todo:TODO"))
    (should (equal (vulpea-ui-collection--parse-query "#task todo:TODO")
                   filter))
    (should (assoc "todo:TODO"
                   (vulpea-ui-collection--filter-conditions filter)))
    (should-not (plist-get (vulpea-ui-collection--filter-remove
                            filter :todo)
                           :todo))))

(ert-deftest vulpea-ui-collection-test-narrow-at-point ()
  "= adds a condition from the cell at point."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note
             :id "n1" :title "One" :tags '("wine")
             :meta '(("country" "France")) :todo "TODO"))
    (vulpea-ui-test--collection-set-columns
     notes '(title tags (meta "country") todo))
    (cl-letf (((symbol-function 'vulpea-ui-collection-refresh) #'ignore))
      (search-forward "wine")
      (goto-char (match-beginning 0))
      (vulpea-ui-collection-narrow-at-point)
      (should (equal (plist-get (vulpea-ui-collection--current-filter)
                                :tags-all)
                     '("wine")))
      (goto-char (point-min))
      (search-forward "France")
      (goto-char (match-beginning 0))
      (vulpea-ui-collection-narrow-at-point)
      (should (equal (plist-get (vulpea-ui-collection--current-filter)
                                :meta)
                     '(("country" . "France"))))
      (goto-char (point-min))
      (search-forward "TODO")
      (goto-char (match-beginning 0))
      (vulpea-ui-collection-narrow-at-point)
      (should (equal (plist-get (vulpea-ui-collection--current-filter)
                                :todo)
                     "TODO")))))

(ert-deftest vulpea-ui-collection-test-set-todo ()
  "Setting a state hits heading notes, skips file notes, and undoes."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note
             :id "h1" :title "Task" :level 2 :todo "TODO")
            (vulpea-ui-test--collection-note
             :id "f1" :title "File" :level 0))
    (vulpea-ui-collection-mark)
    (vulpea-ui-collection-mark)
    (let (applied)
      (cl-letf (((symbol-function 'vulpea-ui-collection--note-set-todo)
                 (lambda (note state)
                   (push (cons (vulpea-note-id note) state) applied)
                   t))
                ((symbol-function 'vulpea-ui-collection-refresh) #'ignore)
                ((symbol-function 'yes-or-no-p) (lambda (_) t))
                ((symbol-function 'completing-read)
                 (lambda (&rest _) "DONE")))
        (vulpea-ui-collection-set-todo)
        (should (equal applied '(("h1" . "DONE"))))
        (setq applied nil)
        (vulpea-ui-collection-undo)
        (should (equal applied '(("h1" . "TODO"))))))))

(ert-deftest vulpea-ui-collection-test-todo-sorter ()
  "The todo column sorts in org keyword order, empty cells last."
  (let ((org-todo-keywords '((sequence "TODO" "WAIT" "|" "DONE")))
        (sorter (vulpea-ui-collection--todo-sorter 1)))
    (cl-flet ((entry (state) (list "id" (vector " " state))))
      (should (funcall sorter (entry "TODO") (entry "DONE")))
      (should-not (funcall sorter (entry "DONE") (entry "TODO")))
      (should (funcall sorter (entry "WAIT") (entry "DONE")))
      (should (funcall sorter (entry "DONE") (entry ""))))))

(ert-deftest vulpea-ui-collection-test-todo-sort-buffer ()
  "The collection buffer sorts its todo column by `org-todo-keywords'.
Todo-type states come first in keyword order, then done states, then
empty cells, even though the buffer is not an org buffer."
  (let ((org-todo-keywords '((sequence "TODO" "NEXT" "|" "DONE")
                             (sequence "WAIT(w)" "|" "CANCELLED(c)")))
        (notes (seq-map-indexed
                (lambda (state idx)
                  (vulpea-ui-test--collection-note
                   :id state :title (format "Note %d" idx) :level 1
                   :todo (unless (string-empty-p state) state)))
                '("DONE" "" "CANCELLED" "WAIT" "NEXT" "TODO")))
        (buf nil))
    (cl-letf (((symbol-function 'vulpea-ui-collection--query)
               (lambda (_filter) notes)))
      (unwind-protect
          (save-window-excursion
            (setq buf (vulpea-ui-collection-open
                       '(:name "todo-sort-test" :columns (title todo)
                         :sort ("Todo" . nil))))
            (with-current-buffer buf
              (let (ids)
                (goto-char (point-min))
                (while (not (eobp))
                  (when-let* ((id (tabulated-list-get-id)))
                    (push id ids))
                  (forward-line 1))
                (should (equal (nreverse ids)
                               '("TODO" "NEXT" "WAIT"
                                 "DONE" "CANCELLED" ""))))))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest vulpea-ui-collection-test-todo-sorter-org-buffer ()
  "In an org buffer the todo sorter uses that buffer's keywords.
This is where the dynamic block runs, so a #+TODO line wins over
`org-todo-keywords'."
  (let ((org-todo-keywords '((sequence "TODO" "|" "DONE"))))
    (with-temp-buffer
      (insert "#+TODO: LATER SOON | GONE\n")
      (org-mode)
      (let ((sorter (vulpea-ui-collection--todo-sorter 1)))
        (cl-flet ((entry (state) (list "id" (vector " " state))))
          (should (funcall sorter (entry "SOON") (entry "GONE")))
          (should (funcall sorter (entry "LATER") (entry "SOON")))
          (should-not (funcall sorter (entry "SOON") (entry "LATER"))))))))

(ert-deftest vulpea-ui-collection-test-set-todo-completion ()
  "Setting a todo state completes over `org-todo-keywords'.
The collection buffer is not an org buffer, so the candidates cannot
come from its buffer-local keyword variables."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note
             :id "h1" :title "Heading" :level 1 :todo "TODO"))
    (let ((org-todo-keywords '((sequence "TODO(t)" "|" "DONE(d)")))
          candidates)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _)
                   (setq candidates collection)
                   ""))
                ((symbol-function 'vulpea-ui-collection--confirm)
                 #'ignore))
        (vulpea-ui-collection-set-todo)
        (should (equal candidates '("TODO" "DONE")))))))

(ert-deftest vulpea-ui-collection-test-dired ()
  "The dired hand-off lists the selection's files, deduplicated."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note
             :id "n1" :title "One" :path "/notes/a.org")
            (vulpea-ui-test--collection-note
             :id "n2" :title "Heading" :path "/notes/a.org" :level 2)
            (vulpea-ui-test--collection-note
             :id "n3" :title "Two" :path "/notes/b.org"))
    (let (dired-arg)
      (cl-letf (((symbol-function 'dired)
                 (lambda (arg &rest _) (setq dired-arg arg)))
                ((symbol-function 'dired-toggle-marks) #'ignore))
        ;; nothing marked: the whole view, one entry per file
        (vulpea-ui-collection-dired)
        (should (equal (cdr dired-arg) '("/notes/a.org" "/notes/b.org")))
        ;; marked subset wins
        (goto-char (point-min))
        (vulpea-ui-collection-mark)
        (vulpea-ui-collection-dired)
        (should (equal (cdr dired-arg) '("/notes/a.org")))))))

(ert-deftest vulpea-ui-collection-test-copy-links ()
  "Copying links puts an org list of the selection on the kill ring."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One")
            (vulpea-ui-test--collection-note :id "n2" :title "Two"))
    ;; nothing marked: the whole view
    (vulpea-ui-collection-copy-links)
    (let ((copied (current-kill 0)))
      (should (string-match-p "\\[\\[id:n1\\]\\[One\\]\\]" copied))
      (should (string-match-p "\\[\\[id:n2\\]\\[Two\\]\\]" copied)))
    ;; marked subset wins
    (goto-char (point-min))
    (vulpea-ui-collection-mark)
    (vulpea-ui-collection-copy-links)
    (let ((copied (current-kill 0)))
      (should (string-match-p "id:n1" copied))
      (should-not (string-match-p "id:n2" copied)))))

(ert-deftest vulpea-ui-collection-test-export ()
  "Export produces an org buffer listing the selection as links."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (setq vulpea-ui-collection--view '(:name "test view" :columns (title)))
    (unwind-protect
        (progn
          (vulpea-ui-collection-export)
          (should (derived-mode-p 'org-mode))
          (should (string-match-p "\\[\\[id:n1\\]\\[One\\]\\]"
                                  (buffer-string))))
      (when (derived-mode-p 'org-mode)
        (kill-buffer)))))

(ert-deftest vulpea-ui-collection-test-apply-action ()
  "The custom action calls the chosen function with the selection."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (let (captured)
      (cl-letf (((symbol-function 'vulpea-ui-collection-refresh) #'ignore)
                ((symbol-function 'vulpea-ui-collection--read-function)
                 (lambda (_prompt) (lambda (notes) (setq captured notes)))))
        (vulpea-ui-collection-apply)
        (should (= (length captured) 1))))))

(ert-deftest vulpea-ui-collection-test-preview ()
  "Preview displays the note's buffer without selecting its window."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note
             :id "n1" :title "One" :path "/notes/one.org" :pos 5))
    (let (displayed (table-buffer (current-buffer)))
      (cl-letf (((symbol-function 'find-file-noselect)
                 (lambda (path &rest _)
                   (setq displayed path)
                   (generate-new-buffer " *stub-note*")))
                ((symbol-function 'display-buffer)
                 (lambda (buffer &rest _) (get-buffer-window buffer t))))
        (unwind-protect
            (progn
              (vulpea-ui-collection-preview)
              (should (equal displayed "/notes/one.org"))
              (should (eq (current-buffer) table-buffer)))
          (when-let* ((buf (get-buffer " *stub-note*")))
            (kill-buffer buf)))))))

(ert-deftest vulpea-ui-collection-test-marks-survive-sort ()
  "Marks live in entry vectors, so re-printing keeps them."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "B")
            (vulpea-ui-test--collection-note :id "n2" :title "A"))
    (vulpea-ui-collection-mark)
    (setq tabulated-list-sort-key '("Title" . nil))
    (tabulated-list-print)
    (goto-char (point-min))
    ;; sorted by title: "A" (n2) first, unmarked; "B" (n1) second, marked
    (should (equal (tabulated-list-get-id) "n2"))
    (should (equal (aref (tabulated-list-get-entry) 0) " "))
    (forward-line 1)
    (should (equal (tabulated-list-get-id) "n1"))
    (should (equal (aref (tabulated-list-get-entry) 0) "*"))))

(ert-deftest vulpea-ui-collection-test-filter-helpers ()
  "Filter helpers return updated copies without mutating the original."
  (let ((filter '(:tags-all ("wine"))))
    (let ((updated (vulpea-ui-collection--filter-put filter :level 0)))
      (should (= (plist-get updated :level) 0))
      (should-not (plist-get filter :level)))
    (let ((updated (vulpea-ui-collection--filter-add-to
                    filter :tags-all "rated")))
      (should (equal (plist-get updated :tags-all) '("wine" "rated")))
      (should (equal (plist-get filter :tags-all) '("wine"))))
    (should (equal (plist-get (vulpea-ui-collection--filter-add-to
                               nil :tags-none "beer")
                              :tags-none)
                   '("beer")))))

(ert-deftest vulpea-ui-collection-test-filter-commands ()
  "Filter commands update the view's filter and re-query."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (let ((refreshed 0))
      (cl-letf (((symbol-function 'vulpea-ui-collection-refresh)
                 (lambda () (cl-incf refreshed)))
                ((symbol-function 'vulpea-ui-collection--read-tag)
                 (lambda (_prompt) "wine")))
        (vulpea-ui-collection-filter-by-tag)
        (vulpea-ui-collection-filter-exclude-tag)
        (should (equal (plist-get
                        (plist-get vulpea-ui-collection--view :filter)
                        :tags-all)
                       '("wine")))
        (should (equal (plist-get
                        (plist-get vulpea-ui-collection--view :filter)
                        :tags-none)
                       '("wine")))
        (should (= refreshed 2))
        (vulpea-ui-collection-filter-clear)
        (should-not (plist-get vulpea-ui-collection--view :filter))
        (should (= refreshed 3))))))

(ert-deftest vulpea-ui-collection-test-filter-remove ()
  "Single conditions are removed from list, meta and scalar keys."
  (let ((filter '(:tags-all ("wine" "rated")
                  :level 0
                  :meta (("country" . "France") ("rating" . t)))))
    (should (equal (plist-get (vulpea-ui-collection--filter-remove
                               filter :tags-all "wine")
                              :tags-all)
                   '("rated")))
    (should-not (plist-get (vulpea-ui-collection--filter-remove
                            filter :level)
                           :level))
    (should (equal (plist-get (vulpea-ui-collection--filter-remove
                               filter :meta '("country" . "France"))
                              :meta)
                   '(("rating" . t))))
    ;; the original is untouched
    (should (equal (plist-get filter :tags-all) '("wine" "rated")))))

(ert-deftest vulpea-ui-collection-test-filter-remove-command ()
  "The command completes over active conditions and removes the pick."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (setq vulpea-ui-collection--view
          '(:name "test" :columns (title)
            :filter (:tags-all ("wine" "rated") :level 0)))
    (cl-letf (((symbol-function 'vulpea-ui-collection-refresh) #'ignore)
              ((symbol-function 'completing-read)
               (lambda (_prompt collection &rest _)
                 (should (member "#wine" collection))
                 (should (member "level:0" collection))
                 "#wine")))
      (vulpea-ui-collection-filter-remove-condition)
      (should (equal (plist-get
                      (plist-get vulpea-ui-collection--view :filter)
                      :tags-all)
                     '("rated"))))))

(ert-deftest vulpea-ui-collection-test-filter-by-level-and-title ()
  "Level and title filter commands parse their input."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (cl-letf (((symbol-function 'vulpea-ui-collection-refresh) #'ignore))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "0")))
        (vulpea-ui-collection-filter-by-level)
        (should (= (plist-get
                    (plist-get vulpea-ui-collection--view :filter)
                    :level)
                   0)))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "any")))
        (vulpea-ui-collection-filter-by-level)
        (should-not (plist-get
                     (plist-get vulpea-ui-collection--view :filter)
                     :level)))
      (cl-letf (((symbol-function 'read-string)
                 (lambda (&rest _) "^Ch")))
        (vulpea-ui-collection-filter-by-title)
        (should (equal (plist-get
                        (plist-get vulpea-ui-collection--view :filter)
                        :title)
                       "^Ch"))))))

(ert-deftest vulpea-ui-collection-test-available-columns ()
  "Available columns include the built-ins and meta keys in the view."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note
             :id "n1" :title "One" :meta '(("country" "France"))))
    (let ((available (vulpea-ui-collection--available-columns)))
      (should (assoc "tags" available))
      (should (equal (cdr (assoc "meta:country" available))
                     '(meta "country"))))))

(ert-deftest vulpea-ui-collection-test-add-remove-column ()
  "Adding and removing columns updates the view and the format."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note
             :id "n1" :title "One" :meta '(("country" "France"))))
    (cl-letf (((symbol-function 'vulpea-ui-collection-refresh) #'ignore))
      (vulpea-ui-collection-add-column '(meta "country"))
      (should (equal (plist-get vulpea-ui-collection--view :columns)
                     '(title (meta "country"))))
      (should (= (length tabulated-list-format) 3))
      (setq tabulated-list-sort-key '("Title" . nil))
      (vulpea-ui-collection-remove-column "Title")
      (should (equal (plist-get vulpea-ui-collection--view :columns)
                     '((meta "country"))))
      ;; the sort key pointed at the removed column
      (should-not tabulated-list-sort-key))))

(ert-deftest vulpea-ui-collection-test-aggregates ()
  "Numeric meta columns are averaged; non-numeric ones are skipped."
  (let ((notes (list (vulpea-ui-test--collection-note
                      :id "n1" :meta '(("rating" "8") ("country" "France")))
                     (vulpea-ui-test--collection-note
                      :id "n2" :meta '(("rating" "9.5") ("country" "Italy")))
                     (vulpea-ui-test--collection-note :id "n3"))))
    (should (equal (vulpea-ui-collection--aggregates
                    notes '(title (meta "rating") (meta "country")))
                   "rating avg 8.8"))
    (should-not (vulpea-ui-collection--aggregates
                 notes '(title (meta "country"))))
    (should-not (vulpea-ui-collection--aggregates notes '(title tags)))))

(ert-deftest vulpea-ui-collection-test-mode-line-shows-aggregates ()
  "The mode line carries the cached aggregate summary."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (setq vulpea-ui-collection--aggregates "rating avg 8.8")
    (should (string-match-p "rating avg 8.8"
                            (vulpea-ui-collection--mode-line-info)))))

(ert-deftest vulpea-ui-collection-test-live-title-quit-restores ()
  "Quitting the live title narrow restores the previous filter."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (setq vulpea-ui-collection--view
          '(:name "test" :columns (title)
            :filter (:tags-all ("wine") :title "^A")))
    (cl-letf (((symbol-function 'vulpea-ui-collection-refresh) #'ignore)
              ((symbol-function 'read-string)
               (lambda (&rest _) (signal 'quit nil))))
      (vulpea-ui-collection-filter-by-title)
      (let ((filter (plist-get vulpea-ui-collection--view :filter)))
        (should (equal (plist-get filter :title) "^A"))
        (should (equal (plist-get filter :tags-all) '("wine")))))))

(defmacro vulpea-ui-test--typing-title (input &rest body)
  "Mock `read-string' to type INPUT, run BODY, then return INPUT.
The minibuffer setup hook runs in a scratch buffer standing in for the
minibuffer, so change hooks see the typing as they would live.  BODY
runs in the collection buffer, between the typing and RET."
  (declare (indent 1))
  `(let ((collection (current-buffer)))
     (cl-letf (((symbol-function 'read-string)
                (lambda (&rest _)
                  (with-temp-buffer
                    (run-hooks 'minibuffer-setup-hook)
                    (dolist (char (string-to-list ,input))
                      (insert char))
                    (with-current-buffer collection ,@body))
                  ,input)))
       (vulpea-ui-collection-filter-by-title))))

(ert-deftest vulpea-ui-collection-test-title-filter-on-ret-only ()
  "With no live delay, the title filter applies once, on RET."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (let ((vulpea-ui-collection-live-filter-delay nil)
          (refreshes 0))
      (cl-letf (((symbol-function 'vulpea-ui-collection-refresh)
                 (lambda () (cl-incf refreshes))))
        (vulpea-ui-test--typing-title "^Ch"
          (should (= refreshes 0))
          (should-not vulpea-ui-collection--live-filter-timer))
        (should (= refreshes 1))
        (should (equal (plist-get
                        (plist-get vulpea-ui-collection--view :filter)
                        :title)
                       "^Ch"))))))

(ert-deftest vulpea-ui-collection-test-title-filter-debounced ()
  "Live typing arms one timer; the view updates when it fires."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (let ((vulpea-ui-collection-live-filter-delay 0.3)
          (refreshes 0))
      (cl-letf (((symbol-function 'vulpea-ui-collection-refresh)
                 (lambda () (cl-incf refreshes))))
        (vulpea-ui-test--typing-title "^Ch"
          ;; three keystrokes, no refresh yet, a single pending timer
          (should (= refreshes 0))
          (let ((timer vulpea-ui-collection--live-filter-timer))
            (should (memq timer timer-idle-list))
            (timer-event-handler timer))
          (should (= refreshes 1))
          (should (equal (plist-get
                          (plist-get vulpea-ui-collection--view :filter)
                          :title)
                         "^Ch")))
        ;; RET on input the view already shows does not query again
        (should (= refreshes 1))
        (should-not vulpea-ui-collection--live-filter-timer)))))

(ert-deftest vulpea-ui-collection-test-title-filter-quit-cancels-timer ()
  "Quitting drops a pending update and restores the previous filter."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (setq vulpea-ui-collection--view
          '(:name "test" :columns (title) :filter (:title "^A")))
    (let ((vulpea-ui-collection-live-filter-delay 0.3)
          (refreshes 0)
          timer)
      (cl-letf (((symbol-function 'vulpea-ui-collection-refresh)
                 (lambda () (cl-incf refreshes)))
                ((symbol-function 'read-string)
                 (lambda (&rest _)
                   (with-temp-buffer
                     (run-hooks 'minibuffer-setup-hook)
                     (insert "^B"))
                   (setq timer vulpea-ui-collection--live-filter-timer)
                   (signal 'quit nil))))
        (vulpea-ui-collection-filter-by-title)
        (should timer)
        (should-not (memq timer timer-idle-list))
        (should-not vulpea-ui-collection--live-filter-timer)
        ;; nothing was applied, so nothing to restore
        (should (= refreshes 0))
        (should (equal (plist-get
                        (plist-get vulpea-ui-collection--view :filter)
                        :title)
                       "^A"))))))

(ert-deftest vulpea-ui-collection-test-title-filter-quit-after-update ()
  "Quitting after a live update re-applies the previous filter."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (setq vulpea-ui-collection--view
          '(:name "test" :columns (title) :filter (:title "^A")))
    (let ((vulpea-ui-collection-live-filter-delay 0.3)
          (collection (current-buffer))
          (titles nil))
      (cl-letf (((symbol-function 'vulpea-ui-collection-refresh)
                 (lambda ()
                   (push (plist-get
                          (plist-get vulpea-ui-collection--view :filter)
                          :title)
                         titles)))
                ((symbol-function 'read-string)
                 (lambda (&rest _)
                   (with-temp-buffer
                     (run-hooks 'minibuffer-setup-hook)
                     (insert "^B")
                     (timer-event-handler
                      (buffer-local-value
                       'vulpea-ui-collection--live-filter-timer collection)))
                   (signal 'quit nil))))
        (vulpea-ui-collection-filter-by-title)
        (should (equal (reverse titles) '("^B" "^A")))
        (should (equal (plist-get
                        (plist-get vulpea-ui-collection--view :filter)
                        :title)
                       "^A"))))))

(ert-deftest vulpea-ui-collection-test-mode-line-total ()
  "The mode line shows the total only when the filter bites."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One")
            (vulpea-ui-test--collection-note :id "n2" :title "Two"))
    (setq vulpea-ui-collection--total 10)
    (should (string-match-p ":2/10" (vulpea-ui-collection--mode-line-info)))
    (setq vulpea-ui-collection--total 2)
    (should (string-match-p ":2\\'" (vulpea-ui-collection--mode-line-info)))
    (setq vulpea-ui-collection--total nil)
    (should (string-match-p ":2\\'" (vulpea-ui-collection--mode-line-info)))))

(ert-deftest vulpea-ui-collection-test-mode-line-info ()
  "The mode line shows note count, marked count and the filter."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One")
            (vulpea-ui-test--collection-note :id "n2" :title "Two"))
    (setq vulpea-ui-collection--view
          '(:name "test" :columns (title) :filter (:tags-all ("wine"))))
    (let ((info (vulpea-ui-collection--mode-line-info)))
      (should (string-match-p "2" info))
      (should-not (string-match-p "marked" info))
      (should (string-match-p "#wine" info)))
    (vulpea-ui-collection-mark)
    (should (string-match-p "1 marked"
                            (vulpea-ui-collection--mode-line-info)))))

(ert-deftest vulpea-ui-collection-test-menu ()
  "The menu is a transient prefix reachable on ?."
  (should (fboundp 'vulpea-ui-collection-menu))
  (should (eq (lookup-key vulpea-ui-collection-mode-map (kbd "?"))
              #'vulpea-ui-collection-menu)))

(ert-deftest vulpea-ui-collection-test-menu-description ()
  "The menu headline names the view and describes the filter."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (should (string-match-p "none (all notes)"
                            (vulpea-ui-collection--menu-description)))
    (setq vulpea-ui-collection--view
          '(:name "wines" :columns (title) :filter (:tags-all ("wine"))))
    (let ((description (vulpea-ui-collection--menu-description)))
      (should (string-match-p "wines" description))
      (should (string-match-p "#wine" description)))))

(ert-deftest vulpea-ui-collection-test-grouping ()
  "Rows group by a column's value, with counts; none ungroups."
  (skip-unless (boundp 'tabulated-list-groups))
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note
             :id "n1" :title "One" :tags '("wine"))
            (vulpea-ui-test--collection-note
             :id "n2" :title "Two" :tags '("beer"))
            (vulpea-ui-test--collection-note :id "n3" :title "Three"))
    (setq vulpea-ui-collection--view
          '(:name "test" :columns (title tags)))
    (cl-letf (((symbol-function 'vulpea-ui-collection--query)
               (lambda (_filter) notes)))
      (vulpea-ui-collection-group-by "Tags")
      (should (equal (mapcar #'car tabulated-list-groups)
                     '("(none) (1)" "beer (1)" "wine (1)")))
      (should (string-match-p "beer (1)" (buffer-string)))
      ;; marks still work on grouped rows
      (goto-char (point-min))
      (forward-line 1)
      (when (tabulated-list-get-id)
        (vulpea-ui-collection-mark)
        (should (= 1 (hash-table-count vulpea-ui-collection--marked))))
      (vulpea-ui-collection-group-by "none")
      (should-not tabulated-list-groups))))

(ert-deftest vulpea-ui-collection-test-stale-refresh ()
  "Hidden collection buffers go stale on DB changes and refresh on display."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (let ((refreshed 0)
          (vulpea-ui-collection--db-refresh-pending nil))
      (cl-letf (((symbol-function 'vulpea-ui-collection-refresh)
                 (lambda () (cl-incf refreshed)))
                ((symbol-function 'vulpea-db-worker-busy-p) #'ignore))
        ;; the temp buffer is not displayed: no refresh, marked stale
        (vulpea-ui-collection--on-db-updated "/tmp/a.org" 1)
        (should (= refreshed 0))
        (should vulpea-ui-collection--stale)
        ;; displaying it flushes the pending refresh
        (vulpea-ui-collection--on-displayed nil)
        (should (= refreshed 1))
        (should-not vulpea-ui-collection--stale)
        ;; a second display does nothing
        (vulpea-ui-collection--on-displayed nil)
        (should (= refreshed 1))))))

(ert-deftest vulpea-ui-collection-test-worker-done-does-not-drive-refresh ()
  "With the data-changed hook available, worker done only flushes.
Mirrors the sidebar split: data changes are announced on
`vulpea-db-updated-functions', the done hook is a lifecycle signal."
  (skip-unless (boundp 'vulpea-db-updated-functions))
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (let ((vulpea-ui-collection--db-refresh-pending nil))
      (cl-letf (((symbol-function 'vulpea-db-worker-busy-p) #'ignore))
        (vulpea-ui-collection--on-worker-done "/tmp/a.org" 'applied 1)
        (should-not vulpea-ui-collection--stale)))))

(ert-deftest vulpea-ui-collection-test-worker-done-legacy-vulpea ()
  "Without the data-changed hook, worker done drives collection refreshes."
  (vulpea-ui-test--without-db-updated-hook
    (vulpea-ui-test--with-collection-buffer
        (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
      (let ((vulpea-ui-collection--db-refresh-pending nil))
        (cl-letf (((symbol-function 'vulpea-db-worker-busy-p) #'ignore))
          (vulpea-ui-collection--on-worker-done "/tmp/a.org" 'applied 1)
          (should vulpea-ui-collection--stale))))))

(ert-deftest vulpea-ui-collection-test-save-captures-user-widths ()
  "Saving a view pins hand-resized widths, auto widths stay fluid."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (setq vulpea-ui-collection--view
          '(:name "test" :columns (title tags)))
    (setq tabulated-list-entries
          (vulpea-ui-collection--entries
           notes '(title tags) vulpea-ui-collection--marked nil))
    (vulpea-ui-collection--update-format '(title tags))
    (should (equal (vulpea-ui-collection--columns-with-current-widths)
                   '(title tags)))
    (let ((auto (nth 1 (aref tabulated-list-format 1))))
      (setf (nth 1 (aref tabulated-list-format 1)) (+ auto 7))
      (should (equal (vulpea-ui-collection--columns-with-current-widths)
                     (list (list 'title :width (+ auto 7)) 'tags))))))

(ert-deftest vulpea-ui-collection-test-rename-and-delete-view ()
  "Saved views can be renamed and deleted."
  (let ((vulpea-ui-collection-views
         (list (cons "wines" '(:filter (:tags-all ("wine")))))))
    (cl-letf (((symbol-function 'vulpea-ui-collection--persist-views)
               #'ignore))
      (vulpea-ui-collection-rename-view "wines" "cellar")
      (should-not (assoc "wines" vulpea-ui-collection-views))
      (should (equal (plist-get (cdr (assoc "cellar"
                                            vulpea-ui-collection-views))
                                :filter)
                     '(:tags-all ("wine"))))
      (vulpea-ui-collection-delete-view "cellar")
      (should-not vulpea-ui-collection-views))))

(ert-deftest vulpea-ui-collection-test-sidebar-widget ()
  "The collections widget shows only when saved views exist."
  (let ((note (vulpea-ui-test--make-mock-note)))
    (let ((vulpea-ui-collection-views nil))
      (should-not (memq 'vulpea-ui-widget-collections
                        (vulpea-ui-test--widget-components note))))
    (let ((vulpea-ui-collection-views '(("wines" . (:filter nil)))))
      (should (memq 'vulpea-ui-widget-collections
                    (vulpea-ui-test--widget-components note))))))

(ert-deftest vulpea-ui-collection-test-bookmark ()
  "Bookmarks capture the view (minus the predicate) and restore it."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (setq vulpea-ui-collection--view
          (list :name "wines" :columns '(title)
                :filter (list :tags-all '("wine") :predicate #'ignore)))
    (let ((record (vulpea-ui-collection--bookmark-record)))
      (should (string-match-p "wines" (car record)))
      (let ((view (alist-get 'view (cdr record))))
        (should (equal (plist-get (plist-get view :filter) :tags-all)
                       '("wine")))
        (should-not (plist-get (plist-get view :filter) :predicate)))
      (let (opened)
        (cl-letf (((symbol-function 'vulpea-ui-collection-open)
                   (lambda (view) (setq opened view))))
          (vulpea-ui-collection-bookmark-handler record)
          (should (equal (plist-get opened :name) "wines")))))))

(ert-deftest vulpea-ui-collection-test-org-link-follow ()
  "The vulpea-collection link type follows into the live view."
  (should (eq (org-link-get-parameter "vulpea-collection" :follow)
              #'vulpea-ui-collection-link-open))
  (let (opened)
    (cl-letf (((symbol-function 'vulpea-ui-collection)
               (lambda (view) (setq opened view))))
      (vulpea-ui-collection-link-open "wine level:0")
      (should (equal opened "wine level:0")))))

(ert-deftest vulpea-ui-collection-test-org-link-store ()
  "Storing a link in a collection buffer captures the view as a query."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note :id "n1" :title "One"))
    (setq vulpea-ui-collection--view
          '(:name "ad hoc" :columns (title) :filter (:tags-all ("wine"))))
    (let ((vulpea-ui-collection-views nil)
          props)
      (cl-letf (((symbol-function 'org-link-store-props)
                 (lambda (&rest args) (setq props args))))
        (should (vulpea-ui-collection-link-store))
        (should (equal (plist-get props :link) "vulpea-collection:#wine"))))
    ;; a saved view stores its name instead
    (let ((vulpea-ui-collection-views '(("ad hoc" . (:filter nil))))
          props)
      (cl-letf (((symbol-function 'org-link-store-props)
                 (lambda (&rest args) (setq props args))))
        (vulpea-ui-collection-link-store)
        (should (equal (plist-get props :link)
                       "vulpea-collection:ad hoc"))))))

(ert-deftest vulpea-ui-collection-test-dblock ()
  "The dynamic block renders a query as an org table with linked titles."
  (cl-letf (((symbol-function 'vulpea-ui-collection--query)
             (lambda (filter)
               (should (equal (plist-get filter :tags-all) '("wine")))
               (list (vulpea-ui-test--collection-note
                      :id "n1" :title "One" :tags '("wine" "red"))))))
    (with-temp-buffer
      (org-mode)
      (insert "#+BEGIN: vulpea-collection :query \"wine\" :columns (title tags)\n"
              "#+END:\n")
      (goto-char (point-min))
      (org-dblock-update)
      (let ((content (buffer-string)))
        (should (string-match-p "| Title" content))
        (should (string-match-p "\\[\\[id:n1\\]\\[One\\]\\]" content))
        (should (string-match-p "wine red" content))))))

(defun vulpea-ui-test--dblock-rows (params notes &optional preamble)
  "Render a vulpea-collection dblock with PARAMS over NOTES.
PREAMBLE, when given, is inserted above the block before `org-mode'
starts, so in-buffer settings like #+TODO take effect.  Return the
table's body rows as lists of trimmed cell strings."
  (cl-letf (((symbol-function 'vulpea-ui-collection--query)
             (lambda (_filter) notes)))
    (with-temp-buffer
      (insert (or preamble ""))
      (org-mode)
      (let ((start (point)))
        (insert "#+BEGIN: vulpea-collection " params "\n#+END:\n")
        (goto-char start))
      (org-dblock-update)
      (let (rows)
        (dolist (line (split-string (buffer-string) "\n"))
          (when (string-match-p "^|[^-]" line)
            (push (mapcar #'string-trim
                          (split-string (string-trim line "|" "|") "|"))
                  rows)))
        ;; drop the header row
        (cdr (nreverse rows))))))

(ert-deftest vulpea-ui-collection-test-dblock-sorts-by-view ()
  "The dynamic block follows the view's :sort, reversed by a t cdr."
  (let ((notes (list (vulpea-ui-test--collection-note
                      :id "b" :title "Beta" :meta '(("rank" "2")))
                     (vulpea-ui-test--collection-note
                      :id "a" :title "Alpha" :meta '(("rank" "3")))
                     (vulpea-ui-test--collection-note
                      :id "c" :title "Gamma" :meta '(("rank" "1"))))))
    (let ((vulpea-ui-collection-views
           '(("ranked" :columns ((meta "rank") title)
              :sort ("rank")))))
      (should (equal (mapcar #'car (vulpea-ui-test--dblock-rows
                                    ":view \"ranked\"" notes))
                     '("1" "2" "3"))))
    (let ((vulpea-ui-collection-views
           '(("ranked" :columns ((meta "rank") title)
              :sort ("rank" . t)))))
      (should (equal (mapcar #'car (vulpea-ui-test--dblock-rows
                                    ":view \"ranked\"" notes))
                     '("3" "2" "1"))))))

(ert-deftest vulpea-ui-collection-test-dblock-sorts-like-buffer ()
  "Counts sort as numbers and todo states in org order, as in the buffer."
  (let ((vulpea-ui-collection-views
         '(("links" :columns (links title) :sort ("Links")))))
    (should (equal (mapcar #'car
                           (vulpea-ui-test--dblock-rows
                            ":view \"links\""
                            (list (vulpea-ui-test--collection-note
                                   :id "a" :links (make-list 10 '(:dest "x")))
                                  (vulpea-ui-test--collection-note
                                   :id "b" :links (make-list 9 '(:dest "x"))))))
                   '("9" "10"))))
  (let ((org-todo-keywords '((sequence "TODO" "|" "DONE")))
        (vulpea-ui-collection-views
         '(("tasks" :columns (todo title) :sort ("Todo")))))
    (should (equal (mapcar #'car
                           (vulpea-ui-test--dblock-rows
                            ":view \"tasks\""
                            (list (vulpea-ui-test--collection-note
                                   :id "a" :todo "DONE")
                                  (vulpea-ui-test--collection-note
                                   :id "b" :todo "TODO"))))
                   '("TODO" "DONE")))
    ;; the block's own buffer decides the keywords, #+TODO included
    (should (equal (mapcar #'car
                           (vulpea-ui-test--dblock-rows
                            ":view \"tasks\""
                            (list (vulpea-ui-test--collection-note
                                   :id "a" :todo "GONE")
                                  (vulpea-ui-test--collection-note
                                   :id "b" :todo "LATER"))
                            "#+TODO: LATER | GONE\n"))
                   '("LATER" "GONE")))))

(ert-deftest vulpea-ui-collection-test-dblock-sorts-titles-by-text ()
  "Titles sort by their text, not by the id inside the link.
Queries, and blocks without a view or query, sort by title like the
collection buffer does."
  (let ((notes (list (vulpea-ui-test--collection-note :id "1" :title "Zed")
                     (vulpea-ui-test--collection-note :id "2" :title "Ann"))))
    (should (equal (mapcar #'car (vulpea-ui-test--dblock-rows
                                  ":query \"\" :columns (title)" notes))
                   '("[[id:2][Ann]]" "[[id:1][Zed]]")))
    (should (equal (mapcar #'car (vulpea-ui-test--dblock-rows
                                  ":columns (title)" notes))
                   '("[[id:2][Ann]]" "[[id:1][Zed]]")))))

(ert-deftest vulpea-ui-collection-test-dblock-sorts-by-hidden-column ()
  "A sort column that is not in the table still orders the rows.
It is not printed, and it sorts the way it does when shown."
  (cl-flet ((rows (params notes)
              (mapcar (lambda (row) (mapcar #'substring-no-properties row))
                      (vulpea-ui-test--dblock-rows params notes))))
    ;; built-in columns, times by their full timestamp
    (let ((notes (list (vulpea-ui-test--collection-note
                        :id "b" :title "B" :modified-at "2026-01-02 10:00:00")
                       (vulpea-ui-test--collection-note
                        :id "c" :title "C" :modified-at "2026-01-02 12:00:00")
                       (vulpea-ui-test--collection-note
                        :id "a" :title "A" :modified-at "2026-01-01 23:00:00"))))
      (should (equal (rows ":columns (title) :sort (\"Modified\" . t)" notes)
                     '(("[[id:c][C]]") ("[[id:b][B]]") ("[[id:a][A]]")))))
    ;; backlink counts are fetched for the sort alone
    (let ((notes (list (vulpea-ui-test--collection-note :id "b" :title "B")
                       (vulpea-ui-test--collection-note :id "a" :title "A")))
          (counts (make-hash-table :test 'equal)))
      (puthash "a" 9 counts)
      (puthash "b" 10 counts)
      (cl-letf (((symbol-function 'vulpea-db-query-backlink-counts)
                 (lambda (&rest _) counts)))
        (should (equal (rows ":columns (title) :sort \"Backlinks\"" notes)
                       '(("[[id:a][A]]") ("[[id:b][B]]"))))))
    ;; meta and property fields go by their key
    (let ((notes (list (vulpea-ui-test--collection-note
                        :id "b" :title "B" :meta '(("rank" "2"))
                        :properties '(("CODE" . "x")))
                       (vulpea-ui-test--collection-note
                        :id "c" :title "C" :meta '(("rank" "3"))
                        :properties '(("CODE" . "z")))
                       (vulpea-ui-test--collection-note
                        :id "a" :title "A" :meta '(("rank" "1"))
                        :properties '(("CODE" . "y"))))))
      (should (equal (rows ":columns (title) :sort (\"rank\" . t)" notes)
                     '(("[[id:c][C]]") ("[[id:b][B]]") ("[[id:a][A]]"))))
      (should (equal (rows ":columns (title) :sort \"CODE\"" notes)
                     '(("[[id:b][B]]") ("[[id:a][A]]") ("[[id:c][C]]"))))
      ;; the view's own columns stay sortable when the block hides them
      (let ((vulpea-ui-collection-views
             `(("v" :columns (title (fn "Last" ,(lambda (note)
                                                  (if (equal (vulpea-note-id note) "b")
                                                      "2" "1"))))
                :sort ("Last" . t)))))
        (should (equal (car (rows ":view \"v\" :columns (title)" notes))
                       '("[[id:b][B]]")))))))

(ert-deftest vulpea-ui-collection-test-dblock-sort-param ()
  "A :sort parameter overrides the view's; a bare name sorts ascending.
A name that is no column and no field of the notes is an error."
  (let ((notes (list (vulpea-ui-test--collection-note
                      :id "b" :title "Beta" :tags '("y"))
                     (vulpea-ui-test--collection-note
                      :id "a" :title "Alpha" :tags '("z"))
                     (vulpea-ui-test--collection-note
                      :id "c" :title "Gamma" :tags '("x"))))
        (vulpea-ui-collection-views
         '(("v" :columns (title tags) :sort ("Title")))))
    (should (equal (mapcar #'cadr (vulpea-ui-test--dblock-rows
                                   ":view \"v\" :sort \"Tags\"" notes))
                   '("x" "y" "z")))
    (should (equal (mapcar #'cadr (vulpea-ui-test--dblock-rows
                                   ":view \"v\" :sort (\"Title\" . t)" notes))
                   '("x" "y" "z")))
    ;; an unquoted name reads as a symbol
    (should (equal (mapcar #'cadr (vulpea-ui-test--dblock-rows
                                   ":view \"v\" :sort Tags" notes))
                   '("x" "y" "z")))
    (should-error (vulpea-ui-test--dblock-rows
                   ":view \"v\" :sort \"Nope\"" notes)
                  :type 'user-error)
    ;; without notes there is nothing to tell a typo from a field by
    (should-not (vulpea-ui-test--dblock-rows
                 ":view \"v\" :sort \"Nope\"" nil))))

(ert-deftest vulpea-ui-collection-test-dblock-limit-param ()
  (let ((notes (list (vulpea-ui-test--collection-note :id "1" :title "Zed")
                     (vulpea-ui-test--collection-note :id "2" :title "Ann")
                     (vulpea-ui-test--collection-note :id "3" :title "Paul")
                     (vulpea-ui-test--collection-note :id "4" :title "Brenda"))))
    (should (equal (mapcar #'car (vulpea-ui-test--dblock-rows
                                  ":query \"\" :columns (title) :limit 1" notes))
                   '("[[id:2][Ann]]")))

    (should (equal (mapcar #'car (vulpea-ui-test--dblock-rows
                                  ":query \"\" :columns (title) :limit 2" notes))
                   '("[[id:2][Ann]]" "[[id:4][Brenda]]")))

    ;; Limit applies after sorting
    (should (equal (mapcar #'car (vulpea-ui-test--dblock-rows
                                  ":query \"\" :columns (title) :sort (\"Title\" . t) :limit 2" notes))
                   '("[[id:1][Zed]]" "[[id:3][Paul]]")))

    ;; Limit can be a string
    (should (equal (mapcar #'car (vulpea-ui-test--dblock-rows
                                  ":query \"\" :columns (title) :limit \"2\"" notes))
                   '("[[id:2][Ann]]" "[[id:4][Brenda]]")))

    ;; Limit greater than number of rows just return everything
    (should (equal (mapcar #'car (vulpea-ui-test--dblock-rows
                                  ":query \"\" :columns (title) :limit 10" notes))
                   '("[[id:2][Ann]]" "[[id:4][Brenda]]" "[[id:3][Paul]]" "[[id:1][Zed]]")))

    ;; Invalid limit values result in user-error
    (should-error (vulpea-ui-test--dblock-rows
                   ":query \"\" :columns (title) :limit 0" notes) :type 'user-error)

    (should-error (vulpea-ui-test--dblock-rows
                   ":query \"\" :columns (title) :limit -3" notes) :type 'user-error)

    (should-error (vulpea-ui-test--dblock-rows
                   ":query \"\" :columns (title) :limit 3.5" notes) :type 'user-error)

    (should-error (vulpea-ui-test--dblock-rows
                   ":query \"\" :columns (title) :limit \"0\"" notes) :type 'user-error)))



(ert-deftest vulpea-ui-collection-test-dblock-adaptive-columns ()
  "Without :columns anywhere, adaptive defaults derive them from the notes."
  (let ((vulpea-ui-collection-default-columns 'adaptive)
        (vulpea-ui-collection-views '(("v" :filter (:tags-all ("wine"))))))
    (cl-letf (((symbol-function 'vulpea-ui-collection--context)
               (lambda (_columns) nil)))
      (should (equal (vulpea-ui-test--dblock-rows
                      ":view \"v\""
                      (list (vulpea-ui-test--collection-note
                             :id "n1" :title "One" :tags '("wine"))))
                     '(("[[id:n1][One]]" "wine" "")))))))

(ert-deftest vulpea-ui-collection-test-dblock-truncates-explicit-width ()
  "Cells are cut to an explicit :width; default widths never cut."
  (let* ((long (make-string 30 ?x))
         (notes (list (vulpea-ui-test--collection-note
                       :id "n1" :title long :tags (list long))))
         (row (car (vulpea-ui-test--dblock-rows
                    ":query \"\" :columns ((title :width 10) (tags :width 8) file)"
                    notes))))
    ;; the link keeps its target, only the description is cut
    (should (string-match "\\`\\[\\[id:n1\\]\\[\\(.*\\)\\]\\]\\'" (nth 0 row)))
    (should (= (string-width (match-string 1 (nth 0 row))) 10))
    (should (string-suffix-p (truncate-string-ellipsis)
                             (match-string 1 (nth 0 row))))
    (should (= (string-width (nth 1 row)) 8))
    (should (equal (nth 2 row) "n1.org")))
  ;; pipes are escaped after the cut, so an escape is never split
  (let ((truncate-string-ellipsis "~"))
    (should (equal (car (vulpea-ui-test--dblock-rows
                         ":query \"\" :columns ((tags :width 10))"
                         (list (vulpea-ui-test--collection-note
                                :tags '("aaaaaaa|bbbb")))))
                   '("aaaaaaa\\vert{}b~"))))
  (let* ((long (make-string 60 ?x))
         (row (car (vulpea-ui-test--dblock-rows
                    ":query \"\" :columns (tags)"
                    (list (vulpea-ui-test--collection-note
                           :tags (list long)))))))
    (should (equal (car row) long))))

(ert-deftest vulpea-ui-collection-test-dblock-escapes-pipes ()
  "Cell values containing | do not break the table."
  (should (equal (vulpea-ui-collection--dblock-cell
                  (vulpea-ui-test--collection-note :title "a|b")
                  (vulpea-ui-collection--normalize-column 'file)
                  nil)
                 "n1.org"))
  (let ((cell (vulpea-ui-collection--dblock-cell
               (vulpea-ui-test--collection-note
                :meta '(("label" "a|b")))
               (vulpea-ui-collection--normalize-column '(meta "label"))
               nil)))
    (should-not (string-match-p "|" cell))))

(ert-deftest vulpea-ui-collection-test-format-time ()
  "Time formatting handles nil, time values, and strings."
  (should (equal (vulpea-ui-collection--format-time nil) ""))
  (should (equal (vulpea-ui-collection--format-time
                  (encode-time 0 0 12 15 3 2025))
                 "2025-03-15"))
  (should (equal (vulpea-ui-collection--format-time "2025-01-02T10:00:00")
                 "2025-01-02")))

(ert-deftest vulpea-ui-collection-test-time-sort-key ()
  "Time sort keys keep the time of day, normalized to compare as text."
  (should (equal (vulpea-ui-collection--time-sort-key nil) ""))
  (should (equal (vulpea-ui-collection--time-sort-key "2025-12-08 14:31:05")
                 "2025-12-08 14:31:05"))
  (should (equal (vulpea-ui-collection--time-sort-key "2025-01-02T10:00:00")
                 "2025-01-02 10:00:00"))
  ;; org timestamps: brackets and weekday go, short hours are padded
  (should (equal (vulpea-ui-collection--time-sort-key "<2025-12-08 Mon 9:05>")
                 "2025-12-08 09:05:00"))
  (should (equal (vulpea-ui-collection--time-sort-key
                  "[2025-12-08 Mon 10:00-11:30]")
                 "2025-12-08 10:00:00"))
  ;; a repeater is not a time of day
  (should (equal (vulpea-ui-collection--time-sort-key "<2025-12-08 Mon +1w>")
                 "2025-12-08"))
  (should (equal (vulpea-ui-collection--time-sort-key "2025-12-08")
                 "2025-12-08"))
  (should (equal (vulpea-ui-collection--time-sort-key
                  (encode-time 7 30 12 15 3 2025))
                 "2025-03-15 12:30:07"))
  (should (equal (vulpea-ui-collection--time-sort-key "someday") "someday")))

(ert-deftest vulpea-ui-collection-test-time-sorter ()
  "The time sorter compares the full timestamps behind date-only cells."
  (let ((sorter (vulpea-ui-collection--time-sorter 1)))
    (cl-flet ((entry (time)
                (list "id" (vector " " (vulpea-ui-collection--time-cell
                                        time)))))
      (should (equal (aref (cadr (entry "2025-12-08 14:31:05")) 1)
                     "2025-12-08"))
      (should (funcall sorter
                       (entry "2025-12-08 09:00:00")
                       (entry "2025-12-08 14:31:05")))
      (should-not (funcall sorter
                           (entry "2025-12-08 14:31:05")
                           (entry "2025-12-08 09:00:00")))
      (should (funcall sorter
                       (entry "2025-12-07 23:59:59")
                       (entry "2025-12-08 00:00:00")))
      ;; a day without a time of day comes before the same day with one
      (should (funcall sorter
                       (entry "<2025-12-08 Mon>")
                       (entry "<2025-12-08 Mon 9:00>")))
      ;; empty cells sort first, like any empty string
      (should (funcall sorter (entry nil) (entry "2025-12-08 00:00:00")))
      ;; cells without a key still sort by their text
      (should (funcall sorter
                       (list "id" (vector " " "2025-01-01"))
                       (list "id" (vector " " "2025-01-02")))))))

(defun vulpea-ui-test--same-day-notes ()
  "Return notes modified and scheduled on one day at different times.
The database order matches none of the time orders."
  (list (vulpea-ui-test--collection-note
         :id "noon" :title "Noon"
         :modified-at "2025-12-08 12:00:00"
         :scheduled "<2025-12-08 Mon 12:00>")
        (vulpea-ui-test--collection-note
         :id "night" :title "Night"
         :modified-at "2025-12-08 23:15:00"
         :scheduled "<2025-12-08 Mon 23:15>")
        (vulpea-ui-test--collection-note
         :id "morning" :title "Morning"
         :modified-at "2025-12-08 08:30:00"
         :scheduled "<2025-12-08 Mon 8:30>")))

(ert-deftest vulpea-ui-collection-test-time-sort-buffer ()
  "The collection buffer sorts time columns by time, not just by date."
  (let ((notes (vulpea-ui-test--same-day-notes))
        (buf nil))
    (cl-letf (((symbol-function 'vulpea-ui-collection--query)
               (lambda (_filter) notes)))
      (pcase-dolist (`(,sort . ,expected)
                     '((("Modified" . t) "night" "noon" "morning")
                       (("Modified" . nil) "morning" "noon" "night")
                       (("Scheduled" . nil) "morning" "noon" "night")))
        (unwind-protect
            (save-window-excursion
              (setq buf (vulpea-ui-collection-open
                         `(:name "time-sort-test"
                           :columns (title modified scheduled)
                           :sort ,sort)))
              (with-current-buffer buf
                (let (ids)
                  (goto-char (point-min))
                  (while (not (eobp))
                    (when-let* ((id (tabulated-list-get-id)))
                      (push id ids))
                    (forward-line 1))
                  (should (equal (nreverse ids) expected)))))
          (when (buffer-live-p buf) (kill-buffer buf)))))))

(ert-deftest vulpea-ui-collection-test-dblock-sorts-by-time ()
  "The dynamic block sorts time columns by time and shows dates only."
  (let ((notes (vulpea-ui-test--same-day-notes)))
    (should (equal (vulpea-ui-test--dblock-rows
                    ":columns (title modified) :sort (\"Modified\" . t)"
                    notes)
                   '(("[[id:night][Night]]" "2025-12-08")
                     ("[[id:noon][Noon]]" "2025-12-08")
                     ("[[id:morning][Morning]]" "2025-12-08"))))
    (should (equal (mapcar #'car
                           (vulpea-ui-test--dblock-rows
                            ":columns (title scheduled) :sort \"Scheduled\""
                            notes))
                   '("[[id:morning][Morning]]"
                     "[[id:noon][Noon]]"
                     "[[id:night][Night]]")))))

(ert-deftest vulpea-ui-collection-test-dblock-cell-plain-text ()
  "Dynamic block cells carry no text properties into the org buffer."
  (let ((note (vulpea-ui-test--collection-note
               :modified-at "2025-12-08 12:00:00"))
        (col (vulpea-ui-collection--normalize-column 'modified)))
    (should-not (text-properties-at
                 0 (vulpea-ui-collection--dblock-cell note col nil)))
    (should-not (text-properties-at
                 0 (vulpea-ui-collection--dblock-cell
                    note col nil
                    (vulpea-ui-collection--column-raw-value
                     note col nil))))))

;;; Backlink count overlays

(defconst vulpea-ui-test--heading-only-content
  "* Only Heading
:PROPERTIES:
:ID: only-id
:END:
Body.
"
  "Org content for a file whose nodes are all heading-level.")

(defconst vulpea-ui-test--untitled-content
  ":PROPERTIES:
:ID: untitled-file-id
:END:
Body without a title keyword.

* Heading A
:PROPERTIES:
:ID: id-a
:END:
"
  "Org content for a file-level note without a `#+title:' keyword.")

(defconst vulpea-ui-test--linked-content
  ":PROPERTIES:
:ID: file-id
:END:
#+title: Linking Note

Poured [[id:person-a][a riesling]] and [[id:person-b][a chablis]] today.
Also [[https://example.com][a website]] and [[id:person-a][the riesling again]].

* Heading A
:PROPERTIES:
:ID: id-a
:END:
See [[denote:20250828T131843][a denote note]].
"
  "Org content carrying note links of several types.")

(defvar vulpea-ui-test--count-queries nil
  "Link-type arguments of the backlink count queries made by a test.")

(defvar vulpea-ui-test--worker-busy nil
  "Value `vulpea-db-worker-busy-p' reports inside a test.")

(defun vulpea-ui-test--counts (&rest pairs)
  "Return an ID -> backlink count table built from PAIRS."
  (let ((table (make-hash-table :test 'equal)))
    (while pairs
      (puthash (pop pairs) (pop pairs) table))
    table))

(defmacro vulpea-ui-test--with-org-buffer (content &rest body)
  "Visit a temp org file holding CONTENT and run BODY in its buffer.
BODY runs with `path' bound to the file, which is removed afterwards."
  (declare (indent 1) (debug t))
  `(let ((path (make-temp-file "vulpea-ui-test-count" nil ".org")))
     (unwind-protect
         (progn
           (with-temp-file path
             (insert ,content))
           (let ((buf (find-file-noselect path)))
             (unwind-protect
                 (with-current-buffer buf ,@body)
               (with-current-buffer buf
                 (set-buffer-modified-p nil))
               (kill-buffer buf))))
       (delete-file path))))

(defmacro vulpea-ui-test--with-backlink-counts (table &rest body)
  "Run BODY with the database serving backlink counts from TABLE.
TABLE is evaluated once and bound to `counts', so BODY can change what
the next query returns.  Each query pushes its link-type argument onto
`vulpea-ui-test--count-queries', the worker reports busy according to
`vulpea-ui-test--worker-busy', and the counts cache and the pending
refresh flag are isolated from the rest of the suite."
  (declare (indent 1) (debug t))
  `(let ((vulpea-ui-test--count-queries nil)
         (vulpea-ui-test--worker-busy nil)
         (vulpea-ui--backlink-count-cache nil)
         (vulpea-ui--backlink-count-refresh-pending nil)
         (counts ,table))
     (cl-letf (((symbol-function 'vulpea-db-query-backlink-counts)
                (lambda (&optional link-type)
                  (push link-type vulpea-ui-test--count-queries)
                  counts))
               ((symbol-function 'vulpea-db-worker-busy-p)
                (lambda () vulpea-ui-test--worker-busy)))
       ,@body)))

(defmacro vulpea-ui-test--with-saved-global-hooks (&rest body)
  "Run BODY, restoring the global hooks the count mode installs."
  (declare (indent 0) (debug t))
  `(let ((saved-save (default-value 'after-save-hook))
         (saved-updated (when (boundp 'vulpea-db-updated-functions)
                          (default-value 'vulpea-db-updated-functions)))
         (saved-worker (when (boundp 'vulpea-db-worker-done-functions)
                         (default-value 'vulpea-db-worker-done-functions))))
     (unwind-protect
         (progn ,@body)
       (setq-default after-save-hook saved-save)
       (when (boundp 'vulpea-db-updated-functions)
         (set-default 'vulpea-db-updated-functions saved-updated))
       (when (boundp 'vulpea-db-worker-done-functions)
         (set-default 'vulpea-db-worker-done-functions saved-worker)))))

(defun vulpea-ui-test--anchor-prefixes (&optional anchors)
  "Return (LINE-PREFIX . ID) for every anchor in ANCHORS.
ANCHORS defaults to every count anchor of this buffer.  LINE-PREFIX is
the text between the start of the anchor\='s line and the anchor,
which shows where the count would be drawn."
  (save-restriction
    (widen)
    (mapcar (lambda (anchor)
              (cons (buffer-substring-no-properties
                     (save-excursion
                       (goto-char (car anchor))
                       (line-beginning-position))
                     (car anchor))
                    (cdr anchor)))
            (or anchors (vulpea-ui--backlink-count-anchors)))))

(defun vulpea-ui-test--end-of (text)
  "Return the position just after the first occurrence of TEXT."
  (save-excursion
    (goto-char (point-min))
    (search-forward text)
    (point)))

(defun vulpea-ui-test--count-overlays ()
  "Return (POSITION . LABEL) for each count overlay, in document order."
  (save-restriction
    (widen)
    (sort (delq nil
                (mapcar (lambda (ov)
                          (when (overlay-get ov 'vulpea-ui-backlink-count)
                            (cons (overlay-start ov)
                                  (substring-no-properties
                                   (overlay-get ov 'after-string)))))
                        (overlays-in (point-min) (point-max))))
          (lambda (a b) (< (car a) (car b))))))

(defun vulpea-ui-test--count-labels ()
  "Return the labels of the count overlays, in document order."
  (mapcar #'cdr (vulpea-ui-test--count-overlays)))

(ert-deftest vulpea-ui-test-backlink-count-superscript ()
  "Counts render as Unicode superscript digits."
  (should (equal (vulpea-ui-backlink-count-superscript 0) "⁰"))
  (should (equal (vulpea-ui-backlink-count-superscript 7) "⁷"))
  (should (equal (vulpea-ui-backlink-count-superscript 42) "⁴²"))
  (should (equal (vulpea-ui-backlink-count-superscript 1024) "¹⁰²⁴")))

(ert-deftest vulpea-ui-test-backlink-count-is-opt-in ()
  "Nothing draws counts until the user turns a mode on."
  (should-not (default-value 'vulpea-ui-backlink-count-mode))
  (should-not vulpea-ui-backlink-count-global-mode)
  (should (eq vulpea-ui-backlink-count-format
              #'vulpea-ui-backlink-count-superscript)))

(ert-deftest vulpea-ui-test-backlink-count-anchors ()
  "Every ID-carrying node anchors a count after its title.
The file-level count follows the `#+title:' value, a heading count
follows the heading text, and headings without an ID are skipped."
  (vulpea-ui-test--with-org-buffer vulpea-ui-test--narrowing-content
    (should (equal (vulpea-ui-test--anchor-prefixes)
                   '(("#+title: Narrow Test" . "file-id")
                     ("* Heading A" . "id-a")
                     ("* Heading B" . "id-b")
                     ("** Child B1" . "id-b-child"))))))

(ert-deftest vulpea-ui-test-backlink-count-anchors-ignore-narrowing ()
  "Anchors cover the whole file even when the buffer is narrowed."
  (vulpea-ui-test--with-org-buffer vulpea-ui-test--narrowing-content
    (vulpea-ui-test--narrow-to-heading-b)
    (should (equal (mapcar #'cdr (vulpea-ui--backlink-count-anchors))
                   '("file-id" "id-a" "id-b" "id-b-child")))))

(ert-deftest vulpea-ui-test-backlink-count-anchors-heading-only-file ()
  "A file opening on a heading gets no file-level anchor.
The heading's own ID must not be mistaken for a file-level one."
  (vulpea-ui-test--with-org-buffer vulpea-ui-test--heading-only-content
    (should (equal (vulpea-ui-test--anchor-prefixes)
                   '(("* Only Heading" . "only-id"))))))

(ert-deftest vulpea-ui-test-backlink-count-anchors-last-line-heading ()
  "A heading on an unterminated last line is still annotated."
  (vulpea-ui-test--with-org-buffer
      "* First\n:PROPERTIES:\n:ID: first-id\n:END:\n* Last"
    (should (equal (vulpea-ui-test--anchor-prefixes)
                   '(("* First" . "first-id"))))))

(ert-deftest vulpea-ui-test-backlink-count-anchors-untitled-file ()
  "A file-level note without a `#+title:' has nowhere to put its count.
Its headings are still annotated."
  (vulpea-ui-test--with-org-buffer vulpea-ui-test--untitled-content
    (should (equal (vulpea-ui-test--anchor-prefixes)
                   '(("* Heading A" . "id-a"))))))

(ert-deftest vulpea-ui-test-backlink-count-anchors-heading-with-tags ()
  "A count sits after the heading text, before its tags."
  (vulpea-ui-test--with-org-buffer
      "* TODO [#A] Tagged heading    :work:urgent:
:PROPERTIES:
:ID: tagged-id
:END:
"
    (should (equal (vulpea-ui-test--anchor-prefixes)
                   '(("* TODO [#A] Tagged heading" . "tagged-id"))))))

(ert-deftest vulpea-ui-test-backlink-count-link-anchors ()
  "Every note link anchors a count right after it.
Links of a type outside `vulpea-ui-link-types' are skipped, and two
links to the same note each get their own count."
  (vulpea-ui-test--with-org-buffer vulpea-ui-test--linked-content
    (should (equal (vulpea-ui--backlink-count-link-anchors)
                   (list (cons (vulpea-ui-test--end-of
                                "[[id:person-a][a riesling]]")
                               "person-a")
                         (cons (vulpea-ui-test--end-of
                                "[[id:person-b][a chablis]]")
                               "person-b")
                         (cons (vulpea-ui-test--end-of
                                "[[id:person-a][the riesling again]]")
                               "person-a"))))))

(ert-deftest vulpea-ui-test-backlink-count-link-anchors-link-types ()
  "Link anchors follow `vulpea-ui-link-types'."
  (vulpea-ui-test--with-org-buffer vulpea-ui-test--linked-content
    (let ((vulpea-ui-link-types '("id" "denote")))
      (should (equal (mapcar #'cdr (vulpea-ui--backlink-count-link-anchors))
                     '("person-a" "person-b" "person-a" "20250828T131843"))))))

(ert-deftest vulpea-ui-test-backlink-count-link-anchors-ignore-narrowing ()
  "Link anchors cover the whole file even when the buffer is narrowed."
  (vulpea-ui-test--with-org-buffer vulpea-ui-test--linked-content
    (goto-char (point-min))
    (re-search-forward "^\\* Heading A")
    (org-narrow-to-subtree)
    (should (equal (mapcar #'cdr (vulpea-ui--backlink-count-link-anchors))
                   '("person-a" "person-b" "person-a")))))

(ert-deftest vulpea-ui-test-backlink-count-targets ()
  "`vulpea-ui-backlink-count-targets' picks what gets a count.
Notes and links are annotated by default, and either half can be
turned off on its own."
  (vulpea-ui-test--with-org-buffer vulpea-ui-test--linked-content
    (should (equal vulpea-ui-backlink-count-targets '(notes links)))
    (should (equal (mapcar #'cdr (vulpea-ui--backlink-count-anchors))
                   '("file-id" "person-a" "person-b" "person-a" "id-a")))
    (let ((vulpea-ui-backlink-count-targets '(notes)))
      (should (equal (mapcar #'cdr (vulpea-ui--backlink-count-anchors))
                     '("file-id" "id-a"))))
    (let ((vulpea-ui-backlink-count-targets '(links)))
      (should (equal (mapcar #'cdr (vulpea-ui--backlink-count-anchors))
                     '("person-a" "person-b" "person-a"))))
    (let ((vulpea-ui-backlink-count-targets nil))
      (should-not (vulpea-ui--backlink-count-anchors)))))

(ert-deftest vulpea-ui-test-backlink-count-apply-annotates-links ()
  "A link carries the count of the note it points at."
  (vulpea-ui-test--with-backlink-counts
      (vulpea-ui-test--counts "person-a" 2 "person-b" 5 "id-a" 1)
    (vulpea-ui-test--with-org-buffer vulpea-ui-test--linked-content
      (vulpea-ui--backlink-count-apply counts)
      (should (equal (vulpea-ui-test--count-labels) '("²" "⁵" "²" "¹")))
      (should (equal (car (vulpea-ui-test--count-overlays))
                     (cons (vulpea-ui-test--end-of
                            "[[id:person-a][a riesling]]")
                           "²"))))))

(ert-deftest vulpea-ui-test-backlink-count-apply-annotates-linked-nodes ()
  "Only nodes something links to are annotated."
  (vulpea-ui-test--with-backlink-counts
      (vulpea-ui-test--counts "file-id" 3 "id-a" 0 "id-b-child" 11)
    (vulpea-ui-test--with-org-buffer vulpea-ui-test--narrowing-content
      (vulpea-ui--backlink-count-apply counts)
      (should (equal (vulpea-ui-test--count-labels) '("³" "¹¹"))))))

(ert-deftest vulpea-ui-test-backlink-count-apply-is-idempotent ()
  "Redrawing replaces the counts instead of stacking new ones."
  (vulpea-ui-test--with-backlink-counts (vulpea-ui-test--counts "file-id" 3)
    (vulpea-ui-test--with-org-buffer vulpea-ui-test--narrowing-content
      (vulpea-ui--backlink-count-apply counts)
      (puthash "file-id" 4 counts)
      (vulpea-ui--backlink-count-apply counts)
      (should (equal (vulpea-ui-test--count-labels) '("⁴"))))))

(ert-deftest vulpea-ui-test-backlink-count-apply-uses-format ()
  "`vulpea-ui-backlink-count-format' decides how a count reads."
  (vulpea-ui-test--with-backlink-counts (vulpea-ui-test--counts "file-id" 3)
    (vulpea-ui-test--with-org-buffer vulpea-ui-test--narrowing-content
      (let ((vulpea-ui-backlink-count-format
             (lambda (count) (format " [%d]" count))))
        (vulpea-ui--backlink-count-apply counts)
        (should (equal (vulpea-ui-test--count-labels) '(" [3]"))))
      (let ((vulpea-ui-backlink-count-format #'ignore))
        (vulpea-ui--backlink-count-apply counts)
        (should-not (vulpea-ui-test--count-labels))))))

(ert-deftest vulpea-ui-test-backlink-count-overlay-carries-face ()
  "The label is drawn in `vulpea-ui-backlink-count-face'."
  (vulpea-ui-test--with-backlink-counts (vulpea-ui-test--counts "file-id" 3)
    (vulpea-ui-test--with-org-buffer vulpea-ui-test--narrowing-content
      (vulpea-ui--backlink-count-apply counts)
      (let* ((ov (seq-find (lambda (ov) (overlay-get ov 'vulpea-ui-backlink-count))
                           (overlays-in (point-min) (point-max))))
             (label (overlay-get ov 'after-string)))
        (should (memq 'vulpea-ui-backlink-count-face
                      (ensure-list (get-text-property 0 'face label))))))))

(ert-deftest vulpea-ui-test-backlink-count-remove-keeps-other-overlays ()
  "Removing counts leaves overlays owned by anything else alone."
  (vulpea-ui-test--with-backlink-counts (vulpea-ui-test--counts "file-id" 3)
    (vulpea-ui-test--with-org-buffer vulpea-ui-test--narrowing-content
      (let ((foreign (make-overlay (point-min) (point-max))))
        (overlay-put foreign 'someone-else t)
        (vulpea-ui--backlink-count-apply counts)
        (vulpea-ui--backlink-count-remove-overlays)
        (should-not (vulpea-ui-test--count-labels))
        (should (overlay-buffer foreign))))))

(ert-deftest vulpea-ui-test-backlink-count-mode-draws-and-clears ()
  "Turning the mode on draws the counts, turning it off clears them."
  (vulpea-ui-test--with-saved-global-hooks
    (vulpea-ui-test--with-backlink-counts
        (vulpea-ui-test--counts "file-id" 2 "id-b" 5)
      (vulpea-ui-test--with-org-buffer vulpea-ui-test--narrowing-content
        (vulpea-ui-backlink-count-mode 1)
        (should (equal (vulpea-ui-test--count-labels) '("²" "⁵")))
        (vulpea-ui-backlink-count-mode -1)
        (should-not (vulpea-ui-test--count-labels))))))

(ert-deftest vulpea-ui-test-backlink-count-mode-requires-org ()
  "The mode refuses to run outside org buffers."
  (with-temp-buffer
    (fundamental-mode)
    (should-error (vulpea-ui-backlink-count-mode 1) :type 'user-error)
    (should-not vulpea-ui-backlink-count-mode)))

(ert-deftest vulpea-ui-test-backlink-count-hooks-follow-the-last-buffer ()
  "The database hooks live exactly as long as some buffer shows counts."
  (vulpea-ui-test--with-saved-global-hooks
    (vulpea-ui-test--with-backlink-counts (vulpea-ui-test--counts)
      (vulpea-ui-test--with-org-buffer vulpea-ui-test--narrowing-content
        (let ((first-buffer (current-buffer)))
          (vulpea-ui-backlink-count-mode 1)
          (should (memq #'vulpea-ui--backlink-count-on-db-updated
                        (default-value 'vulpea-db-updated-functions)))
          (vulpea-ui-test--with-org-buffer vulpea-ui-test--narrowing-content
            (vulpea-ui-backlink-count-mode 1)
            (with-current-buffer first-buffer
              (vulpea-ui-backlink-count-mode -1))
            ;; a second buffer still shows counts, so the hooks stay
            (should (memq #'vulpea-ui--backlink-count-on-db-updated
                          (default-value 'vulpea-db-updated-functions)))
            (vulpea-ui-backlink-count-mode -1))
          (should-not (memq #'vulpea-ui--backlink-count-on-db-updated
                            (default-value 'vulpea-db-updated-functions)))
          (should-not (memq #'vulpea-ui--backlink-count-on-worker-done
                            (default-value 'vulpea-db-worker-done-functions))))))))

(ert-deftest vulpea-ui-test-backlink-count-database-change-redraws-buffers ()
  "A database change redraws the counts of every buffer showing them."
  (vulpea-ui-test--with-saved-global-hooks
    (vulpea-ui-test--with-backlink-counts (vulpea-ui-test--counts "file-id" 1)
      (vulpea-ui-test--with-org-buffer vulpea-ui-test--narrowing-content
        (let ((first-buffer (current-buffer)))
          (vulpea-ui-backlink-count-mode 1)
          (vulpea-ui-test--with-org-buffer vulpea-ui-test--narrowing-content
            (vulpea-ui-backlink-count-mode 1)
            (should (equal (vulpea-ui-test--count-labels) '("¹")))
            (puthash "file-id" 12 counts)
            (puthash "id-a" 2 counts)
            (vulpea-ui--backlink-count-on-db-updated "/tmp/other.org" 1)
            (should (equal (vulpea-ui-test--count-labels) '("¹²" "²")))
            (with-current-buffer first-buffer
              (should (equal (vulpea-ui-test--count-labels) '("¹²" "²"))))
            (vulpea-ui-backlink-count-mode -1))
          (vulpea-ui-backlink-count-mode -1))))))

(ert-deftest vulpea-ui-test-backlink-count-refresh-waits-for-the-worker ()
  "A bulk sync coalesces into one redraw when the worker drains."
  (vulpea-ui-test--with-saved-global-hooks
    (vulpea-ui-test--with-backlink-counts (vulpea-ui-test--counts "file-id" 1)
      (vulpea-ui-test--with-org-buffer vulpea-ui-test--narrowing-content
        (vulpea-ui-backlink-count-mode 1)
        (setq vulpea-ui-test--worker-busy t)
        (puthash "file-id" 9 counts)
        (vulpea-ui--backlink-count-on-db-updated "/tmp/other.org" 1)
        (vulpea-ui--backlink-count-on-db-updated "/tmp/another.org" 1)
        (should (equal (vulpea-ui-test--count-labels) '("¹")))
        (setq vulpea-ui-test--worker-busy nil)
        (vulpea-ui--backlink-count-on-worker-done "/tmp/other.org" 'applied 1)
        (should (equal (vulpea-ui-test--count-labels) '("⁹")))
        (vulpea-ui-backlink-count-mode -1)))))

(ert-deftest vulpea-ui-test-backlink-count-legacy-vulpea-refreshes-on-save ()
  "Without the data-changed hook a save is the only refresh signal."
  (vulpea-ui-test--with-saved-global-hooks
    (vulpea-ui-test--without-db-updated-hook
      (vulpea-ui-test--with-backlink-counts (vulpea-ui-test--counts "file-id" 1)
        (vulpea-ui-test--with-org-buffer vulpea-ui-test--narrowing-content
          (vulpea-ui-backlink-count-mode 1)
          (should (memq #'vulpea-ui--backlink-count-on-save
                        (default-value 'after-save-hook)))
          (puthash "file-id" 4 counts)
          (vulpea-ui--backlink-count-on-save)
          (should (equal (vulpea-ui-test--count-labels) '("⁴")))
          (vulpea-ui-backlink-count-mode -1)
          (should-not (memq #'vulpea-ui--backlink-count-on-save
                            (default-value 'after-save-hook))))))))

(ert-deftest vulpea-ui-test-backlink-count-survives-revert ()
  "Reverting the buffer, which drops overlays, redraws the counts."
  (vulpea-ui-test--with-saved-global-hooks
    (vulpea-ui-test--with-backlink-counts (vulpea-ui-test--counts "file-id" 3)
      (vulpea-ui-test--with-org-buffer vulpea-ui-test--narrowing-content
        (vulpea-ui-backlink-count-mode 1)
        (should (equal (vulpea-ui-test--count-labels) '("³")))
        ;; a revert that really replaces the text: the file changed
        ;; under the buffer, as after a checkout or an external edit
        (with-temp-file path
          (insert vulpea-ui-test--narrowing-content)
          (insert "* Heading D\nAppended on disk.\n"))
        (revert-buffer :ignore-auto :noconfirm)
        (should vulpea-ui-backlink-count-mode)
        (should (equal (vulpea-ui-test--count-labels) '("³")))
        (should (equal (vulpea-ui-test--anchor-prefixes)
                       '(("#+title: Narrow Test" . "file-id")
                         ("* Heading A" . "id-a")
                         ("* Heading B" . "id-b")
                         ("** Child B1" . "id-b-child"))))
        (vulpea-ui-backlink-count-mode -1)))))

(ert-deftest vulpea-ui-test-backlink-count-table-is-queried-once ()
  "The whole count table is read in one query and reused."
  (vulpea-ui-test--with-saved-global-hooks
    (vulpea-ui-test--with-backlink-counts (vulpea-ui-test--counts "file-id" 1)
      (vulpea-ui-test--with-org-buffer vulpea-ui-test--narrowing-content
        (vulpea-ui-backlink-count-mode 1)
        (should (= (length vulpea-ui-test--count-queries) 1))
        (vulpea-ui-test--with-org-buffer vulpea-ui-test--narrowing-content
          (vulpea-ui-backlink-count-mode 1)
          (should (= (length vulpea-ui-test--count-queries) 1))
          (vulpea-ui-backlink-count-mode -1))
        (vulpea-ui-backlink-count-refresh)
        (should (= (length vulpea-ui-test--count-queries) 2))
        (vulpea-ui-backlink-count-mode -1)))))

(ert-deftest vulpea-ui-test-backlink-count-respects-link-types ()
  "Counts cover `vulpea-ui-link-types', and changing it re-queries."
  (vulpea-ui-test--with-saved-global-hooks
    (vulpea-ui-test--with-backlink-counts (vulpea-ui-test--counts "file-id" 1)
      (vulpea-ui-test--with-org-buffer vulpea-ui-test--narrowing-content
        (vulpea-ui-backlink-count-mode 1)
        (should (equal (car vulpea-ui-test--count-queries) "id"))
        (let ((vulpea-ui-link-types '("id" "denote")))
          (vulpea-ui--backlink-count-refresh-buffers)
          (should (equal (car vulpea-ui-test--count-queries) '("id" "denote")))
          (should (= (length vulpea-ui-test--count-queries) 2)))
        (vulpea-ui-backlink-count-mode -1)))))

(ert-deftest vulpea-ui-test-backlink-count-global-mode-targets-org-files ()
  "The global mode picks up file-visiting org buffers, and nothing else."
  (vulpea-ui-test--with-saved-global-hooks
    (vulpea-ui-test--with-backlink-counts (vulpea-ui-test--counts)
      (with-temp-buffer
        (fundamental-mode)
        (vulpea-ui--backlink-count-turn-on)
        (should-not vulpea-ui-backlink-count-mode))
      (with-temp-buffer
        (let ((org-mode-hook nil))
          (org-mode))
        (vulpea-ui--backlink-count-turn-on)
        (should-not vulpea-ui-backlink-count-mode))
      (vulpea-ui-test--with-org-buffer vulpea-ui-test--narrowing-content
        (vulpea-ui--backlink-count-turn-on)
        (should vulpea-ui-backlink-count-mode)
        (vulpea-ui-backlink-count-mode -1)))))

;;; Collection: property and computed columns

(ert-deftest vulpea-ui-collection-test-matches-properties ()
  "Property conditions match values or presence, keys case-insensitively."
  (let ((note (vulpea-ui-test--collection-note
               :properties '(("COMMIT_ID" . "abc") ("CREATED_TS" . "123")))))
    (should (vulpea-ui-collection--note-matches-p
             note '(:properties (("COMMIT_ID" . "abc")))))
    (should (vulpea-ui-collection--note-matches-p
             note '(:properties (("commit_id" . "abc") ("CREATED_TS" . t)))))
    (should-not (vulpea-ui-collection--note-matches-p
                 note '(:properties (("COMMIT_ID" . "def")))))
    (should-not (vulpea-ui-collection--note-matches-p
                 note '(:properties (("MISSING" . t)))))))

(ert-deftest vulpea-ui-collection-test-parse-query-properties ()
  "prop:KEY=VALUE and prop:KEY=* parse into :properties and round-trip."
  (let ((filter (vulpea-ui-collection--parse-query
                 "wine prop:commit_id=abc prop:CREATED_TS=* country:France")))
    (should (equal filter
                   '(:tags-all ("wine")
                     :meta (("country" . "France"))
                     :properties (("COMMIT_ID" . "abc")
                                  ("CREATED_TS" . t)))))
    (should (equal (vulpea-ui-collection--filter-description filter)
                   "#wine country:France prop:COMMIT_ID=abc prop:CREATED_TS=*"))
    (should (equal (vulpea-ui-collection--parse-query
                    (vulpea-ui-collection--filter-description filter))
                   filter))))

(ert-deftest vulpea-ui-collection-test-remove-property-condition ()
  "A single property condition can be listed and removed."
  (let* ((filter '(:properties (("A" . "1") ("B" . t))))
         (conditions (vulpea-ui-collection--filter-conditions filter))
         (condition (cdr (assoc "prop:A=1" conditions))))
    (should (assoc "prop:B=*" conditions))
    (should (equal (vulpea-ui-collection--filter-remove
                    filter (car condition) (cdr condition))
                   '(:properties (("B" . t)))))))

(ert-deftest vulpea-ui-collection-test-query-properties-pushdown ()
  "A property condition alone is pushed down to the property index."
  (let ((hit (vulpea-ui-test--collection-note
              :id "n1" :properties '(("COMMIT_ID" . "abc"))))
        calls)
    (cl-letf (((symbol-function 'vulpea-db-query-by-property)
               (lambda (key value) (push (list key value) calls) (list hit)))
              ((symbol-function 'vulpea-db-query-by-property-key)
               (lambda (key) (push (list key) calls) (list hit)))
              ((symbol-function 'vulpea-db-query)
               (lambda (&rest _) (error "Full scan"))))
      (should (equal (vulpea-ui-collection--query
                      '(:properties (("COMMIT_ID" . "abc"))))
                     (list hit)))
      (should (equal (vulpea-ui-collection--query
                      '(:properties (("COMMIT_ID" . t))))
                     (list hit)))
      (should (equal (nreverse calls) '(("COMMIT_ID" "abc") ("COMMIT_ID")))))))

(ert-deftest vulpea-ui-collection-test-property-column ()
  "A property column shows the value, named after the key as written."
  (let ((note (vulpea-ui-test--collection-note
               :properties '(("CREATED_TS" . "123"))))
        (col (vulpea-ui-collection--normalize-column
              '(property "created_ts"))))
    (should (equal (plist-get col :name) "created_ts"))
    (should (equal (vulpea-ui-collection--column-raw-value note col nil)
                   "123"))
    (should (equal (vulpea-ui-collection--column-raw-value
                    (vulpea-ui-test--collection-note) col nil)
                   ""))))

(ert-deftest vulpea-ui-collection-test-fn-column ()
  "A computed column calls its function with the note."
  (let ((col (vulpea-ui-collection--normalize-column
              `(fn "Len" ,(lambda (note) (length (vulpea-note-title note)))
                   :width 5)))
        (note (vulpea-ui-test--collection-note :title "Merlot")))
    (should (equal (plist-get col :name) "Len"))
    (should (equal (plist-get col :width) 5))
    (should (equal (vulpea-ui-collection--column-raw-value note col nil)
                   "6")))
  (let ((col (vulpea-ui-collection--normalize-column
              '(fn "Nothing" ignore))))
    (should (equal (vulpea-ui-collection--column-raw-value
                    (vulpea-ui-test--collection-note) col nil)
                   ""))))

(ert-deftest vulpea-ui-collection-test-adaptive-columns-filter-properties ()
  "Property keys the filter conditions on become adaptive columns."
  (should (equal (vulpea-ui-collection--adaptive-columns
                  (list (vulpea-ui-test--collection-note :id "n1"))
                  '(:meta (("rating" . t))
                    :properties (("COMMIT_ID" . "abc"))))
                 '(title (meta "rating") (property "COMMIT_ID") backlinks))))

(ert-deftest vulpea-ui-collection-test-available-property-columns ()
  "Property keys of the notes in view are offered as prop:KEY columns."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note
             :id "n1" :title "One" :properties '(("COMMIT_ID" . "abc"))))
    (let ((available (vulpea-ui-collection--available-columns)))
      (should (equal (cdr (assoc "prop:COMMIT_ID" available))
                     '(property "COMMIT_ID"))))
    (cl-letf (((symbol-function 'vulpea-ui-collection-refresh) #'ignore)
              ((symbol-function 'completing-read)
               (lambda (&rest _) "prop:OTHER")))
      (call-interactively #'vulpea-ui-collection-add-column)
      (should (equal (plist-get vulpea-ui-collection--view :columns)
                     '(title (property "OTHER")))))))

(ert-deftest vulpea-ui-collection-test-narrow-at-point-property ()
  "= on a property cell requires that property value."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note
             :id "n1" :title "One" :properties '(("COMMIT_ID" . "abc123"))))
    (vulpea-ui-test--collection-set-columns
     notes '(title (property "COMMIT_ID")))
    (cl-letf (((symbol-function 'vulpea-ui-collection-refresh) #'ignore))
      (search-forward "abc123")
      (goto-char (match-beginning 0))
      (vulpea-ui-collection-narrow-at-point)
      (should (equal (plist-get (vulpea-ui-collection--current-filter)
                                :properties)
                     '(("COMMIT_ID" . "abc123")))))))

(ert-deftest vulpea-ui-collection-test-note-set-property ()
  "Properties are written to the drawer of file and heading notes."
  (let ((file (make-temp-file "vulpea-ui-test" nil ".org"
                              ":PROPERTIES:\n:ID: f1\n:END:\n#+title: File\n\n* Heading\n:PROPERTIES:\n:ID: h1\n:END:\n")))
    (unwind-protect
        (let ((file-note (vulpea-ui-test--collection-note
                          :id "f1" :path file :level 0 :pos 1))
              (heading-note (vulpea-ui-test--collection-note
                             :id "h1" :path file :level 1
                             :pos (with-temp-buffer
                                    (insert-file-contents file)
                                    (search-forward "* Heading")
                                    (match-beginning 0)))))
          (vulpea-ui-collection--note-set-property file-note "COMMIT_ID" "abc")
          (vulpea-ui-collection--note-set-property heading-note "COMMIT_ID" "def")
          (with-current-buffer (find-file-noselect file)
            (org-mode)
            (goto-char (point-min))
            (should (equal (org-entry-get (point) "COMMIT_ID") "abc"))
            (search-forward "* Heading")
            (should (equal (org-entry-get (point) "COMMIT_ID") "def")))
          ;; nil removes the property again
          (vulpea-ui-collection--note-set-property heading-note "COMMIT_ID" nil)
          (with-current-buffer (find-file-noselect file)
            (goto-char (point-min))
            (search-forward "* Heading")
            (should-not (org-entry-get (point) "COMMIT_ID"))))
      (when-let* ((buf (get-file-buffer file)))
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf))
      (delete-file file))))

(ert-deftest vulpea-ui-collection-test-quick-edit-property ()
  "e on a property column sets it on the selection, prefilled and undoable."
  (vulpea-ui-test--with-collection-buffer
      (list (vulpea-ui-test--collection-note
             :id "n1" :title "One" :properties '(("COMMIT_ID" . "abc"))))
    (vulpea-ui-test--collection-set-columns
     notes '(title (property "COMMIT_ID")))
    (search-forward "abc")
    (goto-char (match-beginning 0))
    (let (writes initial)
      (cl-letf (((symbol-function 'vulpea-ui-collection--note-set-property)
                 (lambda (note key value)
                   (push (list (vulpea-note-id note) key value) writes)))
                ((symbol-function 'vulpea-ui-collection-refresh) #'ignore)
                ((symbol-function 'read-string)
                 (lambda (_prompt &optional init &rest _)
                   (setq initial init)
                   "def")))
        (vulpea-ui-collection-quick-edit)
        (should (equal initial "abc"))
        (should (equal writes '(("n1" "COMMIT_ID" "def"))))
        (vulpea-ui-collection-undo)
        (should (equal (car writes) '("n1" "COMMIT_ID" "abc")))))))

(ert-deftest vulpea-ui-collection-test-note-set-todo-same-file-batch ()
  "Setting states on several headings of one file hits each of them.
The first write shifts the second heading, so the stored position
goes stale; the writer must find the entry by its ID."
  (let ((file (make-temp-file "vulpea-ui-test" nil ".org"
                              "* A\n:PROPERTIES:\n:ID: a\n:END:\n* B\n:PROPERTIES:\n:ID: b\n:END:\n")))
    (unwind-protect
        (let* ((positions (with-temp-buffer
                            (insert-file-contents file)
                            (list (progn (search-forward "* A")
                                         (match-beginning 0))
                                  (progn (search-forward "* B")
                                         (match-beginning 0)))))
               (a (vulpea-ui-test--collection-note
                   :id "a" :path file :level 1 :pos (nth 0 positions)))
               (b (vulpea-ui-test--collection-note
                   :id "b" :path file :level 1 :pos (nth 1 positions))))
          (vulpea-ui-collection--note-set-todo a "TODO")
          (vulpea-ui-collection--note-set-todo b "TODO")
          (with-current-buffer (find-file-noselect file)
            (goto-char (point-min))
            (should (re-search-forward "^\\* TODO A$" nil t))
            (should (re-search-forward "^\\* TODO B$" nil t))))
      (when-let* ((buf (get-file-buffer file)))
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf))
      (delete-file file))))

(defmacro vulpea-ui-test--with-opened-view (var view &rest body)
  "Open VIEW over no notes, bind its buffer to VAR and run BODY.
The buffer is killed afterwards."
  (declare (indent 2))
  `(let ((,var nil))
     (cl-letf (((symbol-function 'vulpea-ui-collection--query)
                (lambda (_filter) nil)))
       (unwind-protect
           (save-window-excursion
             (setq ,var (vulpea-ui-collection-open ,view))
             ,@body)
         (when (buffer-live-p ,var) (kill-buffer ,var))))))

(ert-deftest vulpea-ui-collection-test-buffer-name-default ()
  "A collection buffer is named after the view by default."
  (vulpea-ui-test--with-opened-view buf '(:name "name-test")
    (should (equal (buffer-name buf) "*vulpea-collection: name-test*"))))

(ert-deftest vulpea-ui-collection-test-buffer-name-format ()
  "`vulpea-ui-collection-buffer-name-format' shapes the buffer name."
  (let ((vulpea-ui-collection-buffer-name-format "VC: %s"))
    (vulpea-ui-test--with-opened-view buf '(:name "name-test")
      (should (equal (buffer-name buf) "VC: name-test"))))
  (let ((vulpea-ui-collection-buffer-name-format "%s - VC"))
    (vulpea-ui-test--with-opened-view buf '(:name "name-test")
      (should (equal (buffer-name buf) "name-test - VC")))))

(ert-deftest vulpea-ui-collection-test-buffer-name-format-reuses-buffer ()
  "Opening the same view twice lands in the same buffer."
  (let ((vulpea-ui-collection-buffer-name-format "%s - VC"))
    (vulpea-ui-test--with-opened-view buf '(:name "name-test")
      (should (eq buf (vulpea-ui-collection-open '(:name "name-test")))))))

(ert-deftest vulpea-ui-collection-test-mode-name-from-hook ()
  "The mode name can be shortened from the mode hook.
The counts live in `mode-line-process', so they are kept."
  (let ((vulpea-ui-collection-mode-hook
         (list (lambda () (setq mode-name "VC")))))
    (vulpea-ui-test--with-opened-view buf '(:name "name-test")
      (with-current-buffer buf
        (should (equal mode-name "VC"))
        (should (equal mode-line-process
                       '((:eval (vulpea-ui-collection--mode-line-info)))))
        (should (equal (vulpea-ui-collection--mode-line-info) ":0"))))))

;;; Links filter

(ert-deftest vulpea-ui-collection-test-matches-links ()
  "Links conditions: the note must link to all, or to any, of the ids."
  (let ((note (vulpea-ui-test--collection-note
               :links '((:type "id" :dest "team")
                        (:type "id" :dest "project")))))
    (should (vulpea-ui-collection--note-matches-p
             note '(:links-all ("team"))))
    (should (vulpea-ui-collection--note-matches-p
             note '(:links-all ("team" "project"))))
    (should-not (vulpea-ui-collection--note-matches-p
                 note '(:links-all ("team" "other"))))
    (should (vulpea-ui-collection--note-matches-p
             note '(:links-any ("other" "project"))))
    (should-not (vulpea-ui-collection--note-matches-p
                 note '(:links-any ("other"))))
    (should-not (vulpea-ui-collection--note-matches-p
                 (vulpea-ui-test--collection-note)
                 '(:links-all ("team"))))))

(ert-deftest vulpea-ui-collection-test-parse-query-links ()
  "links:ID and links:ID? parse into link conditions and round-trip."
  (let ((filter (vulpea-ui-collection--parse-query
                 "contact links:team-1 links:a? links:b? country:France")))
    (should (equal filter
                   '(:tags-all ("contact")
                     :links-all ("team-1")
                     :links-any ("a" "b")
                     :meta (("country" . "France")))))
    (should (equal (vulpea-ui-collection--filter-description filter)
                   "#contact links:team-1 links:a? links:b? country:France"))
    (should (equal (vulpea-ui-collection--parse-query
                    (vulpea-ui-collection--filter-description filter))
                   filter))))

(ert-deftest vulpea-ui-collection-test-remove-links-condition ()
  "A single links condition can be listed and removed."
  (let* ((filter '(:links-all ("a" "b") :links-any ("c")))
         (conditions (vulpea-ui-collection--filter-conditions filter))
         (condition (cdr (assoc "links:a" conditions))))
    (should (assoc "links:b" conditions))
    (should (assoc "links:c?" conditions))
    (should (equal (vulpea-ui-collection--filter-remove
                    filter (car condition) (cdr condition))
                   '(:links-all ("b") :links-any ("c"))))))

(ert-deftest vulpea-ui-collection-test-query-links-pushdown ()
  "Links conditions go to the links index, ahead of tags."
  (let ((member (vulpea-ui-test--collection-note
                 :id "m" :tags '("contact")
                 :links '((:type "id" :dest "team")))))
    (cl-letf (((symbol-function 'vulpea-db-query-by-links-every)
               (lambda (ids &optional _type)
                 (should (equal ids '("team")))
                 (list member)))
              ((symbol-function 'vulpea-db-query-by-links-some)
               (lambda (ids &optional _type)
                 (should (equal ids '("x" "team")))
                 (list member)))
              ((symbol-function 'vulpea-db-query-by-tags-every)
               (lambda (&rest _) (error "Tags lookup")))
              ((symbol-function 'vulpea-db-query)
               (lambda (&rest _) (error "Full scan"))))
      (should (equal (vulpea-ui-collection--query
                      '(:tags-all ("contact") :links-all ("team")))
                     (list member)))
      (should (equal (vulpea-ui-collection--query
                      '(:links-any ("x" "team")))
                     (list member))))))

(ert-deftest vulpea-ui-collection-test-query-links-self-outside-dblock ()
  "links:self has no meaning outside a dynamic block."
  (should-error (vulpea-ui-collection--query '(:links-all ("self")))
                :type 'user-error)
  (should-error (vulpea-ui-collection--query '(:links-any ("self")))
                :type 'user-error))

(ert-deftest vulpea-ui-collection-test-dblock-links-self ()
  "In a dynamic block, links:self means the note holding the block."
  (let (seen)
    (cl-letf (((symbol-function 'vulpea-ui-collection--query)
               (lambda (filter) (setq seen filter) nil)))
      (with-temp-buffer
        (org-mode)
        (insert ":PROPERTIES:\n:ID: file-id\n:END:\n#+title: Team\n\n"
                "* Members\n:PROPERTIES:\n:ID: team-id\n:END:\n"
                "#+BEGIN: vulpea-collection :query \"contact links:self\" :columns (title)\n"
                "#+END:\n")
        (goto-char (point-min))
        (search-forward "#+BEGIN")
        (org-dblock-update)
        (should (equal (plist-get seen :links-all) '("team-id"))))
      (with-temp-buffer
        (org-mode)
        (insert ":PROPERTIES:\n:ID: file-id\n:END:\n#+title: Team\n\n"
                "#+BEGIN: vulpea-collection :query \"links:x? links:self?\" :columns (title)\n"
                "#+END:\n")
        (goto-char (point-min))
        (search-forward "#+BEGIN")
        (org-dblock-update)
        (should (equal (plist-get seen :links-any) '("x" "file-id")))))))

(ert-deftest vulpea-ui-collection-test-dblock-links-self-without-id ()
  "links:self in a block outside any note is an error."
  (cl-letf (((symbol-function 'vulpea-ui-collection--query)
             (lambda (_filter) nil)))
    (with-temp-buffer
      (org-mode)
      (insert "#+BEGIN: vulpea-collection :query \"links:self\"\n#+END:\n")
      (goto-char (point-min))
      (should-error (org-dblock-update) :type 'user-error))))

(ert-deftest vulpea-ui-collection-test-filter-by-links ()
  "The links filter command adds the selected note's id."
  (let (installed)
    (cl-letf (((symbol-function 'vulpea-select)
               (lambda (&rest _)
                 (vulpea-ui-test--collection-note :id "team")))
              ((symbol-function 'vulpea-ui-collection--set-filter)
               (lambda (filter) (setq installed filter))))
      (with-temp-buffer
        (setq-local vulpea-ui-collection--view
                    '(:name "t" :filter (:links-all ("a"))))
        (vulpea-ui-collection-filter-by-links)
        (should (equal installed '(:links-all ("a" "team"))))))))

(provide 'vulpea-ui-test)
;;; vulpea-ui-test.el ends here
