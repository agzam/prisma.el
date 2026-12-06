;;; prisma-isolation-tests.el --- Structural edit tests -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;; Structural edits in the mirror that the properties in
;; prisma-fixture-tests.el do not make: moving sections, inserting a
;; heading or text at the start, merging and splitting nodes.
;;
;;; Code:

(require 'buttercup)
(require 'prisma)
(require 'prisma-md)
(require 'prisma-org)

(defun prisma-iso--run (source-mode source-text edit-fn)
  "Create source in SOURCE-MODE, convert, apply EDIT-FN in mirror, commit.
EDIT-FN is called with no args in the mirror buffer (nil = no edits).
Returns the source buffer text after commit."
  (let ((source-buf (generate-new-buffer " *iso-src*"))
        result)
    (unwind-protect
        (progn
          (with-current-buffer source-buf
            (insert source-text)
            (funcall source-mode)
            (goto-char (point-min)))
          (let ((mirror-buf (with-current-buffer source-buf
                              (prisma-convert))))
            (with-current-buffer mirror-buf
              (when edit-fn (funcall edit-fn))
              (prisma-commit))
            (setq result (with-current-buffer source-buf
                           (buffer-substring-no-properties
                            (point-min) (point-max))))))
      (when (buffer-live-p source-buf)
        (kill-buffer source-buf))
      (dolist (buf (buffer-list))
        (when (string-prefix-p "*prisma:" (buffer-name buf))
          (let ((kill-buffer-query-functions nil)
                (prisma--skip-kill-confirm t))
            (kill-buffer buf)))))
    result))

(defun prisma-iso--replace (&rest pairs)
  "Return an edit function that applies search-replace PAIRS in the mirror.
Each element is (SEARCH . REPLACEMENT)."
  (lambda ()
    (let ((case-fold-search nil))
      (dolist (pair pairs)
        (goto-char (point-min))
        (unless (search-forward (car pair) nil t)
          (error "Edit: cannot find %S in mirror buffer" (car pair)))
        (replace-match (cdr pair) t t)))))

(defun prisma-iso--split-blocks (text)
  "Split TEXT into top-level blocks at blank-line boundaries."
  (split-string text "\n\n"))

(defun prisma-iso--count-block-changes (source result)
  "Count blocks that differ between SOURCE and RESULT.
Both must have the same block count (non-structural edits)."
  (let ((sb (prisma-iso--split-blocks source))
        (rb (prisma-iso--split-blocks result))
        (n 0))
    (unless (= (length sb) (length rb))
      (error "Block count changed: %d -> %d" (length sb) (length rb)))
    (cl-mapc (lambda (s r) (unless (string= s r) (cl-incf n))) sb rb)
    n))

(defun prisma-iso--changed-block-indices (source result)
  "Return 0-based indices of blocks that differ between SOURCE and RESULT."
  (let ((sb (prisma-iso--split-blocks source))
        (rb (prisma-iso--split-blocks result))
        indices)
    (cl-loop for i from 0
             for s in sb
             for r in rb
             unless (string= s r)
             do (push i indices))
    (nreverse indices)))

(defun prisma-iso--blocks-at (text indices)
  "Extract blocks at 0-based INDICES from TEXT."
  (let ((blocks (prisma-iso--split-blocks text)))
    (mapcar (lambda (i) (nth i blocks)) indices)))


;;;; ================================================================
;;;; 3. STRUCTURAL CHANGES: REORDERING
;;;; ================================================================

(describe "Structural: reordering"

  (it "swapping two adjacent sections preserves uninvolved blocks"
    (let* ((src "# Guide\n\n## Step One\n\nDo the first\n\n## Step Two\n\nDo the second\n\n## Step Three\n\nDo the third")
           (res (prisma-iso--run
                 #'markdown-mode src
                 (lambda ()
                   (goto-char (point-min))
                   (search-forward "** Step Two")
                   (beginning-of-line)
                   (org-metaup)))))
      ;; Step Two now before Step One
      (expect (string-match-p "Step Two" res) :to-be-truthy)
      (expect (string-match-p "Step One" res) :to-be-truthy)
      (expect (< (string-match "Step Two" res)
                 (string-match "Step One" res))
              :to-be-truthy)
      ;; Uninvolved blocks preserved at same positions
      (expect (prisma-iso--blocks-at res '(0))
              :to-equal (prisma-iso--blocks-at src '(0)))
      (expect (prisma-iso--blocks-at res '(5 6))
              :to-equal (prisma-iso--blocks-at src '(5 6)))
      ;; All original content present
      (expect (string-match-p "Do the first" res) :to-be-truthy)
      (expect (string-match-p "Do the second" res) :to-be-truthy)
      (expect (string-match-p "Do the third" res) :to-be-truthy)))

  (it "reordering preserves content of moved sections byte-identically"
    (let* ((src "# Guide\n\n## Step One\n\nDo the first\n\n## Step Two\n\nDo the second\n\n## Step Three\n\nDo the third")
           (res (prisma-iso--run
                 #'markdown-mode src
                 (lambda ()
                   (goto-char (point-min))
                   (search-forward "** Step Two")
                   (beginning-of-line)
                   (org-metaup))))
           (src-blocks (prisma-iso--split-blocks src))
           (res-blocks (prisma-iso--split-blocks res)))
      ;; Source blocks 1,2 (Step One + body) appear in result at 3,4
      (expect (nth 3 res-blocks) :to-equal (nth 1 src-blocks))
      (expect (nth 4 res-blocks) :to-equal (nth 2 src-blocks))
      ;; Source blocks 3,4 (Step Two + body) appear in result at 1,2
      (expect (nth 1 res-blocks) :to-equal (nth 3 src-blocks))
      (expect (nth 2 res-blocks) :to-equal (nth 4 src-blocks))))

  (it "reorder + edit: swap two nodes AND edit a third"
    (let* ((src "# Guide\n\n## Step One\n\nDo the first\n\n## Step Two\n\nDo the second\n\n## Step Three\n\nDo the third")
           (res (prisma-iso--run
                 #'markdown-mode src
                 (lambda ()
                   ;; Reorder: move Step Two before Step One
                   (goto-char (point-min))
                   (search-forward "** Step Two")
                   (beginning-of-line)
                   (org-metaup)
                   ;; Edit: change Step Three content
                   (goto-char (point-min))
                   (search-forward "Do the third")
                   (replace-match "Do the third modified" t t)))))
      ;; Step Two before Step One
      (expect (< (string-match "Step Two" res)
                 (string-match "Step One" res))
              :to-be-truthy)
      ;; Edit applied
      (expect (string-match-p "Do the third modified" res) :to-be-truthy)
      ;; Guide heading preserved
      (expect (prisma-iso--blocks-at res '(0))
              :to-equal (list "# Guide"))))

  (it "Org source: swapping sections preserves uninvolved blocks"
    (let* ((src "* Guide\n\n** Step One\n\nDo the first\n\n** Step Two\n\nDo the second\n\n** Step Three\n\nDo the third")
           (res (prisma-iso--run
                 #'org-mode src
                 (lambda ()
                   ;; Mirror is MD. Reorder via cut/paste.
                   (let* ((s2-start (progn (goto-char (point-min))
                                           (search-forward "## Step Two")
                                           (beginning-of-line) (point)))
                          (s2-end (progn (search-forward "Do the second")
                                        (end-of-line) (point)))
                          (s2-text (buffer-substring s2-start s2-end)))
                     ;; Delete Step Two section (include preceding blank line)
                     (delete-region (- s2-start 2) s2-end)
                     ;; Insert before Step One
                     (goto-char (point-min))
                     (search-forward "## Step One")
                     (beginning-of-line)
                     (insert s2-text "\n\n"))))))
      ;; Step Two before Step One
      (expect (< (string-match "Step Two" res)
                 (string-match "Step One" res))
              :to-be-truthy)
      ;; Uninvolved blocks preserved
      (expect (prisma-iso--blocks-at res '(0))
              :to-equal (list "* Guide"))
      (expect (string-match-p "Do the third" res) :to-be-truthy))))

;;;; ================================================================
;;;; 4. STRUCTURAL CHANGES: INSERTION & DELETION
;;;; ================================================================

(describe "Structural: node insertion"

  (it "inserting new heading creates correct MD syntax"
    (let* ((src "# Main\n\nSome content\n\nMore content")
           (res (prisma-iso--run
                 #'markdown-mode src
                 (lambda ()
                   (goto-char (point-min))
                   (search-forward "Some content")
                   (end-of-line)
                   (insert "\n\n** New Section")))))
      (expect res :to-equal
              "# Main\n\nSome content\n\n## New Section\n\nMore content")
      ;; Original blocks preserved
      (expect (string-match-p "# Main" res) :to-be-truthy)
      (expect (string-match-p "Some content" res) :to-be-truthy)
      (expect (string-match-p "More content" res) :to-be-truthy))))

(describe "Structural: node deletion"

  (it "deleting in Org source doc preserves surrounding blocks"
    (let* ((src "* Heading\n\nParagraph one\n\nParagraph two\n\nParagraph three")
           (res (prisma-iso--run
                 #'org-mode src
                 (lambda ()
                   (goto-char (point-min))
                   (search-forward "\n\nParagraph two")
                   (replace-match "" t t)))))
      (expect res :to-equal
              "* Heading\n\nParagraph one\n\nParagraph three"))))

;;;; ================================================================
;;;; 5. BOUNDARY-CROSSING AND EDGE CASES
;;;; ================================================================

(describe "Boundary: editing at buffer extremes"

  (it "inserting text at the very beginning of the buffer"
    (let* ((src "# Heading\n\nContent here")
           (res (prisma-iso--run
                 #'markdown-mode src
                 (lambda ()
                   (goto-char (point-min))
                   (insert "Prepended text\n\n")))))
      (expect res :to-equal
              "Prepended text\n\n# Heading\n\nContent here")
      ;; Original blocks preserved
      (expect (string-match-p "# Heading" res) :to-be-truthy)
      (expect (string-match-p "Content here" res) :to-be-truthy))))

(describe "Boundary: merging and splitting nodes"

  (it "merging two paragraphs by deleting blank line"
    (let* ((src "# Heading\n\nParagraph one\n\nParagraph two\n\nParagraph three")
           (res (prisma-iso--run
                 #'markdown-mode src
                 (lambda ()
                   (goto-char (point-min))
                   (search-forward "Paragraph one\n\nParagraph two")
                   (replace-match "Paragraph one\nParagraph two" t t)))))
      (expect res :to-equal
              "# Heading\n\nParagraph one\nParagraph two\n\nParagraph three")
      ;; Heading and third paragraph preserved
      (expect (nth 0 (prisma-iso--split-blocks res))
              :to-equal "# Heading")
      (expect (nth 2 (prisma-iso--split-blocks res))
              :to-equal "Paragraph three")))

  (it "splitting a paragraph by inserting a heading"
    (let* ((src "# Main\n\nFirst part. Second part.\n\nFinal paragraph")
           (res (prisma-iso--run
                 #'markdown-mode src
                 (lambda ()
                   (goto-char (point-min))
                   (search-forward "First part. Second part.")
                   (replace-match "First part.\n\n** New Section\n\nSecond part." t t)))))
      (expect res :to-equal
              "# Main\n\nFirst part.\n\n## New Section\n\nSecond part.\n\nFinal paragraph")
      ;; Surrounding blocks preserved
      (expect (nth 0 (prisma-iso--split-blocks res))
              :to-equal "# Main")
      (expect (car (last (prisma-iso--split-blocks res)))
              :to-equal "Final paragraph"))))

(describe "Boundary: line-count changes within a node"

  (it "adding lines to a paragraph preserves other blocks"
    (let* ((src "# Heading\n\nShort line\n\nAnother paragraph")
           (res (prisma-iso--run
                 #'markdown-mode src
                 (prisma-iso--replace
                  '("Short line" . "First line\nSecond line\nThird line")))))
      (expect res :to-equal
              "# Heading\n\nFirst line\nSecond line\nThird line\n\nAnother paragraph")
      (expect (prisma-iso--count-block-changes src res) :to-equal 1)
      (expect (prisma-iso--changed-block-indices src res) :to-equal '(1))))

  (it "adding lines to code block body preserves other blocks"
    (let* ((src "# Title\n\n```python\nline1\n```\n\nAfter code")
           (res (prisma-iso--run
                 #'markdown-mode src
                 (prisma-iso--replace '("line1" . "line1\nline2\nline3")))))
      (expect res :to-equal
              "# Title\n\n```python\nline1\nline2\nline3\n```\n\nAfter code")
      (expect (prisma-iso--count-block-changes src res) :to-equal 1)
      (expect (prisma-iso--changed-block-indices src res) :to-equal '(1)))))

;;; prisma-isolation-tests.el ends here
