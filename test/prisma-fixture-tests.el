;;; prisma-fixture-tests.el --- Convert, edit and commit tests -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;; Round trips through a mirror buffer: convert the source, edit the
;; mirror, commit, check the source.  Properties edit generated documents;
;; fixtures pin edits the properties do not make.
;;
;;; Code:

(require 'buttercup)
(require 'test-check)
(require 'prisma)
(require 'prisma-model)
(require 'prisma-md)
(require 'prisma-org)
(require 'prisma-test-gen)

;;;; Test runner

(defun prisma-fixture--commit (source-mode source-text edit-fn)
  "Convert SOURCE-TEXT in SOURCE-MODE, call EDIT-FN in the mirror, commit.
Return the source text after the commit."
  (let ((source-buf (generate-new-buffer " *fixture-src*")))
    (unwind-protect
        (progn
          (with-current-buffer source-buf
            (insert source-text)
            (funcall source-mode)
            (goto-char (point-min)))
          (with-current-buffer (with-current-buffer source-buf (prisma-convert))
            (funcall edit-fn)
            (prisma-commit))
          (with-current-buffer source-buf
            (buffer-substring-no-properties (point-min) (point-max))))
      (when (buffer-live-p source-buf)
        (kill-buffer source-buf))
      (dolist (buf (buffer-list))
        (when (string-prefix-p "*prisma:" (buffer-name buf))
          (let ((kill-buffer-query-functions nil)
                (prisma--skip-kill-confirm t))
            (kill-buffer buf)))))))

(defun prisma-fixture--run (source-mode source-text edits)
  "Commit SOURCE-TEXT in SOURCE-MODE after EDITS to its mirror.
EDITS is a list of (SEARCH . REPLACE) pairs; replacing keeps the text
properties around the match."
  (prisma-fixture--commit
   source-mode source-text
   (lambda ()
     (let ((case-fold-search nil))
       (dolist (edit edits)
         (goto-char (point-min))
         (unless (search-forward (car edit) nil t)
           (error "Fixture edit: could not find %S in mirror" (car edit)))
         (replace-match (cdr edit) t t))))))

(defun prisma-fixture--mode (format)
  "Return the major mode of FORMAT."
  (if (eq format 'org) #'org-mode #'markdown-mode))

(defun prisma-fixture--source (format doc separators trailing)
  "Return the blocks of DOC in FORMAT joined by SEPARATORS, then TRAILING.
SEPARATORS is a vector, used in turn."
  (let ((blocks (mapcar (lambda (node) (prisma-render-node format node))
                        (prisma-model-children doc))))
    (concat (car blocks)
            (apply #'concat (seq-map-indexed
                             (lambda (block i)
                               (concat (aref separators (mod i (length separators))) block))
                             (cdr blocks)))
            trailing)))

(defun prisma-fixture--once-words (text)
  "Return the generated words that occur exactly once in TEXT."
  (seq-filter (lambda (word) (= 2 (length (split-string text (regexp-quote word)))))
              prisma-test-gen-words))

(defun prisma-fixture--in-order-p (text pieces)
  "Return non-nil when PIECES occur in TEXT in order, without overlap."
  (seq-reduce (lambda (pos piece)
                (when-let* ((pos)
                            (at (string-search piece text pos)))
                  (+ at (length piece))))
              pieces 0))

(defun prisma-fixture--node-region (idx)
  "Return (START . END) of the mirror text of source node IDX."
  (save-excursion
    (goto-char (point-min))
    (when-let* ((match (text-property-search-forward 'prisma-node-idx idx t)))
      (cons (prop-match-beginning match) (prop-match-end match)))))

;;;; Properties

(describe "Fixtures: edits in generated documents"

  (it "change exactly the edited words in the source"
    (tc/checking "edit words" (:num-tests 100 :seed 42)
        [doc prisma-test-gen-document
         format (gen/elements '(markdown org))
         separators (gen/vector (gen/elements '("\n\n" "\n\n\n" "\n\n\n\n")) 1 3)
         trailing (gen/elements '("" "\n"))
         picks (gen/vector gen/nat 1 3)]
      (let* ((source (prisma-fixture--source format doc separators trailing))
             (words (prisma-fixture--once-words source))
             (edits (when words
                      (mapcar (lambda (word) (cons word (upcase word)))
                              (seq-uniq (mapcar (lambda (i) (nth (mod i (length words)) words))
                                                picks))))))
        (when edits
          (expect (prisma-fixture--run (prisma-fixture--mode format) source edits)
                  :to-equal (seq-reduce (lambda (text edit)
                                          (string-replace (car edit) (cdr edit) text))
                                        edits source))))))

  (it "add a paragraph inserted after any block and keep every block"
    (tc/checking "insert paragraph" (:num-tests 100 :seed 42)
        [doc prisma-test-gen-document
         format (gen/elements '(markdown org))
         trailing (gen/elements '("" "\n"))
         k gen/nat]
      (when-let* ((blocks (mapcar (lambda (node) (prisma-render-node format node))
                                  (prisma-model-children doc))))
        (let* ((k (mod k (length blocks)))
               (source (prisma-fixture--source format doc ["\n\n"] trailing))
               (result (prisma-fixture--commit
                        (prisma-fixture--mode format) source
                        (lambda ()
                          (goto-char (cdr (prisma-fixture--node-region k)))
                          (insert "\n\nzz new")))))
          (expect (prisma-fixture--in-order-p
                   result (append (seq-take blocks (1+ k)) '("zz new") (seq-drop blocks (1+ k))))
                  :to-be-truthy)
          (expect (string-suffix-p "\n" result) :to-be (string-suffix-p "\n" source))))))

  (it "drop a deleted block and keep the others byte for byte"
    ;; An Org source is left out: in its Markdown mirror a deletion can put
    ;; two lists side by side, which Markdown reads as one list.
    (tc/checking "delete block" (:num-tests 100 :seed 42)
        [doc prisma-test-gen-document
         trailing (gen/elements '("" "\n"))
         k gen/nat]
      (let ((blocks (mapcar (lambda (node) (prisma-render-node 'markdown node))
                            (prisma-model-children doc))))
        (when (cdr blocks)
          (let* ((k (mod k (length blocks)))
                 (source (prisma-fixture--source 'markdown doc ["\n\n"] trailing))
                 (result (prisma-fixture--commit
                          #'markdown-mode source
                          (lambda ()
                            (pcase-let ((`(,beg . ,end) (prisma-fixture--node-region k)))
                              (if (= k 0)
                                  (delete-region beg (min (point-max) (+ end 2)))
                                (delete-region (- beg 2) end)))))))
            (expect (prisma-fixture--in-order-p
                     result (append (seq-take blocks k) (seq-drop blocks (1+ k))))
                    :to-be-truthy)
            (expect result :not :to-equal source)
            (expect (string-suffix-p "\n" result) :to-be (string-suffix-p "\n" source))))))))

;;;; MD -> Org -> MD fixtures

(defvar prisma-fixture--md-to-org
  '((:name "edit: code block language"
     :source "```python\nx = 1\n```"
     :edits (("#+begin_src python" . "#+begin_src ruby"))
     :expected "```ruby\nx = 1\n```")

    (:name "edit: header cell"
     :source "| Test | Operation |\n|------|-----------|\n| A1 | edit |"
     :edits (("Operation" . "Action"))
     :expected "| Test | Action |\n|------|--------|\n| A1 | edit |")

    (:name "edge: empty code block"
     :source "```\n```"
     :edits (("#+begin_src " . "#+begin_src \nadded"))
     :expected "```\nadded\n```")

    (:name "edge: new block keeps YAML front matter"
     :source "---\ntitle: x\n---\n\n# Hi\n\nText"
     :edits (("Text" . "Text\n\nMore"))
     :expected "---\ntitle: x\n---\n\n# Hi\n\nText\n\nMore")

    (:name "edge: new block keeps the final newline"
     :source "pim\n"
     :edits (("pim" . "pim\n\nzz new"))
     :expected "pim\n\nzz new\n"))

  "Fixture cases for MD -> Org -> MD round-trip testing.
Each entry is a plist with :name, :source, :edits and :expected.")

;;;; Org -> MD -> Org fixtures

(defvar prisma-fixture--org-to-md
  '((:name "edit: code block language"
     :source "#+begin_src python\nx = 1\n#+end_src"
     :edits (("```python" . "```ruby"))
     :expected "#+begin_src ruby\nx = 1\n#+end_src")

    (:name "edit: Org markup line added to code block"
     :source "#+begin_src org\n,* TODO x\n,#+end_src\n#+end_src"
     :edits (("#+end_src\n```" . "#+end_src\n* added\n```"))
     :expected "#+begin_src org\n,* TODO x\n,#+end_src\n,* added\n#+end_src"))

  "Fixture cases for Org -> MD -> Org round-trip testing.")

(describe "Fixtures: MD -> Org -> MD"

  (dolist (case prisma-fixture--md-to-org)
    (let ((source (plist-get case :source))
          (edits (plist-get case :edits))
          (expected (plist-get case :expected)))
      (it (plist-get case :name)
        (expect (prisma-fixture--run #'markdown-mode source edits)
                :to-equal expected)))))

(describe "Fixtures: Org -> MD -> Org"

  (dolist (case prisma-fixture--org-to-md)
    (let ((source (plist-get case :source))
          (edits (plist-get case :edits))
          (expected (plist-get case :expected)))
      (it (plist-get case :name)
        (expect (prisma-fixture--run #'org-mode source edits)
                :to-equal expected)))))

;;;; Rearrangement fixtures (require text property preservation)

(defvar prisma-fixture--rearrangements
  '((:name "B1: metaup step 2 before step 1"
     :source "# Guide\n\n## Steps\n\n### Step 1\n\nDo first thing\n\n### Step 2\n\nDo second thing"
     :target-line "*** Step 2"
     :operation metaup
     :verify (lambda (result)
               (let ((s2 (string-match "Step 2" result))
                     (s1 (string-match "Step 1" result)))
                 (and s2 s1 (< s2 s1)
                      (string-match "Do first thing" result)
                      (string-match "Do second thing" result)))))

    (:name "B2: metaup step 3 before step 2"
     :source "# Guide\n\n### Step 1\n\nFirst\n\n### Step 2\n\nSecond\n\n### Step 3\n\nThird"
     :target-line "*** Step 3"
     :operation metaup
     :verify (lambda (result)
               (let ((s3 (string-match "Step 3" result))
                     (s2 (string-match "Step 2" result)))
                 (and s3 s2 (< s3 s2)
                      (string-match "Third" result)))))

    (:name "B3: metadown step 1 after step 2"
     :source "# Guide\n\n### Step 1\n\nFirst\n\n### Step 2\n\nSecond"
     :target-line "*** Step 1"
     :operation metadown
     :verify (lambda (result)
               (let ((s1 (string-match "Step 1" result))
                     (s2 (string-match "Step 2" result)))
                 (and s1 s2 (> s1 s2)
                      (string-match "First" result)
                      (string-match "Second" result)))))

    (:name "B4: metaup h2 section"
     :source "# Project\n\n## Installation\n\nInstall steps\n\n## Usage\n\nUsage info"
     :target-line "** Usage"
     :operation metaup
     :verify (lambda (result)
               (let ((usage (string-match "Usage" result))
                     (install (string-match "Installation" result)))
                 (and usage install (< usage install)))))

    (:name "B5: metaup troubleshooting before architecture"
     :source "# Docs\n\n## Architecture\n\nArch details\n\n## Troubleshooting\n\nTrouble details"
     :target-line "** Troubleshooting"
     :operation metaup
     :verify (lambda (result)
               (let ((trouble (string-match "Troubleshooting" result))
                     (arch (string-match "Architecture" result)))
                 (and trouble arch (< trouble arch)))))

    (:name "B6: metadown installation after configuration"
     :source "# Docs\n\n## Installation\n\nInstall info\n\n## Configuration\n\nConfig info"
     :target-line "** Installation"
     :operation metadown
     :verify (lambda (result)
               (let ((install (string-match "Installation" result))
                     (config (string-match "Configuration" result)))
                 (and install config (> install config)))))

    ;; An unescaped `* TODO x' in the mirror is a sibling heading of `* Beta'.
    (:name "B7: metaup past a code block holding an Org heading"
     :source "# Alpha\n\n```org\n* TODO x\n```\n\n# Beta\n\nBeta text"
     :target-line "* Beta"
     :operation metaup
     :verify (lambda (result)
               (equal result
                      "# Beta\n\nBeta text\n\n# Alpha\n\n```org\n* TODO x\n```"))))

  "Rearrangement test cases requiring org-metaup/metadown.")


(defun prisma-fixture--run-rearrangement (case)
  "Run a rearrangement fixture CASE."
  (prisma-fixture--commit
   #'markdown-mode (plist-get case :source)
   (lambda ()
     (goto-char (point-min))
     (unless (search-forward (plist-get case :target-line) nil t)
       (error "Cannot find target line %S" (plist-get case :target-line)))
     (beginning-of-line)
     (pcase (plist-get case :operation)
       ('metaup (org-metaup))
       ('metadown (org-metadown))))))

(describe "Fixtures: Rearrangements"

  (dolist (case prisma-fixture--rearrangements)
    (let ((name (plist-get case :name))
          (verify-fn (plist-get case :verify)))
      (it name
        (let ((result (prisma-fixture--run-rearrangement case)))
          (expect (funcall verify-fn result) :to-be-truthy))))))

;;;; Edge case tests (programmatic)

(describe "Edge cases"

  (it "no-change commit: returns to source cleanly"
    (expect (prisma-fixture--commit #'markdown-mode "# Hello\n\nWorld" #'ignore)
            :to-equal "# Hello\n\nWorld"))

  (it "a short new paragraph in a long document reaches the source"
    (let ((source (mapconcat (lambda (i) (format "Paragraph %d with some words in it." i))
                             (number-sequence 1 12) "\n\n")))
      (expect (prisma-fixture--run #'markdown-mode source
                                   '(("Paragraph 1 with some words in it."
                                      . "Paragraph 1 with some words in it.\n\nNew para")))
              :to-equal (string-replace "Paragraph 1 with some words in it."
                                        "Paragraph 1 with some words in it.\n\nNew para"
                                        source))))

  (it "region conversion: edits only affect region"
    (let ((source-buf (generate-new-buffer " *fixture-src*")))
      (unwind-protect
          (progn
            (with-current-buffer source-buf
              (insert "# Keep This\n\n## Convert This\n\nOld text\n\n# Keep That")
              (markdown-mode)
              ;; Select just the "## Convert This\n\nOld text" region
              (goto-char (point-min))
              (search-forward "## Convert")
              (beginning-of-line)
              (set-mark (point))
              (search-forward "Old text")
              (end-of-line)
              (activate-mark))
            (let ((mirror-buf (with-current-buffer source-buf
                                (prisma-convert))))
              (with-current-buffer mirror-buf
                (goto-char (point-min))
                (search-forward "Old text")
                (replace-match "New text" t t)
                (prisma-commit)))
            (let ((result (with-current-buffer source-buf
                            (buffer-substring-no-properties
                             (point-min) (point-max)))))
              (expect result :to-match "# Keep This")
              (expect result :to-match "New text")
              (expect result :to-match "# Keep That")))
        (when (buffer-live-p source-buf)
          (kill-buffer source-buf))
        (dolist (buf (buffer-list))
          (when (string-prefix-p "*prisma:" (buffer-name buf))
            (let ((kill-buffer-query-functions nil)
                  (prisma--skip-kill-confirm t))
              (kill-buffer buf))))))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
;;; prisma-fixture-tests.el ends here
