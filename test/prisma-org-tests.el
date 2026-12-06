;;; prisma-org-tests.el --- Org parser and conversion tests -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Tests for the Org parser and renderer.  Properties check generated
;;  documents and text; examples pin the syntax and each bug they found.
;;
;;; Code:

(require 'buttercup)
(require 'test-check)
(require 'prisma)
(require 'prisma-model)
(require 'prisma-org)
(require 'prisma-test-gen)

(defun prisma-test-org->md (org)
  "Parse ORG text, render to Markdown."
  (prisma-render 'markdown (prisma-parse 'org org)))

(defun prisma-test-org-roundtrip (org)
  "Parse ORG, render back to Org."
  (prisma-render 'org (prisma-parse 'org org)))

(defun prisma-test-org-types (org)
  "Return the types of the top-level nodes of ORG."
  (mapcar #'prisma-model-type (prisma-model-children (prisma-parse 'org org))))

(defconst prisma-test-org-code-body
  (gen/fmap (lambda (lines)
              (mapconcat (lambda (pieces) (concat (apply #'concat pieces) "\n")) lines ""))
            (gen/vector (gen/list (gen/elements [" " "\t" "," "*" "#" "+" "#+" "a" "-"]))
                        0 5))
  "Generator of code block bodies whose lines mix commas, stars and #+.")

(describe "Org syntax"

  (dolist (row prisma-test-syntax)
    (let ((org (nth 1 row))
          (md (nth 2 row)))
      (it (format "writes the Markdown of: %s" (car row))
        (expect (prisma-test-org->md org) :to-equal md))))

  (it "writes verbatim as Markdown code"
    (expect (prisma-test-org->md "=verb=") :to-equal "`verb`"))

  (it "writes one Markdown separator row for a table with many hlines, or none"
    (expect (prisma-test-org->md "| A | B |\n|---+---|\n| 1 | 2 |\n|---+---|\n| 3 | 4 |\n")
            :to-equal "| A | B |\n|---|---|\n| 1 | 2 |\n| 3 | 4 |")
    (expect (prisma-test-org->md "| A | B |\n| 1 | 2 |\n")
            :to-equal "| A | B |\n|---|---|\n| 1 | 2 |"))

  (it "reads an hline with | joiners"
    (expect (mapcar #'prisma-model-type
                    (prisma-model-children
                     (car (prisma-model-children
                           (prisma-parse 'org "| A | B |\n|---|---|\n| 1 | 2 |\n")))))
            :to-equal '(table-row table-separator table-row))))

(describe "Org documents"

  (it "read back as the documents they were written from"
    (tc/checking "org document" (:num-tests 200 :seed 42)
        [doc prisma-test-gen-document]
      (expect (prisma-test-gen-shape (prisma-parse 'org (prisma-render 'org doc)) t)
              :to-equal (prisma-test-gen-shape doc t))))

  (it "keep the paragraphs of a quote apart"
    (let ((org "#+begin_quote\na\n\nb\n#+end_quote"))
      (expect (mapcar #'prisma-model-type
                      (prisma-model-children
                       (car (prisma-model-children (prisma-parse 'org org)))))
              :to-equal '(paragraph paragraph))
      (expect (prisma-test-org-roundtrip org) :to-equal org)
      (expect (prisma-test-org->md org) :to-equal "> a\n>\n> b")))

  (it "keep a quote inside a quote"
    (let ((org "#+begin_quote\n#+begin_quote\nx\n#+end_quote\n#+end_quote"))
      (expect (prisma-test-org-types org) :to-equal '(blockquote))
      (expect (prisma-test-org-roundtrip org) :to-equal org)))

  (it "write an empty code block without a blank line"
    (expect (prisma-test-org->md "#+begin_src elisp\n#+end_src\n")
            :to-equal "```elisp\n```")
    (expect (prisma-test-org-roundtrip "#+begin_src elisp\n#+end_src\n")
            :to-equal "#+begin_src elisp\n#+end_src")))

(describe "Org text of any shape"

  (it "parses without an error and settles after one render"
    (tc/checking "org text" (:num-tests 300 :seed 42)
        [text prisma-test-gen-noise]
      (let* ((children (prisma-model-children (prisma-parse 'org text)))
             (once (prisma-test-org-roundtrip text)))
        (dolist (child children)
          (expect (<= 0 (prisma-model-start child) (prisma-model-end child) (length text))
                  :to-be-truthy))
        (expect (prisma-test-org-roundtrip once) :to-equal once))))

  (it "reads a block it has no node for, or a stray end line, as a paragraph"
    (expect (prisma-test-org-roundtrip "#+begin_example\nx\n#+end_example\n")
            :to-equal "#+begin_example\nx\n#+end_example")
    (expect (prisma-test-org-types "#+end_src\n") :to-equal '(paragraph)))

  (it "reads the text after the last pipe of a row as a cell"
    (expect (prisma-test-org-roundtrip "| a | b") :to-equal "| a | b |")
    (expect (prisma-test-org-roundtrip "|") :to-equal "|   |"))

  (it "writes a pipe in a cell escaped"
    (expect (prisma-test-org-roundtrip "| a \\| b |") :to-equal "| a \\| b |")))

(describe "Org tables"

  (it "line up their rows"
    (tc/checking "org table" (:num-tests 200 :seed 42)
        [table prisma-test-gen-table]
      (let ((lines (split-string (prisma-render 'org (prisma-model-document :children (list table)))
                                 "\n")))
        (expect (length (seq-uniq (mapcar #'string-width lines))) :to-equal 1)))))

(describe "Org code-block escaping"

  (it "puts a comma before body lines Org would read as markup"
    (let ((ast (prisma-model-document
                :children (list (prisma-model-code-block
                                 :language "org"
                                 :body "* x\n  #+end_src\n,* y\n#c\nplain\n")))))
      (expect (prisma-render 'org ast)
              :to-equal
              "#+begin_src org\n,* x\n  ,#+end_src\n,,* y\n#c\nplain\n#+end_src")))

  (it "drops one comma from each escaped line on parse"
    (let* ((ast (prisma-parse
                 'org
                 "#+begin_src org\n,* x\n  ,#+end_src\n,,* y\n#c\nplain\n#+end_src\n"))
           (cb (car (prisma-model-children ast))))
      (expect (prisma-model-prop cb :body)
              :to-equal "* x\n  #+end_src\n,* y\n#c\nplain\n")))

  (it "escapes and unescapes as org-src does"
    (require 'org-src)
    (tc/checking "org escaping" (:num-tests 300 :seed 42)
        [body prisma-test-org-code-body]
      (expect (prisma-org--escape-code body) :to-equal (org-escape-code-in-string body))
      (expect (prisma-org--unescape-code body) :to-equal (org-unescape-code-in-string body))
      (expect (prisma-org--unescape-code (prisma-org--escape-code body)) :to-equal body))))

(provide 'prisma-org-tests)

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
;;; prisma-org-tests.el ends here
