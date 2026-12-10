;;; prisma-md-tests.el --- Markdown conversion tests -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Integration tests for Markdown <-> Org conversion.
;;  Requires tree-sitter markdown grammars.
;;
;;; Code:

(require 'buttercup)
(require 'test-check)
(require 'prisma)
(require 'prisma-md)
(require 'prisma-org)
(require 'prisma-yank)
(require 'prisma-test-gen)
(require 'prisma-test-spec)

(defun prisma-test-md->org (md)
  "Parse MD, render to Org, return string."
  (prisma-render 'org (prisma-parse 'markdown md)))

(defun prisma-test-md-first (md)
  "Return the first top-level node of MD."
  (car (prisma-model-children (prisma-parse 'markdown md))))

(defconst prisma-test-md-body
  (gen/fmap (lambda (lines)
              (mapconcat (lambda (pieces) (concat (apply #'concat pieces) "\n"))
                         lines ""))
            (gen/vector (gen/list (gen/elements ["a" " " "\t" "`" "``" "```" "````"
                                                 "~~~" "* " "#+end_src" "|"]))
                        0 6))
  "Generator of code block bodies whose lines mix text, spaces and fences.")

(describe "Markdown syntax"

  (dolist (row prisma-test-syntax)
    (let ((org (nth 1 row))
          (md (nth 2 row)))
      (it (format "writes the Org of: %s" (car row))
        (expect (prisma-test-md->org md) :to-equal org))))

  (it "reads table alignment markers"
    (expect (prisma-model-prop
             (prisma-test-md-first "| L | C | R | D |\n|:---|:---:|---:|---|\n| 1 | 2 | 3 | 4 |\n")
             :alignments)
            :to-equal '(:left :center :right :default)))

  (it "pads Org table columns to the widest cell"
    (expect (prisma-test-md->org "| Test | Operation | Status |
|------|-----------|--------|
| A1 | Edit word | DONE |
| A2 | Edit longer text | DONE |
")
            :to-equal "| Test | Operation        | Status |
|------+------------------+--------|
| A1   | Edit word        | DONE   |
| A2   | Edit longer text | DONE   |"))

  (it "reads an underlined heading"
    (expect (prisma-test-md->org "Title\n=====\n\nSub\n---\n") :to-equal "* Title\n\n** Sub"))

  (it "reads single and double tildes as strikethrough"
    (expect (prisma-test-md->org "~a~ and ~~b~~ and ~c *d* e~")
            :to-equal "+a+ and +b+ and +c /d/ e+"))

  (it "reads tildes around spaced text as text"
    (expect (prisma-test-md->org "~5 min ~10 min") :to-equal "~5 min ~10 min"))

  (it "keeps YAML front matter as text"
    (let ((node (prisma-test-md-first "---\ntitle: x\n---\n\n# Hi\n")))
      (expect (prisma-model-type node) :to-be 'passthrough)
      (expect (prisma-model-prop node :text) :to-equal "---\ntitle: x\n---")))

  (it "reads tildes that a space closes as text, though the grammar splits the run"
    (expect (prisma-test-md->org "~~a ~~") :to-equal "~~a ~~")
    (expect (prisma-test-md->org "~~a~~ ~a~") :to-equal "+a+ +a+"))

  (it "reads a hard line break as one"
    (expect (prisma-test-md->org "a  \nb") :to-equal "a\\\\\nb")
    (expect (prisma-test-md->org "a\\\nb") :to-equal "a\\\\\nb"))

  (it "unescapes a pipe of a cell inside a code span"
    (expect (prisma-test-md->org "| `a\\|b` |\n|---|\n") :to-equal "| ~a\\|b~ |\n|--------|")
    (expect (prisma-render 'markdown (prisma-parse 'org (prisma-test-md->org "| `a\\|b` |\n|---|\n")))
            :to-equal "| `a\\|b` |\n|--------|"))

  (it "keeps the whole info string of a code block"
    (expect (prisma-test-md->org "```R :results output\nx\n```")
            :to-equal "#+begin_src R :results output\nx\n#+end_src"))

  (it "keeps the lines of a list item that line up under its text"
    (expect (prisma-test-md->org "- a\n  b\n- c") :to-equal "- a\n  b\n- c")
    (expect (prisma-test-md->org "- a\nb") :to-equal "- a\n  b"))

  (it "keeps the nested lists of a list item"
    (expect (prisma-test-md->org "1. a `x`.\n   - b ([c](u)).\n   - d\n2. e\n   - f\n")
            :to-equal "1. a ~x~.\n   - b ([[u][c]]).\n   - d\n2. e\n   - f"))

  (it "keeps the blocks after the text of a list item"
    (expect (prisma-test-md->org (concat "- a\n\n  b\n\n  ```sh\n  x\n\n\n  y\n  ```\n\n"
                                         "  > q\n  > r\n\n  | h |\n  |---|\n  | 1 |\n- c\n"))
            :to-equal (concat "- a\n\n  b\n\n  #+begin_src sh\n  x\n\n\n  y\n  #+end_src\n\n"
                              "  #+begin_quote\n  q\n  r\n  #+end_quote\n\n  | h |\n  |---|\n  | 1 |\n- c")))

  (it "reads a list item that starts with a block"
    (expect (prisma-test-md->org "- - a\n  - b\n- ```\n  x\n  ```\n")
            :to-equal "-\n  - a\n  - b\n-\n  #+begin_src \n  x\n  #+end_src"))

  (it "keeps HTML blocks, link reference definitions and indented code"
    (expect (prisma-test-md->org "a\n\n<div>\nb\n</div>\n\n[r]: http://x\n\n    code\n        more\n")
            :to-equal "a\n\n<div>\nb\n</div>\n\n[r]: http://x\n\n#+begin_src \ncode\n    more\n#+end_src")
    (expect (prisma-test-md->org "> a\n>\n>     code\n")
            :to-equal "#+begin_quote\na\n\n#+begin_src \ncode\n#+end_src\n#+end_quote")
    (expect (prisma-render 'markdown (prisma-parse 'markdown "<div>\nb\n</div>\n\n[r]: http://x\n"))
            :to-equal "<div>\nb\n</div>\n\n[r]: http://x"))

  (it "keeps the text tree-sitter fails to parse"
    ;; The grammar reads this item as an error node around a and the div.
    (expect (prisma-test-md->org "- a\n\n  <div>\n  b\n  </div>\n\n      code\n- c\n")
            :to-equal "-\n  a\n\n  <div>\n  b\n  </div>\n\n  #+begin_src \n  code\n  #+end_src\n- c"))

  (it "writes a link or image with no destination or description"
    (dolist (md '("[a]()" "![a]()" "![](u)"))
      (expect (prisma-render 'markdown (prisma-parse 'markdown md)) :to-equal md))
    (expect (prisma-test-md->org "[a]()") :to-equal "[[][a]]")
    (expect (prisma-test-md->org "![a]()") :to-equal "![a]()")
    (expect (prisma-test-md->org "![](u)") :to-equal "![](u)"))

  (it "writes the alignment markers of a table"
    (expect (prisma-render 'markdown
                           (prisma-parse 'markdown "| L | C | R |\n|:---|:---:|---:|\n| 1 | 2 | 3 |\n"))
            :to-equal "| L | C | R |\n|:--|:-:|--:|\n| 1 | 2 | 3 |"))

  (it "reads a closing fence that ends the input after a leading newline"
    (expect (prisma-test-md->org "\n```\na\n```") :to-equal "#+begin_src \na\n#+end_src")))

(describe "Grammar guard"

  (it "signals an actionable error when grammars are missing"
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (_lang) nil)))
      (let ((err (condition-case e
                     (prisma-md-parse "# hi\n")
                   (user-error e))))
        (expect (car err) :to-be 'user-error)
        (expect (cadr err) :to-match "markdown, markdown-inline")
        (expect (cadr err) :to-match "prisma-md-install-grammars"))))

  (it "names only the missing grammar"
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (lang) (eq lang 'markdown))))
      (let ((err (condition-case e
                     (prisma-md-parse "# hi\n")
                   (user-error e))))
        (expect (car err) :to-be 'user-error)
        (expect (cadr err) :to-match "markdown-inline")
        (expect (cadr err) :not :to-match "markdown,"))))

  (it "parses normally when grammars are available"
    (expect (prisma-md-parse "# hi\n") :not :to-throw))

  (it "installs the missing grammars only, from their recipes"
    (let (installed)
      (cl-letf (((symbol-function 'treesit-language-available-p)
                 (lambda (lang) (eq lang 'markdown)))
                ((symbol-function 'treesit-install-language-grammar)
                 (lambda (lang)
                   (push (list lang (alist-get lang treesit-language-source-alist)) installed))))
        (spy-on 'message)
        (prisma-md-install-grammars)
        (expect installed :to-equal
                (list (list 'markdown-inline
                            (alist-get 'markdown-inline prisma-md--grammar-recipes))))
        (expect 'message :to-have-been-called-with "Prisma: markdown grammars ready")))))

(describe "Markdown contracts"

  (it "fences a code block body with the shortest run that closes only it"
    (stest/checking 'prisma-md--fence '(:spec-test-check/opts (:num-tests 200 :seed 42))))

  (it "writes the separator of a column for its alignment"
    (stest/checking 'prisma-md--alignment-dashes
                    '(:spec-test-check/opts (:num-tests 200 :seed 42)))))

(describe "Code fences"

  (it "keep any code block body through Markdown"
    (tc/checking "code block body" (:num-tests 300 :seed 42)
        [body prisma-test-md-body
         after gen/boolean]
      (let* ((blocks (cons (prisma-model-code-block :language "text" :body body)
                           (when after
                             (list (prisma-model-paragraph
                                    :children (list (prisma-model-text :value "after")))))))
             (md (prisma-render 'markdown (prisma-model-document :children blocks)))
             (parsed (prisma-model-children (prisma-parse 'markdown md))))
        (expect (length parsed) :to-equal (length blocks))
        (expect (prisma-model-prop (car parsed) :body) :to-equal body))))

  (it "keep a body line of three backticks inside the block"
    (let ((md (prisma-render 'markdown
                             (prisma-parse 'org "#+begin_src text\n```\n#+end_src\n"))))
      (expect md :to-equal "````text\n```\n````")
      (expect (prisma-model-prop (prisma-test-md-first md) :body) :to-equal "```\n")))

  (it "keep a last body line that only looks like a closing fence"
    (expect (prisma-model-prop (prisma-test-md-first "````markdown\n```elisp\n(foo)\n```\n````\n")
                               :body)
            :to-equal "```elisp\n(foo)\n```\n"))

  (it "end the body with a newline when a fence closes its last line"
    ;; Older builds of tree-sitter-markdown close the fence after a; 0.5.4 reads it as text.
    (expect (prisma-model-prop (prisma-test-md-first "```\na```\n") :body)
            :to-match "\\`a\\(?:```\\)?\n\\'"))

  (it "keep a blank body when the closing fence ends the input"
    (expect (prisma-model-prop (prisma-test-md-first "```text\n\n```") :body)
            :to-equal "\n"))

  (it "grow past a backtick run in the middle of a line"
    (expect (prisma-render 'markdown
                           (prisma-model-document
                            :children (list (prisma-model-code-block :language "text"
                                                                     :body "a```\n"))))
            :to-equal "````text\na```\n````")))

(describe "Markdown documents"

  (it "read back as the documents they were written from"
    (tc/checking "markdown document" (:num-tests 200 :seed 42)
        [doc prisma-test-gen-document]
      (expect (prisma-test-gen-shape (prisma-parse 'markdown (prisma-render 'markdown doc)))
              :to-equal (prisma-test-gen-shape doc))))

  (it "convert to the Org text of the same document, and back"
    (tc/checking "org and markdown" (:num-tests 200 :seed 42)
        [doc prisma-test-gen-document]
      (let ((org (prisma-render 'org doc))
            (md (prisma-render 'markdown doc)))
        (expect (prisma-render 'markdown (prisma-parse 'org org)) :to-equal md)
        (expect (prisma-test-md->org md) :to-equal org))))

  (it "keep a rule that ends the input without a newline"
    (expect (prisma-test-md->org "Above\n\n---") :to-equal "Above\n\n-----"))

  (it "leave the quote marker of a continued line out of the text"
    (expect (prisma-test-md->org "> a\n> b\n") :to-equal "#+begin_quote\na\nb\n#+end_quote")))

(describe "Markdown text of any shape"

  (it "parses without an error into model nodes inside the text"
    (tc/checking "markdown text" (:num-tests 300 :seed 42)
        [text prisma-test-gen-noise]
      (let* ((ast (prisma-parse 'markdown text))
             (children (prisma-model-children ast)))
        (prisma-test-md->org text)
        (expect ast :to-conform-to :prisma/node)
        (expect (prisma-test-spec-formats ast) :to-equal '(markdown))
        (expect (list (prisma-model-start ast) (prisma-model-end ast))
                :to-equal (list 0 (length text)))
        (dolist (child children)
          (expect (<= 0 (prisma-model-start child) (prisma-model-end child) (length text))
                  :to-be-truthy))
        (seq-mapn (lambda (node next)
                    (expect (<= (prisma-model-end node) (prisma-model-start next)) :to-be-truthy))
                  children (cdr children)))))

  (it "reads a single tilde pair around a character"
    (expect (prisma-test-md->org "~#~") :to-equal "+#+"))

  (it "keeps every word of the text in its Org, and in its Markdown again"
    (tc/checking "markdown words" (:num-tests 300 :seed 42)
        [text prisma-test-gen-noise]
      (let ((ast (prisma-parse 'markdown text)))
        (expect (prisma-test-gen-pims (prisma-render 'org ast))
                :to-equal (prisma-test-gen-pims text))
        (expect (prisma-test-gen-pims (prisma-render 'markdown ast))
                :to-equal (prisma-test-gen-pims text))))))

(describe "Markdown pasted into Org"

  (it "keeps the nested items of a list"
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (interprogram-cut-function nil)
          (interprogram-paste-function nil))
      (unwind-protect
          (progn
            (prisma-yank-mode 1)
            (with-temp-buffer
              (setq major-mode 'markdown-mode)
              (kill-new (copy-sequence "1. a\n   - b\n   - c\n2. d\n   - e\n")))
            (with-temp-buffer
              (setq major-mode 'org-mode)
              (insert-for-yank (current-kill 0))
              (expect (buffer-string) :to-equal "1. a\n   - b\n   - c\n2. d\n   - e")))
        (prisma-yank-mode -1)))))

(provide 'prisma-md-tests)

;; Local Variables:
;; read-symbol-shorthands: (("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
;;; prisma-md-tests.el ends here
