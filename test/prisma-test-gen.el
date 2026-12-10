;;; prisma-test-gen.el --- Document generators for property tests -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  test-check generators of model documents.  Both renderers write these
;;  documents in canonical form, so parsing that text must give it back.
;;
;;; Code:

(require 'test-check)
(require 'prisma-model)

(defconst prisma-test-gen-words
  '("pim" "dax" "lor" "vek" "suno" "tib" "quaz" "rym" "fej" "olk" "wix" "zep")
  "Words of generated text.  None occurs inside another word or in markup.")

(defconst prisma-test-gen-word (gen/elements prisma-test-gen-words))

(defconst prisma-test-gen-phrase
  (gen/fmap (lambda (words) (string-join words " "))
            (gen/vector prisma-test-gen-word 1 3)))

(defun prisma-test-gen--styled (constructor)
  "Return a generator of CONSTRUCTOR nodes around one text node."
  (gen/fmap (lambda (phrase)
              (funcall constructor :children (list (prisma-model-text :value phrase))))
            prisma-test-gen-phrase))

(defconst prisma-test-gen-inline-segment
  (gen/one-of
   [(gen/fmap (lambda (phrase) (prisma-model-text :value phrase)) prisma-test-gen-phrase)
    (prisma-test-gen--styled #'prisma-model-strong)
    (prisma-test-gen--styled #'prisma-model-emphasis)
    (prisma-test-gen--styled #'prisma-model-strike)
    (gen/fmap (lambda (phrase) (prisma-model-code :value phrase)) prisma-test-gen-phrase)
    (gen/let [target prisma-test-gen-word
              desc (gen/one-of [(gen/return nil) prisma-test-gen-phrase])]
      (prisma-model-link :url (concat "https://ex.org/" target)
                         :children (and desc (list (prisma-model-text :value desc)))))
    (gen/let [target prisma-test-gen-word
              alt prisma-test-gen-phrase]
      (prisma-model-image :url (concat "img/" target ".png") :alt alt))])
  "Generator of one inline node.")

(defconst prisma-test-gen-inline
  (gen/fmap (lambda (segments)
              ;; Org reads emphasis only next to whitespace or punctuation.
              (cdr (seq-mapcat (lambda (segment)
                                 (list (prisma-model-text :value " ") segment))
                               segments)))
            (gen/vector prisma-test-gen-inline-segment 1 3))
  "Generator of inline children: segments with a space between each two.")

(defconst prisma-test-gen-code-lines
  ["pim dax" "" "\t(lor)" "    vek" "* tib" ",* quaz" "#+end_src" "#+begin_src olk"
   "```" "````" " ```" "~~~" "- rym" "| fej |"]
  "Lines of generated code block bodies, among them Org markup and fences.")

(defconst prisma-test-gen-table
  (gen/let [ncols (gen/choose 1 3)
            ;; tree-sitter-markdown misreads a row of empty cells after another
            ;; row, so the first cell of each row holds text.
            rows (gen/vector (gen/fmap (pcase-lambda (`[,first ,rest]) (cons first (append rest nil)))
                                       (gen/tuple prisma-test-gen-inline
                                                  (gen/vector (gen/one-of
                                                               [(gen/return nil)
                                                                prisma-test-gen-inline
                                                                (gen/return
                                                                 (list (prisma-model-text :value "a|b")))
                                                                (gen/return
                                                                 (list (prisma-model-text :value "私の")))])
                                                              (1- ncols))))
                             1 3)]
    (let ((row (lambda (cells)
                 (prisma-model-table-row
                  :children (mapcar (lambda (inline) (prisma-model-table-cell :children inline))
                                    cells)))))
      (prisma-model-table
       :children (append (list (funcall row (aref rows 0)) (prisma-model-table-separator))
                         (mapcar row (cdr (append rows nil)))))))
  "Generator of tables: a header row, a separator, up to two more rows.")

(defconst prisma-test-gen-lines
  (gen/let [lines (gen/vector prisma-test-gen-inline 1 2)
            hard gen/boolean]
    (cdr (seq-mapcat (lambda (inline)
                       (cons (if hard (prisma-model-linebreak) (prisma-model-text :value "\n"))
                             inline))
                     lines)))
  "Generator of the inline children of one or two lines, maybe a hard break between.")

(defconst prisma-test-gen-paragraph
  (gen/fmap (lambda (children) (prisma-model-paragraph :children children))
            prisma-test-gen-lines)
  "Generator of paragraphs of one or two lines.")

(defconst prisma-test-gen-code-block
  (gen/let [language (gen/elements '(nil "elisp" "text" "elisp :results output"))
            lines (gen/vector (gen/elements prisma-test-gen-code-lines) 0 4)]
    (prisma-model-code-block :language language
                             :body (mapconcat (lambda (line) (concat line "\n")) lines "")))
  "Generator of code blocks whose lines hold Org markup and fences.")

(defconst prisma-test-gen-quote
  (gen/fmap (lambda (paragraphs)
              (prisma-model-blockquote :children (append paragraphs nil)))
            (gen/vector prisma-test-gen-paragraph 1 2))
  "Generator of quotes of one or two paragraphs.")

(defun prisma-test-gen--list (depth)
  "Return a generator of lists whose items hold blocks after their text.
Those blocks hold lists DEPTH levels down at most."
  (let ((blocks (if (< 0 depth)
                    (gen/vector (gen/one-of [prisma-test-gen-paragraph
                                             (prisma-test-gen--list (1- depth))
                                             prisma-test-gen-code-block
                                             prisma-test-gen-quote
                                             prisma-test-gen-table])
                                0 2)
                  (gen/return []))))
    (gen/let [ordered gen/boolean
              items (gen/vector (gen/tuple (gen/elements '(nil checked unchecked))
                                           prisma-test-gen-lines
                                           blocks)
                                1 3)]
      (prisma-model-list
       :ordered ordered
       :children (mapcar (pcase-lambda (`[,checkbox ,lines ,nested])
                           (prisma-model-list-item
                            :checkbox checkbox
                            :children (cons (prisma-model-paragraph :children lines)
                                            (prisma-test-gen--markdown-safe (append nested nil)))))
                         items)))))

(defconst prisma-test-gen-block
  (gen/one-of
   [prisma-test-gen-paragraph
    (gen/let [level (gen/choose 1 3)
              inline prisma-test-gen-inline]
      (prisma-model-heading :level level :children inline))
    (prisma-test-gen--list 2)
    prisma-test-gen-code-block
    prisma-test-gen-quote
    (gen/return (prisma-model-horiz-rule))
    prisma-test-gen-table])
  "Generator of one block node.")

(defun prisma-test-gen--list-kind (node)
  "Return `ordered' or `unordered' for a list NODE, else nil."
  (when (eq (prisma-model-type node) 'list)
    (if (prisma-model-prop node :ordered) 'ordered 'unordered)))

(defun prisma-test-gen--markdown-safe (blocks)
  "Return BLOCKS without what Markdown reads as other blocks.
Two lists of one kind in a row are one list, and a document that starts
with a rule opens YAML front matter at the next rule."
  (seq-reduce (lambda (kept node)
                (if (or (and (null kept) (eq (prisma-model-type node) 'horiz-rule))
                        (and kept
                             (prisma-test-gen--list-kind node)
                             (eq (prisma-test-gen--list-kind node)
                                 (prisma-test-gen--list-kind (car (last kept))))))
                    kept
                  (append kept (list node))))
              blocks nil))

(defconst prisma-test-gen-document
  (gen/fmap (lambda (blocks)
              (prisma-model-document
               :children (prisma-test-gen--markdown-safe blocks)))
            (gen/vector prisma-test-gen-block 1 5))
  "Generator of documents of up to five blocks.")

(defconst prisma-test-gen-noise
  (gen/fmap (lambda (pieces) (apply #'concat pieces))
            (gen/list (gen/elements
                       ["pim" " " "  " "    " "\t" "\n" "\n\n" "* " "** " "- " "1. " "> " "# " "#"
                        "*" "/" "~" "=" "+" "_" "`" "```" "~~~" "[[" "]]" "][" "[" "]" "(" ")"
                        "|" "\\" "," "!" "-----" "---" "[X] " "[ ] " "<div>" "</div>" "<!-- "
                        " -->" "[r]: u" "#+begin_src" "#+end_src" "#+begin_quote" "#+end_quote"
                        "#+begin_example"])))
  "Generator of text made of Org and Markdown syntax in any order.")

(defun prisma-test-gen-pims (text)
  "Return how many times TEXT holds the word pim, the one word of the noise."
  (seq-count (lambda (word) (string= word "pim")) (split-string text "[^a-z]+" t)))

(defun prisma-test-gen-placed (node start format)
  "Return NODE with positions from START on and source FORMAT, children too."
  (let ((children (prisma-model-children node)))
    (prisma-model-node (prisma-model-type node)
                       :start start
                       :end (+ start 1 (length children))
                       :source-format format
                       :children (seq-map-indexed (lambda (child i)
                                                    (prisma-test-gen-placed child (+ start 1 i) format))
                                                  children)
                       :props (prisma-model-props node))))

(defconst prisma-test-syntax
  '(("heading" "* Title" "# Title")
    ("deeper heading" "*** Deep" "### Deep")
    ("bold" "*bold*" "**bold**")
    ("italic" "/italic/" "*italic*")
    ("inline code" "~code~" "`code`")
    ("strikethrough" "+struck+" "~~struck~~")
    ("mixed inline" "Some *bold* and /italic/ text." "Some **bold** and *italic* text.")
    ("link" "[[http://ex.com][click]]" "[click](http://ex.com)")
    ("bare link" "[[http://ex.com]]" "[](http://ex.com)")
    ("list" "- one\n- two" "- one\n- two")
    ("ordered list" "1. first\n2. second" "1. first\n2. second")
    ("checkboxes" "- [X] done\n- [ ] todo" "- [x] done\n- [ ] todo")
    ("code block" "#+begin_src elisp\n(+ 1 2)\n#+end_src" "```elisp\n(+ 1 2)\n```")
    ("code block holding Org markup" "#+begin_src org\n,* TODO x\n,#+end_src\n#+end_src"
     "```org\n* TODO x\n#+end_src\n```")
    ("quote" "#+begin_quote\nquoted\n#+end_quote" "> quoted")
    ("rule" "-----" "---")
    ("table" "| A | B  |\n|---+----|\n| 1 | 22 |" "| A | B |\n|---|---|\n| 1 | 22 |"))
  "Rows (NAME ORG MARKDOWN): one construct written in each format.")

(defun prisma-test-gen--text (value)
  "Return the shape of a text node holding VALUE."
  (list :type 'text :children nil :props (list :value value)))

(defun prisma-test-gen--merge-text (shapes)
  "Return SHAPES with adjacent text shapes joined and empty ones dropped."
  (let ((value (lambda (shape) (plist-get (plist-get shape :props) :value))))
    (seq-reduce (lambda (kept shape)
                  (let ((previous (car (last kept))))
                    (cond ((not (eq (plist-get shape :type) 'text)) (append kept (list shape)))
                          ((string-empty-p (funcall value shape)) kept)
                          ((eq (plist-get previous :type) 'text)
                           (append (butlast kept)
                                   (list (prisma-test-gen--text
                                          (concat (funcall value previous) (funcall value shape))))))
                          (t (append kept (list shape))))))
                shapes nil)))

(defun prisma-test-gen-shape (node &optional org)
  "Return the content of NODE: no positions, text merged, nil props dropped.
Table alignments go too.  With ORG non-nil an image becomes the text that
Org reads it back as, since Org has no image node."
  (let ((type (prisma-model-type node))
        (props (prisma-model-props node)))
    (if (and org (eq type 'image))
        (prisma-test-gen--text (format "![%s](%s)" (plist-get props :alt) (plist-get props :url)))
      (list :type type
            :children (prisma-test-gen--merge-text
                       (mapcar (lambda (child) (prisma-test-gen-shape child org))
                               (prisma-model-children node)))
            :props (seq-mapcat (lambda (pair) (and (cadr pair) pair))
                               (seq-sort-by (lambda (pair) (symbol-name (car pair))) #'string<
                                            (seq-remove (lambda (pair) (eq (car pair) :alignments))
                                                        (seq-partition props 2))))))))

(provide 'prisma-test-gen)

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
;;; prisma-test-gen.el ends here
