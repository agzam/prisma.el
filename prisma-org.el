;;; prisma-org.el --- Org parser and renderer of prisma -*- lexical-binding: t; package-lint-main-file: "prisma.el"; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Assisted-by: ECA:claude-opus-5
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.

;;; Commentary:

;; Read Org into the document tree of prisma-model.el, and write the
;; tree back out as Org.  Blocks are found line by line with regexps;
;; emphasis and links follow the rules of Org itself.

;;; Code:

(require 'cl-lib)
(require 'prisma-model)

;;;; Inline parser

(defun prisma-org--parse-inlines (text start)
  "Parse the inline Org markup of TEXT into a list of model nodes.
START is the offset of TEXT in the document."
  (let ((pos 0)
        (len (length text))
        (nodes nil))
    (while (< pos len)
      (let ((ch (aref text pos)))
        (cond
         ;; Bold: *...*
         ((and (= ch ?*)
               (prisma-org--delimited-span text pos ?* len))
          (let* ((span (prisma-org--delimited-span text pos ?* len))
                 (inner (substring text (1+ pos) (1- (cdr span))))
                 (children (prisma-org--parse-inlines
                            inner (+ start pos 1))))
            (push (prisma-model-strong
                   :children children
                   :start (+ start pos)
                   :end (+ start (cdr span))
                   :source-format 'org)
                  nodes)
            (setq pos (cdr span))))
         ;; Italic: /.../
         ((and (= ch ?/)
               (prisma-org--delimited-span text pos ?/ len))
          (let* ((span (prisma-org--delimited-span text pos ?/ len))
                 (inner (substring text (1+ pos) (1- (cdr span))))
                 (children (prisma-org--parse-inlines
                            inner (+ start pos 1))))
            (push (prisma-model-emphasis
                   :children children
                   :start (+ start pos)
                   :end (+ start (cdr span))
                   :source-format 'org)
                  nodes)
            (setq pos (cdr span))))
         ;; Code: ~...~
         ((and (= ch ?~)
               (prisma-org--delimited-span text pos ?~ len))
          (let* ((span (prisma-org--delimited-span text pos ?~ len))
                 (value (substring text (1+ pos) (1- (cdr span)))))
            (push (prisma-model-code
                   :value value
                   :start (+ start pos)
                   :end (+ start (cdr span))
                   :source-format 'org)
                  nodes)
            (setq pos (cdr span))))
         ;; Verbatim: =...=
         ((and (= ch ?=)
               (prisma-org--delimited-span text pos ?= len))
          (let* ((span (prisma-org--delimited-span text pos ?= len))
                 (value (substring text (1+ pos) (1- (cdr span)))))
            (push (prisma-model-verbatim
                   :value value
                   :start (+ start pos)
                   :end (+ start (cdr span))
                   :source-format 'org)
                  nodes)
            (setq pos (cdr span))))
         ;; Strikethrough: +...+
         ((and (= ch ?+)
               (prisma-org--delimited-span text pos ?+ len))
          (let* ((span (prisma-org--delimited-span text pos ?+ len))
                 (inner (substring text (1+ pos) (1- (cdr span))))
                 (children (prisma-org--parse-inlines
                            inner (+ start pos 1))))
            (push (prisma-model-strike
                   :children children
                   :start (+ start pos)
                   :end (+ start (cdr span))
                   :source-format 'org)
                  nodes)
            (setq pos (cdr span))))
         ;; Link: [[target][desc]] or [[target]]
         ((and (= ch ?\[)
               (< (1+ pos) len)
               (= (aref text (1+ pos)) ?\[))
          (if-let* ((link (prisma-org--parse-bracket-link
                           text pos len start)))
              (progn
                (push (car link) nodes)
                (setq pos (cdr link)))
            ;; Not a valid link, treat as text
            (push (prisma-model-text
                   :value (char-to-string ch)
                   :start (+ start pos)
                   :end (+ start pos 1)
                   :source-format 'org)
                  nodes)
            (setq pos (1+ pos))))
         ;; Line break: \\ ending a line that another line follows; the
         ;; indentation of that line goes with it, as it does in Markdown
         ((and (= ch ?\\)
               (or (= pos 0) (/= (aref text (1- pos)) ?\\))
               (eql pos (string-match "\\\\\\\\[ \t]*\n[ \t]*" text pos)))
          (push (prisma-model-linebreak
                 :start (+ start pos)
                 :end (+ start (match-end 0))
                 :source-format 'org)
                nodes)
          (setq pos (match-end 0)))
         ;; Plain text character (or unmatched markup char).
         ;; Always consume at least one char (prevents infinite loop
         ;; when a markup char like / doesn't form a valid span),
         ;; then scan to the next markup char or end.
         (t
          (let* ((text-start pos)
                 (next-pos (or (string-match "[][*/~=+\\]" text (1+ pos))
                               len)))
            (push (prisma-model-text
                   :value (substring text text-start next-pos)
                   :start (+ start text-start)
                   :end (+ start next-pos)
                   :source-format 'org)
                  nodes)
            (setq pos next-pos))))))
    ;; Merge adjacent text nodes
    (prisma-org--merge-text-nodes (nreverse nodes))))

(defconst prisma-org--emphasis-pre '(?\s ?\t ?\n ?- ?\( ?' ?\" ?{)
  "Characters an opening emphasis marker may follow, as in Org.")

(defconst prisma-org--emphasis-post
  '(?\s ?\t ?\n ?- ?. ?, ?\; ?: ?! ?? ?' ?\" ?\) ?} ?\\ ?\[)
  "Characters a closing emphasis marker may precede, as in Org.")

(defun prisma-org--delimited-span (text pos delimiter len)
  "Return (POS . END) for the DELIMITER span at POS in TEXT, or nil.
LEN is the length of TEXT, and END is one past the closing delimiter.
As in Org, the content neither starts nor ends with a blank, and the first
delimiter at the end or before a `prisma-org--emphasis-post' char closes it."
  (when (and (< (+ pos 2) len)
             (= (aref text pos) delimiter)
             (or (= pos 0)
                 (memq (aref text (1- pos)) prisma-org--emphasis-pre))
             (not (memq (aref text (1+ pos)) '(?\s ?\t ?\n))))
    (cl-loop for i from (+ pos 2) below len
             when (and (= (aref text i) delimiter)
                       (not (memq (aref text (1- i)) '(?\s ?\t ?\n)))
                       (or (= (1+ i) len)
                           (memq (aref text (1+ i)) prisma-org--emphasis-post)))
             return (cons pos (1+ i)))))

(defun prisma-org--parse-bracket-link (text pos len start)
  "Return (NODE . END-POS) for the Org bracket link that [[ at POS opens.
TEXT holds it, LEN is the length of TEXT, START offsets the positions.
As in Org, the target holds no bracket, and the description, of one
character or more, runs to the next \"]]\"."
  (when-let* ((target-start (+ pos 2))
              (target-end (string-match "[][]" text target-start))
              ((= (aref text target-end) ?\]))
              ((< (1+ target-end) len))
              (target (substring text target-start target-end)))
    (pcase (aref text (1+ target-end))
      (?\]
       (let ((end-pos (+ target-end 2)))
         (cons (prisma-model-link
                :url target
                :children nil
                :start (+ start pos)
                :end (+ start end-pos)
                :source-format 'org)
               end-pos)))
      (?\[
       (when-let* ((desc-start (+ target-end 2))
                   ((< desc-start len))
                   (close (string-search "]]" text (1+ desc-start))))
         (cons (prisma-model-link
                :url target
                :children (list (prisma-model-text
                                 :value (substring text desc-start close)
                                 :start (+ start desc-start)
                                 :end (+ start close)
                                 :source-format 'org))
                :start (+ start pos)
                :end (+ start close 2)
                :source-format 'org)
               (+ close 2)))))))

(defun prisma-org--merge-text-nodes (nodes)
  "Merge consecutive text nodes in NODES."
  (let (result)
    (dolist (node nodes)
      (if (and result
               (eq (prisma-model-type (car result)) 'text)
               (eq (prisma-model-type node) 'text))
          (let* ((prev (pop result))
                 (merged (prisma-model-text
                          :value (concat (prisma-model-prop prev :value)
                                         (prisma-model-prop node :value))
                          :start (prisma-model-start prev)
                          :end (prisma-model-end node)
                          :source-format (prisma-model-source-format prev))))
            (push merged result))
        (push node result)))
    (nreverse result)))

;;;; Code-block escaping

(defun prisma-org--escape-code (body)
  "Return BODY with a comma before each line Org would read as markup.
A line qualifies when, after indentation and any commas, it starts
with `*' or `#+'.  This is the rule of `org-escape-code-in-string'."
  (replace-regexp-in-string "^[ \t]*\\(,*\\(?:\\*\\|#\\+\\)\\)" ",\\1"
                            body nil nil 1))

(defun prisma-org--unescape-code (body)
  "Return BODY with one comma dropped from each escaped line.
This is the rule of `org-unescape-code-in-string'."
  (replace-regexp-in-string "^[ \t]*,*\\(,\\)\\(?:\\*\\|#\\+\\)" ""
                            body nil nil 1))

;;;; Block-level parser

(defconst prisma-org--bullet-re "^\\(?:-\\|[0-9]+\\.\\)\\(?: \\|$\\)"
  "Regexp of the bullet that opens a list item.")

(defun prisma-org-parse (text)
  "Parse Org TEXT into a document tree."
  (prisma-model-document
   :start 0 :end (length text)
   :source-format 'org
   :children (prisma-org--parse-blocks (split-string text "\n") 0)))

(defun prisma-org--map-values (fn nodes)
  "Return NODES with FN applied to each text, code and verbatim value."
  (mapcar (lambda (node)
            (if (memq (prisma-model-type node) '(text code verbatim))
                (prisma-model-node (prisma-model-type node)
                                   :start (prisma-model-start node)
                                   :end (prisma-model-end node)
                                   :source-format (prisma-model-source-format node)
                                   :props (list :value (funcall fn (prisma-model-prop node :value))))
              (prisma-model-node (prisma-model-type node)
                                 :start (prisma-model-start node)
                                 :end (prisma-model-end node)
                                 :source-format (prisma-model-source-format node)
                                 :children (prisma-org--map-values fn (prisma-model-children node))
                                 :props (prisma-model-props node))))
          nodes))

(defun prisma-org--collect-block-body (lines start-i cur-pos end-regex
                                             &optional begin-regex)
  "Collect LINES from START-I, at offset CUR-POS, up to the end line.
The end line matches END-REGEX downcased and is not in the returned
\\(:body LINES :end-i I :end-pos POS); without it the body runs to the end.
A line matching BEGIN-REGEX opens a nested block with its own end line."
  (cl-loop with pos = cur-pos
           with body = nil
           with depth = 0
           for i from start-i below (length lines)
           for bline = (nth i lines)
           for key = (downcase bline)
           if (and (= depth 0) (string-match end-regex key))
             return (list :body (nreverse body)
                          :end-i (1+ i)
                          :end-pos (+ pos (length bline) 1))
           else do (push bline body)
                   (setq pos (+ pos (length bline) 1))
                   (cond ((and begin-regex (string-match begin-regex key))
                          (setq depth (1+ depth)))
                         ((string-match end-regex key)
                          (setq depth (1- depth))))
           finally return (list :body (nreverse body)
                                :end-i i
                                :end-pos pos)))

(defun prisma-org--parse-blocks (lines pos)
  "Parse LINES into block-level model nodes.  POS is the offset of LINES."
  (let ((result nil)
        (i 0)
        (nlines (length lines))
        (cur-pos pos))
    (while (< i nlines)
      (let ((line (nth i lines)))
        (cond
         ;; Blank line - skip
         ((string-empty-p (string-trim line))
          (setq cur-pos (+ cur-pos (length line) 1))
          (setq i (1+ i)))

         ;; Heading: * text
         ((string-match "^\\(\\*+\\) \\(.*\\)$" line)
          (let* ((stars (match-string 1 line))
                 (level (length stars))
                 (heading-text (match-string 2 line))
                 (line-end (+ cur-pos (length line)))
                 (content-start (+ cur-pos level 1))
                 (children (prisma-org--parse-inlines
                            heading-text content-start)))
            (push (prisma-model-heading
                   :level level
                   :children children
                   :start cur-pos :end line-end
                   :source-format 'org)
                  result))
          (setq cur-pos (+ cur-pos (length line) 1))
          (setq i (1+ i)))

         ;; Code block: #+begin_src ... #+end_src
         ((string-match "^#\\+begin_src\\(?: \\(.*\\)\\)?$"
                        (downcase line))
          (let* ((lang (string-trim (or (match-string 1 line) "")))
                 (block-start cur-pos)
                 (after-begin-pos (+ cur-pos (length line) 1))
                 (collected (prisma-org--collect-block-body
                             lines (1+ i) after-begin-pos
                             "^#\\+end_src[ \t]*$"))
                 (body-lines (plist-get collected :body))
                 (body (if body-lines
                           (concat (mapconcat #'prisma-org--unescape-code
                                              body-lines "\n")
                                   "\n")
                         "")))
            (setq i (plist-get collected :end-i))
            (setq cur-pos (plist-get collected :end-pos))
            (push (prisma-model-code-block
                   :language (unless (string-empty-p lang) lang)
                   :body body
                   :start block-start :end (1- cur-pos)
                   :source-format 'org)
                  result)))

         ;; Blockquote: #+begin_quote ... #+end_quote; text after a keyword
         ;; makes the line a paragraph, so the conversion keeps that text.
         ((string-match "^#\\+begin_quote[ \t]*$" (downcase line))
          (let* ((block-start cur-pos)
                 (after-begin-pos (+ cur-pos (length line) 1))
                 (collected (prisma-org--collect-block-body
                             lines (1+ i) after-begin-pos
                             "^#\\+end_quote[ \t]*$" "^#\\+begin_quote[ \t]*$"))
                 (inner-blocks (prisma-org--parse-blocks
                                (plist-get collected :body)
                                after-begin-pos)))
            (setq i (plist-get collected :end-i))
            (setq cur-pos (plist-get collected :end-pos))
            (push (prisma-model-blockquote
                   :children inner-blocks
                   :start block-start :end (1- cur-pos)
                   :source-format 'org)
                  result)))

         ;; Table: | ... | lines (structured)
         ((string-match "^\\s-*|" line)
          (pcase-let ((`(,node ,next-i ,next-pos)
                       (prisma-org--parse-table lines i cur-pos)))
            (push node result)
            (setq i next-i)
            (setq cur-pos next-pos)))

         ;; Horizontal rule: -----
         ((string-match "^-\\{5,\\}$" line)
          (push (prisma-model-horiz-rule
                 :start cur-pos
                 :end (+ cur-pos (length line))
                 :source-format 'org)
                result)
          (setq cur-pos (+ cur-pos (length line) 1))
          (setq i (1+ i)))

         ;; List: - item or N. item
         ((string-match-p prisma-org--bullet-re line)
          (pcase-let ((`(,node ,next-i ,next-pos)
                       (prisma-org--parse-list lines i cur-pos)))
            (push node result)
            (setq i next-i)
            (setq cur-pos next-pos)))

         ;; Paragraph: anything else
         (t
          (pcase-let ((`(,node ,next-i ,next-pos)
                       (prisma-org--parse-paragraph lines i cur-pos)))
            (push node result)
            (setq i next-i)
            (setq cur-pos next-pos))))))
    (nreverse result)))

(defun prisma-org--parse-list (lines start-i pos)
  "Parse a list starting at START-I in LINES at offset POS.
Returns (list-node next-i next-pos)."
  (let ((items nil)
        (i start-i)
        (nlines (length lines))
        (cur-pos pos))
    ;; No sequence of items exists up front: where one item ends shows
    ;; only once the item before it is read.
    (while (and (< i nlines) (string-match-p prisma-org--bullet-re (nth i lines)))
      (let ((item-lines (prisma-org--item-lines (nthcdr i lines))))
        (push (prisma-org--parse-item item-lines cur-pos) items)
        (setq cur-pos (+ cur-pos (prisma-org--lines-length item-lines)))
        (setq i (+ i (length item-lines)))))
    (list (prisma-model-list
           :ordered (and (string-match-p "\\`[0-9]" (nth start-i lines)) t)
           :children (nreverse items)
           :start pos :end (1- cur-pos)
           :source-format 'org)
          i cur-pos)))

(defun prisma-org--lines-length (lines)
  "Return the length of LINES with a newline after each."
  (seq-reduce (lambda (sum line) (+ sum 1 (length line))) lines 0))

(defun prisma-org--item-lines (lines)
  "Return the lines of the list item at the head of LINES.
After its first line, the item holds the indented lines and the blank
lines between them."
  (let* ((rest (cdr lines))
         (end (or (cl-position-if-not (lambda (line) (string-match-p "\\`\\(?:[ \t]\\|\\'\\)" line))
                                      rest)
                  (length rest)))
         (last (cl-position-if (lambda (line) (string-match-p "[^ \t]" line))
                               rest :end end :from-end t)))
    (seq-take lines (+ 2 (or last -1)))))

(defun prisma-org--parse-item (lines pos)
  "Return the `list-item' that LINES hold, the first of them at offset POS.
The text after the bullet and the lines that continue it make the first
paragraph; the lines after those hold the other blocks of the item."
  (let* ((line (car lines))
         (head (progn (string-match "\\`\\(?:-\\|[0-9]+\\.\\)\\(?: \\[\\([Xx ]\\)\\] \\| \\|\\'\\)"
                                    line)
                      (cons (match-end 0) (match-string 1 line))))
         (content-offset (car head))
         (content (substring line content-offset))
         (blank (string-empty-p (string-trim content)))
         (more (unless blank (seq-take-while #'prisma-org--continuation-p (cdr lines))))
         (lead-end (+ pos (prisma-org--lines-length (cons line more)) -1))
         ;; Parsed with its indentation, so positions stay true;
         ;; the values drop it, as Org does.
         (lead (unless blank
                 (prisma-model-paragraph
                  :children (prisma-org--map-values
                             (lambda (value) (replace-regexp-in-string "\n[ \t]+" "\n" value))
                             (prisma-org--parse-inlines
                              (mapconcat #'identity (cons content more) "\n")
                              (+ pos content-offset)))
                  :start (+ pos content-offset) :end lead-end
                  :source-format 'org)))
         (rest (nthcdr (1+ (length more)) lines)))
    (prisma-model-list-item
     :checkbox (pcase (cdr head) ((or "X" "x") 'checked) (" " 'unchecked))
     :children (append (and lead (list lead))
                       (and rest (prisma-org--parse-indented rest (1+ lead-end))))
     :start pos
     :end (+ pos (prisma-org--lines-length lines) -1)
     :source-format 'org)))

(defun prisma-org--parse-indented (lines pos)
  "Parse LINES, the first of them at offset POS, into blocks.
LINES lose the indentation of the first of them that is not blank, so a
block inside a list item reads as it would at the top; a code block loses
that of its #+begin_src line.  The positions stay those in LINES."
  (let* ((indent (lambda (line) (string-match "[^ \t]\\|\\'" line)))
         (width (if-let* ((first (seq-find (lambda (line) (string-match-p "[^ \t]" line)) lines)))
                    (funcall indent first)
                  0))
         (cuts (reverse
                (car (seq-reduce
                      (pcase-lambda (`(,cuts . ,src-cut) line)
                        (let* ((ws (funcall indent line))
                               (cut (min (or src-cut width) ws))
                               (key (downcase (substring line ws))))
                          (cons (cons cut cuts)
                                (cond (src-cut (unless (string-match-p "\\`#\\+end_src[ \t]*\\'" key)
                                                 src-cut))
                                      ((string-match-p "\\`#\\+begin_src\\(?: .*\\)?\\'" key) cut)))))
                      lines (cons nil nil)))))
         (trimmed (cl-mapcar #'substring lines cuts))
         (shifts (prisma-org--shifts trimmed cuts pos)))
    (mapcar (lambda (node) (prisma-org--shift node shifts))
            (prisma-org--parse-blocks trimmed pos))))

(defun prisma-org--shifts (lines cuts pos)
  "Return (START . SHIFT) for each of LINES, the last of them first.
LINES begin at offset POS and lost the CUTS before their text.  START is
the offset of a line, and SHIFT moves an offset on it to the uncut text."
  (car (seq-reduce (pcase-lambda (`(,table ,start ,shift) `(,line . ,cut))
                     (list (cons (cons start (+ shift cut)) table)
                           (+ start (length line) 1)
                           (+ shift cut)))
                   (cl-mapcar #'cons lines cuts)
                   (list nil pos 0))))

(defun prisma-org--shift (node shifts)
  "Return NODE with its positions and those of its children moved by SHIFTS.
SHIFTS is a table that `prisma-org--shifts' returns."
  (let ((move (lambda (offset)
                (+ offset (cdr (seq-find (lambda (entry) (<= (car entry) offset)) shifts
                                         '(0 . 0)))))))
    (prisma-model-node (prisma-model-type node)
                       :start (funcall move (prisma-model-start node))
                       :end (funcall move (prisma-model-end node))
                       :source-format (prisma-model-source-format node)
                       :children (mapcar (lambda (child) (prisma-org--shift child shifts))
                                         (prisma-model-children node))
                       :props (prisma-model-props node))))

(defun prisma-org--continuation-p (line)
  "Return non-nil when LINE continues the text of the list item above it.
It is indented and holds no bullet, table row or #+ line, which would
start a block of its own."
  (and (string-match-p "\\`[ \t]+[^ \t]" line)
       (not (string-match-p
             "\\`[ \t]*\\(?:\\(?:[-+*]\\|[0-9]+[.)]\\)\\(?: \\|\\'\\)\\||\\|#\\+\\)" line))))

(defun prisma-org--table-separator-p (line)
  "Return non-nil when LINE is an Org table hline.
Matches \"|---+---|\", \"|---|---|\", \"| --- | --- |\" and similar.
A separator has only `-', `+', `|', `:', and whitespace between the
opening and closing pipes (and contains at least one `-')."
  (and (string-match "^\\s-*|[-+|:\t ]+|?\\s-*$" line)
       (string-match-p "-" line)))

(defun prisma-org--parse-table (lines start-i pos)
  "Parse an Org table starting at LINES[START-I] at offset POS.
Returns (table-node next-i next-pos)."
  (let ((rows nil)
        (i start-i)
        (nlines (length lines))
        (cur-pos pos)
        (table-start pos))
    (while (and (< i nlines)
                (string-match "^\\s-*|" (nth i lines)))
      (let* ((line (nth i lines))
             (line-end (+ cur-pos (length line))))
        (push (if (prisma-org--table-separator-p line)
                  (prisma-model-table-separator
                   :start cur-pos
                   :end line-end
                   :source-format 'org)
                (prisma-org--parse-table-row line cur-pos))
              rows))
      (setq cur-pos (+ cur-pos (length (nth i lines)) 1))
      (setq i (1+ i)))
    (list (prisma-model-table
           :children (nreverse rows)
           :start table-start
           :end (1- cur-pos)
           :source-format 'org)
          i cur-pos)))

(defun prisma-org--find-cell-pipe (line from)
  "Return position of next unescaped `|' in LINE at/after FROM, or nil.
A `|' preceded by an odd run of `\\\\' chars is treated as escaped."
  (let ((pos from) found)
    (while (and (not found)
                (setq pos (string-match "|" line pos)))
      (let ((bs 0))
        (while (and (< 0 (- pos bs))
                    (= (aref line (- pos bs 1)) ?\\))
          (cl-incf bs))
        (if (cl-oddp bs)
            (setq pos (1+ pos))
          (setq found pos))))
    found))

(defun prisma-org--parse-table-row (line pos)
  "Parse the Org table row LINE, at offset POS, into a `table-row'.
A pipe after an odd number of backslashes is text of the cell, not a
separator."
  (let* ((line-start pos)
         (line-end (+ pos (length line)))
         (first-pipe (prisma-org--find-cell-pipe line 0))
         (cells nil))
    (when first-pipe
      (let ((cell-start (1+ first-pipe))
            next-pipe)
        (while (and (< cell-start (length line))
                    (setq next-pipe (prisma-org--find-cell-pipe
                                     line cell-start)))
          (push (prisma-org--parse-table-cell
                 (substring line cell-start next-pipe)
                 (+ line-start cell-start) (+ line-start next-pipe))
                cells)
          (setq cell-start (1+ next-pipe)))
        ;; Org reads text after the last pipe as a cell, and "|" alone as
        ;; a row of one empty cell.
        (let ((rest (substring line (min cell-start (length line)))))
          (when (or (null cells) (not (string-empty-p (string-trim rest))))
            (push (prisma-org--parse-table-cell
                   rest (+ line-start (min cell-start (length line))) line-end)
                  cells)))))
    (prisma-model-table-row
     :children (nreverse cells)
     :start line-start
     :end line-end
     :source-format 'org)))

(defun prisma-org--parse-table-cell (raw start end)
  "Return the `table-cell' node for RAW, the text between two pipes.
START and END are the positions of RAW.  The values hold a pipe
where RAW holds the escape \\|; the positions are those of RAW."
  (let ((lead (- (length raw) (length (string-trim-left raw))))
        (content (string-trim raw)))
    (prisma-model-table-cell
     :children (unless (string-empty-p content)
                 (prisma-org--map-values
                  (lambda (value) (string-replace "\\|" "|" value))
                  (prisma-org--parse-inlines content (+ start lead))))
     :start start
     :end end
     :source-format 'org)))

(defun prisma-org--parse-paragraph (lines start-i pos)
  "Parse a paragraph starting at START-I in LINES at offset POS.
It takes the first line, whatever it holds, so a line no block takes,
such as a stray #+end_src, cannot stall the parser; then each line up to
a blank or structural one.  Returns (paragraph-node next-i next-pos)."
  (let ((para-lines nil)
        (i start-i)
        (nlines (length lines))
        (cur-pos pos)
        (para-start pos))
    (while (and (< i nlines)
                (let ((line (nth i lines)))
                  (or (= i start-i)
                      (and (not (string-empty-p (string-trim line)))
                           (not (string-match "^\\*+ " line))
                           (not (string-match "^#\\+\\(?:begin\\|end\\)_\\(?:src\\|quote\\)"
                                              (downcase line)))
                           (not (string-match "^-\\{5,\\}$" line))
                           (not (string-match "^\\s-*|" line))
                           (not (string-match-p prisma-org--bullet-re line))))))
      (push (nth i lines) para-lines)
      (setq cur-pos (+ cur-pos (length (nth i lines)) 1))
      (setq i (1+ i)))
    (let* ((para-text (mapconcat #'identity (nreverse para-lines) "\n"))
           (children (prisma-org--parse-inlines para-text para-start)))
      (list (prisma-model-paragraph
             :children children
             :start para-start :end (1- cur-pos)
             :source-format 'org)
            i cur-pos))))

;;;; Renderer - public API

(defun prisma-org-render (ast)
  "Render model AST to Org format string."
  (prisma-org--render-node ast))

(defun prisma-org--render-node (node)
  "Render a single model NODE to Org syntax."
  (pcase (prisma-model-type node)
    ('document
     (prisma-org--render-blocks (prisma-model-children node)))
    ('heading
     (let ((level (or (prisma-model-prop node :level) 1)))
       (concat (make-string level ?*) " "
               (prisma-org--render-children node))))
    ('paragraph (prisma-org--render-children node))
    ('text (prisma-model-prop node :value))
    ('strong (concat "*" (prisma-org--render-children node) "*"))
    ('emphasis (concat "/" (prisma-org--render-children node) "/"))
    ('code (concat "~" (prisma-model-prop node :value) "~"))
    ('verbatim (concat "=" (prisma-model-prop node :value) "="))
    ('strike (concat "+" (prisma-org--render-children node) "+"))
    ('link
     (let ((url (or (prisma-model-prop node :url) ""))
           (desc (prisma-org--render-children node)))
       (if (and desc (not (string-empty-p desc)))
           (format "[[%s][%s]]" url desc)
         (format "[[%s]]" url))))
    ('image
     (let ((url (or (prisma-model-prop node :url) ""))
           (alt (or (prisma-model-prop node :alt) "")))
       ;; Render as MD syntax passthrough since Org has no
       ;; distinct image-with-alt syntax
       (format "![%s](%s)" alt url)))
    ('linebreak "\\\\\n")
    ('code-block
     (let ((lang (or (prisma-model-prop node :language) ""))
           (body (prisma-org--escape-code
                  (or (prisma-model-prop node :body) ""))))
       (concat "#+begin_src " lang "\n" body
               (if (or (string-empty-p body) (string-suffix-p "\n" body)) "" "\n")
               "#+end_src")))
    ('list (prisma-org--render-list node))
    ('list-item (prisma-org--render-list-item node nil))
    ('blockquote
     (let ((content (prisma-org--render-blocks (prisma-model-children node))))
       (concat "#+begin_quote\n" content
               (if (string-empty-p content) "" "\n")
               "#+end_quote")))
    ('table (prisma-org--render-table node))
    ('horiz-rule "-----")
    ('passthrough
     (string-trim-right (or (prisma-model-prop node :text) "") "\n"))
    (_ (or (prisma-model-prop node :text)
           (prisma-org--render-children node)))))

(defun prisma-org--render-blocks (nodes)
  "Render block-level NODES, separated by blank lines."
  (prisma-model-render-blocks nodes #'prisma-org--render-node))

(defun prisma-org--render-children (node)
  "Render children of NODE concatenated."
  (mapconcat #'prisma-org--render-node
             (prisma-model-children node) ""))

(defun prisma-org--render-list (node)
  "Render a list NODE to Org."
  (let ((ordered (prisma-model-prop node :ordered)))
    (mapconcat #'identity
               (seq-map-indexed (lambda (item i)
                                  (prisma-org--render-list-item item ordered (1+ i)))
                                (prisma-model-children node))
               "\n")))

(defun prisma-org--render-list-item (node ordered &optional idx)
  "Render a list-item NODE to Org.
ORDERED non-nil emits an ordered marker using IDX (defaulting to 1);
otherwise emits an unordered \"- \" marker."
  (prisma-model-render-item node
                            (if ordered (format "%d. " (or idx 1)) "- ")
                            (pcase (prisma-model-prop node :checkbox)
                              ('checked "[X] ")
                              ('unchecked "[ ] ")
                              (_ ""))
                            #'prisma-org--render-node))

(defun prisma-org--render-cell-content (cell)
  "Render CELL's inline children to a string (no surrounding padding).
A pipe comes out as \\|, the escape the parser reads, except in a
`passthrough' child, which already holds its escape."
  (mapconcat (lambda (child)
               (let ((rendered (prisma-org--render-node child)))
                 (if (eq (prisma-model-type child) 'passthrough)
                     rendered
                   (replace-regexp-in-string "|" "\\\\|" rendered))))
             (prisma-model-children cell) ""))

(defun prisma-org--render-table (node)
  "Render a `table' NODE to Org syntax.
Columns are padded to the widest cell content (via `string-width').
Separators use `+' between column blocks; cells are left-aligned."
  (let* ((widths (or (prisma-model-table-column-widths
                      node #'prisma-org--render-cell-content)
                     ;; A table of hlines alone still needs a column.
                     '(1)))
         (ncols (length widths))
         (pad-cell
          (lambda (cell col)
            (let* ((rendered (prisma-org--render-cell-content cell))
                   (w (or (nth col widths) 0))
                   (pad (max 0 (- w (string-width rendered)))))
              (concat rendered (make-string pad ?\s))))))
    (mapconcat
     (lambda (child)
       (pcase (prisma-model-type child)
         ('table-row
          (let* ((cells (prisma-model-children child))
                 (parts (cl-loop for col from 0 below ncols
                                 for cell = (nth col cells)
                                 collect (if cell
                                             (funcall pad-cell cell col)
                                           (make-string
                                            (or (nth col widths) 0) ?\s)))))
            (concat "| " (mapconcat #'identity parts " | ") " |")))
         ('table-separator
          (concat "|"
                  (mapconcat (lambda (w) (make-string (+ w 2) ?-))
                             widths "+")
                  "|"))))
     (prisma-model-children node)
     "\n")))

(provide 'prisma-org)
;;; prisma-org.el ends here
