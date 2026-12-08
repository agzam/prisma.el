;;; prisma-test-spec.el --- Specs of the model -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  spec.el specs of model nodes, which both parsers make and both
;;  renderers read, and function contracts of the pure helpers.
;;
;;; Code:

(require 'spec-test)
(require 'test-check)
(require 'prisma-model)

(s/def :prisma/type '(document heading paragraph list list-item code-block blockquote
                      table table-row table-separator table-cell horiz-rule passthrough
                      text strong emphasis code verbatim link image linebreak strike))
(s/def :prisma/start (s/nilable natnump))
(s/def :prisma/end (s/nilable natnump))
(s/def :prisma/source-format (s/nilable '(org markdown)))
(s/def :prisma/children (s/coll-of :prisma/node :kind listp))

(s/def :prisma.props/level (s/and integerp (lambda (%) (< 0 %))))
(s/def :prisma.props/ordered booleanp)
(s/def :prisma.props/checkbox '(nil checked unchecked))
(s/def :prisma.props/language (s/nilable (s/and stringp (lambda (%) (not (string-empty-p %))))))
(s/def :prisma.props/body stringp)
(s/def :prisma.props/alignments (s/coll-of '(:left :right :center :default) :kind listp))
(s/def :prisma.props/text stringp)
(s/def :prisma.text/value (s/and stringp (lambda (%) (not (string-empty-p %)))))
(s/def :prisma.code/value stringp)
(s/def :prisma.props/url (s/nilable stringp))
(s/def :prisma.props/alt (s/nilable stringp))

(defconst prisma-test-spec-props
  `((heading . ,(s/keys :req-un [:prisma.props/level]))
    (list . ,(s/keys :req-un [:prisma.props/ordered]))
    (list-item . ,(s/keys :req-un [:prisma.props/checkbox]))
    (code-block . ,(s/keys :req-un [:prisma.props/language :prisma.props/body]))
    (table . ,(s/keys :opt-un [:prisma.props/alignments]))
    (passthrough . ,(s/keys :req-un [:prisma.props/text]))
    (text . ,(s/keys :req-un [:prisma.text/value]))
    (code . ,(s/keys :req-un [:prisma.code/value]))
    (verbatim . ,(s/keys :req-un [:prisma.code/value]))
    (link . ,(s/keys :req-un [:prisma.props/url]))
    (image . ,(s/keys :req-un [:prisma.props/url :prisma.props/alt])))
  "The spec of the props of each node type; other types have none.")

(defun prisma-test-spec-props-fit-p (node)
  "Return non-nil when the props of NODE are those of its type."
  (if-let* ((spec (alist-get (plist-get node :type) prisma-test-spec-props)))
      (s/valid? spec (plist-get node :props))
    (null (plist-get node :props))))

(defun prisma-test-spec-ordered-p (node)
  "Return non-nil when NODE has no positions, or a start not past its end."
  (let ((start (plist-get node :start))
        (end (plist-get node :end)))
    (or (and (null start) (null end))
        (and start end (<= start end)))))

(s/def :prisma/node
  (s/and (s/keys :req-un [:prisma/type :prisma/start :prisma/end :prisma/source-format
                          :prisma/children])
         prisma-test-spec-props-fit-p
         prisma-test-spec-ordered-p))

(defun prisma-test-spec-formats (node)
  "Return the source formats in the tree of NODE, each once."
  (seq-uniq (cons (prisma-model-source-format node)
                  (seq-mapcat #'prisma-test-spec-formats (prisma-model-children node)))))

;;;; Function contracts

(defun prisma-test-spec-fence-fits-p (call)
  "Return non-nil when the fence of CALL closes its body and only it.
The fence is backticks only, at least three, longer than any run in the
body, and one longer than a run when it is longer than three."
  (let ((fence (plist-get call :ret))
        (runs (mapcar #'length (split-string (map-nested-elt call '(:args :body)) "[^`]+" t))))
    (and (string-match-p "\\``\\{3,\\}\\'" fence)
         (seq-every-p (lambda (run) (< run (length fence))) runs)
         (or (= 3 (length fence)) (memq (1- (length fence)) runs)))))

(s/fdef prisma-md--fence
  :args (s/cat :body (s/with-gen stringp
                       (lambda ()
                         (gen/fmap (lambda (pieces) (apply #'concat pieces))
                                   (gen/list (gen/elements '("a" " " "\n" "`" "``" "````")))))))
  :ret stringp
  :fn prisma-test-spec-fence-fits-p)

(defun prisma-test-spec-dashes-fit-p (call)
  "Return non-nil when the separator cell of CALL suits its alignment.
It is as wide as the column plus its two spaces, three at least, and a
colon marks each side the alignment names."
  (let* ((align (map-nested-elt call '(:args :align)))
         (width (map-nested-elt call '(:args :width)))
         (dashes (plist-get call :ret))
         (left (memq align '(:left :center)))
         (right (memq align '(:right :center))))
    (and (= (length dashes) (max 3 (+ width 2)))
         (string-match-p "\\`:?-+:?\\'" dashes)
         (eq (and left t) (string-prefix-p ":" dashes))
         (eq (and right t) (string-suffix-p ":" dashes)))))

(s/fdef prisma-md--alignment-dashes
  :args (s/cat :align '(:left :right :center :default) :width (s/int-in 0 12))
  :ret stringp
  :fn prisma-test-spec-dashes-fit-p)

(provide 'prisma-test-spec)

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
;;; prisma-test-spec.el ends here
