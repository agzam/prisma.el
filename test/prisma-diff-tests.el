;;; prisma-diff-tests.el --- Diff algorithm tests -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Tests for prisma-diff.el, which compares the blocks of two documents.
;;
;;; Code:

(require 'buttercup)
(require 'test-check)
(require 'prisma-model)
(require 'prisma-diff)
(require 'prisma-test-gen)

(defconst prisma-test-diff-pair
  (gen/let [old (gen/vector prisma-test-gen-block 0 5)
            keep (gen/vector gen/boolean 5)
            fresh (gen/vector prisma-test-gen-block 0 3)
            reverse gen/boolean]
    (let ((new (append (seq-filter #'identity
                                   (seq-mapn (lambda (node kept) (and kept node)) old keep))
                       fresh nil)))
      (list (prisma-model-document :children (append old nil))
            (prisma-model-document :children (if reverse (reverse new) new)))))
  "Generator of (OLD NEW) documents; NEW keeps some children of OLD.")

(defun prisma-test-diff-tweak (node)
  "Return NODE with an x after each string of its tree."
  (prisma-model-node (prisma-model-type node)
                     :children (mapcar #'prisma-test-diff-tweak (prisma-model-children node))
                     :props (seq-mapcat (pcase-lambda (`(,key ,value))
                                          (list key (if (stringp value) (concat value "x") value)))
                                        (seq-partition (prisma-model-props node) 2))))

(defun prisma-test-subsequence-p (items seq)
  "Return non-nil when ITEMS occur in SEQ in the same order, by `eq'."
  (null (seq-reduce (lambda (wanted node) (if (eq node (car wanted)) (cdr wanted) wanted))
                    seq items)))

(defun prisma-test-same-count-p (nodes others)
  "Return non-nil when each node of NODES occurs in OTHERS as often, by `eq'."
  (and (= (length nodes) (length others))
       (seq-every-p (lambda (node)
                      (= (seq-count (lambda (n) (eq n node)) nodes)
                         (seq-count (lambda (n) (eq n node)) others)))
                    nodes)))

(describe "prisma-diff"

  (it "classifies every child once, unchanged ones in order"
    (tc/checking "diff" (:num-tests 200 :seed 42)
        [[old new] prisma-test-diff-pair]
      (let* ((d (prisma-diff-ast old new))
             (unchanged (plist-get d :unchanged))
             (modified (plist-get d :modified))
             (hash #'prisma-model-content-hash))
        (expect (prisma-test-same-count-p
                 (prisma-model-children old)
                 (append (mapcar #'car unchanged) (mapcar #'car modified)
                         (plist-get d :deleted)))
                :to-be-truthy)
        (expect (prisma-test-same-count-p
                 (prisma-model-children new)
                 (append (mapcar #'cdr unchanged) (mapcar #'cdr modified)
                         (plist-get d :inserted)))
                :to-be-truthy)
        (dolist (pair unchanged)
          (expect (funcall hash (car pair)) :to-equal (funcall hash (cdr pair))))
        (dolist (pair modified)
          (expect (prisma-model-type (car pair)) :to-be (prisma-model-type (cdr pair)))
          (expect (funcall hash (car pair)) :not :to-equal (funcall hash (cdr pair))))
        (expect (prisma-test-subsequence-p (mapcar #'car unchanged) (prisma-model-children old))
                :to-be-truthy)
        (expect (prisma-test-subsequence-p (mapcar #'cdr unchanged) (prisma-model-children new))
                :to-be-truthy)
        (expect (prisma-test-subsequence-p (mapcar #'car modified) (prisma-model-children old))
                :to-be-truthy)
        (expect (prisma-test-subsequence-p (mapcar #'cdr modified) (prisma-model-children new))
                :to-be-truthy))))

  (it "reports a child edited in place as modified, and the others unchanged"
    (tc/checking "edit one child" (:num-tests 200 :seed 42)
        [doc prisma-test-gen-document
         k gen/nat]
      (when-let* ((children (prisma-model-children doc))
                  (k (mod k (length children)))
                  (old (nth k children))
                  (edited (prisma-test-diff-tweak old))
                  ;; Content repeated elsewhere may match first; a rule has none to edit.
                  ((= 1 (seq-count (lambda (node) (equal (prisma-model-content-hash node)
                                                         (prisma-model-content-hash old)))
                                   children)))
                  ((not (equal (prisma-model-content-hash old) (prisma-model-content-hash edited)))))
        (let ((d (prisma-diff-ast doc (prisma-model-document
                                       :children (append (seq-take children k) (list edited)
                                                         (seq-drop children (1+ k)))))))
          (expect (plist-get d :modified) :to-equal (list (cons old edited)))
          (expect (mapcar #'car (plist-get d :unchanged)) :to-equal (remq old children))
          (expect (append (plist-get d :inserted) (plist-get d :deleted)) :to-be nil)))))

  (it "finds a document unchanged against itself"
    (tc/checking "self diff" (:num-tests 100 :seed 42)
        [doc prisma-test-gen-document]
      (let ((d (prisma-diff-ast doc doc)))
        (expect (mapcar #'car (plist-get d :unchanged)) :to-equal (prisma-model-children doc))
        (expect (append (plist-get d :modified) (plist-get d :inserted) (plist-get d :deleted))
                :to-be nil))))

  (it "reports a moved paragraph as deleted and inserted, not modified"
    (let* ((p1 (prisma-model-paragraph :children (list (prisma-model-text :value "a"))))
           (p2 (prisma-model-paragraph :children (list (prisma-model-text :value "b"))))
           (d (prisma-diff-ast (prisma-model-document :children (list p1 p2))
                               (prisma-model-document :children (list p2 p1)))))
      (expect (length (plist-get d :unchanged)) :to-equal 1)
      (expect (plist-get d :modified) :to-be nil)
      (expect (length (plist-get d :inserted)) :to-equal 1)
      (expect (length (plist-get d :deleted)) :to-equal 1))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
;;; prisma-diff-tests.el ends here
