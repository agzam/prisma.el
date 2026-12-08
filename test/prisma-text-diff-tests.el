;;; prisma-text-diff-tests.el --- Tests for commit pipeline primitives -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;; Unit tests for render-with-map and the unified commit primitives:
;; scan-property-intervals, match-nodes, build-unified-replacement.
;; The edit properties in prisma-fixture-tests.el run patch-in-place.
;;
;;; Code:

(require 'buttercup)
(require 'test-check)
(require 'prisma)
(require 'prisma-model)
(require 'prisma-test-gen)

;;;; render-with-map

(describe "prisma-render-with-map"

  (it "maps each top-level node to its own rendering in the document's text"
    (tc/checking "render map" (:num-tests 200 :seed 42)
        [doc prisma-test-gen-document
         format (gen/elements '(org markdown))]
      (pcase-let* ((`(,text . ,entries) (prisma-render-with-map format doc))
                   (bounds (append (list 0)
                                   (seq-mapcat (lambda (entry) (list (nth 2 entry) (nth 3 entry)))
                                               entries)
                                   (list (length text)))))
        (expect text :to-equal (prisma-render format doc))
        (expect (mapcar #'car entries) :to-equal (number-sequence 0 (1- (length entries))))
        (expect (mapcar #'cadr entries) :to-equal (prisma-model-children doc))
        (dolist (entry entries)
          (expect (substring text (nth 2 entry) (nth 3 entry))
                  :to-equal (prisma-render-node format (nth 1 entry))))
        ;; Between two entries, and around them, only block separators.
        (dolist (gap (seq-partition bounds 2))
          (expect (member (substring text (car gap) (cadr gap)) '("" "\n\n"))
                  :to-be-truthy))))))

;;;; scan-property-intervals

(describe "prisma--scan-property-intervals"

  (it "splits a buffer into the longest runs of one node index"
    (tc/checking "property intervals" (:num-tests 200 :seed 42)
        [runs (gen/vector (gen/tuple (gen/choose 1 4)
                                     (gen/one-of [(gen/return nil) (gen/choose 0 2)]))
                          1 6)]
      (with-temp-buffer
        (seq-doseq (run runs)
          (insert (propertize (make-string (aref run 0) ?x) 'prisma-node-idx (aref run 1))))
        (let ((segments (prisma--scan-property-intervals)))
          (expect (caar segments) :to-equal (point-min))
          (expect (cadr (car (last segments))) :to-equal (point-max))
          (seq-mapn (lambda (segment next)
                      (expect (cadr segment) :to-equal (car next))
                      (expect (nth 2 segment) :not :to-equal (nth 2 next)))
                    segments (cdr segments))
          (dolist (segment segments)
            (dolist (pos (number-sequence (car segment) (1- (cadr segment))))
              (expect (get-text-property pos 'prisma-node-idx)
                      :to-equal (nth 2 segment)))))))))

;;;; match-nodes

(describe "prisma--match-nodes"

  (it "matches nodes with single-idx property regions"
    (with-temp-buffer
      (insert "AAABBB")
      (put-text-property 1 4 'prisma-node-idx 0)
      (put-text-property 4 7 'prisma-node-idx 1)
      (let* ((segs (prisma--scan-property-intervals))
             ;; Simulate two AST nodes covering the same ranges (0-based string)
             (children (list (list :type 'paragraph :start 0 :end 3)
                             (list :type 'paragraph :start 3 :end 6)))
             (matches (prisma--match-nodes children "AAABBB" segs)))
        (expect (aref matches 0) :to-equal 0)
        (expect (aref matches 1) :to-equal 1))))

  (it "returns nil for nodes in nil-property regions"
    (with-temp-buffer
      (insert "AAANEWNEWBBB")
      (put-text-property 1 4 'prisma-node-idx 0)
      ;; 4-10 is new text with no property
      (put-text-property 10 13 'prisma-node-idx 1)
      (let* ((segs (prisma--scan-property-intervals))
             (children (list (list :type 'paragraph :start 0 :end 3)
                             (list :type 'paragraph :start 3 :end 9)
                             (list :type 'paragraph :start 9 :end 12)))
             (matches (prisma--match-nodes children "AAANEWNEWBBB" segs)))
        (expect (aref matches 0) :to-equal 0)
        (expect (aref matches 1) :to-be nil) ; new content
        (expect (aref matches 2) :to-equal 1))))

  (it "resolves conflicts when multiple nodes claim same old-idx"
    (with-temp-buffer
      (insert "AAABBB")
      ;; Both regions have the same node-idx (simulating a split)
      (put-text-property 1 4 'prisma-node-idx 0)
      (put-text-property 4 7 'prisma-node-idx 0)
      (let* ((segs (prisma--scan-property-intervals))
             (children (list (list :type 'paragraph :start 0 :end 3)
                             (list :type 'paragraph :start 3 :end 6)))
             (matches (prisma--match-nodes children "AAABBB" segs)))
        ;; Both should be nil (conflict)
        (expect (aref matches 0) :to-be nil)
        (expect (aref matches 1) :to-be nil))))

  (it "handles mixed property regions within a node"
    (with-temp-buffer
      (insert "AAABBB")
      (put-text-property 1 3 'prisma-node-idx 0)
      (put-text-property 3 5 'prisma-node-idx 1)
      (put-text-property 5 7 'prisma-node-idx 2)
      (let* ((segs (prisma--scan-property-intervals))
             ;; One node spanning across properties 0 and 1
             (children (list (list :type 'paragraph :start 0 :end 4)
                             (list :type 'paragraph :start 4 :end 6)))
             (matches (prisma--match-nodes children "AAABBB" segs)))
        ;; First node has mixed properties -> nil
        (expect (aref matches 0) :to-be nil)
        (expect (aref matches 1) :to-equal 2)))))

;;;; build-unified-replacement

(describe "prisma--build-unified-replacement"

  (it "uses original source bytes for unchanged nodes"
    (let* ((children (list (list :type 'heading :start 0 :end 7)
                           (list :type 'paragraph :start 9 :end 19)))
           (mirror-text "* Title\n\nBody text.")
           (matches (vector 0 1))
           ;; Original source/mirror texts for the 2 nodes
           (source-texts (vector "# Title" "Body text."))
           (mirror-texts (vector "* Title" "Body text."))
           (result (prisma--build-unified-replacement
                    children mirror-text matches
                    source-texts mirror-texts 'markdown 'org)))
      ;; Both unchanged -> uses original source bytes joined with \n\n
      (expect result :to-equal "# Title\n\nBody text."))))

;;;; Positional gap fill and in-place patching

(defun prisma-test-segments (text &rest runs)
  "Return the property intervals of TEXT with node indices RUNS.
RUNS holds (START END IDX) triples in buffer positions."
  (with-temp-buffer
    (insert text)
    (dolist (run runs)
      (put-text-property (nth 0 run) (nth 1 run) 'prisma-node-idx (nth 2 run)))
    (prisma--scan-property-intervals)))

(defun prisma-test-nodes (&rest ranges)
  "Return paragraph nodes over RANGES, (START . END) string positions."
  (mapcar (lambda (range) (list :type 'paragraph :start (car range) :end (cdr range)))
          ranges))

(describe "prisma--match-nodes gap fill"

  (it "gives a node whose text lost its index the one index left over"
    (let ((segs (prisma-test-segments "AAANEWCCC" '(1 4 0) '(7 10 2)))
          (nodes (prisma-test-nodes '(0 . 3) '(3 . 6) '(6 . 9))))
      (expect (prisma--match-nodes nodes "" segs 3) :to-equal [0 1 2])
      (expect (prisma--match-nodes nodes "" segs) :to-equal [0 nil 2])
      (expect (prisma--match-nodes nodes "" segs 4) :to-equal [0 nil 2])))

  (it "fills no gap when the indices would go out of order"
    (let ((segs (prisma-test-segments "NEWBBBNEW" '(4 7 0)))
          (nodes (prisma-test-nodes '(0 . 3) '(3 . 6) '(6 . 9))))
      (expect (prisma--match-nodes nodes "" segs 3) :to-equal [nil 0 nil]))))

(describe "prisma--patchable-p"

  (it "patches around nodes the parser split, while their text is unchanged"
    (let ((segs (prisma-test-segments "AX\n\nB1\n\nB2" '(1 3 0) '(5 11 1))))
      (expect (prisma--patchable-p [0 nil nil] 2 (prisma-test-nodes '(0 . 2) '(4 . 6) '(8 . 10))
                                   "AX\n\nB1\n\nB2" ["AA" "B1\n\nB2"] segs)
              :to-be-truthy)))

  (it "does not patch around a node the parser split once its text changed"
    (let ((segs (prisma-test-segments "AX\n\nB1\n\nBX" '(1 3 0) '(5 11 1))))
      (expect (prisma--patchable-p [0 nil nil] 2 (prisma-test-nodes '(0 . 2) '(4 . 6) '(8 . 10))
                                   "AX\n\nB1\n\nBX" ["AA" "B1\n\nB2"] segs)
              :to-be nil)))

  (it "does not patch around a new node, whose text holds no index"
    (let ((segs (prisma-test-segments "AA\n\nBB\n\nA" '(1 3 0) '(5 7 1))))
      (expect (prisma--patchable-p [0 1 nil] 2 (prisma-test-nodes '(0 . 2) '(4 . 6) '(8 . 9))
                                   "AA\n\nBB\n\nA" ["AA" "BB"] segs)
              :to-be nil)))

  (it "does not patch when an old node is gone or out of order"
    (let ((segs (prisma-test-segments "AA\n\nBB" '(1 3 0) '(5 7 1)))
          (nodes (prisma-test-nodes '(0 . 2) '(4 . 6))))
      (expect (prisma--patchable-p [0 1] 3 nodes "AA\n\nBB" ["AA" "BB" "CC"] segs) :to-be nil)
      (expect (prisma--patchable-p [1 0] 2 nodes "AA\n\nBB" ["AA" "BB"] segs) :to-be nil)
      (expect (prisma--patchable-p [0 1] 2 nodes "AA\n\nBB" ["AA" "BB"] segs) :to-be-truthy))))

;;;; Cursor mapping

(defconst prisma-test-ranges
  (gen/let [n (gen/choose 0 4)
            src (gen/vector (gen/tuple (gen/choose 0 3) (gen/choose 1 9)) n)
            tgt (gen/vector (gen/tuple (gen/choose 0 3) (gen/choose 0 9)) n)
            pos (gen/choose 0 50)]
    (let ((nodes (lambda (sizes)
                   (cdr (seq-reduce (pcase-lambda (`(,end . ,nodes) `[,gap ,len])
                                      (cons (+ end gap len)
                                            (append nodes (list (list :type 'paragraph
                                                                      :start (+ end gap)
                                                                      :end (+ end gap len))))))
                                    sizes (list 0))))))
      (list pos (funcall nodes src) (funcall nodes tgt))))
  "Generator of (POS SOURCE-NODES TARGET-NODES), node lists of one length.")

(describe "prisma--map-position"

  (it "maps a position inside a node into the node of the same index, in order"
    (tc/checking "map position" (:num-tests 300 :seed 42)
        [[pos src tgt] prisma-test-ranges]
      (let ((found (prisma--find-node-at-pos pos src)))
        (expect (and found (eq (cdr found) (nth (car found) src))) :to-be (and found t))
        (expect (seq-find (lambda (node) (and (<= (prisma-model-start node) pos)
                                              (< pos (prisma-model-end node))))
                          src)
                :to-be (cdr found))
        (when-let* ((found)
                    (s (cdr found))
                    (target (nth (car found) tgt))
                    (mapped (prisma--map-position pos src tgt)))
          (expect (<= (prisma-model-start target) mapped (prisma-model-end target)) :to-be-truthy)
          (expect (prisma--map-position (prisma-model-start s) src tgt)
                  :to-equal (prisma-model-start target))
          (when (= (- (prisma-model-end s) (prisma-model-start s))
                   (- (prisma-model-end target) (prisma-model-start target)))
            (expect (- mapped (prisma-model-start target))
                    :to-equal (- pos (prisma-model-start s))))
          (when (< (1+ pos) (prisma-model-end s))
            (expect (<= mapped (prisma--map-position (1+ pos) src tgt)) :to-be-truthy))))))

  (it "maps a position between nodes in proportion to the whole text"
    (let ((src (prisma-test-nodes '(0 . 4) '(6 . 10)))
          (tgt (prisma-test-nodes '(0 . 8) '(10 . 20))))
      (expect (prisma--map-position 5 src tgt) :to-equal 10)
      (expect (prisma--map-position 30 src tgt) :to-equal 20)
      (expect (prisma--map-position 5 src nil) :to-equal 1)
      (expect (prisma--map-position 0 nil nil) :to-equal 0)
      (expect (prisma--map-position 7 nil (prisma-test-nodes '(0 . 3))) :to-equal 1))))

;;;; Format dispatch

(describe "Format dispatch"

  (it "knows the format, the target and the major mode of each format"
    (with-temp-buffer
      (expect (prisma--detect-source-format) :to-be nil)
      (setq major-mode 'gfm-mode)
      (expect (prisma--detect-source-format) :to-be 'markdown)
      (setq major-mode 'org-mode)
      (expect (prisma--detect-source-format) :to-be 'org))
    (expect (mapcar #'prisma--target-for-source '(markdown org rst)) :to-equal '(org markdown nil))
    (expect (mapcar #'prisma--major-mode-for-format '(org markdown rst))
            :to-equal '(org-mode markdown-mode fundamental-mode)))

  (it "signals for a format it has no parser or renderer for"
    (expect (prisma-parse 'rst "x") :to-throw 'error)
    (expect (prisma-render 'rst '(:type document)) :to-throw 'error)
    (expect (prisma-render-node 'rst '(:type document)) :to-throw 'error))

  (it "loads the parser or renderer of the format it is asked for"
    (spy-on 'require :and-call-through)
    (spy-on 'prisma-md-parse :and-return-value '(:type document))
    (let ((doc (prisma-model-document :children (list (prisma-model-paragraph)))))
      (prisma-parse 'org "x")
      (expect 'require :to-have-been-called-with 'prisma-org)
      (prisma-parse 'markdown "x")
      (expect 'require :to-have-been-called-with 'prisma-md)
      (dolist (call (list (lambda () (prisma-render 'org doc)) (lambda () (prisma-render 'markdown doc))
                          (lambda () (prisma-render-node 'org doc))
                          (lambda () (prisma-render-node 'markdown doc))))
        (spy-calls-reset 'require)
        (funcall call)
        (expect (spy-calls-count 'require) :to-equal 1)))))

;;;; prisma--same-structure-p

(describe "prisma--same-structure-p"

  (it "returns t for identity mapping [0 1 2] with n=3"
    (expect (prisma--same-structure-p (vector 0 1 2) 3)
            :to-be-truthy))

  (it "returns nil when a match is nil"
    (expect (prisma--same-structure-p (vector 0 nil 2) 3)
            :not :to-be-truthy))

  (it "returns nil for reordered matches [1 0 2]"
    (expect (prisma--same-structure-p (vector 1 0 2) 3)
            :not :to-be-truthy))

  (it "returns nil when length mismatches num-old-nodes"
    (expect (prisma--same-structure-p (vector 0 1) 3)
            :not :to-be-truthy)
    (expect (prisma--same-structure-p (vector 0 1 2 3) 3)
            :not :to-be-truthy))

  (it "returns t for empty matches with n=0"
    (expect (prisma--same-structure-p (vector) 0)
            :to-be-truthy)))
(provide 'prisma-text-diff-tests)

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
;;; prisma-text-diff-tests.el ends here
