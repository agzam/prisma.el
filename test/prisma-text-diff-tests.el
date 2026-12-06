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
      (expect result :to-equal "# Title\n\nBody text.")))

  (it "re-renders changed nodes while preserving unchanged ones"
    (let* ((children (list (list :type 'heading :start 0 :end 7)
                           (list :type 'paragraph :start 9 :end 19)))
           (mirror-text "* Title\n\nNew text!!")
           (matches (vector 0 1))
           (source-texts (vector "# Title" "Body text."))
           (mirror-texts (vector "* Title" "Body text."))
           (result (prisma--build-unified-replacement
                    children mirror-text matches
                    source-texts mirror-texts 'markdown 'org)))
      ;; Heading unchanged (original source), paragraph re-rendered
      (expect result :to-match "^# Title\n\n")
      (expect result :to-match "New text!!")))

  (it "handles unmatched (new) nodes"
    (let* ((children (list (list :type 'heading :start 0 :end 7)
                           (list :type 'paragraph :start 9 :end 22)
                           (list :type 'paragraph :start 24 :end 34)))
           (mirror-text "* Title\n\nNew paragraph\n\nBody text.")
           (matches (vector 0 nil 1))
           (source-texts (vector "# Title" "Body text."))
           (mirror-texts (vector "* Title" "Body text."))
           (result (prisma--build-unified-replacement
                    children mirror-text matches
                    source-texts mirror-texts 'markdown 'org)))
      ;; Heading and last paragraph from source, middle is new
      (expect result :to-match "^# Title")
      (expect result :to-match "New paragraph")
      (expect result :to-match "Body text\\.$"))))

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
