;;; prisma-tests.el --- Tests for prisma -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Unit tests for the intermediary model.  Its constructors and accessors
;;  run in every parse and render, so the round-trip properties cover them.
;;
;;; Code:

(require 'buttercup)
(require 'test-check)
(require 'prisma)
(require 'prisma-model)
(require 'prisma-test-gen)

(defun prisma-test-strip (node)
  "Return NODE without positions and source format, its children too."
  (list (prisma-model-type node)
        (prisma-model-props node)
        (mapcar #'prisma-test-strip (prisma-model-children node))))

(describe "prisma-model"

  (it "recognizes only plists with a type as nodes"
    (expect (prisma-model-node-p (prisma-model-node 'text :props '(:value "hi")))
            :to-be-truthy)
    (expect (prisma-model-node-p nil) :to-be nil)
    (expect (prisma-model-node-p "string") :to-be nil)
    (expect (prisma-model-node-p 42) :to-be nil)
    (expect (prisma-model-node-p '(1 2 3)) :to-be nil))

  (it "hashes two nodes alike exactly when their content is equal"
    (tc/checking "content hash" (:num-tests 200 :seed 42)
        [a prisma-test-gen-block
         b prisma-test-gen-block
         same gen/boolean
         offset gen/nat]
      (let* ((one (prisma-test-gen-placed a 0 'org))
             (other (prisma-test-gen-placed (if same a b) offset 'markdown))
             (hash (prisma-model-content-hash one)))
        (expect hash :to-match "\\`[0-9a-f]\\{40\\}\\'")
        (expect (equal hash (prisma-model-content-hash other))
                :to-be (equal (prisma-test-strip one) (prisma-test-strip other)))))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
;;; prisma-tests.el ends here
