;;;; quickutil-utilities-functional-test.asd

(asdf:defsystem #:quickutil-utilities-functional-test
  :description "Functional tests of the behaviour of individual utilities."
  :license "See LICENSE file."
  :depends-on ("quickutil-utilities" "fiveam")
  :serial t
  :components ((:module tests
                :serial t
                :components ((:file "package")
                             (:file "looping")
                             (:file "contents-array")
                             (:file "dogrid")
                             (:file "rotate-array-clockwise")
                             (:file "reverse-array-column-order")
                             (:file "array-orientations")
                             (:file "lexicographic-predicate")
                             (:file "memoizing")
                             (:file "doeseq")
                             (:file "doseq"))))
  :perform (asdf:test-op (o c)
             (uiop:symbol-call '#:quickutil-utilities.functional-test '#:run-tests)))
