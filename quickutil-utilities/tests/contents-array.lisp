;;;; tests/contents-array.lisp

(in-package #:quickutil-utilities.functional-test)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (install-utilities '(:contents-array :array-contents)))

(def-suite contents-array :in functional-tests
  :description "Tests of the CONTENTS-ARRAY function.")

(in-suite contents-array)

(test contents-array-list-of-strings
  (let ((array (contents-array '("#.S" "..#"))))
    (is (equal '(2 3) (array-dimensions array)))
    (is (equalp #2a((#\# #\. #\S) (#\. #\. #\#)) array))))

(test contents-array-accepts-any-sequence
  (is (equalp #2a((1 2) (3 4)) (contents-array '((1 2) (3 4)))))
  (is (equalp #2a((1 2) (3 4)) (contents-array #(#(1 2) #(3 4)))))
  (is (equalp #2a((1 2) (3 4)) (contents-array (list #(1 2) '(3 4))))))

(test contents-array-key
  (is (equalp #2a((1 2 3) (4 5 6))
              (contents-array '("123" "456") :key #'digit-char-p))))

(test contents-array-element-type
  (let ((array (contents-array '("10" "01") :key #'digit-char-p
                                            :element-type 'bit)))
    (is (equal (upgraded-array-element-type 'bit) (array-element-type array)))
    (is (equalp #2a((1 0) (0 1)) array))))

(test contents-array-rank
  (is (equalp #((1 2) (3 4)) (contents-array '((1 2) (3 4)) :rank 1)))
  (is (equalp #3a(((1 2) (3 4)) ((5 6) (7 8)))
              (contents-array '(((1 2) (3 4)) ((5 6) (7 8))) :rank 3))))

(test contents-array-empty
  (is (equal '(0 0) (array-dimensions (contents-array '()))))
  (is (equal '(2 0) (array-dimensions (contents-array '("" ""))))))

(test contents-array-ragged-contents-signal-error
  (signals error (contents-array '("ab" "c")))
  (signals error (contents-array '("a" "bc")))
  (signals error (contents-array '("" "a")))
  (signals error (contents-array '(((1 2)) ((1))) :rank 3))
  (signals error (contents-array '(() ((1 2))) :rank 3))
  (signals error (contents-array '(((1 2) (3 4)) ((5 6))) :rank 3))
  (signals error (contents-array '(((1 2) (3 4)) ((5 6) (7))) :rank 3))
  (signals error (contents-array '("ab" "cd") :rank 3)))

(test contents-array-rank-must-be-positive
  (signals error (contents-array '((1 2)) :rank 0)))

(test contents-array-inverts-array-contents
  (let ((contents '((1 2 3) (4 5 6))))
    (is (equal contents (array-contents (contents-array contents)))))
  (let ((contents '(((1 2) (3 4)) ((5 6) (7 8)))))
    (is (equal contents (array-contents (contents-array contents :rank 3))))))
