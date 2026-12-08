;;;; tests/rotate-array-clockwise.lisp

(in-package #:quickutil-utilities.functional-test)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (install-utilities '(:rotate-array-clockwise)))

(def-suite rotate-array-clockwise :in functional-tests
  :description "Tests of the ROTATE-ARRAY-CLOCKWISE function.")

(in-suite rotate-array-clockwise)

(test rotate-array-clockwise-one-turn
  (is (equalp #2a((4 1) (5 2) (6 3))
              (rotate-array-clockwise #2a((1 2 3) (4 5 6))))))

(test rotate-array-clockwise-turns
  (let ((array #2a((1 2 3) (4 5 6))))
    (is (equalp array (rotate-array-clockwise array 0)))
    (is (equalp #2a((4 1) (5 2) (6 3)) (rotate-array-clockwise array 1)))
    (is (equalp #2a((6 5 4) (3 2 1)) (rotate-array-clockwise array 2)))
    (is (equalp #2a((3 6) (2 5) (1 4)) (rotate-array-clockwise array 3)))))

(test rotate-array-clockwise-turns-modulo-four
  (let ((array #2a((1 2 3) (4 5 6))))
    (is (equalp (rotate-array-clockwise array 1)
                (rotate-array-clockwise array 5)))
    (is (equalp (rotate-array-clockwise array 3)
                (rotate-array-clockwise array -1)))
    (is (equalp (rotate-array-clockwise array 2)
                (rotate-array-clockwise array -2)))))

(test rotate-array-clockwise-inverse
  (let ((array #2a((1 2 3) (4 5 6))))
    (is (equalp array (rotate-array-clockwise
                       (rotate-array-clockwise array) -1)))))

(test rotate-array-clockwise-fresh-copy
  (let* ((array (make-array '(2 2) :initial-contents '((1 2) (3 4))))
         (copy (rotate-array-clockwise array 4)))
    (is (equalp array copy))
    (is (not (eq array copy)))
    (setf (aref copy 0 0) 0)
    (is (= 1 (aref array 0 0)))))

(test rotate-array-clockwise-element-type
  (let* ((array (make-array '(2 3) :element-type 'character
                                   :initial-contents '("ab#" "c.d")))
         (rotated (rotate-array-clockwise array)))
    (is (equal (array-element-type array) (array-element-type rotated)))
    (is (equalp #2a((#\c #\a) (#\. #\b) (#\d #\#)) rotated))))

(test rotate-array-clockwise-simple-result
  (let ((array (make-array '(2 2) :initial-contents '((1 2) (3 4))
                                  :adjustable t)))
    (is (typep (rotate-array-clockwise array) 'simple-array))))

(test rotate-array-clockwise-zero-dimension
  (let ((array (make-array '(0 3))))
    (is (equal '(3 0) (array-dimensions (rotate-array-clockwise array))))
    (is (equal '(0 3) (array-dimensions (rotate-array-clockwise array 2))))))

(test rotate-array-clockwise-type-errors
  (signals type-error (rotate-array-clockwise "abc"))
  (signals type-error (rotate-array-clockwise #(#(1 2) #(3 4))))
  (signals type-error (rotate-array-clockwise '((1 2) (3 4))))
  (signals type-error (rotate-array-clockwise (make-array '(2 2 2))))
  (signals type-error (rotate-array-clockwise #2a((1 2) (3 4)) 1.5)))
