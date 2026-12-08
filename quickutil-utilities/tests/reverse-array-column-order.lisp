;;;; tests/reverse-array-column-order.lisp

(in-package #:quickutil-utilities.functional-test)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (install-utilities '(:reverse-array-column-order)))

(def-suite reverse-array-column-order :in functional-tests
  :description "Tests of the REVERSE-ARRAY-COLUMN-ORDER function.")

(in-suite reverse-array-column-order)

(test reverse-array-column-order-mirrors-left-right
  (is (equalp #2a((3 2 1) (6 5 4))
              (reverse-array-column-order #2a((1 2 3) (4 5 6))))))

(test reverse-array-column-order-keeps-row-order
  (is (equalp #2a((1) (2) (3))
              (reverse-array-column-order #2a((1) (2) (3))))))

(test reverse-array-column-order-involution
  (let ((array #2a((1 2 3) (4 5 6))))
    (is (equalp array (reverse-array-column-order
                       (reverse-array-column-order array))))))

(test reverse-array-column-order-fresh-copy
  (let* ((array (make-array '(2 1) :initial-contents '((1) (2))))
         (copy (reverse-array-column-order array)))
    (is (equalp array copy))
    (is (not (eq array copy)))
    (setf (aref copy 0 0) 0)
    (is (= 1 (aref array 0 0)))))

(test reverse-array-column-order-element-type
  (let* ((array (make-array '(2 2) :element-type 'character
                                   :initial-contents '("#." "ab")))
         (reversed (reverse-array-column-order array)))
    (is (equal (array-element-type array) (array-element-type reversed)))
    (is (equalp #2a((#\. #\#) (#\b #\a)) reversed))))

(test reverse-array-column-order-simple-result
  (let ((array (make-array '(2 2) :initial-contents '((1 2) (3 4))
                                  :adjustable t)))
    (is (typep (reverse-array-column-order array) 'simple-array))))

(test reverse-array-column-order-zero-dimension
  (is (equal '(0 3) (array-dimensions
                     (reverse-array-column-order (make-array '(0 3))))))
  (is (equal '(3 0) (array-dimensions
                     (reverse-array-column-order (make-array '(3 0)))))))

(test reverse-array-column-order-type-errors
  (signals type-error (reverse-array-column-order "abc"))
  (signals type-error (reverse-array-column-order #(#(1 2) #(3 4))))
  (signals type-error (reverse-array-column-order '((1 2) (3 4))))
  (signals type-error (reverse-array-column-order (make-array '(2 2 2)))))
