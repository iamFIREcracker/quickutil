;;;; tests/memoizing.lisp

(in-package #:quickutil-utilities.functional-test)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (install-utilities '(:memoizing :recursively)))

(def-suite memoizing :in functional-tests
  :description "Tests of the MEMOIZING macro.")

(in-suite memoizing)

(test memoizing-body-runs-once-per-distinct-key
  (let ((table (make-hash-table))
        (call-count 0))
    (flet ((square (n)
             (memoizing (table n)
               (incf call-count)
               (* n n))))
      (is (= 4 (square 2)))
      (is (= 1 call-count))
      (is (= 4 (square 2)))
      (is (= 1 call-count))
      (is (= 9 (square 3)))
      (is (= 2 call-count))
      (is (= 9 (square 3)))
      (is (= 4 (square 2)))
      (is (= 2 call-count)))))

(test memoizing-caches-nil
  (let ((table (make-hash-table))
        (call-count 0))
    (flet ((nothing (n)
             (memoizing (table n)
               (incf call-count)
               nil)))
      (is (eq nil (nothing 1)))
      (is (eq nil (nothing 1)))
      (is (= 1 call-count)))))

(test memoizing-single-key-with-eql-table
  (let ((table (make-hash-table))
        (call-count 0))
    (flet ((lookup (key)
             (memoizing (table key)
               (incf call-count)
               (list key))))
      (is (equal '(42) (lookup 42)))
      (is (equal '(42) (lookup 42)))
      (is (equal '(alpha) (lookup 'alpha)))
      (is (equal '(alpha) (lookup 'alpha)))
      (is (= 2 call-count))
      (is (= 2 (hash-table-count table)))
      (is (equal '(42) (gethash 42 table)))
      (is (equal '(alpha) (gethash 'alpha table))))))

(test memoizing-single-string-key-with-equal-table
  (let ((table (make-hash-table :test 'equal))
        (call-count 0))
    (flet ((size (string)
             (memoizing (table string)
               (incf call-count)
               (length string))))
      (is (= 3 (size (copy-seq "abc"))))
      (is (= 3 (size (copy-seq "abc"))))
      (is (= 1 call-count))
      (is (= 3 (gethash "abc" table))))))

(test memoizing-multi-part-key-with-equal-table
  (let ((table (make-hash-table :test 'equal))
        (call-count 0))
    (flet ((sum (a b)
             (memoizing (table a b)
               (incf call-count)
               (+ a b))))
      (is (= 3 (sum 1 2)))
      (is (= 3 (sum 1 2)))
      (is (= 3 (sum 2 1)))
      (is (= 2 call-count))
      (is (= 3 (gethash '(1 2) table))))))

(test memoizing-multi-part-key-with-equalp-table
  (let ((table (make-hash-table :test 'equalp))
        (call-count 0))
    (flet ((tagged-length (tag vector)
             (memoizing (table tag vector)
               (incf call-count)
               (length vector))))
      (is (= 2 (tagged-length :size (vector 1 2))))
      (is (= 2 (tagged-length :size (vector 1 2))))
      (is (= 1 call-count))
      (is (= 3 (tagged-length :size (vector 1 2 3))))
      (is (= 2 call-count)))))

(test memoizing-multi-part-key-with-eq-or-eql-table-signals
  (signals error
    (memoizing ((make-hash-table) 1 2) :value))
  (signals error
    (memoizing ((make-hash-table :test 'eql) 1 2) :value))
  (signals error
    (memoizing ((make-hash-table :test #'eql) 1 2 3) :value))
  (signals error
    (memoizing ((make-hash-table :test 'eq) 1 2) :value))
  (signals error
    (memoizing ((make-hash-table :test #'eq) 1 2) :value))
  (let ((message (handler-case
                     (progn (memoizing ((make-hash-table) 1 2) :value) nil)
                   (error (condition) (princ-to-string condition)))))
    (is (stringp message))
    (is (eql 0 (search "MEMOIZING: " message)))
    (is (search "EQUAL" message))))

(test memoizing-single-and-zero-key-parts-do-not-signal
  (finishes (memoizing ((make-hash-table :test 'eql) 1) :value))
  (finishes (memoizing ((make-hash-table :test 'eq) 'alpha) :value))
  (let ((table (make-hash-table))
        (call-count 0))
    (flet ((constant ()
             (memoizing (table)
               (incf call-count)
               :constant)))
      (is (eq :constant (constant)))
      (is (eq :constant (constant)))
      (is (= 1 call-count))
      (is (eq :constant (gethash nil table))))))

(test memoizing-shared-table-with-tag-key-parts
  (let ((table (make-hash-table :test 'equal))
        (straight-count 0)
        (quadrant-count 0))
    (flet ((straight (step)
             (memoizing (table :straight step)
               (incf straight-count)
               (list :straight step)))
           (quadrant (step)
             (memoizing (table :quadrant step)
               (incf quadrant-count)
               (list :quadrant step))))
      (is (equal '(:straight 1) (straight 1)))
      (is (equal '(:quadrant 1) (quadrant 1)))
      (is (equal '(:straight 1) (straight 1)))
      (is (equal '(:quadrant 1) (quadrant 1)))
      (is (= 1 straight-count))
      (is (= 1 quadrant-count))
      (is (= 2 (hash-table-count table))))))

(test memoizing-single-list-key-collides-with-multi-part-key
  (let ((table (make-hash-table :test 'equal))
        (multi-part-count 0)
        (single-count 0))
    (is (eq :multi-part
            (memoizing (table 1 2)
              (incf multi-part-count)
              :multi-part)))
    (is (eq :multi-part
            (memoizing (table (list 1 2))
              (incf single-count)
              :single)))
    (is (= 1 multi-part-count))
    (is (= 0 single-count))
    (is (= 1 (hash-table-count table)))))

(test memoizing-returns-exactly-one-value
  (let ((table (make-hash-table)))
    (is (equal '(1) (multiple-value-list
                     (memoizing (table :key) (values 1 2 3)))))
    (is (equal '(1) (multiple-value-list
                     (memoizing (table :key) (values 1 2 3)))))
    (is (equal '(nil) (multiple-value-list
                       (memoizing (table :none) (values)))))
    (is (equal '(nil) (multiple-value-list
                       (memoizing (table :none) (values)))))))

(test memoizing-does-not-capture-caller-variables
  (let ((res :res)
        (res? :res?)
        (key :key)
        (memo :memo)
        (value :value)
        (table (make-hash-table)))
    (is (equal '(:res :res? :key :memo :value)
               (memoizing (table 1)
                 (list res res? key memo value))))
    (is (equal '(:res :res? :key :memo :value)
               (memoizing ((make-hash-table :test 'equal) 1 2)
                 (list res res? key memo value))))
    (is (hash-table-p (memoizing ((make-hash-table) 1) table)))))

(test memoizing-evaluates-table-and-key-parts-once-in-order
  (let* ((order '())
         (table (make-hash-table :test 'equal))
         (result (memoizing ((progn (push :table order) table)
                             (progn (push :first order) 1)
                             (progn (push :second order) 2))
                   :value)))
    (is (eq :value result))
    (is (equal '(:table :first :second) (reverse order))))
  (let ((order '())
        (table (make-hash-table :test 'equal))
        (call-count 0))
    (flet ((lookup ()
             (memoizing ((progn (push :table order) table)
                         (progn (push :first order) 1)
                         (progn (push :second order) 2))
               (incf call-count)
               :value)))
      (is (eq :value (lookup)))
      (setf order '())
      (is (eq :value (lookup)))
      (is (= 1 call-count))
      (is (equal '(:table :first :second) (reverse order)))))
  (let* ((order '())
         (table (make-hash-table))
         (result (memoizing ((progn (push :table order) table)
                             (progn (push :only order) 1))
                   :value)))
    (is (eq :value result))
    (is (equal '(:table :only) (reverse order)))))

(test memoizing-return-from-enclosing-block
  (let ((table (make-hash-table)))
    (is (eq :escaped
            (block outer
              (memoizing (table 1)
                (return-from outer :escaped))
              :not-escaped)))
    (is (eq :escaped
            (block nil
              (memoizing (table 2)
                (return :escaped))
              :not-escaped)))
    (is (= 0 (hash-table-count table)))))

(test memoizing-recursively-fibonacci
  (flet ((fibonacci (n)
           (let ((table (make-hash-table)))
             (recursively ((n n))
               (memoizing (table n)
                 (if (< n 2)
                     n
                     (+ (recur (- n 1)) (recur (- n 2)))))))))
    (is (= 55 (fibonacci 10)))
    (is (= 23416728348467685 (fibonacci 80)))))
