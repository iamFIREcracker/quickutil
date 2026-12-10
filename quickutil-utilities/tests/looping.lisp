;;;; tests/looping.lisp

(in-package #:quickutil-utilities.functional-test)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (install-utilities '(:looping)))

(def-suite looping :in functional-tests
  :description "Tests of the LOOPING macro.")

(in-suite looping)

(test looping-append-only
  (is (equal '(a b c) (looping (dolist (x '((a) () (b c))) (append! x)))))
  (is (equal nil (looping (append! nil))))
  (is (equal nil (looping (append! nil) (append! nil)))))

(test looping-append-empty-list-between-collects
  "APPEND! of NIL must not lose track of the tail of the result."
  (is (equal '(1 2) (looping (collect! 1) (append! nil) (collect! 2))))
  (is (equal '(1) (looping (append! nil) (collect! 1))))
  (is (equal '(0 1 2 3 4)
             (looping (collect! 0)
                      (append! (list 1 2))
                      (append! nil)
                      (append! (list 3))
                      (collect! 4)))))

(test looping-append-does-not-modify-argument
  "A COLLECT! following an APPEND! must not modify the appended list."
  (let ((xs (list 10 20)))
    (is (equal '(1 10 20 2) (looping (collect! 1) (append! xs) (collect! 2))))
    (is (equal '(10 20) xs)))
  (let ((xs (list 10 20)))
    (is (equal '(10 20 30) (looping (append! xs) (append! (list 30)))))
    (is (equal '(10 20) xs))))

(test looping-append-returns-argument
  (let ((xs (list 1 2)))
    (looping (is (eq xs (append! xs))))))

(test looping-minimize-maximize
  (is (= 1 (looping (dolist (x '(3 1 2)) (minimize! x)))))
  (is (= 3 (looping (dolist (x '(3 1 2)) (maximize! x)))))
  (is (equal '(c) (looping (dolist (p '((a b) (c) (d e f))) (minimize! p :key #'length)))))
  (is (equal '(d e f) (looping (dolist (p '((a b) (c) (d e f))) (maximize! p :key #'length)))))
  (is (= 3 (looping (dolist (x '(3 1 2)) (minimize! x :predicate #'>)))))
  (is (eq nil (looping (dolist (x '()) (minimize! x))))))

(test looping-minimize-maximize-nil-item
  "An item that is NIL must be compared like any other item."
  (is (equal nil (looping (dolist (p '((a b) () (c))) (minimize! p :key #'length)))))
  (is (equal nil (looping (dolist (p '(() (a b) (c))) (minimize! p :key #'length)))))
  (is (equal nil (looping (dolist (p '((a) (b c) ())) (maximize! p :key (lambda (p) (if p 0 1)))))))
  (is (equal '(a b) (looping (dolist (p '(() (a b) (c))) (maximize! p :key #'length))))))

(defun looping-expansion-error-message (form)
  "Return the report of the error signaled by macroexpanding FORM, or NIL if
the expansion succeeds."
  (handler-case (progn (macroexpand-1 form) nil)
    (error (e) (princ-to-string e))))

(test looping-without-reduce-keyword
  "A body that references no reduce keyword must signal an error that says so."
  (dolist (form '((looping)
                  (looping (print 1))
                  (looping (looping (collect! 1)))))
    (let ((message (looping-expansion-error-message form)))
      (is (and message (search "LOOPING body references none of" message))
          "~S signaled ~S" form message)))
  (is (null (looping-expansion-error-message '(looping (collect! 1))))))

(test looping-spr
  "SPR! must work when only LOOPING, and what it depends on, is installed."
  (is (string= "a1b" (looping (spr! "a") (spr! 1 "b"))))
  (is (string= "0123" (looping (dotimes (i 4) (spr! i))))))

(test looping-gethash
  "GETHASH! must be a place into a hash table LOOPING creates and returns."
  (let ((table (looping (dolist (x '(a b a c a)) (incf (gethash! x 0))))))
    (is (hash-table-p table))
    (is (= 3 (hash-table-count table)))
    (is (= 3 (gethash 'a table)))
    (is (= 1 (gethash 'b table)))
    (is (= 1 (gethash 'c table))))
  (let ((table (looping (dolist (p '((a 1) (b 2) (a 3)))
                          (push (second p) (gethash! (first p)))))))
    (is (equal '(3 1) (gethash 'a table)))
    (is (equal '(2) (gethash 'b table))))
  (let ((table (looping (dolist (p '((a 1) (a 1) (a 2)))
                          (pushnew (second p) (gethash! (first p)))))))
    (is (equal '(2 1) (gethash 'a table))))
  (let ((table (looping (dolist (p '((a 1) (b 2) (a 3)))
                          (or (gethash! (first p))
                              (setf (gethash! (first p)) (second p)))))))
    (is (= 1 (gethash 'a table)))
    (is (= 2 (gethash 'b table)))))

(test looping-gethash-values
  "GETHASH! must return both values of GETHASH."
  (looping
    (is (equal '(nil nil) (multiple-value-list (gethash! 'a))))
    (is (equal '(0 nil) (multiple-value-list (gethash! 'a 0))))
    (setf (gethash! 'a) nil)
    (is (equal '(nil t) (multiple-value-list (gethash! 'a 0))))))

(test looping-gethash-never-called
  (let ((table (looping (when nil (setf (gethash! 'a) 1)))))
    (is (hash-table-p table))
    (is (zerop (hash-table-count table)))))

(test looping-gethash-default-test
  "Without a :HASH-TABLE clause, the table must have the MAKE-HASH-TABLE
default test, EQL."
  (let ((table (looping (dolist (s (list (copy-seq "a") (copy-seq "a")))
                          (incf (gethash! s 0))))))
    (is (eq 'eql (hash-table-test table)))
    (is (= 2 (hash-table-count table)))))

(test looping-gethash-hash-table-clause
  "The arguments of the :HASH-TABLE clause must be evaluated and passed to
MAKE-HASH-TABLE."
  (let ((table (looping (:hash-table :test 'equal)
                 (dolist (s (list (copy-seq "a") (copy-seq "a") "b"))
                   (incf (gethash! s 0))))))
    (is (eq 'equal (hash-table-test table)))
    (is (= 2 (gethash "a" table)))
    (is (= 1 (gethash "b" table))))
  (let* ((test #'equalp)
         (table (looping (:hash-table :test test :size 7)
                  (setf (gethash! (vector 1 2)) t))))
    (is (eq 'equalp (hash-table-test table)))
    (is (gethash (vector 1 2) table)))
  (let ((table (looping (:hash-table) (setf (gethash! 'a) 1))))
    (is (eq 'eql (hash-table-test table)))))

(test looping-gethash-errors
  (let ((message (looping-expansion-error-message
                  '(looping (collect! 1) (setf (gethash! 'a) 1)))))
    (is (and message (search "Cannot use" message)) "~S" message))
  (dolist (form '((looping (setf (gethash! 'a) 1) (collect! 1))
                  (looping (incf (gethash! 'a 0)) (sum! 1))))
    (let ((message (looping-expansion-error-message form)))
      (is (and message (search "together with GETHASH!" message))
          "~S signaled ~S" form message)))
  (let ((message (looping-expansion-error-message
                  '(looping (:hash-table :test 'equal) (collect! 1)))))
    (is (and message (search "requires GETHASH!" message)) "~S" message))
  (let ((message (looping-expansion-error-message
                  '(looping (:hash-table :test 'equal)))))
    (is (and message (search "LOOPING body references none of" message)) "~S" message)))

(defun looping-cycle-step (x)
  "Advance X along the sequence 0 1 2 5 4 6 4 6 ..., whose transient has
length 4 and whose period is 2."
  (mod (1+ (* x x)) 11))

(test looping-cycle-docstring-examples
  (is (equal '(4 2 6)
             (looping
               (do ((x 0 (mod (1+ (* x x)) 11)))
                   (nil)
                 (cycle! x)))))
  (is (= 6
         (let ((x 0))
           (destructuring-bind (start length index)
               (looping
                 (loop (cycle! x)
                       (setf x (mod (1+ (* x x)) 11))))
             (declare (ignore start))
             (dotimes (i (mod (- 1000000001 index) length))
               (declare (ignorable i))
               (setf x (mod (1+ (* x x)) 11)))
             x)))))

(test looping-cycle-fixed-point
  (is (equal '(0 1 1) (looping (cycle! 'a) (cycle! 'a)))))

(test looping-cycle-no-repeat
  (is (null (looping (dolist (x '(a b c)) (cycle! x))))))

(test looping-cycle-returns-step-index
  (looping
    (is (= 0 (cycle! 'a)))
    (is (= 1 (cycle! 'b)))
    (is (= 2 (cycle! 'c)))))

(test looping-cycle-default-test
  "Keys must be compared with EQUAL, without a :HASH-TABLE clause and with a
clause that gives no :TEST."
  (is (equal '(0 1 1) (looping (cycle! (list 1 2)) (cycle! (list 1 2)))))
  (is (equal '(0 1 1) (looping (:hash-table :size 10)
                        (cycle! (list 1 2))
                        (cycle! (list 1 2))))))

(test looping-cycle-hash-table-clause-test
  "The :TEST of the :HASH-TABLE clause must take precedence over EQUAL."
  (is (equal '(0 1 1) (looping (:hash-table :test 'equalp)
                        (cycle! (copy-seq "ab"))
                        (cycle! (copy-seq "AB"))))))

(test looping-cycle-state-modified-in-place
  "A state modified in place must be usable through a fresh key derived from it."
  (let ((v (vector 1 2 3)))
    (is (equal '(0 3 3)
               (looping
                 (loop (cycle! (coerce v 'list))
                       (let ((e (aref v 0)))
                         (replace v v :start2 1)
                         (setf (aref v 2) e))))))
    (is (equalp #(1 2 3) v))))

(test looping-cycle-jump-ahead
  "Advancing (MOD (- target index) length) steps from the returned state must
reach the state after `target` steps."
  (loop for (target expected) in '((6 4) (7 6) (10 4) (1000000000 4) (1000000001 6))
        do (let ((x 0))
             (destructuring-bind (start length index)
                 (looping
                   (loop (cycle! x)
                         (setf x (looping-cycle-step x))))
               (is (equal '(4 2 6) (list start length index)))
               (is (= 4 x))
               (loop repeat (mod (- target index) length)
                     do (setf x (looping-cycle-step x)))
               (is (= expected x) "target ~D: expected ~D, got ~D"
                   target expected x)))))

(test looping-cycle-errors
  (let ((message (looping-expansion-error-message
                  '(looping (cycle! 1) (sum! 1)))))
    (is (and message (search "Cannot use" message) (search "together with" message))
        "~S" message))
  (let ((message (looping-expansion-error-message
                  '(looping (:hash-table :test 'equal) (sum! 1)))))
    (is (and message (search "requires GETHASH! or CYCLE!" message)) "~S" message)))

(test looping-cycle-nested
  "A nested LOOPING that uses CYCLE! must not count for the outer form."
  (let ((message (looping-expansion-error-message
                  '(looping (looping (cycle! 1))))))
    (is (and message (search "LOOPING body references none of" message)) "~S" message))
  (is (equal '((0 1 1))
             (looping (collect! (looping (cycle! 'a) (cycle! 'a)))))))

(test looping-cycle-early-exit
  "The throw must happen before the rest of the body runs, so a counter
incremented after CYCLE! equals the returned index."
  (let ((counter 0))
    (destructuring-bind (start length index)
        (looping
          (loop (cycle! (mod counter 3))
                (incf counter)))
      (declare (ignore start length))
      (is (= index counter)))))
