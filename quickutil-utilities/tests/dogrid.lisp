;;;; tests/dogrid.lisp

(in-package #:quickutil-utilities.functional-test)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (install-utilities '(:dogrid)))

(def-suite dogrid :in functional-tests
  :description "Tests of the DOGRID macro.")

(in-suite dogrid)

(defun dogrid-visits (grid)
  "Return the list of (ROW COL ELT) visited by DOGRID over GRID, in order."
  (let ((visits '()))
    (dogrid (row col elt grid (nreverse visits))
      (push (list row col elt) visits))))

(defparameter *dogrid-expected-visits*
  '((0 0 #\#) (0 1 #\.) (0 2 #\S) (1 0 #\.) (1 1 #\.) (1 2 #\#)))

(test dogrid-sequence-of-sequences
  (is (equal *dogrid-expected-visits* (dogrid-visits '("#.S" "..#"))))
  (is (equal *dogrid-expected-visits* (dogrid-visits #("#.S" "..#"))))
  (is (equal *dogrid-expected-visits*
             (dogrid-visits '((#\# #\. #\S) #(#\. #\. #\#))))))

(test dogrid-two-dimensional-array
  (is (equal *dogrid-expected-visits*
             (dogrid-visits (make-array '(2 3) :initial-contents '("#.S" "..#"))))))

(test dogrid-rows-of-different-length
  (is (equal '((0 0 a) (0 1 b) (2 0 c)) (dogrid-visits '((a b) () (c))))))

(test dogrid-empty
  (is (equal '() (dogrid-visits '())))
  (is (equal '() (dogrid-visits (make-array '(0 3))))))

(test dogrid-result
  (is (eq nil (dogrid (row col elt '("ab")))))
  (is (eq 'done (dogrid (row col elt '("ab") 'done)))))

(test dogrid-result-evaluated-outside-bindings
  (is (equal '(outer-row outer-col outer-elt)
             (let ((row 'outer-row) (col 'outer-col) (elt 'outer-elt))
               (dogrid (row col elt '("ab") (list row col elt)))))))

(test dogrid-ignored-variables-do-not-warn
  (multiple-value-bind (function warnings-p failure-p)
      (compile nil '(lambda () (dogrid (row col elt '("ab")))))
    (declare (ignore function))
    (is (not warnings-p))
    (is (not failure-p))))

(defvar *dogrid-body-expansions* 0
  "The number of times DOGRID-COUNT-EXPANSION has been macroexpanded.")

(defmacro dogrid-count-expansion ()
  "Expand to NIL, incrementing *DOGRID-BODY-EXPANSIONS*."
  (incf *dogrid-body-expansions*)
  nil)

(test dogrid-expands-body-once
  (let ((*dogrid-body-expansions* 0))
    (compile nil '(lambda (grid)
                   (dogrid (row col elt grid)
                     (dogrid-count-expansion))))
    (is (= 1 *dogrid-body-expansions*))))

(test dogrid-return
  (is (equal '(1 2)
             (dogrid (row col elt '("#.." "..S" "S..") 'unreached)
               (when (char= elt #\S) (return (list row col)))))))

(test dogrid-evaluates-grid-once
  (let ((evaluations 0))
    (dogrid (row col elt (progn (incf evaluations) '("ab" "cd"))))
    (is (= 1 evaluations))))

(test dogrid-body-declarations
  (is (= 10 (let ((sum 0))
              (dogrid (row col elt '((1 2) (3 4)) sum)
                (declare (ignore row col) (type fixnum elt))
                (incf sum elt))))))

(test dogrid-array-of-other-rank-signals-error
  (signals error (dogrid (row col elt (make-array '(2 2 2)))))
  (signals error (dogrid (row col elt (make-array '())))))
