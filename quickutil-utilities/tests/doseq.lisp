;;;; tests/doseq.lisp

(in-package #:quickutil-utilities.functional-test)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (install-utilities '(:doseq)))

(def-suite doseq :in functional-tests
  :description "Tests of the DOSEQ macro.")

(in-suite doseq)

(defmacro doseq-visits ((var seq) &rest elements)
  "Return the list of ELEMENTS visited by DOSEQ over SEQ, in order."
  (let ((visits (gensym "VISITS")))
    `(let ((,visits '()))
       (doseq (,var ,seq (nreverse ,visits))
         (push (list ,@elements) ,visits)))))

(test doseq-list
  (is (equal '((a) (b) (c)) (doseq-visits (x '(a b c)) x))))

(test doseq-vector
  (is (equal '((a) (b) (c)) (doseq-visits (x #(a b c)) x)))
  (is (equal '((#\a) (#\b)) (doseq-visits (x "ab") x))))

(test doseq-vector-with-fill-pointer
  (let ((vector (make-array 4 :initial-contents '(a b c d) :fill-pointer 2)))
    (is (equal '((a) (b)) (doseq-visits (x vector) x)))))

(test doseq-empty
  (is (equal '() (doseq-visits (x '()) x)))
  (is (equal '() (doseq-visits (x #()) x)))
  (is (equal '() (doseq-visits (x "") x))))

(test doseq-destructuring
  (is (equal '((a 1) (b 2)) (doseq-visits ((x y) '((a 1) (b 2))) x y)))
  (is (equal '((a) (b)) (doseq-visits ((x nil) #((a 1) (b 2))) x)))
  (is (equal '((a (1 2))) (doseq-visits ((x . y) '((a 1 2))) x y))))

(test doseq-result
  (is (eq nil (doseq (x '(a b)))))
  (is (eq 'done (doseq (x '(a b) 'done))))
  (is (eq 'done (doseq (x '() 'done)))))

(test doseq-return
  (is (eq 'b (doseq (x #(a b c) 'unreached)
               (when (eq x 'b) (return x))))))

(test doseq-evaluates-seq-once
  (let ((evaluations 0))
    (doseq (x (progn (incf evaluations) '(a b c))))
    (is (= 1 evaluations))))

(test doseq-body-atoms
  ;; An atom in BODY is a form, not a LOOP keyword.
  (let ((count 0))
    (doseq (x '(a b))
      (incf count)
      x)
    (is (= 2 count))))

(test doseq-non-sequence
  (signals error (doseq (x (identity 42)))))

(defvar *doseq-body-expansions* 0
  "The number of times DOSEQ-COUNT-EXPANSION has been macroexpanded.")

(defmacro doseq-count-expansion ()
  "Expand to NIL, incrementing *DOSEQ-BODY-EXPANSIONS*."
  (incf *doseq-body-expansions*)
  nil)

(test doseq-expands-body-once
  (let ((*doseq-body-expansions* 0))
    (compile nil '(lambda (seq)
                   (doseq (x seq)
                     (doseq-count-expansion))))
    (is (= 1 *doseq-body-expansions*))))
