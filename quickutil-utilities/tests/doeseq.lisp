;;;; tests/doeseq.lisp

(in-package #:quickutil-utilities.functional-test)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (install-utilities '(:doeseq)))

(def-suite doeseq :in functional-tests
  :description "Tests of the DOESEQ macro.")

(in-suite doeseq)

(defmacro doeseq-visits ((count var seq) &rest elements)
  "Return the list of (COUNT . ELEMENTS) visited by DOESEQ over SEQ, in order."
  (let ((visits (gensym "VISITS")))
    `(let ((,visits '()))
       (doeseq (,count ,var ,seq (nreverse ,visits))
         (push (list ,(if (atom count) count (car count)) ,@elements) ,visits)))))

(test doeseq-list
  (is (equal '((0 a) (1 b) (2 c)) (doeseq-visits (i x '(a b c)) x))))

(test doeseq-vector
  (is (equal '((0 a) (1 b) (2 c)) (doeseq-visits (i x #(a b c)) x)))
  (is (equal '((0 #\a) (1 #\b)) (doeseq-visits (i x "ab") x))))

(test doeseq-vector-with-fill-pointer
  (let ((vector (make-array 4 :initial-contents '(a b c d) :fill-pointer 2)))
    (is (equal '((0 a) (1 b)) (doeseq-visits (i x vector) x)))))

(test doeseq-empty
  (is (equal '() (doeseq-visits (i x '()) x)))
  (is (equal '() (doeseq-visits (i x #()) x)))
  (is (equal '() (doeseq-visits (i x "") x))))

(test doeseq-count-start
  (is (equal '((1 a) (2 b)) (doeseq-visits ((i 1) x '(a b)) x)))
  (is (equal '((-3 a) (-2 b)) (doeseq-visits ((i -3) x #(a b)) x))))

(test doeseq-count-start-evaluated-once
  (let ((evaluations 0))
    (is (equal '((5 a) (6 b) (7 c))
               (doeseq-visits ((i (progn (incf evaluations) 5)) x '(a b c)) x)))
    (is (= 1 evaluations))))

(test doeseq-destructuring
  (is (equal '((0 a 1) (1 b 2)) (doeseq-visits (i (x y) '((a 1) (b 2))) x y)))
  (is (equal '((0 a) (1 b)) (doeseq-visits (i (x nil) #((a 1) (b 2))) x)))
  (is (equal '((0 a (1 2))) (doeseq-visits (i (x . y) '((a 1 2))) x y))))

(test doeseq-result
  (is (eq nil (doeseq (i x '(a b)))))
  (is (eq 'done (doeseq (i x '(a b) 'done))))
  (is (eq 'done (doeseq (i x '() 'done)))))

(test doeseq-return
  (is (equal '(1 b)
             (doeseq (i x #(a b c) 'unreached)
               (when (eq x 'b) (return (list i x)))))))

(test doeseq-evaluates-seq-once
  (let ((evaluations 0))
    (doeseq (i x (progn (incf evaluations) '(a b c))))
    (is (= 1 evaluations))))

(test doeseq-body-atoms
  ;; An atom in BODY is a form, not a LOOP keyword.
  (let ((count 0))
    (doeseq (i x '(a b))
      (incf count)
      x)
    (is (= 2 count))))

(test doeseq-non-sequence
  (signals error (doeseq (i x (identity 42)))))

(defvar *doeseq-body-expansions* 0
  "The number of times DOESEQ-COUNT-EXPANSION has been macroexpanded.")

(defmacro doeseq-count-expansion ()
  "Expand to NIL, incrementing *DOESEQ-BODY-EXPANSIONS*."
  (incf *doeseq-body-expansions*)
  nil)

(test doeseq-expands-body-once
  (let ((*doeseq-body-expansions* 0))
    (compile nil '(lambda (seq)
                   (doeseq (i x seq)
                     (doeseq-count-expansion))))
    (is (= 1 *doeseq-body-expansions*))))
