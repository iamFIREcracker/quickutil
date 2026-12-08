;;;; tests/lexicographic-predicate.lisp

(in-package #:quickutil-utilities.functional-test)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (install-utilities '(:lexicographic-predicate)))

(def-suite lexicographic-predicate :in functional-tests
  :description "Tests of the LEXICOGRAPHIC-PREDICATE function.")

(in-suite lexicographic-predicate)

(defun lexicographic-predicate-test-key (object)
  "A key function redefined by the test of late binding of symbols."
  object)

(test lexicographic-predicate-single-field
  (let ((ascending (lexicographic-predicate #'< #'identity))
        (descending (lexicographic-predicate #'> #'identity)))
    (is (eq t (funcall ascending 1 2)))
    (is (eq nil (funcall ascending 2 1)))
    (is (eq nil (funcall ascending 1 1)))
    (is (eq t (funcall descending 2 1)))
    (is (eq nil (funcall descending 1 2)))
    (is (eq nil (funcall descending 1 1)))))

(test lexicographic-predicate-tie-resolved-by-later-field
  (let ((predicate (lexicographic-predicate #'< #'first #'< #'second)))
    (is (eq t (funcall predicate '(1 2) '(1 3))))
    (is (eq nil (funcall predicate '(1 3) '(1 2))))
    (is (eq t (funcall predicate '(0 9) '(1 0))))
    (is (eq nil (funcall predicate '(1 0) '(0 9))))))

(test lexicographic-predicate-three-fields-mixed-directions
  (let ((predicate (lexicographic-predicate #'< #'first
                                            #'> #'second
                                            #'< #'third)))
    (is (eq t (funcall predicate '(1 5 0) '(2 0 0))))
    (is (eq t (funcall predicate '(1 5 0) '(1 4 0))))
    (is (eq nil (funcall predicate '(1 4 0) '(1 5 0))))
    (is (eq t (funcall predicate '(1 5 0) '(1 5 1))))
    (is (eq nil (funcall predicate '(1 5 1) '(1 5 0))))))

(test lexicographic-predicate-all-fields-tie
  (let ((predicate (lexicographic-predicate #'< #'first #'< #'second)))
    (is (eq nil (funcall predicate '(1 2 a) '(1 2 b))))
    (is (eq nil (funcall predicate '(1 2 b) '(1 2 a))))))

(test lexicographic-predicate-character-and-string-fields
  (let ((predicate (lexicographic-predicate #'char< #'car #'string< #'cdr)))
    (is (eq t (funcall predicate '(#\a . "zz") '(#\b . "aa"))))
    (is (eq nil (funcall predicate '(#\b . "aa") '(#\a . "zz"))))
    (is (eq t (funcall predicate '(#\a . "ab") '(#\a . "ac"))))
    (is (eq nil (funcall predicate '(#\a . "ac") '(#\a . "ab"))))
    (is (eq nil (funcall predicate '(#\a . "ab") '(#\a . "ab"))))))

(test lexicographic-predicate-identity-key-and-nesting
  (let* ((inner (lexicographic-predicate #'< #'first))
         (predicate (lexicographic-predicate #'< #'length inner #'identity)))
    (is (eq t (funcall predicate '(9) '(0 0))))
    (is (eq t (funcall predicate '(1 9) '(2 1))))
    (is (eq nil (funcall predicate '(2 1) '(1 9))))
    (is (eq nil (funcall predicate '(1 9) '(1 0))))
    (is (equal '((0) (3) (1 9) (2 1))
               (sort (list '(2 1) '(3) '(1 9) '(0)) predicate)))))

(test lexicographic-predicate-no-fields
  (let ((predicate (lexicographic-predicate)))
    (is (eq nil (funcall predicate 1 2)))
    (is (eq nil (funcall predicate 2 1)))
    (is (eq nil (funcall predicate 'a "b")))))

(test lexicographic-predicate-later-keys-not-called
  (let* ((call-count 0)
         (counting-key (lambda (object)
                         (incf call-count)
                         (second object)))
         (predicate (lexicographic-predicate #'< #'first #'< counting-key)))
    (is (eq t (funcall predicate '(1 0) '(2 0))))
    (is (eq nil (funcall predicate '(2 0) '(1 0))))
    (is (= 0 call-count))
    (is (eq t (funcall predicate '(1 0) '(1 1))))
    (is (= 2 call-count))))

(test lexicographic-predicate-no-reverse-call-on-last-field
  (let* ((call-count 0)
         (counting-less-than (lambda (x y)
                               (incf call-count)
                               (< x y)))
         (predicate (lexicographic-predicate counting-less-than #'identity)))
    (is (eq nil (funcall predicate 2 1)))
    (is (= 1 call-count))
    (setf call-count 0)
    (is (eq nil (funcall predicate 1 1)))
    (is (= 1 call-count))
    (setf call-count 0)
    (let ((two-fields (lexicographic-predicate #'< #'first
                                               counting-less-than #'second)))
      (is (eq nil (funcall two-fields '(1 2) '(1 1))))
      (is (= 1 call-count)))))

(test lexicographic-predicate-symbol-designators
  (let ((with-symbols (lexicographic-predicate '< 'car '> 'cdr))
        (with-functions (lexicographic-predicate #'< #'car #'> #'cdr))
        (objects '((2 . 1) (1 . 1) (1 . 3) (0 . 0) (2 . 5))))
    (is (equal (sort (copy-list objects) with-functions)
               (sort (copy-list objects) with-symbols)))
    (is (equal '((0 . 0) (1 . 3) (1 . 1) (2 . 5) (2 . 1))
               (sort (copy-list objects) with-symbols)))))

(test lexicographic-predicate-symbol-redefinition
  (let ((original-definition (fdefinition 'lexicographic-predicate-test-key))
        (predicate (lexicographic-predicate
                    #'< 'lexicographic-predicate-test-key)))
    (unwind-protect
         (progn
           (is (eq t (funcall predicate 1 2)))
           (setf (fdefinition 'lexicographic-predicate-test-key)
                 (lambda (object) (- object)))
           (is (eq nil (funcall predicate 1 2)))
           (is (eq t (funcall predicate 2 1))))
      (setf (fdefinition 'lexicographic-predicate-test-key)
            original-definition))))

(test lexicographic-predicate-odd-argument-count
  (signals error (lexicographic-predicate #'<))
  (signals error (lexicographic-predicate #'< #'first #'<)))

(test lexicographic-predicate-type-errors
  (signals type-error (lexicographic-predicate 42 #'identity))
  (signals type-error (lexicographic-predicate #'< "first"))
  (signals type-error (lexicographic-predicate #'< #'first 42 #'second)))

(test lexicographic-predicate-store-value-restart
  (let ((key-replaced (handler-bind ((type-error
                                       (lambda (condition)
                                         (store-value #'identity condition))))
                        (lexicographic-predicate #'< 42)))
        (predicate-replaced (handler-bind ((type-error
                                             (lambda (condition)
                                               (store-value #'< condition))))
                              (lexicographic-predicate 42 #'identity))))
    (is (eq t (funcall key-replaced 1 2)))
    (is (eq nil (funcall key-replaced 2 1)))
    (is (eq t (funcall predicate-replaced 1 2)))
    (is (eq nil (funcall predicate-replaced 2 1)))))

(test lexicographic-predicate-undefined-function-symbols
  (finishes (lexicographic-predicate #'< nil))
  (finishes (lexicographic-predicate :no-such-function #'identity))
  (signals undefined-function
    (funcall (lexicographic-predicate #'< (make-symbol "UNDEFINED-KEY")) 1 2))
  (signals undefined-function
    (funcall (lexicographic-predicate (make-symbol "UNDEFINED-PREDICATE")
                                      #'identity)
             1 2)))

(test lexicographic-predicate-sort-and-stable-sort
  (is (equal '(#C(5 2) #C(0 1) #C(1 1))
             (sort (list #C(1 1) #C(0 1) #C(5 2))
                   (lexicographic-predicate #'> #'imagpart #'< #'realpart))))
  (is (equal '((0 5) (1 7) (1 2))
             (sort (list '(1 2) '(0 5) '(1 7))
                   (lexicographic-predicate #'< #'first #'> #'second))))
  (is (equal '((1 a) (1 c) (1 b) (2 a) (2 b))
             (stable-sort (list '(2 b) '(1 a) '(1 c) '(2 a) '(1 b))
                          (lexicographic-predicate #'< #'first
                                                   #'string< (lambda (object)
                                                               (if (eq (second object) 'b)
                                                                   "z"
                                                                   "a")))))))
