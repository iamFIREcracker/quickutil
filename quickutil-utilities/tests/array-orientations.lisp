;;;; tests/array-orientations.lisp

(in-package #:quickutil-utilities.functional-test)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (install-utilities '(:array-orientations)))

(def-suite array-orientations :in functional-tests
  :description "Tests of the ARRAY-ORIENTATIONS function.")

(in-suite array-orientations)

(test array-orientations-order
  (is (equalp (list #2a((1 2) (3 4)) #2a((3 1) (4 2))
                    #2a((4 3) (2 1)) #2a((2 4) (1 3))
                    #2a((2 1) (4 3)) #2a((1 3) (2 4))
                    #2a((3 4) (1 2)) #2a((4 2) (3 1)))
              (array-orientations #2a((1 2) (3 4))))))

(test array-orientations-all-distinct-for-asymmetric-array
  (let ((orientations (array-orientations #2a((1 2) (3 4)))))
    (is (= 8 (length (remove-duplicates orientations :test #'equalp))))))

(test array-orientations-keeps-duplicates
  (let ((orientations (array-orientations #2a((1 1) (1 1)))))
    (is (= 8 (length orientations)))
    (is (= 1 (length (remove-duplicates orientations :test #'equalp))))))

(test array-orientations-identity-first-and-fresh
  (let* ((array (make-array '(2 2) :initial-contents '((1 2) (3 4))))
         (orientations (array-orientations array)))
    (is (equalp array (first orientations)))
    (is (notany (lambda (orientation) (eq orientation array)) orientations))
    (is (= 8 (length (remove-duplicates orientations :test #'eq))))))

(test array-orientations-non-square-dimensions
  (is (equal '((2 3) (3 2) (2 3) (3 2) (2 3) (3 2) (2 3) (3 2))
             (mapcar #'array-dimensions
                     (array-orientations #2a((1 2 3) (4 5 6)))))))

(test array-orientations-element-type
  (let ((array (make-array '(2 2) :element-type 'character
                                  :initial-contents '("#." ".."))))
    (is (every (lambda (orientation)
                 (equal (array-element-type array)
                        (array-element-type orientation)))
               (array-orientations array)))))

(test array-orientations-zero-dimension
  (is (equal '((0 3) (3 0) (0 3) (3 0) (0 3) (3 0) (0 3) (3 0))
             (mapcar #'array-dimensions
                     (array-orientations (make-array '(0 3)))))))

(test array-orientations-emits-its-dependencies
  "ARRAY-ORIENTATIONS must work when only it, and what it depends on, is
installed.  The other test files of this system install its dependencies in
the same package, so check the emitted code rather than the package."
  (let ((code (quickutil-utilities:emit-utility-code
               :utilities '(:array-orientations)
               :emit-in-package-form nil))
        (eof (gensym "EOF")))
    (let ((defined-functions
            (with-input-from-string (stream code)
              (loop :for form := (read stream nil eof)
                    :until (eq form eof)
                    :when (and (consp form) (eq 'defun (first form)))
                      :collect (second form)))))
      (is (member 'rotate-array-clockwise defined-functions))
      (is (member 'reverse-array-column-order defined-functions))
      (is (member 'array-orientations defined-functions)))))

(test array-orientations-type-errors
  (signals type-error (array-orientations "abc"))
  (signals type-error (array-orientations #(#(1 2) #(3 4))))
  (signals type-error (array-orientations '((1 2) (3 4))))
  (signals type-error (array-orientations (make-array '(2 2 2)))))
