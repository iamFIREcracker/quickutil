;;;; tests/package.lisp

(defpackage #:quickutil-utilities.functional-test
  (:use #:cl #:fiveam)
  (:export #:run-tests))

(in-package #:quickutil-utilities.functional-test)

(def-suite functional-tests
  :description "Functional tests of the behaviour of individual utilities.")

(defun install-utilities (utilities)
  "Evaluate, in the current package, the source code of UTILITIES and of the
utilities they depend on, as emitted by EMIT-UTILITY-CODE."
  (let ((code (quickutil-utilities:emit-utility-code :utilities utilities
                                                     :emit-in-package-form nil))
        (eof (gensym "EOF")))
    (with-input-from-string (stream code)
      (loop :for form := (read stream nil eof)
            :until (eq form eof)
            :do (eval form)))))

(defun run-tests ()
  "Run every functional test; return T if all of them passed."
  (run! 'functional-tests))
