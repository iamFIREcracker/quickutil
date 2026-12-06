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
