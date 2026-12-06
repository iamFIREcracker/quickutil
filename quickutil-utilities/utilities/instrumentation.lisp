(in-package #:quickutil-utilities.utilities)

(defutil execution-time (:version (1 . 0)
                         :category instrumentation)
  "Return the number of milliseconds it takes to execute `body`. Also
returns the result as the second value."
  #>%%%>
  (defmacro execution-time (&body body)
    %%DOC
    (let ((tm (gensym))
          (res (gensym)))
      ;; This is coded very particularly to be as accurate as possible.
      `(let* ((,tm (get-internal-real-time))
              (,res (progn ,@body))
              (,tm (floor (* 1000 (- (get-internal-real-time) ,tm))
                          internal-time-units-per-second)))
         (values ,tm ,res))))
  %%%)

(defutil psx (:version (1 . 0)
              :category instrumentation)
  "PRETTY-PRINT `form`.

The macro ultimately expands into `form`; this makes it particularly convenient
to wrap a reader macro expression with this macro, and see what it expands to
without altering the original behavior.

Examples:

> (psx [oddp _])
; (LAMBDA (&OPTIONAL %1 &REST %&)
;   (DECLARE (IGNORABLE %1 %&))
;   (LET ((% %1) (_ %1))
;     (DECLARE (IGNORABLE % _))
;     (ODDP _)))
#<FUNCTION (LAMBDA (&OPTIONAL %1 &REST %&)) {B800F9678B}>

> (mapcar (psx [oddp _]) (list 1 2 3))
; (LAMBDA (&OPTIONAL %1 &REST %&)
;   (DECLARE (IGNORABLE %1 %&))
;   (LET ((% %1) (_ %1))
;     (DECLARE (IGNORABLE % _))
;     (ODDP _)))
(T NIL T)
"
  #>%%%>
  (defmacro psx (form)
    %%DOC
    `(progn
       (pprint ',form)
       ,form))
  %%%)

(defutil pmx (:version (1 . 0)
              :category instrumentation)
  "MACROEXPAND-1 `form` and then PRETTY-PRINT it.

The macro utlimately expands into `form`; this makes it particularly convenient
to wrap an expression with this macro, and see what the expression expands to
without altering the original behavior.
"
  #>%%%>
  (defmacro pmx (form)
    %%DOC
    `(progn
       (pprint (macroexpand-1 ',form))
       ,form))
  %%%)

(defutil dbg (:version (1 . 0)
              :category printing)
  "Print `args` to screen, separated by a space, and followed by a newline.
Returns the first arg."
  #>%%%>
  (defun dbg (&rest args)
    %%DOC
    (format t "~{~A~^ ~}" args)
    (terpri)
    (finish-output)
    (first args))
  %%%)

(defutil dbgl (:version (1 . 0)
               :category printing)
  "Print each of `args` on its own line, labeled with its source form, then
print an empty line.  Values are printed readably (with PRIN1), so the string
\"1\" is distinguishable from the number 1.  Returns no values.

Example:

    (let ((n 1) (s \"1\"))
      (dbgl n s (+ n 2)))
    >> N 1
    >> S \"1\"
    >> (+ N 2) 3
    >>
"
  #>%%%>
  (defmacro dbgl (&rest args)
    %%DOC
    `(progn
       ,@(mapcar (lambda (arg) `(format t "~A ~S~%" ,(prin1-to-string arg) ,arg))
                 args)
       (terpri)
       (finish-output)
       (values)))
  %%%)
