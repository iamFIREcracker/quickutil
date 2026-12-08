(in-package #:quickutil-utilities.utilities)

(defutil fix (:version (1 . 0)
              :category functional)
  "Apply the fixed-point combinator, also known as the Y-combinator,
to the function `F : (A -> B) -> A -> B`."
  #>%%%>
  (defun fix (f)
    %%DOC
    ((lambda (x) (funcall x x))
     (lambda (x) (funcall f (lambda (y)
                              (funcall (funcall x x) y))))))
  %%%)

(defutil flip (:version (1 . 0)
               :category functional)
  "Return a function whose argument order of a binary function `f` is reversed."
  #>%%%>
  (defun flip (f)
    %%DOC
    #'(lambda (y x)
        (funcall f x y)))
  %%%)

(defutil applyable (:version (1 . 0)
                    :category functional)
  "Given a function `fun`, return a variadic function which results in `fun` being called on the passed argument list. (Note: `fun` will *not* be applied to the passed argument list.)

The resulting function is able to be applied to lists as a result (hence \"appliable\")."
  #>%%%>
  (defun applyable (fun)
    %%DOC
    (lambda (&rest args)
      (funcall fun args)))
  %%%)

(defutil applying (:version (1 . 0)
                   :category functional)
  "Given a function `fun`, return a unary function whose result is applying `fun` to the single argument."
  #>%%%>
  (defun applying (fun)
    %%DOC
    (lambda (arg)
      (apply fun arg)))
  %%%)

(defutil compose-apply (:version (1 . 0)
                        :category functional)
  "Create a variadic function whose result is applying the function `fun` to results obtained by applying each of `funs` to the argument list.

Example:

```
    (defvar average-values (compose-apply '/ '+ (applyable 'length)))
    (defvar average-list (compose-apply '/ (applying '+) 'length))

    (funcall average-values 1 2 3) => 2
    (funcall average-list '(1 2 3) => 2
```
"
  #>%%%>
  (defun compose-apply (fun &rest funs)
    %%DOC
    (lambda (&rest args)
      (apply fun (mapcar (lambda (fun) (apply fun args)) funs))))
  %%%)

(defutil lexicographic-predicate (:version (1 . 0)
                                  :category functional)
  "Return a predicate of two arguments A and B that orders objects field by
field.  `predicates-and-keys` alternates a predicate and a key, predicate
first: PREDICATE-1 KEY-1 PREDICATE-2 KEY-2 ...  For each field in turn, the
key is applied to A and to B, and the predicate to the two results: if it is
true for A's key and B's key, return T; if it is true for B's key and A's
key, return NIL; otherwise the keys are equivalent and the next field
decides.  Return NIL when every field is equivalent, and for every pair when
no field is given.  The reverse call is not made for the last field.

Equality is derived as incomparability, so fields may mix directions and
element types.  Each predicate must be strict: a predicate such as #'<= is
true for equal keys, which makes the result true for both orders of such a
pair and, in a non-final field, keeps later fields from being consulted.
When every predicate is a strict weak ordering, so is the result, and it is
suitable for SORT, STABLE-SORT and MERGE.  Keys of a later field are
computed only when every earlier field is equivalent.  Symbols are called
as given, not resolved when the predicate is built.

Signal an ERROR if the number of arguments is odd, and a TYPE-ERROR if an
argument is neither a function nor a symbol.

    (sort (list #C(1 1) #C(0 1) #C(5 2))
          (lexicographic-predicate #'> #'imagpart #'< #'realpart))
    => (#C(5 2) #C(0 1) #C(1 1))

    (sort (list '(1 2) '(0 5) '(1 7))
          (lexicographic-predicate #'< #'first #'> #'second))
    => ((0 5) (1 7) (1 2))

    (sort (list '(2 1) '(3) '(1 9) '(0))
          (lexicographic-predicate #'< #'length
                                   (lexicographic-predicate #'< #'first)
                                   #'identity))
    => ((0) (3) (1 9) (2 1))"
  #>%%%>
  (defun lexicographic-predicate (&rest predicates-and-keys)
    %%DOC
    (unless (evenp (length predicates-and-keys))
      (error "LEXICOGRAPHIC-PREDICATE: predicates and keys must come in pairs, got ~D argument~:P."
             (length predicates-and-keys)))
    (let ((fields (copy-list predicates-and-keys)))
      (loop :for cell :on fields
            :do (check-type (car cell) (or function symbol)))
      (lambda (a b)
        (loop :for cell :on fields :by #'cddr
              :do (let* ((predicate (first cell))
                         (key (second cell))
                         (key-a (funcall key a))
                         (key-b (funcall key b)))
                    (cond ((funcall predicate key-a key-b)
                           (return t))
                          ((null (cddr cell))
                           (return nil))
                          ((funcall predicate key-b key-a)
                           (return nil))))))))
  %%%)
