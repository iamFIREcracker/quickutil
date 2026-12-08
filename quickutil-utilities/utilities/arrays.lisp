(in-package #:quickutil-utilities.utilities)

(defutil rerank-array (:version (1 . 0)
                       :category (arrays orthogonality))
  "Reshape `array` to have dimensions specified by `dimensions`,
possibly with a different rank than the original. The dimensions of
`array` and the given `dimensions` must have the same total number of
elements."
  #>%%%>
  (defun rerank-array (dimensions array)
    %%DOC
    (check-type array array)
    (check-type dimensions (or list unsigned-byte))
    (let ((total-size (array-total-size array)))
      ;; Check that the dimensions are compatible.
      (assert (= total-size
                 (etypecase dimensions
                   (null 0)
                   (integer dimensions)
                   (list (reduce #'* dimensions))))
              (dimensions array)
              "The given dimensions ~S and the dimensions ~S of the given ~
               array must have the same total number of elements, ~D."
              dimensions
              (array-dimensions array)
              total-size)
      
      ;; Copy the array to the new one.
      (let ((reshaped (make-array dimensions
                                  :element-type (array-element-type array))))
        (dotimes (i total-size reshaped)
          (setf (row-major-aref reshaped i)
                (row-major-aref array i))))))
  %%%)

;;; XXX: Make generic?
(defutil vector-range (:version (1 . 0)
                       :category vectors)
  "Compute the equivalent of `(coerce (range a b :step step) 'vector)`."
  #>%%%>
  (defun vector-range (a b &key (step 1)
                                (key #'identity))
    %%DOC
    (assert (< a b))
    (let* ((len (- b a))
           (vec (make-array len :element-type 'integer
                                :initial-element 0)))
      (loop
        :for i :below len
        :for vi :from a :below b :by step
        :do (setf (aref vec i) (funcall key vi))
        :finally (return vec))))
  %%%)

(defutil vector-slice (:version (1 . 0)
                       :category vectors)
  "Compute the slice of a vector `v` at indexes `indexes`."
  #>%%%>
  (defun vector-slice (v indexes)
    %%DOC
    (let ((result (make-array (length indexes))))
      (loop
        :for n :from 0
        :for i :in indexes
        :do (setf (aref result n)
                  (aref v i))
        :finally (return result))))
  %%%)

(defutil vector-associative-reduce (:version (1 . 0)
                                    :category vectors)
  "Reduce `vector` with `associative-function`, using a divide-and-conquer
method."
  #>%%%>
  (defun vector-associative-reduce (vector associative-function)
    %%DOC
    (labels ((reduce-aux (lower upper)
               (declare (fixnum lower upper))
               (case (- upper lower)
                 ((0) (svref vector lower))
                 ((1) (funcall associative-function
                               (svref vector lower)
                               (svref vector upper)))
                 (otherwise (let ((mid (floor (+ lower upper) 2)))
                              (funcall associative-function
                                       (reduce-aux lower mid)
                                       (reduce-aux (1+ mid) upper)))))))
      (reduce-aux 0 (1- (length vector)))))
  %%%)

(defutil array-contents (:version (1 . 0)
                         :category (arrays lists))
  "Extract the contents of the array `array`, returning a value that
would be suitable to pass to the `:initial-contents` keyword argument of
`make-array`."
  #>%%%>
  (defun array-contents (array)
    %%DOC
    (let ((index -1))
      (labels ((collect-dimension (dimensions)
                 (if dimensions
                     (loop :repeat (car dimensions)
                           :collect (collect-dimension (cdr dimensions)))
                     (row-major-aref array (incf index)))))
        (collect-dimension (array-dimensions array)))))
  %%%)

(defutil contents-array (:version (1 . 0)
                         :category (arrays sequences))
  "Return a new array of rank `rank` holding the elements of `contents`, a
nesting of sequences `rank` levels deep (e.g. a list of strings, for the
default rank of 2), each element passed through `key`.  Inverse of
ARRAY-CONTENTS, given the same `rank` and `element-type`, for arrays of rank
1 or more with no zero dimension.

The dimensions are taken from the length of `contents` and of its first
element at each level; an empty sequence at some level makes that
dimension, and every dimension after it, zero.  Signal an error if any
sequence at a level has a different length.  `element-type` is passed to
MAKE-ARRAY.

    (contents-array '(\"#.\" \"..\"))
    => #2A((#\\# #\\.) (#\\. #\\.))

    (contents-array '(\"12\" \"34\") :key #'digit-char-p)
    => #2A((1 2) (3 4))"
  #>%%%>
  (defun contents-array (contents &key (rank 2) (key #'identity) (element-type t))
    %%DOC
    (check-type rank (integer 1))
    (let* ((dimensions (loop :for depth :below rank
                             :for level := contents
                               :then (and (plusp (length level)) (elt level 0))
                             :collect (length level)))
           (array (make-array dimensions :element-type element-type))
           (index -1))
      (labels ((fill-level (level dimensions)
                 (unless (= (length level) (first dimensions))
                   (error "CONTENTS-ARRAY: expected a sequence of length ~D, ~
                           got ~S."
                          (first dimensions) level))
                 (map nil (if (rest dimensions)
                              (lambda (sublevel)
                                (fill-level sublevel (rest dimensions)))
                              (lambda (element)
                                (setf (row-major-aref array (incf index))
                                      (funcall key element))))
                      level)))
        (fill-level contents dimensions))
      array))
  %%%)

(defutil dogrid (:version (1 . 0)
                 :category (arrays sequences))
  "Execute `body` once for each element of `grid`, in row-major order, with
`row` and `col` bound to its indices and `elt` bound to the element.  Then
return `result`; `row`, `col` and `elt` are not bound when `result` is
evaluated.  `body` is evaluated in an implicit block named NIL.

`grid` is either an array of rank 2, or a sequence of sequences, such as a
list of strings; in the latter case the rows may differ in length.  An
array of any other rank signals an error (a vector is treated as a sequence
of rows).

`row`, `col` and `elt` must be symbols: unlike DOESEQ, `elt` cannot be a
lambda list, because `body` is expanded once, inside a local function.

    (dogrid (i j ch '(\"#.\" \".#\"))
      (when (char= ch #\\#) (print (list i j))))
    >> (0 0)
    >> (1 1)
    => NIL"
  #>%%%>
  (defmacro dogrid ((row col elt grid &optional (result nil result?)) &body body)
    %%DOC
    (let ((grid$ (gensym "GRID"))
          (visit$ (gensym "VISIT"))
          (row-index$ (gensym "ROW-INDEX"))
          (col-index$ (gensym "COL-INDEX"))
          (row-sequence$ (gensym "ROW-SEQUENCE"))
          (element$ (gensym "ELEMENT")))
      `(block nil
         (let ((,grid$ ,grid))
           (flet ((,visit$ (,row ,col ,elt)
                    (declare (ignorable ,row ,col ,elt))
                    ,@body))
             (if (and (arrayp ,grid$) (/= (array-rank ,grid$) 1))
                 (progn
                   (unless (= (array-rank ,grid$) 2)
                     (error "DOGRID: expected an array of rank 2, got one of rank ~D."
                            (array-rank ,grid$)))
                   (dotimes (,row-index$ (array-dimension ,grid$ 0))
                     (dotimes (,col-index$ (array-dimension ,grid$ 1))
                       (,visit$ ,row-index$ ,col-index$
                                (aref ,grid$ ,row-index$ ,col-index$)))))
                 (let ((,row-index$ 0))
                   (map nil (lambda (,row-sequence$)
                              (let ((,col-index$ 0))
                                (map nil (lambda (,element$)
                                           (,visit$ ,row-index$ ,col-index$ ,element$)
                                           (incf ,col-index$))
                                     ,row-sequence$))
                              (incf ,row-index$))
                        ,grid$)))))
         ,@(when result? `(,result)))))
  %%%)

(defutil rotate-array-clockwise (:version (1 . 0)
                                 :category arrays)
  "Return a fresh array holding the elements of `array`, an array of rank
2, rotated `turns` quarter turns clockwise.  `turns` is an integer, taken
modulo 4; a negative `turns` rotates counter-clockwise.  An array of
dimensions (ROWS COLS) becomes one of dimensions (COLS ROWS) when `turns` is
odd.

The result is a simple array with the same element type as `array`, and it
is a fresh copy even when `turns` is a multiple of 4.  Signal a TYPE-ERROR
if `array` is not an array of rank 2, or `turns` is not an integer.

    (rotate-array-clockwise #2A((1 2 3) (4 5 6)))
    => #2A((4 1) (5 2) (6 3))

    (rotate-array-clockwise #2A((1 2 3) (4 5 6)) -1)
    => #2A((3 6) (2 5) (1 4))"
  #>%%%>
  (defun rotate-array-clockwise (array &optional (turns 1))
    %%DOC
    (check-type array (array * (* *)))
    (check-type turns integer)
    (destructuring-bind (rows cols) (array-dimensions array)
      (let* ((turns (mod turns 4))
             (result (make-array (if (evenp turns)
                                     (list rows cols)
                                     (list cols rows))
                                 :element-type (array-element-type array))))
        (dotimes (row rows result)
          (dotimes (col cols)
            (let ((element (aref array row col)))
              (ecase turns
                (0 (setf (aref result row col) element))
                (1 (setf (aref result col (- rows 1 row)) element))
                (2 (setf (aref result (- rows 1 row) (- cols 1 col)) element))
                (3 (setf (aref result (- cols 1 col) row) element)))))))))
  %%%)

(defutil reverse-array-column-order (:version (1 . 0)
                                     :category arrays)
  "Return a fresh array holding the elements of `array`, an array of rank
2, with the order of its columns reversed: column J of `array` becomes
column COLS-1-J of the result, where COLS is the number of columns.  The
rows keep their order, and so do the elements within each column; the
result is the left-right mirror image of `array`.

The result is a simple array with the same dimensions and element type as
`array`.  Signal a TYPE-ERROR if `array` is not an array of rank 2.

    (reverse-array-column-order #2A((1 2 3) (4 5 6)))
    => #2A((3 2 1) (6 5 4))"
  #>%%%>
  (defun reverse-array-column-order (array)
    %%DOC
    (check-type array (array * (* *)))
    (destructuring-bind (rows cols) (array-dimensions array)
      (let ((result (make-array (list rows cols)
                                :element-type (array-element-type array))))
        (dotimes (row rows result)
          (dotimes (col cols)
            (setf (aref result row (- cols 1 col))
                  (aref array row col)))))))
  %%%)

(defutil array-orientations (:version (1 . 0)
                             :depends-on (rotate-array-clockwise
                                          reverse-array-column-order)
                             :category arrays)
  "Return a list of the eight orientations of `array`, an array of rank 2:
the four rotations and the four reflections of the square.  Each is a fresh
array, in this order: `array` rotated 0, 1, 2 and 3 quarter turns
clockwise, then the same four with their column order reversed.  The first
element is therefore a copy of `array`.

The list always holds eight arrays: when `array` is symmetric, some of them
are EQUALP to each other.  When `array` is not square, the arrays alternate
between the dimensions (ROWS COLS) and (COLS ROWS).  Each has the element
type of `array`.  Signal a TYPE-ERROR if `array` is not an array of rank 2.

    (array-orientations #2A((1 2) (3 4)))
    => (#2A((1 2) (3 4)) #2A((3 1) (4 2)) #2A((4 3) (2 1)) #2A((2 4) (1 3))
        #2A((2 1) (4 3)) #2A((1 3) (2 4)) #2A((3 4) (1 2)) #2A((4 2) (3 1)))"
  #>%%%>
  (defun array-orientations (array)
    %%DOC
    (check-type array (array * (* *)))
    (let ((rotations (loop :for turns :below 4
                           :collect (rotate-array-clockwise array turns))))
      (append rotations
              (mapcar #'reverse-array-column-order rotations))))
  %%%)
