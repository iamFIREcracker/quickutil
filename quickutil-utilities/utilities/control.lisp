(in-package #:quickutil-utilities.utilities)

(defutil dorange (:version (1 . 0)
                  :category (language control))
  "Binds `var` to all the distinct values in the range [`from`, `to`[, with
`step` step (note: `to` is excluded), and runs `body` inside that
lexical environmnet."
  #>%%%>
  (defmacro dorange ((var from to &optional (step 1) (result nil result?)) &body body)
    %%DOC
    (let ((step-g (gensym "step"))
          (to-g (gensym "to")))
      `(do* ((,step-g ,step)
             (,to-g ,to)
             (,var ,from (+ ,var ,step-g)))
         ((if (>= ,step-g 0) (>= ,var ,to-g) (<= ,var ,to-g))
          ,@(when result? `(,result)))
         ,@body)))
  %%%)

(defutil dorangei (:version (1 . 0)
                   :category (language control))
  "Like DORANGE, `to` is inclusive (the range is: [`from`, `to`])."
  #>%%%>
  (defmacro dorangei ((var from to &optional (step 1) (result nil result?)) &body body)
    %%DOC
    (let ((step-g (gensym "step"))
          (to-g (gensym "to")))
      `(do* ((,step-g ,step)
             (,to-g ,to)
             (,var ,from (+ ,var ,step-g)))
         ((if (>= ,step-g 0) (> ,var ,to-g) (< ,var ,to-g))
          ,@(when result? `(,result)))
         ,@body)))
  %%%)

(defutil until (:version (1 . 0)
                :category (language control))
  "Executes `body` until `expression` is true."
  #>%%%>
  (defmacro until (expression &body body)
    %%DOC
    `(do ()
         (,expression)
       ,@body))
  %%%)

(defutil until-stable (:version (1 . 0)
                       :depends-on (with-gensyms)
                       :category (language control))
  "Executes `body` repeatedly until two consecutive evaluations of `expression`
are equivalent under `test` (EQL by default), and returns that final value.
`expression` is evaluated once before the first iteration, and once after each
execution of `body`; `body` therefore always runs at least once.

The test is specified by placing `:test` and a function designator in front of
`body`.

Note: the previous value is retained by reference, not copied.  If
`expression` returns the same object on every evaluation, and `body` mutates it
in place, the loop terminates after the first iteration.

Examples:

    (until-stable (length queue)
      (expand queue))

    (until-stable (current-state machine) :test #'equal
      (step-machine machine))
"
  #>%%%>
  (defmacro until-stable (expression &body body)
    %%DOC
    (let ((test '#'eql))
      (when (eq (first body) :test)
        (setf test (second body)
              body (cddr body)))
      (with-gensyms (test$ previous current)
        `(let* ((,test$ ,test)
                (,previous ,expression)
                (,current nil))
           (loop
             (progn ,@body)
             (setf ,current ,expression)
             (when (funcall ,test$ ,previous ,current)
               (return ,current))
             (setf ,previous ,current))))))
  %%%)

#+#:excluded (test test-until-stable-default-test
                   (let ((n 0))
                     (is (= (until-stable (min n 5) (incf n)) 5))
                     ;; N reaches 5, then one more pass confirms the value is stable
                     (is (= n 6))))

#+#:excluded (test test-until-stable-runs-body-at-least-once
                   (let ((runs 0))
                     (is (= (until-stable 42 (incf runs)) 42))
                     (is (= runs 1))))

#+#:excluded (test test-until-stable-custom-test
                   (let ((n 0))
                     ;; fresh lists are never EQL, but they are EQUAL
                     (is (equal (until-stable (list (min n 3)) :test #'equal (incf n))
                                '(3))))
                   (let ((x 1d0))
                     (is (< (abs (- (until-stable x :test (lambda (a b) (< (abs (- a b)) 1d-12))
                                      (setf x (/ (+ x (/ 2 x)) 2)))
                                    (sqrt 2d0)))
                            1d-12))))

#+#:excluded (test test-until-stable-evaluates-test-once
                   (let ((n 0)
                         (evaluations 0))
                     (until-stable (min n 5) :test (progn (incf evaluations) #'eql)
                       (incf n))
                     (is (= evaluations 1))))

#+#:excluded (test test-until-stable-symbol-as-first-body-form
                   (let ((n 0))
                     (is (= (until-stable (min n 2) n (incf n)) 2))))

#+#:excluded (test test-until-stable-retains-reference
                   ;; documented pitfall: the same mutated object always compares EQL
                   (let ((items (list 0))
                         (runs 0))
                     (until-stable items
                       (incf runs)
                       (push runs (cdr items)))
                     (is (= runs 1))))

(defutil while (:version (1 . 0)
                :category (language control))
  "Executes `body` while `expression` is true."
  #>%%%>
  (defmacro while (expression &body body)
    %%DOC
    `(loop while ,expression do
       ,@body))
  %%%)

(defutil until-changed (:version (1 . 0)
                        :depends-on (with-gensyms)
                        :category (language control))
  "Executes `body` repeatedly until `expression` evaluates to a value that is
not equivalent under `test` (EQL by default) to its initial value, and returns
that new value.  `expression` is evaluated once before the first iteration, and
once after each execution of `body`; `body` therefore always runs at least
once.

The test is specified by placing `:test` and a function designator in front of
`body`.

Note: the initial value is retained by reference, not copied.  If `expression`
returns the same object on every evaluation, and `body` mutates it in place,
the loop never terminates.

Examples:

    (until-changed (position-of player)
      (advance-clock))

    (until-changed (current-state machine) :test #'equal
      (step-machine machine))
"
  #>%%%>
  (defmacro until-changed (expression &body body)
    %%DOC
    (let ((test '#'eql))
      (when (eq (first body) :test)
        (setf test (second body)
              body (cddr body)))
      (with-gensyms (test$ initial current)
        `(let* ((,test$ ,test)
                (,initial ,expression)
                (,current nil))
           (loop
             (progn ,@body)
             (setf ,current ,expression)
             (unless (funcall ,test$ ,initial ,current)
               (return ,current)))))))
  %%%)

#+#:excluded (test test-until-changed-default-test
                   (let ((n 0))
                     (is (= (until-changed (floor n 4) (incf n)) 1))
                     (is (= n 4))))

#+#:excluded (test test-until-changed-runs-body-at-least-once
                   (let ((runs 0))
                     (is (= (until-changed runs (incf runs)) 1))
                     (is (= runs 1))))

#+#:excluded (test test-until-changed-stops-at-first-different-value
                   ;; 0 0 0 1: the loop stops at the first value that differs from 0
                   (let ((samples (list 0 0 0 1 1 2)))
                     (is (= (until-changed (first samples) (pop samples)) 1))
                     (is (equal samples '(1 1 2)))))

#+#:excluded (test test-until-changed-custom-test
                   (let ((n 0))
                     ;; fresh lists are never EQL, but they are EQUAL
                     (is (equal (until-changed (list (floor n 4)) :test #'equal (incf n))
                                '(1)))
                     (is (= n 4))))

#+#:excluded (test test-until-changed-evaluates-test-once
                   (let ((n 0)
                         (evaluations 0))
                     (until-changed (floor n 4) :test (progn (incf evaluations) #'eql)
                       (incf n))
                     (is (= evaluations 1))))

#+#:excluded (test test-until-changed-symbol-as-first-body-form
                   (let ((n 0))
                     (is (= (until-changed (floor n 2) n (incf n)) 1))))

(defutil repeat (:version (1 . 0)
                 :category (language control))
  "Runs BODY N times."
  #>%%%>
  (defmacro repeat (n &body body)
    %%DOC
    `(loop repeat ,n do ,@body))
  %%%)

(defutil looping (:version (1 . 0)
                  :depends-on (let1 aif with-gensyms spr)
                  :category (language misc))
  "Run `body` with the accumulation operators below locally bound, and return
the result they accumulate.  The values of the forms of `body` are discarded.

Operators, each with the initial value of the result:

  (COLLECT! item)                                          Initial value: NIL
    Add `item` at the end of the result list.

  (APPEND! list)                                           Initial value: NIL
    Add the elements of `list` at the end of the result list.  `list` is
    copied, never modified.  Returns `list`.

  (ADJOIN! item &key (test 'equal) key)                    Initial value: NIL
    Add `item` at the front of the result list unless it is already a
    member, as by ADJOIN.  The default test is EQUAL, not ADJOIN's EQL.  The
    result lists the items in reverse order of first occurrence.

  (PUSH! item)                                             Initial value: NIL
    Add `item` at the front of the result list, so the result lists the
    items in reverse order.

  (SUM! number)                                              Initial value: 0
  (MULTIPLY! number)                                         Initial value: 1
    Add `number` to, or multiply it into, the result.

  (COUNT! form)                                              Initial value: 0
    Add 1 to the result when `form` is non-NIL.

  (MINIMIZE! item &key (predicate '<) (key 'identity))     Initial value: NIL
  (MAXIMIZE! item &key (predicate '>) (key 'identity))     Initial value: NIL
    Make `item` the result when it is the first item, or when
    (FUNCALL predicate (FUNCALL key item) best-key) is true.  The result is
    the item, not its key; with the default predicates the earliest item
    wins ties.  If never called, the result is NIL, which cannot be told
    from a best item that is NIL.

  (ALWAYS! form)                                             Initial value: T
    When `form` is NIL, return NIL from LOOPING at once.

  (NEVER! form)                                              Initial value: T
    When `form` is non-NIL, return NIL from LOOPING at once.

  (THEREIS! form)                                          Initial value: NIL
    When `form` is non-NIL, return it from LOOPING at once.

  (SPR! &rest args)                                       Initial value: \"\"
    Append the printed representation of each of `args`, as by PRINC, to the
    result string.

  (GETHASH! key &optional default)           Initial value: (MAKE-HASH-TABLE)
    A local macro, not a function: (GETHASH! key default) is
    (GETHASH key table default), where `table` is the result.  It is a
    place, so SETF, INCF, PUSH, PUSHNEW, etc. all work on it, and it returns
    both values of GETHASH.  The table's test is EQL, as with
    MAKE-HASH-TABLE; to pass other arguments, make the first form of `body`
    a :HASH-TABLE clause, whose arguments are evaluated:

      (looping (:hash-table :test 'equal :size 100) ...)

    The clause is permitted only when `body` references GETHASH! or
    CYCLE!.  With CYCLE!, the table's test is EQUAL unless the clause
    gives a :TEST.

  (CYCLE! key)                                             Initial value: NIL
    Call once per step, on the state before advancing it, starting with
    the initial state; steps are numbered from 0.  If `key` was given at
    an earlier step `start`, return (start length index) from LOOPING at
    once, where `index` is the current step and `length` is
    (- index start).  Otherwise record `key` and return the step number.
    If `body` finishes without a repeat, the result is NIL.
    When LOOPING returns (start length index), the state after `start`
    steps equals the state after `index` steps, and variables the body
    updates hold the state after `index` steps; to reach the state after
    `target` steps, `target` not less than `index`, advance
    (MOD (- target index) length) more steps.  This holds only if equal
    keys imply equal next keys: a key that does not capture everything
    that determines the future can repeat by chance.
    Keys are compared with EQUAL, or with the :TEST of a :HASH-TABLE
    clause (see GETHASH!).  They are stored, not copied: never modify a
    key after passing it.  They must also hash well under the test: on
    SBCL the EQUAL hash of a list looks at its first 4 elements only, and
    that of a non-string array ignores its contents; strings are good
    keys.

COLLECT! and APPEND! may be used together; every other operator must be the
only one in `body`.  Combining others signals an error at macroexpansion
time.

`body` must reference at least one operator, or LOOPING signals an error at
macroexpansion time.  Only `body` itself is examined: references inside
nested LOOPING forms, or produced by macro expansion, do not count.

Examples:

  (looping
    (dotimes (i 5)
      (if (oddp i)
        (collect! i))))
  =>
  (1 3)

  (looping
    (dotimes (i 5)
      (if (oddp i)
        (sum! i))))
  =>
  4

  (looping
    (dotimes (i 5)
      (count! (oddp i))))
  =>
  2

  (looping
    (dotimes (i 5)
      (sum! i)
      (count! (oddp i))))
  ;; Signals an ERROR: Cannot use COUNT! together with SUM!

  (looping (:hash-table :test 'equal)
    (dolist (word '(\"a\" \"b\" \"a\"))
      (incf (gethash! word 0))))
  =>
  #<HASH-TABLE :TEST EQUAL :COUNT 2> ; \"a\" => 2, \"b\" => 1

  (looping
    (do ((x 0 (mod (1+ (* x x)) 11)))  ; 0 1 2 5 4 6 4 ...
        (nil)
      (cycle! x)))
  =>
  (4 2 6)

  (let ((x 0))
    (destructuring-bind (start length index)
        (looping
          (loop (cycle! x)
                (setf x (mod (1+ (* x x)) 11))))
      (declare (ignore start))
      (dotimes (i (mod (- 1000000001 index) length))
        (setf x (mod (1+ (* x x)) 11)))
      x))
  =>
  6
  "
  #>%%%>
  (defparameter *looping-reduce-keywords*  '(collect! append!
                                             adjoin!
                                             push!
                                             sum! multiply!
                                             count!
                                             minimize!
                                             maximize!
                                             always!
                                             never!
                                             thereis!
                                             spr!
                                             gethash!
                                             cycle!))

  (defun %extract-reduce-keywords (body)
    "Walk `body` and collect any symbol that matches any of the keywords inside
*LOOPING-REDUCE-KEYWORDS*"
    (cond ((null body) nil)
          ((symbolp body) (aif (find body *looping-reduce-keywords* :test #'string=)
                            (list it)))
          ((consp body) (unless (and (symbolp (car body))
                                     (string= (car body) 'looping))
                          (append (%extract-reduce-keywords (car body))
                                  (%extract-reduce-keywords (cdr body)))))))

  (defun %assert-compatible-reduce-keywords (keywords)
    "Assert LOOPING reduce functions `keywords` are compatible with one another
E.g. COLLECT! is compatible with APPEND!, but not with SUM!"
    (flet ((incompatible-keyword! (k rest)
             (ecase k
               ((collect! append!)
                (aif (find-if (lambda (k1) (and (not (eql k1 'collect!))
                                                (not (eql k1 'append!))))
                              rest)
                  (error "Cannot use ~A together with ~A" it k)))
               (adjoin!  (aif (find 'adjoin! rest :test-not 'eq)
                           (error "Cannot use ~A together with ~A" it k)))
               (push!  (aif (find 'push! rest :test-not 'eq)
                         (error "Cannot use ~A together with ~A" it k)))
               (sum! (aif (find 'sum! rest :test-not 'eq)
                       (error "Cannot use ~A together with ~A" it k)))
               (multiply! (aif (find 'multiply! rest :test-not 'eq)
                            (error "Cannot use ~A together with ~A" it k)))
               (count! (aif (find 'count! rest :test-not 'eq)
                         (error "Cannot use ~A together with ~A" it k)))
               (minimize! (aif (find 'minimize! rest :test-not 'eq)
                            (error "Cannot use ~A together with ~A" it k)))
               (maximize! (aif (find 'maximize! rest :test-not 'eq)
                            (error "Cannot use ~A together with ~A" it k)))
               (always! (aif (find 'always! rest :test-not 'eq)
                          (error "Cannot use ~A together with ~A" it k)))
               (never! (aif (find 'never! rest :test-not 'eq)
                         (error "Cannot use ~A together with ~A" it k)))
               (thereis! (aif (find 'thereis! rest :test-not 'eq)
                           (error "Cannot use ~A together with ~A" it k)))
               (spr! (aif (find 'spr! rest :test-not 'eq)
                       (error "Cannot use ~A together with ~A" it k)))
               (gethash! (aif (find 'gethash! rest :test-not 'eq)
                           (error "Cannot use ~A together with ~A" it k)))
               (cycle! (aif (find 'cycle! rest :test-not 'eq)
                         (error "Cannot use ~A together with ~A" it k))))))
      (loop for (k . rest) on keywords do (incompatible-keyword! k rest))))

  (defun %initialize-result (keywords hash-table-arguments)
    "Initialize the LOOPING return value
 E.g. when COLLECT!-ing, the initial value will be NIL; when SUM!-ing, the
 initial value will be 0; when GETHASH!-ing, the initial value will be a hash
 table made with `hash-table-arguments`"
    (ecase (car keywords)
      (gethash! `(make-hash-table ,@hash-table-arguments))
      ((collect! append! adjoin! push! minimize! maximize!) nil)
      ((sum! count!) 0)
      (multiply! 1)
      (always! t)
      (never! t)
      (thereis! nil)
      (spr! "")
      (cycle! nil)))

  (defgeneric %expand-keyword-into-label (k result result-aux last seen short-circuit-tag)
    (:method ((k (eql 'collect!)) result result-aux last seen short-circuit-tag)
      `(,(intern "COLLECT!") (item)
         (if (not ,last)
           (prog1 (push item ,result)
             (setf ,last ,result))
           (prog1 (push item (cdr ,last))
             (setf ,last (cdr ,last))))))
    (:method ((k (eql 'append!)) result result-aux last seen short-circuit-tag)
      `(,(intern "APPEND!") (item)
         (let ((copy (copy-list item)))
           (when copy
             (if ,last
               (setf (cdr ,last) copy)
               (setf ,result copy))
             (setf ,last (last copy))))
         item))
    (:method ((k (eql 'adjoin!)) result result-aux last seen short-circuit-tag)
      `(,(intern "ADJOIN!") (item &rest adjoin-args &key (test 'equal) &allow-other-keys)
         (setf ,result (apply #'adjoin item ,result :test test adjoin-args))))
    (:method ((k (eql 'push!)) result result-aux last seen short-circuit-tag)
      `(,(intern "PUSH!") (item)
         (setf ,result (cons item ,result))))
    (:method ((k (eql 'sum!)) result result-aux last seen short-circuit-tag)
      `(,(intern "SUM!") (item)
         (incf ,result item)))
    (:method ((k (eql 'multiply!)) result result-aux last seen short-circuit-tag)
      `(,(intern "MULTIPLY!") (item)
         (setf ,result (* ,result item))))
    (:method ((k (eql 'count!)) result result-aux last seen short-circuit-tag)
      `(,(intern "COUNT!") (item)
         (when item
           (incf ,result))))
    (:method ((k (eql 'minimize!)) result result-aux last seen short-circuit-tag)
      `(,(intern "MINIMIZE!") (item &key (predicate '<) (key 'identity))
         (let ((aux (funcall key item)))
           (when (or (not ,seen) (funcall predicate aux ,result-aux))
             (setf ,seen t ,result-aux aux ,result item)))))
    (:method ((k (eql 'maximize!)) result result-aux last seen short-circuit-tag)
      `(,(intern "MAXIMIZE!") (item &key (predicate '>) (key 'identity))
         (let ((aux (funcall key item)))
           (when (or (not ,seen) (funcall predicate aux ,result-aux))
             (setf ,seen t ,result-aux aux ,result item)))))
    (:method ((k (eql 'always!)) result result-aux last seen short-circuit-tag)
      `(,(intern "ALWAYS!") (item)
         (if (not item)
           (progn
             (setf ,result nil)
             (throw ',short-circuit-tag nil))
           item)))
    (:method ((k (eql 'never!)) result result-aux last seen short-circuit-tag)
      `(,(intern "NEVER!") (item)
         (if item
           (progn
             (setf ,result nil)
             (throw ',short-circuit-tag nil))
           t)))
    (:method ((k (eql 'thereis!)) result result-aux last seen short-circuit-tag)
      `(,(intern "THEREIS!") (item)
         (when item
           (setf ,result item)
           (throw ',short-circuit-tag item))))
    (:method ((k (eql 'spr!)) result result-aux last seen short-circuit-tag)
      `(,(intern "SPR!") (&rest args)
         (setf ,result (apply #'spr ,result args)))))

  (defun %expand-gethash!-into-macro (result)
    "Return the MACROLET binding of GETHASH!, which expands into a GETHASH of
the hash table bound to `result`"
    `(,(intern "GETHASH!") (key &optional default)
       (list 'gethash key ',result default)))

  (defun %expand-cycle!-into-label (table step short-circuit-tag)
    "Return the LABELS binding of CYCLE!, which records each key in the hash
table bound to `table` under the step number bound to `step`, and throws
(start length index) to `short-circuit-tag` when a key repeats"
    `(,(intern "CYCLE!") (key)
       (multiple-value-bind (start foundp) (gethash key ,table)
         (if foundp
           (throw ',short-circuit-tag (list start (- ,step start) ,step))
           (prog1 (setf (gethash key ,table) ,step)
             (incf ,step))))))

  (defmacro looping (&body body)
    %%DOC
    (let* ((hash-table-clause (and (consp (first body))
                                   (eq (car (first body)) :hash-table)
                                   (pop body)))
           (keywords (remove-duplicates (%extract-reduce-keywords body))))
      (unless keywords
        (error "LOOPING body references none of ~{~A~^, ~}; ~
                nested LOOPING forms and macro expansions are not examined."
               *looping-reduce-keywords*))
      (%assert-compatible-reduce-keywords keywords)
      (when (and hash-table-clause
                 (not (member (car keywords) '(gethash! cycle!))))
        (error "LOOPING clause ~S requires GETHASH! or CYCLE!, but body references ~A."
               hash-table-clause (car keywords)))
      (with-gensyms (short-circuit-tag result result-aux last seen
                     cycle-table cycle-step)
        (let* ((cyclep (member 'cycle! keywords))
               (labels (mapcar (lambda (k) (%expand-keyword-into-label k result result-aux last seen short-circuit-tag))
                               (remove 'cycle! (remove 'gethash! keywords))))
               (form `(labels (,@labels
                               ,@(when cyclep
                                   (list (%expand-cycle!-into-label
                                          cycle-table cycle-step short-circuit-tag))))
                        (catch ',short-circuit-tag
                          ,@body
                          ,result))))
          (when (member 'gethash! keywords)
            (setf form `(macrolet (,(%expand-gethash!-into-macro result))
                          ,form)))
          (when cyclep
            (setf form `(let ((,cycle-table (make-hash-table ,@(rest hash-table-clause)
                                                             :test 'equal))
                              (,cycle-step 0))
                          ,form)))
          `(let* ((,result ,(%initialize-result keywords (rest hash-table-clause)))
                  (,result-aux nil)
                  (,last nil)
                  (,seen nil))
             (declare (ignorable ,result-aux ,last ,seen))
             ,form)))))
  %%%)

(defutil recursively (:version (1 . 0)
                      :category (language misc))
  "Execute `body` recursively, like Clojure's `loop`/`recur`.

`bindings` should contain a list of symbols and (optional) starting values.

In `body` the symbol `recur` will be bound to the function for recurring.

Note: RECURSIVELY expansion is wrapped inside a NIL BLOCK, which makes it super
convinient to break out of the recursion loop with a simple call to RETURN."
  #>%%%>
  (defmacro recursively (bindings &body body)
    %%DOC
    (let ((names (mapcar #'(lambda (b) (if (atom b) b (first b))) bindings))
          (values (mapcar #'(lambda (b) (if (atom b) nil (second b))) bindings)))
      `(block nil
         (labels ((,(intern "RECUR") (,@names)
                   ,@body))
           (,(intern "RECUR") ,@values)))))
  %%%)


(defutil ~> (:version (1 . 0)
             :compilation-depends-on (recursively)
             :category (language misc))
  "Threads the expr through the forms, like Clojure's `->`.

While threading, for each element of `forms`:

- if a SYMBOL, it's converted into a function call with the accumulated value
as it's first argument
- if a function call already, the accumulated value is **prepended** to the
list of args unless it contains the placeholder '~ (in which case '~ is
replaced with the accumulated value)

Examples:

(~> 'Hello
  (list 'World))
=>
(HELLO WORLD)

(~> 'Hello
  (list 'World ~))
=>
(WORLD HELLO)

(~> 'Hello
  (list 'World ~)
  reverse)
=>
(HELLO WORLD)
  "
  #>%%%>
  (defmacro ~> (x &rest forms)
    %%DOC
    (labels ((replace-or-prepend (old form new)
               (if (contains? old form)
                 (subst new old form)
                 (list* (car form) new (cdr form))))
             (contains? (target form)
               (recursively ((form form))
                 (if (atom form)
                   (eq form target)
                   (or (recur (car form))
                       (recur (cdr form)))))))
      (let ((placeholder (intern "~")))
        (with-gensyms (result)
          `(let* ((,result ,x)
                  ,@(mapcar (lambda (form)
                              (if (atom form)
                                `(,result (,form ,result))
                                `(,result ,(replace-or-prepend placeholder
                                                               form
                                                               result))))
                            forms))
             ,result)))))
  %%%)

(defutil ~>> (:version (1 . 0)
              :compilation-depends-on (recursively)
              :category (language misc))
  "Threads the expr through the forms, like Clojure's `->>`.

While threading, for each element of `forms`:

- if a SYMBOL, it's converted into a function call with the accumulated value
as it's first argument
- if a function call already, the accumulated value is **appended** to the
list of args unless it contains the placeholder '~ (in which case '~ is
replaced with the accumulated value)

Examples:
(~>> 'World
  (list 'Hello))
=>
(HELLO WORLD)

(~>> 'World
  (list ~ 'Hello))
=>
(HELLO WORLD)

(~>> 'World
  (list ~ 'Hello)
  reverse)
=>
(HELLO WORLD)
  "
  #>%%%>
  (defmacro ~>> (x &rest forms)
    %%DOC
    (labels ((replace-or-append (old form new)
               (if (contains? old form)
                 (subst new old form)
                 (append form (list new))))
             (contains? (target form)
               (recursively ((form form))
                 (if (atom form)
                   (eq form target)
                   (or (recur (car form))
                       (recur (cdr form)))))))
      (let ((placeholder (intern "~")))
        (with-gensyms (result)
          `(let* ((,result ,x)
                  ,@(mapcar (lambda (form)
                              (if (atom form)
                                `(,result (,form ,result))
                                `(,result ,(replace-or-append placeholder
                                                              form
                                                              result))))
                            forms))
             ,result)))))
  %%%)


(defutil continuable (:version (1 . 0)
                      :depends-on (let1)
                      :category (language))
  "Wraps `body` in a RESTART-CASE with a CONTINUE restart. When invoked, the
restart will simply return NIL, allowing the program to continue execution.

Returns the value of the last form in body, or NIL if the CONTINUE restart is
invoked.

By default, the message reported by the restart case will be \"Continue.\".
This can be overridden by providing a :report form as the first element of the
body.

Examples:

  ;; Basic usage
  (continuable
    (format t \"This might fail~%\")
    (/ 1 0))

  ;; With custom report message
  (continuable
    (:report \"Ignore division by zero and continue\")
    (format t \"This might fail~%\")
    (/ 1 0))
"
  #>%%%>
  (defmacro continuable (&body body)
    %%DOC
    (let1 report-args (list "Continue.")
      (if (eq (caar body) :report)
        (setf report-args (cdar body) body (cdr body)))
      `(with-simple-restart (continue ,@report-args)
         ,@body)))
  %%%)

(defutil retriable (:version (1 . 0)
                    :depends-on (let1 aif)
                    :category (language))
  "Wraps `body` in a RESTART-CASE with a RETRY restart. When invoked, the
restart will re-execute the body forms until they return a non-NIL value.

Returns the first non-NIL value returned by the body forms.

By default, the message reported by the restart case will be \"Retry.\".  This
can be overridden by providing a :report form as the first element of the
body.

Examples:

  ;; Basic usage
  (retriable
    (let ((x (random 10)))
      (when (> x 5)
        x)))

  ;; With custom report message
  (retriable
    (:report \"Try again to get a number greater than 5\")
    (let ((x (random 10)))
      (when (> x 5)
        x)))
"
  #>%%%>
  (defmacro retriable (&body body)
    %%DOC
    (let1 report-args (list "Retry.")
      (if (eq (caar body) :report)
        (setf report-args (cdar body) body (cdr body)))
      `(loop (with-simple-restart (retry ,@report-args)
               (return (progn ,@body))))))
  %%%)

(defutil econd (:version (1 . 0)
                :category (language))
  "Like COND, except ECOND will signal an ERROR if none of the `clauses` match.
ECOND is to COND what ECASE is to CASE.

Each clause should be of the form (test-form form*), where test-form is evaluated
first, and if it returns true, the remaining forms in that clause are evaluated
and the last value is returned.

If no test-form evaluates to true, ECOND signals an error, unlike COND which
would return NIL.

Examples:

    (econd ((> x 10) (print \"Greater than 10\"))
           ((< x 0)  (print \"Negative\")))
    ;; Signals error if x is between 0 and 10 inclusive

    (econd ((null lst) nil)
           ((consp lst) (car lst)))
    ;; Signals error if lst is neither NIL nor a CONS

    ;; Compare with regular COND:
    (cond ((> x 10) (print \"Greater than 10\"))
          ((< x 0)  (print \"Negative\")))
    ;; Returns NIL if x is between 0 and 10 inclusive
"
  #>%%%>
  (defmacro econd (&rest clauses)
    %%DOC
    `(cond ,@(append clauses `((t (error "None of the specified clauses matched."))))))
  %%%)

(defutil pcase (:version (1 . 0)
                :category (language)
                :provides epcase)
  "PCASE (predicate-case) and EPCASE are macros that allow the conditional
execution of a body of forms in a clause that is selected by matching `datum`
against the clause key using `predicate`.

Arguments:

predicate - A function of two arguments that compares `datum` with each clause key
datum     - The value to match against clause keys
clauses   - List of clauses of the form (key form*)

Each clause's key is compared to `datum` using predicate. When a match is found,
the remaining forms in that clause are evaluated and the last value is returned.
If no clauses match, PCASE will return NIL, while EPCASE will signal a non
coninuable error.

Examples:

    ;; String matching example
    (pcase string= gate
      (\"AND\" (print 'and-gate))
      (\"OR\"  (print 'or-gate))
      (\"XOR\" (print 'xor-gate)))

    ;; Sequence prefix matching
    (pcase mismatch command
      (\"help\"    (show-help))
      (\"version\" (show-version))
      (\"quit\"    (quit-application)))

    ;; Custom predicate example
    (pcase (lambda (x y) (< (abs (- x y)) 0.001))
       value
       (1.0 \"approximately one\")
       (2.0 \"approximately two\"))

Notes:
- Datum is evaluated exactly once"
  #>%%%>
  (defmacro pcase (predicate datum &rest clauses)
    %%DOC
    (let* (($datum (gensym "datum"))
           (clauses (loop :for cls :in clauses
                          :collect (destructuring-bind (test &rest rest) cls
                                     `((,predicate ,$datum ,test) ,@rest)))))
      `(let ((,$datum ,datum))
         (cond ,@clauses))))

  (defmacro epcase (predicate datum &rest clauses)
    %%DOC
    `(pcase ,predicate ,datum ,@(append clauses `((t (error "None of the specified clauses matched."))))))
  %%%)


(defutil when-not-seen (:version (1 . 0)
                        :depends-on (with-gensyms)
                        :category (language))
  "Runs `body` if `key` is not found inside the hash table `seen`.

`key` is the value of `key-parts` when exactly one is given, otherwise a LIST
of the values of all `key-parts` (in which case `seen` needs an EQUAL or
EQUALP test).

If `body` runs, a new entry is added to `seen` to mark `key` as seen.

Notes:
- Inside `body`, the function FORGET can be used to remove the current key from `seen`.
- `body` is wrapped inside a BLOCK named WHEN-NOT-SEEN.
"
  #>%%%>
  (defmacro when-not-seen ((seen &rest key-parts) &body body)
   %%DOC
   (let ((key (if (= (length key-parts) 1) (car key-parts) `(list ,@key-parts)))
         (forget (intern "FORGET")))
     (with-gensyms (seen$ key$)
       `(let* ((,seen$ ,seen)
               (,key$ ,key))
          (flet ((,forget () (remhash ,key$ ,seen$)))
            (declare (ignorable #',forget))
            (unless (nth-value 1 (gethash ,key$ ,seen$))
              (setf (gethash ,key$ ,seen$) t)
              (block when-not-seen
                ,@body)))))))
  %%%)


(defutil when-not-seen-or-better (:version (1 . 0)
                                  :depends-on (with-gensyms)
                                  :category (language))
  "Runs `body` if `key` is not found inside the hash table `seen`, or if
`cost` is `betterp` than the cost found there.

`key` is the value of `key-parts` when exactly one is given, otherwise a LIST
of the values of all `key-parts` (in which case `seen` needs an EQUAL or
EQUALP test).

`betterp` is called as (`betterp` new-cost old-cost).  A bare symbol is taken
as a function name and is not evaluated, so `<` and `#'<` are equivalent; any
other form is evaluated to produce the function, e.g. `(lambda (a b) ...)` or
`(complement #'>=)`.  A function held in a variable must be wrapped in
a non-symbol form, such as `(identity fn)`, because a bare `fn` is taken as
a function name.

`seen`, `betterp`, `cost` and `key-parts` are evaluated once each, in that
order.

If `body` runs, a new entry is added to `seen` to associate `cost` with `key`.

This macro is particularly useful in search algorithms where you want to avoid
exploring previously seen states unless you have a better cost.

Notes:
- Inside `body`, the function FORGET can be used to remove the current key from `seen`.
- `body` is wrapped inside a BLOCK named WHEN-NOT-SEEN-OR-BETTER.
"
  #>%%%>
  (defmacro when-not-seen-or-better ((seen betterp cost &rest key-parts) &body body)
   %%DOC
   (let ((key (if (= (length key-parts) 1) (car key-parts) `(list ,@key-parts)))
         (betterp (if (symbolp betterp) `(function ,betterp) betterp))
         (forget (intern "FORGET")))
     (with-gensyms (seen$ betterp$ cost$ key$ existing-value existsp)
       `(let* ((,seen$ ,seen)
               (,betterp$ ,betterp)
               (,cost$ ,cost)
               (,key$ ,key))
          (flet ((,forget () (remhash ,key$ ,seen$)))
            (declare (ignorable #',forget))
            (multiple-value-bind (,existing-value ,existsp) (gethash ,key$ ,seen$)
              (when (or (not ,existsp)
                        (funcall ,betterp$ ,cost$ ,existing-value))
                (setf (gethash ,key$ ,seen$) ,cost$)
                (block when-not-seen-or-better
                  ,@body))))))))
  %%%)

(defutil memoizing (:version (1 . 0)
                    :compilation-depends-on (with-gensyms)
                    :category (language))
  "Evaluates `body` at most once per key, caching its primary value in the
hash table `table`.

`table` is a form evaluated exactly once, yielding a hash table supplied by the
caller, who thereby controls the lifetime of the cache and may share one table
among several MEMOIZING forms, telling them apart with tag key parts.
`key-parts` are forms evaluated exactly once, from left to right, after
`table`. The cache key is:

- with exactly one key part, the value of that key part itself (no list is
allocated);
- with zero key parts, or with two or more, the list of their values (NIL
when there are none).

When the key is present in `table` (as reported by the second value of
GETHASH, so a cached NIL counts), its value is returned and `body` is not
evaluated. Otherwise `body` is evaluated as an implicit PROGN, and its primary
value is stored under the key and returned. Only the primary value is cached,
and MEMOIZING always returns exactly one value. `body` is not wrapped in any
BLOCK, so RETURN and RETURN-FROM inside it reach the blocks of the caller.

`table` must use EQUAL or EQUALP whenever there are several key parts, or the
single key is a string, a list or a vector. A single symbol works with any
table; a single number or character needs EQL or stronger (the default of
MAKE-HASH-TABLE), since numbers and characters of equal value need not be EQ.
Several key parts with an EQ or EQL table signal an ERROR, because a freshly
consed list key could never be found again.

Caveat: within a shared table, a single list-valued key collides with a key
of several parts having the same elements, so `(memoizing (table '(1 2)) ...)`
and `(memoizing (table 1 2) ...)` share one entry.

Example, combined with RECURSIVELY, with a fresh table per top-level call:

    (defun fibonacci (n)
      (let ((table (make-hash-table)))
        (recursively ((n n))
          (memoizing (table n)
            (if (< n 2)
                n
                (+ (recur (- n 1)) (recur (- n 2))))))))"
  #>%%%>
  (defmacro memoizing ((table &rest key-parts) &body body)
    %%DOC
    (with-gensyms (table$ key$ value$ presentp)
      `(let* ((,table$ ,table)
              (,key$ ,(if (= (length key-parts) 1)
                          (first key-parts)
                          `(list ,@key-parts))))
         ,@(when (> (length key-parts) 1)
             `((when (member (hash-table-test ,table$)
                             (load-time-value
                              (list 'eq 'eql #'eq #'eql
                                    (hash-table-test (make-hash-table :test 'eq))
                                    (hash-table-test (make-hash-table :test 'eql)))))
                 (error "MEMOIZING: a key of several parts requires a hash ~
                         table whose test is EQUAL or EQUALP, but the test ~
                         is ~S."
                        (hash-table-test ,table$)))))
         (multiple-value-bind (,value$ ,presentp) (gethash ,key$ ,table$)
           (if ,presentp
               ,value$
               (setf (gethash ,key$ ,table$)
                     (progn ,@body)))))))
  %%%)
