;;; -*- Mode: Lisp -*-
;;; am.lisp — AM: a small reconstruction of Lenat's Automated Mathematician.
;;;
;;; AM (Douglas Lenat, Stanford, 1976) started from about a hundred concepts
;;; of set theory and some 250 heuristics, and worked from an agenda of
;;; tasks ordered by worth: fill in the examples of a concept, look for its
;;; generalisations, find something interesting about it. In its best known
;;; run it went from bags to numbers, addition, multiplication, divisors and
;;; the primes, and came upon Goldbach's conjecture and unique
;;; factorisation. Eurisko (about 1981) went on to treat its heuristics as
;;; concepts too.
;;;
;;; This is not AM. It has a dozen concepts and nine heuristics, and the
;;; heuristics are written so that the number-theory run can happen; the
;;; worths are tuned so that it does. That is a fair description of AM too,
;;; as its critics said: Ritchie and Hanna, "AM: A Case Study in AI
;;; Methodology" (Artificial Intelligence 23, 1984), and Lenat and Brown's
;;; own "Why AM and EURISKO Appear to Work" (AAAI 1983), which credits
;;; much of AM's success to Lisp, in which a small change to a definition
;;; is often a meaningful one. What the run shows is the mechanism: an
;;; agenda of tasks with reasons, heuristics that propose concepts and
;;; tasks, and worths that decide what to do next.
;;;
;;;   (am)                open the AM window; Run, Step or Restart there
;;;   (am-run 60)         run sixty tasks from Lisp
;;;   (am-concept 'primes)  a concept; (kee 'am) shows them all as units
;;;
;;; The concepts are kept as units in a KEE knowledge base named AM, with
;;; their worth, examples, definition and where they came from as slots, so
;;; the KEE browser draws them: types under the types they specialise,
;;; operations and predicates as members of OPERATIONS and PREDICATES.

(unless (product-loaded-p (find-product :kee)) (load-product :kee))

;;; ---- concepts ----------------------------------------------------------------------

(defclass am-concept ()
  ((name :initarg :name :accessor am-name)
   (kind :initarg :kind :accessor am-kind)                 ; :type, :operation or :predicate
   (parent :initarg :parent :initform nil :accessor am-parent)        ; a type's generalisation
   (definition :initarg :definition :initform nil :accessor am-definition)   ; a type's test
   (generator :initarg :generator :initform nil :accessor am-generator)      ; a type's random example
   (algorithm :initarg :algorithm :initform nil :accessor am-algorithm)      ; an operation's function
   (domain :initarg :domain :initform nil :accessor am-domain)        ; type names
   (range :initarg :range :initform nil :accessor am-range)
   (examples :initform nil :accessor am-examples)
   (worth :initarg :worth :initform 300 :accessor am-worth)
   (description :initarg :description :initform "" :accessor am-description)
   (origin :initarg :origin :initform "given at the start" :accessor am-origin)
   (from :initarg :from :initform nil :accessor am-from)            ; the concepts it was made from
   (rate :initform nil :accessor am-rate)                           ; a predicate: how often true
   (repeats :initarg :repeats :initform 0 :accessor am-repeats)     ; how many repeatings made it
   (done :initform nil :accessor am-done)))                         ; the tasks done on it

(defmethod print-object ((c am-concept) stream)
  (format stream "#<Concept ~A>" (am-name c)))

(defvar *am-concepts* nil)           ; in the order made
(defvar *am-agenda* nil)             ; ((worth action concept reasons) ...), best first
(defvar *am-log* nil)                ; lines, latest first
(defvar *am-conjectures* nil)        ; strings
(defvar *am-task-count* 0)
(defvar *am-seed* 1)
(defvar *am-changes* 0)

(defun am-concept (name &optional (error-p t))
  (or (find name *am-concepts* :key #'am-name)
      (and error-p (error "No such concept:" name))))

(defun am-log (control &rest args)
  (push (apply #'format nil control args) *am-log*)
  (setq *am-changes* (1+ *am-changes*)))

;; AM's own random numbers, so that a run is the same each time
(defun am-random (n)
  (setq *am-seed* (rem (+ (* *am-seed* 1103515245) 12345) 2147483648))
  (rem (ash *am-seed* -16) n))

(defun am-pick (list) (nth (am-random (length list)) list))

;;; ---- bags, and numbers as bags -------------------------------------------------------

;; A bag is a list whose order does not matter. A number, once AM has
;; found numbers, is a bag of T's; Lantern writes the bag of n T's as n.

(defun bag-equal (a b) (equal (sort (mapcar #'princ-to-string a) #'string<) (sort (mapcar #'princ-to-string b) #'string<)))
(defun bag-difference (a b)
  (let ((out (copy-list a)))
    (dolist (x b out) (let ((p (position x out :test #'equal))) (when p (setq out (append (subseq out 0 p) (nthcdr (1+ p) out))))))))
(defun random-bag () (let ((b nil)) (dotimes (i (am-random 5) b) (push (am-pick '(a b c t)) b))))
(defun number-bag (n) (make-list n :initial-element t))

;;; ---- the knowledge base: each concept a KEE unit ----------------------------------------

(defun am-kb () (or (find-kb 'am) (create-kb 'am)))

;; make or bring up to date the concept's unit
(defun am-unit (c)
  (let ((*kb* (am-kb)) (name (am-name c)))
    (case (am-kind c)
      (:type (create-unit name :superclasses (if (am-parent c) (list (am-parent c)) '(anything))))
      (:operation (create-unit name :member-of '(operations)))
      (t (create-unit name :member-of '(predicates))))
    (when (eq (am-kind c) :type)                ; a type is a class: its slots are its own
      (dolist (s '(worth definition origin examples))
        (unless (slot-entry (unit-own-slots (find-unit name)) s) (add-own-slot name s))))
    (put-value name 'worth (am-worth c))
    (put-value name 'definition (am-description c))
    (put-value name 'origin (am-origin c))
    (put-values name 'examples (mapcar #'am-example-string (subseq (am-examples c) 0 (min 6 (length (am-examples c))))))))

(defun am-reset-kb ()
  (let ((kb (am-kb)))
    (setf (kb-units kb) nil (kb-rules kb) nil)
    (let ((*kb* kb))
      (create-unit 'anything :comment "AM's concepts: the types of thing, then the operations and predicates on them.")
      (create-unit 'operations :comment "Functions from things to things.")
      (create-unit 'predicates :comment "Tests of things.")
      (dolist (s '(worth definition origin examples))
        (add-member-slot 'operations s) (add-member-slot 'predicates s)))
    kb))

(defun am-example-string (e)
  (let ((*print-escape* nil))
    (cond ((and (consp e) (eq (first e) :maps))      ; an operation's: (:maps args result)
           (format nil "~{~A~^ ~} -> ~A" (mapcar #'princ-to-string (second e)) (princ-to-string (third e))))
          ((and (consp e) (eq (first e) :holds))
           (format nil "~{~A~^ ~}" (mapcar #'princ-to-string (second e))))
          (t (princ-to-string e)))))

(defun am-add-concept (c)
  (setq *am-concepts* (append *am-concepts* (list c)))
  (am-unit c)
  (setq *am-changes* (1+ *am-changes*))
  c)

;;; ---- the agenda ---------------------------------------------------------------------------

;; add a task, or raise its worth and add the reason if it is there
(defun am-propose (worth action concept reason)
  (let ((old (find-if (lambda (task) (and (eq (second task) action) (eq (third task) concept))) *am-agenda*)))
    (cond ((member action (am-done concept)) nil)
          (old (setf (first old) (max (first old) worth))
               (unless (member reason (fourth old) :test #'string=)
                 (setf (car (cdddr old)) (append (fourth old) (list reason)))))
          (t (push (list worth action concept (list reason)) *am-agenda*)))
    (setq *am-agenda* (sort *am-agenda* #'> :key #'first))
    (setq *am-changes* (1+ *am-changes*))))

(defun am-task-string (task)
  (format nil "~A ~A of ~A" (first task)
          (case (second task)
            (:examples "fill in examples") (:generalize "generalise") (:canonize "find canonical forms")
            (:restrict "restrict") (:repeat "repeat") (:invert "invert") (:extremes "look at the extremes")
            (:conjecture "look for conjectures") (t (string-downcase (symbol-name (second task)))))
          (am-name (third task))))

;;; ---- the heuristics ---------------------------------------------------------------------

;; examples of a type: from its generator, else its parent's, kept if they
;; pass its definition
(defun am-type-examples (c)
  (let ((out nil))
    (dotimes (i 60)
      (let ((x (funcall (or (am-generator c) (am-generator (am-concept (am-parent c)))))))
        (when (and (or (null (am-definition c)) (funcall (am-definition c) x))
                   (not (member x out :test #'equal)))
          (push x out))))
    (sort out (lambda (a b) (if (and (numberp a) (numberp b)) (< a b) (< (length (princ-to-string a)) (length (princ-to-string b))))))))

(defun am-random-of (type-name)
  (let ((c (am-concept type-name)))
    (if (am-examples c) (am-pick (am-examples c)) (funcall (am-generator c)))))

;; Heuristic 1: fill in examples. Then look at them, and say what to do next.
(defun am-fill-examples (c)
  (case (am-kind c)
    (:type
     (setf (am-examples c) (subseq (am-type-examples c) 0 (min 12 (length (am-type-examples c)))))
     (am-log "Found ~A example~:P of ~A, such as ~A." (length (am-examples c)) (am-name c)
             (am-example-string (first (last (am-examples c)))))
     (am-propose (+ (am-worth c) 50) :conjecture c (format nil "~A has examples to look at" (am-name c))))
    (:operation
     (let ((out nil))
       (dotimes (i 40)
         (let* ((args (mapcar #'am-random-of (am-domain c)))
                (v (handler-case (apply (am-algorithm c) args) (error () :fail))))
           (unless (or (eq v :fail) (find args out :key #'second :test #'equal))
             (push (list :maps args v) out))))
       (setf (am-examples c) (subseq out 0 (min 12 (length out))))
       (am-log "Ran ~A on ~A sets of arguments, such as ~A." (am-name c) (length out)
               (am-example-string (first (am-examples c))))
       (am-suggest-for-operation c)))
    (:predicate
     (let ((true 0) (out nil) (tries 60))
       (dotimes (i tries)
         (let ((args (mapcar #'am-random-of (am-domain c))))
           (when (apply (am-algorithm c) args)
             (setq true (1+ true))
             (push (list :holds args) out))))
       (setf (am-examples c) out (am-rate c) (/ true (float tries)))
       (am-log "~A was true ~A times in ~A tries." (am-name c) true tries)
       (cond ((< (am-rate c) 0.1)
              (am-propose (+ (am-worth c) 100) :generalize c
                          (format nil "~A is rarely true: a weaker version may be more useful" (am-name c))))
             ((am-equivalence-p c)
              (am-propose (+ (am-worth c) 100) :canonize c
                          (format nil "~A looks like an equivalence: each class may have one simplest member" (am-name c))))))))
  (setf (am-worth c) (+ (am-worth c) (min 50 (* 5 (length (am-examples c)))))))

;; reflexive and symmetric on its examples, and true neither always nor almost never
(defun am-equivalence-p (c)
  (let ((f (am-algorithm c)))
    (and (= 2 (length (am-domain c))) (< 0.1 (am-rate c) 0.9)
         (every (lambda (e) (let ((a (first (second e))) (b (second (second e))))
                              (and (funcall f a a) (funcall f b a))))
                (am-examples c)))))

;; what an operation's examples suggest
(defun am-suggest-for-operation (c)
  (let ((d (am-domain c)) (r (am-range c)))
    (when (and (equal d (list r r)) (eq r 'numbers) (< (am-repeats c) 2))
      (am-propose (- (am-worth c) 20) :repeat c (format nil "~A takes two ~A and gives one: it can be repeated" (am-name c) r))
      (am-propose (- (am-worth c) 40) :invert c (format nil "~A has numbers for values: which arguments give each value?" (am-name c))))
    (when (and (eq r 'bags) (equal d '(numbers)))
      (am-propose (+ (am-worth c) 60) :extremes c (format nil "~A's values are bags of different sizes" (am-name c))))
    ;; an operation on bags, when there are numbers
    (when (and (am-concept 'numbers nil) (member 'bags d) (not (member :restrict (am-done c))))
      (am-propose (- (am-worth c) 30) :restrict c (format nil "~A works on bags, and numbers are bags" (am-name c))))))

;; Heuristic 2: a predicate rarely true: compare one feature of its
;; arguments instead of all of them
(defun am-generalize (c)
  (if (eq (am-name c) 'equal)
      (let ((g (make-instance 'am-concept :name 'equal-length :kind :predicate :domain (am-domain c)
                              :algorithm (lambda (a b) (= (length a) (length b)))
                              :worth (+ (am-worth c) 50)
                              :description "two bags with as many elements"
                              :origin "EQUAL, comparing only how many elements"
                              :from (list c))))
        (am-add-concept g)
        (am-log "EQUAL is rarely true. Weakened to EQUAL-LENGTH: the same number of elements.")
        (am-propose (am-worth g) :examples g "a new concept has no examples yet"))
      (am-log "No weaker version of ~A comes to mind." (am-name c))))

;; Heuristic 3: an equivalence: a canonical member of each class. For
;; EQUAL-LENGTH: the bag of T's with as many elements. These are numbers.
(defun am-canonize (c)
  (if (eq (am-name c) 'equal-length)
      (let ((n (make-instance 'am-concept :name 'numbers :kind :type :parent 'bags
                              :definition (lambda (x) (and (integerp x) (>= x 0)))
                              :generator (lambda () (am-random 13))
                              :worth (+ (am-worth c) 100)
                              :description "bags of T's (written 3 for (T T T)): one for each length"
                              :origin "the simplest member of each class of EQUAL-LENGTH"
                              :from (list c))))
        (am-add-concept n)
        (am-log "Canonical forms for EQUAL-LENGTH: the bag of T's with as many elements. Called NUMBERS.")
        (am-propose (am-worth n) :examples n "a new concept has no examples yet")
        (dolist (op *am-concepts*)
          (when (and (eq (am-kind op) :operation) (member 'bags (am-domain op)))
            (am-propose (+ (am-worth op) 60) :restrict op
                        (format nil "~A works on bags, and numbers are bags" (am-name op))))))
      (am-log "No canonical form for ~A comes to mind." (am-name c))))

;; Names for what the heuristics make, as Lenat named what AM made: AM's
;; own names were generic, such as "Coalesce-Times".
(defvar *am-names*
  '(((:restrict bag-union) . add) ((:restrict bag-difference) . subtract) ((:restrict bag-insert) . successor)
    ((:repeat add) . times) ((:repeat times) . power) ((:repeat subtract) . repeated-subtract)
    ((:invert add) . sums-to) ((:invert times) . divisors-of) ((:invert power) . roots-of)
    ((:invert subtract) . differences-to)
    ((:extremes divisors-of 2) . primes) ((:extremes divisors-of 3) . squares-of-primes)
    ((:extremes divisors-of 1) . units)))

(defun am-name-for (key)
  (or (cdr (assoc key *am-names* :test #'equal))
      (intern (format nil "~{~A~^-~}" (mapcar (lambda (k) (if (symbolp k) (symbol-name k) k)) key)))))

;; Heuristic 4: an operation on bags, restricted to numbers
(defun am-restrict (c)
  (let* ((name (am-name-for (list :restrict (am-name c))))
         (f (am-algorithm c))
         (domain (mapcar (lambda (d) (if (eq d 'bags) 'numbers d)) (am-domain c)))
         (args-of (lambda (args) (mapcar (lambda (d a) (if (eq d 'numbers) (number-bag a) a)) domain args)))
         (op (make-instance 'am-concept :name name :kind :operation
                            :domain (if (eq (am-name c) 'bag-insert) '(numbers) domain)
                            :range (if (eq (am-range c) 'bags) 'numbers (am-range c))
                            :algorithm (am-memo (if (eq (am-name c) 'bag-insert)
                                           (lambda (n) (length (cons t (number-bag n))))      ; insert T
                                           (lambda (&rest args)
                                             (let ((v (apply f (funcall args-of args))))
                                               (if (every (lambda (x) (eq x t)) v) (length v) (error "not a number"))))))
                            :worth (+ (am-worth c) 80)
                            :description (format nil "~A on numbers" (am-name c))
                            :origin (format nil "~A, restricted to numbers" (am-name c))
                            :from (list c))))
    (am-add-concept op)
    (am-log "~A restricted to numbers: ~A." (am-name c) name)
    (am-propose (am-worth op) :examples op "a new concept has no examples yet")))

;; F, remembering what it gave for each list of arguments (or that it failed)
(defun am-memo (f)
  (let ((seen (make-hash-table :test 'equal)))
    (lambda (&rest args)
      (let ((v (gethash args seen :none)))
        (when (eq v :none)
          (setq v (handler-case (apply f args) (error () :error)))
          (setf (gethash args seen) v))
        (if (eq v :error) (error "no value") v)))))

;; an identity of a two-argument operation: e with f(x, e) = x
(defun am-identity (f)
  (dolist (e '(0 1 2))
    (when (every (lambda (x) (equal (funcall f x e) x)) '(0 1 2 3 4 5 7)) (return e))))

;; Heuristic 5: repeat an operation: g(x, n) = f(x, f(x, ... f(x, e))), n times
(defun am-repeat (c)
  (let* ((f (am-algorithm c)) (e (am-identity f)))
    (if (null e)
        (am-log "~A has no identity, so it cannot be repeated from nothing." (am-name c))
        (let ((g (make-instance 'am-concept :name (am-name-for (list :repeat (am-name c))) :kind :operation
                                :domain '(numbers numbers) :range 'numbers
                                :algorithm (am-memo (lambda (x n)
                                             (when (> n 64) (error "too many"))
                                             (let ((acc e))
                                               (dotimes (i n acc)
                                                 (setq acc (funcall f acc x))
                                                 (when (> acc 10000) (error "too large"))))))
                                :worth (- (am-worth c) 40) :repeats (1+ (am-repeats c))
                                :description (format nil "~A of x with itself, n times, from ~A" (am-name c) e)
                                :origin (format nil "~A, repeated" (am-name c))
                                :from (list c))))
          (am-add-concept g)
          (am-log "~A repeated: ~A. (~A with itself n times, from ~A.)" (am-name c) (am-name g) (am-name c) e)
          (am-propose (am-worth g) :examples g "a new concept has no examples yet")))))

;; Heuristic 6: invert an operation: for z, the x for which some f(x, y) = z
(defun am-invert (c)
  (let* ((f (am-algorithm c))
         (g (make-instance 'am-concept :name (am-name-for (list :invert (am-name c))) :kind :operation
                           :domain '(numbers) :range 'bags
                           :algorithm (lambda (z)
                                        (let ((out nil))
                                          (dotimes (x (1+ z) (nreverse out))
                                            (when (dotimes (y (1+ z) nil)
                                                    (let ((v (handler-case (funcall f x y) (error () nil))))
                                                      (cond ((equal v z) (return t))
                                                            ((or (null v) (and (numberp v) (> v z))) (return nil)))))
                                              (push x out)))))
                           :worth (+ (am-worth c) 30)
                           :description (format nil "the x with ~A(x, y) = z for some y" (am-name c))
                           :origin (format nil "~A, inverted" (am-name c))
                           :from (list c))))
    (am-add-concept g)
    (am-log "~A inverted: ~A, the x for which ~A(x, y) gives z." (am-name c) (am-name g) (am-name c))
    (am-propose (am-worth g) :examples g "a new concept has no examples yet")))

;; Heuristic 7: an operation whose values are bags: the arguments whose
;; values are unusually small make a new type (not the smallest of all,
;; which only one or two arguments have)
(defun am-extremes (c)
  (let ((sizes nil) (made nil))
    (do ((n 1 (1+ n))) ((> n 30))
      (let* ((k (length (funcall (am-algorithm c) n))) (e (assoc k sizes)))
        (if e (push n (cdr e)) (push (list k n) sizes))))
    (setq sizes (sort sizes #'< :key #'first))
    (dolist (s sizes)
      (let ((key (list :extremes (am-name c) (first s))))
        (when (and (assoc key *am-names* :test #'equal) (>= (length (cdr s)) 2) (< (length made) 2))
          (let ((size (first s)) (f (am-algorithm c)))
            (push (am-add-concept
                   (make-instance 'am-concept :name (am-name-for key) :kind :type :parent 'numbers
                                  :definition (lambda (x) (and (integerp x) (> x 0) (= size (length (funcall f x)))))
                                  :generator (lambda () (1+ (am-random 60)))
                                  :worth (+ (am-worth c) (if (= size 2) 120 20))
                                  :description (format nil "numbers with ~A ~A" size (am-name c))
                                  :origin (format nil "the numbers whose ~A has ~A elements" (am-name c) size)
                                  :from (list c)))
                  made)
            (am-log "Numbers whose ~A has just ~A elements: ~A, such as ~{~A~^, ~}." (am-name c) size
                    (am-name (first made)) (subseq (reverse (cdr s)) 0 (min 5 (length (cdr s)))))
            (am-propose (am-worth (first made)) :examples (first made) "a new concept has no examples yet")))))
    (unless made (am-log "Nothing unusual in the values of ~A." (am-name c)))))

;; Heuristic 8: conjectures about a type of numbers: what every number, or
;; every even number, can be made of with an operation
(defun am-conjecture (c)
  (let ((found nil))
    (when (and (eq (am-kind c) :type) (eq (am-parent c) 'numbers))
      (let ((members (remove-if-not (am-definition c) (am-range-list 1 60))))
        (dolist (op (remove-if-not (lambda (o) (and (eq (am-kind o) :operation) (equal (am-domain o) '(numbers numbers))
                                                    (eq (am-range o) 'numbers)))
                                   *am-concepts*))
          (let ((made (if (eq (am-name op) 'add) (am-sums-of-two members 40) (am-made-by (am-algorithm op) members 40))))
            (cond ((and (member (am-name op) '(times)) (every (lambda (n) (member n made)) (am-range-list 2 40)))
                   (push (format nil "Every number from 2 to 40 is one of the ~A or a ~A of them. (AM went on to unique factorisation.)"
                                 (am-name c) (am-name op))
                         found))
                  ((and (eq (am-name op) 'add)
                        (every (lambda (n) (member n made)) (remove-if #'oddp (am-range-list 4 40)))
                        (not (every (lambda (n) (member n made)) (am-range-list 4 40))))
                   (push (format nil "Every even number from 4 to 40 is the ~A of two ~A. (Goldbach's conjecture, in AM's run.)"
                                 (am-name op) (am-name c))
                         found)))))))
    (dolist (s (reverse found))
      (unless (member s *am-conjectures* :test #'string=)
        (setq *am-conjectures* (append *am-conjectures* (list s)))
        (setf (am-worth c) (+ (am-worth c) 100))
        (am-log "Conjecture: ~A" s)))
    (unless found (am-log "No conjecture about ~A comes to mind." (am-name c)))))

(defun am-range-list (from to) (let ((l nil)) (do ((i to (1- i))) ((< i from) l) (push i l))))

;; the numbers up to LIMIT that are members, or made by F from members
;; again and again (products of any number of them, for TIMES); F is taken
;; to grow with its second argument, as TIMES and POWER do
(defun am-made-by (f members limit)
  (let* ((ms (sort (remove-if (lambda (m) (> m limit)) members) #'<)) (made (copy-list ms)))
    (flet ((f (a b) (or (handler-case (funcall f a b) (error () nil)) (1+ limit))))
      (let ((more t))                ; closed under F with the members, to the limit; F
        (loop                        ; grows with B, so past the limit once is past it
          (unless more (return))
          (setq more nil)
          (dolist (a made)
            (dolist (b ms)
              (let ((v (f a b)))
                (cond ((> v limit) (return))
                      ((not (member v made)) (push v made) (setq more t)))))))))
    made))

;; Goldbach needs sums of exactly two, not closed sums
(defun am-sums-of-two (members limit)
  (let ((made nil))
    (dolist (a members) (dolist (b members) (when (<= (+ a b) limit) (pushnew (+ a b) made))))
    made))

;;; ---- the run --------------------------------------------------------------------------

(defun am-initial-concepts ()
  (list
   (make-instance 'am-concept :name 'bags :kind :type :generator #'random-bag :worth 500
                  :description "lists whose order does not matter")
   (make-instance 'am-concept :name 'equal :kind :predicate :domain '(bags bags) :algorithm #'bag-equal :worth 600
                  :description "two bags with the same elements, as often")
   (make-instance 'am-concept :name 'bag-union :kind :operation :domain '(bags bags) :range 'bags :algorithm #'append
                  :worth 420 :description "the elements of both bags")
   (make-instance 'am-concept :name 'bag-difference :kind :operation :domain '(bags bags) :range 'bags
                  :algorithm #'bag-difference :worth 300 :description "the first bag without the elements of the second")
   (make-instance 'am-concept :name 'bag-insert :kind :operation :domain '(bags bags) :range 'bags
                  :algorithm (lambda (a b) (cons (if a (first a) t) b)) :worth 260
                  :description "a bag with one more element")))

(defun am-restart ()
  (setq *am-concepts* nil *am-agenda* nil *am-log* nil *am-conjectures* nil *am-task-count* 0 *am-seed* 1)
  (am-reset-kb)
  (dolist (c (am-initial-concepts))
    (am-add-concept c)
    (am-propose (am-worth c) :examples c "a concept given at the start has no examples yet"))
  (am-log "AM starts with ~A concepts about bags." (length *am-concepts*))
  t)

;; do the best task on the agenda; => the task, or nil if there is none
(defun am-step ()
  (let ((task (pop *am-agenda*)))
    (when task
      (let ((c (third task)))
        (setq *am-task-count* (1+ *am-task-count*))
        (am-log "Task ~A: ~A, because ~A." *am-task-count* (subseq (am-task-string task) (1+ (position #\Space (am-task-string task))))
                (first (fourth task)))
        (push (second task) (am-done c))
        (case (second task)
          (:examples (am-fill-examples c))
          (:generalize (am-generalize c))
          (:canonize (am-canonize c))
          (:restrict (am-restrict c))
          (:repeat (am-repeat c))
          (:invert (am-invert c))
          (:extremes (am-extremes c))
          (:conjecture (am-conjecture c)))
        (am-unit c)
        (when (> (length *am-log*) 300) (setq *am-log* (subseq *am-log* 0 300)))
        task))))

(defun am-run (&optional (n 60))
  (unless *am-concepts* (am-restart))
  (dotimes (i n) (unless (am-step) (return)))
  (mapcar #'am-name *am-concepts*))

;;; ---- the window -----------------------------------------------------------------------

(defclass am-window (label-mixin border-mixin window)
  ((running :initform nil :accessor am-running)
   (seen :initform -1 :accessor am-seen)
   (hits :initform nil :accessor am-hits)                 ; ((x y w h . action) ...)
   (back :initform nil :accessor am-back)))

(defun am-hit (w x y)
  (find-if (lambda (h) (and (<= (first h) x (+ (first h) (third h))) (<= (second h) y (+ (second h) (fourth h)))))
           (am-hits w)))

;; the window: buttons; the agenda and the concepts side by side; the
;; conjectures and the log below
(defun am-draw (w)
  (let ((r (window-inside w)) (f *font-variable*) (row 12))
    (unless (and (am-back w) (= (bitmap-width (am-back w)) (window-width w))
                 (= (bitmap-height (am-back w)) (window-height w)))
      (setf (am-back w) (make-bitmap (window-width w) (window-height w))))
    (let* ((b (am-back w)) (x0 (+ (first r) 6)) (y (+ (second r) 4)) (hits nil)
           (width (third r)) (bottom (+ (second r) (fourth r)))
           (split (+ (first r) (max 200 (%quotient (* width 11) 20))))
           (mid (+ (second r) (%quotient (* (fourth r) 11) 20))))
      (setf (am-seen w) *am-changes*)
      (draw-rectangle (first r) (second r) (third r) (fourth r) alu-seta 0 b)
      ;; the buttons
      (let ((x x0))
        (dolist (bt (list (list :run (if (am-running w) "Stop" "Run")) (list :step "Step")
                          (list :restart "Restart") (list :kee "Concepts in KEE")))
          (let ((bw (+ 12 (string-width (second bt) f))))
            (draw-frame x y bw 14 1 alu-seta 255 b)
            (draw-string (second bt) (+ x 6) (+ y 2) f alu-ior b)
            (when (and (eq (first bt) :run) (am-running w)) (draw-rectangle x y bw 14 alu-xor 255 b))
            (push (list* x y bw 14 (first bt)) hits)
            (setq x (+ x bw 6))))
        (draw-string (format nil "~A tasks done, ~A concepts" *am-task-count* (length *am-concepts*))
                     (+ x 10) (+ y 2) f alu-ior b))
      (setq y (+ y 20))
      (draw-line (first r) (- y 2) (+ (first r) width -1) (- y 2) 1 alu-seta 255 b)
      ;; the agenda
      (draw-string "The agenda" x0 y f alu-ior b)
      (let ((yy (+ y row 2)))
        (dolist (task *am-agenda*)
          (when (> (+ yy row) mid) (return))
          (draw-string (am-task-string task) x0 yy f alu-ior b)
          (setq yy (+ yy row))
          (when (< (+ yy row) mid)
            (draw-string (string-append "   " (first (fourth task))) x0 yy f alu-ior b)
            (draw-rectangle x0 yy (- split x0 6) row alu-andca 120 b)
            (setq yy (+ yy row)))))
      ;; the concepts: the newest at the top, each clickable (over what of
      ;; the agenda ran past the split)
      (draw-rectangle (- split 3) (- y 1) (- (+ (first r) width) (- split 3)) (- mid y -1) alu-seta 0 b)
      (draw-line (- split 2) y (- split 2) mid 1 alu-seta 136 b)
      (draw-string "Concepts (worth, examples)" (+ split 4) y f alu-ior b)
      (let ((yy (+ y row 2)) (newest (car (last *am-concepts*))))
        (dolist (c (reverse *am-concepts*))
          (when (> (+ yy row) mid) (return))
          (let ((text (format nil "~A  ~A  ~A~A" (am-name c) (am-worth c) (length (am-examples c))
                              (case (am-kind c) (:operation "  op") (:predicate "  test") (t "")))))
            (draw-string text (+ split 4) yy f alu-ior b)
            (when (eq c newest) (draw-frame (+ split 2) (1- yy) (+ 4 (string-width text f)) (1+ row) 1 alu-seta (ink :magenta) b))
            (push (list* (+ split 2) yy (+ 4 (string-width text f)) row (list :concept (am-name c))) hits))
          (setq yy (+ yy row))))
      ;; the conjectures, then the log, latest first
      (draw-line (first r) mid (+ (first r) width -1) mid 1 alu-seta 255 b)
      (let ((yy (+ mid 4)))
        (dolist (cj *am-conjectures*)
          (draw-string (string-append "Conjecture: " cj) x0 yy f alu-ior b)
          (draw-rectangle (- x0 2) (1- yy) (+ 4 (string-width (string-append "Conjecture: " cj) f)) row alu-xor (ink :yellow) b)
          (setq yy (+ yy row)))
        (dolist (line *am-log*)
          (when (> (+ yy row) bottom) (return))
          (draw-string line x0 yy f alu-ior b)
          (setq yy (+ yy row))))
      (setf (am-hits w) hits)
      (bitblt alu-seta (third r) (fourth r) b (first r) (second r) (window-bitmap w) (first r) (second r))
      (window-changed w))))

(defmethod draw-contents ((w am-window))
  (let ((b (am-back w)) (r (window-inside w)))
    (if (and b (= (bitmap-width b) (window-width w)) (= (bitmap-height b) (window-height w)))
        (bitblt alu-seta (third r) (fourth r) b (first r) (second r) (window-bitmap w) (first r) (second r))
        (add-window-input w '(:redraw)))))

(defmethod window-click ((w am-window) button x y)
  (when (= button 0) (add-window-input w (list :click x y)))
  nil)

(defmethod mouse-documentation ((w am-window) x y)
  (let ((h (am-hit w x y)))
    (if (null h)
        "AM: Run or Step through the agenda, the best task first.  Mouse-L on a concept shows it in KEE."
        (let ((a (nthcdr 4 h)))
          (cond ((consp a) (format nil "Mouse-L: show ~A in the KEE browser." (second a)))
                ((eq a :run) "Mouse-L: run the agenda, or stop.")
                ((eq a :step) "Mouse-L: do the best task on the agenda.")
                ((eq a :restart) "Mouse-L: start again from bags.")
                (t "Mouse-L: show AM's concepts in the KEE browser."))))))

(defun am-show-in-kee (name)
  (kee (am-kb))
  (let ((k (find-kee-window)))
    (when (and k name) (kee-show k (find-unit name (am-kb))) (setf (kee-seen k) -1))))

(defun am-click (w x y)
  (let* ((h (am-hit w x y)) (a (and h (nthcdr 4 h))))
    (cond ((consp a) (am-show-in-kee (second a)))
          ((eq a :run) (setf (am-running w) (not (am-running w))))
          ((eq a :step) (am-step))
          ((eq a :restart) (setf (am-running w) nil) (am-restart))
          ((eq a :kee) (am-show-in-kee nil)))))

(defun am-loop (w)
  (am-draw w)
  (loop
    (if (am-running w)
        (progn (process-sleep 500 "Think")
               (unless (window-input w)
                 (unless (am-step) (setf (am-running w) nil) (am-log "The agenda is empty."))))
        (process-wait "Tyi" (lambda () (or (window-input w) (am-running w) (/= (am-seen w) *am-changes*)))))
    (loop
      (let ((e (and (window-input w) (take-window-input w))))
        (unless e (return))
        (when (and (consp e) (eq (first e) :click)) (am-click w (second e) (third e)))))
    (am-draw w)))

(defmethod window-process-function ((w am-window)) #'am-loop)

(defun find-am-window () (find-if (lambda (w) (typep w 'am-window)) *windows*))

;; open AM, or select it
(defun am ()
  (unless *am-concepts* (am-restart))
  (let ((w (find-am-window)))
    (if w
        (select-window w)
        (let* ((width (min (- (%screen-width) 16) 760)) (height (min (- (desktop-height) 12) 540)))
          (add-window (make-instance 'am-window :label "AM: the Automated Mathematician"
                                     :x (max 0 (%quotient (- (%screen-width) width) 2)) :y 6
                                     :width width :height height))))
    t))

;; the AM edition (am.html): the colour screen, AM over most of it, from the
;; start (or after STEPS tasks)
(defun am-edition (&optional (steps 0))
  (set-color-scheme :color)
  (am-restart)
  (dotimes (i steps) (am-step))
  (add-window (make-instance 'am-window :label "AM: the Automated Mathematician" :x 0 :y 0
                             :width (%screen-width) :height (desktop-height))))
