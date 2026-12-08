;;; -*- Mode: Lisp -*-
;;; kee.lisp — KEE: knowledge bases of frames, and a browser for them.
;;;
;;; After KEE, the Knowledge Engineering Environment of IntelliCorp (1983),
;;; which ran on the Symbolics and Xerox Lisp Machines: knowledge bases of
;;; frames it called units, rules over their slots, and pictures of the
;;; knowledge base and of its values on the screen. This is part one, the
;;; frames; the rules and the instruments are to come. The terms are KEE's,
;;; from R. Fikes and T. Kehler, "The Role of Frame-Based Representation in
;;; Reasoning", Communications of the ACM 28:9 (1985).
;;;
;;; A unit is a class or a member of classes, or both. Its slots are own
;;; slots, which describe the unit itself, and, for a class, member slots,
;;; which describe its members: a member slot of a class is a member slot of
;;; every subclass and an own slot of every member, with the class's values
;;; unless the subclass or member has its own. A slot has facets: the value
;;; class its values must belong to, the cardinality (how many it may
;;; have), the inheritance role (OVERRIDE: the nearest values; UNION: the
;;; values of every class it is inherited from), and IF-NEEDED, a function
;;; that computes the value when none is stored.
;;;
;;;   (kee)                          open the browser on the current knowledge base
;;;   (create-kb 'plant)             a knowledge base, now the current one
;;;   (create-unit 'pumps :superclasses '(equipment))
;;;   (create-unit 'pump.1 :member-of '(pumps))
;;;   (add-member-slot 'pumps 'flow :values '(0) :value-class 'number)
;;;   (get-value 'pump.1 'flow)  (put-value 'pump.1 'flow 300)
;;;
;;; The browser draws the knowledge base as a graph, the classes on the left
;;; and their subclasses and members to the right of them (a solid line to a
;;; subclass, a dotted one to a member), and shows the unit clicked on below
;;; it, with each slot's values and where they come from.

;;; ---- knowledge bases and units ---------------------------------------------------

(defclass knowledge-base ()
  ((name :initarg :name :accessor kb-name)
   (units :initform nil :accessor kb-units)            ; in the order they were made
   (rules :initform nil :accessor kb-rules)))

(defmethod print-object ((kb knowledge-base) stream)
  (format stream "#<Knowledge base ~A>" (kb-name kb)))

(defvar *knowledge-bases* nil)
(defvar *kb* nil)                                      ; the current knowledge base
(defvar *kee-changes* 0)                               ; counts changes, for the browser
(defvar *kee-reason* nil)                              ; while a rule concludes: (rule . bindings)

(defun kee-changed () (setq *kee-changes* (1+ *kee-changes*)))

(defclass unit ()
  ((name :initarg :name :accessor unit-name)
   (kb :initarg :kb :accessor unit-kb)
   (comment :initarg :comment :initform nil :accessor unit-comment)
   (superclasses :initform nil :accessor unit-superclasses)    ; units
   (member-of :initform nil :accessor unit-member-of)          ; units
   (own-slots :initform nil :accessor unit-own-slots)          ; ((name . slot) ...)
   (member-slots :initform nil :accessor unit-member-slots)))

(defmethod print-object ((u unit) stream)
  (format stream "#<Unit ~A>" (unit-name u)))

(defclass kee-slot ()
  ((name :initarg :name :accessor kee-slot-name)
   (values :initarg :values :initform nil :accessor kee-slot-values)
   (stored :initarg :stored :initform nil :accessor kee-slot-stored)   ; values are here, even none
   (value-class :initarg :value-class :initform nil :accessor kee-slot-value-class)
   (cardinality :initarg :cardinality :initform nil :accessor kee-slot-cardinality)
   (inheritance :initarg :inheritance :initform nil :accessor kee-slot-inheritance)
   (if-needed :initarg :if-needed :initform nil :accessor kee-slot-if-needed)
   (comment :initarg :comment :initform nil :accessor kee-slot-comment)
   (reason :initform nil :accessor kee-slot-reason)))     ; (rule . bindings) if a rule concluded the values

(defun create-kb (name)
  (let ((kb (find name *knowledge-bases* :key #'kb-name)))
    (unless kb
      (setq kb (make-instance 'knowledge-base :name name))
      (setq *knowledge-bases* (append *knowledge-bases* (list kb))))
    (kee-changed)
    (setq *kb* kb)))

(defun find-kb (name) (find name *knowledge-bases* :key #'kb-name))

;; the unit named NAME (a unit is itself)
(defun find-unit (name &optional (kb *kb*) (error-p t))
  (cond ((typep name 'unit) name)
        ((and kb (find name (kb-units kb) :key #'unit-name)))
        (error-p (error "No such unit:" name))))

;; a unit; made again, it keeps its slots and takes the new classes
(defun create-unit (name &key superclasses member-of comment (kb *kb*))
  (unless kb (error "No knowledge base: (create-kb name) makes one."))
  (let ((u (find-unit name kb nil)))
    (unless u
      (setq u (make-instance 'unit :name name :kb kb))
      (setf (kb-units kb) (append (kb-units kb) (list u))))
    (setf (unit-superclasses u) (mapcar (lambda (c) (find-unit c kb)) superclasses)
          (unit-member-of u) (mapcar (lambda (c) (find-unit c kb)) member-of))
    (when comment (setf (unit-comment u) comment))
    (kee-changed)
    u))

(defun delete-unit (name &optional (kb *kb*))
  (let ((u (find-unit name kb)))
    (setf (kb-units kb) (remove u (kb-units kb)))
    (dolist (v (kb-units kb))
      (setf (unit-superclasses v) (remove u (unit-superclasses v))
            (unit-member-of v) (remove u (unit-member-of v))))
    (kee-changed)
    t))

;;; ---- the class graph ---------------------------------------------------------------

;; U's superclasses, theirs and so on, nearest first, each once
(defun unit-ancestors (u)
  (let ((out nil) (queue (copy-list (unit-superclasses (find-unit u)))))
    (loop
      (when (null queue) (return (nreverse out)))
      (let ((c (pop queue)))
        (unless (member c out)
          (push c out)
          (setq queue (append queue (unit-superclasses c))))))))

(defun unit-subclasses (u)
  (let ((u (find-unit u))) (remove-if-not (lambda (v) (member u (unit-superclasses v))) (kb-units (unit-kb u)))))

(defun unit-members (u)
  (let ((u (find-unit u))) (remove-if-not (lambda (v) (member u (unit-member-of v))) (kb-units (unit-kb u)))))

;; is U a member of CLASS, or of a subclass of it?
(defun member-of-class-p (u class)
  (let ((u (find-unit u)) (class (find-unit class)))
    (and (some (lambda (c) (or (eq c class) (member class (unit-ancestors c)))) (unit-member-of u)) t)))

(defun subclass-p (u class)
  (and (member (find-unit class) (unit-ancestors u)) t))

(defun unit-class-p (u)
  (let ((u (find-unit u)))
    (or (unit-member-slots u) (unit-subclasses u) (unit-members u)) ))

;;; ---- slots and their values ----------------------------------------------------------

(defun slot-entry (alist name) (cdr (assoc name alist)))

(defun add-slot-to (u kind name values value-class cardinality inheritance if-needed comment)
  (let* ((u (find-unit u))
         (s (or (slot-entry (if (eq kind :member) (unit-member-slots u) (unit-own-slots u)) name)
                (let ((new (make-instance 'kee-slot :name name)))
                  (if (eq kind :member)
                      (setf (unit-member-slots u) (append (unit-member-slots u) (list (cons name new))))
                      (setf (unit-own-slots u) (append (unit-own-slots u) (list (cons name new)))))
                  new))))
    (when values (setf (kee-slot-values s) values (kee-slot-stored s) t))
    (when value-class (setf (kee-slot-value-class s) value-class))
    (when cardinality (setf (kee-slot-cardinality s) cardinality))
    (when inheritance (setf (kee-slot-inheritance s) inheritance))
    (when if-needed (setf (kee-slot-if-needed s) if-needed))
    (when comment (setf (kee-slot-comment s) comment))
    (when values (check-slot-values u s values))
    (kee-changed)
    s))

(defun add-own-slot (u name &key values value-class cardinality inheritance if-needed comment)
  (add-slot-to u :own name values value-class cardinality inheritance if-needed comment))

(defun add-member-slot (u name &key values value-class cardinality inheritance if-needed comment)
  (add-slot-to u :member name values value-class cardinality inheritance if-needed comment))

;; Where an own slot of U comes from: ((unit . slot) ...), U's own first, then
;; the member slots of the classes it is a member of and their superclasses,
;; nearest first. A member slot of a class: the class's, then its superclasses'.
(defun slot-sources (u name &optional (kind :own))
  (let* ((u (find-unit u)) (out nil)
         (local (slot-entry (if (eq kind :member) (unit-member-slots u) (unit-own-slots u)) name))
         (classes (if (eq kind :member)
                      (unit-ancestors u)
                      (let ((cs nil))
                        (dolist (c (unit-member-of u))
                          (dolist (a (cons c (unit-ancestors c))) (unless (member a cs) (push a cs))))
                        (nreverse cs)))))
    (when local (push (cons u local) out))
    (dolist (c classes)
      (let ((s (slot-entry (unit-member-slots c) name)))
        (when s (push (cons c s) out))))
    (nreverse out)))

;; a facet of the slot: the nearest that says
(defun slot-facet (u name facet &optional (kind :own))
  (dolist (src (slot-sources u name kind))
    (let ((v (funcall facet (cdr src)))) (when v (return v)))))

;; the values of slot NAME of U, and the unit they come from (:computed if
;; IF-NEEDED made them, :union if from several)
(defun slot-values-and-source (u name &optional (kind :own))
  (let* ((u (find-unit u)) (sources (slot-sources u name kind)))
    (unless sources (error "No such slot:" name (unit-name u)))
    (let ((stored (remove-if-not (lambda (src) (kee-slot-stored (cdr src))) sources)))
      (cond ((and stored (eq (slot-facet u name #'kee-slot-inheritance kind) :union) (cdr stored))
             (let ((vals nil))
               (dolist (src stored) (dolist (v (kee-slot-values (cdr src))) (pushnew v vals :test #'equal)))
               (values (nreverse vals) :union)))
            (stored (values (kee-slot-values (cdr (first stored))) (car (first stored))))
            ((slot-facet u name #'kee-slot-if-needed kind)
             (values (list (funcall (slot-facet u name #'kee-slot-if-needed kind) u)) :computed))
            (t (values nil nil))))))

(defun get-values (u name) (values (slot-values-and-source u name)))
(defun get-value (u name) (first (get-values u name)))
(defun get-member-values (class name) (values (slot-values-and-source class name :member)))

(defun slot-exists-p (u name) (and (slot-sources u name) t))

;; does VALUE belong to the value class VC: a type, (:one-of v ...), or a
;; class unit, (:member-of class)
(defun value-in-class-p (value vc kb)
  (cond ((null vc) t)
        ((and (consp vc) (eq (first vc) :one-of)) (and (member value (rest vc) :test #'equal) t))
        ((and (consp vc) (eq (first vc) :member-of))
         (let ((v (find-unit value kb nil))) (and v (member-of-class-p v (find-unit (second vc) kb)))))
        ((symbolp vc) (typep value vc))
        (t t)))

(defun check-slot-values (u s values)
  (let ((vc (or (kee-slot-value-class s) (slot-facet u (kee-slot-name s) #'kee-slot-value-class)))
        (card (or (kee-slot-cardinality s) (slot-facet u (kee-slot-name s) #'kee-slot-cardinality))))
    (dolist (v values)
      (unless (value-in-class-p v vc (unit-kb u))
        (error (format nil "~A is not in the value class of ~A of ~A:" v (kee-slot-name s) (unit-name u)) vc)))
    (when (and card (> (length values) card))
      (error (format nil "~A of ~A takes at most ~A values:" (kee-slot-name s) (unit-name u) card) values))))

;; store VALUES in U's own slot NAME, replacing what it inherited
(defun put-values (u name values)
  (let* ((u (find-unit u)))
    (unless (slot-exists-p u name) (error "No such slot:" name (unit-name u)))
    (let ((s (or (slot-entry (unit-own-slots u) name)
                 (let ((new (make-instance 'kee-slot :name name)))
                   (setf (unit-own-slots u) (append (unit-own-slots u) (list (cons name new))))
                   new))))
      (check-slot-values u s values)
      (setf (kee-slot-values s) values (kee-slot-stored s) t (kee-slot-reason s) *kee-reason*)
      (kee-changed)
      values)))

(defun put-value (u name value) (put-values u name (list value)) value)

;; forget U's own values of NAME: it inherits again
(defun remove-values (u name)
  (let ((s (slot-entry (unit-own-slots (find-unit u)) name)))
    (when s (setf (kee-slot-values s) nil (kee-slot-stored s) nil (kee-slot-reason s) nil) (kee-changed))
    t))

;; the names of U's own slots, its own and the inherited, in order
(defun own-slot-names (u)
  (let ((u (find-unit u)) (names nil))
    (dolist (c (unit-member-of u))                   ; the most general class's first
      (dolist (a (reverse (cons c (unit-ancestors c))))
        (dolist (e (unit-member-slots a)) (pushnew (car e) names))))
    (dolist (e (unit-own-slots u)) (pushnew (car e) names))
    (nreverse names)))

(defun member-slot-names (u)
  (let ((u (find-unit u)) (names nil))
    (dolist (a (reverse (cons u (unit-ancestors u))))
      (dolist (e (unit-member-slots a)) (pushnew (car e) names)))
    (nreverse names)))

;;; ---- rules ---------------------------------------------------------------------
;;;
;;; A rule, as KEE wrote them: premises and conclusions about slots.
;;;
;;;   (defrule tank-high
;;;     "A tank more than 90 per cent full raises its alarm."
;;;     (if (?t is in tanks) (the fullness of ?t is ?f) (> ?f 90)
;;;      then (the alarm of ?t is high)))
;;;
;;; A premise is (the SLOT of UNIT is VALUE), true when VALUE is one of the
;;; slot's values; (UNIT is in CLASS), true when the unit is a member of
;;; the class or of a subclass; or any Lisp form, true when not NIL. A
;;; variable, ?name, takes any unit or value that makes the premises true,
;;; the same one wherever it appears. A conclusion (the SLOT of UNIT is
;;; VALUE) stores VALUE in the slot, with the rule and the variables as the
;;; reason; any other conclusion is a Lisp form, done.
;;;
;;; (forward-chain) tries every rule on everything it can match, again and
;;; again until nothing new is concluded. (find-value unit slot) chains
;;; backward: it tries the rules that conclude the slot, proving their
;;; premises the same way, and stores what the first that succeeds
;;; concludes. (query '(the status of ?p is off)) asks a premise of the
;;; knowledge base, backward. (why unit slot) says how the value came.

(defclass rule ()
  ((name :initarg :name :accessor rule-name)
   (comment :initarg :comment :initform nil :accessor rule-comment)
   (premises :initarg :premises :accessor rule-premises)
   (conclusions :initarg :conclusions :accessor rule-conclusions)))

(defmethod print-object ((r rule) stream)
  (format stream "#<Rule ~A>" (rule-name r)))

(defun kee-word-p (x word) (and (symbolp x) (string= (symbol-name x) word)))

(defun kee-var-p (x)
  (and (symbolp x) x (> (length (symbol-name x)) 1) (char= (char (symbol-name x) 0) #\?)))

;; (the SLOT of UNIT is VALUE) => (slot unit value); (UNIT is in CLASS) => (:class unit class)
(defun kee-slot-pattern (p)
  (and (consp p) (= (length p) 6) (kee-word-p (first p) "THE") (kee-word-p (third p) "OF") (kee-word-p (fifth p) "IS")
       (list (second p) (fourth p) (sixth-of p))))
(defun sixth-of (l) (nth 5 l))
(defun kee-class-pattern (p)
  (and (consp p) (= (length p) 4) (kee-word-p (second p) "IS") (kee-word-p (third p) "IN")
       (list (first p) (fourth p))))

(defun create-rule (name premises conclusions &key comment (kb *kb*))
  (unless kb (error "No knowledge base: (create-kb name) makes one."))
  (let ((r (make-instance 'rule :name name :premises premises :conclusions conclusions :comment comment)))
    (setf (kb-rules kb) (append (remove name (kb-rules kb) :key #'rule-name) (list r)))
    (kee-changed)
    r))

;; (defrule name ["comment"] (if premise ... then conclusion ...))
(defmacro defrule (name &rest body)
  (let* ((comment (when (stringp (first body)) (first body)))
         (form (if comment (second body) (first body)))
         (then (position-if (lambda (x) (kee-word-p x "THEN")) form)))
    (unless (and (consp form) (kee-word-p (first form) "IF") then)
      (error "A rule is (if premise ... then conclusion ...):" form))
    `(create-rule ',name ',(subseq form 1 then) ',(nthcdr (1+ then) form) :comment ,comment)))

(defun find-rule (name &optional (kb *kb*))
  (or (find name (kb-rules kb) :key #'rule-name) (error "No such rule:" name)))

;;; ---- matching ------------------------------------------------------------------------

(defun kee-value-of (x bindings)
  (if (kee-var-p x) (let ((e (assoc x bindings))) (if e (cdr e) x)) x))

(defun kee-bound-p (x bindings) (or (not (kee-var-p x)) (assoc x bindings)))

;; BINDINGS with PATTERN matched to VALUE, or :FAIL
(defun kee-match (pattern value bindings)
  (cond ((not (kee-var-p pattern)) (if (equal pattern value) bindings :fail))
        ((assoc pattern bindings) (if (equal (cdr (assoc pattern bindings)) value) bindings :fail))
        (t (acons pattern value bindings))))

;; a form with the variables' values put in, quoted
(defun kee-instantiate (form bindings)
  (cond ((kee-var-p form) (let ((e (assoc form bindings))) (if e (list 'quote (cdr e)) form)))
        ((consp form) (cons (kee-instantiate (car form) bindings) (kee-instantiate (cdr form) bindings)))
        (t form)))

;; a premise or conclusion with the variables' values put in, as it is shown
(defun kee-substitute (form bindings)
  (cond ((kee-var-p form) (kee-value-of form bindings))
        ((consp form) (cons (kee-substitute (car form) bindings) (kee-substitute (cdr form) bindings)))
        (t form)))

(defvar *kee-proving* nil)            ; ((unit . slot) ...) being proved, backward

;; the ways to make premise P true, given BINDINGS: a list of bindings.
;; BACKWARD: a slot's values are found by chaining backward first.
(defun kee-premise-bindings (p bindings kb backward)
  (let ((sp (kee-slot-pattern p)) (cp (kee-class-pattern p)) (out nil))
    (cond (sp
           (destructuring-bind (slot unit value) sp
             (dolist (u (if (kee-bound-p unit bindings)
                            (let ((v (find-unit (kee-value-of unit bindings) kb nil))) (and v (list v)))
                            (kb-units kb)))
               (when (slot-exists-p u slot)
                 (let ((b1 (kee-match unit (unit-name u) bindings)))
                   (unless (eq b1 :fail)
                     (dolist (v (if backward (find-values u slot kb) (get-values u slot)))
                       (let ((b2 (kee-match value v b1)))
                         (unless (eq b2 :fail) (push b2 out))))))))))
          (cp
           (destructuring-bind (unit class) cp
             (let ((c (find-unit (kee-value-of class bindings) kb)))
               (dolist (u (if (kee-bound-p unit bindings)
                              (let ((v (find-unit (kee-value-of unit bindings) kb nil))) (and v (list v)))
                              (kb-units kb)))
                 (when (member-of-class-p u c)
                   (let ((b1 (kee-match unit (unit-name u) bindings)))
                     (unless (eq b1 :fail) (push b1 out))))))))
          ((handler-case (eval (kee-instantiate p bindings)) (error () nil))
           (push bindings out)))
    (nreverse out)))

;; the ways to make all PREMISES true
(defun kee-all-bindings (premises bindings kb backward)
  (if (null premises)
      (list bindings)
      (let ((out nil))
        (dolist (b (kee-premise-bindings (first premises) bindings kb backward))
          (setq out (append out (kee-all-bindings (rest premises) b kb backward))))
        out)))

;; do a conclusion; => (unit slot value) if a slot was changed
(defun kee-conclude (c bindings rule kb)
  (let ((sp (kee-slot-pattern c)))
    (if sp
        (destructuring-bind (slot unit value) sp
          (let ((u (find-unit (kee-value-of unit bindings) kb nil)) (v (kee-value-of value bindings)))
            (when (and u (not (kee-var-p v)) (not (equal (get-values u slot) (list v))))
              (let ((*kee-reason* (cons rule bindings))) (put-value u slot v))
              (list (unit-name u) slot v))))
        (progn (eval (kee-instantiate c bindings)) nil))))

;;; ---- chaining --------------------------------------------------------------------------

(defvar *kee-trace* nil)                ; ((rule unit slot value) ...), the last conclusions, latest first

;; Try every rule on everything, until nothing new is concluded.
;; => ((unit slot value rule) ...) in the order concluded
(defun forward-chain (&key (kb *kb*) (limit 50))
  (let ((done nil))
    (dotimes (round limit)
      (let ((changed nil))
        (dolist (r (kb-rules kb))
          (dolist (b (kee-all-bindings (rule-premises r) nil kb nil))
            (dolist (c (rule-conclusions r))
              (let ((x (kee-conclude c b r kb)))
                (when x
                  (setq changed t)
                  (push (append x (list (rule-name r))) done)
                  (push (cons (rule-name r) x) *kee-trace*))))))
        (unless changed (return))))
    (setq *kee-trace* (subseq *kee-trace* 0 (min 40 (length *kee-trace*))))
    (nreverse done)))

;; The values of SLOT of U, chaining backward: the first rule that concludes
;; the slot and whose premises can be proved gives them; else they are as
;; stored or inherited.
(defun find-values (u slot &optional (kb *kb*))
  (let* ((u (find-unit u kb)) (key (cons u slot)))
    (if (member key *kee-proving* :test #'equal)
        (get-values u slot)
        (let ((*kee-proving* (cons key *kee-proving*)))
          (dolist (r (kb-rules kb) (get-values u slot))
            (dolist (c (rule-conclusions r))
              (let ((sp (kee-slot-pattern c)))
                (when (and sp (eq (first sp) slot))
                  (let ((b0 (kee-match (second sp) (unit-name u) nil)))
                    (unless (eq b0 :fail)
                      (let ((b (first (kee-all-bindings (rule-premises r) b0 kb t))))
                        (when b
                          (let ((x (kee-conclude c b r kb)))
                            (when x (push (cons (rule-name r) x) *kee-trace*)))
                          (return-from find-values (get-values u slot))))))))))))))

(defun find-value (u slot &optional (kb *kb*)) (first (find-values u slot kb)))

;; the ways the premise GOAL is true, chaining backward: a list of bindings
(defun query (goal &key (kb *kb*))
  (mapcar #'reverse (kee-premise-bindings goal nil kb t)))

;;; ---- explanations -----------------------------------------------------------------------

;; how the value of SLOT of U came to be: a list of lines
(defun why (u slot)
  (let* ((u (find-unit u)) (s (slot-entry (unit-own-slots u) slot)) (r (and s (kee-slot-reason s))))
    (multiple-value-bind (vals source) (slot-values-and-source u slot)
      (let ((head (format nil "The ~A of ~A is ~{~A~^, ~}" slot (unit-name u) (mapcar #'kee-value-string vals))))
        (cond (r (append (list (format nil "~A: rule ~A concluded it, because at the time" head (rule-name (car r))))
                         (mapcar (lambda (p) (format nil "  ~A" (kee-premise-string (kee-substitute p (cdr r)))))
                                 (rule-premises (car r)))))
              ((eq source :computed) (list (format nil "~A: computed when asked for." head)))
              ((eq source :union) (list (format nil "~A: the values of all its classes." head)))
              ((eq source u) (list (format nil "~A: stored." head)))
              (source (list (format nil "~A: inherited from ~A." head (unit-name source))))
              (t (list (format nil "The ~A of ~A is unknown." slot (unit-name u)))))))))

;; WHY, printed
(defun explain (u slot)
  (dolist (line (why u slot)) (write-string line) (terpri))
  (values))

(defun kee-premise-string (p)
  (let ((*print-escape* nil))
    (cond ((kee-slot-pattern p) (format nil "the ~A of ~A is ~A" (second p) (fourth p) (kee-value-string (sixth-of p))))
          ((kee-class-pattern p) (format nil "~A is in ~A" (first p) (fourth p)))
          (t (princ-to-string p)))))

;;; ---- the browser ------------------------------------------------------------------

(defclass kee-window (label-mixin border-mixin window)
  ((kb :initform nil :initarg :kb :accessor kee-kb)
   (unit :initform nil :accessor kee-unit)                   ; the unit shown below the graph
   (history :initform nil :accessor kee-history)
   (nodes :initform nil :accessor kee-nodes)                 ; ((unit x y width) ...), window coordinates
   (hits :initform nil :accessor kee-hits)                   ; ((x y w h . target) ...)
   (seen :initform -1 :accessor kee-seen)                    ; *kee-changes* when last drawn
   (pan :initform (list 0 0) :accessor kee-pan)               ; the graph moved by dragging it
   (drag :initform nil :accessor kee-drag)                    ; (x y) while it is dragged
   (back :initform nil :accessor kee-back)))

(defconstant kee-row 13)

;; the area of the graph and of the unit shown: (x y width height)
(defun kee-graph-rect (w)
  (let ((r (window-inside w)))
    (list (first r) (second r) (third r) (max 40 (- (fourth r) (kee-unit-height w))))))

(defun kee-unit-height (w) (min 210 (%quotient (* (fourth (window-inside w)) 2) 5)))

;; The graph, laid out left to right: a unit is placed once, under the first
;; of its classes; its subclasses and then its members come after it, each a
;; row lower. A unit's row is in the middle of its children's.
(defun kee-layout (w)
  (let* ((kb (kee-kb w)) (gr (kee-graph-rect w)) (f *font-variable*)
         (placed nil) (columns (make-vector 20 0)) (rows 0) (tree nil))
    (labels ((children (u) (append (unit-subclasses u) (unit-members u)))
             (walk (u depth)                     ; => (unit depth row children...)
               (push u placed)
               (setf (aref columns (min 19 depth)) (max (aref columns (min 19 depth)) (string-width (string (unit-name u)) f)))
               (let ((kids nil))
                 (dolist (c (children u))
                   (unless (member c placed) (push (walk c (1+ depth)) kids)))
                 (setq kids (nreverse kids))
                 (let ((row (if kids
                                (/ (+ (third (first kids)) (third (car (last kids)))) 2)
                                (prog1 rows (setq rows (1+ rows))))))
                   (list u depth row kids)))))
      (dolist (u (kb-units kb))
        (when (and (null (unit-superclasses u)) (null (unit-member-of u)) (not (member u placed)))
          (push (walk u 0) tree)))
      (dolist (u (kb-units kb))                 ; units on a cycle, or left over
        (unless (member u placed) (push (walk u 0) tree)))
      (let* ((xs (make-vector 21 0)) (gap 26)
             (height (* rows kee-row))
             (top (+ (second gr) 8 (max 0 (%quotient (- (fourth gr) 16 height) 2)) (second (kee-pan w))))
             (nodes nil))
        (dotimes (i 20) (setf (aref xs (1+ i)) (+ (aref xs i) (aref columns i) (if (> (aref columns i) 0) gap 0))))
        (let ((left (+ (first gr) 10 (max 0 (%quotient (- (third gr) 20 (aref xs 20)) 2)) (first (kee-pan w)))))
          (labels ((place (node)
                     (push (list (first node) (+ left (aref xs (min 19 (second node))))
                                 (+ top (round (* (third node) kee-row)))
                                 (string-width (string (unit-name (first node))) f))
                           nodes)
                     (mapc #'place (fourth node))))
            (mapc #'place tree)))
        (setf (kee-nodes w) (nreverse nodes))))))

(defun kee-node (w u) (assoc u (kee-nodes w)))

(defun kee-dotted-line (x0 y0 x1 y1 ink b)
  (let* ((n (max 1 (%quotient (max (abs (- x1 x0)) (abs (- y1 y0))) 3))))
    (dotimes (i (1+ n))
      (when (evenp i)
        (draw-point (+ x0 (round (* i (- x1 x0)) n)) (+ y0 (round (* i (- y1 y0)) n)) alu-seta ink b)))))

(defun kee-draw-graph (w b)
  (let ((f *font-variable*) (half (%quotient kee-row 2)) (gr (kee-graph-rect w)))
    (kee-layout w)
    ;; the links: from the right of a class to the left of each subclass and member
    (dolist (n (kee-nodes w))
      (let ((u (first n)) (x (second n)) (y (third n)))
        (dolist (c (unit-superclasses u))
          (let ((p (kee-node w c)))
            (when p (draw-line (+ (second p) (fourth p) 3) (+ (third p) half) (- x 3) (+ y half) 1 alu-seta 170 b))))
        (dolist (c (unit-member-of u))
          (let ((p (kee-node w c)))
            (when p (kee-dotted-line (+ (second p) (fourth p) 3) (+ (third p) half) (- x 3) (+ y half) 170 b))))))
    ;; the units: classes in the colour of classes, members in black
    (dolist (n (kee-nodes w))
      (let ((u (first n)) (x (second n)) (y (third n)) (wd (fourth n)))
        (when (and (>= y (second gr)) (< (+ y kee-row) (+ (second gr) (fourth gr))))
          (draw-rectangle (- x 2) y (+ wd 4) (1- kee-row) alu-seta 0 b)
          (draw-string (string (unit-name u)) x (1+ y) f alu-ior b)
          (when (unit-class-p u) (draw-frame (- x 3) (1- y) (+ wd 6) (1+ kee-row) 1 alu-seta (ink :magenta) b))
          (when (eq u (kee-unit w)) (draw-rectangle (- x 2) y (+ wd 4) (1- kee-row) alu-xor 255 b))
          (push (list* (- x 2) y (+ wd 4) kee-row u) (kee-hits w)))))))

;; a value as it is shown
(defun kee-value-string (v)
  (cond ((typep v 'unit) (string (unit-name v)))
        ((floatp v) (format nil "~A" (/ (round (* v 100)) 100.0)))
        (t (let ((*print-escape* nil)) (princ-to-string v)))))

;; The unit shown, as lines of pieces: (string . target) where target is a
;; unit to go to, or nil.
(defun kee-unit-lines (u)
  (let ((lines nil) (kb (unit-kb u)))
    (flet ((line (&rest pieces) (push pieces lines))
           (units (us) (let ((out nil))
                         (dolist (v us) (when out (push (cons ", " nil) out)) (push (cons (string (unit-name v)) v) out))
                         (nreverse out))))
      (line (cons (string-append "Unit " (string (unit-name u))) nil)
            (cons (string-append "   in knowledge base " (string (kb-name kb))) nil))
      (when (unit-comment u) (line (cons (unit-comment u) nil)))
      (when (unit-superclasses u) (push (cons (cons "Superclasses: " nil) (units (unit-superclasses u))) lines))
      (when (unit-subclasses u) (push (cons (cons "Subclasses: " nil) (units (unit-subclasses u))) lines))
      (when (unit-member-of u) (push (cons (cons "Member of: " nil) (units (unit-member-of u))) lines))
      (when (unit-members u) (push (cons (cons "Members: " nil) (units (unit-members u))) lines))
      (flet ((slot-line (name kind)
               (multiple-value-bind (vals source) (slot-values-and-source u name kind)
                 (let ((pieces (list (cons (string-append "   " (string name) ":  ") nil))) (first t))
                   (dolist (v vals)
                     (unless first (push (cons ", " nil) pieces))
                     (setq first nil)
                     (let ((target (and (symbolp v) (find-unit v kb nil))))
                       (push (cons (kee-value-string v) (or target (and (typep v 'unit) v))) pieces)))
                   (when (null vals) (push (cons "unknown" nil) pieces))
                   (let ((local (and (eq kind :own) (slot-entry (unit-own-slots u) name))))
                     (when (and local (kee-slot-reason local) (eq source u))
                       (push (cons (format nil "    concluded by rule ~A" (rule-name (car (kee-slot-reason local)))) nil) pieces)))
                   (cond ((eq source :computed) (push (cons "    computed" nil) pieces))
                         ((eq source :union) (push (cons "    from all its classes" nil) pieces))
                         ((and source (not (eq source u)))
                          (push (cons "    from " nil) pieces) (push (cons (string (unit-name source)) source) pieces)))
                   (push (nreverse pieces) lines)))))
        (let ((own (own-slot-names u)))
          (when own
            (line (cons "Own slots" nil))
            (dolist (s own) (slot-line s :own))))
        (let ((mem (member-slot-names u)))
          (when mem
            (line (cons "Member slots" nil))
            (dolist (s mem) (slot-line s :member))))))
    (nreverse lines)))

(defun kee-draw-unit (w b)
  (let* ((r (window-inside w)) (gr (kee-graph-rect w)) (f *font-variable*)
         (top (+ (second gr) (fourth gr))) (y (+ top 4)) (bottom (+ (second r) (fourth r))))
    (draw-rectangle (first r) top (third r) (- bottom top) alu-seta 0 b)   ; over what the graph drew past its edge
    (draw-line (first r) top (+ (first r) (third r) -1) top 1 alu-seta 255 b)
    (let ((u (kee-unit w)))
      (if (null u)
          (draw-string "Mouse-L on a unit in the graph shows its slots here." (+ (first r) 6) y f alu-ior b)
          (let ((columns (if (and (> (length (kee-unit-lines u)) (%quotient (- bottom y) kee-row))
                                  (>= (third r) 520))
                             2 1)))
            (let* ((lines (kee-unit-lines u)) (per (max 1 (%quotient (- bottom y 2) kee-row)))
                   (colw (%quotient (third r) columns)) (i 0))
              (dolist (pieces lines)
                (let ((col (%quotient i per)) (row (rem i per)))
                  (when (< col columns)
                    (let ((x (+ (first r) 6 (* col colw))) (yy (+ y (* row kee-row))))
                      (dolist (p pieces)
                        (let ((wd (string-width (car p) f)))
                          (draw-string (car p) x yy f alu-ior b)
                          (when (cdr p)
                            (draw-line x (+ yy kee-row -2) (+ x wd -1) (+ yy kee-row -2) 1 alu-seta (ink :magenta) b)
                            (push (list* x yy wd kee-row (cdr p)) (kee-hits w)))
                          (setq x (+ x wd)))))))
                (setq i (1+ i)))))))))

(defun kee-draw (w)
  (let ((r (window-inside w)))
    (unless (and (kee-back w) (= (bitmap-width (kee-back w)) (window-width w))
                 (= (bitmap-height (kee-back w)) (window-height w)))
      (setf (kee-back w) (make-bitmap (window-width w) (window-height w))))
    (let ((b (kee-back w)))
      (setf (kee-hits w) nil (kee-seen w) *kee-changes*)
      (draw-rectangle (first r) (second r) (third r) (fourth r) alu-seta 0 b)
      (when (kee-unit w)
        (unless (and (kee-kb w) (member (kee-unit w) (kb-units (kee-kb w)))) (setf (kee-unit w) nil)))
      (if (kee-kb w)
          (kee-draw-graph w b)
          (draw-string "No knowledge base: (create-kb 'name) makes one." (+ (first r) 6) (+ (second r) 6) *font-variable* alu-ior b))
      (kee-draw-unit w b)
      (bitblt alu-seta (third r) (fourth r) b (first r) (second r) (window-bitmap w) (first r) (second r))
      (window-changed w))))

(defmethod draw-contents ((w kee-window))
  (let ((b (kee-back w)) (r (window-inside w)))
    (if (and b (= (bitmap-width b) (window-width w)) (= (bitmap-height b) (window-height w)))
        (bitblt alu-seta (third r) (fourth r) b (first r) (second r) (window-bitmap w) (first r) (second r))
        (add-window-input w '(:redraw)))))

(defun kee-hit (w x y)
  (find-if (lambda (h) (and (>= x (first h)) (< x (+ (first h) (third h)))
                            (>= y (second h)) (< y (+ (second h) (fourth h)))))
           (kee-hits w)))

(defun kee-show (w u)
  (when (and (kee-unit w) (not (eq u (kee-unit w)))) (push (kee-unit w) (kee-history w)))
  (setf (kee-unit w) u))

;; Mouse-L on a unit shows it; dragged over the rest of the graph, it moves the graph
(defmethod window-click ((w kee-window) button x y)
  (when (= button 0)
    (let ((gr (kee-graph-rect w)))
      (if (and (not (kee-hit w x y)) (< (second gr) y (+ (second gr) (fourth gr))))
          (progn (add-window-input w (list :down x y)) :track)
          (progn (add-window-input w (list :click x y)) nil)))))

(defmethod window-track ((w kee-window) x y) (add-window-input w (list :move x y)))
(defmethod window-release ((w kee-window) button x y) (add-window-input w (list :move x y)) (add-window-input w '(:up)))

(defun kee-drag-to (w x y)
  (let ((d (kee-drag w)))
    (when d
      (setf (kee-pan w) (list (+ (first (kee-pan w)) (- x (first d))) (+ (second (kee-pan w)) (- y (second d))))
            (kee-drag w) (list x y)))))

(defmethod mouse-documentation ((w kee-window) x y)
  (let ((h (kee-hit w x y)))
    (if h
        (format nil "Mouse-L: show the unit ~A." (unit-name (nthcdr 4 h)))
        "KEE: Mouse-L on a unit shows its slots; dragged, it moves the graph.  A solid line goes to a subclass, a dotted one to a member.")))

(defun kee-loop (w)
  (kee-draw w)
  (loop
    (process-wait "Tyi" (lambda () (or (window-input w) (/= (kee-seen w) *kee-changes*))))
    (loop
      (let ((e (and (window-input w) (take-window-input w))))
        (unless e (return))
        (when (consp e)
          (case (first e)
            (:click (let ((h (kee-hit w (second e) (third e))))
                      (when h (kee-show w (nthcdr 4 h)))))
            (:down (setf (kee-drag w) (list (second e) (third e))))
            (:move (kee-drag-to w (second e) (third e)))
            (:up (setf (kee-drag w) nil))))))
    (kee-draw w)))

(defmethod window-process-function ((w kee-window)) #'kee-loop)

(defun find-kee-window () (find-if (lambda (w) (typep w 'kee-window)) *windows*))

;; open the browser on the current knowledge base (the example's, if there is none)
(defun kee (&optional (kb *kb*))
  (unless kb (setq kb (kee-example)))
  (let ((w (find-kee-window)))
    (if w
        (progn (setf (kee-kb w) (if (typep kb 'knowledge-base) kb (find-kb kb)) (kee-seen w) -1)
               (select-window w))
        (let* ((width (min (- (%screen-width) 16) 760)) (height (min (- (desktop-height) 12) 560)))
          (add-window (make-instance 'kee-window :label "KEE" :kb (if (typep kb 'knowledge-base) kb (find-kb kb))
                                     :x (max 0 (%quotient (- (%screen-width) width) 2)) :y 6
                                     :width width :height height))))
    t))

;; the KEE edition (kee.html): the colour screen, the example and a Listener under the browser
(defun kee-edition ()
  (set-color-scheme :color)
  (let* ((kb (kee-example)) (height (- (desktop-height) (min 150 (%quotient (desktop-height) 4))))
         (wide (>= (%screen-width) 800))            ; room for the panel beside the browser
         (pw (if wide (max 300 (%quotient (* (%screen-width) 2) 5)) -4))
         (w (make-instance 'kee-window :label "KEE" :kb kb :x 0 :y 0 :width (- (%screen-width) pw 4) :height height))
         (listener (find-if (lambda (v) (typep v 'listener-window)) *windows*)))
    (setf (kee-unit w) (find-unit 'pump.1 kb))
    (when listener                              ; under the browser, for trying the functions
      (reshape-window listener 0 (+ height 4) (%screen-width) (- (desktop-height) height 4)))
    (add-window w)
    (if wide
        (plant-panel :x (- (%screen-width) pw) :y 0 :width pw :height height)
        (when listener (listener-write listener (format nil "~%(plant-panel) opens the plant's instruments.~%"))))
    (when listener (select-window listener))   ; the keyboard to the Listener
    t))

;;; ---- instruments ----------------------------------------------------------------
;;;
;;; After KEE's ActiveImages: pictures of slot values on a panel, each tied
;;; to a slot of a unit and redrawn when the knowledge base changes.
;;;
;;;   :dial         a needle over a scale from MIN to MAX
;;;   :thermometer  a column filled from MIN to MAX
;;;   :digital      the value as a number
;;;   :lamp         a lamp whose colour says the value: COLORS ((value colour) ...)
;;;   :slider       a knob dragged from MIN to MAX, which puts the value
;;;   :strip-chart  the value over time, the latest on the right
;;;
;;; (kee-panel "Plant" '((:dial pt.1 reading :min 0 :max 20) ...)) opens a
;;; panel of them. A value put with a slider runs the rules forward.

(defclass instrument ()
  ((kind :initarg :kind :accessor instrument-kind)
   (unit :initarg :unit :accessor instrument-unit)
   (slot :initarg :slot :accessor instrument-slot)
   (label :initarg :label :initform nil :accessor instrument-label)
   (min :initarg :min :initform 0 :accessor instrument-min)
   (max :initarg :max :initform 100 :accessor instrument-max)
   (colors :initarg :colors :initform nil :accessor instrument-colors)
   (span :initarg :span :initform 1 :accessor instrument-span)       ; cells across
   (history :initform nil :accessor instrument-history)              ; the strip chart's samples, latest first
   (rect :initform nil :accessor instrument-rect)))                  ; (x y w h) where it was drawn

(defmethod print-object ((i instrument) stream)
  (format stream "#<Instrument ~(~A~) ~A ~A>" (instrument-kind i) (instrument-unit i) (instrument-slot i)))

(defun make-instrument (kind unit slot &rest options)
  (apply #'make-instance 'instrument :kind kind :unit unit :slot slot options))

(defun instrument-value (i)
  (handler-case (get-value (instrument-unit i) (instrument-slot i)) (error () nil)))

;; the value as a fraction of the way from MIN to MAX, 0 to 1
(defun instrument-fraction (i)
  (let ((v (instrument-value i)) (lo (instrument-min i)) (hi (instrument-max i)))
    (if (numberp v) (max 0.0 (min 1.0 (/ (float (- v lo)) (max 1e-9 (- hi lo))))) 0.0)))

(defun instrument-title (i)
  (or (instrument-label i) (format nil "~A ~A" (instrument-unit i) (instrument-slot i))))

;; keep a sample for the strip chart: at most 200
(defun instrument-sample (i)
  (let ((v (instrument-value i)))
    (when (numberp v)
      (push v (instrument-history i))
      (when (> (length (instrument-history i)) 200)
        (setf (instrument-history i) (subseq (instrument-history i) 0 200))))))

(defun kee-number-string (v)
  (cond ((integerp v) (princ-to-string v))
        ((numberp v) (format nil "~A" (/ (round (* v 10)) 10.0)))
        ((null v) "?")
        (t (kee-value-string v))))

(defun draw-instrument (i b x y w h)
  (let* ((f *font-variable*) (v (instrument-value i)) (ink (ink :deep-blue)) (fr (instrument-fraction i))
         (title (instrument-title i)))
    (setf (instrument-rect i) (list x y w h))
    (draw-frame x y w h 1 alu-seta 136 b)
    (draw-string title (+ x (max 3 (%quotient (- w (string-width title f)) 2))) (+ y 3) f alu-ior b)
    (let ((ix (+ x 6)) (iy (+ y 17)) (iw (- w 12)) (ih (- h 22)))
      (case (instrument-kind i)
        (:dial
         (let* ((r (max 8 (min (%quotient iw 2) (- ih 14)))) (cx (+ ix (%quotient iw 2))) (cy (+ iy r 2)))
           ;; the scale: an arc of ticks, the needle, the value under it
           (dotimes (k 11)
             (let* ((a (* pi (- 1 (/ k 10.0)))) (c (cos a)) (s (sin a)) (in (if (evenp k) (- r 7) (- r 4))))
               (draw-line (+ cx (round (* in c))) (- cy (round (* in s))) (+ cx (round (* r c))) (- cy (round (* r s))) 1 alu-seta 255 b)))
           (let ((a (* pi (- 1 fr))))
             (draw-line cx cy (+ cx (round (* (- r 9) (cos a)))) (- cy (round (* (- r 9) (sin a)))) 2 alu-seta (ink :red) b))
           (draw-filled-circle cx cy 3 alu-seta 255 b)
           (let ((text (kee-number-string v)))
             (draw-string text (- cx (%quotient (string-width text f) 2)) (+ cy 4) f alu-ior b))))
        (:thermometer
         (let* ((tw 14) (tx (+ ix (%quotient (- iw tw) 2) -16)) (filled (round (* fr (- ih 4)))))
           (draw-frame tx iy tw ih 1 alu-seta 255 b)
           (draw-rectangle (1+ tx) (+ iy ih -1 (- filled)) (- tw 2) filled alu-seta (ink :cyan) b)
           (draw-string (kee-number-string (instrument-max i)) (+ tx tw 4) iy f alu-ior b)
           (draw-string (kee-number-string (instrument-min i)) (+ tx tw 4) (+ iy ih -10) f alu-ior b)
           (draw-string (kee-number-string v) (+ tx tw 4) (+ iy (%quotient ih 2) -5) f alu-ior b)))
        (:digital
         (let* ((text (kee-number-string v)) (big (large-font :bold t)))
           (draw-rectangle ix (+ iy 2) iw (- ih 4) alu-seta (ink :pale-yellow) b)
           (draw-frame ix (+ iy 2) iw (- ih 4) 1 alu-seta 255 b)
           (draw-string text (+ ix (max 2 (%quotient (- iw (string-width text big)) 2))) (+ iy (%quotient (- ih 18) 2)) big alu-ior b)))
        (:lamp
         (let* ((color (second (assoc v (instrument-colors i)))) (r (max 6 (min 16 (%quotient (- ih 14) 2))))
                (cx (+ ix (%quotient iw 2))) (cy (+ iy r 1)) (text (kee-number-string v)))
           (draw-filled-circle cx cy r alu-seta (if color (ink color) 136) b)
           (draw-circle cx cy r alu-seta 255 b)
           (draw-string text (- cx (%quotient (string-width text f) 2)) (+ cy r 3) f alu-ior b)))
        (:slider
         (let* ((ty (+ iy (%quotient ih 2) -2)) (kx (+ ix (round (* fr (- iw 8))))))
           (draw-rectangle ix ty iw 4 alu-seta 136 b)
           (draw-rectangle (+ ix 1) (1+ ty) (round (* fr (- iw 2))) 2 alu-seta (ink :cyan) b)
           (draw-rectangle kx (- ty 7) 8 18 alu-seta (ink :deep-blue) b)
           (draw-frame kx (- ty 7) 8 18 1 alu-seta 255 b)
           (draw-string (kee-number-string (instrument-min i)) ix (+ ty 13) f alu-ior b)
           (let ((hi (kee-number-string (instrument-max i))))
             (draw-string hi (- (+ ix iw) (string-width hi f)) (+ ty 13) f alu-ior b))
           (let ((text (kee-number-string v)))
             (draw-string text (- (+ ix (%quotient iw 2)) (%quotient (string-width text f) 2)) (+ ty 13) f alu-ior b))))
        (:strip-chart
         (let ((samples (instrument-history i)) (lo (instrument-min i)) (hi (instrument-max i)))
           (draw-rectangle ix iy iw ih alu-seta (ink :pale-yellow) b)
           (draw-frame ix iy iw ih 1 alu-seta 255 b)
           (dotimes (k 3) (let ((gy (+ iy (round (* (1+ k) ih) 4)))) (draw-line (1+ ix) gy (+ ix iw -2) gy 1 alu-seta (ink :light-grey) b)))
           (let ((px nil) (py nil) (x (+ ix iw -2)))
             (dolist (sv samples)
               (when (< x (+ ix 1)) (return))
               (let ((y (- (+ iy ih -2) (round (* (- ih 4) (max 0.0 (min 1.0 (/ (float (- sv lo)) (max 1e-9 (- hi lo))))))))))
                 (when px (draw-line px py x y 1 alu-seta (ink :red) b))
                 (setq px x py y x (- x 2)))))
           (draw-string (kee-number-string v) (+ ix 3) (+ iy 2) f alu-ior b)))))))

;;; ---- the panel ------------------------------------------------------------------

(defclass kee-panel-window (label-mixin border-mixin window)
  ((instruments :initform nil :initarg :instruments :accessor panel-instruments)
   (step :initform nil :initarg :step :accessor panel-step)        ; a function: one step of a simulation
   (running :initform nil :accessor panel-running)
   (seen :initform -1 :accessor panel-seen)
   (drag :initform nil :accessor panel-drag)                       ; the slider being dragged
   (buttons :initform nil :accessor panel-buttons)
   (back :initform nil :accessor panel-back)))

(defconstant panel-cell-height 96)

;; lay the instruments out in rows of cells, as many across as fit
(defun panel-draw (w)
  (let ((r (window-inside w)))
    (unless (and (panel-back w) (= (bitmap-width (panel-back w)) (window-width w))
                 (= (bitmap-height (panel-back w)) (window-height w)))
      (setf (panel-back w) (make-bitmap (window-width w) (window-height w))))
    (let* ((b (panel-back w)) (f *font-variable*)
           (across (max 2 (%quotient (- (third r) 8) 120))) (cw (%quotient (- (third r) 8) across))
           (ch (min panel-cell-height (max 50 (%quotient (- (fourth r) (if (panel-step w) 22 4)) (max 1 (panel-rows w across))))))
           (col 0) (y (+ (second r) 4)))
      (setf (panel-seen w) *kee-changes* (panel-buttons w) nil)
      (draw-rectangle (first r) (second r) (third r) (fourth r) alu-seta 0 b)
      (dolist (i (panel-instruments w))
        (let ((span (min across (instrument-span i))))
          (when (> (+ col span) across) (setq col 0 y (+ y ch)))
          (draw-instrument i b (+ (first r) 4 (* col cw)) y (- (* span cw) 4) (- ch 4))
          (setq col (+ col span))))
      ;; Run and Step, if there is something to run
      (when (panel-step w)
        (let ((by (+ (second r) (fourth r) -18)) (x (+ (first r) 4)))
          (dolist (bt (list (list :run (if (panel-running w) "Stop" "Run")) (list :step "Step")))
            (let ((bw (+ 12 (string-width (second bt) f))))
              (draw-frame x by bw 14 1 alu-seta 255 b)
              (draw-string (second bt) (+ x 6) (+ by 2) f alu-ior b)
              (when (and (eq (first bt) :run) (panel-running w)) (draw-rectangle x by bw 14 alu-xor 255 b))
              (push (list x by bw 14 (first bt)) (panel-buttons w))
              (setq x (+ x bw 6))))))
      (bitblt alu-seta (third r) (fourth r) b (first r) (second r) (window-bitmap w) (first r) (second r))
      (window-changed w))))

(defun panel-rows (w across)
  (let ((rows 1) (col 0))
    (dolist (i (panel-instruments w) rows)
      (let ((span (min across (instrument-span i))))
        (when (> (+ col span) across) (setq col 0 rows (1+ rows)))
        (setq col (+ col span))))))

(defmethod draw-contents ((w kee-panel-window))
  (let ((b (panel-back w)) (r (window-inside w)))
    (if (and b (= (bitmap-width b) (window-width w)) (= (bitmap-height b) (window-height w)))
        (bitblt alu-seta (third r) (fourth r) b (first r) (second r) (window-bitmap w) (first r) (second r))
        (add-window-input w '(:redraw)))))

(defun panel-instrument-at (w x y)
  (find-if (lambda (i) (let ((r (instrument-rect i)))
                         (and r (<= (first r) x (+ (first r) (third r))) (<= (second r) y (+ (second r) (fourth r))))))
           (panel-instruments w)))

(defun panel-button-at (w x y)
  (find-if (lambda (bt) (and (<= (first bt) x (+ (first bt) (third bt))) (<= (second bt) y (+ (second bt) (fourth bt)))))
           (panel-buttons w)))

;; a slider set from the mouse at X: the value there, rounded, and the rules run
(defun panel-slide (w i x)
  (let* ((r (instrument-rect i)) (ix (+ (first r) 6)) (iw (- (third r) 12))
         (fr (max 0.0 (min 1.0 (/ (float (- x ix 4)) (max 1 (- iw 8))))))
         (lo (instrument-min i)) (hi (instrument-max i))
         (v (+ lo (* fr (- hi lo)))))
    (setq v (if (and (integerp lo) (integerp hi) (> (- hi lo) 20)) (round v) (/ (round (* v 10)) 10.0)))
    (unless (equal v (instrument-value i))
      (put-value (instrument-unit i) (instrument-slot i) v)
      (forward-chain :kb (unit-kb (find-unit (instrument-unit i)))))))

(defmethod window-click ((w kee-panel-window) button x y)
  (when (= button 0)
    (let ((i (panel-instrument-at w x y)))
      (if (and i (eq (instrument-kind i) :slider))
          (progn (add-window-input w (list :slide x y)) :track)
          (progn (add-window-input w (list :click x y)) nil)))))

(defmethod window-track ((w kee-panel-window) x y) (add-window-input w (list :move x y)))
(defmethod window-release ((w kee-panel-window) button x y) (add-window-input w '(:up)))

(defmethod mouse-documentation ((w kee-panel-window) x y)
  (let ((i (panel-instrument-at w x y)) (bt (panel-button-at w x y)))
    (cond (bt (if (eq (fifth bt) :step) "Mouse-L: one step of the plant, and the rules." "Mouse-L: run the plant, or stop it."))
          ((and i (eq (instrument-kind i) :slider))
           (format nil "Mouse-L, dragged: set the ~A of ~A; the rules run." (instrument-slot i) (instrument-unit i)))
          (i (format nil "The ~A of ~A." (instrument-slot i) (instrument-unit i)))
          (t "KEE panel: instruments on the slots of the knowledge base."))))

(defun panel-tick (w)
  (when (panel-step w) (funcall (panel-step w)))
  (dolist (i (panel-instruments w))
    (when (eq (instrument-kind i) :strip-chart) (instrument-sample i))))

(defun panel-loop (w)
  (panel-draw w)
  (loop
    (if (panel-running w)
        (progn (process-sleep 300 "Run")
               (unless (window-input w) (panel-tick w)))
        (process-wait "Tyi" (lambda () (or (window-input w) (panel-running w) (/= (panel-seen w) *kee-changes*)))))
    (loop
      (let ((e (and (window-input w) (take-window-input w))))
        (unless e (return))
        (when (consp e)
          (case (first e)
            (:slide (let ((i (panel-instrument-at w (second e) (third e))))
                      (setf (panel-drag w) i)
                      (when i (panel-slide w i (second e)))))
            (:move (when (panel-drag w) (panel-slide w (panel-drag w) (second e))))
            (:up (setf (panel-drag w) nil))
            (:click (let ((bt (panel-button-at w (second e) (third e))))
                      (case (and bt (fifth bt))
                        (:run (setf (panel-running w) (not (panel-running w))))
                        (:step (panel-tick w)))))))))
    ;; a change not made by a tick: the strip charts note it too
    (unless (or (panel-running w) (= (panel-seen w) *kee-changes*))
      (dolist (i (panel-instruments w))
        (when (eq (instrument-kind i) :strip-chart) (instrument-sample i))))
    (panel-draw w)))

(defmethod window-process-function ((w kee-panel-window)) #'panel-loop)

(defun find-kee-panel () (find-if (lambda (w) (typep w 'kee-panel-window)) *windows*))

;; a panel of instruments: SPECS ((kind unit slot option ...) ...)
(defun kee-panel (title specs &key step (x 40) (y 40) (width 520) (height 330))
  (let ((w (make-instance 'kee-panel-window :label title :x x :y y :width width :height height :step step
                          :instruments (mapcar (lambda (s) (apply #'make-instrument s)) specs))))
    (dolist (i (panel-instruments w)) (when (eq (instrument-kind i) :strip-chart) (instrument-sample i)))
    (add-window w)
    w))

;;; ---- the plant, running ---------------------------------------------------------------

;; one minute of the plant: the pumps that run fill their tanks, the tanks
;; empty at their outflow, then the rules run
(defun kee-plant-step ()
  (let ((*kb* (find-kb 'plant)))
    (dolist (tank (unit-members 'tanks))
      (let ((in 0))
        (dolist (p (kb-units *kb*))
          (when (and (member-of-class-p p 'pumps) (eq (get-value p 'status) 'ok)
                     (member (unit-name tank) (get-values p 'fills)))
            (setq in (+ in (/ (get-value p 'flow) (length (get-values p 'fills)))))))
        (let ((level (max 0 (min (get-value tank 'capacity)
                                 (round (+ (get-value tank 'level) in (- (get-value tank 'outflow))))))))
          (unless (= level (get-value tank 'level)) (put-value tank 'level level)))))
    (forward-chain)))

(defvar *kee-plant-panel*
  '((:thermometer tank.a level :label "TANK.A level" :min 0 :max 5000)
    (:lamp tank.a alarm :label "TANK.A alarm" :colors ((none :green) (low :yellow) (high :red)))
    (:lamp pump.1 status :label "PUMP.1" :colors ((ok :green) (off :light-grey) (fault :red)))
    (:digital pump.1 flow :label "PUMP.1 flow")
    (:dial pt.1 reading :label "PT.1 pressure" :min 0 :max 20)
    (:lamp relief.1 position :label "RELIEF.1" :colors ((closed :green) (open :red)))
    (:strip-chart tank.a level :label "TANK.A level over time" :min 0 :max 5000 :span 2)
    (:slider pt.1 reading :label "Set PT.1 pressure" :min 0 :max 20)
    (:slider tank.a outflow :label "TANK.A outflow" :min 0 :max 400)))

(defun plant-panel (&key (width (min 520 (- (%screen-width) 8))) (height (min 340 (- (desktop-height) 8)))
                         (x (min 40 (- (%screen-width) width))) (y (min 40 (- (desktop-height) height))))
  (unless (find-kb 'plant) (kee-example))
  (or (find-kee-panel)
      (kee-panel "KEE: the plant" *kee-plant-panel* :step #'kee-plant-step :x x :y y :width width :height height)))

;;; ---- the example: a small process plant ---------------------------------------------

;; pumps that fill tanks, valves, and sensors; the classes carry what their
;; members have in common, and COMBINED.SENSORS has two superclasses
(defun kee-example ()
  (create-kb 'plant)
  (create-unit 'equipment :comment "Everything in the plant.")
  (add-member-slot 'equipment 'status :values '(ok) :value-class '(:one-of ok fault off))
  (add-member-slot 'equipment 'location :value-class 'symbol)
  (create-unit 'pumps :superclasses '(equipment) :comment "Pumps move liquid into the tanks.")
  (add-member-slot 'pumps 'flow :values '(0) :value-class 'number :comment "litres a minute")
  (add-member-slot 'pumps 'max.pressure :values '(10) :value-class 'number :comment "bar")
  (add-member-slot 'pumps 'fills :value-class '(:member-of tanks) :cardinality 2)
  (create-unit 'centrifugal.pumps :superclasses '(pumps))
  (add-member-slot 'centrifugal.pumps 'max.pressure :values '(16))
  (create-unit 'piston.pumps :superclasses '(pumps))
  (add-member-slot 'piston.pumps 'max.pressure :values '(40))
  (create-unit 'tanks :superclasses '(equipment) :comment "Tanks hold what the pumps bring.")
  (add-member-slot 'tanks 'capacity :values '(5000) :value-class 'number :comment "litres")
  (add-member-slot 'tanks 'level :values '(0) :value-class 'number :comment "litres")
  (add-member-slot 'tanks 'outflow :values '(150) :value-class 'number :comment "litres a minute")
  (add-member-slot 'tanks 'alarm :values '(none) :value-class '(:one-of none low high))
  (add-member-slot 'tanks 'fullness :comment "per cent, computed when asked for"
                   :if-needed (lambda (u) (round (* 100 (get-value u 'level)) (max 1 (get-value u 'capacity)))))
  (create-unit 'valves :superclasses '(equipment))
  (add-member-slot 'valves 'position :values '(closed) :value-class '(:one-of open closed))
  (create-unit 'relief.valves :superclasses '(valves) :comment "They open when the pressure is too high.")
  (add-member-slot 'relief.valves 'set.pressure :values '(12) :value-class 'number)
  (create-unit 'sensors :superclasses '(equipment))
  (add-member-slot 'sensors 'reading :value-class 'number)
  (add-member-slot 'sensors 'measures :inheritance :union)
  (create-unit 'pressure.sensors :superclasses '(sensors))
  (add-member-slot 'pressure.sensors 'measures :values '(pressure))
  (create-unit 'temperature.sensors :superclasses '(sensors))
  (add-member-slot 'temperature.sensors 'measures :values '(temperature))
  (create-unit 'combined.sensors :superclasses '(pressure.sensors temperature.sensors)
               :comment "One sensor for both: it measures what both its superclasses do.")
  ;; the plant itself
  (create-unit 'tank.a :member-of '(tanks))
  (put-value 'tank.a 'level 3200)
  (create-unit 'tank.b :member-of '(tanks))
  (put-value 'tank.b 'capacity 8000)
  (put-value 'tank.b 'level 1000)
  (put-value 'tank.b 'outflow 0)
  (create-unit 'pump.1 :member-of '(centrifugal.pumps) :comment "The main feed pump.")
  (put-values 'pump.1 'fills '(tank.a))
  (put-value 'pump.1 'flow 300)
  (put-value 'pump.1 'location 'hall.1)
  (create-unit 'pump.2 :member-of '(piston.pumps))
  (put-value 'pump.2 'status 'fault)
  (put-values 'pump.2 'fills '(tank.a tank.b))
  (create-unit 'valve.1 :member-of '(valves))
  (put-value 'valve.1 'position 'open)
  (create-unit 'relief.1 :member-of '(relief.valves))
  (create-unit 'pt.1 :member-of '(pressure.sensors))
  (put-value 'pt.1 'reading 7.5)
  (create-unit 'tt.1 :member-of '(temperature.sensors))
  (put-value 'tt.1 'reading 64)
  (create-unit 'cs.1 :member-of '(combined.sensors))
  ;; the rules
  (setf (kb-rules (find-kb 'plant)) nil)
  (defrule tank-high
    "A tank more than 90 per cent full raises its alarm."
    (if (?t is in tanks) (the fullness of ?t is ?f) (> ?f 90)
     then (the alarm of ?t is high)))
  (defrule tank-low
    "A tank less than 10 per cent full raises its alarm too."
    (if (?t is in tanks) (the fullness of ?t is ?f) (< ?f 10)
     then (the alarm of ?t is low)))
  (defrule tank-normal
    "Between, the alarm is off."
    (if (?t is in tanks) (the fullness of ?t is ?f) (<= 10 ?f 90)
     then (the alarm of ?t is none)))
  (defrule stop-filling
    "A pump that is running stops when a tank it fills is nearly full."
    (if (the alarm of ?t is high) (?p is in pumps) (the fills of ?p is ?t) (the status of ?p is ok)
     then (the status of ?p is off) (the flow of ?p is 0)))
  (defrule start-filling
    "A pump that was stopped starts again when a tank it fills is nearly empty."
    (if (the alarm of ?t is low) (?p is in pumps) (the fills of ?p is ?t) (the status of ?p is off)
     then (the status of ?p is ok) (the flow of ?p is 300)))
  (defrule relieve-pressure
    "The relief valve opens when PT.1 reads more than it is set for."
    (if (the reading of pt.1 is ?r) (the set.pressure of relief.1 is ?limit) (> ?r ?limit)
     then (the position of relief.1 is open)))
  (defrule pressure-normal
    "And closes again when the pressure is down."
    (if (the reading of pt.1 is ?r) (the set.pressure of relief.1 is ?limit) (<= ?r ?limit)
     then (the position of relief.1 is closed)))
  (forward-chain)
  (find-kb 'plant))
