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
   (units :initform nil :accessor kb-units)))          ; in the order they were made

(defmethod print-object ((kb knowledge-base) stream)
  (format stream "#<Knowledge base ~A>" (kb-name kb)))

(defvar *knowledge-bases* nil)
(defvar *kb* nil)                                      ; the current knowledge base
(defvar *kee-changes* 0)                               ; counts changes, for the browser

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
   (comment :initarg :comment :initform nil :accessor kee-slot-comment)))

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
      (setf (kee-slot-values s) values (kee-slot-stored s) t)
      (kee-changed)
      values)))

(defun put-value (u name value) (put-values u name (list value)) value)

;; forget U's own values of NAME: it inherits again
(defun remove-values (u name)
  (let ((s (slot-entry (unit-own-slots (find-unit u)) name)))
    (when s (setf (kee-slot-values s) nil (kee-slot-stored s) nil) (kee-changed))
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
          (let ((columns (if (> (length (kee-unit-lines u)) (%quotient (- bottom y) kee-row)) 2 1)))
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
         (w (make-instance 'kee-window :label "KEE" :kb kb :x 0 :y 0 :width (%screen-width) :height height))
         (listener (find-if (lambda (v) (typep v 'listener-window)) *windows*)))
    (setf (kee-unit w) (find-unit 'pump.1 kb))
    (when listener                              ; under the browser, for trying the functions
      (reshape-window listener 0 (+ height 4) (%screen-width) (- (desktop-height) height 4)))
    (add-window w)
    (when listener (select-window listener))   ; the keyboard to the Listener
    t))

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
  (find-kb 'plant))
