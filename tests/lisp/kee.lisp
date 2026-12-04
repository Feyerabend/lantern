;;; kee.lisp — tests for KEE (world/kee.lisp): units, own and member slots,
;;; inheritance, facets, the example knowledge base and the browser.

(check (product-loaded-p (find-product :kee)) nil)
(load-product :kee)
(check (fboundp 'get-value) t)

;;; a knowledge base of its own
(create-kb 'test-kb)
(check (kb-name *kb*) 'test-kb)
(create-unit 'animals :comment "Living things that move.")
(add-member-slot 'animals 'legs :values '(4) :value-class 'integer)
(add-member-slot 'animals 'covering :values '(skin))
(add-member-slot 'animals 'eats :inheritance :union)
(create-unit 'birds :superclasses '(animals))
(add-member-slot 'birds 'legs :values '(2))
(add-member-slot 'birds 'covering :values '(feathers))
(add-member-slot 'birds 'eats :values '(seeds))
(create-unit 'penguins :superclasses '(birds))
(add-member-slot 'penguins 'eats :values '(fish))
(create-unit 'tweety :member-of '(birds))
(create-unit 'opus :member-of '(penguins))
(create-unit 'rex :member-of '(animals))

;; the class graph
(check (unit-ancestors 'penguins) (list (find-unit 'birds) (find-unit 'animals)))
(check (unit-subclasses 'animals) (list (find-unit 'birds)))
(check (unit-members 'birds) (list (find-unit 'tweety)))
(check (member-of-class-p 'opus 'animals) t)
(check (member-of-class-p 'rex 'birds) nil)
(check (subclass-p 'penguins 'animals) t)
(check (subclass-p 'animals 'penguins) nil)
(check (and (unit-class-p 'birds) t) t)
(check (unit-class-p 'tweety) nil)

;; a member slot is an own slot of each member: the nearest values (override)
(check (get-value 'tweety 'legs) 2)
(check (get-value 'rex 'legs) 4)
(check (get-value 'opus 'covering) 'feathers)
(check (multiple-value-list (slot-values-and-source 'opus 'covering)) (list '(feathers) (find-unit 'birds)))
;; and the values of every class with UNION
(check (get-values 'opus 'eats) '(fish seeds))
(check (get-values 'tweety 'eats) '(seeds))
(check (get-values 'rex 'eats) nil)
;; a member slot of a class is a member slot of its subclasses
(check (get-member-values 'penguins 'legs) '(2))
(check (member-slot-names 'penguins) '(legs covering eats))
(check (own-slot-names 'opus) '(legs covering eats))
(check (own-slot-names 'animals) nil)

;; put a value: the member's own, the class's unchanged
(put-value 'opus 'legs 2)
(put-value 'tweety 'legs 1)
(check (get-value 'tweety 'legs) 1)
(check (get-member-values 'birds 'legs) '(2))
(check (multiple-value-list (slot-values-and-source 'tweety 'legs)) (list '(1) (find-unit 'tweety)))
(remove-values 'tweety 'legs)
(check (get-value 'tweety 'legs) 2)                ; inherited again

;; the value class and the cardinality are checked
(defun fails-p (thunk) (handler-case (progn (funcall thunk) nil) (error () t)))
(check (fails-p (lambda () (put-value 'tweety 'legs 'many))) t)
(add-member-slot 'animals 'colour :value-class '(:one-of red green blue) :cardinality 2)
(put-values 'rex 'colour '(green blue))
(check (get-values 'rex 'colour) '(green blue))
(check (fails-p (lambda () (put-value 'rex 'colour 'pink))) t)
(check (fails-p (lambda () (put-values 'rex 'colour '(red green blue)))) t)
(add-member-slot 'animals 'friend :value-class '(:member-of birds))
(put-value 'rex 'friend 'tweety)
(check (get-value 'rex 'friend) 'tweety)
(check (fails-p (lambda () (put-value 'tweety 'friend 'rex))) t)
(check (fails-p (lambda () (put-value 'tweety 'no-such-slot 1))) t)
(check (fails-p (lambda () (get-value 'tweety 'no-such-slot))) t)
(check (fails-p (lambda () (find-unit 'no-such-unit))) t)

;; own slots of a class describe the class, and are not inherited
(add-own-slot 'birds 'species-count :values '(10000))
(check (get-value 'birds 'species-count) 10000)
(check (slot-exists-p 'tweety 'species-count) nil)

;; IF-NEEDED computes a value when none is stored
(add-member-slot 'animals 'leg-pairs :if-needed (lambda (u) (/ (get-value u 'legs) 2)))
(check (multiple-value-list (slot-values-and-source 'rex 'leg-pairs)) '((2) :computed))
(check (get-value 'tweety 'leg-pairs) 1)
(put-value 'rex 'leg-pairs 7)
(check (get-value 'rex 'leg-pairs) 7)                  ; a stored value comes first

;; a unit made again keeps its slots; a deleted one leaves the graph
(create-unit 'tweety :member-of '(birds) :comment "A canary.")
(check (unit-comment (find-unit 'tweety)) "A canary.")
(check (get-value 'tweety 'eats) 'seeds)
(delete-unit 'rex)
(check (find-unit 'rex *kb* nil) nil)
(check (length (kb-units *kb*)) 5)

;; every change is counted, for the browser
(let ((n *kee-changes*))
  (put-value 'tweety 'legs 2)
  (check (> *kee-changes* n) t))

;;; the example: the plant
(let ((kb (kee-example)))
  (check (kb-name kb) 'plant)
  (check (eq *kb* kb) t)
  (check (length (kb-units kb)) 20)
  (check (get-value 'pump.1 'max.pressure) 16)
  (check (get-value 'pump.2 'max.pressure) 40)
  (check (get-value 'pump.2 'status) 'fault)
  (check (get-value 'pump.1 'status) 'ok)
  (check (get-values 'pump.2 'fills) '(tank.a tank.b))
  (check (get-value 'tank.a 'fullness) 64)
  (check (get-value 'tank.b 'fullness) 12)                     ; 12.5, to even
  (check (get-values 'cs.1 'measures) '(pressure temperature))   ; two superclasses, UNION
  (check (unit-ancestors 'combined.sensors)
         (mapcar #'find-unit '(pressure.sensors temperature.sensors sensors equipment)))
  (check (fails-p (lambda () (put-value 'pump.1 'fills 'valve.1))) t)   ; not a tank
  (check (fails-p (lambda () (put-value 'valve.1 'position 'ajar))) t)
  ;; made again, the example is the same
  (kee-example)
  (check (length (kb-units (find-kb 'plant))) 20))

;;; the browser, without a process: the graph and the unit shown
(defvar *k* (make-instance 'kee-window :label "KEE" :kb (find-kb 'plant) :x 0 :y 0 :width 760 :height 520))
(setf (window-bitmap *k*) (make-bitmap 760 520))
(kee-draw *k*)
(check (length (kee-nodes *k*)) 20)
;; a class is to the left of its subclasses and members, and each unit is drawn once
(flet ((x-of (name) (second (kee-node *k* (find-unit name)))))
  (check (< (x-of 'equipment) (x-of 'pumps) (x-of 'centrifugal.pumps) (x-of 'pump.1)) t)
  (check (< (x-of 'pressure.sensors) (x-of 'combined.sensors) (x-of 'cs.1)) t))
(check (length (remove-duplicates (mapcar #'first (kee-nodes *k*)))) 20)
;; no two units on top of each other
(check (let ((ok t))
         (dolist (a (kee-nodes *k*) ok)
           (dolist (b (kee-nodes *k*))
             (when (and (not (eq a b)) (= (third a) (third b))
                        (< (second a) (+ (second b) (fourth b))) (< (second b) (+ (second a) (fourth a))))
               (setq ok nil)))))
       t)
;; clicking a unit in the graph shows it
(let* ((n (kee-node *k* (find-unit 'pump.2))) (h (kee-hit *k* (+ 2 (second n)) (+ 2 (third n)))))
  (check (nthcdr 4 h) (find-unit 'pump.2))
  (kee-show *k* (nthcdr 4 h)))
(kee-draw *k*)
(check (kee-unit *k*) (find-unit 'pump.2))
;; its lines: the values and where they come from, and the units to go to
(let ((text (mapcar (lambda (l) (apply #'string-append (mapcar #'car l))) (kee-unit-lines (find-unit 'pump.2)))))
  (check (find "   MAX.PRESSURE:  40    from PISTON.PUMPS" text :test #'string=) "   MAX.PRESSURE:  40    from PISTON.PUMPS")
  (check (find "   STATUS:  FAULT" text :test #'string=) "   STATUS:  FAULT")
  (check (find "   FILLS:  TANK.A, TANK.B" text :test #'string=) "   FILLS:  TANK.A, TANK.B"))
(let ((text (mapcar (lambda (l) (apply #'string-append (mapcar #'car l))) (kee-unit-lines (find-unit 'tank.a)))))
  (check (find "   FULLNESS:  64    computed" text :test #'string=) "   FULLNESS:  64    computed"))
(let ((text (mapcar (lambda (l) (apply #'string-append (mapcar #'car l))) (kee-unit-lines (find-unit 'cs.1)))))
  (check (find "   MEASURES:  PRESSURE, TEMPERATURE    from all its classes" text :test #'string=)
         "   MEASURES:  PRESSURE, TEMPERATURE    from all its classes"))
(let ((text (mapcar (lambda (l) (apply #'string-append (mapcar #'car l))) (kee-unit-lines (find-unit 'pumps)))))
  (check (find "Member slots" text :test #'string=) "Member slots")
  (check (find "Subclasses: CENTRIFUGAL.PUMPS, PISTON.PUMPS" text :test #'string=) "Subclasses: CENTRIFUGAL.PUMPS, PISTON.PUMPS"))
;; a value that names a unit goes to it
(let ((h (find-if (lambda (h) (eq (nthcdr 4 h) (find-unit 'tank.b))) (kee-hits *k*))))
  (check (and h t) t)
  (kee-show *k* (nthcdr 4 h))
  (check (kee-unit *k*) (find-unit 'tank.b))
  (check (first (kee-history *k*)) (find-unit 'pump.2)))
;; dragging the graph moves it
(let ((x (second (kee-node *k* (find-unit 'equipment)))))
  (setf (kee-drag *k*) (list 100 100))
  (kee-drag-to *k* 130 90)
  (setf (kee-drag *k*) nil)
  (kee-draw *k*)
  (check (second (kee-node *k* (find-unit 'equipment))) (+ x 30))
  (setf (kee-pan *k*) (list 0 0)))
;; a change is seen
(kee-draw *k*)
(check (kee-seen *k*) *kee-changes*)
(put-value 'tank.b 'level 4000)
(check (/= (kee-seen *k*) *kee-changes*) t)
(check (get-value 'tank.b 'fullness) 50)

(report "kee")
