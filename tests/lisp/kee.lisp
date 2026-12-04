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

;;; rules: matching
(check (kee-var-p '?x) t)
(check (kee-var-p '?) nil)
(check (kee-var-p 'x) nil)
(check (kee-match '?x 3 nil) '((?x . 3)))
(check (kee-match '?x 3 '((?x . 3))) '((?x . 3)))
(check (kee-match '?x 4 '((?x . 3))) :fail)
(check (kee-match 'a 'a nil) nil)
(check (kee-match 'a 'b nil) :fail)
(check (kee-slot-pattern '(the level of tank.a is ?l)) '(level tank.a ?l))
(check (kee-slot-pattern '(> ?l 3)) nil)
(check (kee-class-pattern '(?t is in tanks)) '(?t tanks))
(check (kee-substitute '(> ?f 90) '((?f . 95))) '(> 95 90))
(check (fails-p (lambda () (eval '(defrule bad (when (?x is in y) (the a of ?x is b)))))) t)

;;; rules: the plant's, forward
(kee-example)
(check (mapcar #'rule-name (kb-rules *kb*)) '(tank-high tank-low tank-normal stop-filling start-filling relieve-pressure pressure-normal))
(check (get-value 'relief.1 'position) 'closed)        ; the example ran them: 7.5 is under 12
(check (get-value 'tank.a 'alarm) 'none)
(check (forward-chain) nil)                            ; nothing more to conclude
(put-value 'tank.a 'level 4800)
(check (forward-chain) '((tank.a alarm high tank-high) (pump.1 status off stop-filling) (pump.1 flow 0 stop-filling)))
(check (get-value 'pump.2 'status) 'fault)             ; a pump with a fault is left alone
(check (why 'tank.a 'alarm)
       '("The ALARM of TANK.A is HIGH: rule TANK-HIGH concluded it, because at the time"
         "  TANK.A is in TANKS" "  the FULLNESS of TANK.A is 96" "  (> 96 90)"))
(check (first (why 'tank.a 'level)) "The LEVEL of TANK.A is 4800: stored.")
(check (first (why 'pump.1 'max.pressure)) "The MAX.PRESSURE of PUMP.1 is 16: inherited from CENTRIFUGAL.PUMPS.")
(check (first (why 'tank.a 'fullness)) "The FULLNESS of TANK.A is 96: computed when asked for.")
;; a value put by hand has no rule for a reason
(put-value 'pump.1 'status 'ok)
(check (first (why 'pump.1 'status)) "The STATUS of PUMP.1 is OK: stored.")
;; the browser says which rule concluded a value
(let ((text (mapcar (lambda (l) (apply #'string-append (mapcar #'car l))) (kee-unit-lines (find-unit 'tank.a)))))
  (check (find "   ALARM:  HIGH    concluded by rule TANK-HIGH" text :test #'string=) "   ALARM:  HIGH    concluded by rule TANK-HIGH"))
;; a rule defined again replaces the old one
(defrule tank-high "Now at 95." (if (?t is in tanks) (the fullness of ?t is ?f) (> ?f 95) then (the alarm of ?t is high)))
(check (length (kb-rules *kb*)) 7)
(check (rule-comment (find-rule 'tank-high)) "Now at 95.")

;;; rules: backward
(kee-example)
(put-value 'pt.1 'reading 13)
(check (get-value 'relief.1 'position) 'closed)        ; nothing has run the rules yet
(check (find-value 'relief.1 'position) 'open)          ; asked for, the rule that concludes it runs
(check (get-value 'relief.1 'position) 'open)
(check (second (why 'relief.1 'position)) "  the READING of PT.1 is 13")
(put-value 'tank.b 'level 500)
(check (query '(the alarm of ?t is ?a)) '(((?t . tank.a) (?a . none)) ((?t . tank.b) (?a . low))))
(check (query '(the alarm of tank.b is high)) nil)
(check (query '(?p is in piston.pumps)) '(((?p . pump.2))))
(check (find-value 'pump.1 'location) 'hall.1)          ; no rule: the value as it is
;; a rule that needs itself does not go round for ever
(create-kb 'loop-kb)
(create-unit 'thing)
(add-own-slot 'thing 'a :values '(1))
(defrule a-from-a (if (the a of thing is ?x) (numberp ?x) then (the a of thing is 2)))
(check (find-value 'thing 'a) 2)
(check (forward-chain) nil)
(kee-example)

;;; instruments and the panel, without a process
(kee-example)
(let ((d (make-instrument :dial 'pt.1 'reading :min 0 :max 20))
      (l (make-instrument :lamp 'relief.1 'position :colors '((closed :green) (open :red))))
      (c (make-instrument :strip-chart 'tank.a 'level :min 0 :max 5000)))
  (check (instrument-value d) 7.5)
  (check (instrument-fraction d) 0.375)
  (check (instrument-title d) "PT.1 READING")
  (instrument-sample c) (instrument-sample c)
  (check (instrument-history c) '(3200 3200))
  (dotimes (i 300) (instrument-sample c))
  (check (length (instrument-history c)) 200)
  ;; each kind draws, and leaves ink where it is
  (let ((b (make-bitmap 200 120)))
    (dolist (kind '(:dial :thermometer :digital :lamp :slider :strip-chart))
      (draw-rectangle 0 0 200 120 alu-seta 0 b)
      (draw-instrument (make-instrument kind 'pt.1 'reading :min 0 :max 20) b 0 0 200 120)
      (check (list kind (> (let ((n 0)) (dotimes (y 120) (dotimes (x 200) (unless (= 0 (%bitmap-pixel b x y)) (setq n (1+ n))))) n) 200))
             (list kind t))))
  ;; a lamp is the colour of its value
  (let ((b (make-bitmap 100 80)))
    (draw-instrument l b 0 0 100 80)
    (check (%bitmap-pixel b 50 (+ 17 1 (max 6 (min 16 (%quotient (- 58 14) 2))))) (ink :green))))

(defvar *p* (make-instance 'kee-panel-window :label "Plant" :x 0 :y 0 :width 520 :height 340 :step #'kee-plant-step
                           :instruments (mapcar (lambda (s) (apply #'make-instrument s)) *kee-plant-panel*)))
(setf (window-bitmap *p*) (make-bitmap 520 340))
(panel-draw *p*)
(check (every #'instrument-rect (panel-instruments *p*)) t)
;; no two instruments overlap, and all are inside the window
(check (let ((ok t) (rs (mapcar #'instrument-rect (panel-instruments *p*))))
         (dolist (a rs ok)
           (when (> (+ (second a) (fourth a)) 340) (setq ok nil))
           (dolist (b rs)
             (when (and (not (eq a b)) (< (first a) (+ (first b) (third b))) (< (first b) (+ (first a) (third a)))
                        (< (second a) (+ (second b) (fourth b))) (< (second b) (+ (second a) (fourth a))))
               (setq ok nil)))))
       t)
(check (mapcar #'fifth (panel-buttons *p*)) '(:step :run))
;; a slider dragged to the right end puts the largest value, and the rules run
(let* ((i (find-if (lambda (i) (and (eq (instrument-kind i) :slider) (eq (instrument-slot i) 'reading))) (panel-instruments *p*)))
       (r (instrument-rect i)))
  (panel-slide *p* i (+ (first r) (third r)))
  (check (get-value 'pt.1 'reading) 20.0)
  (check (get-value 'relief.1 'position) 'open)
  (panel-slide *p* i (first r))
  (check (get-value 'pt.1 'reading) 0.0)
  (check (get-value 'relief.1 'position) 'closed)
  (panel-slide *p* i (+ (first r) 6 4 (round (* 0.5 (- (third r) 12 8)))))
  (check (get-value 'pt.1 'reading) 10.0))
(check (panel-instrument-at *p* 1 1) nil)
;; the plant runs: the pump fills the tank until the rules stop it, then it drains
(put-value 'tank.a 'level 4000)
(kee-plant-step)
(check (get-value 'tank.a 'level) 4150)                ; 300 in, 150 out
(dotimes (i 3) (kee-plant-step))
(check (get-value 'tank.a 'alarm) 'high)
(check (get-value 'pump.1 'status) 'off)
(let ((l (get-value 'tank.a 'level)))
  (kee-plant-step)
  (check (get-value 'tank.a 'level) (- l 150)))
(dotimes (i 40) (kee-plant-step))
(check (get-value 'pump.1 'status) 'ok)                 ; nearly empty: started again
(check (first (why 'pump.1 'status)) "The STATUS of PUMP.1 is OK: rule START-FILLING concluded it, because at the time")
(check (get-value 'tank.b 'level) 1000)                 ; PUMP.2 has a fault, and TANK.B no outflow
(kee-example)

(report "kee")
