;;; am.lisp — tests for AM (world/am.lisp): bags, the agenda, the
;;; heuristics, the run from bags to primes, and the concepts as KEE units.

(check (product-loaded-p (find-product :am)) nil)
(load-product :am)
(check (product-loaded-p (find-product :am)) t)
(check (product-loaded-p (find-product :kee)) t)        ; AM keeps its concepts in KEE

;;; bags
(check (bag-equal '(a b a) '(b a a)) t)
(check (bag-equal '(a b) '(a b b)) nil)
(check (bag-difference '(a b a c) '(a c)) '(b a))
(check (number-bag 3) '(t t t))

;;; AM's random numbers repeat
(let ((a (progn (setq *am-seed* 7) (list (am-random 100) (am-random 100))))
      (b (progn (setq *am-seed* 7) (list (am-random 100) (am-random 100)))))
  (check (equal a b) t))

;;; the start
(am-restart)
(check (mapcar #'am-name *am-concepts*) '(bags equal bag-union bag-difference bag-insert))
(check *am-task-count* 0)
(check (length *am-agenda*) 5)
(check (am-name (third (first *am-agenda*))) 'equal)      ; the best task first
(check (am-task-string (first *am-agenda*)) "600 fill in examples of EQUAL")
(check (am-concept 'primes nil) nil)
(check (handler-case (am-concept 'primes) (error () :error)) :error)

;;; the agenda: a task proposed again keeps the higher worth and both reasons
(let ((c (am-concept 'bag-union)))
  (am-propose 900 :examples c "a second reason")
  (check (first (first *am-agenda*)) 900)
  (check (fourth (first *am-agenda*)) '("a concept given at the start has no examples yet" "a second reason"))
  (check (length *am-agenda*) 5))
(am-restart)

;;; the first steps: EQUAL is rarely true, and is weakened
(check (second (am-step)) :examples)
(check (< (am-rate (am-concept 'equal)) 0.1) t)
(check (and (find :generalize *am-agenda* :key #'second) t) t)
(check (am-task-string (first *am-agenda*)) "700 generalise of EQUAL")
(am-step)
(check (am-kind (am-concept 'equal-length)) :predicate)
(check (funcall (am-algorithm (am-concept 'equal-length)) '(a b) '(c t)) t)

;;; a done task is not proposed again
(let ((n (length *am-agenda*)))
  (am-propose 999 :generalize (am-concept 'equal) "again")
  (check (length *am-agenda*) n))

;;; the run: numbers, the arithmetic, divisors, primes, the conjectures
(am-restart)
(am-run 20)
(check *am-task-count* 20)
(check (and (member 'numbers (mapcar #'am-name *am-concepts*))
            (member 'add (mapcar #'am-name *am-concepts*))
            (member 'times (mapcar #'am-name *am-concepts*))
            (member 'divisors-of (mapcar #'am-name *am-concepts*))
            (member 'primes (mapcar #'am-name *am-concepts*))
            t)
       t)
(check (am-parent (am-concept 'numbers)) 'bags)
(check (am-origin (am-concept 'numbers)) "the simplest member of each class of EQUAL-LENGTH")
(check (funcall (am-algorithm (am-concept 'add)) 3 4) 7)
(check (funcall (am-algorithm (am-concept 'times)) 6 7) 42)
(check (funcall (am-algorithm (am-concept 'times)) 13 17) 221)      ; beyond twelve
(check (handler-case (funcall (am-algorithm (am-concept 'times)) 1000 1000) (error () :error)) :error)
(check (funcall (am-algorithm (am-concept 'power)) 2 10) 1024)
(check (funcall (am-algorithm (am-concept 'divisors-of)) 12) '(1 2 3 4 6 12))
(check (funcall (am-algorithm (am-concept 'divisors-of)) 13) '(1 13))
(check (mapcar #'am-name (am-from (am-concept 'times))) '(add))
(check (am-parent (am-concept 'primes)) 'numbers)
(check (remove-if-not (am-definition (am-concept 'primes)) (am-range-list 1 30)) '(2 3 5 7 11 13 17 19 23 29))
(check (remove-if-not (am-definition (am-concept 'squares-of-primes)) (am-range-list 1 30)) '(4 9 25))
(check (every (am-definition (am-concept 'primes)) (am-examples (am-concept 'primes))) t)
(check (length *am-conjectures*) 2)
(check (and (search "Goldbach" (first *am-conjectures*)) t) t)
(check (and (search "TIMES" (second *am-conjectures*)) t) t)
(check (> (am-worth (am-concept 'primes)) (am-worth (am-concept 'divisors-of))) t)

;;; a run is the same each time
(let ((names (mapcar #'am-name *am-concepts*)) (log (copy-list *am-log*)))
  (am-restart)
  (am-run 20)
  (check (equal names (mapcar #'am-name *am-concepts*)) t)
  (check (equal log *am-log*) t))

;;; the conjectures, by hand
(check (sort (am-sums-of-two '(2 3 5) 10) #'<) '(4 5 6 7 8 10))
(check (sort (am-made-by #'* '(2 3) 12) #'<) '(2 3 4 6 8 9 12))

;;; the concepts in KEE
(let ((*kb* (am-kb)))
  (check (kb-name *kb*) 'am)
  (check (and (find-unit 'primes) t) t)
  (check (subclass-p 'primes 'numbers) t)
  (check (subclass-p 'numbers 'bags) t)
  (check (member-of-class-p 'times 'operations) t)
  (check (member-of-class-p 'equal-length 'predicates) t)
  (check (get-value 'primes 'origin) "the numbers whose DIVISORS-OF has 2 elements")
  (check (get-value 'times 'worth) (am-worth (am-concept 'times)))
  (check (get-values 'divisors-of 'examples)
         (mapcar #'am-example-string (subseq (am-examples (am-concept 'divisors-of)) 0 6))))

;;; Restart empties the knowledge base too
(am-restart)
(check (find-unit 'primes (am-kb) nil) nil)
(check (length (kb-units (am-kb))) 8)          ; ANYTHING, OPERATIONS, PREDICATES and five concepts

;;; the window
(am)
(let ((w (find-am-window)))
  (check (and w (eq w *selected-window*) t) t)
  (am-draw w)
  (check (and (find :step (am-hits w) :key (lambda (h) (nthcdr 4 h))) t) t)
  (let ((h (find :step (am-hits w) :key (lambda (h) (nthcdr 4 h)))))
    (am-click w (+ (first h) 2) (+ (second h) 2)))
  (check *am-task-count* 1)
  (am-draw w)
  (let ((h (find-if (lambda (h) (and (consp (nthcdr 4 h)) (eq (second (nthcdr 4 h)) 'bags))) (am-hits w))))
    (check (and h t) t)
    (check (mouse-documentation w (+ (first h) 2) (+ (second h) 2)) "Mouse-L: show BAGS in the KEE browser."))
  (let ((h (find :run (am-hits w) :key (lambda (h) (nthcdr 4 h)))))
    (am-click w (+ (first h) 2) (+ (second h) 2))
    (check (am-running w) t)
    (am-click w (+ (first h) 2) (+ (second h) 2))
    (check (am-running w) nil))
  (let ((h (find :restart (am-hits w) :key (lambda (h) (nthcdr 4 h)))))
    (am-click w (+ (first h) 2) (+ (second h) 2))
    (check *am-task-count* 0))
  (kill-window w))
(check (find-am-window) nil)

(report "am")
