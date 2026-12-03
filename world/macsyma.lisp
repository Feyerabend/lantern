;;; -*- Mode: Lisp -*-
;;; macsyma.lisp — Macsyma: symbolic mathematics, with the results in 2D.
;;;
;;; After Macsyma, the algebra system of Project MAC at MIT (from 1968),
;;; which Symbolics sold from 1982 for its Lisp Machines; the forerunner of
;;; Maple and Mathematica. This is a small reconstruction, not the original:
;;; it follows Martin and Fateman, "The MACSYMA System" (1971), for the
;;; language and the way results are shown, and Moses, "Symbolic
;;; Integration" (MIT, 1967), for integration: its first stage, which
;;; integrates most of what a calculus course asks, by a table, linearity
;;; and "derivative divides" substitution, and then integration by parts.
;;;
;;; (macsyma) opens a Macsyma window. Lines are typed in Macsyma's own
;;; language and numbered as Macsyma numbered them:
;;;
;;;   (c1) diff(x^2*sin(x), x);
;;;   (d1)                    x^2 cos(x) + 2 x sin(x)
;;;   (c2) integrate(%, x);
;;;
;;; % is the last result, and d1, c1 the lines by number. a : expr gives a
;;; variable a value; f(x) := expr defines a function. The functions:
;;;
;;;   diff(e, x [, n])            the derivative, or the n-th
;;;   integrate(e, x [, a, b])    the integral, or the definite integral
;;;   expand(e)                   multiply out products and powers of sums
;;;   subst(new, old, e)          put NEW for OLD in E
;;;   taylor(e, x, a, n)          the Taylor polynomial of degree n at x = a
;;;   solve(eq, x)                the roots of an equation of degree 1 or 2
;;;   float(e)                    the value as a float
;;;   ratsimp(e)                  one fraction, common factors cancelled
;;;   factor(e)                   integers into primes, polynomials in one
;;;                               variable into factors over the rationals
;;;   limit(e, x, a [, plus|minus])  the limit; a may be inf or minf
;;;   plot2d(e, [x, a, b])        a graph of e, drawn as the result
;;;
;;; and sin cos tan log exp sqrt atan asin acos sinh cosh tanh abs, n!,
;;; with the constants %pi, %e and %i. An integral or a limit it cannot do
;;; is left as one, as Macsyma left it. Page Up and Page Down (m-V, c-V)
;;; scroll back through the lines.
;;;
;;; Results are drawn as 2D formulas (boxes.lisp), and every part of a
;;; formula is a presentation: Mouse-L on a part puts it into the line being
;;; typed, Mouse-R offers to differentiate, integrate, expand it and so on.
;;;
;;; From Lisp, without the window: (macsyma-eval "diff(sin(x)^2, x)")
;;; gives the result as an expression, and MACSYMA-STRING prints one.

;;; ---- expressions -----------------------------------------------------------------
;;;
;;; An expression is a number (an integer, a ratio or a float), a variable
;;; (a symbol in the package MACSYMA-USER, so that "t" and "nil" are
;;; variables like any other), or a list: (+ a b ...), (* a b ...),
;;; (expt base power), (sin u) and the other functions, and the forms that
;;; are shown but not worked out: (%integrate e x [a b]), (%derivative e x n),
;;; (mequal a b), (mlist a ...), (factorial n), (mdefine (f x) body).
;;; Subtraction is a sum with a factor -1, division a power -1, a square
;;; root a power 1/2 and exp(u) is %e^u, as in Macsyma.
;;;
;;; Expressions are kept simplified: sums and products are flat, have their
;;; numbers gathered and their like terms and like factors collected, and
;;; are sorted, so that equal expressions are EQUAL.

(defvar *macsyma-package*
  (or (find-package "MACSYMA-USER") (make-package "MACSYMA-USER" :use nil)))

(defun mvar (name) (intern name *macsyma-package*))
(defun mvar-p (x) (and (symbolp x) x (eq (symbol-package x) *macsyma-package*)))

(defvar *m%pi* (mvar "%pi"))
(defvar *m%e* (mvar "%e"))
(defvar *m%i* (mvar "%i"))

(defun m+p (e) (and (consp e) (eq (car e) '+)))
(defun m*p (e) (and (consp e) (eq (car e) '*)))
(defun mexptp (e) (and (consp e) (eq (car e) 'expt)))
(defun mzerop (x) (and (numberp x) (zerop x)))
(defun mone-p (x) (and (numberp x) (= x 1)))

;; the functions of one argument the simplifier knows
(defconstant macsyma-functions
  '(sin cos tan log atan asin acos sinh cosh tanh abs))

;;; ---- the order of expressions --------------------------------------------------
;;;
;;; Any fixed order would do for the canonical form: numbers, then variables
;;; by name, then compound expressions by operator and then by arguments.

(defun mexpr< (a b)
  (cond ((numberp a) (if (numberp b) (< a b) t))
        ((numberp b) nil)
        ((symbolp a) (if (symbolp b) (and (string< (symbol-name a) (symbol-name b)) t) t))
        ((symbolp b) nil)
        ((not (eq (car a) (car b))) (and (string< (symbol-name (car a)) (symbol-name (car b))) t))
        (t (mlist< (cdr a) (cdr b)))))

(defun mlist< (a b)
  (cond ((null a) (not (null b)))
        ((null b) nil)
        ((equal (car a) (car b)) (mlist< (cdr a) (cdr b)))
        (t (mexpr< (car a) (car b)))))

;;; ---- the simplifier ------------------------------------------------------------

(defun msimp (e)
  (if (atom e) e (msimp-op (car e) (mapcar #'msimp (cdr e)))))

;; build (OP . ARGS) from simplified ARGS, simplified
(defun msimp-op (op args)
  (unless (memq op '(mlist mequal %factored))
    (setq args (mapcar #'munwrap args)))         ; a factored result, multiplied out
  (case op
    (+ (apply #'m+ args))
    (* (apply #'m* args))
    (expt (mexpt (first args) (second args)))
    ((mlist mequal %integrate %derivative mdefine %factored %limit %plot) (cons op args))
    (factorial (mfactorial (first args)))
    (t (mfun op args))))

;; a term as (coefficient . the rest): 3*x*y => 3 and x*y
(defun mterm-split (x)
  (if (and (m*p x) (numberp (second x)))
      (values (second x) (if (cdddr x) (cons '* (cddr x)) (third x)))
      (values 1 x)))

(defun m+ (&rest args)
  (let ((num 0) (terms nil))                    ; terms: ((rest . coefficient) ...)
    (dolist (a args)
      (dolist (x (if (m+p a) (cdr a) (list a)))
        (if (numberp x)
            (setq num (+ num x))
            (multiple-value-bind (c b) (mterm-split x)
              (let ((cell (assoc b terms :test #'equal)))
                (if cell
                    (setf (cdr cell) (+ (cdr cell) c))
                    (push (cons b c) terms)))))))
    (let ((out nil))
      (dolist (tm terms)
        (unless (zerop (cdr tm)) (push (m* (cdr tm) (car tm)) out)))
      (setq out (sort out #'mexpr<))
      (cond ((null out) num)
            (t (unless (zerop num) (push num out))
               (if (cdr out) (cons '+ out) (car out)))))))

(defun mbase-split (x)
  (if (mexptp x) (values (second x) (third x)) (values x 1)))

(defun m* (&rest args)
  (let ((num 1) (factors nil) (again nil))      ; factors: ((base . exponent) ...)
    (dolist (a args)
      (dolist (x (if (m*p a) (cdr a) (list a)))
        (if (numberp x)
            (setq num (* num x))
            (multiple-value-bind (b ex) (mbase-split x)
              (let ((cell (assoc b factors :test #'equal)))
                (if cell
                    (setf (cdr cell) (m+ (cdr cell) ex))
                    (push (cons b ex) factors)))))))
    (if (zerop num)
        num
        (let ((out nil))
          (dolist (f factors)
            (let ((p (mexpt (car f) (cdr f))))
              (cond ((numberp p) (setq num (* num p)))
                    ((m*p p) (setq again t) (push p out))  ; a power of a product came apart
                    (t (push p out)))))
          (cond (again (apply #'m* num out))
                (t (setq out (sort out #'mexpr<))
                   (cond ((null out) num)
                         (t (unless (= num 1) (push num out))
                            (if (cdr out) (cons '* out) (car out))))))))))

(defun mneg (x) (m* -1 x))
(defun m- (a b) (m+ a (mneg b)))
(defun m/ (a b) (m* a (mexpt b -1)))

;; the integer R with R^Q = N, or NIL
(defun integer-root (n q)
  (cond ((< n 0) nil)
        ((< n 2) n)
        ((= q 2) (let ((r (isqrt n))) (if (= (* r r) n) r nil)))
        (t (let ((r (round (expt (float n) (/ 1.0 q)))))
             (dolist (c (list r (1- r) (1+ r)))
               (when (and (>= c 0) (= (expt c q) n)) (return c)))))))

(defun rational-root (x q)
  (let ((a (integer-root (numerator x) q)) (b (integer-root (denominator x) q)))
    (and a b (/ a b))))

;; N = OUT^Q * IN, with OUT as large as small factors make it: => OUT and IN
(defun root-split (n q)
  (let ((out 1) (k 2))
    (while (and (<= (expt k q) n) (<= k 1000))
      (let ((kq (expt k q)))
        (while (zerop (mod n kq)) (setq n (/ n kq) out (* out k))))
      (setq k (1+ k)))
    (values out n)))

;; a number to a number
(defun mnum-expt (b e)
  (cond ((integerp e)
         (if (and (zerop b) (< e 0)) (error "Division by 0") (expt b e)))
        ((or (floatp b) (floatp e))
         (if (< b 0) (list 'expt b e) (expt (float b) (float e))))
        ;; a rational power of a rational number
        ((< b 0)
         (if (= (denominator e) 2)                 ; sqrt(-4) = 2 %i
             (m* (mexpt *m%i* (* 2 e)) (mexpt (- b) e))
             (list 'expt b e)))
        ((zerop b) 0)
        (t (let ((r (rational-root b (denominator e))))
             (multiple-value-bind (out in) (if (integerp b) (root-split b (denominator e)) (values 1 b))
               (when (and (not r) (> out 1) (<= (abs e) 1))   ; sqrt(8) = 2 sqrt(2)
                 (return-from mnum-expt (m* (expt out (numerator e)) (list 'expt in e)))))
             (cond (r (expt r (numerator e)))
                   ((> (abs e) 1)                  ; 2^(3/2) = 2 sqrt(2)
                    (let ((whole (truncate e)))
                      (m* (expt b whole) (list 'expt b (- e whole)))))
                   (t (list 'expt b e)))))))

(defun mexpt (b e)
  (cond ((mzerop e) (if (floatp e) 1.0 1))
        ((mone-p e) b)
        ((and (numberp b) (numberp e)) (mnum-expt b e))
        ((mone-p b) 1)
        ((mzerop b) 0)
        ((and (eq b *m%i*) (integerp e))            ; %i^2 = -1
         (case (mod e 4) (0 1) (1 *m%i*) (2 -1) (3 (mneg *m%i*))))
        ((and (mexptp b) (integerp e)) (mexpt (second b) (m* (third b) e)))
        ((and (mexptp b) (numberp (third b)) (numberp e)
              (integerp (* (third b) e)) (oddp (denominator (third b))))
         (mexpt (second b) (* (third b) e)))
        ((and (m*p b) (integerp e)) (apply #'m* (mapcar (lambda (f) (mexpt f e)) (cdr b))))
        ((and (eq b *m%e*) (consp e) (eq (car e) 'log)) (second e))   ; %e^log(u) = u
        (t (list 'expt b e))))

;; the term is negative: its coefficient is
(defun mnegative-p (x)
  (cond ((numberp x) (< x 0))
        ((m*p x) (and (numberp (second x)) (< (second x) 0)))
        (t nil)))

;; a multiple of %pi, as the number: 2*%pi => 2
(defun mpi-multiple (x)
  (cond ((eq x *m%pi*) 1)
        ((mzerop x) 0)
        ((and (m*p x) (numberp (second x)) (eq (third x) *m%pi*) (null (cdddr x))) (second x))
        (t nil)))

(defun mfloat-function (op x)
  (case op
    (sin (sin x)) (cos (cos x)) (tan (tan x)) (atan (atan x))
    (log (if (> x 0) (log x) nil))
    (asin (if (<= (abs x) 1) (asin x) nil))
    (acos (if (<= (abs x) 1) (acos x) nil))
    (sinh (/ (- (exp x) (exp (- x))) 2)) (cosh (/ (+ (exp x) (exp (- x))) 2))
    (tanh (let ((a (exp x)) (b (exp (- x)))) (/ (- a b) (+ a b))))
    (abs (abs x))
    (t nil)))

(defun mfun (op args)
  (let ((u (first args)))
    (or (and (null (cdr args)) (memq op macsyma-functions)
             (or (and (floatp u) (mfloat-function op u))
                 (case op
                   (sin (let ((k (mpi-multiple u)))
                          (cond ((and k (integerp k)) 0)
                                ((and k (integerp (* 2 k))) (if (= (mod (* 2 k) 4) 1) 1 -1))
                                ((mnegative-p u) (mneg (mfun 'sin (list (mneg u))))))))
                   (cos (let ((k (mpi-multiple u)))
                          (cond ((and k (integerp k)) (if (evenp k) 1 -1))
                                ((and k (integerp (* 2 k))) 0)
                                ((mnegative-p u) (mfun 'cos (list (mneg u)))))))
                   (tan (let ((k (mpi-multiple u)))
                          (cond ((and k (integerp k)) 0)
                                ((mnegative-p u) (mneg (mfun 'tan (list (mneg u))))))))
                   ((sinh tanh atan asin)
                    (cond ((mzerop u) 0)
                          ((and (mone-p u) (eq op 'atan)) (m* 1/4 *m%pi*))
                          ((and (mone-p u) (eq op 'asin)) (m* 1/2 *m%pi*))
                          ((mnegative-p u) (mneg (mfun op (list (mneg u)))))))
                   (cosh (cond ((mzerop u) 1) ((mnegative-p u) (mfun 'cosh (list (mneg u))))))
                   (acos (cond ((mzerop u) (m* 1/2 *m%pi*)) ((mone-p u) 0)))
                   (log (cond ((mzerop u) (error "Macsyma: log(0) is undefined"))
                              ((mone-p u) 0)
                              ((eq u *m%e*) 1)
                              ((and (mexptp u) (eq (second u) *m%e*)) (third u))))
                   (abs (cond ((numberp u) (abs u))
                              ((mnegative-p u) (mfun 'abs (list (mneg u)))))))))
        (cons op args))))

(defun mfactorial (n)
  (if (and (integerp n) (>= n 0))
      (let ((r 1)) (dotimes (i n) (setq r (* r (1+ i)))) r)
      (list 'factorial n)))

(defun mlog (u) (mfun 'log (list u)))

;;; ---- expanding ----------------------------------------------------------------------

(defun mterms (e) (if (m+p e) (cdr e) (list e)))

(defun mexpand-times (a b)
  (let ((r nil))
    (dolist (x (mterms a))
      (dolist (y (mterms b))
        (push (m* x y) r)))
    (apply #'m+ r)))

(defun mexpand (e)
  (if (atom e)
      e
      (let ((args (mapcar #'mexpand (cdr e))))
        (case (car e)
          (* (reduce #'mexpand-times args))
          (expt (let ((b (first args)) (n (second args)))
                  (if (and (m+p b) (integerp n) (> n 1) (< n 40))
                      (let ((r 1)) (dotimes (i n) (setq r (mexpand-times r b))) r)
                      (mexpt b n))))
          (t (msimp-op (car e) args))))))

;;; ---- substitution -----------------------------------------------------------------

(defun mfreeof (x e)
  (cond ((equal e x) nil)
        ((atom e) t)
        (t (every (lambda (a) (mfreeof x a)) (cdr e)))))

;; E with NEW put for every OLD, simplified again
(defun msubst (new old e)
  (cond ((equal e old) new)
        ((atom e) e)
        (t (msimp-op (car e) (mapcar (lambda (a) (msubst new old a)) (cdr e))))))

;; numbers as floats, %pi and %e as their values
(defun mfloat (e)
  (cond ((eq e *m%pi*) 3.141592653589793)
        ((eq e *m%e*) 2.718281828459045)
        ((numberp e) (float e))
        ((atom e) e)
        (t (msimp-op (car e) (mapcar #'mfloat (cdr e))))))

;;; ---- differentiation -------------------------------------------------------------

;; d/du of each function, as a function of its argument U
(defun mderivative-of (op u)
  (case op
    (sin (mfun 'cos (list u)))
    (cos (mneg (mfun 'sin (list u))))
    (tan (mexpt (mfun 'cos (list u)) -2))
    (log (mexpt u -1))
    (atan (mexpt (m+ 1 (mexpt u 2)) -1))
    (asin (mexpt (m- 1 (mexpt u 2)) -1/2))
    (acos (mneg (mexpt (m- 1 (mexpt u 2)) -1/2)))
    (sinh (mfun 'cosh (list u)))
    (cosh (mfun 'sinh (list u)))
    (tanh (mexpt (mfun 'cosh (list u)) -2))
    (abs (m* u (mexpt (mfun 'abs (list u)) -1)))
    (t nil)))

(defun mdiff (e x)
  (cond ((numberp e) 0)
        ((symbolp e) (if (eq e x) 1 0))
        ((mfreeof x e) 0)
        (t (case (car e)
             (+ (apply #'m+ (mapcar (lambda (a) (mdiff a x)) (cdr e))))
             (* (let ((sum nil) (factors (cdr e)))      ; the product rule
                  (dotimes (i (length factors))
                    (let ((d (mdiff (nth i factors) x)))
                      (unless (mzerop d)
                        (push (apply #'m* d (append (subseq factors 0 i) (nthcdr (1+ i) factors))) sum))))
                  (apply #'m+ sum)))
             (expt (let* ((b (second e)) (n (third e)) (db (mdiff b x)) (dn (mdiff n x)))
                     (cond ((mzerop dn) (m* n (mexpt b (m+ n -1)) db))
                           ((mzerop db) (m* e (mlog b) dn))
                           (t (m* e (m+ (m* dn (mlog b)) (m* n db (mexpt b -1))))))))
             (mequal (list 'mequal (mdiff (second e) x) (mdiff (third e) x)))
             (mlist (cons 'mlist (mapcar (lambda (a) (mdiff a x)) (cdr e))))
             (%integrate (if (and (eq (third e) x) (null (cdddr e))) (second e) (list '%derivative e x 1)))
             (t (let ((d (and (null (cddr e)) (mderivative-of (car e) (second e)))))
                  (if d
                      (m* d (mdiff (second e) x))
                      (list '%derivative e x 1))))))))

(defun mdiff-n (e x n)
  (dotimes (i n) (setq e (mdiff e x)))
  e)

;;; ---- integration ----------------------------------------------------------------
;;;
;;; Moses' first stage, roughly: a sum term by term, constant factors out,
;;; a table of standard forms of a linear argument a*x+b, and "derivative
;;; divides": if e = f(u(x)) u'(x) c, integrate f and put u back. Then
;;; expanding products of sums, and integration by parts, a step deeper
;;; each time. MINTEGRATE returns NIL for what it cannot do.

(defvar *mintegrate-depth* 0)
(defconstant mintegrate-limit 8)

;; u = a*x + b, with a /= 0 free of x: => a and b
(defun mlinear (u x)
  (let ((a (mdiff u x)))
    (when (and (not (mzerop a)) (mfreeof x a))
      (let ((b (msubst 0 x u)))
        (when (equal (m+ (m* a x) b) u) (values a b))))))

;; c + a*x^2, with a and c numbers: => a and c
(defun mquadratic-sum (u x)
  (when (m+p u)
    (let ((a 0) (c 0) (ok t))
      (dolist (tm (cdr u))
        (multiple-value-bind (k rest) (mterm-split tm)
          (cond ((numberp tm) (setq c (+ c tm)))
                ((equal rest (list 'expt x 2)) (setq a (+ a k)))
                (t (setq ok nil)))))
      (when (and ok (not (zerop a)) (not (zerop c))) (values a c)))))

;; the table: E is one factor depending on X
(defun mintegrate-table (e x)
  (cond ((eq e x) (m* 1/2 (mexpt x 2)))
        ((mexptp e)
         (let ((b (second e)) (n (third e)))
           (cond ((mfreeof x n)                     ; u^n
                  (multiple-value-bind (a c) (mlinear b x)
                    (cond ((and a (eql n -1)) (m/ (mlog b) a))
                          (a (m/ (mexpt b (m+ n 1)) (m* a (m+ n 1))))
                          ;; 1/(c + a x^2) and 1/sqrt(c - a x^2)
                          (t (multiple-value-bind (qa qc) (mquadratic-sum b x)
                               (cond ((and qa (eql n -1) (> qa 0) (> qc 0))
                                      (m/ (mfun 'atan (list (m* (mexpt (/ qa qc) 1/2) x)))
                                          (mexpt (* qa qc) 1/2)))
                                     ((and qa (eql n -1/2) (< qa 0) (> qc 0))
                                      (m/ (mfun 'asin (list (m* (mexpt (/ (- qa) qc) 1/2) x)))
                                          (mexpt (- qa) 1/2)))
                                     ;; 1/cos(u)^2 = d/du tan(u), and sin(u)^2, cos(u)^2
                                     ((and (consp b) (memq (car b) '(cos sin)) (member n '(-2 2)))
                                      (multiple-value-bind (la lc) (mlinear (second b) x)
                                        (declare (ignore lc))
                                        (when la
                                          (let ((u (second b)))
                                            (cond ((and (eq (car b) 'cos) (eql n -2))
                                                   (m/ (mfun 'tan (list u)) la))
                                                  ((eql n 2)
                                                   (m/ (m+ (m* 1/2 u)
                                                           (m* (if (eq (car b) 'sin) -1/4 1/4)
                                                               (mfun 'sin (list (m* 2 u)))))
                                                       la)))))))))))))
                 ((mfreeof x b)                     ; b^u, u linear
                  (multiple-value-bind (a c) (mlinear n x)
                    (declare (ignore c))
                    (when a (m/ e (m* a (mlog b)))))))))
        ((and (consp e) (null (cddr e)) (memq (car e) macsyma-functions))
         (let ((u (second e)))
           (multiple-value-bind (a c) (mlinear u x)
             (declare (ignore c))
             (when a
               (let ((f (case (car e)
                          (sin (mneg (mfun 'cos (list u))))
                          (cos (mfun 'sin (list u)))
                          (tan (mneg (mlog (mfun 'cos (list u)))))
                          (log (m- (m* u (mlog u)) u))
                          (sinh (mfun 'cosh (list u)))
                          (cosh (mfun 'sinh (list u)))
                          (tanh (mlog (mfun 'cosh (list u))))
                          (atan (m- (m* u (mfun 'atan (list u))) (m* 1/2 (mlog (m+ 1 (mexpt u 2))))))
                          (asin (m+ (m* u (mfun 'asin (list u))) (mexpt (m- 1 (mexpt u 2)) 1/2)))
                          (t nil))))
                 (when f (m/ f a)))))))
        (t nil)))

;; the parts of E that might be the u of a substitution, larger first
(defun msubstitution-candidates (e x)
  (let ((r nil))
    (labels ((walk (e)
               (when (and (consp e) (not (mfreeof x e)))
                 (unless (memq (car e) '(+ *)) (push e r))
                 (when (m+p e) (push e r))
                 (dolist (a (cdr e)) (walk a)))))
      (dolist (f (if (m*p e) (cdr e) (list e)))
        (walk f)))
    (remove-duplicates (remove x r) :test #'equal)))

(defvar *msubst-variable* (mvar "%u"))

(defun mintegrate-substitution (e x)
  (dolist (u (msubstitution-candidates e x))
    (let ((du (mdiff u x)))
      (unless (mzerop du)
        (let* ((q (handler-case (m/ e du) (error () nil)))
               (y *msubst-variable*)
               (qy (and q (msubst y u q))))
          (when (and qy (mfreeof x qy) (not (mfreeof y qy)))
            (let ((r (mintegrate qy y)))
              (when r (return (msubst u y r))))))))))

(defun mpolynomial-p (e x)
  (cond ((mfreeof x e) t)
        ((eq e x) t)
        ((m+p e) (every (lambda (a) (mpolynomial-p a x)) (cdr e)))
        ((m*p e) (every (lambda (a) (mpolynomial-p a x)) (cdr e)))
        ((mexptp e) (and (integerp (third e)) (> (third e) 0) (mpolynomial-p (second e) x)))
        (t nil)))

;; integration by parts: the polynomial factors are u, the rest dv; or for
;; log, atan and asin, which are easier to differentiate, the other way
(defun mintegrate-parts (e x)
  (let ((poly nil) (other nil))
    (dolist (f (if (m*p e) (cdr e) (list e)))
      (if (mpolynomial-p f x) (push f poly) (push f other)))
    (when (and other (null (cdr other)))
      (let ((g (car other)) (p (apply #'m* poly)))
        (if (and (consp g) (memq (car g) '(log atan asin acos)))
            (let ((v (mintegrate p x)))
              (when v
                (let ((rest (mintegrate (m* v (mdiff g x)) x)))
                  (when rest (m- (m* g v) rest)))))
            (when poly
              (let ((v (mintegrate g x)))
                (when v
                  (let ((rest (mintegrate (m* v (mdiff p x)) x)))
                    (when rest (mexpand (m- (m* p v) rest))))))))))))

(defun mintegrate (e x)
  (if (>= *mintegrate-depth* mintegrate-limit)
      nil
      (let ((*mintegrate-depth* (1+ *mintegrate-depth*)))
        (cond ((mfreeof x e) (m* e x))
              ((m+p e)
               (let ((parts (mapcar (lambda (a) (mintegrate a x)) (cdr e))))
                 (and (every #'identity parts) (msmaller (apply #'m+ parts)))))
              ((and (m*p e) (some (lambda (f) (mfreeof x f)) (cdr e)))
               (let ((c nil) (rest nil))
                 (dolist (f (cdr e)) (if (mfreeof x f) (push f c) (push f rest)))
                 (let ((r (mintegrate (apply #'m* rest) x)))
                   (and r (m* (apply #'m* c) r)))))
              (t (or (mintegrate-table e x)
                     (mintegrate-substitution e x)
                     (let ((ex (mexpand e)))
                       (and (not (equal ex e)) (m+p ex) (mintegrate ex x)))
                     (mintegrate-parts e x)))))))

;; the size of an expression, in parts
(defun msize (e) (if (atom e) 1 (reduce #'+ (mapcar #'msize (cdr e)) :initial-value 1)))

;; E, or E expanded if that is smaller: the terms of a sum integrated one by
;; one often cancel, x^2 sin(x) + 2 x cos(x) - 2 sin(x) + 2 (sin(x) - x cos(x))
(defun msmaller (e)
  (let ((ex (mexpand e)))
    (if (< (msize ex) (msize e)) ex e)))

;; the integral, or the integral left undone: a sum's terms one by one
(defun mintegrate-top (e x)
  (let ((r (mintegrate e x)))
    (cond (r r)
          ((m+p e) (msmaller (apply #'m+ (mapcar (lambda (a) (mintegrate-top a x)) (cdr e)))))
          (t (list '%integrate e x)))))

(defun mdefinite-integral (e x a b)
  (let ((f (mintegrate e x)))
    (if f
        (m- (msubst b x f) (msubst a x f))
        (list '%integrate e x a b))))

;;; ---- Taylor polynomials and solving -------------------------------------------

(defun mtaylor (e x a n)
  (let ((sum 0) (d e) (k! 1))
    (dotimes (k (1+ n))
      (when (> k 0) (setq d (mdiff d x) k! (* k! k)))
      (setq sum (m+ sum (m* (m/ (msubst a x d) k!) (mexpt (m- x a) k)))))
    (mexpand sum)))

;; the coefficients of a polynomial in X, lowest first, or NIL
(defun mcoefficients (e x)
  (let ((cs (list 0 0 0)))
    (dolist (tm (mterms (mexpand e)) cs)
      (let ((k 0) (c nil))
        (dolist (f (if (m*p tm) (cdr tm) (list tm)))
          (cond ((eq f x) (setq k (+ k 1)))
                ((and (mexptp f) (eq (second f) x) (integerp (third f)) (> (third f) 0)) (setq k (+ k (third f))))
                ((mfreeof x f) (push f c))
                (t (return-from mcoefficients nil))))
        (when (> k 2) (return-from mcoefficients nil))
        (setf (nth k cs) (m+ (nth k cs) (apply #'m* c)))))))

(defun msolve (eq x)
  (let* ((e (if (and (consp eq) (eq (car eq) 'mequal)) (m- (second eq) (third eq)) eq))
         (cs (mcoefficients e x)))
    (unless cs (error "solve: only equations of degree 1 or 2 in" (macsyma-string x)))
    (let ((c0 (first cs)) (c1 (second cs)) (c2 (third cs)))
      (cond ((not (mzerop c2))
             (let ((d (mexpt (m- (mexpt c1 2) (m* 4 c2 c0)) 1/2)))
               (if (mzerop d)
                   (list 'mlist (list 'mequal x (m/ (mneg c1) (m* 2 c2))))
                   (list 'mlist
                         (list 'mequal x (mexpand (m/ (m- (mneg c1) d) (m* 2 c2))))
                         (list 'mequal x (mexpand (m/ (m+ (mneg c1) d) (m* 2 c2))))))))
            ((not (mzerop c1)) (list 'mlist (list 'mequal x (m/ (mneg c0) c1))))
            ((mzerop c0) (list 'mlist))                    ; every x
            (t (list 'mlist))))))

;;; ---- polynomials in one variable ---------------------------------------------------
;;;
;;; For ratsimp, factor and limit: a polynomial in X with rational
;;; coefficients as the list of its coefficients, highest power first:
;;; x^2 - 1 is (1 0 -1).

(defun pnorm (p) (let ((p p)) (while (and p (zerop (car p))) (setq p (cdr p))) p))
(defun pdeg (p) (1- (length (pnorm p))))

(defun padd (a b)
  (let ((a (reverse a)) (b (reverse b)) (r nil))
    (while (or a b)
      (push (+ (if a (car a) 0) (if b (car b) 0)) r)
      (setq a (cdr a) b (cdr b)))
    (pnorm r)))

(defun pscale (p c) (pnorm (mapcar (lambda (x) (* x c)) p)))

(defun pmul (a b)
  (if (or (null a) (null b))
      nil
      (let ((r (make-list (+ (length a) (length b) -1) :initial-element 0)) (i 0))
        (dolist (x a)
          (let ((j 0))
            (dolist (y b) (setf (nth (+ i j) r) (+ (nth (+ i j) r) (* x y))) (setq j (1+ j))))
          (setq i (1+ i)))
        (pnorm r))))

;; => the quotient and the remainder
(defun pdivide (a b)
  (let ((a (copy-list (pnorm a))) (b (pnorm b)) (q nil))
    (when (null b) (error "Division by 0"))
    (while (>= (length a) (length b))
      (let ((c (/ (car a) (car b))) (r a))
        (push c q)
        (dolist (bc b) (setf (car r) (- (car r) (* c bc))) (setq r (cdr r)))
        (setq a (cdr a))))                       ; its first term is 0 now
    (values (pnorm (nreverse q)) (pnorm a))))

(defun pgcd (a b)
  (let ((a (pnorm a)) (b (pnorm b)))
    (while b (multiple-value-bind (q r) (pdivide a b) (setq a b b r)))
    (if a (pscale a (/ 1 (car a))) nil)))

(defun peval (p x) (let ((v 0)) (dolist (c p v) (setq v (+ (* v x) c)))))

(defun pderiv (p)
  (let ((n (pdeg p)) (r nil))
    (dolist (c (butlast (pnorm p)) (nreverse r))
      (push (* n c) r) (setq n (1- n)))))

;; E as a polynomial in X with rational coefficients, or NIL
(defun mpoly (e x)
  (let ((cs nil))                          ; ((power . coefficient) ...)
    (dolist (tm (mterms (mexpand e)))
      (multiple-value-bind (c rest) (if (numberp tm) (values tm 1) (mterm-split tm))
        (let ((k (cond ((eql rest 1) 0)
                       ((eq rest x) 1)
                       ((and (mexptp rest) (eq (second rest) x) (integerp (third rest)) (> (third rest) 0)) (third rest))
                       (t nil))))
          (unless (and k (rationalp c)) (return-from mpoly nil))
          (let ((cell (assoc k cs))) (if cell (setf (cdr cell) (+ (cdr cell) c)) (push (cons k c) cs))))))
    (let ((n (reduce #'max (mapcar #'car cs) :initial-value 0)) (r nil))
      (dotimes (i (1+ n)) (push (or (cdr (assoc i cs)) 0) r))
      (or (pnorm r) (list 0)))))

(defun pexpr (p x)
  (let ((n (pdeg p)) (terms nil))
    (dolist (c (pnorm p)) (push (m* c (mexpt x n)) terms) (setq n (1- n)))
    (apply #'m+ terms)))

;; the variables of E, not counting %pi, %e and %i
(defun mvariables (e)
  (let ((vars nil))
    (labels ((walk (e) (cond ((and (mvar-p e) (not (memq e (list *m%pi* *m%e* *m%i*)))) (pushnew e vars))
                             ((consp e) (mapc #'walk (cdr e))))))
      (walk e))
    vars))

;;; ---- ratsimp: one fraction, cancelled -----------------------------------------------

;; E as a numerator and a denominator
(defun mnumden (e)
  (cond ((rationalp e) (values (numerator e) (denominator e)))
        ((atom e) (values e 1))
        ((m+p e)
         (let ((n 0) (d 1))
           (dolist (a (cdr e))
             (multiple-value-bind (an ad) (mnumden a)
               (if (equal ad d)
                   (setq n (m+ n an))
                   (setq n (m+ (m* n ad) (m* an d)) d (m* d ad)))))
           (values n d)))
        ((m*p e)
         (let ((n 1) (d 1))
           (dolist (a (cdr e))
             (multiple-value-bind (an ad) (mnumden a) (setq n (m* n an) d (m* d ad))))
           (values n d)))
        ((and (mexptp e) (integerp (third e)))
         (multiple-value-bind (bn bd) (mnumden (second e))
           (if (> (third e) 0)
               (values (mexpt bn (third e)) (mexpt bd (third e)))
               (values (mexpt bd (- (third e))) (mexpt bn (- (third e)))))))
        ((and (mexptp e) (mnegative-p (third e)))
         (values 1 (mexpt (second e) (mneg (third e)))))
        (t (values e 1))))

;; N/D with the common factors in one variable cancelled: => N and D
(defun mcancel (n d)
  (let ((n (mexpand n)) (d (mexpand d)))
    (let ((vars (mvariables (list 'mlist n d))))
      (if (and vars (null (cdr vars)))
          (let* ((x (car vars)) (pn (mpoly n x)) (pd (mpoly d x)))
            (if (and pn pd)
                (let ((g (pgcd pn pd)))
                  (setq pn (pdivide pn g) pd (pdivide pd g))
                  ;; whole coefficients, and a denominator that starts positive
                  (let ((l (reduce #'lcm (mapcar #'denominator (append pn pd)) :initial-value 1))
                        (c (reduce #'gcd (mapcar #'numerator (append pn pd)) :initial-value 0)))
                    (setq pn (pscale pn (/ l c)) pd (pscale pd (/ l c)))
                    (when (< (car pd) 0) (setq pn (pscale pn -1) pd (pscale pd -1)))
                    (values (pexpr pn x) (pexpr pd x))))
                (values n d)))
          (values n d)))))

(defun mratsimp (e)
  (let ((e (if (and (consp e) (not (memq (car e) '(+ * expt)))) (msimp-op (car e) (mapcar #'mratsimp (cdr e))) e)))
    (if (and (consp e) (memq (car e) '(mlist mequal)))
        e
        (multiple-value-bind (n d) (mnumden e)
          (multiple-value-bind (n d) (mcancel n d)
            (m/ n d))))))

;;; ---- factor ---------------------------------------------------------------------
;;;
;;; Integers into primes, and polynomials in one variable into their content,
;;; a power of x, the linear factors of their rational roots, and what is
;;; left. The result is kept as a product of the factors, (%factored ...),
;;; since simplifying would multiply it out again; any other function gets
;;; it multiplied out (MUNWRAP).

(defun munwrap (e)
  (if (and (consp e) (eq (car e) '%factored)) (apply #'m* (mapcar #'msimp (cdr e))) e))

(defun mfactor-integer (n)
  (let ((r nil) (p 2) (steps 0))
    (while (and (> n 1) (<= (* p p) n) (< steps 1000000))
      (let ((k 0)) (while (zerop (mod n p)) (setq n (/ n p) k (1+ k))) (when (> k 0) (push (cons p k) r)))
      (setq p (if (= p 2) 3 (+ p 2)) steps (1+ steps)))
    (when (> n 1) (push (cons n 1) r))
    (nreverse r)))

(defun mraw-power (f k) (if (= k 1) f (list 'expt f k)))

(defun mdivisors (n)
  (let ((n (abs n)) (r nil))
    (when (and (> n 0) (<= n 1000000))
      (dotimes (i n) (when (zerop (mod n (1+ i))) (push (1+ i) r))))
    r))

;; the factors of polynomial P in X, as (number . expressions)
(defun mfactor-poly (p x)
  (let* ((l (reduce #'lcm (mapcar #'denominator p) :initial-value 1))
         (q (pscale p l))
         (g (reduce #'gcd (mapcar #'numerator q) :initial-value 0))
         (content (/ g l))
         (factors nil))
    (setq q (pscale q (/ 1 g)))
    (when (< (car q) 0) (setq q (pscale q -1) content (- content)))
    ;; x^k
    (let ((k 0)) (while (and (cdr q) (zerop (car (last q)))) (setq q (butlast q) k (1+ k)))
      (when (> k 0) (push (mraw-power x k) factors)))
    ;; the rational roots, by the rational root theorem
    (let ((tried nil))
      (dolist (num (mdivisors (car (last q))))
        (dolist (den (mdivisors (car q)))
          (dolist (r (list (/ num den) (- (/ num den))))
            (unless (member r tried)
              (push r tried)
              (let ((k 0) (lin (list (denominator r) (- (numerator r)))))
                (while (and (> (pdeg q) 0) (zerop (peval q r)))
                  (setq q (pdivide q lin) k (1+ k)))
                (when (> k 0) (push (mraw-power (pexpr lin x) k) factors))))))))
    (when (> (pdeg q) 0) (push (pexpr q x) factors))
    (cons content (nreverse factors))))

(defun mfactor (e)
  (cond ((integerp e)
         (if (< (abs e) 2)
             e
             (let ((fs (mapcar (lambda (f) (mraw-power (car f) (cdr f))) (mfactor-integer (abs e)))))
               (if (and (null (cdr fs)) (atom (car fs)))
                   e
                   (cons '%factored (if (< e 0) (cons -1 fs) fs))))))
        ((rationalp e)
         (flet ((fs (n) (mapcar (lambda (f) (cons (car f) (cdr f))) (mfactor-integer (abs n)))))
           (cons '%factored (append (if (< e 0) (list -1) nil)
                                    (mapcar (lambda (f) (mraw-power (car f) (cdr f))) (fs (numerator e)))
                                    (mapcar (lambda (f) (list 'expt (car f) (- (cdr f)))) (fs (denominator e)))))))
        ((atom e) e)
        (t (multiple-value-bind (n d) (mnumden e)
             (multiple-value-bind (n d) (mcancel n d)
               (let ((vars (mvariables (list 'mlist n d))))
                 (if (and vars (null (cdr vars)) (mpoly n (car vars)) (mpoly d (car vars)))
                     (let* ((x (car vars))
                            (fn (mfactor-poly (mpoly n x) x)) (fd (mfactor-poly (mpoly d x) x))
                            (c (/ (car fn) (car fd)))
                            (factors (append (cdr fn)
                                             (mapcar (lambda (f) (if (mexptp f) (list 'expt (second f) (- (third f))) (list 'expt f -1)))
                                                     (cdr fd)))))
                       (cond ((and (= c 1) (null (cdr factors)) (not (mexptp (car factors)))) (car factors))
                             (t (cons '%factored (if (= c 1) factors (cons c factors))))))
                     (m/ n d))))))))

;;; ---- limits ---------------------------------------------------------------------
;;;
;;; Put the point in; for 0/0, l'Hopital's rule, a few times; for a point at
;;; infinity, x = 1/t with t going to 0. What it cannot do it leaves as a
;;; limit, as with integrals.

(defvar *m-inf* (mvar "inf"))
(defvar *m-minf* (mvar "minf"))
(defvar *m-und* (mvar "und"))
(defvar *mlimit-variable* (mvar "%t"))

(defun mbad-p (e)
  (cond ((atom e) nil)
        ((and (eq (car e) 'log) (mzerop (second e))) t)
        ((memq (car e) '(%limit %integrate %derivative)) t)
        (t (some #'mbad-p (cdr e)))))

;; E with X = A, or :UNDEFINED
(defun msafe-subst (a x e)
  (let ((r (handler-case (msubst a x e) (error () :undefined))))
    (if (and (not (eq r :undefined)) (mbad-p r)) :undefined r)))

(defun msign-near (e x a dir)
  (let ((signs nil))
    (dolist (side (case dir (:plus '(1.0)) (:minus '(-1.0)) (t '(1.0 -1.0))))
      ;; the first real value, coming nearer: e^(1/x) overflows soon
      (let ((v (dolist (h '(1.0e-2 1.0e-4 1.0e-7))
                 (let ((v (handler-case (mfloat (msubst (+ (mfloat a) (* side h)) x e)) (error () nil))))
                   (when (realp v) (return v))))))
        (when v (push (if (> v 0) 1 -1) signs))))
    (cond ((null signs) *m-und*)
          ((every (lambda (s) (= s 1)) signs) *m-inf*)
          ((every (lambda (s) (= s -1)) signs) *m-minf*)
          (t *m-und*))))

;; E grows without bound near A (on the side DIR), checked with numbers:
;; its size keeps growing as x comes nearer. A side where E has no real
;; values (log(x) left of 0) does not count; at least one side must.
(defun minfinite-near (e x a dir)
  (let ((av (mfloat a)) (sides 0) (ok t))
    (dolist (side (case dir (:plus '(1.0)) (:minus '(-1.0)) (t '(1.0 -1.0))))
      (let ((sizes (mapcar (lambda (h)
                             (handler-case (let ((v (mfloat (msubst (+ av (* side h)) x e))))
                                             (if (realp v) (abs v) nil))
                               (error () 1.0e300)))     ; it overflowed: large indeed
                           '(1.0e-2 1.0e-4 1.0e-6 1.0e-8))))
        (unless (member nil sizes)
          (setq sides (1+ sides))
          (unless (and (> (car (last sizes)) 10)
                       (every #'<= sizes (cdr sizes)) (< (car sizes) (car (last sizes))))
            (setq ok nil)))))
    (and ok (> sides 0))))

;; the limit of N/D, or NIL
(defun mlimit-quotient (n d x a dir depth)
  (let ((n0 (msafe-subst a x n)) (d0 (msafe-subst a x d)))
    (cond ((and (eq n0 :undefined) (eq d0 :undefined))     ; infinity / infinity
           (and (< depth 6) (minfinite-near n x a dir) (minfinite-near d x a dir)
                (mlimit-at (m/ (mdiff n x) (mdiff d x)) x a dir (1+ depth))))
          ((eq d0 :undefined)                                ; finite / infinity
           (and (not (eq n0 :undefined)) (minfinite-near d x a dir) 0))
          ((eq n0 :undefined)                                ; infinity / finite
           (and (not (mzerop d0)) (minfinite-near n x a dir) (msign-near (m/ n d) x a dir)))
          ((not (mzerop d0)) (m/ n0 d0))
          ((mzerop n0)                                       ; 0 / 0: l'Hopital
           (and (< depth 6) (mlimit-at (m/ (mdiff n x) (mdiff d x)) x a dir (1+ depth))))
          (t (msign-near (m/ n d) x a dir)))))

;; 0 times infinity: f g = g / (1/f), where f goes to 0
(defun mlimit-product (n d x a dir depth)
  (let ((zero nil) (rest nil))
    (dolist (f (cdr n)) (if (eql (msafe-subst a x f) 0) (push f zero) (push f rest)))
    (and zero rest
         (mlimit-quotient (m/ (apply #'m* rest) d) (mexpt (apply #'m* zero) -1) x a dir depth))))

(defun mlimit-at (e x a dir depth)
  (multiple-value-bind (n d) (mnumden e)
    (multiple-value-bind (n d) (mcancel n d)
      (or (mlimit-quotient n d x a dir depth)
          (and (< depth 6) (m*p n) (mlimit-product n d x a dir (1+ depth)))))))

(defun mlimit (e x a &optional dir)
  (or (cond ((eq a *m-inf*) (mlimit-at (msubst (mexpt *mlimit-variable* -1) x e) *mlimit-variable* 0 :plus 0))
            ((eq a *m-minf*) (mlimit-at (msubst (mneg (mexpt *mlimit-variable* -1)) x e) *mlimit-variable* 0 :plus 0))
            (t (mlimit-at e x a dir 0)))
      (if dir (list '%limit e x a dir) (list '%limit e x a))))

;;; ---- plots ----------------------------------------------------------------------
;;;
;;; plot2d(e, [x, a, b]) gives (%plot e x a b), and its box is the graph:
;;; plots are results like any other, drawn where the result goes.

(defun mplot (e range)
  (unless (and (consp range) (eq (car range) 'mlist) (= (length range) 4) (mvar-p (second range))
               (realp (mfloat (third range))) (realp (mfloat (fourth range)))
               (< (mfloat (third range)) (mfloat (fourth range))))
    (error "Macsyma: plot2d(expression, [x, low, high])"))
  (list '%plot e (second range) (third range) (fourth range)))

(defun mfmt (v)
  (let ((r (/ (round (* v 100)) 100)))
    (if (integerp r) (princ-to-string r) (format nil "~,2f" (float r)))))

(defun plot-box (e x a b &optional object (width 220) (height 120))
  (let* ((lo (mfloat a)) (hi (mfloat b)) (n 160) (xs nil) (ys nil))
    (dotimes (i (1+ n))
      (let* ((xv (+ lo (* (- hi lo) (/ i (float n)))))
             (v (handler-case (mfloat (msubst xv x e)) (error () nil))))
        (push xv xs) (push (and (realp v) v) ys)))
    (setq xs (nreverse xs) ys (nreverse ys))
    (let* ((good (sort (remove nil (copy-list ys)) #'<)) (m (length good)))
      (when (< m 2) (error "Macsyma: plot2d: no real values to plot"))
      (let* ((qlo (nth (floor (* m 0.02)) good)) (qhi (nth (min (1- m) (floor (* m 0.98))) good))
             (ymin (car good)) (ymax (car (last good))))
        (when (> (- ymax ymin) (* 10 (max 1.0e-9 (- qhi qlo)))) (setq ymin qlo ymax qhi))
        (when (< (- ymax ymin) 1.0e-9) (setq ymin (- ymin 1) ymax (+ ymax 1)))
        (let* ((pad (* 0.05 (- ymax ymin))) (ymin (- ymin pad)) (ymax (+ ymax pad))
               (top-label (mfmt ymax)) (bottom-label (mfmt ymin))
               (lw (+ 4 (max (string-width top-label *box-font*) (string-width bottom-label *box-font*))))
               (top (- (+ (%quotient height 2) (box-axis))))   ; the frame's top, from the baseline
               (bottom (+ top height))
               (left lw) (right (+ lw width))
               (rules (list (list left top right top) (list left bottom right bottom)
                            (list left top left bottom) (list right top right bottom)))
               (px (lambda (xv) (+ left (round (* width (/ (- xv lo) (- hi lo)))))))
               (py (lambda (yv) (- bottom (round (* height (/ (- yv ymin) (- ymax ymin))))))))
          ;; the axes, where they are inside
          (when (< ymin 0 ymax) (let ((y0 (funcall py 0))) (push (list left y0 right y0) rules)))
          (when (< lo 0 hi) (let ((x0 (funcall px 0))) (push (list x0 top x0 bottom) rules)))
          ;; the curve, where both ends are inside
          (let ((prev nil))
            (loop for xv in xs for yv in ys do
              (let ((pt (and yv (<= ymin yv ymax) (list (funcall px xv) (funcall py yv)))))
                (when (and pt prev) (push (list (first prev) (second prev) (first pt) (second pt)) rules))
                (setq prev pt))))
          (%make-box :width (+ right 2) :ascent (+ (- top) 1) :descent (+ bottom 12)
                     :rules rules
                     :strings (list (list 0 (+ top 7) top-label) (list 0 bottom bottom-label)
                                    (list left (+ bottom 11) (mfmt lo))
                                    (list (- right (string-width (mfmt hi) *box-font*)) (+ bottom 11) (mfmt hi)))
                     :object object))))))

;;; ---- reading Macsyma's language ------------------------------------------------
;;;
;;; A line is read into a parse tree: numbers, (:var "name"), (:call "name"
;;; args), (:set "name" e), (:define "name" params body), and the operators
;;; as expressions: (+ a b), (* a (expt b -1)) for a/b, (mequal a b), (mlist ...).
;;; MEVAL then gives it its value.

(defun mtoken-char-p (c) (or (alpha-char-p c) (digit-char-p c) (memq c '(#\% #\_))))

(defun mtokens (s)
  (let ((i 0) (n (length s)) (r nil))
    (while (< i n)
      (let ((c (aref s i)))
        (cond ((memq c '(#\Space #\Tab #\Newline)) (setq i (1+ i)))
              ((or (digit-char-p c) (and (eq c #\.) (< (1+ i) n) (digit-char-p (aref s (1+ i)))))
               (let ((j i) (float nil))
                 (while (and (< j n) (or (digit-char-p (aref s j)) (and (eq (aref s j) #\.) (not float))))
                   (when (eq (aref s j) #\.) (setq float t))
                   (setq j (1+ j)))
                 (when (and (< j n) (memq (aref s j) '(#\e #\E)) (< (1+ j) n)
                            (or (digit-char-p (aref s (1+ j)))
                                (and (memq (aref s (1+ j)) '(#\- #\+)) (< (+ j 2) n) (digit-char-p (aref s (+ j 2))))))
                   (setq float t j (+ j 2))
                   (while (and (< j n) (digit-char-p (aref s j))) (setq j (1+ j))))
                 (let ((text (substring s i j)))
                   (push (if float
                             (float (read-from-string (if (eq (aref text 0) #\.) (string-append "0" text) text)))
                             (parse-integer text))
                         r))
                 (setq i j)))
              ((mtoken-char-p c)
               (let ((j i))
                 (while (and (< j n) (mtoken-char-p (aref s j))) (setq j (1+ j)))
                 (push (list :name (substring s i j)) r)
                 (setq i j)))
              ((and (eq c #\:) (< (1+ i) n) (eq (aref s (1+ i)) #\=)) (push :define r) (setq i (+ i 2)))
              ((and (eq c #\*) (< (1+ i) n) (eq (aref s (1+ i)) #\*)) (push :^ r) (setq i (+ i 2)))
              (t (push (case c
                         (#\+ :+) (#\- :-) (#\* :*) (#\/ :/) (#\^ :^) (#\( :open) (#\) :close)
                         (#\[ :open-list) (#\] :close-list) (#\, :comma) (#\: :set) (#\= :=)
                         (#\! :!) (#\; :end) (#\$ :end)
                         (t (error "Macsyma: a character it does not know:" (string c))))
                       r)
                 (setq i (1+ i))))))
    (nreverse r)))

(defvar *mtokens* nil)

(defun mpeek () (car *mtokens*))
(defun mnext () (pop *mtokens*))
(defun mexpect (token what)
  (unless (eq (mnext) token) (error (string-append "Macsyma: expected " what))))

(defun mparse (string)
  (let ((*mtokens* (mtokens string)))
    (if (or (null *mtokens*) (eq (mpeek) :end))
        nil
        (let ((e (mparse-assignment)))
          (when (eq (mpeek) :end) (mnext))
          (when *mtokens* (error "Macsyma: more after the end of the expression"))
          e))))

(defun mparse-assignment ()
  (let ((e (mparse-equation)))
    (case (mpeek)
      (:set (mnext)
       (unless (and (consp e) (eq (car e) :var)) (error "Macsyma: only a name can be given a value with :"))
       (list :set (second e) (mparse-assignment)))
      (:define (mnext)
       (unless (and (consp e) (eq (car e) :call) (every (lambda (p) (and (consp p) (eq (car p) :var))) (cddr e)))
         (error "Macsyma: := defines a function: f(x) := ..."))
       (list :define (second e) (mapcar #'second (cddr e)) (mparse-assignment)))
      (t e))))

(defun mparse-equation ()
  (let ((e (mparse-sum)))
    (if (eq (mpeek) :=)
        (progn (mnext) (list 'mequal e (mparse-sum)))
        e)))

(defun mparse-sum ()
  (let ((terms (list (mparse-term))))
    (loop
      (case (mpeek)
        (:+ (mnext) (push (mparse-term) terms))
        (:- (mnext) (push (list '* -1 (mparse-term)) terms))
        (t (return (if (cdr terms) (cons '+ (nreverse terms)) (car terms))))))))

(defun mparse-term ()
  (let ((factors (list (mparse-unary))))
    (loop
      (case (mpeek)
        (:* (mnext) (push (mparse-unary) factors))
        (:/ (mnext) (push (list 'expt (mparse-unary) -1) factors))
        (t (return (if (cdr factors) (cons '* (nreverse factors)) (car factors))))))))

(defun mparse-unary ()
  (case (mpeek)
    (:- (mnext) (let ((e (mparse-unary))) (if (numberp e) (- e) (list '* -1 e))))
    (:+ (mnext) (mparse-unary))
    (t (mparse-power))))

(defun mparse-power ()
  (let ((b (mparse-postfix)))
    (if (eq (mpeek) :^)
        (progn (mnext) (list 'expt b (mparse-unary)))   ; to the right: 2^3^2 = 2^9
        b)))

(defun mparse-postfix ()
  (let ((e (mparse-primary)))
    (while (eq (mpeek) :!) (mnext) (setq e (list :call "factorial" e)))
    e))

(defun mparse-arguments (close)
  (let ((args nil))
    (unless (eq (mpeek) close)
      (push (mparse-assignment) args)
      (while (eq (mpeek) :comma) (mnext) (push (mparse-assignment) args)))
    (mexpect close (if (eq close :close) "a )" "a ]"))
    (nreverse args)))

(defun mparse-primary ()
  (let ((tok (mnext)))
    (cond ((numberp tok) tok)
          ((and (consp tok) (eq (car tok) :name))
           (if (eq (mpeek) :open)
               (progn (mnext) (list* :call (second tok) (mparse-arguments :close)))
               (list :var (second tok))))
          ((eq tok :open) (let ((e (mparse-assignment))) (mexpect :close "a )") e))
          ((eq tok :open-list) (cons 'mlist (mparse-arguments :close-list)))
          ((null tok) (error "Macsyma: the expression ends too soon"))
          (t (error "Macsyma: an expression cannot start with" (string-downcase (symbol-name tok)))))))

;;; ---- evaluating --------------------------------------------------------------------

(defvar *mvalues* nil)          ; (("name" . value) ...): the variables given values with :
(defvar *mfunctions* nil)       ; (("name" params body) ...): the functions defined with :=
(defvar *mlines* nil)           ; ((n input result) ...), newest first: the (c n) and (d n) lines
(defvar *mlast* 0)              ; %: the last result

(defun mline-value (name)
  ;; d3 => the result of line 3, c3 => its input read again
  (when (and (> (length name) 1) (memq (aref name 0) '(#\d #\c))
             (every #'digit-char-p (substring name 1)))
    (let ((line (assoc (parse-integer (substring name 1)) *mlines*)))
      (when line
        (if (eq (aref name 0) #\d) (list (third line)) (list (meval (mparse (second line)))))))))

(defun mvariable-value (name)
  (let ((v (assoc name *mvalues* :test #'string=)))
    (cond (v (cdr v))
          ((string= name "%") *mlast*)
          (t (let ((line (mline-value name)))
               (if line (car line) (mvar name)))))))

(defun mnum-arg (x what)
  (unless (and (integerp x) (>= x 0)) (error (string-append "Macsyma: " what " must be a whole number, not") (macsyma-string x)))
  x)

(defun mvar-arg (x f)
  (unless (mvar-p x) (error (string-append "Macsyma: " f " needs a variable, not") (macsyma-string x)))
  x)

(defun mcall (name args)
  (let ((n (length args)) (a (first args)) (b (second args)))
    (flet ((nargs (&rest ok) (unless (member n ok) (error (string-append "Macsyma: " name " takes") (car ok) "arguments, not" n))))
      (cond ((string= name "diff") (nargs 2 3)
             (mdiff-n a (mvar-arg b "diff") (if (= n 3) (mnum-arg (third args) "the order") 1)))
            ((string= name "integrate") (nargs 2 4)
             (if (= n 4)
                 (mdefinite-integral a (mvar-arg b "integrate") (third args) (fourth args))
                 (mintegrate-top a (mvar-arg b "integrate"))))
            ((string= name "expand") (nargs 1) (mexpand a))
            ((string= name "subst") (nargs 3 2)
             (if (and (consp a) (eq (car a) 'mequal))     ; subst(x = 2, e) as well
                 (msubst (third a) (second a) b)
                 (msubst a b (third args))))
            ((string= name "float") (nargs 1) (mfloat a))
            ((string= name "ratsimp") (nargs 1) (mratsimp a))
            ((string= name "factor") (nargs 1) (mfactor a))
            ((string= name "limit") (nargs 3 4)
             (mlimit a (mvar-arg b "limit") (third args)
                     (and (= n 4) (let ((d (fourth args)))
                                    (cond ((eq d (mvar "plus")) :plus) ((eq d (mvar "minus")) :minus)
                                          (t (error "Macsyma: limit's direction is plus or minus")))))))
            ((string= name "plot2d") (nargs 2) (mplot a b))
            ((string= name "taylor") (nargs 4)
             (mtaylor a (mvar-arg b "taylor") (third args) (mnum-arg (fourth args) "the degree")))
            ((string= name "solve") (nargs 2) (msolve a (mvar-arg b "solve")))
            ((string= name "sqrt") (nargs 1) (mexpt a 1/2))
            ((string= name "exp") (nargs 1) (mexpt *m%e* a))
            ((string= name "factorial") (nargs 1) (mfactorial a))
            ((assoc name *mfunctions* :test #'string=)
             (let ((f (assoc name *mfunctions* :test #'string=)))
               (unless (= n (length (second f))) (error (string-append "Macsyma: " name " takes") (length (second f)) "arguments, not" n))
               (let ((*mvalues* (append (mapcar #'cons (second f) args) *mvalues*)))
                 (meval (third f)))))
            (t (let ((op (find-if (lambda (f) (string= (string-downcase (symbol-name f)) name)) macsyma-functions)))
                 (if (and op (= n 1))
                     (mfun op args)
                     (cons (mvar name) args))))))))       ; f(x), a function with no definition

(defun meval (tree)
  (cond ((numberp tree) tree)
        ((null tree) nil)
        ((eq (car tree) :var) (mvariable-value (second tree)))
        ((eq (car tree) :call) (mcall (second tree) (mapcar (lambda (a) (munwrap (meval a))) (cddr tree))))
        ((eq (car tree) :set)
         (let ((v (meval (third tree))))
           (setq *mvalues* (cons (cons (second tree) v) (remove (second tree) *mvalues* :key #'car :test #'string=)))
           v))
        ((eq (car tree) :define)
         (setq *mfunctions* (cons (cdr tree) (remove (second tree) *mfunctions* :key #'car :test #'string=)))
         (list 'mdefine (cons (mvar (second tree)) (mapcar #'mvar (third tree)))
               (let ((*mvalues* (append (mapcar (lambda (p) (cons p (mvar p))) (third tree)) *mvalues*)))
                 (meval (fourth tree)))))
        (t (msimp-op (car tree) (mapcar #'meval (cdr tree))))))

;; Evaluate a line of Macsyma, as typed: => the result, an expression
(defun macsyma-eval (string)
  (let ((r (meval (mparse string))))
    (when r (setq *mlast* r))
    r))

;;; ---- the order shown -----------------------------------------------------------------
;;;
;;; The terms of a sum are shown highest power first, as Macsyma showed them:
;;; x^2 + 2 x + 1; and a sum does not start with a minus sign when one of
;;; its terms is positive: 1 - x, not - x + 1.

(defun mdegree (e)
  (cond ((numberp e) -1)
        ((mvar-p e) (if (memq e (list *m%pi* *m%e* *m%i*)) 0 1))
        ((mexptp e) (if (and (realp (third e)) (mvar-p (second e))) (* (third e) (mdegree (second e))) 0))
        ((m*p e) (reduce #'+ (mapcar (lambda (f) (max 0 (mdegree f))) (cdr e))))
        (t 0)))

(defun mshown-terms (e)
  (let ((terms (stable-sort (copy-list (cdr e)) (lambda (a b) (> (mdegree a) (mdegree b))))))
    (if (and (null (cddr terms)) (mnegative-p (car terms)) (not (mnegative-p (second terms))))
        (let ((p (find-if (lambda (x) (not (mnegative-p x))) terms)))
          (cons p (remove p terms :count 1 :test #'eq)))
        terms)))

;; a factored result as its sign, numerator factors and denominator factors
(defun mfactored-parts (e)
  (let ((neg nil) (num nil) (den nil))
    (dolist (f (cdr e))
      (cond ((eql f -1) (setq neg (not neg)))
            ((and (numberp f) (< f 0)) (setq neg (not neg)) (push (- f) num))
            ((and (mexptp f) (realp (third f)) (< (third f) 0)) (push (mraw-power (second f) (- (third f))) den))
            (t (push f num))))
    (values neg (nreverse num) (nreverse den))))

;; x^-2 is shown as 1/x^2, but %e^-x as a power
(defun mdenominator-p (f)
  (and (mexptp f) (mnegative-p (third f)) (not (eq (second f) *m%e*))))

(defun mfraction-p (e) (or (m*p e) (mdenominator-p e)))

;; a product as its sign, numerator factors and denominator factors
(defun mfraction-parts (e)
  (let ((num nil) (den nil) (c 1))
    (dolist (f (if (m*p e) (cdr e) (list e)))
      (cond ((rationalp f) (setq c (* c f)))
            ((numberp f) (push f num))
            ((mdenominator-p f) (push (mexpt (second f) (mneg (third f))) den))
            (t (push f num))))
    (setq num (mshown-factors (nreverse num)) den (mshown-factors (nreverse den)))
    (when (/= (abs (numerator c)) 1) (push (abs (numerator c)) num))
    (when (/= (denominator c) 1) (push (denominator c) den))
    (values (< c 0) num den)))

;; the factors of a product as shown: numbers, then the variables and their
;; powers, then the rest: 2 x^2 cos(x)
(defun mshown-factors (factors)
  (flet ((rank (f) (cond ((numberp f) 0)
                         ((mvar-p f) 1)
                         ((and (mexptp f) (mvar-p (second f)) (not (eq (second f) *m%e*))) 1)
                         (t 2))))
    (stable-sort factors (lambda (a b) (< (rank a) (rank b))))))

;;; ---- printing on one line -------------------------------------------------------------
;;;
;;; In Macsyma's own language, so that it can be read again: x^2+2*x+1.

(defun macsyma-string (e) (mstr e 0))

(defun mname (sym) (if (mvar-p sym) (symbol-name sym) (string-downcase (symbol-name sym))))

(defun mparens (s yes) (if yes (string-append "(" s ")") s))

(defun mjoin (strings sep)
  (if (null strings) "" (reduce (lambda (a b) (string-append a sep b)) strings)))

;; precedences: = 10, + 20, unary - 25, * 30, ^ 40, the rest 50
(defun mstr (e prec)
  (cond ((integerp e) (mparens (princ-to-string e) (and (< e 0) (> prec 20))))
        ((rationalp e) (mparens (princ-to-string e) (> prec 25)))
        ((numberp e) (mparens (princ-to-string e) (and (< e 0) (> prec 20))))
        ((symbolp e) (mname e))
        ((m+p e)
         (let ((terms (mshown-terms e)) (s nil))
           (dolist (tm terms)
             (setq s (cond ((null s) (mstr tm 20))
                           ((mnegative-p tm) (string-append s "-" (mstr (mneg tm) 21)))
                           (t (string-append s "+" (mstr tm 21))))))
           (mparens s (> prec 20))))
        ((mfraction-p e)
         (multiple-value-bind (neg num den) (mfraction-parts e)
           (let* ((top (if num (mjoin (mapcar (lambda (f) (mstr f 30)) num) "*") "1"))
                  (s (if den
                         (string-append top "/"
                                        (if (cdr den) (string-append "(" (mjoin (mapcar (lambda (f) (mstr f 30)) den) "*") ")")
                                            (mstr (car den) 31)))
                         top)))
             (if neg (mparens (string-append "-" s) (> prec 25)) (mparens s (> prec 30))))))
        ((mexptp e)
         (if (eql (third e) 1/2)
             (string-append "sqrt(" (mstr (second e) 0) ")")
             (mparens (string-append (mstr (second e) 41) "^" (mstr (third e) 41)) (> prec 40))))
        (t (case (car e)
             (mequal (mparens (string-append (mstr (second e) 11) "=" (mstr (third e) 11)) (> prec 10)))
             (mlist (string-append "[" (mjoin (mapcar (lambda (a) (mstr a 0)) (cdr e)) ",") "]"))
             (factorial (string-append (mstr (second e) 50) "!"))
             (%integrate (string-append "integrate(" (mjoin (mapcar (lambda (a) (mstr a 0)) (cdr e)) ",") ")"))
             (%derivative (string-append "diff(" (mjoin (mapcar (lambda (a) (mstr a 0)) (cdr e)) ",") ")"))
             (mdefine (string-append (mstr (second e) 0) ":=" (mstr (third e) 0)))
             (%factored
              (multiple-value-bind (neg num den) (mfactored-parts e)
                (let* ((top (if num (mjoin (mapcar (lambda (f) (mstr f 30)) num) "*") "1"))
                       (s (if den
                              (string-append top "/" (if (cdr den) (string-append "(" (mjoin (mapcar (lambda (f) (mstr f 30)) den) "*") ")")
                                                         (mstr (car den) 31)))
                              top)))
                  (if neg (mparens (string-append "-" s) (> prec 25)) (mparens s (> prec 30))))))
             (%limit (string-append "limit(" (mjoin (mapcar (lambda (a) (if (keywordp a) (string-downcase (symbol-name a)) (mstr a 0))) (cdr e)) ",") ")"))
             (%plot (string-append "plot2d(" (mstr (second e) 0) ",[" (mjoin (mapcar (lambda (a) (mstr a 0)) (cddr e)) ",") "])"))
             (t (string-append (mname (car e)) "(" (mjoin (mapcar (lambda (a) (mstr a 0)) (cdr e)) ",") ")"))))))


;;; ---- drawing in 2D ---------------------------------------------------------------------
;;;
;;; An expression becomes a box (boxes.lisp), and every part of it a box of
;;; its own that carries the part, so each part is a presentation.

(defclass macsyma-expression ()
  ((form :initarg :form :accessor macsyma-form)
   (window :initarg :window :initform nil :accessor macsyma-expression-window)))

(defmethod print-object ((x macsyma-expression) stream)
  (princ "#<Macsyma " stream) (princ (macsyma-string (macsyma-form x)) stream) (princ ">" stream))

(defvar *mbox-window* nil)      ; the window the boxes are for

(defun mpresented (e) (make-instance 'macsyma-expression :form e :window *mbox-window*))

(defun mtext (s) (text-box s))
(defun mspace () (text-box " "))

;; E's box, in parentheses when its precedence is below PREC
(defun mbox (e &optional (prec 0))
  (let ((b (mbox-1 e prec)))
    (setf (box-object b) (mpresented e))
    (if (> prec (mbox-precedence e))
        (paren-box b)
        b)))

(defun mbox-precedence (e)
  (cond ((and (numberp e) (or (< e 0) (and (rationalp e) (not (integerp e))))) 25)
        ((atom e) 50)
        ((m+p e) 20)
        ((mfraction-p e)
         (multiple-value-bind (neg num den) (mfraction-parts e)
           (cond (neg 25) (den 35) (t 30))))
        ((mexptp e) (if (eql (third e) 1/2) 50 40))
        ((eq (car e) 'mequal) 10)
        ((eq (car e) '%factored) (multiple-value-bind (neg num den) (mfactored-parts e) (cond (neg 25) (den 35) (t 30))))
        ((eq (car e) '%limit) 25)
        ((eq (car e) '%integrate) 25)
        (t 50)))

(defun mbox-list (items prec sep)
  (let ((boxes nil))
    (dolist (a items)
      (when boxes (push (mtext sep) boxes))
      (push (mbox a prec) boxes))
    (row-box (nreverse boxes))))

(defun mbox-product (factors &optional alone)
  (if (and alone (null (cdr factors)))
      (mbox (car factors) 0)                    ; the whole of a numerator or denominator
      (mbox-product-1 factors)))

(defun mbox-product-1 (factors)
  (let ((boxes nil))
    (dolist (f factors)
      (when boxes (push (mspace) boxes))
      (push (mbox f 31) boxes))
    (row-box (nreverse boxes))))

(defun mbox-1 (e prec)
  (cond ((rationalp e)
         (if (integerp e)
             (mtext (princ-to-string e))
             (let ((f (fraction-box (mtext (princ-to-string (abs (numerator e)))) (mtext (princ-to-string (denominator e))))))
               (if (< e 0) (row-box (list (mtext "- ") f)) f))))
        ((numberp e) (mtext (princ-to-string e)))
        ((symbolp e) (mtext (mname e)))
        ((m+p e)
         (let ((boxes nil))
           (dolist (tm (mshown-terms e))
             (cond ((null boxes) (push (mbox tm 20) boxes))
                   ((mnegative-p tm) (push (mtext " - ") boxes) (push (mbox (mneg tm) 21) boxes))
                   (t (push (mtext " + ") boxes) (push (mbox tm 21) boxes))))
           (row-box (nreverse boxes))))
        ((mfraction-p e)
         (multiple-value-bind (neg num den) (mfraction-parts e)
           (let ((b (if den
                        (fraction-box (if num (mbox-product num t) (mtext "1")) (mbox-product den t))
                        (mbox-product num))))
             (if neg (row-box (list (mtext "- ") b)) b))))
        ((mexptp e)
         (if (eql (third e) 1/2)
             (root-box (mbox (second e) 0))
             (power-box (mbox (second e) 41) (mbox (third e) 0))))
        (t (case (car e)
             (mequal (row-box (list (mbox (second e) 11) (mtext " = ") (mbox (third e) 11))))
             (mlist (paren-box (mbox-list (cdr e) 0 ", ") nil "[" "]"))
             (factorial (row-box (list (mbox (second e) 50) (mtext "!"))))
             (%integrate (integral-box (mbox (second e) 25) (mbox (third e) 50)
                                       (and (fourth e) (mbox (fourth e) 0)) (and (fifth e) (mbox (fifth e) 0))))
             (%derivative
              (let ((n (fourth e)) (x (mname (third e))))
                (row-box (list (fraction-box (if (eql n 1) (mtext "d") (power-box (mtext "d") (mtext (princ-to-string n))))
                                             (if (eql n 1) (mtext (string-append "d" x))
                                                 (power-box (mtext (string-append "d" x)) (mtext (princ-to-string n)))))
                               (mspace) (mbox (second e) 50)))))
             (mdefine (row-box (list (mbox (second e) 0) (mtext " := ") (mbox (third e) 0))))
             (%factored
              (multiple-value-bind (neg num den) (mfactored-parts e)
                (let ((b (if den
                             (fraction-box (if num (mbox-product num t) (mtext "1")) (mbox-product den t))
                             (mbox-product num))))
                  (if neg (row-box (list (mtext "- ") b)) b))))
             (%limit
              (row-box (list (under-box (mtext "lim")
                                        (row-box (list (mbox (third e) 50) (mtext (string (code-char #x2192))) (mbox (fourth e) 50)
                                                       (mtext (case (fifth e) (:plus "+") (:minus "-") (t ""))))))
                             (mspace) (mbox (second e) 25))))
             (%plot (plot-box (second e) (third e) (fourth e) (fifth e)))
             (t (row-box (list (mtext (mname (car e))) (paren-box (mbox-list (cdr e) 0 ", ")))))))))

;;; ---- the Macsyma window ---------------------------------------------------------------
;;;
;;; The window's process reads the line being typed, evaluates it and draws
;;; the lines, newest at the bottom: (c n) the input as typed, (d n) the
;;; result in 2D, centred as Macsyma centred it. It draws into a bitmap of
;;; its own, then copies it in at once, as Plexi does.

(defclass macsyma-window (label-mixin border-mixin window)
  ((line :initform "" :accessor macsyma-input)               ; the line being typed
   (history :initform nil :accessor macsyma-history)         ; the lines typed, newest first
   (recall :initform -1 :accessor macsyma-recall)            ; where Up and Down are in it
   (entries :initform nil :accessor macsyma-entries)         ; #(n input result error box), newest first
   (count :initform 0 :accessor macsyma-count)
   (scroll :initform 0 :accessor macsyma-scroll)             ; the newest lines hidden below, scrolled back
   (records :initform nil :accessor macsyma-records)         ; presentations: #(object x y width height nil)
   (back :initform nil :accessor macsyma-back)))

(defun macsyma-label (c n) (string-append "(" c (princ-to-string n) ") "))

(defun condition-text (c)
  (let ((s (condition-message c)))
    (dolist (i (condition-irritants c))
      (setq s (string-append s " " (if (stringp i) i (prin1-to-string i)))))
    s))

;; evaluate a line typed in W, and keep it as the next (c n) and (d n)
(defun macsyma-enter (w line)
  (when (> (length (string-trim " " line)) 0)
    (let* ((n (1+ (macsyma-count w)))
           (result nil) (err nil))
      (handler-case (setq result (macsyma-eval line))
        (error (c) (setq err (condition-text c))))
      (setf (macsyma-count w) n)
      (when result (push (list n line result) *mlines*))
      (push line (macsyma-history w))
      (push (vector n line result err
                    (and result (let ((*mbox-window* w)) (mbox result))))
            (macsyma-entries w))
      (when (> (length (macsyma-entries w)) 100)
        (setf (cdr (nthcdr 99 (macsyma-entries w))) nil)))))

;; how far up an entry takes, as MACSYMA-DRAW lays it out
(defun macsyma-entry-height (e)
  (let ((box (aref e 4)))
    (+ 16 (cond (box (+ (box-ascent box) (box-descent box) 8))
                ((aref e 3) 12)
                (t 0)))))

;; the furthest back the window scrolls: the oldest line just in view
(defun macsyma-max-scroll (w)
  (let* ((r (window-inside w))
         (room (- (fourth r) 6 16 16 12))     ; the line typed, the "newer" line, the oldest (c) line
         (n (length (macsyma-entries w))) (s n) (used -16))
    (dolist (e (reverse (macsyma-entries w)))
      (setq used (+ used (macsyma-entry-height e)))
      (if (<= used room) (setq s (1- s)) (return nil)))
    (min s (max 0 (1- n)))))

(defun macsyma-scroll-by (w n)
  (setf (macsyma-scroll w) (max 0 (min (macsyma-max-scroll w) (+ (macsyma-scroll w) n)))))

(defun macsyma-key (w e)
  (let* ((code (aref e 1)) (mods (aref e 3)) (in (macsyma-input w))
         (bucky (logand mods bucky-bits)))
    (cond ((or (= code key-page-up) (and (= bucky mod-meta) (memq code '(118 86))))
           (macsyma-scroll-by w 3))                       ; Page Up, m-V: back to older lines
          ((or (= code key-page-down) (and (= bucky mod-control) (memq code '(118 86))))
           (macsyma-scroll-by w -3))                      ; Page Down, c-V: forward again
          ((/= 0 bucky)
           (when (and (= bucky mod-control) (memq code '(117 85)))
             (setf (macsyma-input w) "")))                ; c-U: clear the line
          ((= code key-return)
           (setf (macsyma-input w) "" (macsyma-recall w) -1 (macsyma-scroll w) 0)
           (macsyma-enter w in))
          ((= code key-rubout)
           (when (> (length in) 0) (setf (macsyma-input w) (substring in 0 (1- (length in))))))
          ((or (= code key-up) (= code key-down))         ; the lines typed before
           (let* ((h (macsyma-history w))
                  (i (max -1 (min (1- (length h)) (+ (macsyma-recall w) (if (= code key-up) 1 -1))))))
             (setf (macsyma-recall w) i
                   (macsyma-input w) (if (< i 0) "" (nth i h)))))
          ((typed-char-p code)
           (setf (macsyma-input w) (string-append in (string (code-char code))))))))

(defun macsyma-draw (w)
  (let* ((r (window-inside w)) (left (+ (first r) 4)) (top (second r))
         (width (- (third r) 8)) (bottom (+ (second r) (fourth r)))
         (f *box-font*) (records nil))
    (unless (and (macsyma-back w) (= (bitmap-width (macsyma-back w)) (window-width w))
                 (= (bitmap-height (macsyma-back w)) (window-height w)))
      (setf (macsyma-back w) (make-bitmap (window-width w) (window-height w))))
    (let ((b (macsyma-back w)))
      (draw-rectangle (first r) top (third r) (fourth r) alu-seta 0 b)
      (flet ((line (text y) (draw-string text left (- y (font-baseline f)) f alu-ior b))
             (report (object x y wd ht) (push (vector object x y wd ht nil) records)))
        ;; the line being typed, at the bottom, with the cursor after it
        (let* ((y (- bottom 6))
               (text (string-append (macsyma-label "c" (1+ (macsyma-count w))) (macsyma-input w)))
               (x (+ left (string-width text f))))
          (line text y)
          (draw-rectangle (min x (+ left width -4)) (- y 8) 5 10 alu-xor 255 b)
          (setq y (- y 16))
          (when (> (macsyma-scroll w) 0)
            (line (string-append "-- " (princ-to-string (macsyma-scroll w))
                                 " newer below: Page Down or c-V --") y)
            (setq y (- y 16)))
          ;; the lines before it, newest first, upwards
          (dolist (e (nthcdr (macsyma-scroll w) (macsyma-entries w)))
            (when (< y top) (return nil))
            (let ((box (aref e 4)))
              (cond (box
                     (let* ((label (macsyma-label "d" (aref e 0)))
                            (lw (+ 8 (string-width label f)))
                            (bx (max (+ left lw) (+ left (%quotient (- width (box-width box)) 2))))
                            (base (- y (box-descent box))))
                       (when (> (- base (box-ascent box)) (- top 40))
                         (line label base)
                         (draw-box box bx base b #'report))
                       (setq y (- base (box-ascent box) 8))))
                    ((aref e 3) (line (string-append ">> " (aref e 3)) y) (setq y (- y 12)))
                    ((aref e 2) nil)))
            (line (string-append (macsyma-label "c" (aref e 0)) (aref e 1)) y)
            (setq y (- y 16)))))
      ;; the window's own frame stays: draw only the inside
      (bitblt alu-seta (third r) (fourth r) b (first r) top (window-bitmap w) (first r) top)
      (setf (macsyma-records w) records)
      (window-changed w))))

(defmethod draw-contents ((w macsyma-window))
  (let ((b (macsyma-back w)) (r (window-inside w)))
    (if (and b (= (bitmap-width b) (window-width w)) (= (bitmap-height b) (window-height w)))
        (bitblt alu-seta (third r) (fourth r) b (first r) (second r) (window-bitmap w) (first r) (second r))
        (add-window-input w '(:redraw)))))

(defmethod window-presentation-at ((w macsyma-window) x y)
  (let ((best nil))
    (dolist (p (macsyma-records w))
      (when (and (>= x (aref p 1)) (< x (+ (aref p 1) (aref p 3)))
                 (>= y (aref p 2)) (< y (+ (aref p 2) (aref p 4)))
                 (or (null best) (< (* (aref p 3) (aref p 4)) (* (aref best 3) (aref best 4)))))
        (setq best p)))
    best))

(defmethod presentation-rects ((w macsyma-window) p)
  (list (list (aref p 1) (aref p 2) (aref p 3) (aref p 4))))

(defmethod mouse-documentation ((w macsyma-window) x y)
  "Macsyma: an expression and Return; Up, Down: lines typed; Page Up, Down: scroll.  Mouse-L on a part of a result: use it; Mouse-R: commands.")

(defun macsyma-loop (w)
  (macsyma-draw w)
  (loop
    (process-wait "Tyi" (lambda () (window-input w)))
    (let ((e (take-window-input w)))
      (cond ((vectorp e) (macsyma-key w e))
            ((and (consp e) (eq (car e) :eval))
             (setf (macsyma-input w) "" (macsyma-scroll w) 0)
             (macsyma-enter w (second e)))
            ((and (consp e) (eq (car e) :insert))
             (setf (macsyma-input w) (string-append (macsyma-input w) (second e)))))
      (unless (window-input w) (macsyma-draw w)))))

(defmethod window-process-function ((w macsyma-window)) #'macsyma-loop)

(defun find-macsyma-window () (find-if (lambda (w) (typep w 'macsyma-window)) *windows*))

;; open a Macsyma window, or select it
(defun macsyma ()
  (let ((w (find-macsyma-window)))
    (if w
        (select-window w)
        (let* ((width (min (- (%screen-width) 16) 640)) (height (min (- (desktop-height) 12) 460)))
          (add-window (make-instance 'macsyma-window :label "Macsyma"
                                     :x (max 0 (%quotient (- (%screen-width) width) 2)) :y 6
                                     :width width :height height))))
    t))

;; From any process: have the Macsyma window evaluate LINE as if it were
;; typed, e.g. (macsyma-command "integrate(x*sin(x), x)")
(defun macsyma-command (line)
  (let ((w (find-macsyma-window)))
    (when w (add-window-input w (list :eval line)) t)))

;; the Macsyma edition (macsyma.html): the window open, with a few lines to start
(defvar *macsyma-examples*
  '("diff(x^2*sin(x), x);" "integrate(%, x);" "integrate(x^2*%e^x, x);"
    "diff(sqrt(x^2+1)/x, x);" "integrate(1/(1+x^2), x, 0, 1);" "taylor(%e^x, x, 0, 4);"
    "integrate(%e^(-x^2), x);" "factor(x^4-1);" "limit(sin(x)/x, x, 0);"
    "plot2d(sin(x)/x, [x, -10, 10]);"))

(defun macsyma-edition ()
  (macsyma)
  (dolist (line *macsyma-examples*) (macsyma-command line)))

;;; ---- presentations: what a click on a part of a result does ----------------------

(defun macsyma-expression-p (x) (typep x 'macsyma-expression))

;; the variable to differentiate and integrate by: x if it is there, else
;; the first one by name
(defun mmain-variable (e)
  (let ((vars nil))
    (labels ((walk (e) (cond ((and (mvar-p e) (not (memq e (list *m%pi* *m%e* *m%i*)))) (pushnew e vars))
                             ((consp e) (mapc #'walk (cdr e))))))
      (walk e))
    (let ((x (mvar "x")))
      (cond ((memq x vars) x)
            (vars (car (sort vars (lambda (a b) (string< (symbol-name a) (symbol-name b))))))
            (t x)))))

(defun macsyma-send (object item)
  (let ((w (or (macsyma-expression-window object) (find-macsyma-window))))
    (when w (add-window-input w item))
    nil))

(defun macsyma-apply (object f)
  (let* ((e (macsyma-form object)) (s (macsyma-string e)))
    (macsyma-send object (list :eval (string-append f "(" s ", " (macsyma-string (mmain-variable e)) ");")))))

(define-command "Use in Macsyma" ((e macsyma-expression)) ()
  "Put this part of a result into the line being typed in Macsyma."
  (macsyma-send e (list :insert (macsyma-string (macsyma-form e)))))

(define-command "Differentiate" ((e macsyma-expression)) ()
  "Differentiate this part of a result, by its main variable."
  (macsyma-apply e "diff"))

(define-command "Integrate" ((e macsyma-expression)) ()
  "Integrate this part of a result, by its main variable."
  (macsyma-apply e "integrate"))

(define-command "Expand" ((e macsyma-expression)) ()
  "Multiply out the products and powers of sums in this part of a result."
  (macsyma-send e (list :eval (string-append "expand(" (macsyma-string (macsyma-form e)) ");"))))

(define-command "Float" ((e macsyma-expression)) ()
  "Work out this part of a result as a float."
  (macsyma-send e (list :eval (string-append "float(" (macsyma-string (macsyma-form e)) ");"))))

(setq *click-commands* (append *click-commands* (list (cons #'macsyma-expression-p "Use in Macsyma"))))
