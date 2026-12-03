;;; macsyma.lisp — tests for Macsyma (world/macsyma.lisp): reading its
;;; language, simplifying, differentiating, integrating and printing, and the
;;; product declarations (world/products.lisp).

(defun mm (line) (macsyma-string (macsyma-eval line)))

;;; the products
(check (mapcar #'product-name *products*) '(:plexi :macsyma))
(check (product-title (find-product :macsyma)) "Macsyma")
(check (and (member "Macsyma symbolic mathematics" (mapcar #'car (product-menu-items)) :test #'string=) t) t)
(check (start-edition nil) nil)
(check (start-edition :no-such-product) nil)

;;; reading and printing
(check (mm "x^2 + 2*x + 1") "x^2+2*x+1")
(check (mm "1 - x") "1-x")
(check (mm "a/b") "a/b")
(check (mm "-x/2") "-x/2")
(check (mm "x^-2") "1/x^2")
(check (mm "2^3^2") "512")
(check (mm "(x+1)^2/(x-1)") "(x+1)^2/(x-1)")
(check (mm "sin(x)^2") "sin(x)^2")
(check (mm "[1, x, x = 2]") "[1,x,x=2]")
(check (mm "1.5e2 + .5") "150.5")
(check (mm "t + nil") "nil+t")                        ; variables like any other
(check (mm "10!") "3628800")

;;; simplification
(check (mm "x + x + 2*x") "4*x")
(check (mm "x*x^2*y/y") "x^3")
(check (mm "1/3 + 1/6") "1/2")
(check (mm "sqrt(8)") "2*sqrt(2)")
(check (mm "sqrt(9/4)") "3/2")
(check (mm "sqrt(x)*sqrt(x)") "x")
(check (mm "sqrt(-4)") "2*%i")
(check (mm "%i^2") "-1")
(check (mm "(x*y)^2") "x^2*y^2")
(check (mm "sin(%pi) + cos(%pi) + sin(%pi/2)") "0")
(check (mm "sin(-x) + sin(x)") "0")
(check (mm "cos(-x)") "cos(x)")
(check (mm "log(%e^x)") "x")
(check (mm "exp(log(y))") "y")
(check (mm "atan(1)") "%pi/4")
(check (mm "0*x") "0")
(check (mm "float(%pi)") "3.141592653589793")
(check (mm "float(1/4)") "0.25")
(check (mm "expand((x+1)^3)") "x^3+3*x^2+3*x+1")
(check (mm "expand((a+b)*(a-b))") "a^2-b^2")

;;; differentiation
(check (mm "diff(x^2*sin(x), x)") "x^2*cos(x)+2*x*sin(x)")
(check (mm "diff(x^3, x, 2)") "6*x")
(check (mm "diff(%e^(2*x), x)") "2*%e^(2*x)")
(check (mm "diff(log(x^2+1), x)") "2*x/(x^2+1)")
(check (mm "diff(x^x, x)") "x^x*(log(x)+1)")
(check (mm "diff(sqrt(x), x)") "1/(2*sqrt(x))")
(check (mm "diff(atan(x), x)") "1/(x^2+1)")
(check (mm "diff(tan(x), x)") "1/cos(x)^2")
(check (mm "diff(y, x)") "0")
(check (mm "diff(f(x), x)") "diff(f(x),x,1)")      ; a function with no definition

;;; integration
(check (mm "integrate(x^2, x)") "x^3/3")
(check (mm "integrate(1/x, x)") "log(x)")
(check (mm "integrate(1/(2*x+3), x)") "log(2*x+3)/2")
(check (mm "integrate((x+1)^5, x)") "(x+1)^6/6")
(check (mm "integrate(x*(x+1), x)") "x^3/3+x^2/2")
(check (mm "integrate(cos(3*x+1), x)") "sin(3*x+1)/3")
(check (mm "integrate(1/(1+x^2), x)") "atan(x)")
(check (mm "integrate(1/sqrt(1-x^2), x)") "asin(x)")
(check (mm "integrate(sin(x)^2, x)") "x/2-sin(2*x)/4")
(check (mm "integrate(tan(x), x)") "-log(cos(x))")
(check (mm "integrate(log(x), x)") "x*log(x)-x")
(check (mm "integrate(atan(x), x)") "x*atan(x)-log(x^2+1)/2")
;; derivative divides
(check (mm "integrate(x*sin(x^2), x)") "-cos(x^2)/2")
(check (mm "integrate(sin(x)*cos(x), x)") "sin(x)^2/2")
(check (mm "integrate(x/(x^2+1), x)") "log(x^2+1)/2")
(check (mm "integrate(2*x*(x^2+1)^10, x)") "(x^2+1)^11/11")
(check (mm "integrate(%e^x/(1+%e^x), x)") "log(%e^x+1)")
;; by parts
(check (mm "integrate(x*%e^x, x)") "x*%e^x-%e^x")
(check (mm "integrate(x^2*%e^x, x)") "x^2*%e^x-2*x*%e^x+2*%e^x")
(check (mm "integrate(x*log(x), x)") "x^2*log(x)/2-x^2/4")
;; the terms of a sum cancel
(check (mm "integrate(diff(x^2*sin(x), x), x)") "x^2*sin(x)")
;; definite, and left undone
(check (mm "integrate(sin(x), x, 0, %pi)") "2")
(check (mm "integrate(x^2, x, 0, 1)") "1/3")
(check (mm "integrate(1/(1+x^2), x, 0, 1)") "%pi/4")
(check (mm "integrate(%e^(-x^2), x)") "integrate(%e^(-x^2),x)")
(check (mm "integrate(x + %e^(-x^2), x)") "x^2/2+integrate(%e^(-x^2),x)")
;; every integral that is done differentiates back to the integrand (at x = 0.7)
(dolist (e '("x^3*%e^(2*x)" "x*cos(x)" "1/(4+x^2)" "sin(x)^3*cos(x)" "x*sqrt(x^2+1)" "2^x" "x^2*log(x)"))
  (let* ((x (mvar "x")) (f (macsyma-eval e))
         (d (m- (mdiff (macsyma-eval (string-append "integrate(" e ", x)")) x) f)))
    (check (< (abs (mfloat (msubst 0.7 x d))) 1.0e-9) t)))

;;; Taylor polynomials and solving
(check (mm "taylor(%e^x, x, 0, 4)") "x^4/24+x^3/6+x^2/2+x+1")
(check (mm "taylor(sin(x), x, 0, 5)") "x^5/120-x^3/6+x")
(check (mm "solve(x^2 - 5*x + 6 = 0, x)") "[x=2,x=3]")
(check (mm "solve(x^2 + 1, x)") "[x=-%i,x=%i]")
(check (mm "solve(x^2 = 2, x)") "[x=-sqrt(2),x=sqrt(2)]")
(check (mm "solve(3*x + 2 = 8, x)") "[x=2]")

;;; variables, functions, the lines before
(check (mm "a : 3") "3")
(check (mm "a^2 + b") "b+9")
(check (mm "%") "b+9")
(setq *mvalues* nil)
(check (mm "f(x) := x^3 - x") "f(x):=x^3-x")
(check (mm "diff(f(t), t, 2)") "6*t")
(check (mm "f(2)") "6")
(setq *mfunctions* nil)
(check (mm "subst(2, x, x^2 + 1)") "5")
(check (mm "subst(x = y + 1, x^2)") "(y+1)^2")

;;; errors
(check (handler-case (mm "1/0") (error (c) :error)) :error)
(check (handler-case (mm "sin(") (error (c) :error)) :error)
(check (handler-case (mm "diff(x, 2)") (error (c) :error)) :error)
(check (handler-case (mm "x # y") (error (c) :error)) :error)

;;; the 2D boxes: a fraction is taller than a line, a power wider than its base
(let ((f (mbox (macsyma-eval "x/2"))) (p (mbox (macsyma-eval "x^2"))) (x (mbox (macsyma-eval "x"))))
  (check (> (box-height f) (* 2 (box-height x))) t)
  (check (> (box-width p) (box-width x)) t)
  (check (> (box-ascent p) (box-ascent x)) t)
  (check (macsyma-form (box-object f)) (macsyma-eval "x/2")))
(let ((objects nil))
  (draw-box (mbox (macsyma-eval "integrate(%e^(-x^2), x) + sqrt(y)")) 10 40 (make-bitmap 300 100)
            (lambda (o x y w h) (push (macsyma-string (macsyma-form o)) objects)))
  (check (and (member "sqrt(y)" objects :test #'string=) (member "y" objects :test #'string=)
              (member "-x^2" objects :test #'string=) t)
         t))

(report "macsyma")
