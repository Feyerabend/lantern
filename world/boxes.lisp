;;; -*- Mode: Lisp -*-
;;; boxes.lisp — box layout: text, fractions, powers, roots and integrals in 2D.
;;;
;;; A box has a width, an ascent above its baseline and a descent below it,
;;; the boxes inside it at offsets from its own origin (the left end of its
;;; baseline), the strings it draws and the rules (lines) it draws. Boxes
;;; nest: a fraction is a box holding the numerator, the bar and the
;;; denominator; a power holds its base and its raised exponent.
;;;
;;; A box can carry an OBJECT. When the box is drawn, each box with an object
;;; is reported with its place on the screen, so a window can make it a
;;; presentation: Macsyma's formulas are drawn this way, and each of their
;;; parts can be clicked. PRODUCTS.md: the Document Examiner and the
;;; Notebook are to lay out their pages with the same boxes.
;;;
;;;   (text-box "x")  (row-box (list a b))  (fraction-box num den)
;;;   (power-box base exponent)  (paren-box inner)  (root-box inner)
;;;   (integral-box integrand variable [lower upper])  (under-box top bottom)
;;;   (draw-box box x baseline bitmap [report])

(defstruct (box (:constructor %make-box))
  (width 0) (ascent 0) (descent 0)
  (children nil)                ; ((dx dy box) ...), dy down from the baseline
  (strings nil)                 ; ((dx dy string) ...), dy of the string's baseline
  (rules nil)                   ; ((x0 y0 x1 y1) ...)
  (object nil))

(defvar *box-font* *font-variable*)

(defun box-height (b) (+ (box-ascent b) (box-descent b)))

;; the math axis: where fraction bars go, about the middle of a small letter
(defun box-axis () 3)

(defun text-box (string &optional object)
  (let ((f *box-font*))
    (%make-box :width (string-width string f) :ascent (1+ (font-baseline f))
               :descent (- (font-line-height f) (font-baseline f) 1)
               :strings (list (list 0 0 string)) :object object)))

;; boxes side by side on one baseline, GAP pixels apart
(defun row-box (boxes &optional object (gap 0))
  (let ((x 0) (asc 0) (desc 0) (children nil))
    (dolist (b boxes)
      (when children (setq x (+ x gap)))
      (push (list x 0 b) children)
      (setq x (+ x (box-width b)) asc (max asc (box-ascent b)) desc (max desc (box-descent b))))
    (%make-box :width x :ascent asc :descent desc :children (nreverse children) :object object)))

(defun fraction-box (num den &optional object)
  (let* ((w (+ 4 (max (box-width num) (box-width den))))
         (axis (box-axis))
         (num-y (- 0 axis 2 (box-descent num)))      ; the numerator's baseline
         (den-y (+ (- axis) 2 (box-ascent den))))
    (%make-box :width w
               :ascent (+ axis 2 (box-height num))
               :descent (- (+ 2 (box-height den)) axis)
               :children (list (list (%quotient (- w (box-width num)) 2) num-y num)
                               (list (%quotient (- w (box-width den)) 2) den-y den))
               :rules (list (list 1 (- axis) (- w 2) (- axis)))
               :object object)))

;; BASE with EXPONENT raised to its upper right
(defun power-box (base exponent &optional object)
  (let ((shift (max 5 (- (box-ascent base) 3 (- (box-descent exponent) 2)))))
    (%make-box :width (+ (box-width base) 1 (box-width exponent))
               :ascent (max (box-ascent base) (+ shift (box-ascent exponent)))
               :descent (max (box-descent base) (- (box-descent exponent) shift))
               :children (list (list 0 0 base) (list (+ 1 (box-width base)) (- shift) exponent))
               :object object)))

;; INNER in parentheses that grow with it
(defun paren-box (inner &optional object (open "(") (close ")"))
  (if (<= (box-height inner) 11)
      (row-box (list (text-box open) inner (text-box close)) object)
      (let* ((asc (1+ (box-ascent inner))) (desc (1+ (box-descent inner)))
             (top (- asc)) (r (+ 6 (box-width inner))) (bars (string= open "[")))
        (%make-box :width (+ r 5) :ascent asc :descent desc
                   :children (list (list 5 0 inner))
                   :rules (if bars
                              (list (list 1 top 1 desc) (list 1 top 3 top) (list 1 desc 3 desc)
                                    (list (+ r 3) top (+ r 3) desc) (list (+ r 1) top (+ r 3) top)
                                    (list (+ r 1) desc (+ r 3) desc))
                              (list (list 3 top 2 (+ top 1)) (list 1 (+ top 2) 1 (- desc 2)) (list 2 (- desc 1) 3 desc)
                                    (list (+ r 1) top (+ r 2) (+ top 1)) (list (+ r 3) (+ top 2) (+ r 3) (- desc 2))
                                    (list (+ r 2) (- desc 1) (+ r 1) desc)))
                   :object object))))

;; the square root of INNER: a radical sign with a bar over it
(defun root-box (inner &optional object)
  (let* ((top (- (+ (box-ascent inner) 2))) (bottom (box-descent inner)) (x (+ 7 (box-width inner))))
    (%make-box :width (+ x 1) :ascent (+ 1 (box-ascent inner) 2) :descent (box-descent inner)
               :children (list (list 7 0 inner))
               :rules (list (list 0 -2 1 -3) (list 2 -3 3 bottom) (list 4 (1- bottom) 5 top)
                            (list 6 top x top) (list x top x (+ top 2)))
               :object object)))

;; an integral sign as tall as INTEGRAND, the integrand, and "dx";
;; with LOWER and UPPER, the limits at the foot and the head of the sign
(defun integral-box (integrand variable &optional lower upper object)
  (let* ((asc (+ 3 (max (box-ascent integrand) 8))) (desc (+ 3 (max (box-descent integrand) 3)))
         (top (- asc)) (sign-w 8)
         (lw (max (if lower (box-width lower) 0) (if upper (box-width upper) 0)))
         (children nil)
         (lower-at (if lower (+ desc (box-ascent lower)) 0))
         (upper-at (if upper (- top (box-descent upper) 1) 0)))
    (when lower (push (list (+ sign-w 1) lower-at lower) children))
    (when upper (push (list (+ sign-w 1) upper-at upper) children))
    (let* ((x (+ sign-w 3 lw))
           (d (text-box "d"))
           (rest (row-box (list integrand (text-box " ") d variable))))
      (push (list x 0 rest) children)
      (%make-box :width (+ x (box-width rest))
                 :ascent (if upper (max asc (- (box-ascent upper) upper-at)) asc)
                 :descent (if lower (+ lower-at (box-descent lower)) desc)
                 :children children
                 :rules (list (list 6 top 7 top) (list 8 (1+ top) 8 (1+ top))      ; the head
                              (list 5 (1+ top) 5 (1- desc))                      ; the stem
                              (list 3 desc 4 desc) (list 2 (1- desc) 2 (1- desc))) ; the foot
                 :object object))))

;; TOP with BOTTOM centred under it, on TOP's baseline: lim over x -> 0
(defun under-box (top bottom &optional object)
  (let* ((w (max (box-width top) (box-width bottom)))
         (down (+ (box-descent top) 1 (box-ascent bottom))))
    (%make-box :width w :ascent (box-ascent top) :descent (+ down (box-descent bottom))
               :children (list (list (%quotient (- w (box-width top)) 2) 0 top)
                               (list (%quotient (- w (box-width bottom)) 2) down bottom))
               :object object)))

;; Draw box B with its baseline's left end at X, Y in BITMAP. REPORT, if
;; given, is called as (REPORT object x y width height) for every box that
;; has an object, the outermost first.
(defun draw-box (b x y bitmap &optional report)
  (when (and report (box-object b))
    (funcall report (box-object b) x (- y (box-ascent b)) (box-width b) (box-height b)))
  (let ((f *box-font*))
    (dolist (s (box-strings b))
      (draw-string (third s) (+ x (first s)) (- (+ y (second s)) (font-baseline f)) f alu-ior bitmap)))
  (dolist (r (box-rules b))
    (draw-line (+ x (first r)) (+ y (second r)) (+ x (third r)) (+ y (fourth r)) 1 alu-seta 255 bitmap))
  (dolist (c (box-children b))
    (draw-box (third c) (+ x (first c)) (+ y (second c)) bitmap report)))
