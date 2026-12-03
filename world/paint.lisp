;;; -*- Mode: Lisp -*-
;;; paint.lisp — S-Paint: painting on the colour screen.
;;;
;;; After S-Paint, the paint program of the Symbolics Graphics Division
;;; (mid 1980s), one of its S-Products with S-Geometry, S-Render and
;;; S-Dynamics, which ran on the colour screens of the Symbolics machines and
;;; was used for broadcast graphics and animation. This is a small
;;; reconstruction, not the original: a canvas, a palette from the colour
;;; map, brushes of three kinds and four sizes, and the usual shapes, after
;;; the paint programs of the period and the Symbolics brochures
;;; (https://www.bitsavers.org/pdf/symbolics/).
;;;
;;;   (s-paint)            open the paint window, or select it
;;;
;;; The tools are on the left: Brush, Spray and Eraser paint while Mouse-L
;;; is held down; Line, Rectangle, Block (a filled rectangle), Circle and
;;; Disc are dragged from one corner or the centre; Fill fills the area of
;;; one ink around the point clicked. Below them the sizes, the palette and
;;; Undo, Clear and Save, which downloads the picture as a .bmp file. The
;;; canvas is a bitmap of inks like the screen, so a picture painted in
;;; colour reads in black and white too, and a saved world keeps it.

;;; ---- the palette ----------------------------------------------------------------

(defcolor :brown 132 84 40)
(defcolor :pink 240 150 170)
(defcolor :sky 150 200 240)
(defcolor :dark-green 30 90 50)

(defvar *paint-palette*
  '(0 255 68 136 187 :red :orange :yellow :pale-yellow :brown :pink :magenta :purple
    :deep-blue :desktop-blue :sky :cyan :green :dark-green :light-grey))

(defvar *paint-tools*
  '((:brush "Brush") (:spray "Spray") (:eraser "Eraser") (:line "Line") (:rectangle "Rectangle")
    (:block "Block") (:circle "Circle") (:disc "Disc") (:fill "Fill")))

(defvar *paint-sizes* '(1 3 6 12))

;;; ---- the window ---------------------------------------------------------------

(defclass paint-window (label-mixin border-mixin window)
  ((canvas :initform nil :accessor paint-canvas)          ; a bitmap of inks
   (undo :initform nil :accessor paint-undo)              ; the canvas before the last change
   (tool :initform :brush :accessor paint-tool)
   (size :initform 3 :accessor paint-size)
   (ink :initform 255 :accessor paint-ink)
   (start :initform nil :accessor paint-start)            ; (x y) where the drag began, on the canvas
   (last :initform nil :accessor paint-last)              ; (x y) the last point painted
   (now :initform nil :accessor paint-now)                ; (x y) the mouse, while dragging a shape
   (hits :initform nil :accessor paint-hits)              ; ((x y width height . action) ...)
   (message :initform "" :accessor paint-message)
   (back :initform nil :accessor paint-back)))

(defconstant paint-panel-width 72)

;; the canvas's place in the window: (x y width height)
(defun paint-canvas-rect (w)
  (let ((r (window-inside w)))
    (list (+ (first r) paint-panel-width 2) (second r)
          (max 10 (- (third r) paint-panel-width 2)) (max 10 (- (fourth r) 13)))))

;; a canvas at least as large as the window shows, keeping what is painted
(defun paint-ensure-canvas (w)
  (let* ((cr (paint-canvas-rect w)) (c (paint-canvas w)))
    (unless (and c (>= (bitmap-width c) (third cr)) (>= (bitmap-height c) (fourth cr)))
      (let ((new (make-bitmap (max (third cr) (if c (bitmap-width c) 0))
                              (max (fourth cr) (if c (bitmap-height c) 0)))))
        (when c (bitblt alu-seta (bitmap-width c) (bitmap-height c) c 0 0 new 0 0))
        (setf (paint-canvas w) new (paint-undo w) nil)))
    (paint-canvas w)))

(defun paint-remember (w)
  (let ((c (paint-ensure-canvas w)))
    (unless (and (paint-undo w) (= (bitmap-width (paint-undo w)) (bitmap-width c))
                 (= (bitmap-height (paint-undo w)) (bitmap-height c)))
      (setf (paint-undo w) (make-bitmap (bitmap-width c) (bitmap-height c))))
    (bitblt alu-seta (bitmap-width c) (bitmap-height c) c 0 0 (paint-undo w) 0 0)))

(defun paint-swap-undo (w)
  (let ((u (paint-undo w)))
    (if u
        (progn (setf (paint-undo w) (paint-canvas w) (paint-canvas w) u)
               (setf (paint-message w) "Undone; Undo again puts it back."))
        (setf (paint-message w) "Nothing to undo."))))

;;; ---- painting on the canvas ----------------------------------------------------

;; a dab of the brush at X, Y
(defun paint-dab (w x y)
  (let ((c (paint-canvas w)) (s (paint-size w)))
    (case (paint-tool w)
      (:eraser (draw-rectangle (- x s) (- y s) (* 2 s) (* 2 s) alu-seta 0 c))
      (:spray (let ((r (* 3 s)))
                (dotimes (i (+ 4 (* 2 s)))
                  (let ((dx (- (random (1+ (* 2 r))) r)) (dy (- (random (1+ (* 2 r))) r)))
                    (when (<= (+ (* dx dx) (* dy dy)) (* r r))
                      (draw-point (+ x dx) (+ y dy) alu-seta (paint-ink w) c))))))
      (t (if (= s 1)
             (draw-point x y alu-seta (paint-ink w) c)
             (draw-filled-circle x y (%quotient s 2) alu-seta (paint-ink w) c))))))

;; the brush from (X0, Y0) to (X1, Y1), a dab at every point on the way
(defun paint-stroke (w x0 y0 x1 y1)
  (if (eq (paint-tool w) :spray)
      (paint-dab w x1 y1)
      (let ((n (max (abs (- x1 x0)) (abs (- y1 y0)) 1)))
        (dotimes (i (1+ n))
          (paint-dab w (+ x0 (round (/ (* i (- x1 x0)) n))) (+ y0 (round (/ (* i (- y1 y0)) n))))))))

;; a shape from (X0, Y0) to (X1, Y1) on BITMAP, shifted by DX, DY
(defun paint-shape (tool x0 y0 x1 y1 size ink bitmap &optional (dx 0) (dy 0))
  (let ((ax (+ dx (min x0 x1))) (ay (+ dy (min y0 y1)))
        (wd (1+ (abs (- x1 x0)))) (ht (1+ (abs (- y1 y0))))
        (r (round (sqrt (float (+ (* (- x1 x0) (- x1 x0)) (* (- y1 y0) (- y1 y0))))))))
    (case tool
      (:line (draw-line (+ dx x0) (+ dy y0) (+ dx x1) (+ dy y1) size alu-seta ink bitmap))
      (:rectangle (draw-frame ax ay wd ht (min size (max 1 (%quotient (min wd ht) 2))) alu-seta ink bitmap))
      (:block (draw-rectangle ax ay wd ht alu-seta ink bitmap))
      (:circle (dotimes (k size) (when (>= (- r k) 0) (draw-circle (+ dx x0) (+ dy y0) (- r k) alu-seta ink bitmap))))
      (:disc (draw-filled-circle (+ dx x0) (+ dy y0) r alu-seta ink bitmap)))))

;; fill the area of one ink around X, Y with INK, a row at a time
(defun paint-fill (bitmap x y ink)
  (let* ((wd (bitmap-width bitmap)) (ht (bitmap-height bitmap))
         (target (and (< -1 x wd) (< -1 y ht) (%bitmap-pixel bitmap x y)))
         (stack (list (cons x y))))
    (when (and target (/= target ink))
      (while stack
        (let* ((p (pop stack)) (sx (car p)) (sy (cdr p)))
          (when (= (%bitmap-pixel bitmap sx sy) target)
            (let ((l sx) (r sx))
              (while (and (> l 0) (= (%bitmap-pixel bitmap (1- l) sy) target)) (setq l (1- l)))
              (while (and (< r (1- wd)) (= (%bitmap-pixel bitmap (1+ r) sy) target)) (setq r (1+ r)))
              (draw-rectangle l sy (1+ (- r l)) 1 alu-seta ink bitmap)
              ;; a seed for each run of TARGET just above and below
              (dolist (ny (list (1- sy) (1+ sy)))
                (when (< -1 ny ht)
                  (let ((i l) (in nil))
                    (while (<= i r)
                      (if (= (%bitmap-pixel bitmap i ny) target)
                          (progn (unless in (push (cons i ny) stack)) (setq in t))
                          (setq in nil))
                      (setq i (1+ i))))))))))
      t)))

;;; ---- the mouse ------------------------------------------------------------------

;; X, Y in the window => (x y) on the canvas, or NIL if outside it
(defun paint-canvas-point (w x y &optional clamp)
  (let* ((cr (paint-canvas-rect w)) (cx (- x (first cr))) (cy (- y (second cr))))
    (cond ((and (< -1 cx (third cr)) (< -1 cy (fourth cr))) (list cx cy))
          (clamp (list (max 0 (min cx (1- (third cr)))) (max 0 (min cy (1- (fourth cr)))))))))

(defun paint-down (w x y)
  (let ((p (paint-canvas-point w x y)))
    (when p
      (paint-remember w)
      (setf (paint-message w) "")
      (case (paint-tool w)
        ((:brush :spray :eraser) (setf (paint-last w) p) (paint-dab w (first p) (second p)))
        (:fill (paint-fill (paint-canvas w) (first p) (second p) (paint-ink w)))
        (t (setf (paint-start w) p (paint-now w) p))))))

(defun paint-move (w x y)
  (let ((p (paint-canvas-point w x y t)))
    (cond ((paint-last w)
           (paint-stroke w (first (paint-last w)) (second (paint-last w)) (first p) (second p))
           (setf (paint-last w) p))
          ((paint-start w) (setf (paint-now w) p)))))

(defun paint-up (w x y)
  (paint-move w x y)
  (let ((s (paint-start w)) (p (paint-now w)))
    (when (and s p)
      (paint-shape (paint-tool w) (first s) (second s) (first p) (second p)
                   (paint-size w) (paint-ink w) (paint-canvas w))))
  (setf (paint-last w) nil (paint-start w) nil (paint-now w) nil))

(defmethod window-click ((w paint-window) button x y)
  (when (= button 0)
    (if (paint-canvas-point w x y)
        (progn (add-window-input w (list :down x y)) :track)
        (progn (add-window-input w (list :click x y)) nil))))

(defmethod window-track ((w paint-window) x y) (add-window-input w (list :move x y)))
(defmethod window-release ((w paint-window) button x y) (add-window-input w (list :up x y)))

(defun paint-hit (w x y)
  (find-if (lambda (h) (and (>= x (first h)) (< x (+ (first h) (third h)))
                            (>= y (second h)) (< y (+ (second h) (fourth h)))))
           (paint-hits w)))

(defmethod mouse-documentation ((w paint-window) x y)
  (let ((h (paint-hit w x y)))
    (cond (h (let ((a (nthcdr 4 h)))
               (case (first a)
                 (:tool (string-append "Mouse-L: paint with the " (second (assoc (second a) *paint-tools*)) "."))
                 (:size (string-append "Mouse-L: size " (princ-to-string (second a)) "."))
                 (:ink "Mouse-L: paint in this colour.")
                 (:undo "Mouse-L: undo the last change (twice: redo it).")
                 (:clear "Mouse-L: clear the canvas.")
                 (:save "Mouse-L: download the picture as a .bmp file.")
                 (t ""))))
          ((paint-canvas-point w x y)
           (case (paint-tool w)
             ((:brush :spray :eraser) "Mouse-L, held: paint.  The tools, sizes and colours are on the left.")
             (:fill "Mouse-L: fill the area around the point with the colour.")
             ((:circle :disc) "Mouse-L, dragged: from the centre out.")
             (t "Mouse-L, dragged: from one corner to the other.")))
          (t "S-Paint: the tools, sizes and colours are on the left."))))

;; do what a click on the panel at X, Y says
(defun paint-click (w x y)
  (let ((h (paint-hit w x y)))
    (when h
      (let ((a (nthcdr 4 h)))
        (case (first a)
          (:tool (setf (paint-tool w) (second a)))
          (:size (setf (paint-size w) (second a)))
          (:ink (setf (paint-ink w) (second a)))
          (:undo (paint-swap-undo w))
          (:clear (paint-remember w) (let ((c (paint-canvas w)))
                                       (draw-rectangle 0 0 (bitmap-width c) (bitmap-height c) alu-seta 0 c)))
          (:save (paint-save w)))))))

;;; ---- saving: a .bmp file ----------------------------------------------------------

;; the canvas as it shows, in the colours of the colour map, as the bytes of
;; a 24-bit Windows bitmap file
(defun paint-bmp-bytes (canvas width height)
  (let* ((row (* 4 (%quotient (+ (* 3 width) 3) 4)))
         (size (+ 54 (* row height)))
         (b (%make-bytes size)))
    (flet ((u32 (at v) (dotimes (i 4) (aset (code-char (logand (ash v (* -8 i)) 255)) b (+ at i))))
           (u16 (at v) (dotimes (i 2) (aset (code-char (logand (ash v (* -8 i)) 255)) b (+ at i)))))
      (aset #\B b 0) (aset #\M b 1)
      (u32 2 size) (u32 10 54) (u32 14 40) (u32 18 width) (u32 22 height)
      (u16 26 1) (u16 28 24) (u32 34 (* row height))
      (let ((colors (make-vector 256 nil)))
        (dotimes (i 256) (setf (aref colors i) (if *color-map* (ink-color i) (let ((g (- 255 i))) (list g g g)))))
        (dotimes (y height)
          (let ((at (+ 54 (* row (- height 1 y)))))       ; the rows from the bottom up
            (dotimes (x width)
              (let ((c (aref colors (%bitmap-pixel canvas x y))))
                (aset (code-char (third c)) b at)
                (aset (code-char (second c)) b (+ at 1))
                (aset (code-char (first c)) b (+ at 2))
                (setq at (+ at 3))))))))
    b))

(defun paint-save (w)
  (let* ((cr (paint-canvas-rect w))
         (bytes (paint-bmp-bytes (paint-canvas w) (third cr) (fourth cr))))
    (setf (paint-message w)
          (handler-case (progn (host-file 4 "picture.bmp" bytes t) "Downloaded picture.bmp")
            (error (c) (string-append "Could not save: " (condition-message c)))))))

;;; ---- drawing the window ----------------------------------------------------------

(defun paint-draw (w)
  (let* ((r (window-inside w)) (cr (paint-canvas-rect w)) (c (paint-ensure-canvas w))
         (f *font-variable*) (hits nil))
    (unless (and (paint-back w) (= (bitmap-width (paint-back w)) (window-width w))
                 (= (bitmap-height (paint-back w)) (window-height w)))
      (setf (paint-back w) (make-bitmap (window-width w) (window-height w))))
    (let ((b (paint-back w)) (x0 (+ (first r) 3)) (y (+ (second r) 3)))
      (draw-rectangle (first r) (second r) (third r) (fourth r) alu-seta 0 b)
      (flet ((hit (x yy wd ht action) (push (list* x yy wd ht action) hits)))
        ;; the tools
        (dolist (tool *paint-tools*)
          (draw-string (second tool) (+ x0 3) y f alu-ior b)
          (hit x0 y (- paint-panel-width 6) 11 (list :tool (first tool)))
          (when (eq (first tool) (paint-tool w))
            (draw-rectangle x0 y (- paint-panel-width 6) 11 alu-xor 255 b))
          (setq y (+ y 11)))
        ;; the sizes
        (setq y (+ y 4))
        (let ((x x0))
          (dolist (s *paint-sizes*)
            (draw-frame x y 15 15 1 alu-seta (if (= s (paint-size w)) 255 0) b)
            (if (= s 1)
                (draw-point (+ x 7) (+ y 7) alu-seta 255 b)
                (draw-filled-circle (+ x 7) (+ y 7) (min 6 (%quotient s 2)) alu-seta 255 b))
            (hit x y 15 15 (list :size s))
            (setq x (+ x 16))))
        (setq y (+ y 20))
        ;; the palette, four to a row
        (let ((i 0))
          (dolist (name *paint-palette*)
            (let* ((ink (ink name)) (x (+ x0 (* 16 (rem i 4)))) (yy (+ y (* 14 (%quotient i 4)))))
              (draw-rectangle (1+ x) (1+ yy) 13 11 alu-seta ink b)
              (draw-frame x yy 15 13 1 alu-seta (if (= ink (paint-ink w)) 255 136) b)
              (when (= ink (paint-ink w)) (draw-frame (1- x) (1- yy) 17 15 1 alu-seta 255 b))
              (hit x yy 15 13 (list :ink ink)))
            (setq i (1+ i)))
          (setq y (+ y (* 14 (%quotient (+ i 3) 4)) 4)))
        ;; the colour painted with
        (draw-rectangle x0 y (- paint-panel-width 6) 12 alu-seta (paint-ink w) b)
        (draw-frame x0 y (- paint-panel-width 6) 12 1 alu-seta 255 b)
        (setq y (+ y 18))
        ;; the commands
        (dolist (cmd '((:undo "Undo") (:clear "Clear") (:save "Save")))
          (draw-frame x0 y (- paint-panel-width 6) 12 1 alu-seta 255 b)
          (draw-string (second cmd) (+ x0 4) (1+ y) f alu-ior b)
          (hit x0 y (- paint-panel-width 6) 12 (list (first cmd)))
          (setq y (+ y 15))))
      ;; the canvas, and the shape being dragged over it
      (draw-line (- (first cr) 1) (second r) (- (first cr) 1) (+ (second cr) (fourth cr)) 1 alu-seta 255 b)
      (bitblt alu-seta (third cr) (fourth cr) c 0 0 b (first cr) (second cr))
      (let ((s (paint-start w)) (p (paint-now w)))
        (when (and s p)
          (paint-shape (paint-tool w) (first s) (second s) (first p) (second p)
                       (paint-size w) (paint-ink w) b (first cr) (second cr))))
      ;; the line at the bottom
      (let ((yb (+ (second cr) (fourth cr))))
        (draw-line (first r) yb (+ (first r) (third r) -1) yb 1 alu-seta 255 b)
        (draw-string (string-append (second (assoc (paint-tool w) *paint-tools*)) ", size "
                                    (princ-to-string (paint-size w)) "   " (paint-message w))
                     (+ (first r) 4) (+ yb 2) f alu-ior b))
      (bitblt alu-seta (third r) (fourth r) b (first r) (second r) (window-bitmap w) (first r) (second r))
      (setf (paint-hits w) hits)
      (window-changed w))))

(defmethod draw-contents ((w paint-window))
  (let ((b (paint-back w)) (r (window-inside w)))
    (if (and b (= (bitmap-width b) (window-width w)) (= (bitmap-height b) (window-height w)))
        (bitblt alu-seta (third r) (fourth r) b (first r) (second r) (window-bitmap w) (first r) (second r))
        (add-window-input w '(:redraw)))))

(defun paint-loop (w)
  (paint-draw w)
  (loop
    (process-wait "Tyi" (lambda () (window-input w)))
    (let ((e (take-window-input w)))
      (when (consp e)
        (case (first e)
          (:down (paint-down w (second e) (third e)))
          (:move (paint-move w (second e) (third e)))
          (:up (paint-up w (second e) (third e)))
          (:click (paint-click w (second e) (third e))))))
    (unless (window-input w) (paint-draw w))))

(defmethod window-process-function ((w paint-window)) #'paint-loop)

(defun find-paint-window () (find-if (lambda (w) (typep w 'paint-window)) *windows*))

;; open S-Paint, or select it
(defun s-paint ()
  (let ((w (find-paint-window)))
    (if w
        (select-window w)
        (let* ((width (min (- (%screen-width) 16) 720)) (height (min (- (desktop-height) 12) 500)))
          (add-window (make-instance 'paint-window :label "S-Paint"
                                     :x (max 0 (%quotient (- (%screen-width) width) 2)) :y 6
                                     :width width :height height))))
    t))

;; the S-Paint edition (paint.html): the colour screen, and the canvas over most of it
(defun s-paint-edition ()
  (set-color-scheme :color)
  (add-window (make-instance 'paint-window :label "S-Paint" :x 0 :y 0
                             :width (%screen-width) :height (desktop-height))))

;;; ---- an example picture, painted with the tools from Lisp -------------------------

;; paint TOOL from (X0, Y0) to (X1, Y1) on the canvas, as a drag of the mouse would
(defun paint-with (w tool ink size x0 y0 &optional (x1 x0) (y1 y0))
  (let ((cr (paint-canvas-rect w)))
    (setf (paint-tool w) tool (paint-ink w) (ink ink) (paint-size w) size)
    (paint-down w (+ (first cr) x0) (+ (second cr) y0))
    (paint-up w (+ (first cr) x1) (+ (second cr) y1))))

;; a landscape: sky, sun, hills, a house with a tree, and clouds sprayed on
(defun paint-example (w)
  (paint-ensure-canvas w)
  (let* ((cr (paint-canvas-rect w)) (wd (third cr)) (ht (fourth cr))
         (horizon (%quotient (* ht 3) 5)))
    (paint-with w :block :sky 1 0 0 (1- wd) horizon)
    ;; the hills first, the grass over their lower halves
    (paint-with w :disc :dark-green 1 (%quotient wd 5) (+ horizon 160) (%quotient wd 5) (- horizon 45))
    (paint-with w :disc :dark-green 1 (%quotient (* wd 4) 5) (+ horizon 200) (%quotient (* wd 4) 5) (- horizon 25))
    (paint-with w :block :green 1 0 (1+ horizon) (1- wd) (1- ht))
    (paint-with w :disc :yellow 1 (- wd 70) 50 (- wd 70) 82)
    (paint-with w :circle :orange 3 (- wd 70) 50 (- wd 70) 90)
    (dolist (c (list (list 90 50) (list 120 42) (list 150 52) (list (%quotient wd 2) 70) (list (+ 30 (%quotient wd 2)) 64)))
      (setf (paint-tool w) :spray (paint-ink w) 0 (paint-size w) 6)
      (dotimes (i 12) (paint-dab w (+ (first c) (- (random 30) 15)) (+ (second c) (- (random 10) 5)))))
    (let* ((hx (- (%quotient wd 2) 60)) (hy (- horizon 40)))
      (paint-with w :block :pale-yellow 1 hx hy (+ hx 110) (+ hy 80))
      (paint-with w :rectangle 255 2 hx hy (+ hx 110) (+ hy 80))
      (dotimes (i 30) (paint-with w :line :red 2 (- hx 8) hy (+ hx 55) (- hy 45 (- i))))
      (dotimes (i 30) (paint-with w :line :red 2 (+ hx 118) hy (+ hx 55) (- hy 45 (- i))))
      (paint-with w :line :brown 3 (- hx 8) hy (+ hx 55) (- hy 46))
      (paint-with w :line :brown 3 (+ hx 118) hy (+ hx 55) (- hy 46))
      (paint-with w :block :deep-blue 1 (+ hx 45) (+ hy 35) (+ hx 65) (+ hy 80))
      (paint-with w :block :sky 1 (+ hx 12) (+ hy 15) (+ hx 32) (+ hy 32))
      (paint-with w :block :sky 1 (+ hx 78) (+ hy 15) (+ hx 98) (+ hy 32))
      (paint-with w :rectangle 255 1 (+ hx 12) (+ hy 15) (+ hx 32) (+ hy 32))
      (paint-with w :rectangle 255 1 (+ hx 78) (+ hy 15) (+ hx 98) (+ hy 32))
      (paint-with w :block :brown 1 (+ hx 170) (- hy 10) (+ hx 180) (+ hy 80))
      (paint-with w :disc :dark-green 1 (+ hx 175) (- hy 25) (+ hx 175) (- hy 60)))
    (setf (paint-tool w) :brush (paint-ink w) (ink :magenta) (paint-size w) 6 (paint-undo w) nil)
    (add-window-input w '(:redraw))
    t))
