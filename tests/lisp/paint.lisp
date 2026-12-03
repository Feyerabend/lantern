;;; paint.lisp — tests for S-Paint (world/paint.lisp): the brushes, shapes,
;;; fill, undo, the panel, saving as .bmp, and the window following a drag.

(check (product-loaded-p (find-product :paint)) nil)
(load-product :paint)
(check (fboundp 'paint-fill) t)

(defun ink-count (b ink)
  (let ((n 0)) (dotimes (y (bitmap-height b)) (dotimes (x (bitmap-width b)) (when (= (%bitmap-pixel b x y) ink) (setq n (1+ n))))) n))

;;; fill: the area of one ink, and no further
(let ((b (make-bitmap 40 30)))
  (draw-frame 5 5 20 15 1 alu-seta 255 b)
  (check (paint-fill b 10 10 99) t)
  (check (ink-count b 99) (* 18 13))                          ; the inside of the frame
  (check (%bitmap-pixel b 1 1) 0)
  (check (paint-fill b 10 10 99) nil)                          ; the same ink: nothing to do
  (paint-fill b 0 0 7)
  (check (ink-count b 7) (- (* 40 30) (* 20 15)))              ; all around the frame, not inside it
  (check (paint-fill b 100 100 7) nil))                        ; outside the bitmap

;;; shapes
(let ((b (make-bitmap 50 50)))
  (paint-shape :block 30 30 10 10 1 5 b)                       ; corners in any order
  (check (ink-count b 5) (* 21 21))
  (paint-shape :rectangle 10 10 30 30 1 6 b)
  (check (ink-count b 6) 80)
  (paint-shape :line 0 49 49 0 1 8 b)
  (check (>= (ink-count b 8) 40) t)
  (paint-shape :disc 25 25 25 30 1 9 b)
  (check (> (ink-count b 9) 60) t))

;;; the window
(let ((w (make-instance 'paint-window)))
  (reshape-window w 0 0 400 300)
  (let* ((cr (paint-canvas-rect w)) (cx (first cr)) (cy (second cr)))
    (check (third cr) (- (third (window-inside w)) paint-panel-width 2))
    (paint-ensure-canvas w)
    ;; the brush: a stroke from one point to another leaves ink all the way
    (setf (paint-tool w) :brush (paint-ink w) 40 (paint-size w) 3)
    (paint-down w (+ cx 10) (+ cy 10))
    (paint-move w (+ cx 60) (+ cy 10))
    (paint-up w (+ cx 60) (+ cy 10))
    (check (let ((ok t)) (dotimes (i 51) (unless (= (%bitmap-pixel (paint-canvas w) (+ 10 i) 10) 40) (setq ok nil))) ok) t)
    ;; undo, and undo again
    (paint-swap-undo w)
    (check (ink-count (paint-canvas w) 40) 0)
    (paint-swap-undo w)
    (check (> (ink-count (paint-canvas w) 40) 50) t)
    ;; a shape is drawn only when the button is let go
    (setf (paint-tool w) :block (paint-ink w) 41)
    (paint-down w (+ cx 100) (+ cy 100))
    (paint-move w (+ cx 110) (+ cy 120))
    (check (ink-count (paint-canvas w) 41) 0)
    (check (paint-now w) '(110 120))
    (paint-up w (+ cx 110) (+ cy 120))
    (check (ink-count (paint-canvas w) 41) (* 11 21))
    (check (paint-start w) nil)
    ;; a drag past the edge stays on the canvas
    (paint-down w (+ cx 5) (+ cy 5))
    (paint-move w -50 -50)
    (check (paint-now w) '(0 0))
    (paint-up w -50 -50)
    ;; the eraser paints paper
    (setf (paint-tool w) :eraser (paint-size w) 12)
    (paint-down w (+ cx 105) (+ cy 110))
    (paint-up w (+ cx 105) (+ cy 110))
    (check (%bitmap-pixel (paint-canvas w) 105 110) 0)
    ;; fill from the window
    (setf (paint-tool w) :fill (paint-ink w) 42)
    (paint-down w (+ cx 200) (+ cy 150))
    (check (%bitmap-pixel (paint-canvas w) 200 150) 42)
    ;; the panel: drawn, then clicked
    (paint-draw w)
    (let ((h (find '(:tool :spray) (paint-hits w) :key (lambda (h) (nthcdr 4 h)) :test #'equal)))
      (paint-click w (+ (first h) 2) (+ (second h) 2))
      (check (paint-tool w) :spray))
    (let ((h (find '(:size 12) (paint-hits w) :key (lambda (h) (nthcdr 4 h)) :test #'equal)))
      (paint-click w (+ (first h) 2) (+ (second h) 2))
      (check (paint-size w) 12))
    (let ((h (find-if (lambda (h) (eq (nth 4 h) :ink)) (paint-hits w))))
      (paint-click w (+ (first h) 2) (+ (second h) 2))
      (check (paint-ink w) (nth 5 h)))
    (check (length (remove-if-not (lambda (h) (eq (nth 4 h) :ink)) (paint-hits w))) (length *paint-palette*))
    ;; the window follows a drag on the canvas, not on the panel
    (check (window-click w 0 (+ cx 5) (+ cy 5)) :track)
    (check (window-click w 0 5 5) nil)
    ;; a larger window keeps the picture
    (reshape-window w 0 0 600 400)
    (paint-ensure-canvas w)
    (check (%bitmap-pixel (paint-canvas w) 200 150) 42)
    (check (>= (bitmap-width (paint-canvas w)) (third (paint-canvas-rect w))) t)))

;;; .bmp: the header, and the pixels in the colours shown, from the bottom up
(let* ((b (make-bitmap 3 2)) (bytes nil))
  (draw-point 0 0 alu-seta 255 b)
  (setq bytes (paint-bmp-bytes b 3 2))
  (check (substring bytes 0 2) "BM")
  (check (length bytes) (+ 54 (* 12 2)))                       ; rows padded to 4 bytes
  (check (char-code (aref bytes 18)) 3)
  (check (char-code (aref bytes 22)) 2)
  (check (char-code (aref bytes 28)) 24)
  (let ((top-left (+ 54 12)) (full (if *color-map* (ink-color 255) '(0 0 0))))
    (check (char-code (aref bytes (+ top-left 2))) (first full))))

(report "paint")
