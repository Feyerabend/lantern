;;; fonts.lisp -- tests for the large fonts: the 5x9 glyphs doubled with Scale2x.

;; doubling: each pixel becomes four
(check (scale-glyph-line "x #.|.." nil) "x ##..|##..|....|....")
;; Scale2x: a diagonal gets its inside corners filled, so it runs as a
;; line rather than as a staircase of blocks
(check (scale-glyph-line "x #.|.#") "x ##..|###.|.###|..##")
(check (scale-glyph-line "x .#|#.") "x ..##|.###|###.|##..")
;; a lone 2x2 block has its corners rounded; a row of ink stays straight
(check (scale-glyph-line "x ##|##") "x .##.|####|####|.##.")
(check (scale-glyph-line "x ###") "x ######|######")
(check (scale-glyph-line "x ..|..") "x ....|....|....|....")

;; a font's raster is packed one bit a pixel
(let ((r (aref *font-variable* 4)))
  (check (aref r 0) :bits)
  (check (length (aref r 3)) (* (%quotient (+ (aref r 1) 7) 8) (aref r 2))))
(let ((b (make-bitmap 10 2)))
  (set-bitmap-pixel b 0 0 255) (set-bitmap-pixel b 9 1 40)
  (let ((p (%pack-bits b)))
    (check (list (aref p 1) (aref p 2) (length (aref p 3))) '(10 2 4))
    (check (map 'list #'char-code (aref p 3)) '(128 0 0 64))))

;; none is built at boot; asked for, one is built and then kept
(check (assoc '(nil . nil) *large-fonts* :test #'equal) nil)
(let ((f (large-font)))
  (check (font-name f) "10x18 variable")
  (check (font-line-height f) 22)
  (check (font-baseline f) 14)
  (check (eq f (large-font)) t)
  ;; text is exactly twice as wide as in 5x9
  (check (string-width "Document Examiner" f) (* 2 (string-width "Document Examiner" *font-variable*)))
  ;; and drawn: "H" in 10x18 has four times the ink of 5x9, and Scale2x
  ;; fills the four inside corners where the bar meets the uprights
  (let ((ink (lambda (font)
               (let ((b (make-bitmap 40 30)) (n 0))
                 (draw-string "H" 2 2 font alu-ior b)
                 (dotimes (y 30) (dotimes (x 40) (when (/= 0 (%bitmap-pixel b x y)) (setq n (1+ n)))))
                 n))))
    (check (+ 4 (* 4 (funcall ink *font-variable*))) (funcall ink f))))

(check (font-name (large-font :bold t)) "10x18 variable bold")
(check (font-name (large-font :fixed t)) "10x18")
(check (string-width "iiii" (large-font :fixed t)) (string-width "MMMM" (large-font :fixed t)))
(check (> (string-width "Lisp" (large-font :bold t)) (string-width "Lisp" (large-font))) t)
(check (length *large-fonts*) 3)

(report "fonts")
