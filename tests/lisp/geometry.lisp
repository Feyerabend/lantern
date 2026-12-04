;;; geometry.lisp — tests for S-Geometry (world/geometry.lisp): the meshes,
;;; the camera, the faces drawn, picking, moving, the commands and the .obj.

(check (product-loaded-p (find-product :geometry)) nil)
(load-product :geometry)
(check (fboundp 'geo-mesh) t)

(defun near-p (a b) (< (abs (- a b)) 1e-6))

;;; the meshes: closed, every face turned outwards
(defun mesh-ok-p (shape)
  (let* ((m (geo-mesh shape)) (vs (first m)) (faces (second m)) (edges (third m))
         (euler (+ (- (length vs) (length edges)) (length faces))))
    (list (length vs) (length faces) euler
          ;; every edge is on two faces: the mesh is closed
          (every (lambda (e)
                   (= 2 (count-if (lambda (f) (and (member (car e) f) (member (cdr e) f)
                                                  (let ((i (position (car e) f)) (j (position (cdr e) f)))
                                                    (or (= 1 (abs (- i j))) (= (abs (- i j)) (1- (length f)))))))
                                  faces)))
                 edges))))

(check (mesh-ok-p :cube) '(8 6 2 t))
(check (mesh-ok-p :pyramid) '(5 5 2 t))
(check (mesh-ok-p :cylinder) '(32 18 2 t))
(check (mesh-ok-p :cone) '(17 17 2 t))
(check (mesh-ok-p :sphere) '(114 128 2 t))
(check (mesh-ok-p :torus) '(128 128 0 t))                  ; a torus has a hole: Euler 0

;; outwards: from the centre of a convex shape to a face is along its normal
(dolist (shape '(:cube :pyramid :cylinder :cone :sphere))
  (let* ((m (geo-mesh shape)) (vs (first m)) (centre (geo-v 0 0.4 0)))
    (check (list shape (every (lambda (f) (> (geo-dot (geo-face-normal vs f)
                                                      (geo-sub (geo-face-centre vs f) centre)) 0))
                              (second m)))
           (list shape t))))

;; the cube's top faces up, its bottom down
(let* ((m (geo-mesh :cube)) (vs (first m)))
  (check (mapcar (lambda (f) (round (second (geo-face-normal vs f))))
                 (remove-if-not (lambda (f) (every (lambda (i) (= (second (aref vs (first f))) (second (aref vs i)))) f))
                                (second m)))
         '(-2 2)))                                    ; Newell's normal: twice the area

;; the shapes stand on the ground, about one unit high
(dolist (shape '(:cube :pyramid :cylinder :cone :sphere))
  (let ((ys (map 'list #'second (first (geo-mesh shape)))))
    (check (list shape (near-p (reduce #'min ys) 0.0) (near-p (reduce #'max ys) 1.0)) (list shape t t))))

;;; the kernel's polygon fill: a square, a triangle, and the clip
(let ((b (make-bitmap 40 40)))
  (defun count-ink (ink) (let ((n 0)) (dotimes (y 40) (dotimes (x 40) (when (= (%bitmap-pixel b x y) ink) (setq n (1+ n))))) n))
  (geo-fill-polygon '((10 10) (19 10) (19 19) (10 19)) 3 b '(0 0 40 40))
  (check (count-ink 3) 100)
  (geo-fill-polygon '((0 0) (20 0) (0 20)) 4 b '(0 0 40 40))
  (check (< 200 (count-ink 4) 240) t)
  (geo-fill-polygon '((-10 -10) (60 -10) (60 60) (-10 60)) 5 b '(30 30 5 100))
  (check (count-ink 5) 50))

;;; an object where it stands: size, height, turn, place
(let* ((o (make-instance 'geo-object :shape :cube :x 2.0 :z -1.0 :size 2.0 :height 1.5 :turn (/ pi 2)))
       (vs (geo-world-vertices o)))
  (check (length vs) 8)
  (check (near-p (reduce #'max (map 'list #'second vs)) 3.0) t)  ; 2 x 1.5 high
  (check (near-p (reduce #'min (map 'list #'first vs)) 1.0) t)   ; 2 across, round x = 2
  (check (near-p (reduce #'max (map 'list #'third vs)) 0.0) t))

;;; the window, without a process: the camera and the scene
(defvar *g* (make-instance 'geometry-window :label "S-Geometry" :x 0 :y 0 :width 600 :height 400))
(defvar *gb* (make-bitmap 600 400))

;; the camera sees the target in the middle of the view
(let* ((cam (geo-camera *g*)) (s (geo-screen cam (geo-eye cam (geo-v 0 0.6 0)))))
  (check (list (first s) (second s)) (list (aref cam 6) (aref cam 7)))
  (check (near-p (third s) (geo-distance *g*)) t))
;; something nearer the camera is larger
(let* ((cam (geo-camera *g*))
       (far (geo-screen cam (geo-eye cam (geo-v 1 0.6 -2))))
       (near (geo-screen cam (geo-eye cam (geo-v 1 0.6 2)))))
  (check (< (third near) (third far)) t))

;; one cube: three faces seen from above and the side, three hidden
(setf (geo-objects *g*) (list (make-instance 'geo-object :shape :cube :color :red)))
(check (length (geo-visible-faces *g* (geo-camera *g*))) 3)
;; from straight in front and nearly level, below the top: only the front
(setf (geo-yaw *g*) 0.0 (geo-pitch *g*) 0.05)
(check (length (geo-visible-faces *g* (geo-camera *g*))) 1)
(setf (geo-yaw *g*) 0.6 (geo-pitch *g*) 0.45)

;; shaded: the cube is drawn in shades of red, and its faces are not all one shade
(defun inks-in (b)
  (let ((seen nil)) (dotimes (y (bitmap-height b)) (dotimes (x (bitmap-width b)) (pushnew (%bitmap-pixel b x y) seen))) seen))
(geo-draw-scene *g* *gb*)
(let ((reds (intersection (inks-in *gb*) (coerce (geo-ramp :red) 'list))))
  (check (>= (length reds) 2) t))
(check (length (geo-faces *g*)) 3)

;; picking: the cube is in the middle of the view, nothing in a corner
(let ((vr (geo-view-rect *g*)) (cam (geo-camera *g*)))
  (check (geo-object-at *g* (aref cam 6) (+ (aref cam 7) 10)) (first (geo-objects *g*)))
  (check (geo-object-at *g* (+ (first vr) 2) (+ (second vr) 2)) nil))

;; the hidden view: faces filled with paper, edges in the colour
(setf (geo-view *g*) :hidden)
(geo-draw-scene *g* *gb*)
(check (and (member (geo-color-ink :red) (inks-in *gb*)) t) t)
(check (member (aref (geo-ramp :red) 2) (inks-in *gb*)) nil)
;; the wire view: every edge, the hidden ones too
(setf (geo-view *g*) :wire)
(geo-draw-scene *g* *gb*)
(check (and (member (geo-color-ink :red) (inks-in *gb*)) t) t)
(setf (geo-view *g*) :shaded)

;; a sphere in front hides part of a cube behind it, and the nearer is drawn last
(setf (geo-objects *g*) (list (make-instance 'geo-object :shape :cube :color :red :x -1.0 :z -1.0)
                              (make-instance 'geo-object :shape :sphere :color :blue :x 0.0 :z 0.5)))
(let ((faces (geo-visible-faces *g* (geo-camera *g*))))
  (check (eq (second (car (last faces))) (second (geo-objects *g*))) t)
  (check (>= (first (first faces)) (first (car (last faces)))) t))

;;; dragging: on a shape it moves the shape, elsewhere it turns the view
(setf (geo-objects *g*) (list (make-instance 'geo-object :shape :cube :color :red)))
(geo-draw-scene *g* *gb*)
(let* ((cam (geo-camera *g*)) (x (aref cam 6)) (y (+ (aref cam 7) 10)) (o (first (geo-objects *g*))))
  (geo-down *g* x y)
  (check (geo-selected *g*) o)
  (geo-up *g* (+ x 50) y)
  (check (> (geo-x o) 0.3) t)                     ; to the right: +x, turned a little by the yaw
  (check (geo-drag *g*) nil)
  ;; down the screen: towards the camera
  (geo-draw-scene *g* *gb*)
  (let ((before (geo-eye cam (list (geo-x o) 0.0 (geo-z o)))))
    (geo-down *g* (+ x 50) (+ y 5))
    (check (geo-selected *g*) o)
    (geo-up *g* (+ x 50) (+ y 45))
    (check (> (third (geo-eye cam (list (geo-x o) 0.0 (geo-z o)))) (+ 0.3 (third before))) t)))
(let ((vr (geo-view-rect *g*)) (yaw (geo-yaw *g*)) (pitch (geo-pitch *g*)))
  (geo-down *g* (+ (first vr) 5) (+ (second vr) 5))
  (check (geo-selected *g*) nil)
  (geo-up *g* (+ (first vr) 105) (+ (second vr) 1005))
  (check (near-p (geo-yaw *g*) (+ yaw 1.0)) t)
  (check (geo-pitch *g*) 1.45)                    ; no further than nearly straight down
  (setf (geo-yaw *g*) yaw (geo-pitch *g*) pitch))

;;; the commands
(setf (geo-objects *g*) nil (geo-selected *g*) nil (geo-current-color *g*) :green)
(geo-command *g* :bigger)
(check (geo-message *g*) "Select a shape first: click on it.")
(let ((a (geo-add *g* :cone)) (b (geo-add *g* :torus)))
  (check (geo-selected *g*) b)
  (check (geo-color a) :green)
  (check (< 0.9 (+ (abs (- (geo-x a) (geo-x b))) (abs (- (geo-z a) (geo-z b))))) t)   ; not on top of each other
  (geo-command *g* :bigger) (geo-command *g* :taller) (geo-command *g* :turn)
  (check (list (geo-size b) (geo-height b) (near-p (geo-turn b) (/ pi 12))) '(1.25 1.25 t))
  (geo-command *g* :smaller) (geo-command *g* :flatter)
  (check (list (geo-size b) (geo-height b)) '(1.0 1.0))
  (geo-command *g* :delete)
  (check (geo-objects *g*) (list a))
  (check (geo-selected *g*) nil))
(let ((d (geo-distance *g*)))
  (geo-command *g* :nearer)
  (check (< (geo-distance *g*) d) t)
  (geo-command *g* :farther)
  (check (near-p (geo-distance *g*) d) t))
(geo-command *g* :spin)
(check (geo-spin *g*) t)
(geo-command *g* :spin)
(geo-command *g* :clear)
(check (geo-objects *g*) nil)

;;; the panel: the hits are where they are drawn
(geo-example *g*)
(check (length (geo-objects *g*)) 6)
(setf (window-bitmap *g*) (make-bitmap 600 400))
(geo-draw *g*)
(let ((h (find '(:add :sphere) (geo-hits *g*) :key (lambda (h) (nthcdr 4 h)) :test #'equal)))
  (geo-click *g* (1+ (first h)) (1+ (second h)))
  (check (geo-shape (geo-selected *g*)) :sphere)
  (check (length (geo-objects *g*)) 7))
(let ((h (find '(:color :yellow) (geo-hits *g*) :key (lambda (h) (nthcdr 4 h)) :test #'equal)))
  (geo-click *g* (1+ (first h)) (1+ (second h)))
  (check (geo-color (geo-selected *g*)) :yellow))
(let ((h (find '(:view :wire) (geo-hits *g*) :key (lambda (h) (nthcdr 4 h)) :test #'equal)))
  (geo-click *g* (1+ (first h)) (1+ (second h)))
  (check (geo-view *g*) :wire))

;;; the .obj file: a vertex line for each vertex, a face line for each face
(setf (geo-objects *g*) (list (make-instance 'geo-object :shape :cube) (make-instance 'geo-object :shape :pyramid :x 2.0)))
(let* ((text (geo-obj-text *g*)) (lines nil) (start 0))
  (dotimes (i (length text))
    (when (char= (char text i) #\Newline) (push (subseq text start i) lines) (setq start (1+ i))))
  (setq lines (nreverse lines))
  (check (count-if (lambda (l) (and (> (length l) 1) (string= (subseq l 0 2) "v "))) lines) 13)
  (check (count-if (lambda (l) (and (> (length l) 1) (string= (subseq l 0 2) "f "))) lines) 11)
  (check (find "o pyramid-2" lines :test #'string=) "o pyramid-2")
  (check (car (last lines)) "f 13 9 12"))

(report "geometry")
