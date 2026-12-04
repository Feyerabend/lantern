;;; -*- Mode: Lisp -*-
;;; geometry.lisp — S-Geometry: shapes in three dimensions on the colour screen.
;;;
;;; After S-Geometry, the modelling program of the Symbolics Graphics
;;; Division (mid 1980s), one of its S-Products with S-Paint, S-Render and
;;; S-Dynamics. Its models went on to S-Render to be rendered and to
;;; S-Dynamics to be animated. This is a small reconstruction, not the
;;; original: a few solid shapes on a ground, seen through a camera that
;;; turns about them, drawn as wire frames, with hidden lines taken away, or
;;; shaded in the colours of the colour map, after the period's brochures
;;; (https://www.bitsavers.org/pdf/symbolics/).
;;;
;;;   (s-geometry)          open the modelling window, or select it
;;;
;;; The panel on the left adds shapes (Cube, Pyramid, Cylinder, Cone,
;;; Sphere, Torus) and picks the view (Wire, Hidden, Shaded) and the colour.
;;; Mouse-L on a shape selects it, and dragged it moves it over the ground;
;;; dragged anywhere else it turns the view. The commands below change the
;;; selected shape (Bigger, Smaller, Taller, Flatter, Turn, Delete), move
;;; the camera (Nearer, Farther), set the view spinning (Spin), clear the
;;; ground (Clear) and download the model as a Wavefront .obj file (Save).
;;;
;;; Faces are drawn far ones first (the painter's algorithm), the faces
;;; turned away from the camera left out, so a nearer face covers a farther
;;; one; a face is shaded by how squarely it faces a lamp above and to the
;;; left of the camera.

;;; ---- colours: a ramp of shades for each -------------------------------------------

(defvar *geo-colors*
  '((:red 204 40 40) (:orange 240 150 30) (:yellow 236 206 56) (:green 50 160 80)
    (:blue 60 110 210) (:magenta 160 50 130) (:white 226 226 232)))

(defvar *geo-ramps* nil)                  ; ((color . ramp) ...), ten inks, dark to light

(defun geo-ramp (color)
  (or (cdr (assoc color *geo-ramps*))
      (let* ((c (cdr (assoc color *geo-colors*)))
             (dark (mapcar (lambda (v) (%quotient v 5)) c))
             (light (mapcar (lambda (v) (+ v (%quotient (- 255 v) 3))) c))
             (r (make-color-ramp 10 (list dark c light))))
        (push (cons color r) *geo-ramps*)
        r)))

;; the colour itself, for lines and the palette
(defun geo-color-ink (color) (aref (geo-ramp color) 6))

;;; ---- vectors: lists of three floats -------------------------------------------------

(defun geo-v (x y z) (list (float x) (float y) (float z)))
(defun geo-sub (a b) (list (- (first a) (first b)) (- (second a) (second b)) (- (third a) (third b))))
(defun geo-dot (a b) (+ (* (first a) (first b)) (* (second a) (second b)) (* (third a) (third b))))
(defun geo-length (a) (sqrt (geo-dot a a)))

;; the normal of a face, VERTICES a vector, FACE a list of their indices, by
;; Newell's method: it points out of the side the face goes round anticlockwise
(defun geo-face-normal (vertices face)
  (let ((nx 0.0) (ny 0.0) (nz 0.0))
    (do ((f face (cdr f))) ((null f))
      (let ((a (aref vertices (car f))) (b (aref vertices (if (cdr f) (cadr f) (car face)))))
        (setq nx (+ nx (* (- (second a) (second b)) (+ (third a) (third b))))
              ny (+ ny (* (- (third a) (third b)) (+ (first a) (first b))))
              nz (+ nz (* (- (first a) (first b)) (+ (second a) (second b)))))))
    (list nx ny nz)))

(defun geo-face-centre (vertices face)
  (let ((x 0.0) (y 0.0) (z 0.0) (n (length face)))
    (dolist (i face) (let ((v (aref vertices i))) (setq x (+ x (first v)) y (+ y (second v)) z (+ z (third v)))))
    (list (/ x n) (/ y n) (/ z n))))

;;; ---- the shapes ---------------------------------------------------------------------

;; A mesh is (vertices faces edges): a vector of points, the faces as lists
;; of vertex numbers going round anticlockwise seen from outside, and the
;; edges as (i . j), i < j. A shape stands on the ground, y = 0, about one
;; unit across and high.

(defvar *geo-shapes* '((:cube "Cube") (:pyramid "Pyramid") (:cylinder "Cylinder")
                       (:cone "Cone") (:sphere "Sphere") (:torus "Torus")))
(defvar *geo-meshes* nil)

(defun geo-ring (n r y)
  (let ((l nil))
    (dotimes (i n) (let ((a (/ (* 2 pi i) n))) (push (geo-v (* r (cos a)) y (* r (sin a))) l)))
    (nreverse l)))

(defun geo-range (from n) (let ((l nil)) (dotimes (i n) (push (+ from i) l)) (nreverse l)))

;; FACES turned so they go round anticlockwise from outside: INSIDE gives a
;; point inside the shape near the centre of a face
(defun geo-orient (vertices faces inside)
  (mapcar (lambda (f)
            (let ((c (geo-face-centre vertices f)))
              (if (< (geo-dot (geo-face-normal vertices f) (geo-sub c (funcall inside c))) 0) (reverse f) f)))
          faces))

(defun geo-edges (faces)
  (let ((edges nil))
    (dolist (f faces)
      (do ((l f (cdr l))) ((null l))
        (let* ((a (car l)) (b (if (cdr l) (cadr l) (car f))) (e (cons (min a b) (max a b))))
          (unless (member e edges :test #'equal) (push e edges)))))
    (nreverse edges)))

(defun geo-make-mesh (vertex-list faces inside)
  (let* ((v (coerce vertex-list 'vector)) (f (geo-orient v faces inside)))
    (list v f (geo-edges f))))

(defun geo-build-mesh (shape)
  (let ((n 16))
    (flet ((centre (y) (let ((p (geo-v 0 y 0))) (lambda (c) c p))))
      (case shape
        (:cube
         (geo-make-mesh (let ((l nil))
                          (dotimes (i 8) (push (geo-v (if (= 1 (logand i 1)) 0.5 -0.5) (if (= 2 (logand i 2)) 1 0)
                                                      (if (= 4 (logand i 4)) 0.5 -0.5))
                                               l))
                          (nreverse l))
                        '((0 1 3 2) (4 5 7 6) (0 2 6 4) (1 3 7 5) (0 1 5 4) (2 3 7 6))
                        (centre 0.5)))
        (:pyramid
         (geo-make-mesh (list (geo-v -0.5 0 -0.5) (geo-v 0.5 0 -0.5) (geo-v 0.5 0 0.5) (geo-v -0.5 0 0.5) (geo-v 0 1 0))
                        '((0 1 2 3) (0 1 4) (1 2 4) (2 3 4) (3 0 4))
                        (centre 0.3)))
        (:cylinder
         (geo-make-mesh (append (geo-ring n 0.5 0) (geo-ring n 0.5 1))
                        (append (mapcar (lambda (i) (list i (rem (1+ i) n) (+ n (rem (1+ i) n)) (+ n i))) (geo-range 0 n))
                                (list (geo-range 0 n) (geo-range n n)))
                        (centre 0.5)))
        (:cone
         (geo-make-mesh (append (geo-ring n 0.5 0) (list (geo-v 0 1 0)))
                        (append (mapcar (lambda (i) (list i (rem (1+ i) n) n)) (geo-range 0 n))
                                (list (geo-range 0 n)))
                        (centre 0.3)))
        (:sphere
         (let* ((m 8) (vs (list (geo-v 0 0 0))) (faces nil) (north (1+ (* n (1- m)))))
           (do ((j 1 (1+ j))) ((= j m))
             (let ((phi (/ (* pi j) m)))
               (setq vs (append vs (geo-ring n (* 0.5 (sin phi)) (- 0.5 (* 0.5 (cos phi))))))))
           (setq vs (append vs (list (geo-v 0 1 0))))
           (flet ((at (j i) (+ 1 (* n (1- j)) (rem i n))))
             (dotimes (i n)
               (push (list 0 (at 1 i) (at 1 (1+ i))) faces)
               (push (list north (at (1- m) i) (at (1- m) (1+ i))) faces)
               (do ((j 1 (1+ j))) ((= j (1- m)))
                 (push (list (at j i) (at j (1+ i)) (at (1+ j) (1+ i)) (at (1+ j) i)) faces))))
           (geo-make-mesh vs (nreverse faces) (centre 0.5))))
        (:torus
         (let ((big 0.4) (small 0.15) (k 8) (vs nil) (faces nil))
           (dotimes (i n)
             (let ((a (/ (* 2 pi i) n)))
               (dotimes (j k)
                 (let* ((b (/ (* 2 pi j) k)) (d (+ big (* small (cos b)))))
                   (push (geo-v (* d (cos a)) (+ small (* small (sin b))) (* d (sin a))) vs)))))
           (flet ((at (i j) (+ (* k (rem i n)) (rem j k))))
             (dotimes (i n)
               (dotimes (j k)
                 (push (list (at i j) (at (1+ i) j) (at (1+ i) (1+ j)) (at i (1+ j))) faces))))
           ;; inside a face of the torus: the middle of the tube nearest it
           (geo-make-mesh (nreverse vs) (nreverse faces)
                          (lambda (c) (let ((r (max 0.001 (sqrt (+ (* (first c) (first c)) (* (third c) (third c)))))))
                                        (geo-v (/ (* big (first c)) r) small (/ (* big (third c)) r)))))))
        (t (error "No such shape:" shape))))))

(defun geo-mesh (shape)
  (or (cdr (assoc shape *geo-meshes*))
      (let ((m (geo-build-mesh shape))) (push (cons shape m) *geo-meshes*) m)))

;;; ---- the objects on the ground ---------------------------------------------------

(defclass geo-object ()
  ((shape :initarg :shape :accessor geo-shape)
   (x :initarg :x :initform 0.0 :accessor geo-x)
   (z :initarg :z :initform 0.0 :accessor geo-z)
   (size :initarg :size :initform 1.0 :accessor geo-size)
   (height :initarg :height :initform 1.0 :accessor geo-height)   ; times the size, upwards
   (turn :initarg :turn :initform 0.0 :accessor geo-turn)         ; radians about the vertical
   (color :initarg :color :initform :blue :accessor geo-color)))

(defmethod print-object ((o geo-object) stream)
  (format stream "#<~(~A ~A~)>" (geo-color o) (geo-shape o)))

;; the object's vertices where it stands
(defun geo-world-vertices (o)
  (let* ((vs (first (geo-mesh (geo-shape o)))) (n (length vs)) (out (make-vector n nil))
         (c (cos (geo-turn o))) (s (sin (geo-turn o))) (size (geo-size o))
         (h (* size (geo-height o))) (ox (geo-x o)) (oz (geo-z o)))
    (dotimes (i n)
      (let* ((v (aref vs i)) (x (* size (first v))) (z (* size (third v))))
        (setf (aref out i) (list (+ ox (- (* x c) (* z s))) (* h (second v)) (+ oz (* x s) (* z c))))))
    out))

;;; ---- the window ---------------------------------------------------------------------

(defclass geometry-window (label-mixin border-mixin window)
  ((objects :initform nil :accessor geo-objects)
   (selected :initform nil :accessor geo-selected)
   (view :initform :shaded :accessor geo-view)              ; :wire, :hidden or :shaded
   (color :initform :blue :accessor geo-current-color)
   (yaw :initform 0.6 :accessor geo-yaw)                    ; the camera, about the target
   (pitch :initform 0.45 :accessor geo-pitch)
   (distance :initform 7.0 :accessor geo-distance)
   (spin :initform nil :accessor geo-spin)
   (drag :initform nil :accessor geo-drag)                  ; (:turn x y) or (:move x y) while dragging
   (faces :initform nil :accessor geo-faces)                ; ((object . points) ...) as drawn, last on top
   (hits :initform nil :accessor geo-hits)
   (message :initform "" :accessor geo-message)
   (back :initform nil :accessor geo-back)))

(defconstant geo-panel-width 100)
(defconstant geo-near 0.3)

(defun geo-view-rect (w)
  (let ((r (window-inside w)))
    (list (+ (first r) geo-panel-width 2) (second r)
          (max 10 (- (third r) geo-panel-width 2)) (max 10 (- (fourth r) 13)))))

;;; ---- the camera -----------------------------------------------------------------------

;; The camera looks at a point above the middle of the ground from DISTANCE
;; away, turned YAW about the vertical and PITCH down. A point seen by it is
;; (screen-x screen-y depth): DEPTH is how far in front of the camera it is.
;; The camera is #(cos-yaw sin-yaw cos-pitch sin-pitch distance focal centre-x centre-y).

(defun geo-camera (w)
  (let ((r (geo-view-rect w)))
    (vector (cos (geo-yaw w)) (sin (geo-yaw w)) (cos (geo-pitch w)) (sin (geo-pitch w))
          (geo-distance w) (* 1.3 (min (third r) (fourth r)))
          (+ (first r) (%quotient (third r) 2)) (+ (second r) (%quotient (fourth r) 2)))))

;; P in the camera's frame: (x y z), the camera at (0 0 distance) looking down -z
(defun geo-eye (cam p)
  (let* ((x (first p)) (y (- (second p) 0.6)) (z (third p))
         (c (aref cam 0)) (s (aref cam 1)) (cp (aref cam 2)) (sp (aref cam 3))
         (x1 (- (* x c) (* z s))) (z1 (+ (* x s) (* z c))))
    (list x1 (- (* y cp) (* z1 sp)) (+ (* y sp) (* z1 cp)))))

;; a point in the camera's frame on the screen: (sx sy depth)
(defun geo-screen (cam e)
  (let* ((depth (- (aref cam 4) (third e))) (k (/ (aref cam 5) (max depth 0.001))))
    (list (+ (aref cam 6) (round (* k (first e)))) (- (aref cam 7) (round (* k (second e)))) depth)))

;; a line from A to B, both in the camera's frame, cut where it passes behind the camera
(defun geo-line (cam a b thickness ink bitmap)
  (let ((da (- (aref cam 4) (third a))) (db (- (aref cam 4) (third b))))
    (unless (and (< da geo-near) (< db geo-near))
      (flet ((cut (p q dp dq)                 ; the point on P-Q at depth geo-near
               (let ((f (/ (- geo-near dp) (- dq dp))))
                 (list (+ (first p) (* f (- (first q) (first p))))
                       (+ (second p) (* f (- (second q) (second p))))
                       (+ (third p) (* f (- (third q) (third p))))))))
        (when (< da geo-near) (setq a (cut a b da db)))
        (when (< db geo-near) (setq b (cut b a db da)))
        (let ((sa (geo-screen cam a)) (sb (geo-screen cam b)))
          (draw-line (first sa) (second sa) (first sb) (second sb) thickness alu-seta ink bitmap))))))

;;; ---- drawing the scene ------------------------------------------------------------------

;; a convex polygon, POINTS ((x y) ...), filled in INK, inside the rectangle CLIP
;; (the row by row loop is in the kernel: %FILL-POLYGON, kernel/gprims.c)
(defun geo-fill-polygon (points ink bitmap clip)
  (%fill-polygon points ink bitmap (first clip) (second clip) (third clip) (fourth clip)))

(defun geo-outline (points thickness ink bitmap)
  (do ((l points (cdr l))) ((null l))
    (let ((p (car l)) (q (if (cdr l) (cadr l) (car points))))
      (draw-line (first p) (second p) (first q) (second q) thickness alu-seta ink bitmap))))

(defvar *geo-lamp* (let ((l (geo-v -0.45 0.6 0.66))) (mapcar (lambda (v) (/ v (geo-length l))) l)))

;; the faces that look towards the camera: ((depth object points shade) ...)
(defun geo-visible-faces (w cam)
  (let ((out nil))
    (dolist (o (geo-objects w))
      (let* ((mesh (geo-mesh (geo-shape o)))
             (world (geo-world-vertices o)) (n (length world))
             (eye (make-vector n nil)) (screen (make-vector n nil)))
        (dotimes (i n)
          (setf (aref eye i) (geo-eye cam (aref world i))
                (aref screen i) (geo-screen cam (aref eye i))))
        (dolist (f (second mesh))
          (when (every (lambda (i) (> (third (aref screen i)) geo-near)) f)
            (let* ((normal (geo-face-normal eye f))
                   (v (aref eye (first f)))
                   (to-camera (list (- (first v)) (- (second v)) (- (aref cam 4) (third v)))))
              (when (> (geo-dot normal to-camera) 0)
                (let* ((len (max 1e-9 (geo-length normal)))
                       (light (max 0.0 (/ (geo-dot normal *geo-lamp*) len)))
                       (depth 0.0))
                  (dolist (i f) (setq depth (+ depth (third (aref screen i)))))
                  (push (list (/ depth (length f)) o
                              (mapcar (lambda (i) (let ((s (aref screen i))) (list (first s) (second s)))) f)
                              (+ 0.22 (* 0.78 light)))
                        out))))))))
    (sort out #'> :key #'first)))

(defun geo-draw-ground (cam bitmap)
  (let ((ink (ink :light-grey)))
    (do ((i -6 (1+ i))) ((> i 6))
      (let ((u (* 0.5 i)))
        (geo-line cam (geo-eye cam (geo-v u 0 -3)) (geo-eye cam (geo-v u 0 3)) 1 ink bitmap)
        (geo-line cam (geo-eye cam (geo-v -3 0 u)) (geo-eye cam (geo-v 3 0 u)) 1 ink bitmap)))))

(defun geo-draw-scene (w bitmap)
  (let* ((cam (geo-camera w)) (clip (geo-view-rect w)) (faces (geo-visible-faces w cam)) (drawn nil))
    (draw-rectangle (first clip) (second clip) (third clip) (fourth clip) alu-seta 0 bitmap)
    (geo-draw-ground cam bitmap)
    (case (geo-view w)
      (:wire
       (dolist (o (geo-objects w))
         (let* ((world (geo-world-vertices o)) (ink (geo-color-ink (geo-color o)))
                (thick (if (eq o (geo-selected w)) 2 1)))
           (dolist (e (third (geo-mesh (geo-shape o))))
             (geo-line cam (geo-eye cam (aref world (car e))) (geo-eye cam (aref world (cdr e))) thick ink bitmap)))))
      (t
       (dolist (f faces)
         (let* ((o (second f)) (points (third f)) (ramp (geo-ramp (geo-color o))))
           (if (eq (geo-view w) :hidden)
               (progn (geo-fill-polygon points 0 bitmap clip)
                      (geo-outline points 1 (if (eq o (geo-selected w)) 255 (aref ramp 6)) bitmap))
               (progn (geo-fill-polygon points (ramp-ink ramp (fourth f)) bitmap clip)
                      (when (eq o (geo-selected w)) (geo-outline points 1 255 bitmap))))))))
    (dolist (f faces) (push (cons (second f) (third f)) drawn))
    (setf (geo-faces w) (nreverse drawn))))

;;; ---- picking, moving and turning ----------------------------------------------------------

(defun geo-inside-p (x y points)
  (let ((plus nil) (minus nil))
    (do ((l points (cdr l))) ((null l))
      (let* ((p (car l)) (q (if (cdr l) (cadr l) (car points)))
             (c (- (* (- (first q) (first p)) (- y (second p))) (* (- (second q) (second p)) (- x (first p))))))
        (cond ((> c 0) (setq plus t)) ((< c 0) (setq minus t)))))
    (not (and plus minus))))

;; the object drawn at X, Y on top
(defun geo-object-at (w x y)
  (let ((hit nil))
    (dolist (f (geo-faces w)) (when (geo-inside-p x y (cdr f)) (setq hit (car f))))
    hit))

(defun geo-in-view-p (w x y)
  (let ((r (geo-view-rect w)))
    (and (< -1 (- x (first r)) (third r)) (< -1 (- y (second r)) (fourth r)))))

(defun geo-down (w x y)
  (let ((o (geo-object-at w x y)))
    (setf (geo-selected w) o (geo-message w) "")
    (when o (setf (geo-current-color w) (geo-color o)))
    (setf (geo-drag w) (list (if o :move :turn) x y))))

(defun geo-move (w x y)
  (let ((d (geo-drag w)))
    (when d
      (let ((dx (- x (second d))) (dy (- y (third d))))
        (if (eq (first d) :turn)
            (setf (geo-yaw w) (+ (geo-yaw w) (* 0.01 dx))
                  (geo-pitch w) (max 0.05 (min 1.45 (+ (geo-pitch w) (* 0.01 dy)))))
            ;; the selected object, over the ground: across the screen, and away from the camera
            (let* ((o (geo-selected w)) (cam (geo-camera w))
                   (k (/ (geo-distance w) (aref cam 5)))
                   (across (* dx k)) (away (/ (* dy k) (max 0.3 (aref cam 3)))))
              (setf (geo-x o) (max -3.0 (min 3.0 (+ (geo-x o) (* across (aref cam 0)) (* away (aref cam 1)))))
                    (geo-z o) (max -3.0 (min 3.0 (+ (geo-z o) (- (* away (aref cam 0)) (* across (aref cam 1)))))))))
        (setf (geo-drag w) (list (first d) x y))))))

(defun geo-up (w x y) (geo-move w x y) (setf (geo-drag w) nil))

;;; ---- the commands ------------------------------------------------------------------------

;; a place on the ground no other object stands on
(defun geo-free-place (w)
  (or (dolist (p '((0 0) (1.5 0) (-1.5 0) (0 1.5) (0 -1.5) (1.5 1.5) (-1.5 -1.5) (1.5 -1.5) (-1.5 1.5)
                   (3 0) (-3 0) (0 3) (0 -3)))
        (unless (some (lambda (o) (< (+ (abs (- (geo-x o) (first p))) (abs (- (geo-z o) (second p)))) 1.0))
                      (geo-objects w))
          (return p)))
      (list (- (random 5) 2) (- (random 5) 2))))

(defun geo-add (w shape &rest options)
  (let* ((p (geo-free-place w))
         (o (apply #'make-instance 'geo-object :shape shape :x (float (first p)) :z (float (second p))
                   (append options (list :color (geo-current-color w))))))
    (setf (geo-objects w) (append (geo-objects w) (list o)) (geo-selected w) o)
    o))

(defvar *geo-commands*
  '((:bigger "Bigger") (:smaller "Smaller") (:taller "Taller") (:flatter "Flatter")
    (:turn "Turn") (:delete "Delete") (:nearer "Nearer") (:farther "Farther")
    (:spin "Spin") (:clear "Clear") (:save "Save")))

(defun geo-command (w command)
  (let ((o (geo-selected w)))
    (if (and (member command '(:bigger :smaller :taller :flatter :turn :delete)) (null o))
        (setf (geo-message w) "Select a shape first: click on it.")
        (case command
          (:bigger (setf (geo-size o) (min 3.0 (* (geo-size o) 1.25))))
          (:smaller (setf (geo-size o) (max 0.2 (/ (geo-size o) 1.25))))
          (:taller (setf (geo-height o) (min 4.0 (* (geo-height o) 1.25))))
          (:flatter (setf (geo-height o) (max 0.2 (/ (geo-height o) 1.25))))
          (:turn (setf (geo-turn o) (+ (geo-turn o) (/ pi 12))))
          (:delete (setf (geo-objects w) (remove o (geo-objects w)) (geo-selected w) nil))
          (:nearer (setf (geo-distance w) (max 3.0 (/ (geo-distance w) 1.2))))
          (:farther (setf (geo-distance w) (min 20.0 (* (geo-distance w) 1.2))))
          (:spin (setf (geo-spin w) (not (geo-spin w))))
          (:clear (setf (geo-objects w) nil (geo-selected w) nil))
          (:save (geo-save w))))))

;;; ---- saving: a Wavefront .obj file --------------------------------------------------------

(defun geo-number (x) (let ((n (/ (round (* x 10000)) 10000.0))) (princ-to-string n)))

(defun geo-obj-text (w)
  (with-output-to-string (s)
    (format s "# S-Geometry, Lantern~%")
    (let ((base 1) (i 0))
      (dolist (o (geo-objects w))
        (let ((world (geo-world-vertices o)))
          (format s "o ~(~A~)-~A~%" (geo-shape o) (setq i (1+ i)))
          (dotimes (k (length world))
            (let ((v (aref world k)))
              (format s "v ~A ~A ~A~%" (geo-number (first v)) (geo-number (second v)) (geo-number (third v)))))
          (dolist (f (second (geo-mesh (geo-shape o))))
            (princ "f" s)
            (dolist (k f) (format s " ~A" (+ base k)))
            (terpri s))
          (setq base (+ base (length world))))))))

(defun geo-save (w)
  (setf (geo-message w)
        (handler-case (progn (host-file 4 "model.obj" (geo-obj-text w)) "Downloaded model.obj")
          (error (c) (string-append "Could not save: " (condition-message c))))))

;;; ---- the panel ---------------------------------------------------------------------------

(defun geo-hit (w x y)
  (find-if (lambda (h) (and (>= x (first h)) (< x (+ (first h) (third h)))
                            (>= y (second h)) (< y (+ (second h) (fourth h)))))
           (geo-hits w)))

(defun geo-click (w x y)
  (let ((h (geo-hit w x y)))
    (when h
      (let ((a (nthcdr 4 h)))
        (setf (geo-message w) "")
        (case (first a)
          (:add (geo-add w (second a)))
          (:view (setf (geo-view w) (second a)))
          (:color (setf (geo-current-color w) (second a))
                  (when (geo-selected w) (setf (geo-color (geo-selected w)) (second a))))
          (:command (geo-command w (second a))))))))

(defmethod window-click ((w geometry-window) button x y)
  (when (= button 0)
    (if (geo-in-view-p w x y)
        (progn (add-window-input w (list :down x y)) :track)
        (progn (add-window-input w (list :click x y)) nil))))

(defmethod window-track ((w geometry-window) x y) (add-window-input w (list :move x y)))
(defmethod window-release ((w geometry-window) button x y) (add-window-input w (list :up x y)))

(defmethod mouse-documentation ((w geometry-window) x y)
  (let ((h (geo-hit w x y)))
    (cond (h (let ((a (nthcdr 4 h)))
               (case (first a)
                 (:add (string-append "Mouse-L: add a " (string-downcase (second (assoc (second a) *geo-shapes*))) "."))
                 (:view (case (second a)
                          (:wire "Mouse-L: show every edge.")
                          (:hidden "Mouse-L: show the edges in front.")
                          (t "Mouse-L: show the faces shaded.")))
                 (:color "Mouse-L: this colour, for the selected shape and the next.")
                 (:command (case (second a)
                             (:turn "Mouse-L: turn the selected shape 15 degrees.")
                             ((:nearer :farther) "Mouse-L: move the camera.")
                             (:spin "Mouse-L: start or stop turning the view.")
                             (:clear "Mouse-L: take every shape away.")
                             (:save "Mouse-L: download the model as a .obj file.")
                             (t "Mouse-L: change the selected shape.")))
                 (t ""))))
          ((geo-in-view-p w x y)
           (if (geo-object-at w x y)
               "Mouse-L: select this shape; dragged, move it over the ground."
               "Mouse-L, dragged: turn the view.  Shapes are added from the left."))
          (t "S-Geometry: shapes, views and colours are on the left."))))

;;; ---- drawing the window -------------------------------------------------------------------

(defun geo-draw (w)
  (let* ((r (window-inside w)) (vr (geo-view-rect w)) (f *font-variable*) (hits nil)
         (bw (- geo-panel-width 6)))
    (unless (and (geo-back w) (= (bitmap-width (geo-back w)) (window-width w))
                 (= (bitmap-height (geo-back w)) (window-height w)))
      (setf (geo-back w) (make-bitmap (window-width w) (window-height w))))
    (let ((b (geo-back w)) (x0 (+ (first r) 3)) (y (+ (second r) 3)))
      ;; the scene first: what is drawn past its edges is cleared again
      (geo-draw-scene w b)
      (draw-rectangle (first r) (second r) (- (first vr) (first r)) (fourth r) alu-seta 0 b)
      (draw-rectangle (first r) (+ (second vr) (fourth vr)) (third r)
                      (- (+ (second r) (fourth r)) (second vr) (fourth vr)) alu-seta 0 b)
      (flet ((hit (x yy wd ht action) (push (list* x yy wd ht action) hits))
             (item (label yy on)
               (draw-string label (+ x0 3) yy f alu-ior b)
               (when on (draw-rectangle x0 yy bw 11 alu-xor 255 b))))
        ;; the shapes
        (dolist (s *geo-shapes*)
          (item (second s) y nil)
          (hit x0 y bw 11 (list :add (first s)))
          (setq y (+ y 11)))
        (draw-line x0 (+ y 2) (+ x0 bw) (+ y 2) 1 alu-seta 136 b)
        (setq y (+ y 5))
        ;; the views
        (dolist (v '((:wire "Wire") (:hidden "Hidden") (:shaded "Shaded")))
          (item (second v) y (eq (first v) (geo-view w)))
          (hit x0 y bw 11 (list :view (first v)))
          (setq y (+ y 11)))
        (setq y (+ y 5))
        ;; the colours, four to a row
        (let ((i 0))
          (dolist (c *geo-colors*)
            (let* ((x (+ x0 (* 21 (rem i 4)))) (yy (+ y (* 14 (%quotient i 4))))
                   (on (eq (first c) (geo-current-color w))))
              (draw-rectangle (1+ x) (1+ yy) 18 11 alu-seta (geo-color-ink (first c)) b)
              (draw-frame x yy 20 13 1 alu-seta (if on 255 136) b)
              (when on (draw-frame (1- x) (1- yy) 22 15 1 alu-seta 255 b))
              (hit x yy 20 13 (list :color (first c))))
            (setq i (1+ i)))
          (setq y (+ y (* 14 (%quotient (+ i 3) 4)) 4)))
        ;; the commands, two to a row
        (let ((i 0) (half (%quotient (- bw 2) 2)))
          (dolist (c *geo-commands*)
            (let ((x (+ x0 (* (+ half 2) (rem i 2)))) (yy (+ y (* 15 (%quotient i 2)))))
              (draw-frame x yy half 13 1 alu-seta 255 b)
              (draw-string (second c) (+ x 3) (+ yy 1) f alu-ior b)
              (when (and (eq (first c) :spin) (geo-spin w)) (draw-rectangle x yy half 13 alu-xor 255 b))
              (hit x yy half 13 (list :command (first c))))
            (setq i (1+ i)))))
      (draw-line (- (first vr) 1) (second r) (- (first vr) 1) (+ (second vr) (fourth vr)) 1 alu-seta 255 b)
      ;; the line at the bottom
      (let ((yb (+ (second vr) (fourth vr))) (o (geo-selected w)) (n (length (geo-objects w))))
        (draw-line (first r) yb (+ (first r) (third r) -1) yb 1 alu-seta 255 b)
        (draw-string (string-append (princ-to-string n) (if (= n 1) " shape" " shapes")
                                    (if o (format nil ", the ~(~A ~A~) selected" (geo-color o) (geo-shape o)) "")
                                    "   " (geo-message w))
                     (+ (first r) 4) (+ yb 2) f alu-ior b))
      (bitblt alu-seta (third r) (fourth r) b (first r) (second r) (window-bitmap w) (first r) (second r))
      (setf (geo-hits w) hits)
      (window-changed w))))

(defmethod draw-contents ((w geometry-window))
  (let ((b (geo-back w)) (r (window-inside w)))
    (if (and b (= (bitmap-width b) (window-width w)) (= (bitmap-height b) (window-height w)))
        (bitblt alu-seta (third r) (fourth r) b (first r) (second r) (window-bitmap w) (first r) (second r))
        (add-window-input w '(:redraw)))))

(defconstant geo-spin-speed 0.0008)        ; radians a millisecond: a turn in eight seconds

(defun geo-loop (w)
  (geo-draw w)
  (let ((then nil))
  (loop
    ;; spinning, the view turns by the time since the last frame, however long it took
    (if (geo-spin w)
        (let ((now (progn (process-sleep 20 "Spin") (get-internal-real-time))))
          (when (and then (not (window-input w)))
            (setf (geo-yaw w) (+ (geo-yaw w) (* geo-spin-speed (min 200 (- now then))))))
          (setq then now))
        (progn (setq then nil)
               (process-wait "Tyi" (lambda () (or (window-input w) (geo-spin w))))))
    (loop
      (let ((e (and (window-input w) (take-window-input w))))
        (unless e (return))
        (when (consp e)
          (case (first e)
            (:down (geo-down w (second e) (third e)))
            (:move (geo-move w (second e) (third e)))
            (:up (geo-up w (second e) (third e)))
            (:click (geo-click w (second e) (third e)))))))
    (geo-draw w))))

(defmethod window-process-function ((w geometry-window)) #'geo-loop)

(defun find-geometry-window () (find-if (lambda (w) (typep w 'geometry-window)) *windows*))

;; open S-Geometry, or select it
(defun s-geometry ()
  (let ((w (find-geometry-window)))
    (if w
        (select-window w)
        (let* ((width (min (- (%screen-width) 16) 720)) (height (min (- (desktop-height) 12) 500)))
          (setq w (make-instance 'geometry-window :label "S-Geometry"
                                 :x (max 0 (%quotient (- (%screen-width) width) 2)) :y 6
                                 :width width :height height))
          (geo-example w)
          (add-window w)))
    t))

;; the S-Geometry edition (geometry.html): the colour screen, and the window over most of it
(defun s-geometry-edition ()
  (set-color-scheme :color)
  (let ((w (make-instance 'geometry-window :label "S-Geometry" :x 0 :y 0
                          :width (%screen-width) :height (desktop-height))))
    (geo-example w)
    (add-window w)))

;; a few shapes to start with
(defun geo-example (w)
  (flet ((put (shape color x z &rest options)
           (let ((o (apply #'make-instance 'geo-object :shape shape :color color :x (float x) :z (float z) options)))
             (setf (geo-objects w) (append (geo-objects w) (list o))))))
    (put :cube :red -1.4 -0.6 :turn 0.3)
    (put :sphere :blue 0.2 -1.2 :size 1.2)
    (put :cone :yellow 1.6 -0.2 :height 1.6)
    (put :cylinder :green -0.6 1.2 :size 0.8 :height 1.3)
    (put :torus :magenta 1.2 1.4 :size 1.4)
    (put :pyramid :orange -2.4 1.0 :turn 0.5)
    (setf (geo-selected w) nil)
    t))
