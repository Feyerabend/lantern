;;; -*- Mode: Lisp -*-
;;; notebook.lisp — the Notebook: documents of cells, after Mathematica's
;;; notebooks (1988).
;;;
;;; A notebook is a list of cells. A Lisp cell holds forms; Shift-Return (or
;;; c-Return) evaluates them in the world, as the Listener would, and keeps
;;; what they printed and the value of the last one under the cell. A
;;; Macsyma cell holds lines of Macsyma, each ended by ; (or $, not to show
;;; it), and its results are drawn as formulas, plots as graphs. A text
;;; cell holds prose: a line starting "# " is a heading. A cell is edited as
;;; in Zmacs, with the same keys (world/editor.lisp's EDITING-MIXIN): the
;;; cell being edited is the buffer.
;;;
;;; Some values are drawn rather than printed: a box (world/boxes.lisp),
;;; such as (plot #'sin 0 10) gives; a Macsyma expression; a KEE instrument,
;;; or a list of them, live on their slots: a slider dragged puts the value.
;;; The values shown are presentations, as in the Listener: Mouse-L on one
;;; inspects it (on a part of a formula, puts it into the cell), Mouse-R
;;; offers the commands for it.
;;;
;;; A notebook is saved as a .lisp file, where the files of the world are
;;; kept, so it loads as Lisp too: text cells and outputs are comments.
;;;
;;;   ;;;; CELL TEXT
;;;   ;; # Squares
;;;   ;;;; CELL LISP 1
;;;   (defun square (x) (* x x))
;;;   ;;;; OUTPUT
;;;   ;; => SQUARE
;;;   ;;;; CELL MACSYMA 2
;;;   ;; integrate(x^2, x);
;;;   ;;;; OUTPUT
;;;   ;; => x^3/3
;;;
;;;   (notebook)                 open the Notebook, or select it
;;;   (notebook "squares.lisp")  open a saved notebook
;;;   Shift-Return  evaluate the cell and go to the next   c-X c-S  save
;;;   m-X           a command: New Cell, Text Cell, Evaluate All, Open ...

;;; ---- cells and notebooks ------------------------------------------------------------

(defclass nb-cell ()
  ((kind :initarg :kind :initform :lisp :accessor cell-kind)     ; :lisp, :macsyma or :text
   (buffer :initarg :buffer :accessor cell-buffer)               ; an editor buffer, not in *BUFFERS*
   (output :initform nil :accessor cell-output)                  ; ((style . line) ...): :print, :value, :error;
                                                                 ; (:graphic . nb-graphic), drawn
   (presented :initform nil :accessor cell-presented)            ; ((entry start end object id) ...) in value lines
   (number :initform nil :accessor cell-number)                  ; In n, once evaluated
   (values :initform nil :accessor cell-values)))                ; the values of the last form

(defmethod print-object ((c nb-cell) stream)
  (format stream "#<~A cell ~S>" (case (cell-kind c) (:text "Text") (:macsyma "Macsyma") (t "Lisp"))
          (short-printed (cell-text c) 24)))

(defun nb-buffer (lines)
  (let ((b (vector :buffer "cell" nil 0 0 0 0 nil nil nil nil)))     ; as MAKE-BUFFER, unlisted
    (set-buffer-lines b (or lines (list "")))
    b))

(defun make-cell (&optional (kind :lisp) (text ""))
  (make-instance 'nb-cell :kind kind :buffer (nb-buffer (split-lines text))))

(defun cell-text (c) (buffer-text (cell-buffer c)))

(defclass notebook ()
  ((name :initarg :name :initform "untitled.lisp" :accessor notebook-name)   ; its file
   (cells :initarg :cells :initform nil :accessor notebook-cells)
   (count :initform 0 :accessor notebook-count)              ; the last In number given
   (modified :initform nil :accessor notebook-changed)))    ; besides the cells' own edits

(defmethod print-object ((nb notebook) stream)
  (format stream "#<Notebook ~A, ~A cells>" (notebook-name nb) (length (notebook-cells nb))))

(defun make-notebook (&optional (name "untitled.lisp") cells)
  (make-instance 'notebook :name name :cells (or cells (list (make-cell)))))

(defun notebook-modified-p (nb)
  (or (notebook-changed nb) (some (lambda (c) (buf-modified (cell-buffer c))) (notebook-cells nb))))

(defun notebook-saved (nb)
  (setf (notebook-changed nb) nil)
  (dolist (c (notebook-cells nb)) (setf (buf-modified (cell-buffer c)) nil)))

;;; ---- evaluating a cell ----------------------------------------------------------------

(defvar *nb-max-output* 200)          ; lines kept under a cell
(defvar *nb-max-value* 2000)          ; characters of a printed value

(defun nb-condition-text (c)
  (let ((s (string-append (if (eq (condition-type c) 'error) ""
                                          (string-append (prin1-to-string (condition-type c)) ": "))
                          (condition-message c))))
    (dolist (i (condition-irritants c) s) (setq s (string-append s " " (prin1-to-string i))))))

(defun nb-clip (s n) (if (> (length s) n) (string-append (substring s 0 n) " ...") s))

;;; Values drawn, not printed: an NB-GRAPHIC under the cell. KIND is :box (a
;;; box, drawn as it is), :macsyma (an expression, drawn as a formula when
;;; the notebook's window lays it out, so that its parts are presentations
;;; in that window) or :instruments (a list of KEE instruments). TEXT is what
;;; the file keeps of it.
(defstruct nb-graphic kind object text box)

(defun nb-instrument-p (x) (and (find-class 'instrument nil) (typep x 'instrument)))

(defun nb-graphic-for (v)
  (cond ((box-p v)
         (make-nb-graphic :kind :box :object v :box v
                          :text (format nil "#<Box ~Ax~A>" (box-width v) (box-height v))))
        ((and (fboundp 'macsyma-expression-p) (macsyma-expression-p v))
         (make-nb-graphic :kind :macsyma :object (macsyma-form v) :text (macsyma-string (macsyma-form v))))
        ((nb-instrument-p v)
         (make-nb-graphic :kind :instruments :object (list v) :text (prin1-to-string v)))
        ((and (consp v) (proper-list-p v) (every #'nb-instrument-p v))
         (make-nb-graphic :kind :instruments :object v :text (nb-clip (prin1-to-string v) *nb-max-value*)))))

;; OBJECT printed as the Listener presents it: => the text, and the
;; places of OBJECT and its parts in it, ((start end object) ...)
(defun nb-present-string (object)
  (let ((out (make-string-output-stream)) (pos 0) (ranges nil))
    (labels ((put (s) (write-string s out) (setq pos (+ pos (length s))))
             (walk (x depth)
               (let ((start pos))
                 (cond ((and (consp x) (< depth 6) (proper-list-p x)
                             (not (and (eq (car x) 'quote) (consp (cdr x)) (null (cddr x)))))
                        (put "(")
                        (let ((first t))
                          (dolist (e x)
                            (unless first (put " "))
                            (setq first nil)
                            (when (> pos *nb-max-value*) (put "...") (return))
                            (walk e (1+ depth))))
                        (put ")"))
                       ((and (vectorp x) (not (stringp x)) (not (tagged-vector-p x)) (not (%array-header-p x)) (< depth 6))
                        (put "#(")
                        (dotimes (i (length x))
                          (when (> i 0) (put " "))
                          (when (> pos *nb-max-value*) (put "...") (return))
                          (walk (aref x i) (1+ depth)))
                        (put ")"))
                       (t (put (prin1-to-string x))))
                 (push (list start pos x) ranges))))
      (walk object 0)
      (values (get-output-stream-string out) ranges))))

;; the output lines of value V, ((:value . line) ...), and their
;; presentations pushed on CELL's
(defun nb-value-lines (v cell)
  (let ((g (nb-graphic-for v)))
    (if g
        (list (cons :graphic g))
        (multiple-value-bind (text ranges) (nb-present-string v)
          (let ((clipped (nb-clip text *nb-max-value*)) (base 0) (lines nil))
            (dolist (l (split-lines clipped))
              (let ((entry (cons :value l)) (end (+ base (length l))))
                (dolist (r ranges)
                  (let ((s (max (first r) base)) (e (min (second r) end (length text))))
                    (when (< s e)
                      (push (list entry (- s base) (- e base) (third r) r) (cell-presented cell)))))
                (push entry lines)
                (setq base (1+ end))))
            (nreverse lines))))))

;; the statements of Macsyma TEXT: ((string . shown) ...), each ended by ; or $
(defun nb-statements (text)
  (let ((r nil) (start 0))
    (dotimes (i (length text))
      (when (memq (aref text i) '(#\; #\$))
        (push (cons (substring text start (1+ i)) (eq (aref text i) #\;)) r)
        (setq start (1+ i))))
    (when (> (length (string-trim '(#\Space #\Newline #\Tab) (substring text start))) 0)
      (push (cons (substring text start) t) r))
    (remove-if (lambda (st) (= (length (string-trim '(#\Space #\Newline #\Tab #\; #\$) (car st))) 0))
               (nreverse r))))

;; Evaluate CELL's forms in order, in the world (a Macsyma cell's
;; statements, in Macsyma); keep what they print and the values of the
;; last, or the error that stopped them. => the values (of a Macsyma cell,
;; the results shown)
(defun evaluate-cell (cell &optional nb)
  (when (and (memq (cell-kind cell) '(:lisp :macsyma))
             (> (length (string-trim '(#\Space #\Newline) (cell-text cell))) 0))
    (when (eq (cell-kind cell) :macsyma) (load-product :macsyma))
    (let* ((pieces nil) (bol t) (results nil) (failure nil) (text (cell-text cell)) (pos 0)
           (macsyma (eq (cell-kind cell) :macsyma))
           (out (make-stream (lambda (s string)
                               (when (> (length string) 0)
                                 (push string pieces)
                                 (setq bol (eq (aref string (1- (length string))) #\Newline))))
                             (lambda (s) (unless bol (push *newline-string* pieces) (setq bol t))))))
      (when nb (setf (notebook-count nb) (1+ (notebook-count nb)) (cell-number cell) (notebook-count nb)))
      (let ((finished nil))
        (unwind-protect                          ; Abort (F1) throws past: say so under the cell
            (progn
              (handler-case
                  (let ((*standard-output* out)
                        (*standard-input* (make-input-stream "" (lambda () (error "A cell cannot read input")))))
                    (if macsyma
                        (dolist (st (nb-statements text))
                          (let ((r (macsyma-eval (car st))))
                            (when (and r (cdr st)) (setq results (append results (list r))))))
                        (loop
                          (let ((r (%read-from-string text pos)))
                            (unless (consp r) (return nil))
                            (setq results (multiple-value-list (eval (car r))) pos (cdr r))))))
                (error (c) (setq failure c)))
              (setq finished t))
          (unless finished
            (setf (cell-output cell) (list (cons :error "Aborted")) (cell-values cell) nil (cell-presented cell) nil))))
      (setf (cell-presented cell) nil)
      (let ((lines nil))
        (dolist (l (split-lines (apply #'string-append (reverse pieces)))) (push (cons :print l) lines))
        (when (and lines (= (length (cdr (first lines))) 0)) (pop lines))     ; the last newline
        (setq lines (reverse lines))                                         ; and those before the first,
        (loop (if (and lines (= (length (cdr (first lines))) 0)) (pop lines) (return)))   ; as from PRINT
        (setq lines (reverse lines))
        (cond (macsyma                                                       ; the results before any error
               (dolist (r results)
                 (push (cons :graphic (make-nb-graphic :kind :macsyma :object r :text (macsyma-string r))) lines))
               (when failure (push (cons :error (nb-condition-text failure)) lines)))
              (failure (push (cons :error (nb-condition-text failure)) lines))
              ((and results (eq (car results) '%no-value)))
              (t (setq *** ** ** * * (car results) /// // // / / results)
                 (dolist (v results)
                   (dolist (l (nb-value-lines v cell)) (push l lines)))))
        (setq lines (nreverse lines))
        (when (> (length lines) *nb-max-output*)
          (setq lines (append (subseq lines 0 *nb-max-output*)
                              (list (cons :print (format nil "... ~A more lines" (- (length lines) *nb-max-output*)))))))
        (setf (cell-output cell) lines (cell-values cell) (if (and failure (not macsyma)) nil results))
        (when nb (setf (notebook-changed nb) t))
        (if (and failure (not macsyma)) nil results)))))

(defun evaluate-notebook (nb)
  (dolist (c (notebook-cells nb)) (evaluate-cell c nb))
  nb)

;;; ---- the file: a .lisp file whose comments are the text and the outputs --------------------

(defun nb-prefix-p (prefix s) (and (>= (length s) (length prefix)) (string= (substring s 0 (length prefix)) prefix)))

(defun notebook-text (nb)
  (let ((lines (list ";;; -*- Mode: Lisp; Notebook: t -*-"
                     ";;; A Lantern notebook: (notebook \"name.lisp\") opens it. Cells follow the"
                     ";;; \";;;; CELL\" lines; text and outputs are comments."
                     "")))
    (dolist (c (notebook-cells nb))
      (flet ((commented (text) (mapcar (lambda (l) (if (= (length l) 0) ";;" (string-append ";; " l))) (split-lines text))))
        (if (eq (cell-kind c) :text)
            (setq lines (append lines (list ";;;; CELL TEXT") (commented (cell-text c))))
            (let ((kind (if (eq (cell-kind c) :macsyma) "MACSYMA" "LISP")))
              ;; a Macsyma cell's lines are comments too, so the file still loads as Lisp
              (setq lines (append lines (list (if (cell-number c) (format nil ";;;; CELL ~A ~A" kind (cell-number c))
                                                  (string-append ";;;; CELL " kind)))
                                  (if (eq (cell-kind c) :macsyma) (commented (cell-text c)) (split-lines (cell-text c)))))
              (when (cell-output c)
                (setq lines (append lines (list ";;;; OUTPUT")
                                    (mapcar (lambda (o)
                                              (case (car o)
                                                (:value (string-append ";; => " (cdr o)))
                                                (:graphic (string-append ";; => " (nb-graphic-text (cdr o))))
                                                (:error (string-append ";; >> " (cdr o)))
                                                (t (string-append ";; " (cdr o)))))
                                            (cell-output c))))))))
      (setq lines (append lines (list ""))))
    (let ((s "") (first t))
      (dolist (l lines s) (setq s (if first l (string-append s *newline-string* l)) first nil)))))

;; the text of a notebook file => a notebook named NAME
(defun notebook-from-text (text &optional (name "untitled.lisp"))
  (let ((cells nil) (cell nil) (body nil) (output nil) (in-output nil) (count 0))
    (flet ((finish ()
             (when cell
               (loop (if (and body (= (length (string-trim " " (first body))) 0)) (pop body) (return)))
               (setf (cell-buffer cell) (nb-buffer (reverse body)))
               (loop (if (and output (= (length (cdr (first output))) 0)) (pop output) (return)))
               (setf (cell-output cell) (reverse output))
               (push cell cells))
             (setq cell nil body nil output nil in-output nil))
           (uncomment (l) (cond ((nb-prefix-p ";; " l) (substring l 3)) ((nb-prefix-p ";;" l) (substring l 2)) (t l))))
      (dolist (l (split-lines text))
        (cond ((nb-prefix-p ";;;; CELL" l)
               (finish)
               (setq cell (make-cell (cond ((string-search "TEXT" l) :text) ((string-search "MACSYMA" l) :macsyma) (t :lisp))))
               (let ((n (ignore-errors (car (%read-from-string l (if (eq (cell-kind cell) :macsyma) 17 14))))))
                 (when (and (integerp n) (not (string-search "TEXT" l)))
                   (setf (cell-number cell) n) (setq count (max count n)))))
              ((and cell (nb-prefix-p ";;;; OUTPUT" l)) (setq in-output t))
              ((null cell) nil)                                            ; the header
              (in-output
               (push (cond ((nb-prefix-p ";; => " l) (cons :value (substring l 6)))
                           ((nb-prefix-p ";; >> " l) (cons :error (substring l 6)))
                           (t (cons :print (uncomment l))))
                     output))
              ((memq (cell-kind cell) '(:text :macsyma)) (push (uncomment l) body))
              (t (push l body))))
      (finish))
    (let ((nb (make-notebook name (nreverse cells))))
      (setf (notebook-count nb) count)
      (notebook-saved nb)
      nb)))

(defun notebook-file-p (text) (and (string-search "Notebook: t" (substring text 0 (min 80 (length text)))) t))

;; a file name the host will take, and not one of the world's own files
(defun nb-check-name (name)
  (unless (lisp-name-p name) (setq name (string-append name ".lisp")))
  (setq name (string-downcase name))
  (when (member name (world-file-names) :test #'string=)
    (error (string-append name " is one of the world's own files: choose another name")))
  (dotimes (i (- (length name) 5))
    (let ((ch (aref name i)))
      (unless (or (alpha-char-p ch) (digit-char-p ch) (memq ch '(#\- #\_)))
        (error "A notebook's name has letters, digits, - and _ only:" name))))
  name)

(defun save-notebook (nb &optional name)
  (when name (setf (notebook-name nb) (nb-check-name name)))
  (write-world-file (nb-check-name (notebook-name nb)) (notebook-text nb))
  (notebook-saved nb)
  (notebook-name nb))

(defun read-notebook (name)
  (let* ((name (if (lisp-name-p name) name (string-append name ".lisp"))) (text (read-world-file name)))
    (unless (notebook-file-p text) (error (string-append name " is not a notebook (Zmacs edits it)")))
    (notebook-from-text text name)))

;;; ---- the window ---------------------------------------------------------------------------

(defclass notebook-window (editing-mixin label-mixin border-mixin window)
  ((notebook :initarg :notebook :accessor nb-notebook)
   (current :initform 0 :accessor nb-current)            ; the index of the cell being edited
   (scroll :initform 0 :accessor nb-scroll)              ; pixels of the notebook above the window
   (layout :initform nil :accessor nb-layout)            ; ((cell top bottom input-y) ...)
   (hits :initform nil :accessor nb-hits)                ; ((x y w h . action) ...)
   (records :initform nil :accessor nb-records)          ; presentations: #(object x y w h id)
   (sliders :initform nil :accessor nb-sliders)          ; ((instrument x y w h) ...) as drawn
   (drag :initform nil :accessor nb-drag)                ; the slider being dragged
   (seen :initform 0 :accessor nb-seen)                  ; *KEE-CHANGES* when the instruments were drawn
   (back :initform nil :accessor nb-back)))

(defvar *nb-gutter* 44)                 ; In n: and Out n: to the left of the cells
(defvar *nb-buttons*
  '(("Evaluate" . :evaluate) ("Evaluate All" . :evaluate-all) ("New Cell" . :new-cell)
    ("Text/Lisp" . :toggle-kind) ("Macsyma" . :macsyma-kind) ("Delete Cell" . :delete-cell)
    ("Save" . :save) ("Open" . :open)))

(defun nb-cell (w) (nth (nb-current w) (notebook-cells (nb-notebook w))))

(defun nb-select (w i &optional at-end)
  (let* ((cells (notebook-cells (nb-notebook w))) (i (max 0 (min i (1- (length cells))))))
    (setf (nb-current w) i)
    (setf (editor-buffer w) (cell-buffer (nth i cells)))
    (if at-end (move-to w 100000 (or (editor-goal w) 0)) (move-to w 0 (or (editor-goal w) 0)))
    i))

;; where things go: the toolbar, the cells, the echo line
(defun nb-geometry (w)
  (let* ((r (window-inside w)) (lh (line-height)))
    (list :x0 (+ (first r) 4 *nb-gutter*) :right (+ (first r) (third r) -16)
          :top (+ (second r) 20) :bottom (- (+ (second r) (fourth r)) lh 4)
          :echo (- (+ (second r) (fourth r)) lh 2))))

(defun nb-cols (w) (let ((g (nb-geometry w))) (max 10 (%quotient (- (getf g :right) (getf g :x0)) (char-cell-width)))))

;; the words of S, in rows no wider than WIDTH in FONT
(defun nb-wrap (s width font)
  (let ((rows nil) (row "") (i 0) (n (length s)))
    (loop
      (when (>= i n) (return))
      (let* ((j (or (position #\Space s :start i) n)) (word (substring s i j))
             (try (if (= (length row) 0) word (string-append row " " word))))
        (if (or (<= (string-width try font) width) (= (length row) 0))
            (setq row try)
            (progn (push row rows) (setq row word)))
        (setq i (1+ j))))
    (nreverse (cons row rows))))

;; a printed line cut into rows of COLS characters
(defun nb-chop (s cols)
  (if (<= (length s) cols)
      (list s)
      (cons (substring s 0 cols) (nb-chop (substring s cols) cols))))

;;; ---- graphics under a cell ------------------------------------------------------------

(defvar *mbox-window* nil)        ; as in macsyma.lisp: the window a formula's parts are presented in

;; the graph of F, a function of a number, from LOW to HIGH: a box, which a
;; cell draws, e.g. (plot #'sin 0 10)
(defun plot (f low high &key (width 300) (height 140))
  (graph-box (lambda (x) (funcall f x)) low high nil width height))

(defvar *nb-instrument-width* 150)
(defvar *nb-instrument-height* 110)

;; where the instruments of graphic G go in WIDTH: => ((instrument dx dy w h) ...), height
(defun nb-instrument-places (g width)
  (let ((x 0) (y 0) (places nil) (iw *nb-instrument-width*) (ih *nb-instrument-height*))
    (dolist (i (nb-graphic-object g))
      (let ((w (+ (* iw (max 1 (instrument-span i))) (* 8 (1- (max 1 (instrument-span i)))))))
        (when (and (> x 0) (> (+ x w) width)) (setq x 0 y (+ y ih 8)))
        (push (list i x y w ih) places)
        (setq x (+ x w 8))))
    (values (nreverse places) (+ y ih))))

;; G's box, made for window W the first time: NIL if it cannot be drawn
(defun nb-graphic-drawing (w g)
  (when (and (eq (nb-graphic-kind g) :macsyma) (null (nb-graphic-box g)))
    (setf (nb-graphic-box g)
          (or (handler-case (let ((*mbox-window* w)) (mbox (nb-graphic-object g))) (error () nil)) :none)))
  (let ((b (nb-graphic-box g))) (if (eq b :none) nil b)))

;; how high graphic G is drawn in WIDTH, or NIL if it is to be printed instead
(defun nb-graphic-height (w g width)
  (if (eq (nb-graphic-kind g) :instruments)
      (+ 6 (nth-value 1 (nb-instrument-places g width)))
      (let ((b (nb-graphic-drawing w g))) (and b (+ (box-height b) 8)))))

;; The rows of each cell, top to bottom, from 0 at the top of the notebook:
;; ((cell top bottom input-y rows) ...), a row being (y font text style) and
;; style :input, :print, :value, :error, :text or :label; a :value row goes
;; on with (entry offset), its output line and where in it the row starts;
;; a graphic row is (y nil graphic :graphic height)
(defun nb-lay-out (w)
  (let* ((g (nb-geometry w)) (width (- (getf g :right) (getf g :x0))) (cols (nb-cols w))
         (lh (line-height)) (y 6) (out nil) (current (nb-cell w)) (big (large-font :bold t)))
    (dolist (c (notebook-cells (nb-notebook w)))
      (let ((top y) (rows nil) (input-y y) (b (cell-buffer c)))
        (if (and (eq (cell-kind c) :text) (not (eq c current)))
            (dotimes (i (buf-count b))
              (let ((l (line-text b i)))
                (cond ((nb-prefix-p "# " l)
                       (dolist (part (nb-wrap (substring l 2) width big))
                         (push (list y big part :text) rows) (setq y (+ y (font-line-height big) 2))))
                      ((= (length (string-trim " " l)) 0) (setq y (+ y (%quotient lh 2))))
                      (t (dolist (part (nb-wrap l width *font-variable*))
                           (push (list y *font-variable* part :text) rows) (setq y (+ y lh)))))))
            (progn
              (dotimes (i (buf-count b))
                (push (list y *font-fixed* (line-text b i) :input) rows) (setq y (+ y lh)))
              (when (cell-output c)
                (setq y (+ y 3))
                (dolist (o (cell-output c))
                  (let ((h (and (eq (car o) :graphic) (nb-graphic-height w (cdr o) width))) (off 0))
                    (cond (h (push (list y nil (cdr o) :graphic h) rows) (setq y (+ y h)))
                          (t (dolist (part (nb-chop (if (eq (car o) :graphic) (nb-graphic-text (cdr o)) (cdr o)) cols))
                               (push (list y (if (eq (car o) :error) *font-bold* *font-fixed*) part
                                           (if (eq (car o) :graphic) :value (car o)) o off)
                                     rows)
                               (setq off (+ off (length part)) y (+ y lh))))))))))
        (when (= y top) (setq y (+ y lh)))                                  ; an empty text cell
        (push (list c top y input-y (nreverse rows)) out)
        (setq y (+ y 8))))
    (setf (nb-layout w) (nreverse out))
    y))

;; scroll so that the cursor is in the window, and as much of its cell's
;; output under it as fits
(defun nb-show-point (w)
  (let* ((g (nb-geometry w)) (h (- (getf g :bottom) (getf g :top)))
         (e (find (nb-cell w) (nb-layout w) :key #'first)) (b (editor-buffer w)) (lh (line-height)))
    (when e
      (let ((y (+ (fourth e) (* (buf-line b) lh))))
        (cond ((< y (nb-scroll w)) (setf (nb-scroll w) (max 0 (- y lh))))
              ((> (+ y lh) (+ (nb-scroll w) h)) (setf (nb-scroll w) (+ (- y h) (* 2 lh)))))
        (when (> (third e) (+ (nb-scroll w) h))
          (setf (nb-scroll w) (max (nb-scroll w) (min (- y lh) (+ (- (third e) h) 4)))))))))

(defun nb-draw (w)
  (unless (and (nb-back w) (= (bitmap-width (nb-back w)) (window-width w))
               (= (bitmap-height (nb-back w)) (window-height w)))
    (setf (nb-back w) (make-bitmap (window-width w) (window-height w))))
  (let* ((r (window-inside w)) (b (nb-back w)) (g (nb-geometry w)) (x0 (getf g :x0))
         (top (getf g :top)) (bottom (getf g :bottom)) (right (getf g :right)) (lh (line-height))
         (nb (nb-notebook w)) (cols (nb-cols w)) (hits nil) (records nil) (sliders nil) (cw (char-cell-width)))
    (nb-lay-out w)
    (draw-rectangle (first r) (second r) (third r) (fourth r) alu-seta 0 b)
    ;; the cells
    (let ((dy (- top (nb-scroll w))))
      (dolist (e (nb-layout w))
        (let ((c (first e)) (y1 (+ dy (second e))) (y2 (+ dy (third e))))
          (when (and (< y1 bottom) (> y2 top))
            (dolist (row (fifth e))
              (let ((y (+ dy (first row))) (style (fourth row)) (s (third row)))
                (when (and (eq style :graphic) (< y bottom) (> (+ y (fifth row)) top))
                  (nb-draw-graphic w s x0 y (- right x0) b
                                   (lambda (object px py pw ph)
                                     (when (and (>= py top) (<= (+ py ph) bottom))
                                       (push (vector object px py pw ph nil) records)))
                                   (lambda (i px py pw ph)
                                     (when (and (>= py top) (<= (+ py ph) bottom))
                                       (push (list i px py pw ph) sliders)))))
                (when (and (>= y (- top lh)) (< y bottom) (not (eq style :graphic)))
                  ;; the presentations in a value's row
                  (when (and (eq style :value) (cdr (cdddr row)) (>= y top) (<= (+ y lh) bottom))
                    (let* ((entry (car (cddddr row))) (off (cadr (cddddr row))) (end (+ off (length s))))
                      (dolist (p (cell-presented c))
                        (when (eq (first p) entry)
                          (let ((s1 (max (second p) off)) (e1 (min (third p) end)))
                            (when (< s1 e1)
                              (push (vector (fourth p) (+ x0 (* cw (- s1 off))) y (* cw (- e1 s1)) lh (fifth p))
                                    records)))))))
                  (if (and (eq style :input) (> (length s) cols))
                      (progn (draw-string (substring s 0 (1- cols)) x0 (1+ y) *font-fixed* alu-ior b)
                             (draw-string "!" (+ x0 (* (1- cols) (char-cell-width))) (1+ y) *font-bold* alu-ior b))
                      (draw-string s x0 (1+ y) (second row) alu-ior b))
                  (when (eq style :print)                          ; printed output in grey
                    (draw-rectangle x0 y (- right x0) lh alu-andca 120 b)))))
            ;; In n: and Out n:, for Macsyma (cn) and (dn)
            (when (or (eq (cell-kind c) :macsyma) (and (eq (cell-kind c) :lisp) (cell-number c)))
              (let ((in (cond ((eq (cell-kind c) :lisp) (format nil "In ~A:" (cell-number c)))
                              ((cell-number c) (format nil "(c~A)" (cell-number c)))
                              (t "(c)")))
                    (o (find-if (lambda (row) (memq (fourth row) '(:value :error :graphic))) (fifth e))))
                (draw-string in (- x0 6 (string-width in *font-fixed*)) (+ y1 1) *font-fixed* alu-ior b)
                (draw-rectangle (- x0 6 (string-width in *font-fixed*)) y1 (string-width in *font-fixed*) lh alu-andca 120 b)
                (when o
                  (let ((s (cond ((eq (fourth o) :error) "Error:")
                                 ((eq (cell-kind c) :macsyma) (format nil "(d~A)" (cell-number c)))
                                 (t (format nil "Out ~A:" (cell-number c))))))
                    (draw-string s (- x0 6 (string-width s *font-fixed*)) (+ dy (first o) 1) *font-fixed* alu-ior b)
                    (draw-rectangle (- x0 6 (string-width s *font-fixed*)) (+ dy (first o)) (string-width s *font-fixed*) lh
                                    alu-andca 120 b)))))
            (when (and (not (eq (cell-kind c) :text)) (find :error (fifth e) :key #'fourth))
              (draw-rectangle (- x0 4) y1 2 (- y2 y1) alu-seta (ink :red) b))
            ;; the bracket on the right, thick for the cell being edited
            (let ((current (eq c (nb-cell w))) (bx (+ right 6)))
              (draw-line bx y1 bx (1- y2) (if current 3 1) alu-seta (if current (ink :magenta) 255) b)
              (draw-line (- bx 3) y1 bx y1 1 alu-seta (if current (ink :magenta) 255) b)
              (draw-line (- bx 3) (1- y2) bx (1- y2) 1 alu-seta (if current (ink :magenta) 255) b)
              (when (eq (cell-kind c) :text)
                (draw-line (- bx 3) (+ y1 3) (- bx 3) (- y2 4) 1 alu-seta (if current (ink :magenta) 255) b)))))))
    ;; the toolbar and the echo line, over anything that ran into them
    (draw-rectangle (first r) (second r) (third r) (- top (second r)) alu-seta 0 b)
    (draw-rectangle (first r) bottom (third r) (- (+ (second r) (fourth r)) bottom) alu-seta 0 b)
    (let ((x (+ (first r) 4)) (y (+ (second r) 3)))
      (dolist (bt *nb-buttons*)
        (let ((bw (+ 10 (string-width (car bt) *font-variable*))))
          (when (< (+ x bw) (+ (first r) (third r)))
            (draw-frame x y bw 14 1 alu-seta 255 b)
            (draw-string (car bt) (+ x 5) (+ y 2) *font-variable* alu-ior b)
            (push (list* x y bw 14 (cdr bt)) hits))
          (setq x (+ x bw 4))))
      (draw-line (first r) (- top 2) (+ (first r) (third r) -1) (- top 2) 1 alu-seta 255 b))
    (draw-line (first r) bottom (+ (first r) (third r) -1) bottom 1 alu-seta 255 b)
    (let ((echo (echo-text w))
          (status (format nil "~A~A  ~A cells" (notebook-name nb) (if (notebook-modified-p nb) " *" "")
                          (length (notebook-cells nb)))))
      (if (and (> (length echo) 0) (null (editor-minibuffer w)))
          (draw-string echo (+ (first r) 4) (1+ (getf g :echo)) *font-fixed* alu-ior b)
          (if (editor-minibuffer w)
              (draw-string echo (+ (first r) 4) (1+ (getf g :echo)) *font-fixed* alu-ior b)
              (draw-string status (+ (first r) 4) (1+ (getf g :echo)) *font-fixed* alu-ior b))))
    (setf (nb-hits w) hits (nb-records w) records (nb-sliders w) sliders)
    (when (boundp '*kee-changes*) (setf (nb-seen w) *kee-changes*))
    (bitblt alu-seta (third r) (fourth r) b (first r) (second r) (window-bitmap w) (first r) (second r))
    (window-changed w)))

;; Draw graphic G at X, Y in BITMAP, in WIDTH. REPORT is called as for
;; DRAW-BOX, for each part that is a presentation; SLIDER for each slider
(defun nb-draw-graphic (w g x y width bitmap report slider)
  (if (eq (nb-graphic-kind g) :instruments)
      (dolist (p (nb-instrument-places g width))
        (let* ((i (first p)) (old (instrument-rect i)) (ix (+ x (second p))) (iy (+ y 3 (third p))))
          (draw-instrument i bitmap ix iy (fourth p) (fifth p))
          (setf (slot-value i 'rect) old)                   ; a panel's, if it is on one too
          (if (eq (instrument-kind i) :slider)
              (funcall slider i ix iy (fourth p) (fifth p))
              (funcall report i ix iy (fourth p) (fifth p)))))
      (let ((b (nb-graphic-drawing w g)))
        (when b (draw-box b (+ x 2) (+ y 4 (box-ascent b)) bitmap report)))))

(defmethod redisplay ((w notebook-window) what) (nb-draw w))

;; the innermost presentation at X, Y
(defmethod window-presentation-at ((w notebook-window) x y)
  (let ((best nil))
    (dolist (p (nb-records w))
      (when (and (>= x (aref p 1)) (< x (+ (aref p 1) (aref p 3)))
                 (>= y (aref p 2)) (< y (+ (aref p 2) (aref p 4)))
                 (or (null best) (< (* (aref p 3) (aref p 4)) (* (aref best 3) (aref best 4)))))
        (setq best p)))
    best))

;; a value cut over rows has a piece in each: its ID says which go together
(defmethod presentation-rects ((w notebook-window) p)
  (if (aref p 5)
      (let ((rects nil))
        (dolist (q (nb-records w) rects)
          (when (eq (aref q 5) (aref p 5)) (push (list (aref q 1) (aref q 2) (aref q 3) (aref q 4)) rects))))
      (list (list (aref p 1) (aref p 2) (aref p 3) (aref p 4)))))

(defun nb-slider-at (w x y)
  (find-if (lambda (s) (and (<= (second s) x (+ (second s) (fourth s))) (<= (third s) y (+ (third s) (fifth s)))))
           (nb-sliders w)))

;; the slider S dragged to X: it puts the value, and KEE's rules run
(defun nb-slide (w i x)
  (let ((s (find i (nb-sliders w) :key #'first)))
    (when s
      (let ((old (instrument-rect i)))
        (setf (slot-value i 'rect) (cdr s))
        (unwind-protect (panel-slide nil i x) (setf (slot-value i 'rect) old))))))

;; KEE changed since the instruments were drawn
(defun nb-stale-p (w)
  (and (or (nb-sliders w) (some (lambda (p) (nb-instrument-p (aref p 0))) (nb-records w)))
       (boundp '*kee-changes*) (/= (nb-seen w) *kee-changes*)))

;; the strip charts shown note a change
(defun nb-sample (w)
  (dolist (c (notebook-cells (nb-notebook w)))
    (dolist (o (cell-output c))
      (when (and (eq (car o) :graphic) (eq (nb-graphic-kind (cdr o)) :instruments))
        (dolist (i (nb-graphic-object (cdr o)))
          (when (eq (instrument-kind i) :strip-chart) (instrument-sample i)))))))

(defmethod draw-contents ((w notebook-window))
  (let ((b (nb-back w)) (r (window-inside w)))
    (if (and b (= (bitmap-width b) (window-width w)) (= (bitmap-height b) (window-height w)))
        (bitblt alu-seta (third r) (fourth r) b (first r) (second r) (window-bitmap w) (first r) (second r))
        (add-window-input w '(:redraw)))))

(defmethod window-blinker ((w notebook-window))
  (let* ((g (nb-geometry w)) (b (editor-buffer w)) (lh (line-height)) (cw (char-cell-width)))
    (cond ((editor-minibuffer w)
           (list (+ (first (window-inside w)) 4 (* cw (length (echo-text w)))) (getf g :echo) cw lh))
          (b (let ((e (find (nb-cell w) (nb-layout w) :key #'first)))
               (when e
                 (let ((y (+ (getf g :top) (- (nb-scroll w)) (fourth e) (* (buf-line b) lh))))
                   (when (and (>= y (getf g :top)) (<= (+ y lh) (getf g :bottom)))
                     (list (+ (getf g :x0) (* cw (min (buf-col b) (1- (nb-cols w))))) y cw lh)))))))))

(defun nb-hit (w x y)
  (find-if (lambda (h) (and (<= (first h) x (+ (first h) (third h))) (<= (second h) y (+ (second h) (fourth h)))))
           (nb-hits w)))

(defmethod mouse-documentation ((w notebook-window) x y)
  (let ((h (nb-hit w x y)) (s (nb-slider-at w x y)))
    (case (if s :slider (and h (nthcdr 4 h)))
      (:slider (format nil "Mouse-L, dragged: set the ~A of ~A; the rules run." (instrument-slot (first s)) (instrument-unit (first s))))
      (:macsyma-kind "Mouse-L: make this cell a Macsyma cell, its lines ended by ;")
      (:evaluate "Mouse-L: evaluate this cell (Shift-Return).")
      (:evaluate-all "Mouse-L: evaluate every cell, top to bottom.")
      (:new-cell "Mouse-L: a new Lisp cell below this one.")
      (:toggle-kind "Mouse-L: make this cell a text cell, or a Lisp cell again.")
      (:delete-cell "Mouse-L: delete this cell.")
      (:save "Mouse-L: save the notebook (c-X c-S).")
      (:open "Mouse-L: open a notebook (c-X c-F).")
      (t "Notebook: Shift-Return evaluates a cell.  Keys as in Zmacs.  m-X: commands.  Page Up, Page Down scroll."))))

(defmethod window-click ((w notebook-window) button x y)
  (when (= button 0)
    (if (nb-slider-at w x y)
        (progn (add-window-input w (list :slide x y)) :track)
        (progn (add-window-input w (list :click x y)) nil))))

(defmethod window-track ((w notebook-window) x y) (add-window-input w (list :move x y)))
(defmethod window-release ((w notebook-window) button x y) (add-window-input w '(:up)))

;;; ---- commands ------------------------------------------------------------------------------

;; the cell and place in it at X, Y in the window: (index line col), or NIL
(defun nb-place-at (w x y)
  (let* ((g (nb-geometry w)) (dy (+ (nb-scroll w) (- y (getf g :top)))) (i 0))
    (dolist (e (nb-layout w))
      (when (and (>= dy (- (second e) 4)) (< dy (+ (third e) 4)))
        (return (list i (max 0 (%quotient (- dy (fourth e)) (line-height)))
                      (max 0 (%quotient (- x (getf g :x0)) (char-cell-width))))))
      (setq i (1+ i)))))

(defun nb-new-cell (w &optional (kind :lisp) (text ""))
  (let* ((nb (nb-notebook w)) (i (1+ (nb-current w))) (cells (notebook-cells nb)))
    (setf (notebook-cells nb) (append (subseq cells 0 i) (list (make-cell kind text)) (nthcdr i cells)))
    (setf (notebook-changed nb) t)
    (setf (editor-goal w) 0)
    (nb-select w i)))

(defun nb-delete-cell (w)
  (let* ((nb (nb-notebook w)) (i (nb-current w)) (cells (notebook-cells nb)))
    (setf (notebook-cells nb) (or (append (subseq cells 0 i) (nthcdr (1+ i) cells)) (list (make-cell))))
    (setf (notebook-changed nb) t)
    (nb-select w (min i (1- (length (notebook-cells nb)))))
    (message w "Cell deleted")))

(defun nb-set-kind (w kind)
  (let ((c (nb-cell w)))
    (setf (cell-kind c) kind (cell-output c) nil (cell-number c) nil (cell-presented c) nil)
    (setf (notebook-changed (nb-notebook w)) t)
    (message w (case kind
                 (:text "A text cell: a line starting # is a heading")
                 (:macsyma "A Macsyma cell: lines ended by ; are shown, by $ not")
                 (t "A Lisp cell")))))

;; Text/Lisp: a Lisp cell becomes text; text or Macsyma becomes Lisp
(defun nb-toggle-kind (w) (nb-set-kind w (if (eq (cell-kind (nb-cell w)) :lisp) :text :lisp)))
(defun nb-macsyma-kind (w) (nb-set-kind w :macsyma))

;; a line of Macsyma sent by a command on a formula (Differentiate, ...):
;; a Macsyma cell for it, evaluated, in place of an empty cell or after this one
(defun nb-macsyma-line (w line)
  (let ((c (nb-cell w)))
    (if (= (length (string-trim '(#\Space #\Newline) (cell-text c))) 0)
        (progn (setf (cell-kind c) :macsyma (cell-buffer c) (nb-buffer (list line)))
               (nb-select w (nb-current w) t))
        (nb-new-cell w :macsyma line))
    (nb-evaluate w nil)))

;; Shift-Return: evaluate, then go on to the next cell (a new one at the end)
(defun nb-evaluate (w &optional (go-on t))
  (let ((c (nb-cell w)))
    (unless (eq (cell-kind c) :text)
      (message w "Evaluating...")
      (nb-draw w)
      (evaluate-cell c (nb-notebook w))
      (message w ""))
    (when go-on
      (setf (editor-goal w) 0)
      (if (< (1+ (nb-current w)) (length (notebook-cells (nb-notebook w))))
          (nb-select w (1+ (nb-current w)))
          (nb-new-cell w)))))

(defun nb-evaluate-all (w)
  (message w "Evaluating all...")
  (nb-draw w)
  (evaluate-notebook (nb-notebook w))
  (message w (format nil "Evaluated ~A cells" (count :lisp (notebook-cells (nb-notebook w)) :key #'cell-kind))))

(defun nb-show (w nb)
  (setf (nb-notebook w) nb (nb-scroll w) 0 (editor-goal w) 0)
  (setf (window-label w) (string-append "Notebook: " (notebook-name nb)))
  (nb-select w 0))

(defun nb-save (w &optional ask)
  (with-file-errors w
    (let* ((nb (nb-notebook w))
           (name (if ask (read-minibuffer w "Save notebook as: " (notebook-name nb)) nil)))
      (save-notebook nb name)
      (setf (window-label w) (string-append "Notebook: " (notebook-name nb)))
      (message w (string-append "Saved " (notebook-name nb) " in "
                                (if (files-on-server-p) "notebooks/ on the file server" *file-place*))))))

(defun nb-notebook-names ()
  (let ((own (world-file-names)))
    (remove-if (lambda (n) (member n own :test #'string=)) (world-files-on-host))))

(defun nb-open (w)
  (with-file-errors w
    (let ((name (read-minibuffer w "Open notebook: " "" )))
      (when (> (length name) 0)
        (nb-show w (read-notebook name))
        (message w (string-append "Opened " (notebook-name (nb-notebook w))))))))

(defun nb-download (w)
  (with-file-errors w
    (let ((nb (nb-notebook w)))
      (host-file 4 (notebook-name nb) (notebook-text nb))
      (message w (string-append "Downloaded " (notebook-name nb))))))

(defun nb-upload (w)
  (with-file-errors w
    (let ((f (first (unpack-files (host-file 5 "")))))
      (cond ((null f) (message w "No file"))
            ((notebook-file-p (cdr f)) (nb-show w (notebook-from-text (cdr f) (car f)))
             (setf (notebook-changed (nb-notebook w)) t)
             (message w (string-append "Uploaded " (car f) "  (c-X c-S saves it)")))
            (t (message w (string-append (car f) " is not a notebook")))))))

(defvar *nb-commands*
  '(("Evaluate Cell" . nb-evaluate) ("Evaluate All" . nb-evaluate-all) ("New Cell" . nb-new-cell)
    ("Text Cell" . nb-toggle-kind) ("Lisp Cell" . nb-toggle-kind) ("Macsyma Cell" . nb-macsyma-kind)
    ("Delete Cell" . nb-delete-cell)
    ("Save Notebook" . nb-save) ("Save Notebook As" . nb-save-as) ("Open Notebook" . nb-open)
    ("List Notebooks" . nb-list) ("Download Notebook" . nb-download) ("Upload Notebook" . nb-upload)
    ("New Notebook" . nb-new-notebook)))

(defun nb-save-as (w) (nb-save w t))
(defun nb-new-notebook (w) (nb-show w (make-notebook "untitled.lisp")) (message w "A new notebook"))
(defun nb-list (w)
  (with-file-errors w
    (let ((names (nb-notebook-names)))
      (message w (if names (format nil "Notebooks: ~{~A~^, ~}" names) "No notebooks saved yet")))))

(defun nb-extended-command (w)
  (let ((name (read-choice w "Notebook command: " (mapcar #'car *nb-commands*))))
    (let ((cmd (assoc-string name *nb-commands*)))
      (cond ((null cmd) (message w "No such command"))
            ((and (string= (car cmd) "Text Cell") (eq (cell-kind (nb-cell w)) :text)) nil)
            ((and (string= (car cmd) "Lisp Cell") (eq (cell-kind (nb-cell w)) :lisp)) nil)
            ((and (string= (car cmd) "Text Cell") (eq (cell-kind (nb-cell w)) :macsyma)) (nb-set-kind w :text))
            (t (funcall (cdr cmd) w))))))

(defun nb-do (w action)
  (case action
    (:evaluate (nb-evaluate w)) (:evaluate-all (nb-evaluate-all w)) (:new-cell (nb-new-cell w))
    (:toggle-kind (nb-toggle-kind w)) (:macsyma-kind (nb-macsyma-kind w)) (:delete-cell (nb-delete-cell w))
    (:save (nb-save w)) (:open (nb-open w))))

(defun nb-page (w d)
  (let* ((g (nb-geometry w)) (h (- (getf g :bottom) (getf g :top))) (lh (line-height))
         (total (or (third (car (last (nb-layout w)))) 0)))
    (setf (nb-scroll w) (max 0 (min (max 0 (- total (%quotient h 2))) (+ (nb-scroll w) (* d (- h (* 2 lh)))))))
    :scrolled))

(defvar *nb-help*
  "Shift-Return evaluates, c-X c-S saves, c-X c-F opens, m-X a command (Tab completes); Zmacs keys edit")

;; do what event E asks; => :c-x or :altmode for a prefix, :scrolled, or anything
(defun nb-command (w e prefix)
  (if (not (vectorp e))
      (case (car e)
        (:click (let ((h (nb-hit w (second e) (third e))))
                  (if h
                      (nb-do w (nthcdr 4 h))
                      (let ((p (nb-place-at w (second e) (third e))))
                        (when p
                          (unless (= (first p) (nb-current w)) (nb-select w (first p)) (nb-lay-out w))
                          (let ((e2 (find (nb-cell w) (nb-layout w) :key #'first)))
                            (move-to w (max 0 (%quotient (- (+ (nb-scroll w) (- (third e) (getf (nb-geometry w) :top))) (fourth e2))
                                                         (line-height)))
                                     (third p))))))
                  :scrolled))
        (:slide (let ((s (nb-slider-at w (second e) (third e))))
                  (setf (nb-drag w) (and s (first s)))
                  (when s (nb-slide w (first s) (second e)))
                  :scrolled))
        (:move (when (nb-drag w) (nb-slide w (nb-drag w) (second e))) :scrolled)
        (:up (setf (nb-drag w) nil) :scrolled)
        (:kee-changed (nb-sample w) :scrolled)                  ; KEE changed: redraw the instruments
        (:insert (insert-string w (second e)) nil)              ; from Use in Macsyma
        (:eval (nb-macsyma-line w (second e)) nil)              ; from Differentiate, Integrate, ...
        (t nil))
      (let* ((code (aref e 1)) (raw (aref e 3)) (mods (logand raw bucky-bits)) (shift (/= 0 (logand raw 16)))
             (b (editor-buffer w)))
        (when (eq prefix :meta) (setq mods (logior mods mod-meta)))
        (cond
          ((eq prefix :c-x)
           (setf (editor-echo w) "")
           (cond ((ctrl-key-p code mods #\s) (nb-save w))
                 ((ctrl-key-p code mods #\w) (nb-save w t))
                 ((ctrl-key-p code mods #\f) (nb-open w))
                 (t (message w "c-X: not a Notebook command"))))
          ((and (= code key-return) (or shift (= mods mod-control))) (setf (editor-echo w) "") (nb-evaluate w))
          ((and (= code key-return) (= mods mod-meta)) (nb-evaluate w nil))
          ((ctrl-key-p code mods #\x) :c-x)
          ((and (= mods mod-meta) (= code 120)) (setf (editor-echo w) "") (nb-extended-command w))
          ((= code key-help) (message w *nb-help*))
          ((= code key-page-down) (nb-page w 1))
          ((= code key-page-up) (nb-page w -1))
          ((and (= mods mod-control) (= code 118)) (nb-page w 1))                   ; c-V
          ((and (= mods mod-meta) (= code 118)) (nb-page w -1))                     ; m-V
          ((or (and (= mods mod-meta) (= code 46)) (and (= mods mod-control) (= code 46)))
           (message w "m-. finds definitions in Zmacs"))
          ;; up and down go on into the next cell
          ((and (or (and (= mods 0) (= code key-up)) (ctrl-key-p code mods #\p)) (= (buf-line b) 0) (> (nb-current w) 0))
           (unless (memq (editor-last w) '(next-line previous-line)) (setf (editor-goal w) (buf-col b)))
           (nb-select w (1- (nb-current w)) t))
          ((and (or (and (= mods 0) (= code key-down)) (ctrl-key-p code mods #\n)) (= (1+ (buf-line b)) (buf-count b))
                (< (1+ (nb-current w)) (length (notebook-cells (nb-notebook w)))))
           (unless (memq (editor-last w) '(next-line previous-line)) (setf (editor-goal w) (buf-col b)))
           (nb-select w (1+ (nb-current w))))
          (t (editor-command w e (if (eq prefix :meta) nil prefix)))))))

(defun notebook-loop (w)
  (unless (nb-notebook w) (nb-show w (make-notebook)))
  (unless (editor-buffer w) (nb-select w (nb-current w)))
  (let ((*package* *package*)
        (*standard-output* (make-stream (lambda (s string)
                                          (setf (editor-echo w) (string-append (editor-echo w) (car (last (split-lines string))))))
                                        (lambda (s) (setf (editor-echo w) ""))
                                        w))
        (prefix nil))
    (nb-draw w)
    (loop
      (let* ((e (progn (process-wait "Tyi" (lambda () (or (window-input w) (nb-stale-p w))))
                       (if (window-input w) (take-window-input w) '(:kee-changed))))
             (what (catch :editor-quit
                     (let* ((done nil) (r (catch :abort (prog1 (nb-command w e prefix) (setq done t)))))
                       (unless done (message w "[Abort]"))                ; Abort (F1) threw past it
                       r))))
        (setq prefix (if (memq what '(:c-x :altmode)) (if (eq what :altmode) :meta what) nil))
        (setf (editor-last w) (command-symbol e))
        (when (eq what :c-x) (message w "c-X-"))
        (when (eq what :altmode) (message w "Meta-"))
        (unless (eq what :scrolled) (nb-lay-out w) (nb-show-point w))
        (unless (window-input w) (nb-draw w))))))         ; more to do first: a slider dragged, keys typed ahead

(defmethod window-process-function ((w notebook-window)) #'notebook-loop)

(defmethod window-reshaped ((w notebook-window)) (add-window-input w '(:redraw)))

(defun find-notebook-window () (find-if (lambda (w) (typep w 'notebook-window)) *windows*))

;; open the Notebook, or select it; with NAME, open that notebook in it
(defun notebook (&optional name)
  (let ((w (find-notebook-window)))
    (if w
        (select-window w)
        (let* ((width (min (- (%screen-width) 16) 720)) (height (min (- (desktop-height) 12) 560)))
          (setq w (make-instance 'notebook-window :label "Notebook: untitled.lisp" :notebook (make-notebook)
                                 :x (max 0 (%quotient (- (%screen-width) width) 2)) :y 6
                                 :width width :height height))
          (add-window w)))
    (when name
      (let ((nb (read-notebook name)))
        (nb-show w nb)
        (add-window-input w '(:redraw))))
    w))

;;; ---- the example, and the edition --------------------------------------------------------

(defun example-notebook ()
  (let ((nb (make-notebook "squares.lisp"
                           (list (make-cell :text "# A notebook
A notebook is cells. A Lisp cell is evaluated with Shift-Return, and what it prints and its value stay under it. This is a text cell: Mouse-L on it to edit it, and on Text/Lisp to make it a Lisp cell.")
                                 (make-cell :lisp "(defun square (x) (* x x))")
                                 (make-cell :lisp "(mapcar #'square '(1 2 3 4 5 6 7 8 9 10))")
                                 (make-cell :text "Output printed by a cell is kept with it, in grey, above the value:")
                                 (make-cell :lisp "(dolist (n '(10 100 1000))
  (format t \"~A squared is ~A~%\" n (square n)))
(square 12345678901234567890)")
                                 (make-cell :text "An error stops the cell, and is shown under it rather than in the debugger:")
                                 (make-cell :lisp "(square 'seven)")
                                 (make-cell :text "# Formulas, graphs and instruments
A Macsyma cell's results are formulas. Mouse-L on a part puts it into the cell being edited; Mouse-R differentiates or integrates it.")
                                 (make-cell :macsyma "integrate(x^2*sin(x), x);
plot2d(sin(x)/x, [x, -10, 10]);")
                                 (make-cell :text "A value can be a picture: PLOT graphs a Lisp function, and KEE's instruments show a slot. Drag the slider.")
                                 (make-cell :lisp "(plot (lambda (x) (* x (sin x))) 0 20)")
                                 (make-cell :lisp "(create-kb 'kitchen)
(create-unit 'oven)
(add-own-slot 'oven 'temperature :values '(180))
(list (make-instrument :slider 'oven 'temperature :max 300 :label \"Set\")
      (make-instrument :dial 'oven 'temperature :max 300)
      (make-instrument :thermometer 'oven 'temperature :max 300))")
                                 (make-cell :lisp "")))))
    (evaluate-notebook nb)
    (notebook-saved nb)
    nb))

;; the Notebook edition (notebook.html): the example notebook, over the screen
(defun notebook-edition ()
  (set-color-scheme :color)
  (let ((w (make-instance 'notebook-window :label "Notebook: squares.lisp" :notebook (example-notebook)
                          :x 0 :y 0 :width (%screen-width) :height (desktop-height))))
    (add-window w)
    (setf (nb-current w) (1- (length (notebook-cells (nb-notebook w)))))
    w))
