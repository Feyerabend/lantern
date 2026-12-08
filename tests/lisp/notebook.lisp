;;; notebook.lisp — tests for the Notebook (world/notebook.lisp): cells,
;;; evaluation and its output, the file, and the window's commands.

(check (product-loaded-p (find-product :notebook)) nil)
(load-product :notebook)
(check (product-loaded-p (find-product :notebook)) t)

;;; cells
(let ((c (make-cell :lisp "(+ 1 2)
(* 3 4)")))
  (check (cell-kind c) :lisp)
  (check (cell-text c) "(+ 1 2)
(* 3 4)")
  (check (buf-count (cell-buffer c)) 2)
  (check (member (cell-buffer c) *buffers*) nil)          ; not one of Zmacs's buffers
  ;; evaluating: every form, the value of the last
  (check (evaluate-cell c) '(12))
  (check (cell-output c) '((:value . "12")))
  (check (cell-values c) '(12))
  (check * 12))

(let ((c (make-cell :lisp "(values 1 2)")))
  (evaluate-cell c)
  (check (cell-output c) '((:value . "1") (:value . "2"))))

(let ((c (make-cell :lisp "(values)")))
  (evaluate-cell c)
  (check (cell-output c) nil))

;;; what a cell prints is kept, above the value
(let ((c (make-cell :lisp "(princ \"one\") (terpri) (format t \"two~%three\") 4")))
  (evaluate-cell c)
  (check (cell-output c) '((:print . "one") (:print . "two") (:print . "three") (:value . "4"))))

;;; an error stops the cell and is kept under it, not sent to the debugger
(let ((c (make-cell :lisp "(defvar *nb-seen* 0) (setq *nb-seen* 1) (car 5) (setq *nb-seen* 2)")))
  (check (evaluate-cell c) nil)
  (check *nb-seen* 1)
  (check (car (first (last (cell-output c)))) :error)
  (check (cell-values c) nil))
(let ((c (make-cell :lisp "(+ 1")))                         ; an unfinished form is not read
  (evaluate-cell c)
  (check (cell-output c) nil))
(let ((c (make-cell :lisp "(read-line)")))
  (evaluate-cell c)
  (check (cell-output c) '((:error . "A cell cannot read input"))))

;;; text cells and empty cells are not evaluated, and get no number
(let ((nb (make-notebook "t.lisp" (list (make-cell :text "# Title") (make-cell :lisp "  ") (make-cell :lisp "(* 6 7)")))))
  (evaluate-notebook nb)
  (check (mapcar #'cell-number (notebook-cells nb)) '(nil nil 1))
  (check (cell-output (third (notebook-cells nb))) '((:value . "42")))
  (evaluate-cell (third (notebook-cells nb)) nb)
  (check (cell-number (third (notebook-cells nb))) 2)
  (check (notebook-modified-p nb) t))

;;; long output is cut
(let ((c (make-cell :lisp "(dotimes (i 300) (print i))")))
  (evaluate-cell c)
  (check (length (cell-output c)) 201)
  (check (cdr (car (last (cell-output c)))) "... 101 more lines"))

;;; the example
(let ((nb (example-notebook)))
  (check (notebook-name nb) "squares.lisp")
  (check (length (notebook-cells nb)) 13)
  (check (notebook-modified-p nb) nil)
  (check (cell-output (second (notebook-cells nb))) '((:value . "SQUARE")))
  (check (cell-output (third (notebook-cells nb))) '((:value . "(1 4 9 16 25 36 49 64 81 100)")))
  (check (cdr (car (last (cell-output (fifth (notebook-cells nb)))))) "152415787532388367501905199875019052100")
  (check (car (first (cell-output (nth 6 (notebook-cells nb))))) :error)

  ;;; the file: Lisp, with the text and the outputs as comments
  (let ((text (notebook-text nb)))
    (check (notebook-file-p text) t)
    (check (notebook-file-p "(defun f ())") nil)
    (check (and (search ";;;; CELL LISP 1
(defun square (x) (* x x))
;;;; OUTPUT
;; => SQUARE" text) t) t)
    (check (and (search ";; # A notebook" text) t) t)
    (check (and (search ";; >> Not a number: SEVEN" text) t) t)
    ;; read back, the same notebook
    (let ((nb2 (notebook-from-text text "again.lisp")))
      (check (notebook-name nb2) "again.lisp")
      (check (notebook-text nb2) text)
      (check (mapcar #'cell-kind (notebook-cells nb2)) (mapcar #'cell-kind (notebook-cells nb)))
      ;; what was drawn comes back as its text
      (check (mapcar #'cell-output (notebook-cells nb2))
             (mapcar (lambda (c) (mapcar (lambda (o) (if (eq (car o) :graphic) (cons :value (nb-graphic-text (cdr o))) o))
                                         (cell-output c)))
                     (notebook-cells nb)))
      (check (notebook-count nb2) 7)
      (check (notebook-modified-p nb2) nil))
    ;; and it loads as Lisp: the cells' forms, nothing else
    (let ((pos 0) (forms nil))
      (loop (let ((r (%read-from-string text pos))) (unless (consp r) (return)) (push (car r) forms) (setq pos (cdr r))))
      (check (length forms) 10))))

;;; names a notebook can be saved under
(check (nb-check-name "squares") "squares.lisp")
(check (nb-check-name "My-Notes.lisp") "my-notes.lisp")
(check (handler-case (nb-check-name "editor.lisp") (error () :refused)) :refused)
(check (handler-case (nb-check-name "a b.lisp") (error () :refused)) :refused)
(check (handler-case (save-notebook (make-notebook)) (error () :no-host)) :no-host)   ; the terminal has no host

;;; word wrapping for text cells
(check (nb-wrap "one two three" 1000 *font-variable*) '("one two three"))
(check (length (nb-wrap "one two three four five six" (string-width "one two three" *font-variable*) *font-variable*)) 2)
(check (nb-chop "abcdefg" 3) '("abc" "def" "g"))

;;; the window: keys as in Zmacs in the cell, Shift-Return evaluates
(defun nb-key (code &optional (mods 0)) (vector 0 code 0 mods))
(let ((w (notebook)))
  (check (and (eq w (find-notebook-window)) (eq w *selected-window*)) t)
  (nb-show w (make-notebook "keys.lisp"))
  (check (eq (editor-buffer w) (cell-buffer (nb-cell w))) t)
  (dolist (ch (coerce "(* 6 7)" 'list)) (nb-command w (nb-key (char-code ch)) nil))
  (check (cell-text (nb-cell w)) "(* 6 7)")
  (nb-command w (nb-key key-left) nil)
  (nb-command w (nb-key key-rubout) nil)
  (nb-command w (nb-key (char-code #\8)) nil)
  (check (cell-text (nb-cell w)) "(* 6 8)")
  (nb-command w (nb-key key-return 16) nil)                   ; Shift-Return
  (check (cell-output (first (notebook-cells (nb-notebook w)))) '((:value . "48")))
  (check (length (notebook-cells (nb-notebook w))) 2)          ; and a new cell to go on in
  (check (nb-current w) 1)
  (nb-command w (nb-key key-return 1) nil)                    ; c-Return on an empty cell
  (check (length (notebook-cells (nb-notebook w))) 3)
  ;; up and down go from cell to cell
  (nb-command w (nb-key key-up) nil)
  (nb-command w (nb-key key-up) nil)
  (check (nb-current w) 0)
  (nb-command w (nb-key key-down) nil)
  (check (nb-current w) 1)
  ;; a cell made text, and deleted
  (nb-do w :toggle-kind)
  (check (cell-kind (nb-cell w)) :text)
  (nb-do w :delete-cell)
  (check (length (notebook-cells (nb-notebook w))) 2)
  ;; c-X is a prefix; m-X a command
  (check (nb-command w (nb-key (char-code #\x) mod-control) nil) :c-x)
  (nb-draw w)
  (check (nthcdr 4 (find :evaluate-all (nb-hits w) :key (lambda (h) (nthcdr 4 h)))) :evaluate-all)
  (check (mouse-documentation w 1 1000) "Notebook: Shift-Return evaluates a cell.  Keys as in Zmacs.  m-X: commands.  Page Up, Page Down scroll.")
  ;; a click on a cell edits it, there
  (nb-select w 0)
  (nb-lay-out w)
  (let* ((e (find (second (notebook-cells (nb-notebook w))) (nb-layout w) :key #'first))
         (g (nb-geometry w)))
    (nb-command w (list :click (+ (getf g :x0) 1) (+ (getf g :top) (fourth e) 2)) nil)
    (check (nb-current w) 1))
  ;; Evaluate All, from the toolbar
  (nb-show w (example-notebook))
  (dolist (c (notebook-cells (nb-notebook w))) (setf (cell-output c) nil))
  (let ((h (find :evaluate-all (nb-hits w) :key (lambda (h) (nthcdr 4 h)))))
    (nb-draw w)
    (nb-command w (list :click (+ (first h) 2) (+ (second h) 2)) nil))
  (check (cell-output (third (notebook-cells (nb-notebook w)))) '((:value . "(1 4 9 16 25 36 49 64 81 100)")))
  ;; the blinker is at the point
  (nb-lay-out w)
  (check (and (window-blinker w) t) t)
  (kill-window w))
(check (find-notebook-window) nil)

;;; ---- part 2: Macsyma cells, values drawn, presentations ----------------------------

;;; a Macsyma cell: statements ended by ; are shown, by $ not
(check (mapcar #'cdr (nb-statements "a: 3$ diff(x^3, x);
a*x")) '(nil t t))
(check (nb-statements " ; ") nil)
(let ((c (make-cell :macsyma "a: 3$
diff(x^3, x);
a*x;")))
  (check (length (evaluate-cell c)) 2)
  (check (mapcar #'car (cell-output c)) '(:graphic :graphic))
  (check (mapcar (lambda (o) (nb-graphic-text (cdr o))) (cell-output c)) '("3*x^2" "3*x"))
  (check (nb-graphic-kind (cdr (first (cell-output c)))) :macsyma))
;;; an error stops it, after the results before it
(let ((c (make-cell :macsyma "diff(x^2, x); 1/0; x;")))
  (evaluate-cell c)
  (check (mapcar #'car (cell-output c)) '(:graphic :error)))

;;; in the file: the Macsyma lines are comments, the results their text
(let* ((nb (make-notebook "m.lisp" (list (make-cell :macsyma "diff(x^3, x);"))))
       (text (progn (evaluate-notebook nb) (notebook-text nb))))
  (check (and (search ";;;; CELL MACSYMA 1
;; diff(x^3, x);
;;;; OUTPUT
;; => 3*x^2" text) t) t)
  (let ((nb2 (notebook-from-text text)))
    (check (cell-kind (first (notebook-cells nb2))) :macsyma)
    (check (cell-number (first (notebook-cells nb2))) 1)
    (check (cell-text (first (notebook-cells nb2))) "diff(x^3, x);")
    (check (cell-output (first (notebook-cells nb2))) '((:value . "3*x^2")))
    (check (notebook-text nb2) text))
  (check (%read-from-string text 0) :eof))                     ; nothing in it for Lisp

;;; values drawn: a box (PLOT's), a Macsyma expression, instruments
(check (box-p (plot #'sin 0 3)) t)
(check (handler-case (plot #'sin 3 0) (error () :refused)) :refused)
(let ((c (make-cell :lisp "(plot #'sin 0 3)")))
  (evaluate-cell c)
  (check (nb-graphic-kind (cdr (first (cell-output c)))) :box)
  (check (box-p (car (cell-values c))) t))
(let ((g (nb-graphic-for (make-instance 'macsyma-expression :form (macsyma-eval "x^2+1")))))
  (check (nb-graphic-kind g) :macsyma)
  (check (nb-graphic-text g) "x^2+1"))
(create-kb 'nb-test)
(create-unit 'tank)
(add-own-slot 'tank 'level :values '(40))
(let* ((i (make-instrument :slider 'tank 'level)) (g (nb-graphic-for (list i (make-instrument :dial 'tank 'level)))))
  (check (nb-graphic-kind (nb-graphic-for i)) :instruments)
  (check (length (nb-graphic-object g)) 2)
  (check (nb-graphic-text (nb-graphic-for i)) "#<Instrument slider TANK LEVEL>")
  (check (nth-value 1 (nb-instrument-places g 1000)) *nb-instrument-height*)        ; side by side
  (check (nth-value 1 (nb-instrument-places g 200)) (+ 8 (* 2 *nb-instrument-height*))))  ; or not
(check (nb-graphic-for '(1 2)) nil)
(check (nb-graphic-for nil) nil)

;;; a value's parts are presentations: where each is in the printed text
(let ((c (make-cell :lisp "'(1 (2 3) \"a\")")))
  (evaluate-cell c)
  (check (cell-output c) '((:value . "(1 (2 3) \"a\")")))
  (check (mapcar (lambda (p) (list (second p) (third p) (fourth p))) (reverse (cell-presented c)))
         '((0 13 (1 (2 3) "a")) (9 12 "a") (3 8 (2 3)) (6 7 3) (4 5 2) (1 2 1))))
(let ((c (make-cell :lisp "(values 'a \"two
lines\")")))
  (evaluate-cell c)
  (check (cell-output c) '((:value . "A") (:value . "\"two") (:value . "lines\"")))
  (check (length (cell-presented c)) 3)                        ; the string, in two pieces with one id
  (check (eq (fifth (first (cell-presented c))) (fifth (second (cell-presented c)))) t))

;;; in the window: formulas' parts, values and instruments are presentations
(let ((w (notebook)))
  (nb-show w (make-notebook "draw.lisp"
                            (list (make-cell :macsyma "diff(x^3, x);")
                                  (make-cell :lisp "'(10 20)")
                                  (make-cell :lisp "(list (make-instrument :slider 'tank 'level :max 100) (make-instrument :digital 'tank 'level))"))))
  (evaluate-notebook (nb-notebook w))
  (nb-draw w)
  (let* ((records (nb-records w))
         (m (car (last (remove-if-not (lambda (p) (typep (aref p 0) 'macsyma-expression)) records))))   ; the whole formula
         (v (find 20 records :key (lambda (p) (aref p 0)))))
    (check (and m (eq (macsyma-expression-window (aref m 0)) w)) t)
    (check (macsyma-string (macsyma-form (aref (window-presentation-at w (+ (aref m 1) 1) (+ (aref m 2) 1)) 0))) "3*x^2")
    (check (eq (aref (window-presentation-at w (+ (aref v 1) 1) (+ (aref v 2) 1)) 0) 20) t)
    (check (length (presentation-rects w v)) 1)
    (check (and (find-if (lambda (p) (nb-instrument-p (aref p 0))) records) t) t))    ; the digital one
  ;; the slider: dragged, it puts the value
  (let ((s (first (nb-sliders w))))
    (check (and s (eq (instrument-kind (first s)) :slider)) t)
    (loop (unless (window-input w) (return)) (take-window-input w))
    (check (window-click w 0 (+ (second s) 6) (+ (third s) 30)) :track)
    (check (take-window-input w) (list :slide (+ (second s) 6) (+ (third s) 30)))
    (nb-command w (list :slide (+ (second s) 6) (+ (third s) 30)) nil)
    (check (get-value 'tank 'level) 0)
    (nb-command w (list :move (+ (second s) (fourth s)) (+ (third s) 30)) nil)
    (check (get-value 'tank 'level) 100)
    (nb-command w '(:up) nil)
    (check (nb-drag w) nil)
    (check (nb-stale-p w) t)                                     ; KEE changed: to be drawn again
    (nb-draw w)
    (check (nb-stale-p w) nil)
    (check (mouse-documentation w (+ (second s) 6) (+ (third s) 30)) "Mouse-L, dragged: set the LEVEL of TANK; the rules run."))
  ;; Macsyma's commands on a formula: Use in Macsyma inserts, Differentiate evaluates
  (nb-select w 2 t)
  (nb-new-cell w)
  (nb-command w (list :insert "x^2") nil)
  (check (cell-text (nb-cell w)) "x^2")
  (nb-command w (list :eval "diff(x^4, x);") nil)
  (check (cell-kind (nb-cell w)) :macsyma)
  (check (mapcar (lambda (o) (nb-graphic-text (cdr o))) (cell-output (nb-cell w))) '("4*x^3"))
  (check (length (notebook-cells (nb-notebook w))) 5)
  (nb-new-cell w)
  (nb-command w (list :eval "diff(x^5, x);") nil)                ; an empty cell is used
  (check (length (notebook-cells (nb-notebook w))) 6)
  (check (cell-kind (nb-cell w)) :macsyma)
  ;; cell kinds
  (nb-do w :macsyma-kind)
  (check (cell-kind (nb-cell w)) :macsyma)
  (nb-do w :toggle-kind)
  (check (cell-kind (nb-cell w)) :lisp)
  (kill-window w))

(report "notebook")
