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
  (check (length (notebook-cells nb)) 8)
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
      (check (mapcar #'cell-output (notebook-cells nb2)) (mapcar #'cell-output (notebook-cells nb)))
      (check (notebook-count nb2) 4)
      (check (notebook-modified-p nb2) nil))
    ;; and it loads as Lisp: the cells' forms, nothing else
    (let ((pos 0) (forms nil))
      (loop (let ((r (%read-from-string text pos))) (unless (consp r) (return)) (push (car r) forms) (setq pos (cdr r))))
      (check (length forms) 5))))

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

(report "notebook")
