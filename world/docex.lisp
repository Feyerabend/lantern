;;; -*- Mode: Lisp -*-
;;; docex.lisp — the Document Examiner: Lantern's own documentation, read on the machine.
;;;
;;; After the Document Examiner of Symbolics Genera 7 (1986), the reader for
;;; the Symbolics documentation set, which was written in Concordia and kept
;;; as records on the machine. This is a small reconstruction, not the
;;; original: it follows J. H. Walker, "Document Examiner: Delivery Interface
;;; for Hypertext Documents" (Hypertext '87) for what the reader shows and
;;; how it is used: a viewer for one topic at a time, a pane of candidate
;;; topics, a pane of bookmarks that keeps every topic read so it can be gone
;;; back to, and a command line at the bottom.
;;;
;;; The documents are Lantern's own Markdown files (README, PREFACE,
;;; OVERVIEW, LISP-MACHINES, PRODUCTS, PLAN). The Makefile puts them in the
;;; world's source after this file, and they are read from there, so the
;;; single-file pages have them too. A document is split into topics at its
;;; headings of level 1 and 2.
;;;
;;;   (document-examiner)            open the window, or select it
;;;   (docex-search "presentation")  show the topics that mention a word
;;;
;;; In the window: type a word and Return to look it up; Page Up, Page Down
;;; and the arrows scroll. Everything on a page that leads somewhere is a
;;; presentation: Mouse-L on a link follows it, on a topic in a pane shows
;;; it, on a Lisp name in `code` edits its definition in Zmacs, on a world
;;; file opens it there. Mouse-R on a Lisp name offers the usual commands
;;; and Find in Documents, which works on any symbol, in the Listener too.
;;; Text size switches the page between the 5x9 font and the large fonts.

;;; ---- the documents -------------------------------------------------------------------

(defvar *docex-files*
  '(("README.md" "Read Me") ("PREFACE.md" "Preface") ("OVERVIEW.md" "Overview")
    ("LISP-MACHINES.md" "Lisp Machines") ("PRODUCTS.md" "Products") ("PLAN.md" "Plan")))

(defstruct docex-doc file name topics)
(defstruct docex-topic doc title level blocks anchors (text nil))
(defstruct docex-link target text)

(defvar *docex-documents* nil)          ; the docex-docs, parsed when first needed
(defvar *docex-world-files* nil)        ; the names of the world's own source files

(defun docex-documents ()
  (or *docex-documents*
      (let ((files nil) (name nil) (lines nil))
        ;; the world's source, split once into its files: (name . lines)
        (dolist (l (split-lines (%world-source)))
          (if (and (> (length l) 10) (string= (substring l 0 10) ";;;; FILE "))
              (progn (when name (push (cons name (nreverse lines)) files))
                     (setq name (substring l 10) lines nil))
              (push l lines)))
        (when name (push (cons name (nreverse lines)) files))
        (setq *docex-world-files* (mapcar #'car files))
        (setq *docex-documents*
              (remove nil (mapcar (lambda (f)
                                    (let ((lines (cdr (assoc (first f) files :test #'string=))))
                                      (and lines (docex-make-doc (first f) (second f) lines))))
                                  *docex-files*))))))

(defun docex-make-doc (file name lines)
  (let ((d (make-docex-doc :file file :name name)))
    (setf (docex-doc-topics d) (docex-split-topics file name (docex-parse lines)))
    d))

;; the document a topic is in (a topic keeps only its file's name, so that
;; printing one does not go round from the topic to the document and back)
(defun docex-topic-document (tp) (docex-find-doc (docex-topic-doc tp)))
(defun docex-topic-doc-name (tp) (docex-doc-name (docex-topic-document tp)))

;; the topics of a document: a new one at each heading of level 1 or 2
(defun docex-split-topics (file name blocks)
  (let ((topics nil) (cur nil))
    (dolist (b blocks)
      (when (or (null cur)
                (and (eq (first b) :heading) (<= (second b) 2)))
        (when cur (setf (docex-topic-blocks cur) (nreverse (docex-topic-blocks cur))))
        (setq cur (make-docex-topic :doc file
                                    :title (if (eq (first b) :heading) (docex-plain (third b)) name)
                                    :level (if (eq (first b) :heading) (second b) 1)))
        (push cur topics))
      (push b (docex-topic-blocks cur))
      (when (eq (first b) :heading) (push (fourth b) (docex-topic-anchors cur))))
    (when cur (setf (docex-topic-blocks cur) (nreverse (docex-topic-blocks cur))))
    (nreverse topics)))

(defun docex-find-doc (file)
  (find-if (lambda (d) (string= (docex-doc-file d) file)) (docex-documents)))

;;; ---- reading Markdown --------------------------------------------------------------
;;;
;;; A document is read into blocks:
;;;
;;;   (:heading level runs id)   (:para depth runs)   (:item depth marker runs)
;;;   (:code lines)   (:quote runs)   (:table rows)   (:rule)
;;;
;;; and the text in them into runs, #(text style object): STYLE is :plain,
;;; :bold, :italic or :code, and OBJECT what the text presents, if anything:
;;; a docex-link, or the Lisp symbol that a `code` span names.

(defun docex-blank-p (l) (= (length (string-trim " " l)) 0))

(defun docex-indent (l)
  (let ((i 0)) (while (and (< i (length l)) (eq (aref l i) #\Space)) (setq i (1+ i))) i))

(defun docex-prefix-p (prefix l)
  (and (>= (length l) (length prefix)) (string= (substring l 0 (length prefix)) prefix)))

(defun docex-fence-p (l) (docex-prefix-p "```" (string-trim " " l)))

;; "## Title" => 2, else NIL
(defun docex-heading-level (l)
  (let ((i 0))
    (while (and (< i (length l)) (eq (aref l i) #\#)) (setq i (1+ i)))
    (and (<= 1 i 6) (< i (length l)) (eq (aref l i) #\Space) i)))

(defun docex-rule-p (l)
  (let ((s (string-trim " " l)))
    (and (>= (length s) 3)
         (let ((c (aref s 0)))
           (and (memq c '(#\- #\* #\_))
                (every (lambda (x) (eq x c)) s))))))

(defun docex-table-p (l) (docex-prefix-p "|" (string-left-trim " " l)))

;; a list item: (indent marker text), else NIL
(defun docex-item (l)
  (let* ((i (docex-indent l)) (n (length l)))
    (cond ((and (< (1+ i) n) (memq (aref l i) '(#\- #\* #\+)) (eq (aref l (1+ i)) #\Space))
           (list i "•" (substring l (+ i 2))))
          ((and (< i n) (digit-char-p (aref l i)))
           (let ((j i))
             (while (and (< j n) (digit-char-p (aref l j))) (setq j (1+ j)))
             (and (< (1+ j) n) (eq (aref l j) #\.) (eq (aref l (1+ j)) #\Space)
                  (list i (substring l i (1+ j)) (substring l (+ j 2)))))))))

(defun docex-block-start-p (l)
  (or (docex-fence-p l) (docex-heading-level l) (docex-table-p l) (docex-rule-p l)
      (docex-prefix-p ">" l) (docex-item l)))

(defun docex-parse (lines)
  (let ((blocks nil))
    (flet ((more (first)              ; FIRST and the lines that go on from it, joined
             (let ((s (string-trim " " first)))
               (while (and lines (not (docex-blank-p (car lines))) (not (docex-block-start-p (car lines))))
                 (setq s (string-append s " " (string-trim " " (pop lines)))))
               s)))
      (while lines
        (let ((l (pop lines)))
          (cond ((docex-blank-p l) nil)
                ((docex-fence-p l)
                 (let ((code nil) (in (docex-indent l)))
                   (while (and lines (not (docex-fence-p (car lines))))
                     (let ((c (pop lines)))
                       (push (if (>= (docex-indent c) in) (substring c in) (string-left-trim " " c)) code)))
                   (pop lines)
                   (push (list :code (nreverse code)) blocks)))
                ((docex-heading-level l)
                 (let* ((k (docex-heading-level l)) (runs (docex-runs (string-trim " " (substring l (1+ k))))))
                   (push (list :heading k runs (docex-slug (docex-plain runs))) blocks)))
                ((docex-table-p l)
                 (let ((rows (list l)))
                   (while (and lines (docex-table-p (car lines))) (push (pop lines) rows))
                   (push (list :table (docex-table-rows (nreverse rows))) blocks)))
                ((docex-rule-p l) (push (list :rule) blocks))
                ((docex-prefix-p ">" l)
                 (let ((s (string-trim " " (substring l 1))))
                   (while (and lines (docex-prefix-p ">" (car lines)))
                     (setq s (string-append s " " (string-trim " " (substring (pop lines) 1)))))
                   (push (list :quote (docex-runs s)) blocks)))
                ((docex-item l)
                 (let ((it (docex-item l)))
                   (push (list :item (min 4 (%quotient (first it) 2)) (second it) (docex-runs (more (third it))))
                         blocks)))
                (t (push (list :para (min 4 (%quotient (docex-indent l) 2)) (docex-runs (more l))) blocks))))))
    (nreverse blocks)))

;; the rows of a table, each a list of cells, each a list of runs; the
;; line of dashes under the head is left out
(defun docex-table-rows (lines)
  (let ((rows nil))
    (dolist (l lines)
      (let ((cells (docex-table-cells (string-trim " " l))))
        (unless (every (lambda (c) (every (lambda (ch) (memq ch '(#\- #\: #\Space))) c)) cells)
          (push (mapcar (lambda (c) (docex-runs (string-trim " " c))) cells) rows))))
    (nreverse rows)))

;; "| a | `b|c` | d |" => ("a" "`b|c`" "d"): | in code or after \ is not a border
(defun docex-table-cells (l)
  (let ((cells nil) (start 0) (code nil) (i 0) (n (length l)))
    (when (and (> n 0) (eq (aref l 0) #\|)) (setq start 1 i 1))
    (while (< i n)
      (let ((c (aref l i)))
        (cond ((eq c #\\) (setq i (1+ i)))
              ((eq c #\`) (setq code (not code)))
              ((and (eq c #\|) (not code))
               (push (docex-unescape-bars (substring l start i)) cells)
               (setq start (1+ i)))))
      (setq i (1+ i)))
    (when (< start n) (push (docex-unescape-bars (substring l start n)) cells))
    (nreverse cells)))

(defun docex-unescape-bars (s)
  (let ((i (search "\\|" s)))
    (if i (docex-unescape-bars (string-append (substring s 0 i) (substring s (1+ i)))) s)))

;; the text of runs, without their styles
(defun docex-plain (runs)
  (let ((s "")) (dolist (r runs) (setq s (string-append s (aref r 0)))) s))

;; a heading's anchor, as GitHub makes them: "3.14 Applications: Macsyma" => "314-applications-macsyma"
(defun docex-slug (text)
  (let ((chars nil))
    (dotimes (i (length text))
      (let ((c (char-downcase (aref text i))))
        (cond ((or (alphanumericp c) (eq c #\-) (eq c #\_)) (push c chars))
              ((eq c #\Space) (push #\- chars)))))
    (coerce (nreverse chars) 'string)))

;;; ---- the text in a block: runs ----------------------------------------------------

(defun docex-runs (s)
  (let ((runs nil) (chars nil) (bold nil) (italic nil) (i 0) (n (length s)))
    (flet ((flush ()
             (when chars
               (push (vector (coerce (nreverse chars) 'string) (cond (bold :bold) (italic :italic) (t :plain)) nil)
                     runs)
               (setq chars nil))))
      (while (< i n)
        (let ((c (aref s i)) (next (if (< (1+ i) n) (aref s (1+ i)) nil)))
          (cond ((and (eq c #\\) next (not (alphanumericp next)))
                 (push next chars) (setq i (+ i 2)))
                ((and (eq c #\`) (%char-index #\` s (1+ i) n))
                 (let* ((j (%char-index #\` s (1+ i) n)) (code (substring s (1+ i) j)))
                   (flush)
                   (push (vector code :code (docex-code-object code)) runs)
                   (setq i (1+ j))))
                ((and (eq c #\*) (eq next #\*))
                 (flush) (setq bold (not bold) i (+ i 2)))
                ((and (eq c #\*) (or italic (and next (not (eq next #\Space)))))
                 (flush) (setq italic (not italic) i (1+ i)))
                ((and (eq c #\!) (eq next #\[) (docex-bracket s (1+ i)))
                 (let ((b (docex-bracket s (1+ i))))
                   (flush)
                   (push (vector (string-append "[picture: " (first b) "]") :italic nil) runs)
                   (setq i (third b))))
                ((and (eq c #\[) (docex-bracket s i))
                 (let* ((b (docex-bracket s i))
                        (link (make-docex-link :target (second b) :text (first b))))
                   (flush)
                   (dolist (r (docex-runs (first b)))
                     (push (vector (aref r 0) (if (and bold (eq (aref r 1) :plain)) :bold (aref r 1)) link) runs))
                   (setq i (third b))))
                (t (push c chars) (setq i (1+ i))))))
      (flush))
    (nreverse runs)))

;; "[text](target)" at I => (text target end), else NIL
(defun docex-bracket (s i)
  (let ((n (length s)) (depth 0) (j i) (close nil))
    (while (and (< j n) (null close))
      (case (aref s j)
        (#\[ (setq depth (1+ depth)))
        (#\] (setq depth (1- depth)) (when (= depth 0) (setq close j))))
      (setq j (1+ j)))
    (when (and close (< (1+ close) n) (eq (aref s (1+ close)) #\())
      (let ((end (%char-index #\) s (+ close 2) n)))
        (when end
          (list (substring s (1+ i) close) (substring s (+ close 2) end) (1+ end)))))))

;; what a `code` span presents: a world file as a link, or a Lisp name that
;; is defined (the first word of it: `(load-product :plexi)` names LOAD-PRODUCT)
(defun docex-code-object (code)
  (let* ((s (string-left-trim "('#" code)) (n (length s)) (end 0))
    (while (and (< end n) (not (memq (aref s end) '(#\Space #\( #\) #\'))))
      (setq end (1+ end)))
    (let ((word (substring s 0 end)))
      (cond ((and (> (length word) 5) (string= (substring word (- (length word) 5)) ".lisp"))
             (let ((base (docex-basename word)))
               (and (member base *docex-world-files* :test #'string=)
                    (make-docex-link :target word :text word))))
            ((and (> (length word) 1) (not (eq (aref word 0) #\:)))
             (let ((sym (find-symbol (string-upcase word) (find-package "COMMON-LISP-USER"))))
               (and sym (or (fboundp sym) (boundp sym)) sym)))))))

(defun docex-basename (path)
  (let ((i (length path)))
    (while (and (> i 0) (not (eq (aref path (1- i)) #\/))) (setq i (1- i)))
    (substring path i)))

;;; ---- laying out a page ----------------------------------------------------------------
;;;
;;; A topic is laid out for a width into a page: #(items rules height anchors).
;;; An item is #(x y text font object), Y the top of its line; a rule is
;;; (x0 y0 x1 y1); anchors are (id . y). Items are in the order of Y, so a
;;; window draws only those in view.

;; the fonts: LARGE is the text size; KIND is :body, or a heading's level
(defun docex-font (style kind large)
  (cond ((integerp kind)
         (cond ((<= kind 2) (large-font :bold t))
               (large (large-font :bold t))
               (t *font-bold*)))
        (large (case style (:bold (large-font :bold t)) (:code (large-font :fixed t)) (t (large-font))))
        (t (case style (:bold *font-bold*) (:code *font-fixed*) (t *font-variable*)))))

;; the words of RUNS: #(text font object space-before)
(defun docex-words (runs kind large &optional bold)
  (let ((words nil) (space nil))
    (dolist (r runs)
      (let* ((text (aref r 0)) (style (if (and bold (eq (aref r 1) :plain)) :bold (aref r 1)))
             (font (docex-font style kind large)) (n (length text)) (i 0))
        (while (< i n)
          (if (eq (aref text i) #\Space)
              (setq space t i (1+ i))
              (let ((j i))
                (while (and (< j n) (not (eq (aref text j) #\Space))) (setq j (1+ j)))
                (push (vector (substring text i j) font (aref r 2) space) words)
                (setq space nil i j))))))
    (nreverse words)))

;; WORDS into lines at most WIDTH wide: ((height baseline width pieces) ...),
;; a piece #(x text font object); words side by side with the same font and
;; object are one piece
(defun docex-flow (words width)
  (let ((lines nil) (pieces nil) (x 0) (h 0) (base 0))
    (flet ((finish ()
             (push (list h base x (nreverse pieces)) lines)
             (setq pieces nil x 0 h 0 base 0)))
      (dolist (w words)
        (let* ((font (aref w 1)) (ww (string-width (aref w 0) font))
               (gap (if (and pieces (aref w 3)) (string-width " " font) 0)))
          (when (and pieces (> (+ x gap ww) width))
            (finish)
            (setq gap 0))
          (let ((last (car pieces)))
            (if (and last (eq (aref last 2) font) (eq (aref last 3) (aref w 2)))
                (setf (aref last 1) (string-append (aref last 1) (if (> gap 0) " " "") (aref w 0)))
                (push (vector (+ x gap) (aref w 0) font (aref w 2)) pieces)))
          (setq x (+ x gap ww)
                h (max h (font-line-height font))
                base (max base (font-baseline font)))))
      (when pieces (finish)))
    (nreverse lines)))

(defun docex-layout (topic width large)
  (let ((items nil) (rules nil) (anchors nil) (y (if large 6 3)) (s (if large 2 1))
        (body (docex-font :plain :body large)))
    (labels ((put-lines (lines x)
               (dolist (l lines)
                 (dolist (p (fourth l))
                   (let ((font (aref p 2)) (px (+ x (aref p 0))))
                     (push (vector px (+ y (- (second l) (font-baseline font))) (aref p 1) font (aref p 3)) items)
                     (when (docex-link-p (aref p 3))
                       (let ((uy (+ y (second l) 1)))
                         (push (list px uy (+ px (string-width (aref p 1) font) -1) uy) rules)))))
                 (setq y (+ y (first l)))))
             (rule (x0 x1) (push (list x0 y x1 y) rules))
             (gap (n) (setq y (+ y (* s n)))))
      (dolist (b (docex-topic-blocks topic))
        (case (first b)
          (:heading
           (let ((k (second b)))
             (when items (gap (if (<= k 2) 10 7)))
             (push (cons (fourth b) y) anchors)
             (put-lines (docex-flow (docex-words (third b) k large) width) 0)
             (when (<= k 2) (gap 2) (rule 0 (1- width)))
             (gap 5)))
          (:para
           (let ((x (* s 14 (second b))))
             (put-lines (docex-flow (docex-words (third b) :body large) (- width x)) x)
             (gap 5)))
          (:item
           (let* ((x (+ (* s 14 (second b)) (* s 12))) (marker (third b))
                  (lines (docex-flow (docex-words (fourth b) :body large) (- width x))))
             (push (vector (- x (string-width marker body) (* s 4)) (+ y (- (second (car lines)) (font-baseline body)))
                           marker body nil)
                   items)
             (put-lines lines x)
             (gap 2)))
          (:code
           (let ((font (docex-font :code :body large)) (top y))
             (gap 1)
             (dolist (l (second b))
               (push (vector (* s 10) y l font nil) items)
               (setq y (+ y (font-line-height font))))
             (push (list (* s 3) top (* s 3) (1- y)) rules)
             (gap 5)))
          (:quote
           (let ((top y))
             (put-lines (docex-flow (docex-words (second b) :body large) (- width (* s 12))) (* s 12))
             (push (list (* s 4) top (* s 4) (1- y)) rules)
             (gap 5)))
          (:rule (gap 3) (rule 0 (1- width)) (gap 6))
          (:table (docex-layout-table (second b) width large s
                                      (lambda (lines x) (let ((y0 y)) (put-lines lines x) (setq y y0)))
                                      (lambda () y) (lambda (ny) (setq y ny))
                                      (lambda (r) (push r rules)))
           (gap 6)))))
    (vector (sort (coerce items 'vector) (lambda (a b) (< (aref a 1) (aref b 1))))
            rules y anchors)))

;; a table: the columns as wide as their text if that fits, else the room
;; shared out, the cells wrapped in them, the head in bold, ruled above and
;; below the head and at the end. The callbacks put lines at the current Y
;; (leaving it), read Y, set it and add a rule.
(defun docex-layout-table (rows width large s put get-y set-y add-rule)
  (let* ((ncols (reduce #'max (mapcar #'length rows)))
         (pad (* s 8))
         (natural (make-list ncols :initial-element 0)))
    (let ((k 0))
      (dolist (row rows)
        (let ((i 0))
          (dolist (cell row)
            (let ((l (car (docex-flow (docex-words cell :body large (= k 0)) 100000))))
              (when l (setf (nth i natural) (max (nth i natural) (third l)))))
            (setq i (1+ i))))
        (setq k (1+ k))))
    (let* ((room (- width (* pad (1- ncols))))
           (total (reduce #'+ natural))
           (cols (if (<= total room)
                     natural
                     (let* ((fair (%quotient room ncols))
                            (small (remove-if (lambda (w) (> w fair)) natural))
                            (rest (- room (reduce #'+ small)))
                            (big (- total (reduce #'+ small))))
                       (mapcar (lambda (w) (if (<= w fair) w (max (* s 30) (%quotient (* w rest) (max 1 big)))))
                               natural))))
           (right (min (1- width) (+ (reduce #'+ cols) (* pad (1- ncols)))))
           (k 0))
      (funcall add-rule (list 0 (funcall get-y) right (funcall get-y)))
      (funcall set-y (+ (funcall get-y) (* s 3)))
      (dolist (row rows)
        (let ((x 0) (h 0) (i 0))
          (dolist (cell row)
            (let ((lines (docex-flow (docex-words cell :body large (= k 0)) (max 10 (nth i cols)))))
              (funcall put lines x)
              (setq h (max h (reduce #'+ (mapcar #'first lines)))))
            (setq x (+ x (nth i cols) pad) i (1+ i)))
          (funcall set-y (+ (funcall get-y) h (* s 3)))
          (when (= k 0)
            (funcall add-rule (list 0 (- (funcall get-y) (* s 2)) right (- (funcall get-y) (* s 2))))
            (funcall set-y (+ (funcall get-y) s))))
        (setq k (1+ k)))
      (funcall add-rule (list 0 (funcall get-y) right (funcall get-y))))))

;;; ---- looking topics up ------------------------------------------------------------------

;; a topic's text, in lower case, for looking it up; written to a string
;; stream, since appending piece by piece goes as the square of a long topic
(defun docex-topic-search-text (topic)
  (or (docex-topic-text topic)
      (let ((out (make-string-output-stream)))
        (flet ((runs (rs) (dolist (r rs) (write-string (aref r 0) out)) (write-char #\Space out)))
          (write-string (docex-topic-title topic) out)
          (write-char #\Space out)
          (dolist (b (docex-topic-blocks topic))
            (case (first b)
              (:heading (runs (third b)))
              (:item (runs (fourth b)))
              (:para (runs (third b)))
              (:quote (runs (second b)))
              (:table (dolist (row (second b)) (dolist (cell row) (runs cell))))
              (:code (dolist (l (second b)) (write-string l out) (write-char #\Space out))))))
        (setf (docex-topic-text topic) (string-downcase (get-output-stream-string out))))))

;; the topics that mention WORDS (all of them), those with them in the title first
(defun docex-lookup (words)
  (let* ((keys (remove "" (split-string (string-downcase (string-trim " " words)) #\Space) :test #'string=))
         (in-title nil) (in-text nil))
    (when keys
      (dolist (d (docex-documents))
        (dolist (tp (docex-doc-topics d))
          (let ((title (string-downcase (docex-topic-title tp))))
            (cond ((every (lambda (k) (search k title)) keys) (push tp in-title))
                  ((every (lambda (k) (search k (docex-topic-search-text tp))) keys) (push tp in-text)))))))
    (append (nreverse in-title) (nreverse in-text))))

;; a link's target => (topic . anchor), or a string saying why it leads nowhere
(defun docex-resolve (target from)
  (let* ((hash (%char-index #\# target 0 (length target)))
         (path (if hash (substring target 0 hash) target))
         (anchor (and hash (substring target (1+ hash)))))
    (cond ((or (docex-prefix-p "http:" path) (docex-prefix-p "https:" path))
           (string-append "On the web, outside the machine: " target))
          ((and (> (length path) 5) (string= (substring path (- (length path) 5)) ".lisp"))
           (list :file (docex-basename path)))
          (t (let ((doc (if (string= path "") (and from (docex-topic-document from)) (docex-find-doc (docex-basename path)))))
               (if (null doc)
                   (string-append "Not in the machine's documents: " target)
                   (let ((tp (or (and anchor (find-if (lambda (tp) (member anchor (docex-topic-anchors tp) :test #'string=))
                                                      (docex-doc-topics doc)))
                                 (car (docex-doc-topics doc)))))
                     (cons tp anchor))))))))

;;; ---- the window --------------------------------------------------------------------------
;;;
;;; The viewer on the left, with the topic's title and the buttons above it;
;;; on the right the candidates (the documents and the topics of the one
;;; being read, or what was looked up) and the bookmarks; the command line
;;; at the bottom. The window draws into a bitmap of its own, and the page
;;; into another, which clips it, then copies them in at once.

(defstruct docex-button label action)

(defclass docex-window (label-mixin border-mixin window)
  ((topic :initform nil :accessor docex-topic)
   (scroll :initform 0 :accessor docex-scroll)
   (history :initform nil :accessor docex-history)          ; (topic . scroll) to go back to
   (bookmarks :initform nil :accessor docex-bookmarks)      ; the topics read, newest first
   (candidates :initform nil :accessor docex-candidates)    ; (words . topics) looked up, or NIL
   (line :initform "" :accessor docex-line)                 ; the command line
   (message :initform "" :accessor docex-message)
   (large :initform nil :accessor docex-large)              ; the large fonts for the page
   (page :initform nil :accessor docex-page)                ; #(topic width large layout)
   (records :initform nil :accessor docex-records)
   (back :initform nil :accessor docex-backing)
   (page-bitmap :initform nil :accessor docex-page-bitmap)))

(defvar *docex-buttons*
  (list (make-docex-button :label "Back" :action :back)
        (make-docex-button :label "Text size" :action :size)))

(defun docex-geometry (w)
  (let* ((r (window-inside w)) (x0 (first r)) (y0 (second r)) (width (third r)) (height (fourth r))
         (rw (min 210 (max 120 (%quotient width 4))))
         (vw (- width rw 1)))
    ;; viewer x y w h, right column x w, page x y w h, command line y
    (list :x x0 :y y0 :w width :h height :vw vw :rx (+ x0 vw 1) :rw rw
          :px (+ x0 6) :py (+ y0 16) :pw (max 40 (- vw 12)) :ph (max 20 (- height 16 15))
          :cy (+ y0 height -13))))

(defun docex-layout-of (w)
  (let ((g (docex-geometry w)) (p (docex-page w)) (tp (docex-topic w)))
    (if (and p (eq (aref p 0) tp) (= (aref p 1) (getf g :pw)) (eq (aref p 2) (docex-large w)))
        (aref p 3)
        (let ((l (docex-layout tp (getf g :pw) (docex-large w))))
          (setf (docex-page w) (vector tp (getf g :pw) (docex-large w) l))
          l))))

(defun docex-max-scroll (w)
  (max 0 (- (aref (docex-layout-of w) 2) (getf (docex-geometry w) :ph) -8)))

(defun docex-scroll-to (w y)
  (setf (docex-scroll w) (max 0 (min (docex-max-scroll w) y))))

;; show TOPIC, at ANCHOR if given; the topic left is kept to go back to
(defun docex-show-topic (w topic &optional anchor (keep t))
  (when (and keep (docex-topic w) (not (eq topic (docex-topic w))))
    (push (cons (docex-topic w) (docex-scroll w)) (docex-history w)))
  (setf (docex-topic w) topic (docex-scroll w) 0 (docex-message w) "")
  (setf (docex-bookmarks w) (cons topic (remove topic (docex-bookmarks w))))
  (when (> (length (docex-bookmarks w)) 40) (setf (cdr (nthcdr 39 (docex-bookmarks w))) nil))
  (when anchor
    (let ((a (assoc anchor (aref (docex-layout-of w) 3) :test #'string=)))
      (when a (docex-scroll-to w (cdr a))))))

(defun docex-go-back (w)
  (let ((h (pop (docex-history w))))
    (if h
        (progn (docex-show-topic w (car h) nil nil) (docex-scroll-to w (cdr h)))
        (setf (docex-message w) "Nothing to go back to."))))

(defun docex-follow (w link)
  (let ((r (docex-resolve (docex-link-target link) (docex-topic w))))
    (cond ((stringp r) (setf (docex-message w) r))
          ((eq (car r) :file) (ed (second r)))
          (t (docex-show-topic w (car r) (cdr r))))))

(defun docex-look-up (w words)
  (let ((found (docex-lookup words)))
    (setf (docex-candidates w) (cons words found))
    (if found
        (progn (docex-show-topic w (car found))
               (setf (docex-message w) (string-append (princ-to-string (length found))
                                                      (if (cdr found) " topics" " topic") " for \"" words "\"")))
        (setf (docex-message w) (string-append "No topic mentions \"" words "\"")))))

(defun docex-key (w e)
  (let* ((code (aref e 1)) (mods (aref e 3)) (bucky (logand mods bucky-bits))
         (g (docex-geometry w)) (step (* 3 (font-line-height (docex-font :plain :body (docex-large w))))))
    (cond ((or (= code key-page-down) (and (= bucky mod-control) (memq code '(118 86))))
           (docex-scroll-to w (+ (docex-scroll w) (- (getf g :ph) step))))
          ((or (= code key-page-up) (and (= bucky mod-meta) (memq code '(118 86))))
           (docex-scroll-to w (- (docex-scroll w) (- (getf g :ph) step))))
          ((= code key-down) (docex-scroll-to w (+ (docex-scroll w) step)))
          ((= code key-up) (docex-scroll-to w (- (docex-scroll w) step)))
          ((/= 0 bucky)
           (when (and (= bucky mod-control) (memq code '(117 85))) (setf (docex-line w) "")))
          ((= code key-return)
           (let ((words (string-trim " " (docex-line w))))
             (setf (docex-line w) "")
             (if (string= words "")
                 (setf (docex-candidates w) nil (docex-message w) "")
                 (docex-look-up w words))))
          ((= code key-rubout)
           (let ((l (docex-line w))) (when (> (length l) 0) (setf (docex-line w) (substring l 0 (1- (length l)))))))
          ((typed-char-p code)
           (setf (docex-line w) (string-append (docex-line w) (string (code-char code))))))))

(defun docex-do (w item)
  (case (first item)
    (:show (docex-show-topic w (second item)))
    (:follow (docex-follow w (second item)))
    (:look-up (docex-look-up w (second item)))
    (:button (case (docex-button-action (second item))
               (:back (docex-go-back w))
               (:size (let ((frac (if (> (docex-max-scroll w) 0)
                                      (/ (docex-scroll w) (docex-max-scroll w)) 0)))
                        (setf (docex-large w) (not (docex-large w)))
                        (docex-scroll-to w (round (* frac (docex-max-scroll w))))))))))

;; TEXT cut to fit WIDTH in FONT
(defun docex-fit (text font width)
  (if (<= (string-width text font) width)
      text
      (let ((n (length text)))
        (while (and (> n 0) (> (string-width (string-append (substring text 0 n) "...") font) width))
          (setq n (1- n)))
        (string-append (substring text 0 n) "..."))))

(defun docex-draw (w)
  (unless (docex-topic w) (docex-show-topic w (car (docex-doc-topics (car (docex-documents)))) nil nil))
  (let* ((g (docex-geometry w)) (records nil) (f *font-variable*) (fb *font-bold*)
         (layout (docex-layout-of w)))
    (unless (and (docex-backing w) (= (bitmap-width (docex-backing w)) (window-width w))
                 (= (bitmap-height (docex-backing w)) (window-height w)))
      (setf (docex-backing w) (make-bitmap (window-width w) (window-height w))))
    (unless (and (docex-page-bitmap w) (= (bitmap-width (docex-page-bitmap w)) (getf g :pw))
                 (= (bitmap-height (docex-page-bitmap w)) (getf g :ph)))
      (setf (docex-page-bitmap w) (make-bitmap (getf g :pw) (getf g :ph))))
    (let ((b (docex-backing w)) (pb (docex-page-bitmap w)))
      (flet ((text (s x y font) (draw-string s x y font alu-ior b))
             (record (object x y wd ht &optional action) (push (vector object x y wd ht action) records)))
        (draw-rectangle (getf g :x) (getf g :y) (getf g :w) (getf g :h) alu-seta 0 b)
        ;; the title, and the buttons at the right
        (let ((bx (+ (getf g :x) (getf g :vw) -4)))
          (dolist (btn (reverse *docex-buttons*))
            (let ((bw (+ 8 (string-width (docex-button-label btn) f))))
              (setq bx (- bx bw))
              (draw-frame bx (+ (getf g :y) 2) bw 12 1 alu-seta 255 b)
              (text (docex-button-label btn) (+ bx 4) (+ (getf g :y) 3) f)
              (record btn bx (+ (getf g :y) 2) bw 12)
              (setq bx (- bx 4))))
          (let ((tp (docex-topic w)))
            (text (docex-fit (string-append (docex-topic-doc-name tp) " › " (docex-topic-title tp))
                             fb (- bx (getf g :x) 8))
                  (+ (getf g :x) 4) (+ (getf g :y) 4) fb)))
        (draw-line (getf g :x) (+ (getf g :y) 15) (+ (getf g :x) (getf g :vw) -1) (+ (getf g :y) 15) 1 alu-seta 255 b)
        ;; the page, clipped by its own bitmap
        (let* ((items (aref layout 0)) (n (length items)) (top (docex-scroll w)) (ph (getf g :ph))
               (px (getf g :px)) (py (getf g :py)) (lo 0) (hi n))
          (draw-rectangle 0 0 (getf g :pw) ph alu-seta 0 pb)
          (while (< lo hi)                     ; the first item that may show
            (let ((mid (%quotient (+ lo hi) 2)))
              (if (< (aref (aref items mid) 1) (- top 40)) (setq lo (1+ mid)) (setq hi mid))))
          (let ((i lo))
            (while (and (< i n) (< (aref (aref items i) 1) (+ top ph)))
              (let* ((it (aref items i)) (font (aref it 3)) (y (- (aref it 1) top)) (o (aref it 4)))
                (draw-string (aref it 2) (aref it 0) y font alu-ior pb)
                (when (and o (>= y 0) (< (+ y (font-line-height font)) ph))
                  (record o (+ px (aref it 0)) (+ py y) (string-width (aref it 2) font) (font-line-height font)
                          (and (symbolp o) (fboundp o) "Edit Definition"))))
              (setq i (1+ i))))
          (dolist (r (aref layout 1))
            (when (and (< (- (min (second r) (fourth r)) top) ph) (>= (- (max (second r) (fourth r)) top) 0))
              (draw-line (first r) (- (second r) top) (third r) (- (fourth r) top) 1 alu-seta 255 pb)))
          (bitblt alu-seta (getf g :pw) ph pb 0 0 b px py)
          (when (> (docex-max-scroll w) 0)       ; where in the page: a bar at the right
            (let* ((x (+ (getf g :x) (getf g :vw) -3)) (total (+ ph (docex-max-scroll w)))
                   (y0 (+ py (%quotient (* ph top) total))) (len (max 6 (%quotient (* ph ph) total))))
              (draw-rectangle x y0 2 len alu-seta 255 b))))
        ;; the right column: candidates, then bookmarks
        (let* ((rx (+ (getf g :rx) 4)) (rw (- (getf g :rw) 8)) (y (+ (getf g :y) 3))
               (split (+ (getf g :y) (%quotient (* (- (getf g :h) 14) 3) 5)))
               (bottom (- (getf g :cy) 3)) (cur (docex-topic w)))
          (draw-line (1- (getf g :rx)) (getf g :y) (1- (getf g :rx)) (- (getf g :cy) 3) 1 alu-seta 255 b)
          (flet ((entry (label object indent limit)
                   (when (<= (+ y 11) limit)
                     (text (docex-fit label f (- rw indent)) (+ rx indent) y f)
                     (when object
                       (record object (+ rx indent -1) y (- rw indent -1) 11)
                       (when (eq object cur) (draw-rectangle (- rx 2) y (+ rw 3) 11 alu-xor 255 b))))
                   (setq y (+ y 11))))
            (let ((c (docex-candidates w)))
              (text (if c (docex-fit (string-append "Candidates: " (car c)) fb rw) "Candidates") rx y fb)
              (setq y (+ y 13))
              (let ((entries
                      (if c
                          (mapcar (lambda (tp) (list (string-append (docex-topic-doc-name tp) ": " (docex-topic-title tp)) tp 0))
                                  (cdr c))
                          (let ((l nil))
                            (dolist (d (docex-documents))
                              (push (list (docex-doc-name d) (car (docex-doc-topics d)) 0) l)
                              (when (equal (docex-doc-file d) (docex-topic-doc cur))
                                (dolist (tp (cdr (docex-doc-topics d)))
                                  (push (list (docex-topic-title tp) tp (if (> (docex-topic-level tp) 1) 10 4)) l))))
                            (nreverse l)))))
                ;; scrolled, if they do not fit, so the topic being read shows
                (let* ((room (%quotient (- split y) 11)) (at (position cur entries :key #'second))
                       (start (if (and at (>= at room)) (- at (%quotient room 2)) 0)))
                  (dolist (e (nthcdr start entries)) (entry (first e) (second e) (third e) split)))))
            (setq y (+ split 2))
            (draw-line (getf g :rx) split (+ (getf g :rx) (getf g :rw)) split 1 alu-seta 255 b)
            (text "Bookmarks" rx (+ y 1) fb)
            (setq y (+ y 14))
            (dolist (tp (docex-bookmarks w))
              (entry (string-append (docex-topic-doc-name tp) ": " (docex-topic-title tp)) tp 0 bottom))))
        ;; the command line
        (let* ((cy (getf g :cy)) (x (+ (getf g :x) 4))
               (prompt (string-append "Show: " (docex-line w))) (cx (+ x (string-width prompt f))))
          (draw-line (getf g :x) (- cy 2) (+ (getf g :x) (getf g :w) -1) (- cy 2) 1 alu-seta 255 b)
          (text prompt x cy f)
          (draw-rectangle cx (1- cy) 5 10 alu-xor 255 b)
          (let ((m (docex-message w)))
            (when (> (length m) 0)
              (let ((mx (max (+ cx 16) (- (+ (getf g :x) (getf g :w)) 4 (string-width m f)))))
                (text (docex-fit m f (- (+ (getf g :x) (getf g :w)) mx 4)) mx cy f))))))
      (bitblt alu-seta (getf g :w) (getf g :h) b (getf g :x) (getf g :y) (window-bitmap w) (getf g :x) (getf g :y))
      (setf (docex-records w) records)
      (window-changed w))))

(defmethod draw-contents ((w docex-window))
  (let ((b (docex-backing w)) (r (window-inside w)))
    (if (and b (= (bitmap-width b) (window-width w)) (= (bitmap-height b) (window-height w)))
        (bitblt alu-seta (third r) (fourth r) b (first r) (second r) (window-bitmap w) (first r) (second r))
        (add-window-input w '(:redraw)))))

(defmethod window-presentation-at ((w docex-window) x y)
  (let ((best nil))
    (dolist (p (docex-records w))
      (when (and (>= x (aref p 1)) (< x (+ (aref p 1) (aref p 3)))
                 (>= y (aref p 2)) (< y (+ (aref p 2) (aref p 4)))
                 (or (null best) (< (* (aref p 3) (aref p 4)) (* (aref best 3) (aref best 4)))))
        (setq best p)))
    best))

(defmethod presentation-rects ((w docex-window) p)
  (list (list (aref p 1) (aref p 2) (aref p 3) (aref p 4))))

(defmethod mouse-documentation ((w docex-window) x y)
  "Document Examiner: type a word and Return to look it up; Page Up, Page Down, arrows: scroll.  Mouse-L on a link or a topic: show it.")

(defun docex-loop (w)
  (docex-draw w)
  (loop
    (process-wait "Tyi" (lambda () (window-input w)))
    (let ((e (take-window-input w)))
      (cond ((vectorp e) (docex-key w e))
            ((consp e) (docex-do w e))))
    (unless (window-input w) (docex-draw w))))

(defmethod window-process-function ((w docex-window)) #'docex-loop)

(defun find-docex-window () (find-if (lambda (w) (typep w 'docex-window)) *windows*))

;; open the Document Examiner, or select it
(defun document-examiner ()
  (let ((w (find-docex-window)))
    (if w
        (select-window w)
        (let* ((width (min (- (%screen-width) 16) 800)) (height (min (- (desktop-height) 12) 560)))
          (docex-documents)
          (add-window (make-instance 'docex-window :label "Document Examiner"
                                     :x (max 0 (%quotient (- (%screen-width) width) 2)) :y 6
                                     :width width :height height))))
    t))

;; From any process: have the Document Examiner do ITEM, opening it if need be
(defun docex-send (item)
  (unless (find-docex-window) (document-examiner))
  (add-window-input (find-docex-window) item)
  t)

;; show the topics that mention WORDS, and the first of them
(defun docex-search (words) (docex-send (list :look-up words)))

;; the Document Examiner edition (docex.html): the window over the whole screen
(defun document-examiner-edition ()
  (docex-documents)
  (add-window (make-instance 'docex-window :label "Document Examiner" :x 0 :y 0
                             :width (%screen-width) :height (desktop-height))))

;;; ---- presentations and commands ---------------------------------------------------------

(defun docex-symbol-p (x) (and (symbolp x) x (not (keywordp x))))

(define-command "Follow Link" ((l docex-link-p)) ()
  "Go where this link in the Document Examiner leads."
  (docex-send (list :follow l))
  nil)

(define-command "Show Topic" ((tp docex-topic-p)) ()
  "Show this topic in the Document Examiner."
  (docex-send (list :show tp))
  nil)

(define-command "Press" ((b docex-button-p)) ()
  "Do what this button of the Document Examiner says."
  (docex-send (list :button b))
  nil)

(define-command "Find in Documents" ((s docex-symbol-p)) ()
  "Look this name up in Lantern's documents, in the Document Examiner."
  (docex-search (string-downcase (symbol-name s)))
  nil)

(setq *click-commands* (append *click-commands*
                               (list (cons #'docex-link-p "Follow Link") (cons #'docex-topic-p "Show Topic")
                                     (cons #'docex-button-p "Press"))))

(setq *short-names* (append *short-names*
                            (list (cons #'docex-link-p (lambda (l) (docex-link-target l)))
                                  (cons #'docex-topic-p (lambda (tp) (string-append "\"" (docex-topic-title tp) "\"")))
                                  (cons #'docex-button-p (lambda (b) (docex-button-label b))))))
