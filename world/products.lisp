;;; -*- Mode: Lisp -*-
;;; products.lisp — the layered products: programs of their own on the machine.
;;;
;;; Symbolics sold Genera, and on top of it layered products: Macsyma, Plexi,
;;; the Document Examiner and others, each bought on its own and each running
;;; in the same world as everything else. Lantern's products are declared here
;;; (PRODUCTS.md is the plan for them):
;;;
;;;   (defproduct :plexi :title "Plexi" :menu "Plexi neural networks"
;;;               :file "plexi.lisp" :start plexi :edition plexi-edition)
;;;
;;; gives Plexi its line in the system menu, and makes it an edition: a page
;;; of its own (plexi.html, from `make`), with a world of its own in the
;;; browser, that starts with the product open. START is the function that
;;; opens the product; EDITION, if given, is called instead when the page is
;;; the product's edition (Plexi's turns the colour screen on first).
;;;
;;; A product is loaded when it is first used. Its file is in the world's
;;; source, after the line ";;;; PRODUCTS" where the kernel stops loading at
;;; boot (tools/catworld.py). Until then START, EDITION and the functions
;;; named in :AUTOLOAD are small functions that load the product and call
;;; the real one, as the Lisp Machines' autoload did; (load-product :plexi)
;;; loads it at once. A saved world keeps the products it has loaded.

;; #(:product name title menu start edition file loaded), in the order declared
(defvar *products* nil)

(defun product-name (p) (aref p 1))
(defun product-title (p) (aref p 2))
(defun product-menu (p) (aref p 3))
(defun product-start (p) (aref p 4))
(defun product-edition (p) (aref p 5))
(defun product-file (p) (aref p 6))
(defun product-loaded-p (p) (aref p 7))

(defmacro defproduct (name &key title menu start edition file autoload)
  `(%defproduct ,name ,title ,menu ',start ',edition ,file ',autoload))

(defun %defproduct (name title menu start edition file autoload)
  (let* ((old (find-product name))
         (p (vector :product name (or title (string-capitalize (symbol-name name)))
                    (or menu title (string-capitalize (symbol-name name))) start edition file
                    (or (null file) (and old (product-loaded-p old))))))
    (setq *products* (append (remove-if (lambda (o) (eq (product-name o) name)) *products*)
                             (list p)))
    (unless (product-loaded-p p)
      (dolist (f (remove nil (cons start (cons edition autoload))))
        (unless (fboundp f) (fset f (product-autoloader name f)))))
    name))

(defun find-product (name)
  (find-if (lambda (p) (eq (product-name p) name)) *products*))

;; a function that loads product NAME, then calls the real F
(defun product-autoloader (name f)
  (let ((stub nil))
    (setq stub (lambda (&rest args)
                 (load-product name)
                 (when (eq (symbol-function f) stub)
                   (error "Loading the product did not define" f))
                 (apply f args)))
    stub))

;; the text of FILE in the world's source, or NIL
(defun world-source-file (file)
  (let* ((src (%world-source)) (n (length src))
         (mark (string-append ";;;; FILE " file (string #\Newline))) (m (length mark))
         (start nil) (i 0))
    ;; the mark, at the start of a line
    (while (and (null start) (<= (+ i m) n))
      (when (and (or (= i 0) (eq (aref src (1- i)) #\Newline))
                 (let ((k 0))
                   (while (and (< k m) (eq (aref src (+ i k)) (aref mark k))) (setq k (1+ k)))
                   (= k m)))
        (setq start (+ i m)))
      (setq i (1+ i)))
    (when start
      ;; up to the next file
      (let ((end start) (found nil))
        (while (and (not found) (< end n))
          (if (and (eq (aref src end) #\;) (eq (aref src (1- end)) #\Newline)
                   (<= (+ end 9) n) (string= (substring src end (+ end 9)) ";;;; FILE"))
              (setq found t)
              (setq end (1+ end))))
        (substring src start end)))))

;; an input stream that gives TEXT a line at a time, so that the reader,
;; which takes at most 64K characters at once, sees only the form it reads
(defun lines-input-stream (text)
  (let ((pos 0) (n (length text)))
    (make-input-stream ""
                       (lambda ()
                         (when (< pos n)
                           (let* ((nl (or (%char-index #\Newline text pos n) (1- n)))
                                  (line (substring text pos (1+ nl))))
                             (setq pos (1+ nl))
                             line))))))

;; Load product NAME if it is not loaded yet. => T
(defun load-product (name)
  (let ((p (find-product name)))
    (unless p (error "No such product:" name))
    (unless (product-loaded-p p)
      (let ((text (world-source-file (product-file p))))
        (unless text (error "The product's source is not in the world:" (product-file p)))
        (let ((*package* (find-package "COMMON-LISP-USER")))
          (load (lines-input-stream text)))
        (setf (aref p 7) t)
        (%world-changed)))
    t))

;; the system menu's lines for the products
(defun product-menu-items ()
  (mapcar (lambda (p) (cons (product-menu p) (lambda (w) (funcall (product-start p)))))
          *products*))

;; the page is the edition of product NAME (the kernel sets *EDITION*): open it
(defun start-edition (name)
  (let ((p (and name (find-product name))))
    (when p
      (funcall (or (product-edition p) (product-start p))))))

;;; ---- the products --------------------------------------------------------------

(defproduct :plexi :title "Plexi" :menu "Plexi neural networks"
            :file "plexi.lisp" :start plexi :edition plexi-edition
            :autoload (plexi-command find-plexi-window))

(defproduct :macsyma :title "Macsyma" :menu "Macsyma symbolic mathematics"
            :file "macsyma.lisp" :start macsyma :edition macsyma-edition
            :autoload (macsyma-eval macsyma-command find-macsyma-window))
