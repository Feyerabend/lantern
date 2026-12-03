;;; -*- Mode: Lisp -*-
;;; products.lisp — the layered products: programs of their own on the machine.
;;;
;;; Symbolics sold Genera, and on top of it layered products: Macsyma, Plexi,
;;; the Document Examiner and others, each bought on its own and each running
;;; in the same world as everything else. Lantern's products are declared here
;;; (PRODUCTS.md is the plan for them):
;;;
;;;   (defproduct :plexi :title "Plexi" :menu "Plexi neural networks"
;;;               :start plexi :edition plexi-edition)
;;;
;;; gives Plexi its line in the system menu, and makes it an edition: a page
;;; of its own (plexi.html, from `make`), with a world of its own in the
;;; browser, that starts with the product open. START is the function that
;;; opens the product; EDITION, if given, is called instead when the page is
;;; the product's edition (Plexi's turns the colour screen on first).

;; #(:product name title menu start edition), in the order declared
(defvar *products* nil)

(defun product-name (p) (aref p 1))
(defun product-title (p) (aref p 2))
(defun product-menu (p) (aref p 3))
(defun product-start (p) (aref p 4))
(defun product-edition (p) (aref p 5))

(defmacro defproduct (name &key title menu start edition)
  `(%defproduct ,name ,title ,menu ',start ',edition))

(defun %defproduct (name title menu start edition)
  (let ((p (vector :product name (or title (string-capitalize (symbol-name name)))
                   (or menu title (string-capitalize (symbol-name name))) start edition)))
    (setq *products* (append (remove-if (lambda (old) (eq (product-name old) name)) *products*)
                             (list p)))
    name))

(defun find-product (name)
  (find-if (lambda (p) (eq (product-name p) name)) *products*))

;; the system menu's lines for the products
(defun product-menu-items ()
  (mapcar (lambda (p) (cons (product-menu p) (lambda (w) (funcall (product-start p)))))
          *products*))

;; the page is the edition of product NAME (the kernel sets *EDITION*): open it
(defun start-edition (name)
  (let ((p (and name (find-product name))))
    (when p
      (funcall (or (product-edition p) (product-start p))))))
