;;; docex.lisp — tests for the Document Examiner (world/docex.lisp): reading
;;; Markdown, laying out pages, looking topics up, following links, and the
;;; window's history and bookmarks.

;;; loaded when first used
(check (product-loaded-p (find-product :docex)) nil)
(check (fboundp 'docex-parse) nil)
(load-product :docex)
(check (fboundp 'docex-parse) t)

;;; blocks
(let ((b (docex-parse '("# Title" "" "A paragraph that" "goes on." "" "- one" "  - two, nested" "1. first"
                        "" "```" "(defun f ()" "  1)" "```" "> quoted" "---" "| a | b |" "|---|---|"
                        "| `x|y` | 2 |" "### Small heading"))))
  (check (mapcar #'first b) '(:heading :para :item :item :item :code :quote :rule :table :heading))
  (check (second (first b)) 1)
  (check (fourth (first b)) "title")
  (check (docex-plain (third (second b))) "A paragraph that goes on.")
  (check (list (second (third b)) (third (third b))) '(0 "•"))
  (check (second (fourth b)) 1)                                 ; nested
  (check (third (fifth b)) "1.")
  (check (second (nth 5 b)) '("(defun f ()" "  1)"))
  (check (length (second (nth 8 b))) 2)                         ; the dashes are not a row
  (check (docex-plain (first (second (second (nth 8 b))))) "x|y")
  (check (second (nth 9 b)) 3))

;;; text: styles, code, links, pictures
(let ((r (docex-runs "a **b** *c* `load-product` [OVERVIEW.md](OVERVIEW.md) ![pic](p.png) \\*d")))
  (check (mapcar (lambda (x) (aref x 1)) r) '(:plain :bold :plain :italic :plain :code :plain :plain :plain :italic :plain))
  (check (aref (nth 5 r) 2) 'load-product)                      ; a Lisp name that is defined
  (check (docex-link-target (aref (nth 7 r) 2)) "OVERVIEW.md")
  (check (aref (nth 9 r) 0) "[picture: pic]")
  (check (aref (nth 10 r) 0) " *d"))
(check (docex-code-object "(macsyma)") 'macsyma)
(check (docex-code-object "no-such-function-here") nil)
(check (docex-code-object ":keyword") nil)
(check (docex-slug "3.14 Applications: Macsyma") "314-applications-macsyma")
(check (docex-table-cells "| a | b\\|c | `d|e` |") '(" a " " b|c " " `d|e` "))

;;; the documents, from the world's source
(check (mapcar #'docex-doc-file (docex-documents))
       '("README.md" "PREFACE.md" "OVERVIEW.md" "LISP-MACHINES.md"))
(check (docex-topic-title (car (docex-doc-topics (docex-find-doc "PREFACE.md")))) "Preface")
(check (and (member "docex.lisp" *docex-world-files* :test #'string=) t) t)
(check (> (length (prin1-to-string (car (docex-doc-topics (docex-find-doc "PREFACE.md"))))) 0) t)  ; prints, and ends

;;; links
(let ((r (docex-resolve "docs/LISP-MACHINES.md#314-applications-macsyma" nil)))
  (check (docex-topic-doc (car r)) "LISP-MACHINES.md")
  (check (cdr r) "314-applications-macsyma")
  (check (and (member "314-applications-macsyma" (docex-topic-anchors (car r)) :test #'string=) t) t))
(check (docex-resolve "world/macsyma.lisp" nil) '(:file "macsyma.lisp"))
(check (stringp (docex-resolve "https://example.org" nil)) t)
(check (stringp (docex-resolve "LICENSE" nil)) t)

;;; looking up: every word, titles first
(let ((found (docex-lookup "keyboard")))
  (check (docex-topic-title (car found)) "Keyboard")
  (check (every (lambda (tp) (search "keyboard" (docex-topic-search-text tp))) found) t))
(check (docex-lookup "zzzz-not-there") nil)
(check (docex-lookup "  ") nil)

;;; layout: items in order, a link underlined, wider text taller
(let* ((tp (car (docex-doc-topics (docex-find-doc "LISP-MACHINES.md"))))
       (small (docex-layout tp 500 nil)) (large (docex-layout tp 500 t))
       (items (aref small 0)))
  (check (let ((ok t)) (dotimes (i (1- (length items))) (when (> (aref (aref items i) 1) (aref (aref items (1+ i)) 1)) (setq ok nil))) ok) t)
  (check (and (find-if (lambda (it) (docex-link-p (aref it 4))) items) t) t)
  (check (> (length (aref small 1)) 1) t)
  (check (> (aref large 2) (* 2 (aref small 2))) t)
  (check (every (lambda (it) (<= (+ (aref it 0) (string-width (aref it 2) (aref it 3))) 520)) (coerce items 'list)) t))

;;; the window: topics shown, history, bookmarks, the command line
(let ((w (make-instance 'docex-window)))
  (reshape-window w 0 0 600 400)
  (let ((a (car (docex-doc-topics (docex-find-doc "README.md"))))
        (b (car (docex-lookup "keyboard"))))
    (docex-show-topic w a)
    (dolist (c (coerce "keyboard" 'list)) (docex-key w (vector ev-key-down (char-code c) 0 0)))
    (check (docex-line w) "keyboard")
    (docex-key w (vector ev-key-down key-return 0 0))
    (check (docex-topic w) b)
    (check (car (docex-candidates w)) "keyboard")
    (check (docex-line w) "")
    (check (docex-bookmarks w) (list b a))
    (docex-do w (list :button (car *docex-buttons*)))          ; Back
    (check (docex-topic w) a)
    (check (docex-bookmarks w) (list a b))
    (docex-do w (list :follow (make-docex-link :target "docs/OVERVIEW.md#the-language")))
    (check (docex-topic-doc (docex-topic w)) "OVERVIEW.md")
    (docex-do w (list :follow (make-docex-link :target "https://example.org")))
    (check (docex-topic-doc (docex-topic w)) "OVERVIEW.md")      ; stays, and says why
    (check (and (search "outside" (docex-message w)) t) t)
    (docex-key w (vector ev-key-down key-page-down 0 0))
    (check (> (docex-scroll w) 0) t)
    (docex-do w (list :button (second *docex-buttons*)))       ; Text size
    (check (docex-large w) t)
    (check (<= (docex-scroll w) (docex-max-scroll w)) t)))

;;; Find in Documents, on any symbol
(check (and (find-command "Find in Documents") t) t)
(check (and (member "Find in Documents" (mapcar #'command-name (applicable-commands 'load-product)) :test #'string=) t) t)
(check (member "Find in Documents" (mapcar #'command-name (applicable-commands :key)) :test #'string=) nil)

(report "docex")
