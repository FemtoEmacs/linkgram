;;;; L-2.15e: a linkage made in Lisp keeps its links, words and paths in its
;;;; record; C gets copies of them only when it reads them (lg_lk_views()).
;;;; sbcl --script tests/linkage-contents-test.lisp [SENTENCES]
;;;; An ordinary parse makes no copies; linkgram's results, and what C's
;;;; readers of a linkage give (its words, link labels and ends, the
;;;; diagram, the disjuncts, the links and domains, PostScript, the
;;;; constituent tree), are the same as with the copies made at once
;;;; (*lisp-linkage-contents* NIL); a failure to make them fails the reader.
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
;; L-2.16e: this test checks the parse that a C sentence drives (the
;; components through C's entry points), not PARSE's sentence with no C
;; sentence (tests/lisp-sentence-test.lisp)
(setf *lisp-sentence-parse* nil)
(defsap %lct-diagram "linkage_print_diagram" sb-sys:system-area-pointer (l :sap) (walls sb-alien:int) (width sb-alien:unsigned-long))
(defsap %lct-free-diagram "linkage_free_diagram" sb-alien:void (s :sap))
(defsap %lct-disjuncts "linkage_print_disjuncts" sb-sys:system-area-pointer (l :sap))
(defsap %lct-free-disjuncts "linkage_free_disjuncts" sb-alien:void (s :sap))
(defsap %lct-domains "linkage_print_links_and_domains" sb-sys:system-area-pointer (l :sap))
(defsap %lct-free-domains "linkage_free_links_and_domains" sb-alien:void (s :sap))
(defsap %lct-postscript "linkage_print_postscript" sb-sys:system-area-pointer (l :sap) (walls sb-alien:int) (header sb-alien:int))
(defsap %lct-free-postscript "linkage_free_postscript" sb-alien:void (s :sap))
(defsap %lct-post-processed "sentence_num_linkages_post_processed" sb-alien:int (s :sap))
(defsap %lct-field "lg_so_sentence_raw" (sb-alien:signed 64) (s :sap) (f sb-alien:int))

(defvar *lct-checks* 0)
(declaim (ftype (function (t t) (values)) lct-check))
(defun lct-check (ok message)
  (incf *lct-checks*)
  (unless ok (error "Linkage contents: ~S" message))
  (values))

(defvar *lct-copies* 0 "Linkages whose contents were given to C in full.")
(let ((saved #'lk-publish))
  (setf (symbol-function 'lk-publish)
        (lambda (r l &optional lazy) (unless lazy (incf *lct-copies*)) (funcall saved r l lazy))))

(declaim (ftype (function (sb-sys:system-area-pointer function) (or null string)) lct-text))
(defun lct-text (p free) (if (null-sap p) nil (prog1 (c-string p) (funcall free p))))

(declaim (ftype (function (sb-sys:system-area-pointer keyword) t) lct-read))
(defun lct-read (l what)
  "What C's reader WHAT gives of the linkage L."
  (ecase what
    (:words (loop for w below (%num-words l) collect (%word l w)))
    (:links (loop for i below (%num-links l) collect (list (%link-label l i) (%link-lword l i) (%link-rword l i))))
    (:diagram (lct-text (%lct-diagram l 1 120) #'%lct-free-diagram))
    (:disjuncts (lct-text (%lct-disjuncts l) #'%lct-free-disjuncts))
    (:domains (lct-text (%lct-domains l) #'%lct-free-domains))
    (:postscript (lct-text (%lct-postscript l 1 0) #'%lct-free-postscript))
    (:tree (lct-text (%tree l 1) #'%free-tree))))
(defparameter *lct-readers* '(:words :links :diagram :disjuncts :domains :postscript :tree))

(declaim (ftype (function (string keyword &key (:limit fixnum)) list) lct-signature))
(defun lct-signature (text what &key (limit 3))
  "WHAT of the first LIMIT linkages of TEXT, each with whether its contents
were pending before the reader and after it."
  (let ((s (%sentence-create text *dictionary*)))
    (unwind-protect
         (let* ((code (%sentence-parse s *options*))
                (n (if (plusp code) (min limit (%lct-post-processed s)) 0)))
           (list code
                 (loop for k below n
                       collect (let ((l (%linkage-create k s *options*)))
                                 (unwind-protect
                                      (let* ((before (%lk-views-pending l))
                                             (value (lct-read l what)))
                                        (list before (%lk-views-pending l) value))
                                   (%linkage-delete l))))))
      (%sentence-delete s))))

(declaim (ftype (function (string) list) lct-result))
(defun lct-result (text)
  (let ((r (parse text :partial t :diagnostics t)))
    (list (result-linkages r) (result-null-count r) (coerce (result-words r) 'list) (coerce (result-spans r) 'list)
          (mapcar (lambda (l) (list (link-label l) (link-left l) (link-right l))) (result-links r))
          (result-tree r) (result-diagnostics r))))

(open-dictionary)
(let* ((file (or (second sb-ext:*posix-argv*)
                 (namestring (merge-pathnames "tests/token-sentences.txt" *root*))))
       (corpus (with-open-file (in file :external-format :utf-8)
                 (loop for line = (read-line in nil nil) for i from 0 while (and line (< i 600))
                       unless (zerop (length line)) collect line)))
       (judged (with-open-file (in (merge-pathnames "tests/judge-sentences.txt" *root*) :external-format :utf-8)
                 (loop for text = (read-line in nil nil) for i from 0 while (and text (< i 150))
                       unless (zerop (length text)) collect text)))
       (special '("The man who came and the woman who left saw the cats and dogs."
                  "These tools helps me write." "John didn't see (a mouse)." "Kelvin can't read BRCA1-positive."
                  "The café serves coffee." "\"T\" this is a flattening test"))
       (sentences (append judged special)))
  ;; 1. an ordinary parse gives C no copies of its linkages' contents
  (let ((copies *lct-copies*))
    (dolist (text corpus) (parse text :partial t))
    (lct-check (= copies *lct-copies*) (list :ordinary-copies (- *lct-copies* copies)))
    (format t "~D ordinary parses: no C copies of the linkages' contents~%" (length corpus)))
  ;; 2. linkgram's results: the same with the copies made at once, read from
  ;; the records and through C's linkage API
  (let ((time-lazy 0) (time-at-once 0))
    (dolist (text (append corpus special))
      (let* ((start (get-internal-real-time))
             (lazy (lct-result text))
             (middle (get-internal-real-time))
             (at-once (let ((*lisp-linkage-contents* nil)) (lct-result text))))
        (incf time-lazy (- middle start))
        (incf time-at-once (- (get-internal-real-time) middle))
        (lct-check (equal lazy at-once) (list :result text))
        (lct-check (equal lazy (let ((*lisp-result* nil)) (lct-result text))) (list :c-api text))))
    (format t "~D results the same with the contents copied at once and through C's API; ~,2F s against ~,2F s~%"
            (+ (length corpus) (length special))
            (/ time-lazy internal-time-units-per-second) (/ time-at-once internal-time-units-per-second)))
  ;; 3. C's readers: the copies made when they ask, and what they give the same
  (dolist (what *lct-readers*)
    (let ((made 0))
      (dolist (text sentences)
        (let* ((copies *lct-copies*)
               (lazy (lct-signature text what))
               (copied (- *lct-copies* copies))
               (at-once (let ((*lisp-linkage-contents* nil)) (lct-signature text what))))
          (lct-check (= (first lazy) (first at-once)) (list :code what text))
          (loop for (before after value) in (second lazy)
                for (before-c after-c value-c) in (second at-once) do
                  (lct-check (= 1 before) (list :pending what text))
                  ;; the constituent tree is made in Lisp, from the record
                  (lct-check (= (if (eq what :tree) 1 0) after) (list :made what text))
                  (lct-check (and (= 0 before-c) (= 0 after-c)) (list :at-once what text))
                  (lct-check (equal value value-c) (list :reader what text value value-c))
                  (incf made))
          (if (eq what :tree)
              (lct-check (zerop copied) (list :tree-copies text))
              (lct-check (>= copied (length (second lazy))) (list :copies what text)))))
      (format t "C's reader ~(~A~): ~D linkages ~:[given their copies on demand~;made in Lisp with no copies~], the same as at once~%"
              what made (eq what :tree)))))

;;; 4. a failure to make the copies fails the reader, and is a post-processing error
(let ((saved (symbol-function 'lk-publish)) (errors (length *linkage-storage-errors*)))
  (let ((s (%sentence-create "The cat sleeps on the mat." *dictionary*)))
    (unwind-protect
         (progn
           (lct-check (plusp (%sentence-parse s *options*)) "The parse needs no copies")
           (let ((l (%linkage-create 0 s *options*)))
             (lct-check (= 1 (%lk-views-pending l)) "Pending after linkage_create()")
             (unwind-protect
                  (setf (symbol-function 'lk-publish)
                        (lambda (r l &optional lazy)
                          (if lazy (funcall saved r l lazy) (error "Injected copy failure"))))
               (lct-check (zerop (%lk-views-now l)) "A failed copy is reported")
               (lct-check (= 1 (%lk-views-pending l)) "A failed copy stays pending")
               (lct-check (= 1 (%lct-field s 11)) "A failed copy is a post-processing error")
               (lct-check (> (length *linkage-storage-errors*) errors) "A failed copy is recorded")
               (setf (symbol-function 'lk-publish) saved))
             (lct-check (= 1 (%lk-views-now l)) "The copy is made once the failure is gone")
             (lct-check (zerop (%lk-views-pending l)) "Nothing pending after the copy")
             (%linkage-delete l)))
      (setf (symbol-function 'lk-publish) saved)
      (%sentence-delete s))))
(lct-check (equal (lct-result "The cat sleeps on the mat.")
                  (let ((*lisp-linkage-contents* nil)) (lct-result "The cat sleeps on the mat.")))
           "The next parse is right")
(format t "Failures: a failed copy is reported, stays pending and is made later~%")
(format t "PASS linkage contents: ~D checks; ~D linkages given C copies of their contents~%" *lct-checks* *lct-copies*)
