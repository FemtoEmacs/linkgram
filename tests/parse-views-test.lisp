;;;; L-2.15a: the block Lisp packs for parsing has no C copies until a C
;;;; reader asks (src/disjunct-storage.lisp, lg_kd_parse_views()).
;;;; Run: make && sbcl --script tests/parse-views-test.lisp
;;;; An ordinary parse makes none; C's readers of a linkage (the diagram,
;;;; the disjuncts, the links and domains, PostScript, a link's connector
;;;; names, a word's disjunct and its cost) get the copies when they ask,
;;;; and give what they give after C's own loop, which makes them at once;
;;;; the C matcher and the matcher on C's copies ask for them; a failure
;;;; to make them fails the reader.
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
;; L-2.16e: this test checks the parse that a C sentence drives (the
;; components through C's entry points), not PARSE's sentence with no C
;; sentence (tests/lisp-sentence-test.lisp)
(setf *lisp-sentence-parse* nil)
(defsap %pvt-disjunct-str "linkage_get_disjunct_str" sb-sys:system-area-pointer (l :sap) (w sb-alien:int))
(defsap %pvt-disjunct-cost "linkage_get_disjunct_cost" sb-alien:single-float (l :sap) (w sb-alien:int))
(defsap %pvt-llabel "linkage_get_link_llabel" sb-sys:system-area-pointer (l :sap) (i sb-alien:int))
(defsap %pvt-rlabel "linkage_get_link_rlabel" sb-sys:system-area-pointer (l :sap) (i sb-alien:int))
(defsap %pvt-diagram "linkage_print_diagram" sb-sys:system-area-pointer (l :sap) (walls sb-alien:int) (width sb-alien:unsigned-long))
(defsap %pvt-free-diagram "linkage_free_diagram" sb-alien:void (s :sap))
(defsap %pvt-disjuncts "linkage_print_disjuncts" sb-sys:system-area-pointer (l :sap))
(defsap %pvt-free-disjuncts "linkage_free_disjuncts" sb-alien:void (s :sap))
(defsap %pvt-domains "linkage_print_links_and_domains" sb-sys:system-area-pointer (l :sap))
(defsap %pvt-free-domains "linkage_free_links_and_domains" sb-alien:void (s :sap))
(defsap %pvt-postscript "linkage_print_postscript" sb-sys:system-area-pointer (l :sap) (walls sb-alien:int) (header sb-alien:int))
(defsap %pvt-free-postscript "linkage_free_postscript" sb-alien:void (s :sap))
(defsap %pvt-post-processed "sentence_num_linkages_post_processed" sb-alien:int (s :sap))
(defvar *pvt-checks* 0)
(defun pvt-check (ok message) (incf *pvt-checks*) (unless ok (error "Parse views: ~S" message)))
(defvar *pvt-made* 0 "Blocks for parsing given C copies on demand.")
(let ((saved #'kd-ensure-views))
  (setf (symbol-function 'kd-ensure-views)
        (lambda (b) (unless (or (kd-block-views b) (kd-block-pruning b)) (incf *pvt-made*)) (funcall saved b))))

(defun pvt-text (p free) (if (null-sap p) nil (prog1 (c-string p) (funcall free p))))
(defun pvt-read (l what)
  "What C's reader WHAT gives of the linkage L."
  (ecase what
    (:diagram (pvt-text (%pvt-diagram l 1 120) #'%pvt-free-diagram))
    (:disjuncts (pvt-text (%pvt-disjuncts l) #'%pvt-free-disjuncts))
    (:domains (pvt-text (%pvt-domains l) #'%pvt-free-domains))
    (:postscript (pvt-text (%pvt-postscript l 1 0) #'%pvt-free-postscript))
    (:labels (loop for i below (%num-links l)
                   collect (list (c-string (%pvt-llabel l i)) (c-string (%pvt-rlabel l i)))))
    (:words (loop for w below (%num-words l)
                  collect (list (c-string (%pvt-disjunct-str l w)) (%pvt-disjunct-cost l w))))))
(defparameter *pvt-readers* '(:diagram :disjuncts :domains :postscript :labels :words))

(defun pvt-signature (text what &key (limit 3))
  "WHAT of the first LIMIT linkages of TEXT, and whether C copies were
made before the reader asked."
  (let ((s (%sentence-create text *dictionary*)))
    (unwind-protect
         (let* ((code (%sentence-parse s *options*))
                (n (if (plusp code) (min limit (%pvt-post-processed s)) 0))
                (pending (plusp (%kd-parse-pending s))))
           (list code pending
                 (loop for k below n
                       collect (let ((l (%linkage-create k s *options*)))
                                 (unwind-protect (pvt-read l what) (%linkage-delete l))))))
      (%sentence-delete s))))

(open-dictionary)
(let ((sentences (append (with-open-file (in (merge-pathnames "tests/judge-sentences.txt" *root*) :external-format :utf-8)
                           (loop for text = (read-line in nil nil) for i from 0 while (and text (< i 150))
                                 unless (zerop (length text)) collect text))
                         '("The man who came and the woman who left saw the cats and dogs."
                           "These tools helps me write." "John didn't see (a mouse).")))
      (made *pvt-made*))
  ;; an ordinary parse makes no C copies of the block for parsing
  (dolist (text sentences) (parse text))
  (pvt-check (= made *pvt-made*) (list :ordinary-copies (- *pvt-made* made)))
  (format t "~D ordinary parses: no C copies of the block for parsing~%" (length sentences))
  ;; C's readers give what they give after C's own loop
  (dolist (what *pvt-readers*)
    (dolist (text sentences)
      (let* ((before *pvt-made*)
             (lisp (pvt-signature text what))
             (c (let ((*lisp-parse-loop* nil)) (pvt-signature text what))))
        (pvt-check (not (second c)) (list :c-loop-pending text))
        (when (third lisp)
          (pvt-check (second lisp) (list :lazy text))
          (pvt-check (> *pvt-made* before) (list :made-on-demand what text)))
        (pvt-check (equal (cons (first lisp) (cddr lisp)) (cons (first c) (cddr c))) (list :reader what text))))
    (format t "C's reader ~(~A~): the same as after C's loop~%" what))
  ;; the matcher on C's copies, and C's matcher, ask for them
  (dolist (switch '(*lisp-native-parse* *lisp-fast-match*))
    (dolist (text sentences)
      (let ((c (let ((*lisp-parse-loop* nil)) (pvt-signature text :labels)))
            (lisp (progv (list switch) (list nil)
                    (when (eq switch '*lisp-fast-match*) (install-fast-match))
                    (unwind-protect (pvt-signature text :labels)
                      (when (eq switch '*lisp-fast-match*) (let ((*lisp-fast-match* t)) (install-fast-match)))))))
        (pvt-check (equal (cons (first lisp) (cddr lisp)) (cons (first c) (cddr c))) (list :matcher switch text))
        (pvt-check (not (second lisp)) (list :matcher-made-copies switch text))))
    (format t "With ~(~A~) NIL the copies are made for the matcher; the same as C~%" switch)))
;; a failure to make the copies fails the reader, not the parse
(let ((saved (symbol-function 'kd-ensure-views)) (errors *dictionary-storage-errors*))
  (unwind-protect
       (progn
         (setf (symbol-function 'kd-ensure-views) (lambda (b) (declare (ignore b)) (error "Injected copy failure")))
         (let ((s (%sentence-create "The cat sleeps." *dictionary*)))
           (unwind-protect
                (progn
                  (pvt-check (plusp (%sentence-parse s *options*)) "The parse needs no copies")
                  (let ((l (%linkage-create 0 s *options*)))
                    (pvt-check (null-sap (%pvt-disjuncts l)) "A reader fails without its copies")
                    (%linkage-delete l)))
             (%sentence-delete s))))
    (setf (symbol-function 'kd-ensure-views) saved *dictionary-storage-errors* errors)))
(pvt-check (equal '(1 t) (let ((r (pvt-signature "The cat sleeps." :labels))) (list (signum (first r)) (second r))))
           "The next parse is right")
(format t "PASS parse views: ~D checks; ~D blocks for parsing given C copies on demand~%" *pvt-checks* *pvt-made*)
