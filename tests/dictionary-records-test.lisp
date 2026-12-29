;;;; L-2.17a: the dictionary's words and expressions made in Lisp
;;;; (src/dictionary-records.lisp).
;;;; Run: make && sbcl --script tests/dictionary-records-test.lisp
;;;; tests/dict-test.lisp compares whole dictionaries with C's.  Here: C has
;;;; no node of the dictionary after it opens and after parses; costs and
;;;; subscripts are read as C reads them; the descriptors are those of C's
;;;; nodes; results are the same with the switch on and off; a failure while
;;;; the files are read, or in C's copy, fails and leaves nothing behind.
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
(defsap %drt-delete "dictionary_delete" sb-alien:void (d :sap))
(defsap %drt-options-delete "parse_options_delete" sb-alien:void (o :sap))
(defsap %drt-pending "lg_nd_tree_pending" sb-alien:int (d :sap))
(defsap %drt-records "lg_nd_view_records" sb-alien:unsigned-long-long (d :sap))
(defsap %drt-strtof "lg_dict_strtof" sb-alien:int (s utf8) (r :sap))
(defsap %drt-has "lg_nd_has_word" sb-alien:int (d :sap) (s utf8))
(defvar *drt-checks* 0)
(declaim (type fixnum *drt-checks*))
(declaim (ftype (function (t t) (values)) drt-check))
(defun drt-check (ok what) (incf *drt-checks*) (unless ok (error "Dictionary records: ~S" what)) (values))

(declaim (ftype (function (simple-string) (or null single-float)) drt-c-cost))
(defun drt-c-cost (s)
  (let ((v (make-array 1 :element-type 'single-float :initial-element 0.0f0)))
    (sb-sys:with-pinned-objects (v)
      (if (zerop (%drt-strtof s (sb-sys:vector-sap v))) nil (aref v 0)))))
;; every number of up to 5 characters made of these, and longer ones
(labels ((try (s) (drt-check (eql (dr-cost s) (drt-c-cost s)) (list :cost s (dr-cost s) (drt-c-cost s))))
         (extend (s n)
           (try s)
           (unless (zerop n)
             (loop for ch across "0159." do (extend (concatenate 'string s (string ch)) (1- n))))))
  (dolist (sign '("" "-" "+")) (extend sign 5))
  (dotimes (i 1000) (try (format nil "~,4F" (/ i 97.0))) (try (format nil "~D.~5,'0D" (mod i 120) (* i 91)))))

(declaim (ftype (function (t) list) drt-tree))
(defun drt-tree (e)
  "A sentence result, to compare."
  (list (result-linkages e) (result-null-count e) (coerce (result-words e) 'list)
        (mapcar (lambda (l) (list (link-label l) (link-left l) (link-right l))) (result-links e)) (result-tree e)))
(declaim (ftype (function (nd-expression nd-expression) boolean) drt-same))
(defun drt-same (a b)
  (and (= (nd-expression-type a) (nd-expression-type b)) (= (nd-expression-tag a) (nd-expression-tag b))
       ;; an operator with no tag: C leaves the tag's number as the pool's
       ;; memory has it
       (or (= (nd-expression-id a) (nd-expression-id b))
           (and (/= 3 (nd-expression-type a)) (zerop (nd-expression-tag a))))
       (= (nd-expression-cost a) (nd-expression-cost b))
       (if (= 3 (nd-expression-type a))
           (let ((x (nd-expression-descriptor a)) (y (nd-expression-descriptor b)))
             ;; every field but the address of C's descriptor
             (and (= (condesc-con-num x) (condesc-con-num y)) (string= (condesc-string x) (condesc-string y))
                  (= (condesc-hash x) (condesc-hash y)) (= (condesc-uc x) (condesc-uc y))
                  (= (condesc-letters x) (condesc-letters y)) (= (condesc-mask x) (condesc-mask y))
                  (= (condesc-flags x) (condesc-flags y)) (= (condesc-length-limit x) (condesc-length-limit y))))
           (loop for x = (nd-expression-first a) then (nd-expression-next x)
                 for y = (nd-expression-first b) then (nd-expression-next y)
                 while (and x y) always (drt-same x y)
                 finally (return (and (null x) (null y)))))))

(let ((sentences (with-open-file (in (merge-pathnames "tests/judge-sentences.txt" *root*) :external-format :utf-8)
                   (loop for line = (read-line in nil) repeat 300 while line collect line)))
      (made nil) (made-options nil) (results nil))
  (drt-check (= 300 (length sentences)) "300 sentences")
  (open-dictionary)
  (setf made *dictionary* made-options *options*)
  (drt-check (= 1 *dr-dictionaries*) "The words are made in Lisp")
  (setf results (mapcar (lambda (s) (drt-tree (parse s :partial t))) sentences))
  (drt-check (null *lisp-sentence-errors*) "No parse left to C")
  (drt-check (= 1 (%drt-has made "cat")) "C asks the Lisp index for a word")
  (drt-check (zerop (%drt-has made "no-such-word")) "C asks the Lisp index for a word it lacks")
  (drt-check (/= 0 (%drt-pending made)) "No C tree after opening, 300 parses and lookups")
  (drt-check (zerop (%drt-records made)) "No C expression either")
  ;; the switch off: C makes the nodes and Lisp imports them
  (let ((*lisp-dictionary-records* nil)) (open-dictionary))
  (drt-check (= 1 *dr-dictionaries*) "The switch leaves the nodes to C")
  (drt-check (zerop (%drt-pending *dictionary*)) "C has its tree then")
  (drt-check (equal results (mapcar (lambda (s) (drt-tree (parse s :partial t))) sentences)) "The same parses")
  (let ((a (nd-dictionary-index (nd-state made))) (b (nd-dictionary-index (nd-state *dictionary*))))
    (drt-check (equalp (word-index-words a) (word-index-words b)) "The same words in order")
    (drt-check (and (= (word-index-root a) (word-index-root b)) (equalp (word-index-left a) (word-index-left b))
                    (equalp (word-index-right a) (word-index-right b)))
               "The same tree")
    (loop for x across (word-index-entries a) for y across (word-index-entries b) do
      (drt-check (and (equal (nd-entry-word x) (nd-entry-word y)) (equal (nd-entry-file x) (nd-entry-file y))
                      (drt-same (nd-entry-expression x) (nd-entry-expression y)))
                 (list :entry (nd-entry-word x)))))
  (%drt-delete *dictionary*) (%drt-options-delete *options*)
  ;; a failed copy fails the C reader, and can be asked for again
  (let ((saved (symbol-function 'nd-build-tree)) (*dictionary-storage-errors* nil))
    (unwind-protect
         (progn (setf (symbol-function 'nd-build-tree) (lambda (d) (declare (ignore d)) (error "Injected tree failure")))
                (drt-check (null-sap (%nd-root made)) "No tree from a failed copy")
                (drt-check *dictionary-storage-errors* "The failure is recorded")
                (drt-check (/= 0 (%drt-pending made)) "The copy is still to be made"))
      (setf (symbol-function 'nd-build-tree) saved)))
  (drt-check (not (null-sap (%nd-root made))) "The tree is made when asked again")
  (drt-check (zerop (%drt-pending made)) "It is not pending any more")
  (%drt-delete made) (%drt-options-delete made-options)
  (setf *dictionary* nil *options* nil *sentence-facts* nil)
  (drt-check (zerop (hash-table-count *native-dictionaries*)) "Nothing kept of the closed dictionaries")
  ;; a failure while the files are read
  (let ((saved (symbol-function 'dr-insert)))
    (unwind-protect
         (progn (setf (symbol-function 'dr-insert) (lambda (&rest args) (declare (ignore args)) (error "Injected insert failure")))
                (drt-check (null-sap (%dictionary-create "en")) "A failed reading opens no dictionary"))
      (setf (symbol-function 'dr-insert) saved)))
  (drt-check (null *dr-builder*) "No builder left")
  (drt-check (zerop (hash-table-count *native-dictionaries*)) "Nothing kept of the failed one"))
;; found-from-another-folder: C finds the dictionary as ./en from the current
;; folder, which is not the one Lisp started in; the word files are there
(sb-alien:define-alien-routine ("chdir" %drt-chdir) sb-alien:int (path sb-alien:c-string))
(let ((made *dr-dictionaries*))
  (unwind-protect
       (progn (%drt-chdir (namestring (merge-pathnames "data/" *root*)))
              (let ((d (%dictionary-create "en")))
                (drt-check (not (null-sap d)) "The dictionary opens from its own folder")
                (%drt-delete d)))
    (%drt-chdir (namestring *root*)))
  (drt-check (= (1+ made) *dr-dictionaries*) "Its words are made in Lisp"))
(drt-check (null *dictionary-storage-errors*) "No storage errors")
(format t "PASS dictionary-records: ~D checks; no C nodes, costs, entries, descriptors, parses and failures~%" *drt-checks*)
