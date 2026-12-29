;;;; L-2.14y: the connector descriptors set up in Lisp (src/condesc.lisp)
;;;; against C's condesc_setup().
;;;; Run: make && sbcl --script tests/condesc-test.lisp
;;;; Each case opens a copy of the dictionary twice, set up by Lisp and by
;;;; C, and compares every descriptor field by field: the head/dependent
;;;; flags, the upper-case part, its number, the packed lower-case part
;;;; and mask, the hash and the length limit.  The cases: the dictionary
;;;; itself; without UNLIMITED-CONNECTORS (every other connector then
;;;; unlimited); with LENGTH-LIMIT definitions that override one another, a
;;;; wildcard one (ID*), head and dependent connectors, wildcards in the
;;;; lower-case part and one too long.  Then the match of every pair of
;;;; descriptors with the same upper-case part against C's
;;;; easy_match_desc(), parses with both setups, the records the parser
;;;; keeps, and a failed setup.
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
;; L-2.16e: this test checks the parse that a C sentence drives (the
;; components through C's entry points), not PARSE's sentence with no C
;; sentence (tests/lisp-sentence-test.lisp)
(setf *lisp-sentence-parse* nil)
(defsap %cdt-delete "dictionary_delete" sb-alien:void (d :sap))
(defsap %cdt-options-delete "parse_options_delete" sb-alien:void (o :sap))
(defsap %cdt-match "lg_cd_match" sb-alien:int (a :sap) (b :sap))
(defvar *cdt-checks* 0)
(declaim (ftype (function (t t) (values)) cdt-check))
(defun cdt-check (ok message) (incf *cdt-checks*) (unless ok (error "Condesc: ~S" message)) (values))

(defvar *cdt-work* (merge-pathnames "build/condesc-test/" *root*))
(defun cdt-bytes (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence v in) v)))
(defun cdt-write (path bytes)
  (ensure-directories-exist path)
  (with-open-file (out path :element-type '(unsigned-byte 8) :direction :output :if-exists :supersede)
    (write-sequence bytes out)))
(defun cdt-folder (name edit)
  "A copy of data/ in build/condesc-test/NAME/, its 4.0.dict changed by EDIT."
  (let ((folder (merge-pathnames (concatenate 'string name "/") *cdt-work*))
        (source (merge-pathnames "data/en/" *root*)))
    (dolist (f (directory (merge-pathnames "**/*.*" source)))
      (when (pathname-name f)
        (cdt-write (merge-pathnames (concatenate 'string "en/" (enough-namestring f source)) folder) (cdt-bytes f))))
    (cdt-write (merge-pathnames "en/4.0.dict" folder)
               (sb-ext:string-to-octets
                (funcall edit (sb-ext:octets-to-string (cdt-bytes (merge-pathnames "4.0.dict" source)) :external-format :utf-8))
                :external-format :utf-8))
    folder))

(sb-alien:define-alien-routine ("chdir" %cdt-chdir) sb-alien:int (path sb-alien:c-string))
(defun cdt-open (data lisp)
  "Open the dictionary of DATA from within DATA: C looks for it in the
current folder before the data folder it was given."
  (let ((*lisp-condesc* lisp))
    (unwind-protect
         (progn (%cdt-chdir (namestring (truename data))) (open-dictionary data))
      (%cdt-chdir (namestring *root*)))
    (cons *dictionary* *options*)))
(defun cdt-close (pair)
  (let ((d (car pair)))
    (%cdt-delete d) (%cdt-options-delete (cdr pair))
    (cdt-check (null (condesc-table-of d)) "The table goes with its dictionary"))
  (setf *dictionary* nil *options* nil))

(defun cdt-fields (cd)
  (list (condesc-con-num cd) (condesc-string cd) (condesc-hash cd) (condesc-uc cd) (condesc-letters cd)
        (condesc-mask cd) (condesc-flags cd) (condesc-uc-start cd) (condesc-uc-length cd) (condesc-length-limit cd)))

(defun cdt-compare (name data)
  "Lisp's setup of DATA against C's; the limits counted, for the report."
  (let ((lisp (cdt-open data t)) (c (cdt-open data nil)) (limits (make-hash-table)))
    (unwind-protect
         (let ((ta (condesc-table-of (car lisp))) (tc (cd-read (car c))))
           (cdt-check (= 1 (%cd-lisp (car lisp))) (list name :lisp-setup))
           (cdt-check (zerop (%cd-lisp (car c))) (list name :c-setup))
           (cdt-check (= (condesc-table-num-uc ta) (condesc-table-num-uc tc) (%cd-num-uc (car lisp))) (list name :num-uc))
           (cdt-check (= (length (condesc-table-descs ta)) (length (condesc-table-descs tc))) (list name :count))
           (loop for a across (condesc-table-descs ta) for b across (condesc-table-descs tc)
                 for written = (cd-from-c (sb-sys:int-sap (condesc-id a))) do
             (cdt-check (equal (cdt-fields a) (cdt-fields b)) (list name :descriptor (cdt-fields a) (cdt-fields b)))
             (cdt-check (equal (cdt-fields a) (cdt-fields written)) (list name :written (condesc-string a)))
             (cdt-check (= (cd-str-hash (condesc-string a)) (condesc-hash b)) (list name :hash (condesc-string a)))
             (incf (gethash (condesc-length-limit b) limits 0)))
           (format t "~A: ~D descriptors, ~D upper-case parts, the same as C; limits ~{~{~D: ~D~}~^, ~}~%"
                   name (length (condesc-table-descs ta)) (condesc-table-num-uc ta)
                   (sort (loop for k being the hash-keys of limits using (hash-value v) collect (list k v)) #'< :key #'first))
           (values lisp c limits))
      (unless (eq name :keep) (cdt-close lisp) (cdt-close c)))))

(defun cdt-signature (pair text)
  (let ((*dictionary* (car pair)) (*options* (cdr pair)))
    (let ((r (parse text :partial t :diagnostics t)))
      (list (result-linkages r) (result-null-count r) (coerce (result-words r) 'list)
            (mapcar (lambda (l) (list (link-label l) (link-left l) (link-right l))) (result-links r))
            (result-tree r) (result-diagnostics r)))))
(defun cdt-sentences (file limit)
  (with-open-file (in (merge-pathnames file *load-truename*) :external-format :utf-8)
    (loop for line = (read-line in nil) for i from 0 while (and line (< i limit))
          unless (zerop (length (string-trim " " line))) collect line)))

(defun cdt-replace (text old new)
  (let ((i (search old text)))
    (cdt-check i (list :edit old))
    (concatenate 'string (subseq text 0 i) new (subseq text (+ i (length old))))))

(let ((*condesc-errors* nil))
  ;; the dictionary itself, with Lisp's and C's setup
  (multiple-value-bind (limits) (nth-value 2 (cdt-compare "dictionary" (merge-pathnames "data/" *root*)))
    (cdt-check (and (gethash 0 limits) (gethash 1 limits) (gethash 255 limits)) "The dictionary has limits 0, 1 and 255"))
  ;; without UNLIMITED-CONNECTORS, the connectors without a limit get 255
  (let ((limits (nth-value 2 (cdt-compare "no-unlimited"
                                          (cdt-folder "no-unlimited"
                                                      (lambda (text) (cdt-replace text (format nil "~%UNLIMITED-CONNECTORS:") (format nil "~%lgtestunlimited:"))))))))
    (cdt-check (null (gethash 0 limits)) "Without UNLIMITED-CONNECTORS no connector keeps 0"))
  ;; definitions that override one another, wildcard ones, h/d, * in
  ;; the lower-case part, a lower-case part too long.  A wildcard
  ;; definition (a * anywhere in it) is not given an upper-case part with
  ;; h or d connectors (AJ, W, X, S...): there C's result depends on the
  ;; order its qsort() leaves them in (README).
  (cdt-compare "limits"
               (cdt-folder "limits"
                           (lambda (text)
                             (concatenate 'string text "
lgtestcd: hXa+ or dXa- or hXb- or Xab*c+ or Xa*+ or XYZ+ or XYZa- or
  Xabcdefghij+ or IDZZtest+ or IDQq+ or IDQ*z- or hSs+ or dSp*- or Wab+;
LENGTH-LIMIT-3: ID*+ & Ss+ & XYZ+;
LENGTH-LIMIT-2: S+ & IDQ*+;
LENGTH-LIMIT-4: hXa+ & XYZa+ & Y*+;
LENGTH-LIMIT-5: Xabcdefghij+;
"))))
  ;; the match of descriptors with the same upper-case part, against C
  (let* ((pair (cdt-open (merge-pathnames "data/" *root*) t))
         (descs (condesc-table-descs (condesc-table-of (car pair))))
         (groups (make-hash-table)) (pairs 0))
    (unwind-protect
         (progn
           (loop for cd across descs do (push cd (gethash (condesc-uc cd) groups)))
           (loop for group being the hash-values of groups do
             (dolist (a group)
               (dolist (b group)
                 (incf pairs)
                 (cdt-check (eq (cd-match-p a b)
                                (/= 0 (%cdt-match (sb-sys:int-sap (condesc-id a)) (sb-sys:int-sap (condesc-id b)))))
                            (list :match (condesc-string a) (condesc-string b))))))
           (let ((state (sb-ext:seed-random-state 1958)) (n (length descs)))
             (dotimes (i 20000)
               (let ((a (svref descs (random n state))) (b (svref descs (random n state))))
                 (incf pairs)
                 (cdt-check (eq (cd-match-p a b)
                                (/= 0 (%cdt-match (sb-sys:int-sap (condesc-id a)) (sb-sys:int-sap (condesc-id b)))))
                            (list :match (condesc-string a) (condesc-string b))))))
           (format t "~D connector matches the same as C's~%" pairs)
           ;; the parser's records refer to the dictionary's descriptors
           (let ((entry (block found
                          (maphash (lambda (k e) (declare (ignore k))
                                     (when (string= (nd-entry-word e) "LEFT-WALL") (return-from found e)))
                                   (nd-dictionary-entries (nd-state (car pair)))))))
             (labels ((walk (e)
                        (when e
                          (if (= 3 (nd-expression-type e))
                              (cdt-check (eq (nd-expression-descriptor e)
                                             (svref descs (condesc-con-num (nd-expression-descriptor e))))
                                         "A dictionary expression refers to the table's record")
                              (walk (nd-expression-first e)))
                          (walk (nd-expression-next e)))))
               (walk (nd-entry-expression entry)))))
      (cdt-close pair)))
  ;; the same parses with Lisp's setup and C's
  (let ((lisp (cdt-open (merge-pathnames "data/" *root*) t))
        (c (cdt-open (merge-pathnames "data/" *root*) nil))
        (sentences (append (cdt-sentences "judge-sentences.txt" 400) (cdt-sentences "token-sentences.txt" 400))))
    (unwind-protect
         (dolist (text sentences)
           (cdt-check (equal (cdt-signature lisp text) (cdt-signature c text)) (list :parse text)))
      (cdt-close lisp) (cdt-close c))
    (format t "~D sentences parsed the same with Lisp's setup and C's~%" (length sentences)))
  (cdt-check (null *condesc-errors*) (list :unexpected *condesc-errors*))
  ;; a failed setup: no dictionary, no table
  (let ((saved (symbol-function 'cd-build)) (before (hash-table-count *condesc-tables*)))
    (unwind-protect
         (progn
           (setf (symbol-function 'cd-build) (lambda (d) (declare (ignore d)) (error "Injected setup failure")))
           (handler-case (progn (cdt-open (merge-pathnames "data/" *root*) t)
                                (cdt-check nil "A failed setup opens no dictionary"))
             (error () (cdt-check t "A failed setup opens no dictionary")))
           (cdt-check *condesc-errors* "Setup failure recorded")
           (cdt-check (= before (hash-table-count *condesc-tables*)) "No table left by a failed setup"))
      (setf (symbol-function 'cd-build) saved))))
(format t "PASS condesc: ~D checks; every descriptor, matches, parses and a failed setup~%" *cdt-checks*)
