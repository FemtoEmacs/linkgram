;;;; L-2.14x: the Lisp word index (src/word-index.lisp) against C's tree.
;;;; Run: make && sbcl --script tests/word-index-test.lisp
;;;; Every lookup kind (bare, strict, wildcard, exists) of every dictionary
;;;; word and of strings made from them is compared node by node with
;;;; dict-ram.c's own lookups; C's lookups through the index give the same
;;;; lists; parses with the index and with C's tree are the same; a
;;;; failed lookup fails, without C's tree as fallback.
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
;; L-2.16e: this test checks the parse that a C sentence drives (the
;; components through C's entry points), not PARSE's sentence with no C
;; sentence (tests/lisp-sentence-test.lisp)
(setf *lisp-sentence-parse* nil)
(defsap %wit-delete "dictionary_delete" sb-alien:void (d :sap))
(defsap %wit-options-delete "parse_options_delete" sb-alien:void (o :sap))
(defsap %wit-c-find "lg_nd_c_find" sb-alien:int (d :sap) (s :sap) (kind sb-alien:int) (buf :sap) (cap sb-alien:int))
(defsap %wit-list "lg_nd_lookup_list" sb-sys:system-area-pointer (d :sap) (s :sap))
(defsap %wit-wild "lg_nd_lookup_wild" sb-sys:system-area-pointer (d :sap) (s :sap))
(defsap %wit-has "lg_nd_has_word" sb-alien:int (d :sap) (s :sap))
(defsap %wit-next "lg_nd_list_next" sb-sys:system-area-pointer (n :sap))
(defsap %wit-node "lg_nd_list_node" sb-sys:system-area-pointer (n :sap))
(defsap %wit-exp "lg_nd_list_exp" sb-sys:system-area-pointer (n :sap))
(defsap %wit-free "lg_nd_free_list" sb-alien:void (d :sap) (n :sap))
(defvar *wit-checks* 0)
(defvar *wit-lookups* 0)
(declaim (ftype (function (t t) (values)) wit-check))
(defun wit-check (ok message) (incf *wit-checks*) (unless ok (error "Word index: ~S" message)) (values))

(defvar *wit-buffer* (make-array 200000 :element-type '(unsigned-byte 64)))
(declaim (ftype (function (sb-sys:system-area-pointer octets function) t) wit-with-c-string))
(defun wit-with-c-string (d bytes f)
  "Call F with a NUL-terminated copy of BYTES in C memory."
  (declare (ignore d))
  (let ((v (make-array (1+ (length bytes)) :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace v bytes)
    (sb-sys:with-pinned-objects (v) (funcall f (sb-sys:vector-sap v)))))
(declaim (ftype (function (sb-sys:system-area-pointer octets fixnum) t) wit-c-find))
(defun wit-c-find (d bytes kind)
  "dict-ram.c's lookup KIND of BYTES: the node addresses, in list order."
  (wit-with-c-string d bytes
    (lambda (s)
      (sb-sys:with-pinned-objects (*wit-buffer*)
        (let ((n (%wit-c-find d s kind (sb-sys:vector-sap *wit-buffer*) (length *wit-buffer*))))
          (wit-check (<= n (length *wit-buffer*)) "Oracle buffer large enough")
          (if (= kind 3)
              n
              (loop for i below n collect (aref *wit-buffer* i))))))))
(declaim (ftype (function (sb-sys:system-area-pointer word-index octets fixnum) (values)) wit-compare))
(defun wit-compare (d index bytes kind)
  (incf *wit-lookups*)
  (let ((lisp (wi-lookup index bytes kind)) (c (wit-c-find d bytes kind)))
    (if (= kind 3)
        (wit-check (eq (null lisp) (zerop c)) (list :exists (sb-ext:octets-to-string bytes :external-format :latin-1)))
        (wit-check (equal (mapcar (lambda (n) (aref (word-index-nodes index) n)) lisp) c)
                   (list :lookup kind (sb-ext:octets-to-string bytes :external-format :latin-1)))))
  (values))
(declaim (ftype (function (sb-sys:system-area-pointer word-index octets fixnum) (values)) wit-compare-c-api))
(defun wit-compare-c-api (d index bytes kind)
  "C's own entry points (dictionary_lookup_list, ..._wild, dict_has_word)
now answer from the index: the same nodes as C's tree, with expressions."
  (wit-with-c-string d bytes
    (lambda (s)
      (if (= kind 3)
          (wit-check (eq (/= 0 (%wit-has d s)) (plusp (the fixnum (wit-c-find d bytes 3)))) (list :has bytes))
          (let ((list (if (= kind 2) (%wit-wild d s) (%wit-list d s))))
            (unwind-protect
                 (let ((nodes (loop for n = list then (%wit-next n) until (null-sap n)
                                    do (wit-check (not (null-sap (%wit-exp n))) "Entry has its expression view")
                                    collect (sb-sys:sap-int (%wit-node n)))))
                   (wit-check (equal nodes (wit-c-find d bytes kind)) (list :c-api kind bytes))
                   (wit-check (equal nodes (mapcar (lambda (n) (aref (word-index-nodes index) n))
                                                   (wi-lookup index bytes kind)))
                              (list :c-api-index kind bytes)))
              (%wit-free d list))))))
  (values))

(declaim (ftype (function (octets) list) wit-variants))
(defun wit-variants (w)
  "Search strings made from the dictionary word W."
  (let* ((mark (position 3 w :from-end t)) (base (if mark (subseq w 0 mark) w))
         (half (subseq base 0 (floor (length base) 2)))
         (dot (when mark (let ((v (copy-seq w))) (setf (aref v mark) (char-code #\.)) v))))
    (remove-duplicates
     (remove nil (list w base half dot
                       (concatenate 'octets base #(120))
                       (when (plusp (length base)) (subseq base 0 (1- (length base))))))
     :test #'equalp)))
(declaim (ftype (function (octets) list) wit-wild-variants))
(defun wit-wild-variants (w)
  (let* ((mark (position 3 w :from-end t)) (base (if mark (subseq w 0 mark) w))
         (half (subseq base 0 (max 1 (floor (length base) 2))))
         (star (char-code #\*)) (dot (char-code #\.)))
    (remove-duplicates
     (remove nil (list (concatenate 'octets base (vector star))
                       (concatenate 'octets half (vector star))
                       (when mark (concatenate 'octets half (vector star) (subseq w mark)))
                       (when mark (let ((v (concatenate 'octets half (vector star) (subseq w mark))))
                                    (setf (aref v (1+ (length half))) dot) v))
                       base))
     :test #'equalp)))

(defun wit-open (index)
  (let ((*lisp-storage* t) (*lisp-word-index* index))
    (open-dictionary)
    (cons *dictionary* *options*)))
(defun wit-close (pair)
  (%wit-delete (car pair)) (%wit-options-delete (cdr pair))
  (setf *dictionary* nil *options* nil))

(defun wit-signature (pair text)
  (let ((*dictionary* (car pair)) (*options* (cdr pair)))
    (let ((r (parse text :partial t :diagnostics t)))
      (list (result-linkages r) (result-null-count r) (coerce (result-words r) 'list)
            (mapcar (lambda (l) (list (link-label l) (link-left l) (link-right l))) (result-links r))
            (result-tree r) (result-diagnostics r)))))

(defun wit-sentences (file limit)
  (with-open-file (in (merge-pathnames file *load-truename*) :external-format :utf-8)
    (loop for line = (read-line in nil) for i from 0 while (and line (< i limit))
          unless (zerop (length (string-trim " " line))) collect line)))

(let ((indexed (wit-open t)) (plain (wit-open nil)) (*word-index-errors* nil))
  (unwind-protect
       (let* ((d (car indexed)) (index (nd-dictionary-index (nd-state d))) (count 0))
         (wit-check (= 1 (%nd-indexed d)) "C looks words up in the Lisp index")
         (wit-check (zerop (%nd-indexed (car plain))) "*LISP-WORD-INDEX* NIL keeps C's tree")
         (wit-check (null (nd-dictionary-index (nd-state (car plain)))) "No index built for C's tree")
         (wit-check (typep index 'word-index) "Index built at import")
         (setf count (length (word-index-words index)))
         (wit-check (= count (hash-table-count (nd-dictionary-entries (nd-state d)))) "One node per entry")
         ;; every word, and strings made from it, with each lookup kind
         (loop for w across (word-index-words index) for i from 0 do
           (dolist (s (wit-variants w))
             (dolist (kind '(0 1 3)) (wit-compare d index s kind)))
           (when (zerop (mod i 7))
             (dolist (s (wit-wild-variants w)) (wit-compare d index s 2)))
           (when (zerop (mod i 97))
             (dolist (s (wit-variants w))
               (dolist (kind '(0 3)) (wit-compare-c-api d index s kind)))
             (dolist (s (wit-wild-variants w)) (wit-compare-c-api d index s 2))))
         ;; strings that are not words, bytes above 127, the empty string
         (let ((state (sb-ext:seed-random-state 2014)))
           (dolist (text '("" "*" "*.v" "." ".v" "a*" "café" "naïve" "’s" "don't" "LEFT-WALL"
                           "UNKNOWN-WORD" "<noun-main-s>" "zzzzzz" "ÿ" "Ω*" "run.*" "run*.v" "1st"))
             (let ((s (wi-octets text)))
               (dolist (kind '(0 1 2 3)) (wit-compare d index s kind))
               (dolist (kind '(0 2 3)) (wit-compare-c-api d index s kind))))
           (dotimes (i 5000)
             (let ((s (make-array (random 6 state) :element-type '(unsigned-byte 8))))
               (dotimes (j (length s)) (setf (aref s j) (+ 1 (random 255 state))))
               (dolist (kind '(0 1 2 3)) (wit-compare d index s kind)))))
         ;; the same parses with the index and with C's tree
         (let ((sentences (append (wit-sentences "token-sentences.txt" 1500)
                                  (wit-sentences "judge-sentences.txt" 300))))
           (dolist (text sentences)
             (wit-check (equal (wit-signature indexed text) (wit-signature plain text)) (list :parse text)))
           (format t "~D sentences parsed the same with the index and C's tree~%" (length sentences)))
         ;; L-2.15c: the sentence's copies of a word's expressions, made from
         ;; the records, against those made from C's views (lx-copy-exp);
         ;; word_contains() against C's
         (let ((s (%sentence-create "The cat sleeps." d)) (opts (cdr indexed)) (copies 0) (contains 0))
           (unwind-protect
                (let ((*sent* s))
                  (labels ((same (a b)
                             (cond ((and (null-sap a) (null-sap b)) t)
                                   ((or (null-sap a) (null-sap b)) nil)
                                   (t (and (loop for f below 5 always (= (%nd-field a f) (%nd-field b f)))
                                           (= (%nd-cost a) (%nd-cost b))
                                           (if (= 3 (%nd-field a 0))
                                               (sb-sys:sap= (%nd-edge a 2) (%nd-edge b 2))
                                               (same (%nd-edge a 1) (%nd-edge b 1)))
                                           (same (%nd-edge a 0) (%nd-edge b 0)))))))
                    (loop for w across (word-index-words index) for i from 0 when (zerop (mod i 11)) do
                      (let* ((text (sb-ext:octets-to-string (subseq w 0 (or (position 3 w) (length w))) :external-format :utf-8))
                             (lisp '()) (c '()))
                        (wi-map-entries text nil opts (lambda (name copy) (push (cons (sb-sys:sap-int name) copy) lisp)))
                        (let ((entries (%lx-lookup s text 0)))
                          (unwind-protect
                               (loop for dn = entries then (%lx-next dn) until (null-sap dn)
                                     do (push (cons (sb-sys:sap-int (%lx-name dn)) (lx-copy-exp (%lx-exp dn) opts)) c))
                            (%lx-free s entries)))
                        (wit-check (= (length lisp) (length c)) (list :copies text))
                        (loop for (na . ea) in lisp for (nb . eb) in c do
                          (incf copies)
                          (wit-check (and (= na nb) (same ea eb)) (list :copy text)))
                        (dolist (macro '("<marker-entity>" "<marker-common-entity>" "<noun-main-s>" "<verb-ico>" "LEFT-WALL"))
                          (incf contains)
                          (wit-check (= (wi-word-contains text macro) (%tok-word-contains s text macro))
                                     (list :word-contains text macro)))))))
             (%sentence-delete s))
           (format t "~D expression copies made from the records the same as from C's views; ~D word_contains() the same~%"
                   copies contains))
         ;; a failed copy of an expression (L-2.15c: from the dictionary's
         ;; record): no entry, the parse fails, as C
         ;; (L-2.15d: SE-COPY, into the sentence's own records)
         (let ((saved (symbol-function 'wi-copy-expression)) (saved-se (symbol-function 'se-copy))
               (*dictionary-storage-errors* nil))
           (unwind-protect
                (progn
                  (setf (symbol-function 'wi-copy-expression)
                        (lambda (&rest args) (declare (ignore args)) (error "Injected read failure"))
                        (symbol-function 'se-copy)
                        (lambda (&rest args) (declare (ignore args)) (error "Injected read failure")))
                  (let* ((*dictionary* d) (*options* (cdr indexed))
                         (r (parse "The cat sleeps." :diagnostics t)))
                    (wit-check *dictionary-storage-errors* "Lisp-side read failure recorded")
                    (wit-check (minusp (parse-integer (second (assoc "parser-code" (result-diagnostics r) :test #'string=))))
                               "Lisp-side read failure aborts the parse")))
             (setf (symbol-function 'wi-copy-expression) saved (symbol-function 'se-copy) saved-se)))
         ;; a failed lookup from C: no list, and no fallback to C's tree
         (let ((saved (symbol-function 'wi-find-for-c)))
           (unwind-protect
                (progn
                  (setf (symbol-function 'wi-find-for-c)
                        (lambda (&rest args) (declare (ignore args)) (error "Injected lookup failure")))
                  (wit-with-c-string d (wi-octets "cat")
                    (lambda (s) (wit-check (null-sap (%wit-list d s)) "Failed index lookup gives no list")))
                  (wit-check *word-index-errors* "Index failure recorded"))
             (setf (symbol-function 'wi-find-for-c) saved)))
         (format t "~D nodes; ~D lookups compared with C's tree~%" count *wit-lookups*))
    (wit-close indexed) (wit-close plain)))
(format t "PASS word-index: ~D checks; bare, strict, wildcard and exists lookups, C's API, parses and failures~%" *wit-checks*)
