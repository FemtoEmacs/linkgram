;;;; Copyright (c) 2004 Daniel Sleator, David Temperley and John Lafferty.
;;;; Copyright (c) 2008-2014 Linas Vepstas; 2014 Amir Plivatsky.
;;;; Translation under LGPL 2.1; see COPYING and the original C notices.
;;;; L-2.17a: the dictionary's words and expressions, made in Lisp.
;;;;
;;;; Until L-2.16e the Lisp reader (src/dict.lisp) had C make each node of
;;;; the dictionary, one call a node, and the import read all of them back,
;;;; one call a field: 1.3 million calls to open the English dictionary.
;;;; Here the reader's steps make Lisp records at once.  A DR-BUILDER holds
;;;; the dictionary while its files are read; each function below does what
;;;; the C function named in its comment does (read-dict.c, dict-ram.c,
;;;; idiom.c, word-file.c), in the same order, so that the expressions,
;;;; their sharing, the numbers of the connectors, the idioms and the tree
;;;; of words are the same.  DR-FINISH gives them to the dictionary's
;;;; ND-DICTIONARY and WORD-INDEX.
;;;;
;;;; C has no words nor expressions of this dictionary.  A C reader of its
;;;; tree calls lg_nd_tree() first, and Lisp gives C a copy then
;;;; (ND-BUILD-TREE); no parse does.  C still makes the connectors'
;;;; descriptors (one call a connector name), the dialect tags and the
;;;; defines, and all of a generation dictionary.  The affix file has its
;;;; own records (src/word-patterns.lisp, L-2.17d).
;;;; *LISP-DICTIONARY-RECORDS* NIL has C make the nodes, as before.
;;;; tests/dict-test.lisp and tests/dictionary-records-test.lisp compare
;;;; whole dictionaries with those C reads.
(in-package #:linkgram)
(declaim (optimize (safety 1) (debug 1) (speed 2)))

(defsap %dr-mode "lg_dict_records_mode" sb-alien:int (d :sap))
(defsap %dr-condesc "lg_dict_condesc" sb-sys:system-area-pointer (d :sap) (name utf8))
(defsap %dr-dialect-tag "lg_dict_dialect_tag" sb-alien:int (d :sap) (token utf8) (bad (* sb-alien:char)))
(defsap %dr-test "lg_dict_test_enabled" sb-alien:int (name utf8))
(defsap %dr-data-path "lg_dict_data_path" utf8)
(defsap %dr-ready "lg_nd_lisp_ready" sb-alien:void (d :sap) (entries sb-alien:int))
(defsap %dr-new-node "lg_nd_new_node" sb-sys:system-area-pointer (d :sap) (word :sap) (file utf8))
(defsap %dr-link "lg_nd_link" sb-alien:void (n :sap) (left :sap) (right :sap))
(defsap %dr-set-root "lg_nd_set_root" sb-alien:void (d :sap) (n :sap))
(defsap %dr-macro-tag "lg_nd_macro_tag" sb-alien:void (d :sap) (name utf8))
(defsap %dr-idiom "lg_nd_idiom" sb-alien:void (d :sap) (name utf8))

(defconstant +max-word+ 1024 "MAX_WORD in dict-defines.h, in bytes.")
(defconstant +max-sentence+ 254 "MAX_SENTENCE in connectors.h.")
(declaim (type fixnum *dr-dictionaries*))
(defvar *dr-dictionaries* 0 "Dictionaries whose words were made in Lisp.")

(defun dr-begin (d)
  "A builder for the dictionary D, or NIL when C must make its nodes: the
affix file, a generation dictionary, or a part of its storage left to C."
  (when (and *lisp-dictionary-records* *nd-installed* *condesc-installed*)
    (let ((mode (%dr-mode d)))
      (when (logtest mode 1)
        (make-dr-builder d (/= 0 (%nd-char-signed)) (logtest mode 2))))))

(defun dr-note-define (b name value)
  "Keep a #define beside C's own table: DR-DUPLICATE-ERROR reads one."
  (push (cons name value) (dr-builder-defines b))
  (values))

;;; Words, as bytes

(declaim (ftype (function (octets) octets) dr-patch-subscript))
(defun dr-patch-subscript (v)
  "patch_subscript(): the last dot becomes the subscript mark, unless it
ends V or a digit or a byte above 127 follows.  Changes V."
  (let ((dot (position (char-code #\.) v :from-end t)))
    (when (and dot (< (1+ dot) (length v)))
      (let ((after (aref v (1+ dot))))
        (unless (or (> after 127) (<= (char-code #\0) after (char-code #\9)))
          (setf (aref v dot) 3)))))
  v)

(declaim (ftype (function (octets) simple-string) dr-text))
(defun dr-text (v) (coerce (sb-ext:octets-to-string v :external-format :utf-8) 'simple-string))

(declaim (ftype (function (octets) boolean) dr-underbar-p))
(defun dr-underbar-p (v)
  "contains_underbar(): V is an idiom."
  (and (plusp (length v)) (/= (aref v 0) (char-code #\_))
       (loop for i of-type fixnum from 1 below (length v)
             for b = (aref v i)
             do (cond ((= b 3) (return nil))
                      ((and (= b (char-code #\_)) (/= (aref v (1- i)) (char-code #\\))) (return t))))))

;;; Expressions (dict-ram.c)

(declaim (ftype (function (fixnum t &optional fixnum fixnum) nd-expression) dr-operator))
(defun dr-operator (type first &optional (tag 0) (id 0))
  (make-nd-expression :type type :position 0 :tag tag :id id :far 0 :cost 0.0f0 :first first))

(defun dr-join (a b type)
  "make_join_node(): A's next operand is B from now on."
  (setf (nd-expression-next a) b)
  (dr-operator type a))

(defun dr-zeroary () (dr-operator +and-type+ nil))

(defun dr-optional (e) (dr-join (dr-zeroary) e +or-type+))

(declaim (ftype (function (dr-builder simple-string) condesc) dr-condesc))
(defun dr-condesc (b name)
  "condesc_add(): NAME's descriptor, made and numbered when NAME is new."
  (let ((table (dr-builder-condescs b)))
    (or (gethash name table)
        (let ((cd (%make-condesc :id (if (dr-builder-classes b) 0 ; C needs none
                                         (sb-sys:sap-int (%dr-condesc (dr-builder-dict b) name)))
                                 :con-num (hash-table-count table) :string name
                                 :hash (cd-str-hash name))))
          (push cd (dr-builder-condesc-list b))
          (setf (gethash name table) cd)))))

(declaim (ftype (function (dr-builder simple-string character fixnum) nd-expression) dr-connector-node))
(defun dr-connector-node (b name direction multi)
  "make_connector_node()."
  (make-nd-expression :type 3 :position 0 :tag multi :id (char-code direction) :far 0 :cost 0.0f0
                      :descriptor (dr-condesc b name)))

(defun dr-connector (b token)
  "lg_dict_connector(): TOKEN is a valid connector, its direction last."
  (let* ((n (1- (length token))) (direction (char token n))
         (multi (if (char= (char token 0) #\@) 1 0))
         (name (subseq token multi n)))
    (if (char= direction #\$)
        (let* ((plus (dr-connector-node b name #\+ multi)) (minus (dr-connector-node b name #\- multi)))
          (dr-join plus minus +or-type+))
        (dr-connector-node b name direction multi))))

(declaim (ftype (function (dr-builder octets fixnum) list) dr-find))
(defun dr-find (b s kind)
  "WI-FIND on the tree as it is while the files are read."
  (let ((signed (dr-builder-signed-char b)))
    (labels ((visit (n acc)
               (loop (when (null n) (return-from visit acc))
                     (let ((m (wi-order s (dr-node-octets n) kind signed)))
                       (cond ((zerop m) (return))
                             ((plusp m) (setf n (dr-node-right n)))
                             (t (setf n (dr-node-left n))))))
               (visit (dr-node-left n) (cons n (visit (dr-node-right n) acc)))))
      (visit (dr-builder-root b) '()))))

(defun dr-word-reference (b token)
  "lg_dict_word_ref(): the expression of the word TOKEN, under a node that
holds its macro tag; then 0, or 1 when it is not defined, 2 when twice."
  (let ((found (dr-find b (dr-patch-subscript (wi-octets token)) 1)))
    (cond ((null found) (values nil 1))
          ((rest found) (values nil 2))
          (t (let ((id 0) (node (first found)))
               (declare (fixnum id))
               (when (dr-builder-macros-p b)
                 (setf id (dr-builder-macro-count b))
                 (push (dr-node-word node) (dr-builder-macros b))
                 (incf (dr-builder-macro-count b)))
               ;; C has no tag for the first macro: its number is 0
               (values (dr-operator +and-type+ (dr-node-expression node) (if (zerop id) 0 2) id) 0))))))

(declaim (ftype (function (simple-string) (or null single-float)) dr-cost))
(defun dr-cost (token)
  "strtofC(): the number TOKEN (a sign, digits and points), with the same
single-float sums; NIL when C does not take it."
  (let* ((n (length token)) (start 0) (minus (and (plusp n) (char= (char token 0) #\-))))
    (declare (fixnum n start))
    (when (and (plusp n) (find (char token 0) "+-")) (incf start))
    (let ((signed start))
      (loop while (and (< start n) (char= (char token start) #\0)) do (incf start))
      (let* ((point (or (position #\. token :start start) n)) (pos (- 2 (- point start))) (total 0.0f0))
        (declare (fixnum point pos) (type single-float total))
        (when (and (< point n) (find #\. token :start (1+ point))) (return-from dr-cost nil))
        (when (minusp pos) (return-from dr-cost nil))
        (when (or (= start n) (and (= (1+ start) n) (= point start)))
          ;; only zeros (or nothing) and perhaps a point
          (return-from dr-cost (if (> start signed) 0.0f0 nil)))
        (loop with i of-type fixnum = start while (< i n) do
          (when (= i point) (incf i) (when (= i n) (return)))
          (when (>= (- point i) -4)
            (incf total (* (the single-float (svref #(10.0f0 1.0f0 0.1f0 0.01f0 0.001f0 0.0001f0) pos))
                           (float (digit-char-p (char token i)) 1.0f0))))
          (incf pos) (incf i))
        (if minus (- total) total)))))

(defun dr-add-cost (e token)
  "lg_dict_add_cost(): NIL when TOKEN is no cost C takes (1 is added)."
  (let ((cost (dr-cost token)))
    (incf (the single-float (nd-expression-cost e)) (or cost 1.0f0))
    (and cost t)))

(defun dr-dialect (b e token)
  "lg_dict_dialect(): E tagged with the dialect name TOKEN; NIL and the
code of the character that makes the name invalid."
  (sb-alien:with-alien ((bad sb-alien:char 0))
    (let ((id (%dr-dialect-tag (dr-builder-dict b) token (sb-alien:addr bad))))
      (when (minusp id) (return-from dr-dialect (values nil (logand bad 255))))
      (when (or (= 3 (nd-expression-type e)) (/= 0 (nd-expression-tag e)))
        (setf e (dr-operator +and-type+ e)))
      (setf (nd-expression-tag e) 1 (nd-expression-id e) id)
      (values e 0))))

(defun dr-symmetric-and (tail e)
  "lg_dict_sym_and(): TAIL ^ E is ((TAIL & E) or (E & TAIL)), in TAIL."
  (let* ((a (dr-join (copy-nd-expression tail) (copy-nd-expression e) +and-type+))
         (b (dr-join (copy-nd-expression e) (copy-nd-expression tail) +and-type+)))
    (setf (nd-expression-next a) b)
    (setf (nd-expression-type tail) +or-type+ (nd-expression-position tail) 0
          (nd-expression-tag tail) 0 (nd-expression-id tail) 0 (nd-expression-far tail) 0
          (nd-expression-cost tail) 0.0f0 (nd-expression-first tail) a
          (nd-expression-next tail) nil (nd-expression-descriptor tail) nil))
  (values))

;;; The words of an entry: a list, the last one read first, as C's

(defun dr-word (words token)
  (let ((octets (dr-patch-subscript (wi-octets token))))
    (cons (make-dr-node octets (dr-text octets) nil nil) words)))

(declaim (ftype (function (string) string) dr-absolute))
(defun dr-absolute (path)
  "PATH from the process folder, as C's fopen() takes it, even when
Lisp's default pathname still names the folder it started in."
  (let* ((cwd (sb-unix:posix-getcwd))
         (base (string-right-trim #+win32 '(#\/ #\\) #-win32 "/" cwd))
         (folder (sb-ext:parse-native-namestring
                  (concatenate 'string base "/"))))
    (sb-ext:native-namestring
     (merge-pathnames (sb-ext:parse-native-namestring path) folder))))

(declaim (ftype (function (string) (or null octets)) dr-file-octets))
(defun dr-file-octets (name)
  "The bytes of the data file NAME, found as dictopen() finds it once the
dictionary is open: in the folder of the dictionary, else as it is."
  (flet ((bytes (path)
           (with-open-file (in (sb-ext:parse-native-namestring (dr-absolute path)) :element-type '(unsigned-byte 8)
                                                                     :if-does-not-exist nil)
             (when in
               (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
                 (read-sequence v in)
                 v)))))
    (let ((folder (%dr-data-path)))
      (or (and folder (not (and (plusp (length name)) (char= (char name 0) #\/)))
               (bytes (concatenate 'string folder "/" name)))
          (bytes name)))))

(defun dr-word-file (words token)
  "read_word_file(): the words of the file TOKEN (/en/words/...) before
WORDS; the second value is NIL when it cannot be read."
  (let* ((name (subseq token 1)) (v (dr-file-octets name)))
    (unless v (return-from dr-word-file (values words nil)))
    (let ((i 0) (n (length v)))
      (declare (fixnum i n))
      (flet ((space-p (b) (or (= b 32) (<= 9 b 13))))
        (declare (inline space-p))
        (loop
          (loop while (and (< i n) (space-p (aref v i))) do (incf i))
          (when (= i n) (return (values words t)))
          (let ((end (or (position-if #'space-p v :start i) n)))
            (when (>= (- end i) +max-word+)
              (%dict-message (format nil "The dictionary contains a word that is too long: ~A~%"
                                     (dr-text (subseq v i (+ i +max-word+)))))
              (return (values words nil)))
            (let ((octets (dr-patch-subscript (subseq v i end))))
              (push (make-dr-node octets (dr-text octets) name nil) words))
            (setf i end)))))))

;;; Into the tree (dict_node_insert() and insert_list())

(declaim (ftype (function (dr-builder octets) fixnum) dr-duplicate-status))
(defun dr-duplicate-status (b octets)
  "dup_word_status()."
  (let ((words (dr-builder-duplicate-words b)) (idioms (dr-builder-duplicate-idioms b)))
    (cond ((= words idioms) words) ((dr-underbar-p octets) idioms) (t words))))

(declaim (ftype (function (dr-builder dr-node fixnum) boolean) dr-duplicate-error))
(defun dr-duplicate-error (b node line)
  "dup_word_error(): T, with a message and NODE's expression emptied, when
a word may not be defined twice."
  (let ((octets (dr-node-octets node)))
    (when (= 1 (dr-duplicate-status b octets)) (return-from dr-duplicate-error nil))
    (when (zerop (dr-builder-duplicate-words b))
      (let ((allowed (cdr (assoc "allow-duplicate-words" (dr-builder-defines b) :test #'string=))))
        (setf (dr-builder-duplicate-words b) (if (and allowed (string-equal allowed "true")) 1 -1)
              (dr-builder-duplicate-idioms b) (if (/= 0 (%dr-test "disallow-dup-idioms")) -1 1)))
      (when (= 1 (dr-duplicate-status b octets)) (return-from dr-duplicate-error nil)))
    (%dict-message (format nil "Error: While parsing dictionary \"~A\":~%Ignoring word which has been multiply defined: \"~A\"~%~C Line ~D~%"
                           (%dict-name (dr-builder-dict b)) (dr-node-word node) #\Tab line))
    (setf (dr-node-expression node) (dr-zeroary))
    t))

(declaim (ftype (function (dr-builder dr-node fixnum) (values)) dr-insert-node))
(defun dr-insert-node (b node line)
  "dict_node_insert(), and the count of entries."
  (let ((n (dr-builder-root b)) (octets (dr-node-octets node)) (signed (dr-builder-signed-char b)))
    (incf (dr-builder-count b))
    (when (null n)
      (setf (dr-builder-root b) node)
      (return-from dr-insert-node (values)))
    (loop
      (let ((order (wi-order octets (dr-node-octets n) 1 signed)))
        (when (and (zerop order) (dr-duplicate-error b node line)) (setf order -1))
        (if (minusp order)
            (let ((left (dr-node-left n)))
              (when (null left) (setf (dr-node-left n) node) (return))
              (setf n left))
            (let ((right (dr-node-right n)))
              (when (null right) (setf (dr-node-right n) node) (return))
              (setf n right))))))
  (values))

(declaim (ftype (function (dr-builder dr-node fixnum) (values)) dr-length-limit))
(defun dr-length-limit (b node line)
  "insert_length_limit(): UNLIMITED-CONNECTORS and LENGTH-LIMIT-n, kept in
order for the descriptors' setup (src/condesc.lisp)."
  (let* ((word (dr-node-word node)) (prefix "LENGTH-LIMIT-") (p (length prefix)))
    (cond ((string= word "UNLIMITED-CONNECTORS")
           (push (cons +unlimited-len+ (dr-node-expression node)) (dr-builder-limits b)))
          ((and (>= (length word) p) (string= prefix word :end2 p))
           (multiple-value-bind (limit end) (parse-integer word :start p :junk-allowed t)
             (let ((limit (or limit 0)) (end (if limit end p)))
               (if (and (<= 0 limit +max-sentence+)
                        (or (= end (length word)) (char= (char word end) +subscript-mark+)))
                   (push (cons limit (dr-node-expression node)) (dr-builder-limits b))
                   (%dict-message (format nil "Warning: Word \"~A\" found near line ~D of \"~A\".~%~CThis word should end with a number (1-~D).~%~CThis word will be ignored.~%"
                                          word line (%dict-name (dr-builder-dict b)) #\Tab +max-sentence+ #\Tab))))))))
  (values))

;;; Idioms (idiom.c)

(declaim (ftype (function (dr-builder) simple-string) dr-idiom-name))
(defun dr-idiom-name (b)
  "generate_id_connector(): _I and the current name without its leading As."
  (let ((name (dr-builder-idiom b)))
    (concatenate 'string "_I" (subseq name (or (position #\A name :test #'char/=) +idiom-letters+)))))

(declaim (ftype (function (dr-builder) (values)) dr-next-idiom))
(defun dr-next-idiom (b)
  "increment_current_name()."
  (let ((name (dr-builder-idiom b)))
    (loop for i of-type fixnum from (1- +idiom-letters+) downto 0 do
      (let ((next (code-char (1+ (char-code (char name i))))))
        (cond ((char<= next #\Z) (setf (char name i) next) (return))
              (t (setf (char name i) #\A))))
          finally (error "Too many idioms")))
  (values))

(declaim (ftype (function (octets) boolean) dr-idiom-string-p))
(defun dr-idiom-string-p (v)
  "is_idiom_string(): the words between the underbars are not empty."
  (not (or (= (aref v 0) (char-code #\_)) (= (aref v (1- (length v))) (char-code #\_))
           (search #(95 95) v))))

(declaim (ftype (function (octets) list) dr-idiom-words))
(defun dr-idiom-words (v)
  "make_idiom_Dict_nodes(): the idiom's words, the last one first; the
underbars of the subscript do not count."
  (let ((mark (or (position 3 v :from-end t) (length v))) (words '()) (start 0))
    (loop
      (let ((bar (position (char-code #\_) v :start start)))
        (when (and bar (> bar mark)) (setf bar nil))
        (push (subseq v start bar) words)
        (if bar (setf start (1+ bar)) (return words))))))

(declaim (ftype (function (dr-builder dr-node fixnum) (values)) dr-insert-idiom))
(defun dr-insert-idiom (b node line)
  "insert_idiom(): each word of the idiom NODE goes into the dictionary
with the subscript _I and connectors that only this idiom has."
  (unless (dr-idiom-string-p (dr-node-octets node))
    (%dict-message (format nil "Warning: Word \"~A\" on line ~D is not a correctly formed idiom string.~%~CThis word will be ignored~%"
                           (dr-node-word node) line #\Tab))
    (return-from dr-insert-idiom (values)))
  (let ((words (dr-idiom-words (dr-node-octets node))) (expressions '()))
    (flet ((id (direction) (dr-connector-node b (dr-idiom-name b) direction 0)))
      ;; the last word, the middle ones, the first one
      (push (dr-join (id #\-) (dr-node-expression node) +and-type+) expressions)
      (loop repeat (- (length words) 2) do
        (let ((right (id #\+)))
          (dr-next-idiom b)
          (push (dr-join right (id #\-) +and-type+) expressions)))
      (push (id #\+) expressions)
      (dr-next-idiom b))
    (loop for word in words for e in (nreverse expressions) do
      (let* ((octets (concatenate 'octets word #(3 95 73))) ; .._I
             (known (first (dr-find b octets 0))))
        (if (null known)
            (dr-insert-node b (make-dr-node octets (dr-text octets) nil e) line)
            (let ((old (dr-node-expression known)))
              (unless (= +or-type+ (nd-expression-type old))
                (setf old (dr-join old nil +or-type+)))
              (let ((new (copy-nd-expression e)))
                (setf (nd-expression-next new) (nd-expression-first old)
                      (nd-expression-first old) new
                      (dr-node-expression known) old)))))))
  (values))

(defun dr-insert (b words e line)
  "lg_dict_insert(): the entry's WORDS get the expression E and go into the
tree, as insert_list() puts them: the middle one, then each half."
  (when (dr-builder-classes b)
    (ap-insert b words e line)
    (return-from dr-insert (values)))
  (let ((v (coerce words 'simple-vector)))
    (loop for node across v do (setf (dr-node-expression node) e))
    (labels ((insert (start n)
               (declare (fixnum start n))
               (unless (zerop n)
                 (let* ((k (floor (1- n) 2)) (node (svref v (+ start k))) (octets (dr-node-octets node))
                        (mark (position 3 octets :from-end t)))
                   (cond ((and mark (< (1+ mark) (length octets)) (= (aref octets (1+ mark)) (char-code #\_)))
                          (%dict-message (format nil "Warning: Word \"~A\" found near line ~D of \"~A\".~%~CWords ending \"._\" are reserved for internal use.~%~CThis word will be ignored.~%"
                                                 (dr-node-word node) line (%dict-name (dr-builder-dict b)) #\Tab #\Tab)))
                         (t (when (dr-underbar-p octets) (dr-insert-idiom b node line))
                            (dr-insert-node b node line)
                            (dr-length-limit b node line)))
                   (insert start k)
                   (insert (+ start k 1) (- n k 1))))))
      (insert 0 (length v))))
  (values))

;;; The end of a file: the tree balanced (Day, Stout and Warren)

(defun dr-balance (b)
  "dsw_tree_to_vine() and dsw_vine_to_tree()."
  (let* ((none (make-array 0 :element-type '(unsigned-byte 8)))
         (head (make-dr-node none "" nil nil)) (size (dr-builder-count b)))
    (declare (fixnum size))
    (setf (dr-node-right head) (dr-builder-root b))
    (let ((tail head) (rest (dr-builder-root b)))
      (loop while rest do
        (let ((left (dr-node-left rest)))
          (cond ((null left) (setf tail rest rest (dr-node-right rest)))
                (t (setf (dr-node-left rest) (dr-node-right left)
                         (dr-node-right left) rest
                         rest left
                         (dr-node-right tail) rest))))))
    (flet ((compress (count)
             (let ((root head))
               (dotimes (i count)
                 (let* ((pivot (dr-node-right root)) (up (dr-node-right pivot)))
                   (setf (dr-node-right root) up
                         root up
                         (dr-node-right pivot) (dr-node-left root)
                         (dr-node-left root) pivot))))))
      (let ((full 1))
        (declare (fixnum full))
        (loop while (< full (1+ size)) do (setf full (1+ (* 2 full))))
        (setf full (floor full 2))
        (compress (- size full))
        (loop while (> full 1) do (setf full (floor full 2)) (compress full))))
    (setf (dr-builder-root b) (dr-node-right head)))
  (values))

(declaim (ftype (function (dr-builder) word-index) dr-index))
(defun dr-index (b)
  "The word index of the tree: node I is the I-th word in order."
  (let* ((count (dr-builder-count b)) (next 0)
         (index (%make-word-index
                 :words (make-array count) :entries (make-array count)
                 :left (make-array count :element-type 'fixnum)
                 :right (make-array count :element-type 'fixnum)
                 :nodes (make-array count :element-type '(unsigned-byte 64) :initial-element 0)
                 :names (make-array count :element-type '(unsigned-byte 64) :initial-element 0)
                 :signed-char (dr-builder-signed-char b))))
    (declare (fixnum count next))
    (labels ((walk (n)
               (if (null n) -1
                   (let ((l (walk (dr-node-left n))) (i next))
                     (declare (fixnum l i))
                     (incf next)
                     (setf (svref (word-index-words index) i) (dr-node-octets n)
                           (svref (word-index-entries index) i)
                           (make-nd-entry :word (dr-node-word n) :file (dr-node-file n)
                                          :expression (dr-node-expression n))
                           (aref (word-index-left index) i) l
                           (aref (word-index-right index) i) (walk (dr-node-right n)))
                     i))))
      (setf (word-index-root index) (walk (dr-builder-root b))))
    (unless (= next count) (error "The dictionary tree has ~D nodes for ~D entries" next count))
    index))

(defun dr-finish (b)
  "The whole dictionary is read: its records are the open dictionary's."
  (dr-balance b)
  (let ((d (dr-builder-dict b)))
    (setf (gethash (sb-sys:sap-int d) *native-dictionaries*)
          (make-nd-dictionary :index (dr-index b) :tree-pending t :address (sb-sys:sap-int d)
                              :read-condescs (coerce (reverse (dr-builder-condesc-list b)) 'simple-vector)
                              :limits (reverse (dr-builder-limits b))
                              :macros (coerce (reverse (dr-builder-macros b)) 'simple-vector)
                              :idiom (dr-builder-idiom b)))
    (%dr-ready d (dr-builder-count b))
    (incf *dr-dictionaries*))
  (values))

;;; A copy of the tree for C, when a C reader asks for it

(declaim (ftype (function (sb-sys:system-area-pointer) fixnum) nd-build-tree))
(defun nd-build-tree (d)
  "Give C the dictionary's tree of words (without expressions, which each
lookup reads: ND-READ-ENTRY), its macro tags and its last idiom name; 1."
  (let* ((state (nd-state d)) (index (the word-index (nd-dictionary-index state)))
         (nodes (word-index-nodes index)) (entries (word-index-entries index))
         (table (nd-dictionary-entry-table state)))
    (flet ((node (i) (if (minusp (the fixnum i)) +null+ (sb-sys:int-sap (aref nodes i)))))
      (dotimes (i (length entries))
        (let* ((entry (svref entries i))
               (n (wi-with-c-string (svref (word-index-words index) i)
                    (lambda (word) (%dr-new-node d word (nd-entry-file entry))))))
          (when (null-sap n) (error "C could not make the node of ~S" (nd-entry-word entry)))
          (setf (aref nodes i) (sb-sys:sap-int n)
                (nd-entry-index entry) n
                (gethash (sb-sys:sap-int n) table) entry)))
      (dotimes (i (length entries))
        (%dr-link (node i) (node (aref (word-index-left index) i)) (node (aref (word-index-right index) i))))
      (%dr-set-root d (node (word-index-root index))))
    (loop for name across (the simple-vector (nd-dictionary-macros state)) do (%dr-macro-tag d name))
    (%dr-idiom d (nd-dictionary-idiom state))
    (setf (nd-dictionary-tree-pending state) nil)
    1))

(sb-alien:define-alien-callable lg-nd-tree-build sb-alien:int ((d sb-sys:system-area-pointer))
  (handler-case (nd-build-tree d)
    (error (e) (push (princ-to-string e) *dictionary-storage-errors*) -1)))
