;;;; Copyright (c) 2004 Daniel Sleator, David Temperley and John Lafferty.
;;;; Copyright (c) 2013, 2014, 2019 Linas Vepstas, Amir Plivatsky.
;;;; Translation under LGPL 2.1; see COPYING and the original C notices.
;;;; L-2.14y, the connector descriptors of connectors.c (Link Grammar
;;;; 5.13.2) in SBCL.
;;;;
;;;; Every connector name of the dictionary (S, Ss*s, hMVp, ID3k5...) has
;;;; one descriptor, made by the reader (condesc_add(), still C's) and
;;;; numbered in the order the reader met it (con_num).  When the
;;;; dictionary is read, condesc_setup() finishes them; here, in Lisp:
;;;;
;;;;   - the head/dependent mark (a leading h or d), where the upper-case
;;;;     part starts and how long it is (calculate_connector_info());
;;;;   - the lower-case part packed into a number and a wildcard mask, 7
;;;;     bits a letter (connector_encode_lc()), so that two connectors
;;;;     match when their upper-case parts are the same and
;;;;     (letters1 xor letters2) and mask1 and mask2 is only the head bit;
;;;;   - the number of the upper-case part (uc_num): the descriptors sorted
;;;;     by it (condesc_by_uc_constring()), equal parts numbered alike
;;;;     (sort_condesc_by_uc_constring());
;;;;   - how far each connector may reach: the LENGTH-LIMIT-n definitions,
;;;;     in the order of the dictionary, then 255 (unlimited) for the
;;;;     others unless UNLIMITED-CONNECTORS was defined
;;;;     (set_all_condesc_length_limit()).
;;;;
;;;; The results are written into C's descriptors, which the C code still
;;;; reads, and kept in Lisp: a CONDESC record per descriptor, in a vector
;;;; by con_num.  The parser's records refer to these, and a C view's
;;;; descriptor is found by its con_num.  tests/condesc-test.lisp compares
;;;; every field with C's condesc_setup() (*LISP-CONDESC* NIL).
(in-package #:linkgram)
(declaim (optimize (safety 1) (debug 1) (speed 2)))

(defconstant +lc-bits+ 7)
(defconstant +lc-mask+ 127)
(defconstant +unlimited-len+ 255)
(defconstant +cd-head-dependent+ 1)
(defconstant +cd-head+ 2)

(defstruct (condesc (:constructor %make-condesc))
  "A connector descriptor (condesc_t and its condesc_more_t): ID, the C
descriptor's address (C compares descriptors by address and makes views
with it); CON-NUM, its number; STRING, the name without direction mark;
HASH, condesc_add()'s; UC, the number of its upper-case part; LETTERS and
MASK, its packed lower-case part; FLAGS (+cd-head-dependent+,
+cd-head+); UC-START and UC-LENGTH; LENGTH-LIMIT (0 to 255)."
  (id 0 :type (unsigned-byte 64))
  (con-num 0 :type fixnum)
  (string "" :type simple-string)
  (hash 0 :type (unsigned-byte 32))
  (uc 0 :type fixnum)
  (letters 0 :type (unsigned-byte 64))
  (mask 0 :type (unsigned-byte 64))
  (flags 0 :type fixnum)
  (uc-start 0 :type fixnum)
  (uc-length 0 :type fixnum)
  (length-limit 0 :type fixnum))

(defstruct (condesc-table (:constructor make-condesc-table (descs num-uc)))
  "A dictionary's descriptors, by con_num, and how many upper-case parts."
  (descs #() :type simple-vector)
  (num-uc 0 :type fixnum))

(defvar *condesc-tables* (make-hash-table :test 'eql)
  "The descriptor table of each dictionary set up in Lisp, by its address.")
(defvar *condesc-errors* nil)

(defsap %cd-callbacks "lg_cd_callbacks" sb-alien:void (s :sap) (r :sap))
(defsap %cd-size "lg_cd_size" sb-alien:unsigned-long (d :sap))
(defsap %cd-num-con "lg_cd_num_con" sb-alien:unsigned-long (d :sap))
(defsap %cd-num-uc "lg_cd_num_uc" sb-alien:unsigned-long (d :sap))
(defsap %cd-set-num-uc "lg_cd_set_num_uc" sb-alien:void (d :sap) (n sb-alien:unsigned-long))
(defsap %cd-slot "lg_cd_slot" sb-sys:system-area-pointer (d :sap) (i sb-alien:unsigned-long))
(defsap %cd-dynamic "lg_cd_dynamic" sb-alien:int (d :sap))
(defsap %cd-dict-name "lg_cd_dict_name" utf8 (d :sap))
(defsap %cd-lisp "lg_cd_lisp" sb-alien:int (d :sap))
(defsap %cd-string "lg_cd_string" utf8 (c :sap))
(defsap %cd-get "lg_cd_get" sb-alien:unsigned-int (c :sap) (field sb-alien:int))
(defsap %cd-letters "lg_cd_letters" sb-alien:unsigned-long-long (c :sap))
(defsap %cd-mask "lg_cd_mask" sb-alien:unsigned-long-long (c :sap))
(defsap %cd-set "lg_cd_set" sb-alien:void (c :sap) (uc sb-alien:unsigned-int)
  (letters sb-alien:unsigned-long-long) (mask sb-alien:unsigned-long-long)
  (flags sb-alien:unsigned-int) (uc-start sb-alien:unsigned-int) (uc-length sb-alien:unsigned-int)
  (limit sb-alien:unsigned-int))
(defsap %cd-lld "lg_cd_lld" sb-sys:system-area-pointer (d :sap))
(defsap %cd-lld-next "lg_cd_lld_next" sb-sys:system-area-pointer (l :sap))
(defsap %cd-lld-limit "lg_cd_lld_limit" sb-alien:int (l :sap))
(defsap %cd-lld-exp "lg_cd_lld_exp" sb-sys:system-area-pointer (l :sap))
(defsap %cd-exp-type "lg_nd_field" sb-alien:unsigned-int (e :sap) (field sb-alien:int))
(defsap %cd-exp-edge "lg_nd_edge" sb-sys:system-area-pointer (e :sap) (field sb-alien:int))

;;; The fields that depend only on the name

(declaim (inline cd-name-char-p))
(declaim (ftype (function (character) boolean) cd-name-char-p))
(defun cd-name-char-p (c)
  "is_connector_name_char(): an upper-case letter or _."
  (or (char<= #\A c #\Z) (char= c #\_)))

(declaim (ftype (function (simple-string) (unsigned-byte 32)) cd-str-hash))
(defun cd-str-hash (s)
  "connector_str_hash(): Jenkins' one-at-a-time hash of the leading
upper-case letters."
  (let ((i 0))
    (declare (type (unsigned-byte 32) i))
    (loop for c across s while (cd-name-char-p c) do
      (setf i (ldb (byte 32 0) (+ i (char-code c))))
      (setf i (ldb (byte 32 0) (+ i (ash i 10))))
      (setf i (logxor i (ash i -6))))
    (setf i (ldb (byte 32 0) (+ i (ash i 3))))
    (setf i (logxor i (ash i -11)))
    (ldb (byte 32 0) (+ i (ash i 15)))))

(declaim (ftype (function (condesc) (values)) cd-calculate-info))
(defun cd-calculate-info (cd)
  "calculate_connector_info() and connector_encode_lc()."
  (let* ((s (condesc-string cd)) (n (length s)) (i 0) (flags 0))
    (declare (fixnum n i flags))
    (when (and (< i n) (lower-case-p (char s 0)) (< (char-code (char s 0)) 128))
      (when (member (char s 0) '(#\h #\d)) (setf flags (logior flags +cd-head-dependent+)))
      (when (char= (char s 0) #\h) (setf flags (logior flags +cd-head+)))
      (incf i))
    (setf (condesc-uc-start cd) i)
    ;; the upper-case part: at least one character
    (loop do (incf i) while (and (< i n) (cd-name-char-p (char s i))))
    (setf (condesc-uc-length cd) (- i (condesc-uc-start cd)))
    (let ((value 0) (mask 0) (wildcard +lc-mask+))
      (declare (type (unsigned-byte 64) value mask wildcard))
      (loop for k from i below n for p of-type fixnum from 0 do
        (let ((c (char s k)))
          (unless (char= c #\*)
            (setf value (logior value (ldb (byte 64 0) (ash (logand (char-code c) +lc-mask+)
                                                             (* p +lc-bits+))))
                  mask (logior mask wildcard))))
        (setf wildcard (ldb (byte 64 0) (ash wildcard +lc-bits+))))
      (when (> (- n i) (* (floor 8 +lc-bits+) 8)) ; C's (sizeof(lc_value)/LC_BITS)*CHAR_BIT
        (%dict-message (format nil "Warning: Lower-case part '~A' is too long (~D>9)~%"
                               (subseq s i) (- n i))))
      (setf (condesc-flags cd) flags
            (condesc-mask cd) (ldb (byte 64 0) (+ (ash mask 1) (if (logtest flags +cd-head-dependent+) 1 0)))
            (condesc-letters cd) (ldb (byte 64 0) (+ (ash value 1) (if (logtest flags +cd-head+) 1 0))))))
  (values))

(declaim (ftype (function (condesc) simple-string) cd-uc-part))
(defun cd-uc-part (cd)
  (subseq (condesc-string cd) (condesc-uc-start cd) (+ (condesc-uc-start cd) (condesc-uc-length cd))))

(declaim (inline cd-lc-match-p))
(declaim (ftype (function (condesc condesc) boolean) cd-lc-match-p))
(defun cd-lc-match-p (a b)
  "lc_easy_match(): the lower-case parts match (wildcards, head/dependent)."
  (let ((mask (logand (condesc-mask a) (condesc-mask b))))
    (= (logand (logxor (condesc-letters a) (condesc-letters b)) mask) (logand mask 1))))

(declaim (ftype (function (condesc condesc) boolean) cd-match-p))
(defun cd-match-p (a b)
  "easy_match_desc(): the same upper-case part and matching lower-case parts."
  (and (= (condesc-uc a) (condesc-uc b)) (cd-lc-match-p a b)))

;;; The setup of a dictionary's table

(declaim (ftype (function (simple-vector) (values simple-vector fixnum)) cd-enumerate))
(defun cd-enumerate (descs)
  "sort_condesc_by_uc_constring(): the descriptors (DESCS, in the order of
C's hash table) sorted by their upper-case parts, which are numbered from
0, equal parts alike.  Equal parts stay in the order of the hash table, as
glibc's qsort() left them in the tests.  Only one result depends on
it: a LENGTH-LIMIT-n definition with a wildcard (ID*) stops at the first
connector with the head/dependent mark (h or d) among those with the same
upper-case part (set_condesc_length_limit() compares whole strings), so
which of them get the limit depends on that order (README)."
  (let ((sorted (stable-sort (copy-seq descs) #'string< :key #'cd-uc-part)) (uc 0))
    (declare (fixnum uc))
    (dotimes (n (length sorted))
      (when (and (plusp n)
                 (string/= (cd-uc-part (svref sorted n)) (cd-uc-part (svref sorted (1- n)))))
        (incf uc))
      (setf (condesc-uc (svref sorted n)) uc))
    (values sorted (1+ uc))))

(declaim (ftype (function (simple-vector sb-sys:system-area-pointer) list) cd-expression-connectors))
(defun cd-expression-connectors (descs e)
  "get_connectors_from_expression(), as C fills its list: each operand
moves the place of the next one by one, however many connectors it had."
  (let ((list (make-array 16 :adjustable t :initial-element nil)) (count 0))
    (labels ((walk (place e)
               (declare (fixnum place))
               (if (= 3 (%cd-exp-type e 0))
                   (progn
                     (when (>= place (length list)) (adjust-array list (* 2 (1+ place)) :initial-element nil))
                     (setf (aref list place) (svref descs (%cd-get (%cd-exp-edge e 2) 5)))
                     1)
                   (let ((size 0))
                     (declare (fixnum size))
                     (loop for o = (%cd-exp-edge e 1) then (%cd-exp-edge o 0) until (null-sap o) do
                       (incf size (walk place o)) (incf place))
                     size))))
      (setf count (walk 0 e)))
    (loop for i below count
          collect (or (aref list i) (error "A LENGTH-LIMIT definition C would read out of its list")))))

(declaim (ftype (function (t) list) cd-record-connectors))
(defun cd-record-connectors (e)
  "CD-EXPRESSION-CONNECTORS of a Lisp record (L-2.17a)."
  (let ((list (make-array 16 :adjustable t :initial-element nil)) (count 0))
    (labels ((walk (place e)
               (declare (fixnum place))
               (if (= 3 (nd-expression-type e))
                   (progn
                     (when (>= place (length list)) (adjust-array list (* 2 (1+ place)) :initial-element nil))
                     (setf (aref list place) (nd-expression-descriptor e))
                     1)
                   (let ((size 0))
                     (declare (fixnum size))
                     (loop for o = (nd-expression-first e) then (nd-expression-next o) while o do
                       (incf size (the fixnum (walk place o))) (incf place))
                     size))))
      (setf count (walk 0 e)))
    (loop for i below count
          collect (or (aref list i) (error "A LENGTH-LIMIT definition C would read out of its list")))))

(declaim (ftype (function (simple-vector) (values simple-vector fixnum)) cd-slot-order))
(defun cd-slot-order (descs)
  "DESCS (by number) in the order of C's hash table (condesc_find() and
condesc_grow()), which decides between equal upper-case parts; and the
table's size."
  (let* ((size 16384)                   ; condesc_init() of 3060 connectors
         (table (make-array size :initial-element nil)))
    (declare (fixnum size) (type simple-vector table))
    (labels ((put (table size cd)
               (declare (type simple-vector table) (fixnum size) (type condesc cd))
               (let ((i (logand (condesc-hash cd) (1- size))))
                 (declare (fixnum i))
                 (loop while (svref table i) do (setf i (logand (1+ i) (1- size))))
                 (setf (svref table i) cd))))
      (loop for cd across descs for n of-type fixnum from 1 do
        (put table size cd)
        (when (> (* 8 n) (* 3 size))
          (let* ((bigger (* 2 size)) (new (make-array bigger :initial-element nil)))
            (loop for old across table when old do (put new bigger old))
            (setf table new size bigger)))))
    (values (remove nil table) size)))

(declaim (ftype (function (simple-vector list fixnum) (values)) cd-set-length-limit))
(defun cd-set-length-limit (sorted connectors limit)
  "set_condesc_length_limit(): every descriptor matching one of the
definition's CONNECTORS gets LIMIT; a connector ending in * names every
upper-case part it starts."
  (let ((n (length sorted)))
    (dolist (e (stable-sort (copy-list connectors) #'< :key #'condesc-uc))
      (let ((cn (or (position-if (lambda (d) (>= (condesc-uc d) (condesc-uc e))) sorted)
                    (error "Definition connector ~A not in the table" (condesc-string e)))))
        (declare (fixnum cn))
        (when (= (condesc-uc (svref sorted cn)) (condesc-uc e))
          (let* ((string (condesc-string e)) (star (position #\* string)))
            (loop for k from cn below n do
              (let ((d (svref sorted k)))
                (if (null star)
                    (progn (unless (= (condesc-uc e) (condesc-uc d)) (return))
                           (when (cd-lc-match-p e d) (setf (condesc-length-limit d) limit)))
                    (progn (unless (and (>= (length (condesc-string d)) star)
                                        (string= string (condesc-string d) :end1 star :end2 star))
                             (return))
                           (setf (condesc-length-limit d) limit))))))))))
  (values))

(declaim (ftype (function (simple-vector simple-vector list) condesc-table) cd-finish-table))
(defun cd-finish-table (descs in-slots limits)
  "The rest of condesc_setup(): DESCS by number, IN-SLOTS in the order of
the hash table, LIMITS the LENGTH-LIMIT definitions, (limit . connectors)."
  (multiple-value-bind (sorted num-uc) (cd-enumerate in-slots)
    (loop for (limit . connectors) in limits do (cd-set-length-limit sorted connectors limit))
    (unless (assoc +unlimited-len+ limits)
      (loop for cd across sorted when (zerop (condesc-length-limit cd))
            do (setf (condesc-length-limit cd) +unlimited-len+)))
    (make-condesc-table descs num-uc)))

(declaim (ftype (function (sb-sys:system-area-pointer) (or null condesc-table)) cd-build-read))
(defun cd-build-read (d)
  "CD-BUILD from the records of a dictionary read into Lisp (L-2.17a); NIL
when C made its nodes."
  (let* ((state (gethash (sb-sys:sap-int d) *native-dictionaries*))
         (descs (and state (nd-dictionary-read-condescs state))))
    (when descs
      (let ((descs (the simple-vector descs)))
        (unless (= (length descs) (%cd-num-con d))
          (error "C has ~D connectors, Lisp ~D" (%cd-num-con d) (length descs)))
        (when (zerop (length descs)) (return-from cd-build-read nil))
        (loop for cd across descs do (cd-calculate-info cd))
        (multiple-value-bind (in-slots size) (cd-slot-order descs)
          (unless (= size (%cd-size d)) (error "C's connector table has ~D slots, Lisp's ~D" (%cd-size d) size))
          (cd-finish-table descs in-slots
                           (loop for (limit . e) in (nd-dictionary-limits state)
                                 collect (cons limit (cd-record-connectors e)))))))))

(declaim (ftype (function (sb-sys:system-area-pointer) condesc-table) cd-build-c))
(defun cd-build-c (d)
  "CD-BUILD from the descriptors and definitions of C's reader."
  (let* ((count (%cd-num-con d)) (descs (make-array count :initial-element nil))
         (in-slots (make-array count :fill-pointer 0)))
    (when (zerop count)
      (unless (/= 0 (%cd-dynamic d))
        (%dict-message (format nil "Error: Dictionary ~A: No connectors found.~%" (%cd-dict-name d))))
      (return-from cd-build-c (make-condesc-table descs (%cd-num-uc d))))
    (dotimes (i (%cd-size d))
      (let ((c (%cd-slot d i)))
        (unless (null-sap c)
          (let* ((num (%cd-get c 5))
                 (cd (%make-condesc :id (sb-sys:sap-int c) :con-num num
                                    :string (coerce (%cd-string c) 'simple-string)
                                    :hash (%cd-get c 6))))
            (when (or (>= num count) (svref descs num)) (error "Bad connector number ~D" num))
            (cd-calculate-info cd)
            (setf (svref descs num) cd)
            (vector-push cd in-slots)))))
    (when (find nil descs) (error "Connector table has fewer descriptors than connectors"))
    (cd-finish-table descs (coerce in-slots 'simple-vector)
                     (loop for l = (%cd-lld d) then (%cd-lld-next l) until (null-sap l)
                           collect (cons (%cd-lld-limit l) (cd-expression-connectors descs (%cd-lld-exp l)))))))

(declaim (ftype (function (sb-sys:system-area-pointer) condesc-table) cd-build))
(defun cd-build (d)
  "condesc_setup() of the dictionary D: its descriptors, set up."
  (or (cd-build-read d) (cd-build-c d)))

(declaim (ftype (function (sb-sys:system-area-pointer) fixnum) cd-setup))
(defun cd-setup (d)
  "The setup of D in Lisp, written into C's descriptors; 1."
  (let ((table (cd-build d)))
    (loop for cd across (condesc-table-descs table) do
      (%cd-set (sb-sys:int-sap (condesc-id cd)) (condesc-uc cd) (condesc-letters cd) (condesc-mask cd)
               (condesc-flags cd) (condesc-uc-start cd) (condesc-uc-length cd) (condesc-length-limit cd)))
    (%cd-set-num-uc d (condesc-table-num-uc table))
    (setf (gethash (sb-sys:sap-int d) *condesc-tables*) table)
    1))

(sb-alien:define-alien-callable lg-cd-setup sb-alien:int ((d sb-sys:system-area-pointer))
  (handler-case (cd-setup d)
    (error (e) (push (princ-to-string e) *condesc-errors*) -1)))
(sb-alien:define-alien-callable lg-cd-release sb-alien:void ((d sb-sys:system-area-pointer))
  (remhash (sb-sys:sap-int d) *condesc-tables*))

(defvar *condesc-installed* nil "T when the next dictionary's descriptors are set up in Lisp.")
(declaim (ftype (function () (values)) install-condesc))
(defun install-condesc ()
  "The dictionaries read from now on are set up in Lisp; with
*LISP-CONDESC* NIL, by C."
  (setf *condesc-installed* (and *lisp-condesc* t))
  (%cd-callbacks (if *lisp-condesc* (sb-alien:alien-sap (sb-alien:alien-callable-function 'lg-cd-setup)) +null+)
                 (sb-alien:alien-sap (sb-alien:alien-callable-function 'lg-cd-release)))
  (values))

;;; Finding a descriptor

(declaim (ftype (function (sb-sys:system-area-pointer) (or null condesc-table)) condesc-table-of))
(defun condesc-table-of (d)
  "The Lisp descriptors of the dictionary D, or NIL when C set it up."
  (values (gethash (sb-sys:sap-int d) *condesc-tables*)))

(declaim (ftype (function (sb-sys:system-area-pointer) condesc) cd-from-c))
(defun cd-from-c (c)
  "A record of the C descriptor C, field by field."
  (%make-condesc :id (sb-sys:sap-int c) :con-num (%cd-get c 5)
                 :string (coerce (%cd-string c) 'simple-string) :hash (%cd-get c 6)
                 :uc (%cd-get c 0) :letters (%cd-letters c) :mask (%cd-mask c)
                 :flags (%cd-get c 1) :uc-start (%cd-get c 2) :uc-length (%cd-get c 3)
                 :length-limit (%cd-get c 4)))

(declaim (ftype (function (sb-sys:system-area-pointer) condesc-table) cd-read))
(defun cd-read (d)
  "C's descriptors of D as they are, as a table."
  (let* ((count (%cd-num-con d)) (descs (make-array count :initial-element nil)))
    (dotimes (i (%cd-size d))
      (let ((c (%cd-slot d i)))
        (unless (null-sap c)
          (setf (svref descs (%cd-get c 5)) (cd-from-c c)))))
    (make-condesc-table descs (%cd-num-uc d))))

(defsap %cd-sentence-dict "lg_lx_dict" sb-sys:system-area-pointer (s :sap))
(declaim (ftype (function (sb-sys:system-area-pointer) condesc-table) dictionary-condescs))
(defun dictionary-condescs (d)
  "The descriptor table of the dictionary D; made from C's descriptors
when C set them up (the oracle), and kept."
  (or (condesc-table-of d)
      (setf (gethash (sb-sys:sap-int d) *condesc-tables*) (cd-read d))))

(declaim (ftype (function (sb-sys:system-area-pointer) condesc-table) sentence-condescs))
(defun sentence-condescs (sent)
  "The descriptor table of the dictionary of the sentence SENT."
  (dictionary-condescs (if *ls* *dictionary* (%cd-sentence-dict sent))))

(declaim (inline condesc-of))
(declaim (ftype (function (condesc-table sb-sys:system-area-pointer) (or null condesc)) condesc-of))
(defun condesc-of (table c)
  "The record of the C descriptor C (a view's), by its number; NIL for
none (the descriptor-free connector that marks a disjunct for removal)."
  (if (null-sap c) nil (svref (condesc-table-descs table) (%cd-get c 5))))

(declaim (ftype (function ((or null condesc)) sb-sys:system-area-pointer) condesc-view))
(defun condesc-view (cd)
  "The C descriptor of the record CD, for a C view."
  (if cd (sb-sys:int-sap (condesc-id cd)) +null+))
