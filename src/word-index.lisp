;;;; Copyright (c) 2004 Daniel Sleator, David Temperley and John Lafferty.
;;;; Copyright (c) 2008-2014 Linas Vepstas; 2014 Amir Plivatsky.
;;;; Translation under LGPL 2.1; see COPYING and the original C notices.
;;;; L-2.14x, the lookups of dict-ram.c (Link Grammar 5.13.2) in SBCL.
;;;;
;;;; C reads the dictionary into a binary tree of words (dict_node_insert(),
;;;; then balanced by dsw_tree_to_vine() and dsw_vine_to_tree()).  When the
;;;; dictionary is imported into Lisp (src/dictionary-storage.lisp), its
;;;; tree is copied here into arrays: each node's word (its UTF-8 bytes),
;;;; its left and right children (indexes, -1 for none), its entry and the
;;;; C addresses of the node and of its word.  The lookups walk the copy as
;;;; rdictionary_lookup() walks the tree, with its three orders:
;;;;
;;;;   bare    dict_order_bare(): "run" finds run, run.v and run.n;
;;;;   strict  dict_order_strict(): only the same word, subscript included;
;;;;   wild    dict_order_wild(): "run*" finds every word starting with
;;;;           run; "run*.v" those with the subscript .v (the !! command,
;;;;           and generation mode).
;;;;
;;;; and return the matching nodes in the order of C's lookup list, which
;;;; is the order of the expressions of a word.  The tokenizer and the
;;;; expression lookup (src/tokenize.lisp, src/lookup-exprs.lisp) use them
;;;; directly; C's own lookups (dictionary_lookup_list(), dict_has_word(),
;;;; dictionary_lookup_wild()) call LG-ND-FIND and make their lists from
;;;; the nodes it returns (native-dictionary.c).  C's tree stays: the
;;;; reader builds it and tests/word-index-test.lisp compares every lookup
;;;; with it.  C compares chars, signed or not as the platform's char is;
;;;; so does this copy.
(in-package #:linkgram)
(declaim (optimize (safety 1) (debug 1) (speed 2)))

(deftype word-addresses () '(simple-array (unsigned-byte 64) (*)))

(defstruct (word-index (:constructor %make-word-index))
  "A copy of C's dictionary tree: node I has the word (WORDS I), the
children (LEFT I) and (RIGHT I), -1 for none; ROOT is the root, -1 for an
empty tree."
  (root -1 :type fixnum)
  (words #() :type simple-vector)
  (left (make-array 0 :element-type 'fixnum) :type (simple-array fixnum (*)))
  (right (make-array 0 :element-type 'fixnum) :type (simple-array fixnum (*)))
  (entries #() :type simple-vector)
  (nodes (make-array 0 :element-type '(unsigned-byte 64)) :type word-addresses)
  (names (make-array 0 :element-type '(unsigned-byte 64)) :type word-addresses)
  (signed-char t :type boolean))

(defvar *word-index-errors* nil "Messages of failed lookups from C.")
(defsap %nd-word-pointer "lg_nd_word_pointer" sb-sys:system-area-pointer (n :sap))
(defsap %nd-char-signed "lg_nd_char_signed" sb-alien:int)
(defsap %nd-indexed "lg_nd_indexed" sb-alien:int (d :sap))
(defsap %nd-fail "lg_nd_fail" sb-alien:void (d :sap))
(defsap %nd-index-callback "lg_nd_index_callback" sb-alien:void (f :sap) (enabled sb-alien:int))

(declaim (ftype (function (sb-sys:system-area-pointer) octets) wi-sap-octets))
(defun wi-sap-octets (p)
  "The bytes of the C string P, without its NUL."
  (let ((n (loop for i of-type fixnum from 0 until (zerop (sb-sys:sap-ref-8 p i)) finally (return i))))
    (let ((v (make-array n :element-type '(unsigned-byte 8))))
      (dotimes (i n v) (setf (aref v i) (sb-sys:sap-ref-8 p i))))))

(declaim (ftype (function (sb-sys:system-area-pointer nd-dictionary) word-index) wi-build))
(defun wi-build (d state)
  "Copy the tree of the dictionary D (imported into STATE): node I is the
I-th word in C's sort order (the tree's in-order walk)."
  (let* ((entries (nd-dictionary-entries state))
         (count (hash-table-count entries))
         (index (%make-word-index
                 :words (make-array count) :entries (make-array count)
                 :left (make-array count :element-type 'fixnum)
                 :right (make-array count :element-type 'fixnum)
                 :nodes (make-array count :element-type '(unsigned-byte 64))
                 :names (make-array count :element-type '(unsigned-byte 64))
                 :signed-char (/= 0 (%nd-char-signed))))
         (next 0))
    (declare (fixnum count next))
    (labels ((walk (n)
               ;; the index of node N, its subtrees copied
               (let ((left (%nd-left n)) (right (%nd-right n)))
                 (let ((l (if (null-sap left) -1 (walk left))) (i next))
                   (declare (fixnum l i))
                   (when (>= i count) (error "The dictionary tree has more nodes than entries"))
                   (incf next)
                   (let ((name (%nd-word-pointer n)))
                     (setf (svref (word-index-words index) i) (wi-sap-octets name)
                           (aref (word-index-names index) i) (sb-sys:sap-int name)
                           (aref (word-index-nodes index) i) (sb-sys:sap-int n)
                           (aref (word-index-left index) i) l
                           (svref (word-index-entries index) i)
                           (or (gethash (sb-sys:sap-int n) entries)
                               (error "Missing native dictionary entry for ~S" (%nd-word n)))))
                   (setf (aref (word-index-right index) i) (if (null-sap right) -1 (walk right)))
                   i))))
      (let ((root (%nd-root d)))
        (setf (word-index-root index) (if (null-sap root) -1 (walk root)))))
    (unless (= next count) (error "The dictionary tree has fewer nodes than entries"))
    index))

(declaim (ftype (function (octets function) t) wi-with-c-string))
(defun wi-with-c-string (bytes f)
  "Call F with a NUL-terminated copy of BYTES, for the call only."
  (let ((v (make-array (1+ (length bytes)) :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace v bytes)
    (sb-sys:with-pinned-objects (v) (funcall f (sb-sys:vector-sap v)))))

(defsap %nd-intern "lg_nd_intern" sb-sys:system-area-pointer (d :sap) (word :sap))
(declaim (ftype (function (sb-sys:system-area-pointer word-index fixnum) sb-sys:system-area-pointer) wi-name))
(defun wi-name (d index n)
  "C's string of node N's word, of the dictionary D: made when first asked
for, when the words were made in Lisp (L-2.17a)."
  (let ((names (word-index-names index)))
    (when (zerop (aref names n))
      (setf (aref names n)
            (sb-sys:sap-int (the sb-sys:system-area-pointer
                                 (wi-with-c-string (svref (word-index-words index) n)
                                   (lambda (word) (%nd-intern d word)))))))
    (sb-sys:int-sap (aref names n))))

(declaim (inline wi-char))
(declaim (ftype (function (octets fixnum boolean) fixnum) wi-char))
(defun wi-char (v i signed)
  "Byte I of the C string V (0 past its end), as C's char."
  (let ((b (if (< i (length v)) (aref v i) 0)))
    (if (and signed (> b 127)) (- b 256) b)))

(declaim (ftype (function (octets octets fixnum boolean) fixnum) wi-order))
(defun wi-order (s w kind signed)
  "dict_order_bare() (KIND 0), dict_order_strict() (1), dict_order_wild()
(2): the search string S against the dictionary word W."
  (let ((i 0))
    (declare (fixnum i))
    (if (= kind 2)
        (loop while (let ((a (wi-char s i signed)))
                      (and (= a (wi-char w i signed)) (/= a 3) (/= a 0)))
              do (incf i))
        (loop while (let ((a (wi-char s i signed))) (and (= a (wi-char w i signed)) (/= a 0)))
              do (incf i)))
    (let ((a (wi-char s i signed)) (b (wi-char w i signed)))
      (case kind
        (1 (- a b))
        (0 (- a (if (= b 3) 0 b)))
        (t (if (= a 42) 0 (- (if (= a 3) 0 a) (if (= b 3) 0 b))))))))

(declaim (ftype (function (octets) (or null fixnum)) wi-subscript))
(defun wi-subscript (v) (position 3 v :from-end t))

(declaim (ftype (function (octets octets) boolean) wi-subscript-match))
(defun wi-subscript-match (s w)
  "subscr_match(): S without a subscript matches every word but an idiom's
(subscript _I); with one, the words with the same subscript."
  (let ((ss (wi-subscript s)) (ws (wi-subscript w)))
    (cond ((null ss)
           (or (null ws)
               (not (and (= (length w) (+ ws 3))
                         (= (aref w (+ ws 1)) (char-code #\_))
                         (= (aref w (+ ws 2)) (char-code #\I))))))
          ((null ws) nil)
          (t (and (= (- (length s) ss) (- (length w) ws))
                  (not (mismatch s w :start1 ss :start2 ws)))))))

(declaim (ftype (function (octets) octets) wi-wild-text))
(defun wi-wild-text (s)
  "dict_node_wild_lookup(): the rightmost dot after the wildcard, not last,
is the subscript's."
  (let ((dot (position (char-code #\.) s :from-end t))
        (star (position (char-code #\*) s :from-end t)))
    (if (and dot (< (1+ dot) (length s)) (or (null star) (> dot star)))
        (let ((copy (copy-seq s))) (setf (aref copy dot) 3) copy)
        s)))

(declaim (ftype (function (word-index octets fixnum) list) wi-find))
(defun wi-find (index s kind)
  "The nodes matching S, in the order of rdictionary_lookup()'s list:
KIND 0 bare, 1 strict, 2 wild (S already prepared by WI-WILD-TEXT)."
  (let ((words (word-index-words index)) (left (word-index-left index))
        (right (word-index-right index)) (signed (word-index-signed-char index)))
    (labels ((visit (n acc)
               (declare (fixnum n))
               (when (minusp n) (return-from visit acc))
               (let ((m (wi-order s (svref words n) kind signed)))
                 (declare (fixnum m))
                 (loop until (zerop m) do
                   (setf n (if (plusp m) (aref right n) (aref left n)))
                   (when (minusp n) (return-from visit acc))
                   (setf m (wi-order s (svref words n) kind signed))))
               ;; more than one match: the right subtree first, as C
               (unless (minusp (aref right n)) (setf acc (visit (aref right n) acc)))
               (when (or (/= kind 2) (wi-subscript-match s (svref words n)))
                 (push n acc))
               (unless (minusp (aref left n)) (setf acc (visit (aref left n) acc)))
               acc))
      (visit (word-index-root index) '()))))

(declaim (ftype (function (word-index octets) fixnum) wi-exists))
(defun wi-exists (index s)
  "dict_node_exists_lookup(): the first node on the way down that matches S
(bare), or -1."
  (let ((words (word-index-words index)) (signed (word-index-signed-char index))
        (n (word-index-root index)))
    (declare (fixnum n))
    (loop until (minusp n) do
      (let ((m (wi-order s (svref words n) 0 signed)))
        (declare (fixnum m))
        (cond ((zerop m) (return n))
              ((plusp m) (setf n (aref (word-index-right index) n)))
              (t (setf n (aref (word-index-left index) n)))))
          finally (return -1))))

(declaim (ftype (function (word-index octets fixnum) list) wi-lookup))
(defun wi-lookup (index s kind)
  "Lookup KIND (0 bare, 1 strict, 2 wild, 3 exists) of S: a list of nodes."
  (case kind
    (3 (let ((n (wi-exists index s))) (if (minusp n) '() (list n))))
    (2 (wi-find index (wi-wild-text s) 2))
    (t (wi-find index s kind))))

(defun wi-of (d state)
  (or (nd-dictionary-index state) (setf (nd-dictionary-index state) (wi-build d state))))

(declaim (ftype (function (sb-sys:system-area-pointer sb-sys:system-area-pointer fixnum
                           sb-sys:system-area-pointer fixnum) fixnum) wi-find-for-c))
(defun wi-find-for-c (d text kind buffer capacity)
  "LG-ND-FIND: write the C addresses of the nodes into BUFFER (when they fit)."
  (let* ((index (the word-index (wi-of d (nd-state d))))
         (found (wi-lookup index (wi-sap-octets text) kind))
         (count 0))
    (declare (fixnum count))
    (dolist (n found count)
      (when (< count capacity)
        (setf (sb-sys:sap-ref-64 buffer (* 8 count)) (aref (word-index-nodes index) n)))
      (incf count))))

(sb-alien:define-alien-callable lg-nd-find sb-alien:int
    ((d sb-sys:system-area-pointer) (text sb-sys:system-area-pointer) (kind sb-alien:int)
     (buffer sb-sys:system-area-pointer) (capacity sb-alien:int))
  (handler-case (wi-find-for-c d text kind buffer capacity)
    (error (e) (push (princ-to-string e) *word-index-errors*) -1)))

(declaim (ftype (function () (values)) install-word-index))
(defun install-word-index ()
  "C's lookups use the Lisp index of each dictionary imported from now on;
with *LISP-WORD-INDEX* NIL, C's tree.  The dictionaries already open keep
their choice."
  (%nd-index-callback (sb-alien:alien-sap (sb-alien:alien-callable-function 'lg-nd-find))
                      (if (and *lisp-storage* *lisp-word-index*) 1 0))
  (values))

;;; For the tokenizer and the expression lookup

(declaim (ftype (function () (or null (cons nd-dictionary word-index))) sentence-word-index))
(defun sentence-word-index ()
  "The dictionary of *SENT* and its Lisp index, when C uses the index too."
  (let ((d (if *ls* *dictionary* (%lx-dict *sent*))))
    (when (if *ls* (sf-indexed (ls-facts *ls*)) (/= 0 (%nd-indexed d)))
      (let ((state (gethash (sb-sys:sap-int d) *native-dictionaries*)))
        (when state (cons state (the word-index (wi-of d state))))))))

(declaim (ftype (function (string) octets) wi-octets))
(defun wi-octets (s) (sb-ext:string-to-octets s :external-format :utf-8))

(declaim (ftype (function (string) boolean) wi-has-word))
(defun wi-has-word (w)
  "dict_has_word(): on the Lisp index, or C's when C uses its tree."
  (let ((pair (sentence-word-index)))
    (if pair
        (not (minusp (wi-exists (cdr pair) (wi-octets w))))
        (/= 0 (%tok-dict-has-word *sent* w)))))

(defsap %wi-dialect-cost "lg_md_cost_value" sb-alien:single-float (o :sap) (i sb-alien:unsigned-int))
(defsap %wi-new-exp "lg_lx_new_exp" sb-sys:system-area-pointer (s :sap) (type sb-alien:int) (first :sap))
(defsap %wi-enext "lg_lx_enext" sb-alien:void (e :sap) (next :sap))

(declaim (ftype (function (sb-sys:system-area-pointer nd-expression sb-sys:system-area-pointer)
                          sb-sys:system-area-pointer)
                wi-copy-expression))
(defun wi-copy-expression (s e opts)
  "copy_Exp() (lookup-exprs.c) of the dictionary's expression E into the
sentence S, from its Lisp record (L-2.15c): each node copied, a dialect
tag's cost added to its node's cost (with OPTS), the operands in order."
  (let ((v (%wi-new-exp s (nd-expression-type e) +null+)))
    (if (= 3 (nd-expression-type e))
        (%nd-fill v 3 (nd-expression-position e) (nd-expression-tag e) (nd-expression-id e)
                  (nd-expression-far e) (nd-expression-cost e)
                  (condesc-view (nd-expression-descriptor e)) +null+)
        (let ((cost (nd-expression-cost e)) (first +null+) (last +null+))
          (declare (type single-float cost))
          (when (and (not (null-sap opts)) (= 1 (nd-expression-tag e)))
            (setf cost (+ cost (%wi-dialect-cost opts (nd-expression-id e)))))
          (loop for child = (nd-expression-first e) then (nd-expression-next child) while child do
            (let ((new (wi-copy-expression s child opts)))
              (if (null-sap last) (setf first new) (%wi-enext last new))
              (setf last new)))
          (%nd-fill v (nd-expression-type e) (nd-expression-position e) (nd-expression-tag e)
                    (nd-expression-id e) (nd-expression-far e) cost first +null+)))
    v))

(declaim (ftype (function (string boolean sb-sys:system-area-pointer function) boolean) wi-map-entries))
(defun wi-map-entries (text wild opts fn)
  "Call FN with the C word and the sentence's copy of the expression of each
entry of TEXT (a wildcard lookup when WILD), in C's order, and return T; or
NIL, doing nothing, when C's lookup is used.  The copies are made from the
dictionary's Lisp records (L-2.15c): no C view of the dictionary is made."
  (let ((pair (sentence-word-index)))
    (when pair
      (let* ((index (cdr pair)) (d (if *ls* *dictionary* (%lx-dict *sent*)))
             (nodes (wi-lookup index (wi-octets text) (if wild 2 0)))
             ;; every copy first: a failure gives no entry at all, as a
             ;; failed lg_nd_lookup() did
             (copies (handler-case
                         (mapcar (lambda (n)
                                   (wi-copy-expression *sent* (nd-entry-expression (svref (word-index-entries index) n)) opts))
                                 nodes)
                       (error (e)
                         (push (princ-to-string e) *dictionary-storage-errors*)
                         (%nd-fail d)
                         (return-from wi-map-entries t)))))
        (loop for n in nodes for copy in copies do
          (funcall fn (wi-name d index n) copy))
        t))))

;;; word_contains() (dict-utils.c), for the tokenizer's entity checks

(declaim (ftype (function (t t) boolean) wi-exp-compare)
         (ftype (function (t t) boolean) wi-exp-contains))
(defun wi-exp-compare (a b)
  "exp_compare(): the same tree, costs within 1e-7."
  (cond ((and (null a) (null b)) t)
        ((or (null a) (null b)) nil)
        ((/= (nd-expression-type a) (nd-expression-type b)) nil)
        ((not (< (abs (- (nd-expression-cost a) (nd-expression-cost b))) 1f-7)) nil)
        ((= 3 (nd-expression-type a))
         (and (eq (nd-expression-descriptor a) (nd-expression-descriptor b))
              (= (nd-expression-id a) (nd-expression-id b))))
        (t (loop for x = (nd-expression-first a) then (nd-expression-next x)
                 for y = (nd-expression-first b) then (nd-expression-next y)
                 while (and x y)
                 unless (wi-exp-compare x y) do (return nil)
                 finally (return (and (null x) (null y)))))))
(defun wi-exp-contains (super sub)
  "exp_contains(): SUB is SUPER or one of its subexpressions."
  (cond ((or (null sub) (null super)) nil)
        ((wi-exp-compare sub super) t)
        ((= 3 (nd-expression-type super)) nil)
        (t (loop for o = (nd-expression-first super) then (nd-expression-next o) while o
                 thereis (wi-exp-contains o sub)))))

(declaim (ftype (function (string string) (member -1 0 1)) wi-word-contains))
(defun wi-word-contains (word macro)
  "word_contains(): 1 when an entry of WORD has the expression of MACRO's
first entry in it, 0 when not; -1 when C's dictionary must be asked."
  (let ((pair (sentence-word-index)))
    (if (null pair) -1
        (let* ((index (cdr pair)) (entries (word-index-entries index))
               (words (wi-lookup index (wi-octets word) 0))
               (macros (wi-lookup index (wi-octets macro) 0)))
          (if (or (null words) (null macros)) 0
              (let ((m (nd-entry-expression (svref entries (first macros)))))
                (if (loop for n in words
                          thereis (wi-exp-contains (nd-entry-expression (svref entries n)) m))
                    1 0)))))))
