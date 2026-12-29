;;;; native-disjuncts.lisp -- a sentence's disjuncts built and packed in Lisp.
;;;;
;;;; L-2.14p, first part: what C does between the expressions and the
;;;; packed block that power pruning reads, done in Lisp -- a translation of
;;;; build_sentence_disjuncts() and prepare_to_parse() (parse/preparation.c:
;;;; the disjuncts of each word, duplicates removed, connectors given their
;;;; nearest word) and pack_sentence_for_pruning() (disjunct-utils.c: the
;;;; disjuncts and connectors packed per word, identical connector tails
;;;; ("tracons") shared, their reference counts and the tracon list; Link
;;;; Grammar 5.13.2, LGPL 2.1).  The result is the native block itself
;;;; (kd-d and kd-c records, src/prune-access.lisp), with no C record in
;;;; between.
;;;;
;;;; For now it runs beside C: NATIVE-PACK-CHECK compares it, field by
;;;; field, with the block C packed (as src/disjunct-storage.lisp imports
;;;; it), and tests/native-pack-test.lisp runs that comparison on the
;;;; corpus.  When every sentence agrees, the packed block will come from
;;;; here, and C's copy will only be written from it.
;;;;
;;;; C's hash tables (the duplicate table, tracon_set) decide only how fast
;;;; an equal disjunct or tracon is found, never which: the results here
;;;; depend only on equality, and on the order in which C meets the
;;;; disjuncts and connectors, which is kept.

(in-package #:linkgram)

(declaim (optimize (safety 1) (debug 1) (speed 2)))

(defsap %kd-x-origins "lg_kd_x_origins" sb-sys:system-area-pointer (x :sap))
(defsap %kd-set-native-build "lg_kd_set_native_build" sb-alien:void (f :sap))
(defsap %kd-set-native-parse-pack "lg_kd_set_native_parse_pack" sb-alien:void (f :sap))
(defsap %kd-word-disjuncts "lg_kd_word_disjuncts" sb-alien:void (s :sap) (w sb-alien:unsigned-int) (n sb-alien:unsigned-int))
(defsap %kd-next-id "lg_kd_next_id" sb-alien:unsigned-int (ts :sap) (dir sb-alien:int))

;;; A disjunct before packing: Link Grammar's Disjunct and Connector as
;;; build_disjunct() makes them, with typed fields.

(deftype hash62 () '(unsigned-byte 62))
(deftype hash32 () '(unsigned-byte 32))

(defstruct (nx-connector (:constructor make-nx-connector (desc id uc multi exp-pos far num dir)))
  "A connector of a built disjunct: its descriptor (the dictionary's
record, src/condesc.lisp), the C descriptor's address as a number (C
compares descriptors by address), its
upper-case number, multi (0 or 1), its expression position and farthest
word, and NUM, 2*id+multi: what C compares and hashes (connector_num()).
One record for each connector C makes: clauses that share a tail share it
(src/disjuncts.lisp, tcon-nx), as C's share their Connector."
  (desc nil :type condesc :read-only t)
  (id 0 :type (unsigned-byte 62) :read-only t)
  (uc 0 :type fixnum :read-only t)
  (multi 0 :type (integer 0 1) :read-only t)
  (exp-pos 0 :type fixnum :read-only t)
  (far 0 :type fixnum :read-only t)
  (num 0 :type hash62 :read-only t)
  (dir 0 :type (integer 0 1) :read-only t))

(defstruct (nx-disjunct (:constructor make-nx-disjunct (text cost origins left right origin-view)))
  "A built disjunct: its word string, cost, word origins (as kd-d-origins
holds them) and its left and right connectors, nearest first.
ORIGIN-VIEW is the C gword_set it was built with (its X node's), and
BUILT-ORIGINS its origins then: while they stay the same, C's copy keeps
that set (kd-origin-view)."
  (text "" :type simple-string :read-only t)
  (cost 0.0f0 :type single-float)
  (origins #() :type simple-vector)
  (left #() :type simple-vector :read-only t)
  (right #() :type simple-vector :read-only t)
  (origin-view (sb-sys:int-sap 0) :type sb-sys:system-area-pointer :read-only t)
  (built-origins #() :type simple-vector))

(declaim (inline nx-mix) (ftype (function (hash32 hash62) hash32) nx-mix))
(defun nx-mix (h n)
  "One step of a connector-list hash (as connector_list_hash() combines);
32 bits, so that every step stays a fixnum (equality is checked apart)."
  (declare (type hash32 h) (type hash62 n))
  (logand #xFFFFFFFF (+ (* h 31) (logand n #xFFFFFFFF))))

;;; build_disjunct(), on the clauses of src/disjuncts.lisp

(defvar *nx-condescs* nil "The descriptor table of the sentence whose disjuncts are built.")
(declaim (type (or null condesc-table) *nx-condescs*))
(declaim (ftype (function (nd-expression) nx-connector) nx-connector-of-record))
(defun nx-connector-of-record (e)
  "NX-CONNECTOR-OF for an expression record (L-2.15d)."
  (let* ((desc (nd-expression-descriptor e)) (id (condesc-id desc)) (multi (nd-expression-tag e)))
    (make-nx-connector desc id (condesc-uc desc) multi (nd-expression-position e) (nd-expression-far e)
                       (logand #x3FFFFFFFFFFFFFFF (+ (* 2 id) multi))
                       (if (= (nd-expression-id e) (char-code #\+)) 1 0))))

(declaim (ftype (function (nd-expression) (values (or null clause) (or null clause))) build-clause-record))
(defun build-clause-record (e)
  "build_clause() on an expression record (L-2.15d), as BUILD-CLAUSE on C's."
  (let ((type (nd-expression-type e)))
    (cond
      ((= type +and-type+)
       (let ((c (make-clause nil 0.0f0 nil)) (last nil))
         (declare (type (or null clause) c last))
         (loop for opd = (nd-expression-first e) then (nd-expression-next opd)
               while opd
               do (let ((c2 (build-clause-record opd)) (head nil))
                    (declare (type (or null clause) c2 head))
                    (loop for c3 = c then (clause-next c3)
                          while c3
                          do (loop for c4 = c2 then (clause-next c4)
                                   while c4
                                   do (let ((c5 (make-clause (catenate (clause-tcons c4) (clause-tcons c3))
                                                             (+ (clause-totcost c3) (clause-totcost c4))
                                                             head)))
                                        (unless head (setf last c5))
                                        (setf head c5))))
                    (setf c head)))
         (when (and c (null (clause-next c))) (setf last c))
         (when c (add-cost c (nd-expression-cost e)))
         (values c last)))
      ((= type +or-type+)
       (multiple-value-bind (c or-last) (build-clause-record (nd-expression-first e))
         (declare (type (or null clause) c or-last))
         (loop for opd = (nd-expression-next (nd-expression-first e)) then (nd-expression-next opd)
               while opd
               do (multiple-value-bind (more last) (build-clause-record opd)
                    (setf (clause-next or-last) more
                          or-last last)))
         (when c (add-cost c (nd-expression-cost e)))
         (values c or-last)))
      ((= type +connector-type+)
       ;; build_terminal()
       (setf (nd-expression-position e) *exp-pos*)
       (incf *exp-pos*)
       (let ((c (make-clause (make-tcon e nil) (nd-expression-cost e) nil)))
         (values c c)))
      (t (error "linkgram: unknown expression type ~D" type)))))

(declaim (ftype (function (sb-sys:system-area-pointer) nx-connector) nx-connector-of))
(defun nx-connector-of (e)
  "connector_new() and the fields build_disjunct() copies from the terminal E."
  (let* ((desc (condesc-of *nx-condescs* (%nd-edge e 2))) (id (condesc-id desc)) (multi (%nd-field e 2)))
    (make-nx-connector desc id (condesc-uc desc) multi (%nd-field e 1) (%nd-field e 4)
                       (logand #x3FFFFFFFFFFFFFFF (+ (* 2 id) multi))
                       (if (= (%exp-dir e) (char-code #\+)) 1 0))))

(declaim (ftype (function (t simple-string simple-vector single-float
                           sb-sys:system-area-pointer) list)
                nx-build-for-exp))
(defun nx-build-for-exp (exp word origins cost-cutoff origin-view)
  "build_disjuncts_for_exp() for one X node: its disjuncts, the last clause
first, as build_disjunct() links them."
  (let ((*exp-pos* 0) (disjuncts '()))
    (loop for cl = (values (if (nd-expression-p exp) (build-clause-record exp) (build-clause exp))) then (clause-next cl)
          while cl
          do (when (and (clause-tcons cl) (not (> (clause-totcost cl) cost-cutoff)))
               (let ((nleft 0) (nright 0))
                 (declare (type fixnum nleft nright))
                 ;; the connector records first (one per shared tail), then the sides
                 (loop for tc = (clause-tcons cl) then (tcon-next tc) while tc
                       do (let ((c (or (tcon-nx tc)
                                       (setf (tcon-nx tc) (let ((e (tcon-exp tc)))
                                                            (if (nd-expression-p e) (nx-connector-of-record e) (nx-connector-of e)))))))
                            (if (= 1 (nx-connector-dir c)) (incf nright) (incf nleft))))
                 (let ((left (make-array nleft)) (right (make-array nright)) (i 0) (j 0))
                   (declare (type fixnum i j))
                   (loop for tc = (clause-tcons cl) then (tcon-next tc) while tc
                         do (let ((c (tcon-nx tc)))
                              (declare (type nx-connector c))
                              (if (= 1 (nx-connector-dir c))
                                  (progn (setf (svref right j) c) (incf j))
                                  (progn (setf (svref left i) c) (incf i)))))
                   (let ((d (make-nx-disjunct word (clause-totcost cl) origins left right origin-view)))
                     (setf (nx-disjunct-built-origins d) origins)
                     (push d disjuncts))))))
    disjuncts))

;;; eliminate_duplicate_disjuncts() and gword_set_union()

(declaim (ftype (function (t t) boolean) nx-same-gword-p))
(defun nx-same-gword-p (a b)
  (or (eq a b)
      (and (typep a 'sb-sys:system-area-pointer) (typep b 'sb-sys:system-area-pointer) (sb-sys:sap= a b))))

(declaim (ftype (function (simple-vector simple-vector) simple-vector) nx-origins-union))
(defun nx-origins-union (kept eliminated)
  "gword_set_union(): KEPT if ELIMINATED adds nothing; else, as C prepends
each element, KEPT reversed followed by the new ones reversed."
  (let ((new (loop for e across eliminated
                   unless (find e kept :test #'nx-same-gword-p) collect e)))
    (if (null new)
        kept
        (concatenate 'simple-vector (reverse kept) (nreverse new)))))

(declaim (ftype (function (nx-disjunct hash32) hash32) nx-disjunct-hash))
(defun nx-disjunct-hash (d text-hash)
  "A hash of what disjuncts_equal() compares: the connectors, and the word
(TEXT-HASH, the hash of its string)."
  (let ((h 0))
    (declare (type hash32 h))
    (loop for c across (nx-disjunct-left d) do (setf h (nx-mix h (nx-connector-num c))))
    (setf h (nx-mix h 7))
    (loop for c across (nx-disjunct-right d) do (setf h (nx-mix h (nx-connector-num c))))
    (nx-mix h text-hash)))

(declaim (ftype (function (simple-vector simple-vector) boolean) nx-same-connectors-p))
(defun nx-same-connectors-p (a b)
  (and (= (length a) (length b))
       (loop for x across a for y across b
             always (= (nx-connector-num x) (nx-connector-num y)))))

(declaim (ftype (function (list) list) nx-eliminate-duplicates))
(defun nx-eliminate-duplicates (disjuncts)
  "eliminate_duplicate_disjuncts(dw, false): the first of equal disjuncts
stays, with the lowest cost and the union of their word origins.  Equal:
the same connectors (descriptor and multi) on each side, and the same word."
  (let ((seen (make-hash-table :test 'eql :size (max 16 (* 2 (length disjuncts)))))
        (kept '()) (last-text "") (text-hash 0))
    (declare (type simple-string last-text) (type hash32 text-hash))
    (dolist (d disjuncts (nreverse kept))
      ;; an X node's disjuncts share their word string: hash it once
      (unless (eq (nx-disjunct-text d) last-text)
        (setf last-text (nx-disjunct-text d)
              text-hash (logand #xFFFFFFFF (sxhash last-text))))
      (let* ((h (nx-disjunct-hash d text-hash))
             (first (dolist (x (gethash h seen) nil)
                      (when (and (nx-same-connectors-p (nx-disjunct-left x) (nx-disjunct-left d))
                                 (nx-same-connectors-p (nx-disjunct-right x) (nx-disjunct-right d))
                                 (string= (nx-disjunct-text x) (nx-disjunct-text d)))
                        (return x)))))
        (if first
            (progn
              (when (< (nx-disjunct-cost d) (nx-disjunct-cost first))
                (setf (nx-disjunct-cost first) (nx-disjunct-cost d)))
              (setf (nx-disjunct-origins first)
                    (nx-origins-union (nx-disjunct-origins first) (nx-disjunct-origins d))))
            (progn (push d (gethash h seen)) (push d kept)))))))

;;; setup_connectors()
;;;
;;; set_dist_fields() gives the connectors, from the last outwards, the
;;; nearest words w+delta, w+2*delta ...; each is stored in a byte
;;; (nearest_word is uint8_t) and the next is counted from the stored byte,
;;; so the I-th of N connectors gets (w + delta*(N-I)) mod 256: a left
;;; connector that would reach before word 0 gets 255 (BAD_WORD) or less,
;;; never a negative number, and setup_connectors() never drops a disjunct
;;; for its left side (power pruning does, later).

(declaim (inline nx-near) (ftype (function (fixnum fixnum fixnum fixnum) fixnum) nx-near))
(defun nx-near (w delta n i)
  "The nearest word set_dist_fields() gives the I-th of N connectors of word W."
  (declare (type fixnum w delta n i))
  (logand 255 (+ w (* delta (- n i)))))

(declaim (ftype (function (list fixnum fixnum) list) nx-setup-connectors))
(defun nx-setup-connectors (disjuncts w length)
  "setup_connectors() for word W: the disjuncts that can link within the
sentence, in reverse order (C prepends each)."
  (let ((kept '()))
    (dolist (d disjuncts kept)
      (let ((nl (length (nx-disjunct-left d))) (nr (length (nx-disjunct-right d))))
        ;; set_dist_fields(d->left, w, -1) < 0 cannot hold (see above)
        (unless (or (and (plusp nl) (< (nx-near w -1 nl 0) 0))
                    (>= (if (plusp nr) (nx-near w 1 nr 0) w) length))
          (push d kept))))))

;;; pack_sentence_for_pruning()

(defstruct (nx-pack (:constructor make-nx-pack (length encode)))
  "The state of pack_sentence(): the records made so far, the tracon list
(connector indices), per-word counts of upper-case connector types, the
last word that counted each type, and the tracon sets (hash -> kd-c)."
  (length 0 :type fixnum :read-only t)
  (encode nil :type boolean :read-only t)
  (disjuncts (make-array 256 :adjustable t :fill-pointer 0) :type (and (vector t) (not simple-array)))
  (connectors (make-array 1024 :adjustable t :fill-pointer 0) :type (and (vector t) (not simple-array)))
  (tracons (vector (make-array 256 :adjustable t :fill-pointer 0) (make-array 256 :adjustable t :fill-pointer 0))
   :type simple-vector)
  (ncu (vector nil nil) :type simple-vector)
  (uc-seen (vector (make-array 256 :element-type 'fixnum :initial-element -1)
                   (make-array 256 :element-type 'fixnum :initial-element -1))
   :type simple-vector)
  (sets (vector (make-hash-table :test 'eql) (make-hash-table :test 'eql)) :type simple-vector)
  (heads #() :type simple-vector)
  ;; for parsing: the next tracon id in each direction
  (next-id (make-array 2 :element-type 'fixnum :initial-element 0) :type (simple-array fixnum (2)))
  (hashes (make-array 64 :element-type 'hash32 :initial-element 0) :type (simple-array hash32 (*))))

(defun nx-pack-fits-p (p ndisjuncts nconnectors)
  "True when the pack P has exactly NDISJUNCTS disjuncts and NCONNECTORS
connectors, the room C allocated for it."
  (declare (type fixnum ndisjuncts nconnectors))
  (and (nx-pack-p p)
       (= (length (nx-pack-disjuncts p)) ndisjuncts)
       (= (length (nx-pack-connectors p)) nconnectors)))

(declaim (ftype (function (kd-c simple-vector fixnum) boolean) nx-tracon-equal-p))
(defun nx-tracon-equal-p (c connectors i)
  "connector_list_equal(): the packed tracon at C has the connectors of
CONNECTORS from the I-th on (descriptor and multi), and no more."
  (declare (type fixnum i))
  (let ((n (length connectors)))
    (loop (cond ((null c) (return (= i n)))
                ((= i n) (return nil))
                (t (let ((o (svref connectors i)))
                     (unless (and (eq (kd-c-desc c) (nx-connector-desc o))
                                  (= (aref (kd-c-fields c) 4) (nx-connector-multi o)))
                       (return nil)))
                   (setf c (kd-c-next c)) (incf i))))))

(declaim (ftype (function (nx-pack simple-vector (integer 0 1) fixnum) (or null kd-c)) nx-pack-side))
(defun nx-pack-side (p connectors dir w)
  "pack_connectors(): the packed connectors of one side of a disjunct, a
shared tracon from where an equal one was packed before for this word."
  (let ((n (length connectors)))
    (declare (type fixnum n))
    (when (zerop n) (return-from nx-pack-side nil))
    (when (< (length (nx-pack-hashes p)) (1+ n))
      (setf (nx-pack-hashes p) (make-array (* 2 (1+ n)) :element-type 'hash32 :initial-element 0)))
    (let ((hashes (nx-pack-hashes p))
          (set (svref (nx-pack-sets p) dir))
          (delta (if (zerop dir) -1 1))
          (head nil) (prev nil))
      (declare (type (simple-array hash32 (*)) hashes) (type hash-table set) (type fixnum delta))
      ;; the hash of the tracon starting at each connector
      (setf (aref hashes n) 0)
      (loop for i of-type fixnum downfrom (1- n) to 0
            do (setf (aref hashes i) (nx-mix (aref hashes (1+ i)) (nx-connector-num (svref connectors i)))))
      (dotimes (i n)
        (let* ((o (svref connectors i)) (shallow (if (zerop i) 1 0))
               ;; tracon_set_shallow(): a shallow first connector is part of the tracon
               (key (logxor (aref hashes i) shallow))
               (found (when (nx-pack-encode p)
                        (dolist (c (gethash key set) nil)
                          (when (and (= (aref (kd-c-fields c) 5) shallow) (nx-tracon-equal-p c connectors i))
                            (return c))))))
          (declare (type fixnum shallow))
          (cond (found
                 ;; an equal tracon was packed: share it, count the sharing
                 (loop for c = found then (kd-c-next c) while c
                       do (incf (aref (kd-c-fields c) 2)))
                 (if prev (setf (kd-c-next prev) found) (setf head found))
                 (return-from nx-pack-side head))
                (t
                 (let* ((index (length (nx-pack-connectors p)))
                        (c (make-kd-c :index index :desc (nx-connector-desc o)))
                        (f (kd-c-fields c)))
                   (setf (aref f 0) (nx-near w delta n i) (aref f 1) (nx-connector-far o)
                         (aref f 2) 1 (aref f 3) 0 (aref f 4) (nx-connector-multi o)
                         (aref f 5) shallow (aref f 6) 0 (aref f 7) (nx-connector-exp-pos o))
                   (vector-push-extend c (nx-pack-connectors p))
                   (when (nx-pack-encode p)
                     ;; a new tracon: in the set, and in the tracon list
                     (push c (gethash key set))
                     (vector-push-extend index (svref (nx-pack-tracons p) dir)))
                   (let ((seen (svref (nx-pack-uc-seen p) dir)) (uc (nx-connector-uc o)))
                     (declare (type (simple-array fixnum (*)) seen) (type fixnum uc))
                     (when (>= uc (length seen))
                       (let ((bigger (make-array (* 2 (1+ uc)) :element-type 'fixnum :initial-element -1)))
                         (replace bigger seen)
                         (setf seen bigger (svref (nx-pack-uc-seen p) dir) bigger)))
                     ;; ts->uc_seen: the last word that counted this upper-case type
                     (unless (= (aref seen uc) w)
                       (setf (aref seen uc) w)
                       (incf (aref (the (simple-array fixnum (*)) (svref (nx-pack-ncu p) dir)) w))))
                   (if prev (setf (kd-c-next prev) c) (setf head c))
                   (setf prev c))))))
      head)))

(declaim (ftype (function (list fixnum fixnum) nx-pack) nx-pack-sentence))
(defun nx-pack-sentence (words length min-len-encoding)
  "pack_sentence(sent, true) on WORDS, each word's disjuncts in order."
  (let ((p (make-nx-pack length (>= length min-len-encoding))))
    (dotimes (dir 2)
      (setf (svref (nx-pack-ncu p) dir) (make-array length :element-type 'fixnum :initial-element 0)))
    (setf (nx-pack-heads p) (make-array length :initial-element nil))
    (loop for disjuncts in words for w of-type fixnum from 0
          do ;; tracon sets are reset at each word (the pruning token)
             (when (nx-pack-encode p) (clrhash (svref (nx-pack-sets p) 0)) (clrhash (svref (nx-pack-sets p) 1)))
             (let ((prev nil))
               (dolist (d disjuncts)
                 (let ((kd (make-kd-d :text (nx-disjunct-text d) :cost (nx-disjunct-cost d)
                                      :origins (nx-disjunct-origins d)
                                      :origin-view (nx-disjunct-origin-view d)
                                      :original-origins (copy-seq (nx-disjunct-built-origins d)))))
                   (vector-push-extend kd (nx-pack-disjuncts p))
                   (setf (kd-d-left kd) (nx-pack-side p (nx-disjunct-left d) 0 w)
                         (kd-d-right kd) (nx-pack-side p (nx-disjunct-right d) 1 w))
                   (if prev (setf (kd-d-next prev) kd) (setf (svref (nx-pack-heads p) w) kd))
                   (setf prev kd)))))
    p))

;;; The whole sentence

(declaim (ftype (function (sb-sys:system-area-pointer kd-block td-sentence) list) nx-sentence-disjuncts-records))
(declaim (ftype (function (sb-sys:system-area-pointer kd-block) list) nx-sentence-disjuncts))
(defun nx-sentence-disjuncts (s block)
  "build_sentence_disjuncts(), eliminate_duplicate_disjuncts() and
setup_connectors() for sentence S: each word's disjuncts, in C's order.
BLOCK gives the word origins' native words."
  ;; L-2.15d: on the sentence's Lisp records when C has no copies of them
  (let ((records (se-records s)))
    (when records (return-from nx-sentence-disjuncts (nx-sentence-disjuncts-records s block records))))
  (se-x-views s)
  (let ((length (sentence-length s)) (*nx-condescs* (sentence-condescs s)))
    (loop for w below length
          collect (let ((disjuncts '()))
                    (loop for x = (%lx-slot s w) then (%lx-xnext x)
                          until (null-sap x)
                          do (let ((exp (%lx-xexp x)))
                               (unless (null-sap exp)
                                 ;; catenate_disjuncts(dx, d): this X node's first
                                 (let ((gs (%kd-x-origins x)))
                                   (setf disjuncts
                                         (append (nx-build-for-exp exp (coerce (%lx-xstring x) 'simple-string)
                                                                   (kd-origins block gs)
                                                                   *disjunct-cost-cutoff* gs)
                                                 disjuncts))))))
                    (nx-eliminate-duplicates disjuncts)))
    ))

(defun nx-sentence-disjuncts-records (s block state)
  "NX-SENTENCE-DISJUNCTS on the sentence's records (L-2.15d): each X node's
expression record, its word as its origins.  L-2.15g: the word's own set
of C origins is found when C gets copies of the disjuncts (KD-ORIGIN-VIEW),
not here: the words need no C copies."
  (declare (ignore s block))
  (loop for slot across (td-sentence-slots state)
        collect (let ((disjuncts '()))
                  (loop for x = (td-slot-expressions slot) then (td-x-next x) while x
                        do (let ((exp (td-x-expression x)))
                             (when exp
                               (setf disjuncts
                                     (append (nx-build-for-exp exp (coerce (td-x-text x) 'simple-string)
                                                               (vector (td-x-word x)) *disjunct-cost-cutoff*
                                                               (sb-sys:int-sap 0))
                                             disjuncts)))))
                  (nx-eliminate-duplicates disjuncts))))

(declaim (ftype (function (sb-sys:system-area-pointer kd-block) nx-pack) native-pack))
(defun native-pack (s block)
  "The packed block for pruning of sentence S, built in Lisp."
  (let* ((length (sentence-length s))
         (words (loop for disjuncts in (nx-sentence-disjuncts s block) for w from 0
                      collect (nx-setup-connectors disjuncts w length))))
    (nx-pack-sentence words length (if *ls* (sf-min-len-encoding (ls-facts *ls*)) (so-field s 8)))))

;;; The comparison with C's block

(declaim (ftype (function (nx-pack kd-block) (or null string)) native-pack-difference))
(defun native-pack-difference (p b)
  "NIL when the Lisp block P is C's block B, field by field; else what differs."
  (let ((pd (nx-pack-disjuncts p)) (pc (nx-pack-connectors p))
        (bd (kd-block-disjuncts b)) (bc (kd-block-connectors b)))
    (let ((positions (make-hash-table :test 'eq)))
      (loop for x across pd for i from 0 do (setf (gethash x positions) i))
      (loop for y across bd for i from 0 do (setf (gethash y positions) i))
    (labels ((d-index (x v) (declare (ignore v)) (cond ((null x) -1) ((kd-d-p x) (gethash x positions -2)) (t -3)))
             (c-index (x) (cond ((null x) -1) ((kd-c-p x) (kd-c-index x)) (t -3)))
             (differ (fmt &rest args) (return-from native-pack-difference (apply #'format nil fmt args))))
      (unless (= (length pd) (length bd)) (differ "disjuncts: Lisp ~D, C ~D" (length pd) (length bd)))
      (unless (= (length pc) (length bc)) (differ "connectors: Lisp ~D, C ~D" (length pc) (length bc)))
      (loop for x across pd for y across bd for i from 0
            do (unless (string= (kd-d-text x) (kd-d-text y)) (differ "disjunct ~D text ~S ~S" i (kd-d-text x) (kd-d-text y)))
               (unless (= (sb-kernel:single-float-bits (kd-d-cost x)) (sb-kernel:single-float-bits (kd-d-cost y)))
                 (differ "disjunct ~D cost ~A ~A" i (kd-d-cost x) (kd-d-cost y)))
               (unless (= (d-index (kd-d-next x) pd) (d-index (kd-d-next y) bd)) (differ "disjunct ~D next" i))
               (unless (= (c-index (kd-d-left x)) (c-index (kd-d-left y))) (differ "disjunct ~D left ~D ~D" i (c-index (kd-d-left x)) (c-index (kd-d-left y))))
               (unless (= (c-index (kd-d-right x)) (c-index (kd-d-right y))) (differ "disjunct ~D right ~D ~D" i (c-index (kd-d-right x)) (c-index (kd-d-right y))))
               (unless (and (= (length (kd-d-origins x)) (length (kd-d-origins y)))
                            (every #'nx-same-gword-p (kd-d-origins x) (kd-d-origins y)))
                 (differ "disjunct ~D origins" i)))
      (loop for x across pc for y across bc for i from 0
            do (unless (equalp (kd-c-fields x) (kd-c-fields y)) (differ "connector ~D fields ~S ~S" i (kd-c-fields x) (kd-c-fields y)))
               (unless (= (c-index (kd-c-next x)) (c-index (kd-c-next y))) (differ "connector ~D next" i))
               (unless (eq (kd-c-desc x) (kd-c-desc y)) (differ "connector ~D descriptor" i)))
      (loop for y across (kd-block-heads b) for x across (nx-pack-heads p) for w from 0
            do (unless (= (d-index x pd) (d-index y bd)) (differ "word ~D first disjunct ~D ~D" w (d-index x pd) (d-index y bd))))
      (let ((tr (kd-block-tracons b)))
        (dotimes (dir 2)
          (let ((lisp (coerce (svref (nx-pack-tracons p) dir) 'list))
                (c (if tr (map 'list #'kd-c-index (aref tr dir)) '())))
            (unless (equal lisp c) (differ "tracon list ~D: Lisp ~D entries, C ~D" dir (length lisp) (length c))))))
      (dotimes (dir 2)
        (unless (equalp (coerce (svref (nx-pack-ncu p) dir) 'list) (coerce (aref (kd-block-ncu b) dir) 'list))
          (differ "per-word connector types ~D" dir)))
      nil))))

(declaim (type list *native-pack-differences*) (type fixnum *native-pack-checks*))
(defvar *native-pack-differences* '() "Sentences whose Lisp block differs from C's: (text . difference).")
(defvar *native-pack-checks* 0 "How many C blocks were compared.")

(declaim (ftype (function (kd-block) t) native-pack-check))
(defun native-pack-check (b)
  "Compare the Lisp block of B's sentence with B, the block C packed for
pruning; record a difference."
  (incf *native-pack-checks*)
  (let* ((s (kd-block-sent b))
         (difference (handler-case (native-pack-difference (native-pack s b) b)
                       (error (e) (format nil "error: ~A" e)))))
    (when difference
      (push (cons (or (read-utf8 (%tok-orig s)) "?") difference) *native-pack-differences*))))
;;; The parser's block (L-2.14q)
;;;
;;; classic_parse() asks LG-NATIVE-BUILD for the sizes of the packed block
;;; (C then makes room for it and builds nothing); the import of that block
;;; (kd-block-action, op 0) installs the Lisp records with NATIVE-PACK-INSTALL
;;; instead of reading C's, and writes C's copy from them.

(declaim (type fixnum *native-builds*))
(defvar *native-builds* 0 "How many blocks for pruning Lisp built for the parser.")

(declaim (ftype (function (kd-block t) kd-block) native-pack-install))
(defun native-pack-install (b p)
  "Put the Lisp block P into B, as kd-capture would have read C's."
  (let ((connectors (coerce (nx-pack-connectors p) 'simple-vector)))
    (setf (kd-block-disjuncts b) (coerce (nx-pack-disjuncts p) 'simple-vector)
          (kd-block-connectors b) connectors
          (kd-block-heads b) (nx-pack-heads p)
          (kd-block-tracons b) (when (nx-pack-encode p)
                                 (map 'simple-vector
                                      (lambda (indices) (map 'simple-vector (lambda (i) (svref connectors i)) indices))
                                      (nx-pack-tracons p)))
          (kd-block-ncu b) (map 'simple-vector #'identity (nx-pack-ncu p)))
    b))

(sb-alien::define-alien-callable lg-native-build sb-alien:int
    ((s sb-sys:system-area-pointer) (o sb-sys:system-area-pointer) (counts sb-sys:system-area-pointer))
  ;; a block left by a sentence whose import failed must never be taken
  ;; for this one (it may have the same address)
  (setf *native-pending* '())
  (handler-case
      (if (/= 0 (%so-option-raw o 1))
          ;; max_disjuncts: C trims the disjuncts at random, with its generator
          0
          (let* ((gwords (kd-word-maps s))
                 (p (let ((*disjunct-cost-cutoff* (%so-get-cost o)))
                      (native-pack s (make-kd-block :sent s :gwords gwords)))))
            (setf *native-pending* (list (sb-sys:sap-int s) gwords p))
            (setf (sb-sys:sap-ref-32 counts 0) (length (nx-pack-disjuncts p))
                  (sb-sys:sap-ref-32 counts 4) (length (nx-pack-connectors p)))
            (incf *native-builds*)
            1))
    (error (e)
      (setf *native-pending* '())
      (ignore-errors (%dict-message (format nil "Error: linkgram: disjuncts built in Lisp: ~A~%" e)))
      -1)))

(declaim (ftype (function () t) install-native-pack))
(defun install-native-pack ()
  "From now on (*lisp-native-pack*), the parser's disjuncts for pruning are
built and packed here; NIL: by C."
  (%kd-set-native-build (if *lisp-native-pack*
                            (sb-alien:alien-sap (sb-alien::alien-callable-function 'lg-native-build))
                            +null+))
  ;; L-2.14r: packing for parsing, also called when only compared (the test)
  (%kd-set-native-parse-pack (sb-alien:alien-sap (sb-alien::alien-callable-function 'lg-native-parse-pack))))

;;; pack_sentence_for_parsing() (L-2.14r)
;;;
;;; After pruning, C packs the surviving disjuncts again, for parsing: the
;;; same copying and tail sharing, with three differences (disjunct-utils.c,
;;; pack_connectors() with is_pruning false): the tracon sets are reset when
;;; the disjunct's word origins (its gword_set, "token") change, not at each
;;; word; a tracon found is not shared when its nearest or farthest word
;;; differs; each new connector gets a tracon number (next_id, from
;;; NULL_TRACON_BLOCK = 256 in each direction) instead of a reference count.
;;; Then gword_record_in_connector() gives each connector its disjunct's
;;; word origins (a shared connector keeps the last disjunct's).  As when C's
;;; block is imported (kd-capture), the reference count, the shallow flag and
;;; the expression position of a parsing connector are 0.

(defconstant +null-tracon-block+ 256 "NULL_TRACON_BLOCK (connectors.h): the first tracon number.")

(declaim (ftype (function (kd-d) t) nx-origin-token))
(defun nx-origin-token (d)
  "What C compares to reset the tracon sets: the address of the disjunct's
gword_set; a disjunct whose origins changed (merged duplicates) has a set
of its own (kd-origin-view makes it), so it is its own token."
  (let ((view (kd-d-origin-view d)))
    (cond ((not (and view (equalp (kd-d-origins d) (kd-d-original-origins d)))) d)
          ;; L-2.15g: no C copy of the set yet; the word stands for it
          ((zerop (sb-sys:sap-int view)) (svref (kd-d-original-origins d) 0))
          (t (sb-sys:sap-int view)))))

(declaim (ftype (function (kd-c) hash32) nx-chain-hash))
(defun nx-chain-hash (c)
  "The hash of the tracon starting at the packed or pruned connector C."
  (let ((h 0))
    (declare (type hash32 h))
    (loop while c
          do (setf h (nx-mix h (logand #x3FFFFFFFFFFFFFFF (+ (* 2 (condesc-id (kd-c-desc c))) (aref (kd-c-fields c) 4)))))
             (setf c (kd-c-next c)))
    h))

(declaim (ftype (function (kd-c kd-c) boolean) nx-chains-equal-p))
(defun nx-chains-equal-p (a b)
  "connector_list_equal() on two connector chains (descriptor and multi)."
  (loop (cond ((null a) (return (null b)))
              ((null b) (return nil))
              ((not (and (eq (kd-c-desc a) (kd-c-desc b))
                         (= (aref (kd-c-fields a) 4) (aref (kd-c-fields b) 4))))
               (return nil))
              (t (setf a (kd-c-next a) b (kd-c-next b))))))

(defstruct (nx-parse (:constructor make-nx-parse (encode)))
  "The state of pack_sentence(sent, false)."
  (encode nil :type boolean :read-only t)
  (next-id (make-array 2 :element-type 'fixnum :initial-element +null-tracon-block+)
   :type (simple-array fixnum (2)))
  (sets (vector (make-hash-table :test 'eql) (make-hash-table :test 'eql)) :type simple-vector)
  (last-token :none))

(declaim (ftype (function (nx-pack nx-parse (or null kd-c) (integer 0 1)) (or null kd-c)) nx-parse-side))
(defun nx-parse-side (p q origc dir)
  "pack_connectors() for parsing: the packed copy of the chain ORIGC."
  (let ((head nil) (prev nil) (set (svref (nx-parse-sets q) dir)))
    (declare (type hash-table set))
    (loop for o = origc then (kd-c-next o) while o
          do (let ((newc nil) (key 0) (found nil))
               (declare (type hash32 key))
               (when (nx-parse-encode q)
                 (setf key (nx-chain-hash o)
                       found (dolist (c (gethash key set) nil)
                               (when (nx-chains-equal-p c o) (return c))))
                 (when found
                   (let ((fo (kd-c-fields o)) (ff (kd-c-fields found)))
                     ;; a different nearest or farthest word: not shared
                     (setf newc (and (= (aref fo 0) (aref ff 0)) (= (aref fo 1) (aref ff 1)) found)))))
               (cond (newc
                      (if prev (setf (kd-c-next prev) newc) (setf head newc))
                      (return-from nx-parse-side head))
                     (t
                      (let* ((index (length (nx-pack-connectors p)))
                             (c (make-kd-c :index index :desc (kd-c-desc o)))
                             (f (kd-c-fields c)) (fo (kd-c-fields o)))
                        (setf (aref f 0) (aref fo 0) (aref f 1) (aref fo 1) (aref f 2) 0
                              (aref f 3) (aref fo 3) (aref f 4) (aref fo 4) (aref f 5) 0
                              (aref f 6) (aref (nx-parse-next-id q) dir) (aref f 7) 0)
                        (incf (aref (nx-parse-next-id q) dir))
                        (vector-push-extend c (nx-pack-connectors p))
                        ;; only a tracon not found before goes into the set
                        (when (and (nx-parse-encode q) (null found))
                          (push c (gethash key set)))
                        (if prev (setf (kd-c-next prev) c) (setf head c))
                        (setf prev c))))))
    head))

(declaim (ftype (function (kd-block fixnum fixnum) nx-pack) native-parse-pack))
(defun native-parse-pack (pruning-block length min-len-encoding)
  "pack_sentence_for_parsing() and gword_record_in_connector(), from the
native records of PRUNING-BLOCK after pruning."
  (let* ((encode (>= length min-len-encoding))
         (p (make-nx-pack length encode)) (q (make-nx-parse encode))
         (heads (kd-block-heads pruning-block)))
    (dotimes (dir 2)
      (setf (svref (nx-pack-ncu p) dir) (make-array length :element-type 'fixnum :initial-element 0)))
    (setf (nx-pack-heads p) (make-array length :initial-element nil))
    (dotimes (w length)
      (let ((prev nil))
        (loop for d = (svref heads w) then (kd-d-next d)
              while d
              do (unless (kd-d-p d) (error "A pruned disjunct outside the native block"))
                 (let ((token (nx-origin-token d)))
                   (when (and encode (not (eql token (nx-parse-last-token q))))
                     (setf (nx-parse-last-token q) token)
                     (clrhash (svref (nx-parse-sets q) 0)) (clrhash (svref (nx-parse-sets q) 1))))
                 (let ((kd (make-kd-d :text (kd-d-text d) :cost (kd-d-cost d) :origins (kd-d-origins d)
                                      :origin-view (kd-d-origin-view d)
                                      :original-origins (kd-d-original-origins d))))
                   (vector-push-extend kd (nx-pack-disjuncts p))
                   (setf (kd-d-left kd) (nx-parse-side p q (kd-d-left d) 0)
                         (kd-d-right kd) (nx-parse-side p q (kd-d-right d) 1))
                   (if prev (setf (kd-d-next prev) kd) (setf (svref (nx-pack-heads p) w) kd))
                   (setf prev kd)))))
    ;; gword_record_in_connector(): right side, then left, disjunct by disjunct
    (loop for d across (nx-pack-disjuncts p)
          do (dolist (side (list (kd-d-right d) (kd-d-left d)))
               (loop for c = side then (kd-c-next c) while c
                     do (setf (kd-c-origins c) (kd-d-origins d) (kd-c-origin-view c) (kd-d-origin-view d)
                              (kd-c-original-origins c) (kd-d-original-origins d)))))
    (replace (nx-pack-next-id p) (nx-parse-next-id q))
    p))

(declaim (ftype (function (kd-block t) kd-block) native-parse-install))
(defun native-parse-install (b p)
  "Put the Lisp block P, packed for parsing, into B."
  (setf (kd-block-disjuncts b) (coerce (nx-pack-disjuncts p) 'simple-vector)
        (kd-block-connectors b) (coerce (nx-pack-connectors p) 'simple-vector)
        (kd-block-heads b) (nx-pack-heads p)
        (kd-block-tracons b) nil
        (kd-block-ncu b) (map 'simple-vector #'identity (nx-pack-ncu p)))
  b)

(declaim (ftype (function (nx-pack kd-block) (or null string)) native-parse-difference))
(defun native-parse-difference (p b)
  "NATIVE-PACK-DIFFERENCE, and each connector's word origins."
  (or (native-pack-difference p b)
      (loop for x across (nx-pack-connectors p) for y across (kd-block-connectors b) for i from 0
            unless (and (= (length (kd-c-origins x)) (length (kd-c-origins y)))
                        (every #'nx-same-gword-p (kd-c-origins x) (kd-c-origins y)))
              return (format nil "parsing connector ~D origins" i))))

(declaim (type list *native-parse-differences*) (type fixnum *native-parse-checks* *native-parse-builds*))
(defvar *native-parse-differences* '() "Sentences whose Lisp parsing block differs from C's.")
(defvar *native-parse-checks* 0 "How many C parsing blocks were compared.")
(defvar *native-parse-builds* 0 "How many parsing blocks Lisp packed for the parser.")

(declaim (ftype (function (kd-block t) t) native-parse-check))
(defun native-parse-check (b p)
  (incf *native-parse-checks*)
  (let ((difference (handler-case
                        (or (native-parse-difference p b)
                            ;; the counter's tables are sized from these
                            (dotimes (dir 2 nil)
                              (let ((c (%kd-next-id (kd-block-ts b) dir)) (l (aref (nx-pack-next-id p) dir)))
                                (unless (= c l) (return (list :next-id dir c l))))))
                      (error (e) (format nil "error: ~A" e)))))
    (when difference
      (push (cons (or (read-utf8 (%tok-orig (kd-block-sent b))) "?") difference) *native-parse-differences*))))


(sb-alien::define-alien-callable lg-native-parse-pack sb-alien:int
    ((s sb-sys:system-area-pointer) (ts sb-sys:system-area-pointer) (counts sb-sys:system-area-pointer))
  (setf *native-parse-pending* '())
  (handler-case
      (let ((block (gethash (%kd-id ts) *kd-blocks*)))
        (cond ((null block) 0)
              ((not (or *lisp-native-pack* *native-pack-hook*)) 0)
              (t (let* ((length (sentence-length s))
                        (p (native-parse-pack block length (so-field s 8))))
                   (cond (*lisp-native-pack*
                          (setf *native-parse-pending* (list (sb-sys:sap-int s) :install p))
                          ;; count_disjuncts_and_connectors() gives each word its count
                          (let ((heads (nx-pack-heads p)))
                            (dotimes (w length)
                              (%kd-word-disjuncts s w (loop for d = (svref heads w) then (kd-d-next d) while d count t))))
                          (setf (sb-sys:sap-ref-32 counts 0) (length (nx-pack-disjuncts p))
                                (sb-sys:sap-ref-32 counts 4) (length (nx-pack-connectors p))
                                (sb-sys:sap-ref-32 counts 8) (aref (nx-pack-next-id p) 0)
                                (sb-sys:sap-ref-32 counts 12) (aref (nx-pack-next-id p) 1))
                          (incf *native-parse-builds*)
                          1)
                         (t
                          ;; the test: C packs; its block is compared with this one
                          (setf *native-parse-pending* (list (sb-sys:sap-int s) :compare p))
                          0))))))
    (error (e)
      (setf *native-parse-pending* '())
      (ignore-errors (%dict-message (format nil "Error: linkgram: disjuncts packed for parsing in Lisp: ~A~%" e)))
      -1)))
