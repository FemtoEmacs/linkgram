;;;; L-2.14s: fast matching, linkage counting and the parse forest on the
;;;; native records.  parse/fast-match.c, parse/count.c and
;;;; parse/extract-links.c (LGPL 2.1), as src/fast-match.lisp,
;;;; src/count.lisp and src/extract-links.lisp translate them, but reading
;;;; the typed records of the block packed for parsing (kd-d, kd-c) instead
;;;; of C's copies: no C address, no table keyed by one, no call to C for a
;;;; connector's fields.  Copyright (c) 2004 Daniel Sleator, David
;;;; Temperley and John Lafferty; 2013-2015 Linas Vepstas; 2015-2022 Amir
;;;; Plivatsky. See COPYING.
;;;;
;;;; C still drives the parse and still calls back the same three entry
;;;; points (lg-fm-build, lg-count, lg-ex-build); they come here when the
;;;; sentence has a native block for parsing and C compares none of the
;;;; three with its own.  The earlier translations stay, for C storage and
;;;; for C's comparisons (tests/fast-match-test.lisp, count-test.lisp,
;;;; extract-links-test.lisp).
(in-package #:linkgram)
(declaim (optimize (safety 1) (debug 1) (speed 2)))

(defsap %fm-verifying "lg_fm_verifying" sb-alien:int)
(defsap %ex-verifying "lg_ex_verifying" sb-alien:int)

(defvar *np-matcher-builds* 0 "Matchers built on native records.")
(defvar *np-counts* 0 "Counts made on native records.")
(defvar *np-forests* 0 "Parse forests built on native records.")


;;; Records

(defstruct (np-cache (:constructor make-np-cache (disjuncts counts)))
  "A match list kept for reuse (C's match_list_cache): its disjuncts and
the count each brought."
  (disjuncts #() :type simple-vector :read-only t)
  (counts (make-array 0 :element-type 'fixnum) :type (simple-array fixnum (*)) :read-only t))

(defstruct (np-exp (:constructor make-np-exp ()))
  "C's count_expectation, for one word of a connector's range: STATUS -1
(not yet known), 0 (no count) or 1; the null count it was last known for;
the next word worth trying (255: the next one); the match list kept."
  (status -1 :type fixnum)
  (null-count 255 :type fixnum)
  (next 255 :type fixnum)
  (matches nil :type (or null np-cache)))

(defstruct (np-matcher (:constructor make-np-matcher
                           (key sent block length heads optional ucs descs origins
                            table-ucs table-lists max-tracon)))
  "The fast matcher of one sentence, on its native block for parsing.
UCS and DESCS: each connector's upper-case number and descriptor, by index;
ORIGINS: each connector's word addresses, computed when an alternative is
checked; TABLE-UCS and TABLE-LISTS: for word W and direction DIR, at
2W+DIR, the open-addressing table of buckets (the upper-case number of
each, -1 when empty) and their disjuncts, in C's order; STACK and TOP: the
match lists, each ended by NIL."
  (key 0 :type sb-ext:word :read-only t)
  (sent 0 :type sb-ext:word :read-only t)
  (block nil :type kd-block :read-only t)
  (length 0 :type fixnum :read-only t)
  (heads #() :type simple-vector :read-only t)
  (optional (make-array 0 :element-type 'fixnum) :type (simple-array fixnum (*)) :read-only t)
  (ucs (make-array 0 :element-type 'fixnum) :type (simple-array fixnum (*)) :read-only t)
  (descs #() :type simple-vector :read-only t)
  (origins #() :type simple-vector :read-only t)
  (table-ucs #() :type simple-vector :read-only t)
  (table-lists #() :type simple-vector :read-only t)
  (max-tracon 0 :type fixnum :read-only t)
  (hierarchies (make-hash-table :test 'eql) :type hash-table :read-only t)
  (stack (make-array 256 :initial-element nil) :type simple-vector)
  (top 0 :type fixnum))

(defstruct (np-count (:constructor make-np-count (ctxt matcher memo wvs short islands nulls)))
  "One count (count_context_t): the context's address, the matcher, the
memo (key -> count, shared with the context's native-count-state), and
the expectations of each connector, by direction and tracon id."
  (ctxt 0 :type sb-ext:word :read-only t)
  (matcher nil :type np-matcher :read-only t)
  (memo nil :type hash-table :read-only t)
  (wvs #() :type simple-vector :read-only t)
  (short nil :type boolean :read-only t)
  (islands nil :type boolean :read-only t)
  (nulls 0 :type fixnum :read-only t))


;;; Connector fields (kd-c-fields: 0 nearest word, 1 farthest, 4 multi, 6 tracon id)

(declaim (inline np-near np-far np-multi np-tracon np-left np-right np-key)
         (ftype (function (kd-c) fixnum) np-near np-far np-tracon)
         (ftype (function (kd-c) boolean) np-multi)
         (ftype (function (kd-d) (or null kd-c)) np-left np-right))
(defun np-near (c) (aref (kd-c-fields c) 0))
(defun np-far (c) (aref (kd-c-fields c) 1))
(defun np-multi (c) (/= 0 (aref (kd-c-fields c) 4)))
(defun np-tracon (c) (aref (kd-c-fields c) 6))
(defun np-left (d) (the (or null kd-c) (kd-d-left d)))
(defun np-right (d) (the (or null kd-c) (kd-d-right d)))

(declaim (ftype (function (fixnum fixnum (or null kd-c) (or null kd-c) fixnum) fixnum) np-key))
(defun np-key (lw rw le re nc)
  "The memo key of src/storage.lisp (storage-count-key), from the records."
  (let ((l (the (signed-byte 21) (if le (np-tracon le) lw)))
        (r (the (signed-byte 32) (if re (np-tracon re) rw))))
    (logior (ash l 40) (ash (logxor (logand r #xffffffff) #x80000000) 8) (logand nc 255))))


;;; The matcher

(defvar *np-builds-blocked* nil
  "Why the last matcher was not built on native records (tests read it).")

(declaim (ftype (function (sb-sys:system-area-pointer) t) np-eligible-p))
(defun np-eligible-p (fm)
  "True when the matcher FM can be native: Lisp searches it (C keeps no
copy), and C also counts and extracts in Lisp on native storage, without
comparing any of the three with its own."
  (cond ((not *lisp-native-parse*) (setf *np-builds-blocked* :switch) nil)
        ((zerop (%fm-native-storage fm)) (setf *np-builds-blocked* :c-matcher) nil)
        ((not (and *np-count-installed* *np-extraction-installed*)) (setf *np-builds-blocked* :c-consumer) nil)
        ((or (plusp (%fm-verifying)) (plusp (%ex-verifying))) (setf *np-builds-blocked* :verifying) nil)
        (t t)))

(declaim (ftype (function (np-matcher fixnum fixnum fixnum) fixnum) np-bucket))
(defun np-bucket (m w dir uc)
  "The slot of the table of word W, direction DIR, for the upper-case
number UC: its bucket, or the empty slot where it would go; -1 when full.
C probes linearly from UC modulo the size."
  (let* ((ucs (the (simple-array fixnum (*)) (svref (np-matcher-table-ucs m) (+ w w dir))))
         (mask (1- (length ucs))) (start (logand uc mask)) (h start))
    (declare (type fixnum mask start h))
    (loop (let ((u (aref ucs h)))
            (when (or (= u -1) (= u uc)) (return h)))
          (setf h (logand (1+ h) mask))
          (when (= h start) (return -1)))))

(declaim (ftype (function (sb-sys:system-area-pointer sb-sys:system-area-pointer sb-sys:system-area-pointer) t)
                np-build-matcher))
(defun np-build-matcher (fm s ncu)
  "alloc_fast_matcher() on the native block for parsing of S, or NIL when
it has none.  Sizes the tables as C does (3 times the upper-case connector
count, to a power of two, written back to NCU) and fills each bucket in
C's order: by nearest word, the last pushed first."
  ;; L-2.16c: a sentence with no C sentence has its block and counts itself
  (let ((block (if *ls* (ls-parse-block *ls*) (gethash (sb-sys:sap-int s) *kd-parse-blocks*))))
    (unless (and (kd-block-p block) (or *ls* (not (null-sap (kd-block-ts block)))) (not (kd-block-pruning block)))
      (setf *np-builds-blocked* :no-native-block)
      (return-from np-build-matcher nil))
    (let* ((n (sentence-length s)) (heads (kd-block-heads block))
           (connectors (kd-block-connectors block)) (nc (length connectors))
           (ucs (make-array nc :element-type 'fixnum :initial-element 0))
           (descs (make-array nc)) (max-tracon 0)
           (optional (make-array n :element-type 'fixnum :initial-element 0))
           (table-ucs (make-array (* 2 n))) (table-lists (make-array (* 2 n))))
      (declare (type fixnum n nc max-tracon) (type simple-vector heads connectors descs table-ucs table-lists))
      (unless (= (length heads) n) (error "The native block has ~D words, the sentence ~D" (length heads) n))
      (loop for c across connectors for i of-type fixnum from 0
            do (let* ((c c) (d (kd-c-desc c)))
                 (declare (type kd-c c))
                 (unless (= (kd-c-index c) i) (error "Connector ~D stands at ~D" (kd-c-index c) i))
                 (setf (svref descs i) d (aref ucs i) (condesc-uc d)
                       max-tracon (max max-tracon (np-tracon c)))))
      (dotimes (w n)
        (setf (aref optional w) (aref (sentence-optional s) w))
        (dotimes (dir 2)
          (let ((needed (* 3 (if *ls* (aref (the (simple-array fixnum (*)) (svref (ls-ncu *ls*) dir)) w)
                                    (%fm-ncu ncu dir w))))
                (size 1))
            (declare (type fixnum needed size))
            (loop while (< size needed) do (setf size (* size 2)))
            (if *ls*
                (setf (aref (the (simple-array fixnum (*)) (svref (ls-ncu *ls*) dir)) w) size)
                (%fm-set-ncu ncu dir w size))
            (setf (svref table-ucs (+ w w dir)) (make-array size :element-type 'fixnum :initial-element -1)
                  (svref table-lists (+ w w dir)) (make-array size :initial-element nil)))))
      (let ((m (make-np-matcher (sb-sys:sap-int fm) (sb-sys:sap-int s) block n heads optional ucs descs
                                (make-array nc :initial-element :unset) table-ucs table-lists max-tracon))
            (bins (make-array n :initial-element nil)))
        (dotimes (w n)
          (fill bins nil)
          (dotimes (dir 2)
            (loop for d = (svref heads w) then (kd-d-next d) while d
                  do (let ((p (if (zerop dir) (np-left d) (np-right d))))
                       (when p (push d (svref bins (np-near p)))))))
          (dotimes (dir 2)
            (let ((ucs-w (svref table-ucs (+ w w dir))) (lists (svref table-lists (+ w w dir))))
              (declare (type (simple-array fixnum (*)) ucs-w) (type simple-vector lists))
              (flet ((place (nearest)
                       (dolist (d (svref bins nearest))
                         (let* ((jet (if (zerop dir) (np-left d) (np-right d)))
                                (uc (aref ucs (kd-c-index jet))) (h (np-bucket m w dir uc)))
                           (when (minusp h) (error "Fast-matcher hash table is full"))
                           (push d (svref lists h))
                           (setf (aref ucs-w h) uc)))))
                (if (zerop dir)
                    (loop for nearest from 0 below w do (place nearest))
                    (loop for nearest from (1- n) above w do (place nearest))))
              (dotimes (h (length lists))
                (let ((l (svref lists h))) (when l (setf (svref lists h) (coerce (the list l) 'simple-vector))))))))
        (incf *np-matcher-builds*)
        m))))

(declaim (ftype (function (np-matcher (or null kd-d)) (values)) np-push))
(defun np-push (m d)
  (let ((stack (np-matcher-stack m)) (top (np-matcher-top m)))
    (when (= top (length stack))
      (let ((bigger (make-array (* 2 (length stack)) :initial-element nil)))
        (replace bigger stack)
        (setf stack bigger (np-matcher-stack m) bigger)))
    (setf (svref stack top) d (np-matcher-top m) (1+ top))
    (values)))

(declaim (ftype (function (np-matcher fixnum) (values)) np-pop))
(defun np-pop (m base)
  "Drop the match lists from BASE on (pop_match_list())."
  (let ((stack (np-matcher-stack m)))
    (unless (<= 0 base (np-matcher-top m)) (error "Invalid matcher stack position"))
    (fill stack nil :start base :end (np-matcher-top m))
    (setf (np-matcher-top m) base)
    (values)))

(declaim (ftype (function (np-matcher t) t) np-hierarchy))
(defun np-hierarchy (m word)
  "The word's position among the alternatives (wg-hier-position), once.
L-2.15g: WORD is its record (whose position the flattening kept), or the
address of C's word."
  (let ((h (np-matcher-hierarchies m)))
    (multiple-value-bind (hier found) (gethash word h)
      (if found hier
          (setf (gethash word h)
                (if (td-word-p word)
                    (coerce (or (svref (td-word-lists word) 2) #()) 'list)
                    (let ((*sent* (sb-sys:int-sap (np-matcher-sent m))))
                      (wg-hier-position (sb-sys:int-sap word)))))))))

(declaim (ftype (function (np-matcher kd-c) list) np-origins))
(defun np-origins (m c)
  "The words connector C comes from, in C's order: their records (L-2.15g:
no C copies needed), or the addresses of C's words."
  (let ((o (svref (np-matcher-origins m) (kd-c-index c))))
    (if (eq o :unset)
        (setf (svref (np-matcher-origins m) (kd-c-index c))
              (loop for w across (or (kd-c-origins c) #())
                    collect (if (typep w 'sb-sys:system-area-pointer) (sb-sys:sap-int w) w)))
        o)))

(declaim (ftype (function (np-matcher t t) boolean) np-same-alternative-p))
(defun np-same-alternative-p (m a b)
  (let ((ha (np-hierarchy m a)) (hb (np-hierarchy m b)) (i 0))
    (declare (type fixnum i))
    (loop while (and ha hb (gsame-p (car ha) (car hb)))
          do (incf i) (setf ha (cdr ha) hb (cdr hb)))
    (evenp i)))

(declaim (ftype (function (np-matcher kd-c kd-c cons) t) np-alternative-p))
(defun np-alternative-p (m a b cache)
  "Whether connectors A and B may come from words of the same alternative
(fm-alternative-p); CACHE keeps the answer for A's first word."
  (let ((aa (np-origins m a)) (bb (np-origins m b)))
    (unless (and aa bb) (error "Fast-matcher connector has no Wordgraph origin"))
    (when (or (null (np-hierarchy m (car bb))) (null (np-hierarchy m (car aa))))
      (return-from np-alternative-p t))
    (when (eql (car aa) (car cache)) (return-from np-alternative-p (cdr cache)))
    (setf (car cache) (car aa)
          (cdr cache) (loop for ga in aa
                            thereis (loop for gb in bb
                                          thereis (np-same-alternative-p m ga gb))))))

(declaim (ftype (function (np-matcher fixnum (or null kd-c) fixnum (or null kd-c) fixnum
                                      (or null np-cache) (or null np-cache))
                          fixnum)
                np-form))
(defun np-form (m w lc lw rc rw mlcl mlcr)
  "form_match_list(): push the disjuncts of word W that LC (from LW) or RC
(from RW) can reach, with their flags, as C chooses and orders them; the
list ends with NIL.  MLCL and MLCR: match lists kept for reuse.  Returns
where the list starts."
  (let ((front (np-matcher-top m)) (ml nil) (mr nil) (mr-end 0)
        (descs (np-matcher-descs m)))
    (declare (type fixnum front mr-end) (type (or null simple-vector) ml mr))
    (flet ((head (con dir)
             (declare (type kd-c con) (type fixnum dir))
             (let ((h (np-bucket m w dir (aref (np-matcher-ucs m) (kd-c-index con)))))
               (if (minusp h) nil
                   (svref (the simple-vector (svref (np-matcher-table-lists m) (+ w w dir))) h))))
           (desc (c) (svref descs (kd-c-index c))))
      (block form
        (when (null mlcl)
          (when lc (setf ml (head lc 0)))
          (when (and lc (null ml)) (return-from form)))
        (when (null mlcr)
          (when (and rc (>= w (np-far rc))) (setf mr (head rc 1)))
          (when (and (null ml) (null mlcl) (null mr)) (return-from form)))
        ;; the right candidates, up to the first that starts too far
        (if (null mlcr)
            (when mr
              (setf mr-end (length mr))
              (loop for i of-type fixnum below (length mr)
                    for d of-type kd-d = (svref mr i)
                    do (when (> (np-near (np-right d)) rw) (setf mr-end i) (return))
                       (setf (kd-d-ml d) nil)))
            (loop for d of-type kd-d across (np-cache-disjuncts mlcr) do (setf (kd-d-ml d) nil)))
        (if (null mlcl)
            (let ((last-desc nil) (last-match nil) (cache (cons nil nil))
                  (target (and lc (desc lc))))
              (when ml
                (loop for d of-type kd-d across ml
                      do (let* ((jet (np-left d)) (jd (desc jet)))
                           (when (< (np-near jet) lw) (return))
                           (when (>= lw (np-far jet))
                             (unless (eq last-desc jd)
                               (setf last-desc jd last-match (and target (cd-match-p jd target))))
                             (let ((match (and last-match (np-alternative-p m jet lc cache) t)))
                               (setf (kd-d-ml d) match)
                               (when match (setf (kd-d-mr d) nil) (np-push m d)))))))
              (when (and lc (= front (np-matcher-top m))) (return-from form)))
            (loop for d of-type kd-d across (np-cache-disjuncts mlcl)
                  do (setf (kd-d-ml d) t (kd-d-mr d) nil) (np-push m d)))
        (if (null mlcr)
            (let ((last-desc nil) (last-match nil) (cache (cons nil nil))
                  (target (and rc (desc rc))))
              (when mr
                (loop for i of-type fixnum below mr-end
                      for d of-type kd-d = (svref mr i)
                      do (let ((jet (np-right d)))
                           (when (and (<= rw (np-far jet)) (or (null lc) (kd-d-ml d)))
                             (let ((jd (desc jet)))
                               (unless (eq last-desc jd)
                                 (setf last-desc jd last-match (and target (cd-match-p jd target)))))
                             (let ((match (and last-match (np-alternative-p m jet rc cache) t)))
                               (setf (kd-d-mr d) match)
                               (when (and match (not (kd-d-ml d))) (np-push m d))))))))
            (loop for d of-type kd-d across (np-cache-disjuncts mlcr)
                  for i of-type fixnum from 0
                  do (when (or (null lc) (kd-d-ml d))
                       (setf (kd-d-mr d) t (kd-d-rci d) i)
                       (unless (kd-d-ml d) (np-push m d))))))
      (np-push m nil)
      front)))


;;; Counting

(defconstant +np-count-limit+ 2147483647)
(declaim (inline np-clamp))
(declaim (ftype (function (fixnum) fixnum) np-clamp))
(defun np-clamp (n) (min n +np-count-limit+))

(declaim (ftype (function (np-count fixnum fixnum (or null kd-c) (or null kd-c) fixnum) fixnum) np-lookup np-known))
(defun np-lookup (k lw rw le re nc)
  "The memo's count, or -1.  C compares an unsigned null count with an
eight-bit one: outside 0..255 nothing matches."
  (if (<= 0 nc 255)
      (values (the fixnum (gethash (np-key lw rw le re nc) (np-count-memo k) -1)))
      -1))
(defun np-known (k lw rw le re nc)
  (if (and le re (> (np-near le) (np-near re))) 0 (np-lookup k lw rw le re nc)))

(declaim (notinline np-store)
         (ftype (function (np-count fixnum fixnum (or null kd-c) (or null kd-c) fixnum fixnum) fixnum) np-store))
(defun np-store (k lw rw le re nc value)
  (setf (gethash (np-key lw rw le re nc) (np-count-memo k)) value))

(declaim (inline np-valid-p)
         (ftype (function ((or null kd-c) (or null kd-c) fixnum fixnum) boolean) np-valid-p))
(defun np-valid-p (le re lw rw)
  (let ((limit rw))
    (declare (type fixnum limit))
    (when re
      (when (< (np-near re) lw) (return-from np-valid-p nil))
      (setf limit (np-near re)))
    (or (null le) (<= (np-near le) limit))))

(declaim (ftype (function (np-count (or null kd-c) (or null kd-c)) simple-vector) np-wordvec))
(defun np-wordvec (k le re)
  "The expectations of the connector that bounds the range: LE, else RE."
  (let* ((con (or le re)) (dir (if le 0 1))
         (table (the simple-vector (svref (np-count-wvs k) dir))) (id (np-tracon con)))
    (or (svref table id)
        (let* ((n (1+ (abs (- (np-far con) (np-near con))))) (v (make-array n)))
          (dotimes (i n) (setf (svref v i) (make-np-exp)))
          (setf (svref table id) v)))))

(declaim (ftype (function (np-count fixnum kd-c fixnum fixnum) boolean) np-no-count-p))
(defun np-no-count-p (k dir con index nc)
  "Whether this word is known to give no count with CON (lrcnt_check_no_count)."
  (let ((v (svref (the simple-vector (svref (np-count-wvs k) dir)) (np-tracon con))))
    (and v (let ((e (svref (the simple-vector v) index)))
             (declare (type np-exp e))
             (and (zerop (np-exp-status e)) (<= nc (np-exp-null-count e)))))))

(declaim (ftype (function (np-count fixnum fixnum kd-c) (or null np-cache)) np-cached))
(defun np-cached (k dir w con)
  "The match list kept for CON at word W, if any (only without nulls)."
  (when (and (zerop (np-count-nulls k)) (not (np-count-short k)))
    (let ((v (svref (the simple-vector (svref (np-count-wvs k) dir)) (np-tracon con))))
      (when v
        (np-exp-matches (the np-exp (svref (the simple-vector v)
                                           (- w (if (zerop dir) (np-near con) (np-far con))))))))))

(declaim (ftype (function (np-matcher np-exp fixnum fixnum) (values)) np-cache-list))
(defun np-cache-list (m e base dir)
  "Keep, with E, the disjuncts of the match list at BASE that matched on
side DIR, and their counts (lrcnt_cache_match_list)."
  (let ((stack (np-matcher-stack m)) (ds '()) (cs '()) (n 0))
    (declare (type fixnum n))
    (loop for i of-type fixnum from base
          for d = (svref stack i)
          while d
          do (let ((d d))
               (declare (type kd-d d))
               (when (if (zerop dir) (kd-d-ml d) (kd-d-mr d))
                 (push d ds) (push (kd-d-lrc d) cs) (incf n))))
    (let ((dv (make-array n)) (cv (make-array n :element-type 'fixnum)))
      (loop for i of-type fixnum downfrom (1- n) to 0
            for d in ds for c of-type fixnum in cs
            do (setf (svref dv i) d (aref cv i) c))
      (setf (np-exp-matches e) (make-np-cache dv cv)))
    (values)))

(declaim (ftype (function (np-count fixnum fixnum (or null kd-c) (or null kd-c) fixnum) fixnum) np-range))

(declaim (ftype (function (np-count fixnum fixnum kd-c kd-c fixnum) fixnum) np-side))
(defun np-side (k lw rw le re nc)
  "Count consuming both connectors, then each multi reuse (C's order)."
  (let ((ln (kd-c-next le)) (rn (kd-c-next re)))
    (np-clamp
     (+ (np-range k lw rw ln rn nc)
        (if (np-multi le) (np-range k lw rw le rn nc) 0)
        (if (np-multi re) (np-range k lw rw ln re nc) 0)
        (if (and (np-multi le) (np-multi re)) (np-range k lw rw le re nc) 0)))))

(declaim (ftype (function (np-count simple-vector (or null kd-c) (or null kd-c) fixnum fixnum) (values))
                np-skip-vector))
(defun np-skip-vector (k v le re start end)
  "Link each word to the next one not known to give no count."
  (let ((offset (if le (np-near le) (np-far re))) (check start) (nulls (np-count-nulls k)))
    (declare (type fixnum offset check))
    (loop for w of-type fixnum from (1+ start) below end
          do (let ((e (svref v (- w offset))))
               (declare (type np-exp e))
               (setf (np-exp-next e) 255)
               (when (or (/= (np-exp-status e) 0) (> nulls (np-exp-null-count e)))
                 (setf (np-exp-next (the np-exp (svref v (- check offset)))) w check w))))
    (when (<= check (1- end))
      (setf (np-exp-next (the np-exp (svref v (- check offset)))) end))
    (values)))

(defun np-range (k lw rw le re nc)
  "do_count(): all linkages inside (LW, RW) with the connectors LE and RE
pending, NC null words allowed.  As count-range (src/count.lisp)."
  (unless (np-valid-p le re lw rw) (return-from np-range 0))
  (when (count-panic-p (sb-sys:int-sap (np-count-ctxt k))) (return-from np-range 0))
  (let ((known (np-lookup k lw rw le re nc)))
    (unless (= known -1) (return-from np-range known)))
  (let* ((m (np-count-matcher k)) (heads (np-matcher-heads m))
         (span (- rw lw 1)) (total 0))
    (declare (type fixnum span total))
    (when (zerop span)
      (return-from np-range (np-store k lw rw le re nc (if (and (null le) (null re) (zerop nc)) 1 0))))
    (when (and (null le) (null re))
      (let ((optional (np-matcher-optional m)))
        (let ((nopt (loop for w of-type fixnum from (1+ lw) below rw sum (aref optional w) of-type fixnum)))
          (when (or (zerop nc) (and (not (np-count-islands k)) (/= lw -1) (svref heads lw)))
            (return-from np-range (np-store k lw rw le re nc (if (<= (- span nopt) nc span) 1 0)))))
        ;; Start an island, or leave its first word unlinked.  Optional
        ;; words are tried both as absent and as real null words, as in C.
        (let ((w (1+ lw)))
          (loop for opt of-type fixnum from 0 to (aref optional w)
                for remaining of-type fixnum = (+ nc opt -1)
                do (loop for d = (svref heads w) then (kd-d-next d) while d
                         do (when (null (np-left (the kd-d d)))
                              (setf total (np-clamp (+ total (np-range k w rw (np-right d) nil remaining))))))
                   (setf total (np-clamp (+ total (np-range k w rw nil nil remaining))))))
        (return-from np-range (np-store k lw rw le re nc total))))
    (let* ((short (np-count-short k)) (nulls (np-count-nulls k))
           (start (if le (np-near le) (max (1+ lw) (np-far re))))
           (end (if (null re) (min rw (1+ (np-far le)))
                    (if (and le (> (np-near re) (np-far le))) (1+ (np-far le)) (1+ (np-near re)))))
           (v (if short #() (np-wordvec k le re)))
           (offset (if short 0 (if le (np-near le) (np-far re))))
           (changed nil) (next 0))
      (declare (type fixnum start end offset next nulls) (type simple-vector v))
      (loop for w of-type fixnum = start then next while (< w end)
            do (block word
                 (let ((entry nil) (found nil) (lopt t) (ropt t) (ln-start 0) (ln-end nc)
                       (fml-re re) (mlcl nil) (mlcr nil) (cached nil) (lindex 0))
                   (declare (type (or null np-exp) entry) (type fixnum ln-start ln-end lindex)
                            (type (or null kd-c) fml-re) (type (or null np-cache) mlcl mlcr))
                   (if short
                       (setf next (1+ w))
                       (let ((e (svref v (- w offset))))
                         (declare (type np-exp e))
                         (setf next (np-exp-next e))
                         (when (= next 255) (setf next (1+ w)))
                         ;; count_expectation: -1 unknown, 1 known, 0 none up to its null count
                         (let ((status (np-exp-status e)) (old (np-exp-null-count e)) (first 0))
                           (declare (type fixnum status old first))
                           (cond ((= status -1) (setf entry e first 0))
                                 ((= status 1) (setf entry nil first (logand 255 (1+ old))))
                                 ((<= nc old) (return-from word))
                                 (t (setf entry e first (1+ old))))
                           (if (null le)
                               (when entry
                                 (setf ropt nil)
                                 (when (<= first nc) (decf ln-end first)))
                               (progn
                                 (setf ln-start first)
                                 (when entry (setf lopt nil))
                                 (when (and re (<= (np-far re) w)
                                            (np-no-count-p k 1 re (- w (np-far re)) nc))
                                   (setf fml-re nil)))))
                         (when (and (null entry) (zerop nulls))
                           (setf cached t)
                           (when le (setf mlcl (np-cached k 0 w le)))
                           (when (and fml-re (or (null le) (<= (np-far re) w)))
                             (setf mlcr (np-cached k 1 w fml-re))))))
                   (let ((base (np-form m w le lw fml-re rw mlcl mlcr)))
                     (declare (type fixnum base))
                     (loop for i of-type fixnum from base
                           for d = (svref (np-matcher-stack m) i)
                           while d
                           do (let* ((d d) (lm (kd-d-ml d)) (rm (kd-d-mr d))
                                     (left -1) (right -1))
                                (declare (type kd-d d) (type fixnum left right))
                                (setf (kd-d-ml d) nil (kd-d-mr d) nil)
                                (when cached
                                  (when (and lm mlcl)
                                    (setf left (aref (np-cache-counts mlcl) lindex)) (incf lindex))
                                  (when (and rm mlcr)
                                    (setf right (aref (np-cache-counts mlcr) (kd-d-rci d)))))
                                (loop for ln of-type fixnum from ln-start to ln-end
                                      for rn of-type fixnum = (- nc ln)
                                      do (block partition
                                           (unless cached (setf left -1 right -1))
                                           (let ((bnr -1) (bnl (if le 0 -1)))
                                             (declare (type fixnum bnr bnl))
                                             ;; The vendored C build does not enable USE_PSEUDOCOUNT.
                                             (if lm
                                                 (setf bnr (np-known k w rw (np-right d) re rn))
                                                 (progn
                                                   (unless rm (return-from partition))
                                                   (when (null le) (setf bnl (np-known k lw w le (np-left d) ln)))))
                                             (when (and lm (or (not lopt) rm (/= bnr 0)))
                                               (when (= left -1) (setf left (np-side k lw w le (np-left d) ln)))
                                               (when (plusp left)
                                                 (setf found t (kd-d-ml d) t)
                                                 (setf total (np-clamp
                                                              (+ total (* left (if (= bnr -1)
                                                                                   (np-range k w rw (np-right d) re rn)
                                                                                   bnr)))))))
                                             (when (and rm (or (not ropt) (plusp left) (/= bnl 0)))
                                               (when (= right -1) (setf right (np-side k w rw (np-right d) re rn)))
                                               (when (plusp right)
                                                 (if (null le)
                                                     (progn
                                                       (setf found t (kd-d-mr d) t)
                                                       (setf total (np-clamp
                                                                    (+ total (* right (if (= bnl -1)
                                                                                          (np-range k lw w le (np-left d) ln)
                                                                                          bnl))))))
                                                     (setf total (np-clamp (+ total (* left right))))))))))
                                (when (and entry (zerop nulls) (or (kd-d-ml d) (kd-d-mr d)))
                                  (setf (kd-d-lrc d) (if (null le) right left)))))
                     (when entry
                       ;; lrcnt_cache_update()
                       (let ((old-status (np-exp-status entry)) (old-nc (np-exp-null-count entry)))
                         (unless found
                           (setf (np-exp-null-count entry)
                                 (logand 255 (if (svref (np-matcher-stack m) base) nc 255))))
                         (setf (np-exp-status entry) (if found 1 0))
                         (when (or (/= old-status (np-exp-status entry)) (/= old-nc (np-exp-null-count entry)))
                           (setf changed t)))
                       (when (and found (zerop nulls))
                         (np-cache-list m entry base (if le 0 1))))
                     (np-pop m base)))))
      (when changed (np-skip-vector k v le re start end)))
    (np-store k lw rw le re nc total)))

(declaim (ftype (function (sb-sys:system-area-pointer) t) np-matcher-for-count))
(defun np-matcher-for-count (c)
  "The native matcher this count context uses, if any."
  (gethash (sb-sys:sap-int (%storage-count-matcher c)) *np-matchers*))

(declaim (ftype (function (sb-sys:system-area-pointer t) fixnum) np-count-linkages ls-count-linkages))
(defun np-count-linkages (c m)
  (declare (type np-matcher m))
  "do_parse()'s count, on the native records; the memo belongs to C's
context (count-storage-state), as with count-linkages."
  (when *ls* (return-from np-count-linkages (ls-count-linkages c m)))
  (unless (and (= 1 (%ct-get c 4)) (= 0 (%ct-get c 5)))
    (error "The native count needs Lisp's memo, unmirrored"))
  (let* ((state (count-storage-state c)) (nulls (%ct-get c 2))
         (size (1+ (np-matcher-max-tracon m)))
         (k (make-np-count (sb-sys:sap-int c) m (native-count-state-memo state)
                           (vector (make-array size :initial-element nil) (make-array size :initial-element nil))
                           (plusp (%ct-get c 0)) (plusp (%ct-get c 1)) nulls)))
    (setf (native-count-state-native state) k)
    (prog1 (let ((*count-panic* (count-panic-for c (%ct-sentence c)))) (np-range k -1 (np-matcher-length m) nil nil (1+ nulls)))
      (incf *count-runs*) (incf *np-counts*))))


;;; The parse forest (mk_parse_set)

(declaim (ftype (function (ex-state fixnum fixnum (or null kd-c) (or null kd-c) fixnum) (or null ex-set)) np-ex-lookup)
         (ftype (function (ex-state fixnum fixnum (or null kd-c) (or null kd-c) fixnum) ex-set) np-ex-store))
(defun np-ex-lookup (state lw rw le re nc)
  (when (<= 0 nc 255) (values (gethash (np-key lw rw le re nc) (ex-state-forest state)))))
(defun np-ex-store (state lw rw le re nc)
  (let ((s (make-ex-set :le le :re re :first nil :count 0 :lw (logand lw 255) :rw (logand rw 255)
                        :nc (logand nc 255) :entry-next (ex-state-head state))))
    (setf (gethash (np-key lw rw le re nc) (ex-state-forest state)) s (ex-state-head state) s)))

(declaim (ftype (function (ex-set (or null ex-set) (or null kd-c) (or null ex-set) (or null kd-c) (or null kd-d)) (values))
                np-ex-record))
(defun np-ex-record (s left lc right rc d)
  (setf (ex-set-first s)
        (make-ex-choice :next (ex-set-first s) :left left :right right :md d
                        :lid (if lc (np-tracon lc) -1) :rid (if rc (np-tracon rc) -1)))
  (incf (the fixnum (ex-set-choices s)))
  (values))

(sb-ext:defglobal +np-no-counts+ (make-array 4 :element-type 'fixnum :initial-element 0)
  "The counts of a side not fetched (none); never written.")
(declaim (type (simple-array fixnum (4)) +np-no-counts+))

(declaim (ftype (function (np-count fixnum fixnum (or null kd-c) (or null kd-c) fixnum) fixnum) np-ex-count))
(defun np-ex-count (k lw rw le re nc) (max 0 (np-known k lw rw le re nc)))

(declaim (ftype (function (np-count fixnum fixnum kd-c kd-c fixnum) (values (simple-array fixnum (4)) boolean))
                np-ex-fetch))
(defun np-ex-fetch (k lw rw le re nc)
  (let ((counts (make-array 4 :element-type 'fixnum :initial-element 0))
        (ln (kd-c-next le)) (rn (kd-c-next re)))
    (setf (aref counts 0) (np-ex-count k lw rw ln rn nc))
    (when (np-multi le) (setf (aref counts 1) (np-ex-count k lw rw le rn nc)))
    (when (np-multi re) (setf (aref counts 2) (np-ex-count k lw rw ln re nc)))
    (when (and (np-multi le) (np-multi re)) (setf (aref counts 3) (np-ex-count k lw rw le re nc)))
    (values counts (some #'plusp counts))))

(declaim (ftype (function (np-count ex-state sb-ext:word fixnum fixnum fixnum (or null kd-c) (or null kd-c) fixnum)
                          (or null ex-set))
                np-ex-make-set))

(declaim (ftype (function (ex-state fixnum fixnum fixnum) ex-set) np-ex-dummy))
(defun np-ex-dummy (state lw rw nc)
  (or (np-ex-lookup state lw rw nil nil nc)
      (let ((s (np-ex-store state lw rw nil nil nc))) (setf (ex-set-count s) 1) s)))

(declaim (ftype (function (np-count ex-state sb-ext:word (simple-array fixnum (4)) fixnum fixnum kd-c kd-c fixnum)
                          (values simple-vector boolean))
                np-ex-side))
(defun np-ex-side (k state p counts lw rw le re nc)
  (let ((sets (make-array 4 :initial-element nil)) (ln (kd-c-next le)) (rn (kd-c-next re)))
    (setf (svref sets 0) (np-ex-make-set k state p (aref counts 0) lw rw ln rn nc))
    (when (np-multi le) (setf (svref sets 1) (np-ex-make-set k state p (aref counts 1) lw rw le rn nc)))
    (when (np-multi re) (setf (svref sets 2) (np-ex-make-set k state p (aref counts 2) lw rw ln re nc)))
    (when (and (np-multi le) (np-multi re)) (setf (svref sets 3) (np-ex-make-set k state p (aref counts 3) lw rw le re nc)))
    (values sets (and (some #'identity sets) t))))

(defun np-ex-make-set (k state p count lw rw le re nc)
  "mk_parse_set(): the shared parse choices of one interval, in C's
traversal order (ex-make-set, src/extract-links.lisp)."
  (when (ex-failed-p (sb-sys:int-sap p)) (throw 'ex-build-abort -1))
  (unless (np-valid-p le re lw rw) (return-from np-ex-make-set nil))
  (when (minusp count) (setf count (np-ex-count k lw rw le re nc)))
  (when (zerop count) (return-from np-ex-make-set nil))
  (let ((old (np-ex-lookup state lw rw le re nc)))
    (when old (return-from np-ex-make-set old)))
  (let ((s (np-ex-store state lw rw le re nc)) (m (np-count-matcher k)))
    (setf (ex-set-count s) count)
    (when (= (1+ lw) rw) (return-from np-ex-make-set s))
    (when (and (null le) (null re))
      (when (or (and (not (np-count-islands k)) (/= lw -1) (svref (np-matcher-heads m) lw))
                (zerop nc))
        (return-from np-ex-make-set s))
      (let ((w (1+ lw)))
        (loop for opt of-type fixnum from 0 to (aref (np-matcher-optional m) w)
              do (incf nc opt)
                 (loop for d = (svref (np-matcher-heads m) w) then (kd-d-next d) while d
                       do (let ((d d))
                            (declare (type kd-d d))
                            (when (null (np-left d))
                              (let ((right (np-ex-make-set k state p -1 w rw (np-right d) nil (1- nc))))
                                (when right
                                  (np-ex-record s (np-ex-dummy state lw w (1- nc)) nil right (np-right d) d))))))
                 (let ((right (np-ex-make-set k state p -1 w rw nil nil (1- nc))))
                   (when right
                     (np-ex-record s (np-ex-dummy state lw w (1- nc)) nil right nil nil)))))
      (return-from np-ex-make-set s))
    (let ((start (if le (np-near le) (max (1+ lw) (np-far re))))
          (end (if (null re) (min rw (1+ (np-far le)))
                   (if (and le (> (np-near re) (np-far le))) (1+ (np-far le)) (1+ (np-near re)))))
          (short (np-count-short k)))
      (declare (type fixnum start end))
      (loop for w of-type fixnum from start below end
            do (block word
                 (let ((fml-re re) (mlcl nil) (mlcr nil))
                   (declare (type (or null kd-c) fml-re) (type (or null np-cache) mlcl mlcr))
                   (if (null le)
                       (when (and (not short) (np-no-count-p k 1 re (- w (np-far re)) nc)) (return-from word))
                       (progn
                         (when (and (not short) (np-no-count-p k 0 le (- w (np-near le)) nc)) (return-from word))
                         (when (and re (<= (np-far re) w) (not short)
                                    (np-no-count-p k 1 re (- w (np-far re)) nc))
                           (setf fml-re nil))))
                   (when le (setf mlcl (np-cached k 0 w le)))
                   (when (and fml-re (or (null le) (<= (np-far re) w)))
                     (setf mlcr (np-cached k 1 w fml-re)))
                   (let ((base (np-form m w le lw fml-re rw mlcl mlcr)))
                     (declare (type fixnum base))
                     (when (ex-failed-p (sb-sys:int-sap p)) (throw 'ex-build-abort -1))
                     (loop for i of-type fixnum from base
                           for d = (svref (np-matcher-stack m) i)
                           while d
                           do (let ((d d))
                                (declare (type kd-d d))
                                (loop for ln of-type fixnum from 0 to nc
                                      for rn of-type fixnum = (- nc ln)
                                      do (block partition
                                           ;; Re-read flags for every partition: recursive
                                           ;; matching changes them, and C also reads them here.
                                           (let ((lm (kd-d-ml d)) (rm (kd-d-mr d))
                                                 (lc +np-no-counts+) (rc +np-no-counts+) (bnr 0) (bnl 0)
                                                 (ls nil) (ls-exists nil))
                                             (declare (type fixnum bnr bnl))
                                             (when lm (multiple-value-setq (lc lm) (np-ex-fetch k lw w le (np-left d) ln)))
                                             (when (and rm (or lm (null le)))
                                               (multiple-value-setq (rc rm) (np-ex-fetch k w rw (np-right d) re rn)))
                                             (if lm
                                                 (setf bnr (np-ex-count k w rw (np-right d) re rn))
                                                 (progn
                                                   (unless rm (return-from partition))
                                                   (when (null le) (setf bnl (np-ex-count k lw w le (np-left d) ln)))))
                                             (when (and lm (or rm (plusp bnr)))
                                               (multiple-value-setq (ls ls-exists) (np-ex-side k state p lc lw w le (np-left d) ln))
                                               (when ls-exists
                                                 (let ((right (np-ex-make-set k state p bnr w rw (np-right d) re rn)))
                                                   (when right
                                                     (dotimes (j 4)
                                                       (let ((l (svref ls j)))
                                                         (when l (np-ex-record s l (np-left d) right nil d))))))))
                                             (when (and rm (or ls-exists (plusp bnl)))
                                               (multiple-value-bind (rs rs-exists) (np-ex-side k state p rc w rw (np-right d) re rn)
                                                 (when rs-exists
                                                   (if (null le)
                                                       (let ((left (np-ex-make-set k state p bnl lw w le (np-left d) ln)))
                                                         (when left
                                                           (dotimes (j 4)
                                                             (let ((r (svref rs j)))
                                                               (when r (np-ex-record s left (np-left d) r (np-right d) d))))))
                                                       (dotimes (j 4)
                                                         (let ((l (svref ls j)))
                                                           (when l
                                                             (dotimes (q 4)
                                                               (let ((r (svref rs q)))
                                                                 (when r (np-ex-record s l (np-left d) r (np-right d) d))))))))))))))))
                     (np-pop m base))))))
    s))

(declaim (ftype (function (sb-sys:system-area-pointer sb-sys:system-area-pointer t fixnum) fixnum)
                np-build-extraction))
(defun np-build-extraction (p m k nc)
  (declare (type np-count k))
  "build_parse_set() on the native records: the forest from the root
interval; 1 when it overflows, else 0; -1 when C failed meanwhile."
  (unless (= (sb-sys:sap-int m) (np-matcher-key (np-count-matcher k)))
    (error "The forest's matcher is not the count's"))
  (let ((state (ex-state-for p)))
    (unless (ex-state-native state) (error "The native parse needs a Lisp forest"))
    (setf (ex-state-native-records state) t)
    (catch 'ex-build-abort
      (setf (ex-state-root state)
            (np-ex-make-set k state (sb-sys:sap-int p) -1 -1 (np-matcher-length (np-count-matcher k)) nil nil (1+ nc)))
      (incf *np-forests*)
      (if (ex-overflow-p p) 1 0))))

(declaim (ftype (function (sb-sys:system-area-pointer) t) np-count-for-extraction))
(defun np-count-for-extraction (c)
  "The native count made with the context C, if any."
  (let ((state (gethash (sb-sys:sap-int c) *count-storage*)))
    (and state (native-count-state-native state))))
