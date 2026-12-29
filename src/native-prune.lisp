;;;; L-2.14v: the pruning stages of src/pruning.lisp (mandatory links,
;;;; their crossings, post-processing rules), translated from parse/prune.c
;;;; (LGPL 2.1), on the native records of the block packed for pruning: the
;;;; disjuncts (kd-d) and connectors (kd-c) themselves, not C's copies, which
;;;; that block no longer has unless a C reader asks.  Copyright (c) 2004
;;;; Daniel Sleator, David Temperley and John Lafferty; 2009-2014 Linas
;;;; Vepstas; 2016-2019 Amir Plivatsky.  See COPYING.
(in-package #:linkgram)
(declaim (optimize (safety 1) (debug 1) (speed 2)))

(defsap %nr-desc-string "lg_lk_desc_string" sb-sys:system-area-pointer (d :sap))

;;; A jet's connector is a native record, or mark-mandatory-crossings' C
;;; dummy (mandatory_bad_connector), which only says BAD_WORD; for a
;;; sentence with no C sentence (L-2.16b), a record that only says it.

(declaim (type (or null kd-c) *nr-bad-connector*))
(defvar *nr-bad-connector* nil
  "The record standing for mandatory_bad_connector, for the sentences with
no C sentence: one for all of them, as C's is.")
(declaim (ftype (function () kd-c) nr-bad-connector))
(defun nr-bad-connector ()
  (or *nr-bad-connector*
      (let ((c (make-kd-c)))
        (setf (aref (kd-c-fields c) 0) (bad-word) *nr-bad-connector* c))))

(declaim (ftype (function () t) nr-knowledge))
(defun nr-knowledge ()
  "The post-processing rules (src/pp-rules.lisp) of the sentence with no C
sentence being pruned."
  (or (gethash (sf-knowledge (ls-facts *ls*)) (symbol-value '*pp-rules*))
      (error "No Lisp post-processing rules for a sentence with no C sentence")))

(declaim (ftype (function (sb-sys:system-area-pointer fixnum) t) nr-rule-use))
(defun nr-rule-use (sent i)
  "A use of the contains-one rule I: counted as pp_rule_use_add() counts it."
  (if *ls*
      (when (sf-rule-uses-native (ls-facts *ls*))
        (funcall 'pd-rule-use (sb-sys:int-sap (sf-knowledge (ls-facts *ls*))) 0 i 2 1))
      (%ap-rule-use sent i)))

(declaim (inline nr-get nr-next)
         (ftype (function (t fixnum) fixnum) nr-get)
         (ftype (function (t) t) nr-next))
(defun nr-get (c k)
  (if (kd-c-p c) (aref (kd-c-fields c) k) (%kd-raw-%dp-cget c k)))
(defun nr-next (c)
  (if (kd-c-p c) (kd-c-next c)
      (let ((next (%kd-raw-%dp-cnext c))) (if (null-sap next) nil (kd-row next)))))

(declaim (ftype (function (t fixnum fixnum) t) nr-set))
(defun nr-set (c k v)
  (if (kd-c-p c)
      (setf (aref (kd-c-fields c) k) (if (= 2 k) v (logand 255 v)))
      (%kd-raw-%dp-cset c k v)))

(declaim (ftype (function (kd-d fixnum) t) nr-jet))
(defun nr-jet (d dir) (if (zerop dir) (kd-d-left d) (kd-d-right d)))

(defmacro nr-disjuncts ((d heads w) &body body)
  `(loop for ,d = (svref ,heads ,w) then (kd-d-next ,d)
         while ,d do (let ((,d ,d)) (declare (type kd-d ,d)) ,@body)))

(declaim (ftype (function (t) t) nr-deepest))
(defun nr-deepest (c)
  (loop for next = (nr-next c) while next do (setf c next) finally (return c)))

(declaim (ftype (function (sb-sys:system-area-pointer sb-sys:system-area-pointer kd-block) boolean)
                nr-build-mandatory-links))
(defun nr-build-mandatory-links (sent ml b)
  "build_mlink_table() (build-mandatory-links) on the records."
  (let* ((n (sentence-length sent)) (heads (kd-block-heads b))
         (table (make-array (list n 4 2) :element-type '(unsigned-byte 8)))
         (nojet (make-array (list n 2) :initial-element nil)) (exists nil))
    (dotimes (w n)
      (dotimes (field 4)
        (setf (aref table w field 0) (if (= field 3) 255 0)
              (aref table w field 1) (if (= field 3) 0 255)))
      (when (zerop (slot-optional sent w))
        (nr-disjuncts (d heads w)
          (let ((left (kd-d-left d)) (right (kd-d-right d)))
            (if (null left)
                (setf (aref nojet w 0) t (aref table w 3 0) 0)
                (let ((field (if (null right) 2 0)))
                  (setf (aref table w field 0) (max (aref table w field 0) (nr-get left 0))
                        (aref table w 3 0) (min (aref table w 3 0) (nr-get left 1)))))
            (if (null right)
                (setf (aref nojet w 1) t (aref table w 3 1) 255)
                (let ((field (if (null left) 2 0)))
                  (setf (aref table w field 1) (min (aref table w field 1) (nr-get right 0))
                        (aref table w 3 1) (max (aref table w 3 1) (nr-get right 1)))))))
        (when (or (not (aref nojet w 0)) (not (aref nojet w 1))) (setf exists t))))
    (when exists
      (dotimes (w n)
        (when (zerop (slot-optional sent w))
          (setf (aref table w 0 0) (max (aref table w 0 0) (aref table w 2 0))
                (aref table w 0 1) (min (aref table w 0 1) (aref table w 2 1)))
          (dotimes (dir 2)
            (setf (aref table w 1 dir) (aref table w 0 dir))
            (when (aref nojet w dir) (setf (aref table w 0 dir) w))))))
    ;; Publish even an empty table: optional words retain C's initial values.
    (dotimes (w n) (dotimes (field 4) (dotimes (dir 2)
      (%ap-mset ml w field dir (aref table w field dir)))))
    exists))

(declaim (ftype (function (sb-sys:system-area-pointer sb-sys:system-area-pointer kd-block) fixnum)
                nr-mark-mandatory-crossings))
(defun nr-mark-mandatory-crossings (sent ml b)
  "cross_mlink_prune() (mark-mandatory-crossings) on the records."
  (let ((deleted 0) (bad (bad-word)) (dummy (if *ls* (nr-bad-connector) (%ap-bad-connector)))
        (n (sentence-length sent))
        (heads (kd-block-heads b)))
    (declare (type fixnum deleted bad n))
    (dotimes (w n)
      (when (and (zerop (slot-optional sent w)) (svref heads w))
        (let ((nw0 (%ap-mget ml w 0 0)) (nw1 (%ap-mget ml w 0 1))
              (fw0 (%ap-mget ml w 3 0)) (fw1 (%ap-mget ml w 3 1)))
          (declare (type fixnum nw0 nw1 fw0 fw1))
          (when (and (> w 0) (/= nw1 w))
            (nr-disjuncts (d heads nw1)
              (let ((shallow (kd-d-left d)))
                (cond
                  ((null shallow)
                   (when (or (= nw1 fw1) (> (nr-get (kd-d-right d) 0) fw1))
                     (setf (kd-d-left d) dummy) (incf deleted)))
                  ((= (nr-get shallow 0) bad) (incf deleted))
                  (t (let ((c (nr-deepest shallow)))
                       (cond ((< (nr-get c 0) w) (nr-set shallow 0 bad) (incf deleted))
                             ((zerop (nr-get c 4)) (nr-set c 1 (max w (nr-get c 1)))))))))))
          (when (and (< w (1- n)) (/= nw0 w))
            (nr-disjuncts (d heads nw0)
              (let ((shallow (kd-d-right d)))
                (cond
                  ((null shallow)
                   (when (or (= nw0 fw0) (< (nr-get (kd-d-left d) 0) fw0))
                     (setf (kd-d-right d) dummy) (incf deleted)))
                  ((= (nr-get shallow 0) bad) (incf deleted))
                  (t (let ((c (nr-deepest shallow)))
                       (cond ((> (nr-get c 0) w) (nr-set shallow 0 bad) (incf deleted))
                             ((zerop (nr-get c 4)) (nr-set c 1 (min w (nr-get c 1)))))))))))
          (loop for rw from (1+ w) below nw1 do
            (nr-disjuncts (d heads rw)
              (let ((c (kd-d-left d)))
                (when c
                  (cond ((= (nr-get c 0) bad) (incf deleted))
                        ((< (nr-get c 0) w) (nr-set c 0 bad) (incf deleted))
                        (t (nr-set c 1 (max w (nr-get c 1)))
                           (let ((right (kd-d-right d)))
                             (when right (nr-set right 1 (min fw1 (nr-get right 1)))))))))))
          (loop for lw from (1+ nw0) below w do
            (nr-disjuncts (d heads lw)
              (let ((c (kd-d-right d)))
                (when c
                  (cond ((= (nr-get c 0) bad) (incf deleted))
                        ((> (nr-get c 0) w) (nr-set c 0 bad) (incf deleted))
                        (t (nr-set c 1 (min w (nr-get c 1)))
                           (let ((left (kd-d-left d)))
                             (when left (nr-set left 1 (max fw0 (nr-get left 1))))))))))))))
    deleted))


;;; Post-processing rules (pp_prune)

(declaim (ftype (function (hash-table kd-c) simple-string) nr-name))
(defun nr-name (names c)
  "connector_string(): the connector's name, from its descriptor."
  (declare (ignore names))
  (condesc-string (kd-c-desc c)))

(declaim (ftype (function (pp-context hash-table t fixnum) t) nr-pp-insert))
(defun nr-pp-insert (table names c dir)
  (unless (kd-c-p c) (error "A connector outside the native block in pruning"))
  (let* ((desc (kd-c-desc c)) (id (condesc-id desc)) (name (nr-name names c))
         (h (pp-hash name)) (entry (gethash id (pp-context-by-desc table))))
    (if entry
        (setf (aref (pp-context-buckets table) h)
              (cons entry (remove entry (aref (pp-context-buckets table) h) :test #'eq)))
        (progn
          (setf entry (make-pp-entry :ptr c :name name
                       :desc desc))
          (setf (gethash id (pp-context-by-desc table)) entry)
          (push entry (aref (pp-context-buckets table) h))))
    (if (zerop dir) (setf (pp-entry-left entry) t) (setf (pp-entry-right entry) t))
    (setf (pp-entry-last-criterion entry) nil)))

(declaim (ftype (function (kd-block hash-table) pp-context) nr-pp-build-table))
(defun nr-pp-build-table (b names)
  (let ((table (make-pp-context)) (heads (kd-block-heads b)))
    (if (kd-block-tracons b)
        (dotimes (dir 2)
          (loop for c across (aref (kd-block-tracons b) dir)
                do (unless (zerop (nr-get c 2)) (nr-pp-insert table names c dir))))
        (dotimes (w (length heads))
          (nr-disjuncts (d heads w)
            (dotimes (dir 2)
              ;; the oracle's direction convention in the unpacked path
              (loop for c = (nr-jet d (- 1 dir)) then (nr-next c) while c
                    do (nr-pp-insert table names c dir))))))
    table))

(declaim (ftype (function (pp-context t) boolean) nr-pp-mark-bad))
(defun nr-pp-mark-bad (table c)
  (let ((bad (bad-word)))
    (cond ((= (nr-get c 0) bad) t)
          (t (let ((entry (gethash (condesc-id (kd-c-desc c)) (pp-context-by-desc table))))
               (unless entry (error "Connector absent from pruning multiset"))
               (when (= (nr-get (pp-entry-ptr entry) 0) bad) (nr-set c 0 bad) t))))))

(declaim (ftype (function (sb-sys:system-area-pointer sb-sys:system-area-pointer kd-block) fixnum)
                nr-prune-postprocessing-rules))
(defun nr-prune-postprocessing-rules (sent opts b)
  "pp_prune() (prune-postprocessing-rules) on the records: a connector
that a rule's selector names, where none of the rule's criteria could be
met, is marked BAD_WORD, and with it every connector of its descriptor."
  (when (if *ls* (not (sf-pp-enabled (ls-facts *ls*))) (zerop (%ap-pp-enabled sent opts)))
    (return-from nr-prune-postprocessing-rules 0))
  (let* ((names (make-hash-table :test 'eql))
         (table (nr-pp-build-table b names)) (deleted 0) (bad (bad-word))
         (native (if *ls* (nr-knowledge) (pr-for-sentence sent))) (heads (kd-block-heads b)))
    (declare (type fixnum deleted bad))
    (dotimes (i (if *ls* (length (aref (pr-knowledge-rules native) 0)) (%ap-rule-count sent)))
      (let* ((rule (when native (aref (aref (pr-knowledge-rules native) 0) i)))
             (selector (if rule (pd-rule-selector rule) (%ap-selector sent i)))
             (criteria (if rule (pd-rule-linkset rule) (%ap-criteria sent i))) (rule-ok t)
             (entries (aref (pp-context-buckets table) (pp-hash selector))))
        (dolist (entry entries)
          (let ((c (pp-entry-ptr entry)))
            (when (and (/= (nr-get c 0) bad) (pp-match-p selector (pp-entry-name entry))
                       (or (if rule (not (find #\* selector)) (zerop (%ap-wild sent i)))
                           (not (pp-selector-mismatch-p entries selector entry))))
              (when (and rule-ok (pp-rule-satisfied-p table criteria)) (return))
              (setf rule-ok nil) (nr-set c 0 bad) (nr-rule-use sent i))))))
    (if (kd-block-tracons b)
        (dotimes (dir 2)
          (loop for c across (aref (kd-block-tracons b) dir)
                do (unless (zerop (nr-get c 2))
                     (when (nr-pp-mark-bad table c) (incf deleted)))))
        (dotimes (w (length heads))
          (nr-disjuncts (d heads w)
            (dotimes (dir 2)
              (loop for c = (nr-jet d (- 1 dir)) then (nr-next c) while c do
                (when (nr-pp-mark-bad table c) (incf deleted) (return)))))))
    deleted))
