;;;; Copyright (c) 2004 Daniel Sleator, David Temperley and John Lafferty.
;;;; Copyright (c) 2009, 2012-2014 Linas Vepstas; 2014 Amir Plivatsky.
;;;; Translation under LGPL 2.1; see COPYING and the original C notices.
;;;; L-2.15d: a sentence's expressions in Lisp.
;;;;
;;;; Each token of a sentence gets the expressions of its dictionary
;;;; entries (an X node each: the token, its word, its expression), which
;;;; are then pruned (expression pruning) and multiplied out into the
;;;; token's disjuncts.  Before, Lisp did each of these steps on C's
;;;; expressions: the lookup copied the dictionary's records into C nodes,
;;;; the tokenizer's import read them back into Lisp records, its view made
;;;; C nodes of them again, and pruning and the disjunct builder read and
;;;; rewrote those C nodes field by field (about four fifths of the C calls
;;;; of a parse, tools/c-coverage.sh).  Now the expressions are Lisp
;;;; records (ND-EXPRESSION) from the lookup on:
;;;;
;;;;   - the lookup copies the dictionary's records (SE-COPY, as copy_Exp()
;;;;     does, a dialect tag's cost added) and keeps them by X node until
;;;;     the tokenizer's import takes them (*SE-PENDING*);
;;;;   - the import gives them to the sentence's records (td-x), and C gets
;;;;     no X nodes nor expressions (sent->lisp_x_pending);
;;;;   - expression pruning (SE-PRUNE-EXPRESSIONS) and the disjunct builder
;;;;     (src/native-disjuncts.lisp) work on the records;
;;;;   - a C reader of the X nodes (C's pruning, C's disjunct builder, the
;;;;     tests' dumps) calls lg_nt_x_views() first, and Lisp gives C copies
;;;;     of them as they are then (TD-PUBLISH-X).
;;;;
;;;; *LISP-SENTENCE-EXPRESSIONS* NIL keeps C's nodes throughout, the oracle.
(in-package #:linkgram)
(declaim (optimize (safety 1) (debug 1) (speed 2)))

(defsap %se-will-import "lg_nt_will_import" sb-alien:int (s :sap))
(defsap %se-dialect-cost "lg_md_cost_value" sb-alien:single-float (o :sap) (i sb-alien:unsigned-int))
(defsap %se-x-pending "lg_nt_x_pending" sb-alien:int (s :sap))
(defsap %se-x-views-now "lg_nt_x_views_now" sb-alien:int (s :sap))
(defsap %se-x-callback "lg_nt_x_callback" sb-alien:void (f :sap))

(defvar *se-lookups* 0 "Sentences whose expressions the lookup made in Lisp.")
(defvar *se-prunes* 0 "Sentences pruned on the Lisp records.")

(declaim (ftype (function (t) boolean) se-record-p))
(defun se-record-p (x)
  "Whether X is a Lisp expression record (for src/lookup-exprs.lisp, loaded
before the record's definition)."
  (nd-expression-p x))

(declaim (ftype (function (sb-sys:system-area-pointer) boolean) se-mode-p))
(defun se-mode-p (s)
  "Whether the lookup of sentence S makes Lisp expressions: the switch is
on, and the tokenizer's records will be imported (valid UTF-8, Lisp's
metadata)."
  (and *lisp-sentence-expressions* *lisp-storage*
       (if *ls*
           (sf-will-import (ls-facts *ls*))
           (and (plusp (%se-will-import s)) (read-utf8 (%tok-orig s))))
       t))

;;; The lookup

(declaim (ftype (function (sb-sys:system-area-pointer) nd-expression) se-import-expression))
(defun se-import-expression (e)
  "C's expression E (a copy made by C's lookup) as Lisp records (L-2.15f:
for X nodes made as records)."
  (nd-import-expression (make-nd-dictionary :condescs (sentence-condescs *sent*)) e))

(declaim (ftype (function (nd-expression sb-sys:system-area-pointer) nd-expression) se-copy))
(defun se-copy (e opts)
  "copy_Exp() of the dictionary's expression E, as Lisp records: each node,
a dialect tag's cost added to its node's cost (with OPTS), the operands in
order."
  (if (= 3 (nd-expression-type e))
      (make-nd-expression :type 3 :position (nd-expression-position e) :tag (nd-expression-tag e)
                          :id (nd-expression-id e) :far (nd-expression-far e)
                          :cost (nd-expression-cost e) :descriptor (nd-expression-descriptor e))
      (let ((cost (nd-expression-cost e)) (first nil) (last nil))
        (declare (type single-float cost))
        (when (and (not (null-sap opts)) (= 1 (nd-expression-tag e)))
          (setf cost (+ cost (if *ls*
                                 (aref (sf-dialect-costs (ls-facts *ls*)) (nd-expression-id e))
                                 (%se-dialect-cost opts (nd-expression-id e))))))
        (loop for child = (nd-expression-first e) then (nd-expression-next child) while child do
          (let ((new (se-copy child opts)))
            (if last (setf (nd-expression-next last) new) (setf first new))
            (setf last new)))
        (make-nd-expression :type (nd-expression-type e) :position (nd-expression-position e)
                            :tag (nd-expression-tag e) :id (nd-expression-id e) :far (nd-expression-far e)
                            :cost cost :first first))))

(declaim (ftype (function (string boolean sb-sys:system-area-pointer function) boolean) se-map-entries))
(defun se-map-entries (text wild opts fn)
  "WI-MAP-ENTRIES, the copies Lisp records: FN gets the word (a string for
the records, else C's) and the copy of each entry of TEXT; NIL when C's
lookup is used."
  (let ((pair (sentence-word-index)))
    (when pair
      (let* ((index (cdr pair))
             (nodes (wi-lookup index (wi-octets text) (if wild 2 0)))
             ;; every copy first: a failure gives no entry at all, as in
             ;; WI-MAP-ENTRIES
             (copies (handler-case
                         (mapcar (lambda (n) (se-copy (nd-entry-expression (svref (word-index-entries index) n)) opts))
                                 nodes)
                       (error (e)
                         (push (princ-to-string e) *dictionary-storage-errors*)
                         (%nd-fail (%lx-dict *sent*))
                         (return-from se-map-entries t)))))
        (loop for n in nodes for copy in copies do
          ;; L-2.17a: the word itself for a record; C's string for a C node
          (funcall fn (if *tg* (nd-entry-word (svref (word-index-entries index) n))
                          (wi-name (if *ls* *dictionary* (%lx-dict *sent*)) index n))
                   copy))
        t))))

(declaim (ftype (function (sb-sys:system-area-pointer) hash-table) se-table))
(defun se-table (s)
  (or (gethash (sb-sys:sap-int s) *se-pending*)
      (setf (gethash (sb-sys:sap-int s) *se-pending*) (make-hash-table :test 'eql))))

(declaim (ftype (function (sb-sys:system-area-pointer) t) se-x-expression))
(defun se-x-expression (x)
  "The expression of the X node X: its Lisp record while the lookup has
it, else C's node."
  (let ((table (gethash (sb-sys:sap-int *sent*) *se-pending*)))
    (or (and table (gethash (sb-sys:sap-int x) table)) (%lx-xexp x))))

(declaim (ftype (function (sb-sys:system-area-pointer t) (values)) se-set-x-expression))
(defun se-set-x-expression (x e)
  (if (nd-expression-p e)
      (setf (gethash (sb-sys:sap-int x) (se-table *sent*)) e)
      (%lx-set-xexp x e))
  (values))

(declaim (ftype (function (nd-expression fixnum condesc) boolean) se-has-empty-connector))
(defun se-has-empty-connector (e depth zzz)
  "is_exp_like_empty_word() on a record: a ZZZ- connector, at most DEPTH
operator levels down."
  (cond ((= 3 (nd-expression-type e))
         (and (= (nd-expression-id e) (char-code #\-)) (eq (nd-expression-descriptor e) zzz)))
        ((zerop depth) nil)
        (t (loop for child = (nd-expression-first e) then (nd-expression-next child) while child
                 thereis (se-has-empty-connector child (1- depth) zzz)))))

(declaim (ftype (function (condesc-table string) condesc) se-descriptor-named))
(defun se-descriptor-named (table name)
  "The descriptor of the connector NAME (condesc_add() of an existing one)."
  (or (find name (condesc-table-descs table) :key #'condesc-string :test #'string=)
      (error "No connector descriptor ~A" name)))

(declaim (ftype (function (nd-expression condesc) nd-expression) se-with-empty))
(defun se-with-empty (e zzz)
  "add_empty_word()'s new expression: (() or ZZZ+) & E, the new nodes as
C's pool makes them."
  (flet ((node (type first)
           (make-nd-expression :type type :position 0 :tag 0 :id 0 :far 0 :cost 0.0f0 :first first)))
   (let* ((connector (make-nd-expression :type 3 :position 0 :id (char-code #\+) :tag 0 :far 0
                                         :descriptor zzz :cost 0.0f0))
          (zero (node +and-type+ nil))
          (optional (node +or-type+ zero))
          (and (node +and-type+ optional)))
    (setf (nd-expression-next zero) connector
          (nd-expression-next optional) e)
    and)))

;;; Expression pruning (exprune.c), on the records of the sentence's slots

(declaim (ftype (function (ep-context fixnum nd-expression fixnum) (or null nd-expression)) se-purge))
(defun se-purge (context w e direction)
  "purge_Exp(): remove the connectors of DIRECTION that nothing can reach;
an AND left without one of its operands goes, an OR without operands goes,
an operator with one operand left becomes it (its cost added)."
  (let ((type (nd-expression-type e)))
    (cond
      ((= type 3)
       (when (and (= direction (nd-expression-id e))
                  (not (ep-matches-table-p context (if (= direction (char-code #\-)) w (- w))
                                           (nd-expression-descriptor e))))
         (incf (ep-context-deleted context))
         (incf (ep-context-total-deleted context))
         (return-from se-purge nil)))
      (t
       (let ((previous nil) (child (nd-expression-first e)))
         (loop while child do
           (let* ((next (nd-expression-next child)) (kept (se-purge context w child direction)))
             (cond (kept (setf previous child))
                   ((= type +and-type+) (return-from se-purge nil))
                   ((null previous) (setf (nd-expression-first e) next))
                   (t (setf (nd-expression-next previous) next)))
             (setf child next))))
       (let ((child (nd-expression-first e)))
         (when (and (= type +or-type+) (null child)) (return-from se-purge nil))
         (when (and child (null (nd-expression-next child)))
           ;; the node becomes its only operand, with both costs
           (setf (nd-expression-cost child) (+ (nd-expression-cost child) (nd-expression-cost e))
                 (nd-expression-next child) (nd-expression-next e))
           (setf (nd-expression-type e) (nd-expression-type child)
                 (nd-expression-position e) (nd-expression-position child)
                 (nd-expression-tag e) (nd-expression-tag child)
                 (nd-expression-id e) (nd-expression-id child)
                 (nd-expression-far e) (nd-expression-far child)
                 (nd-expression-cost e) (nd-expression-cost child)
                 (nd-expression-first e) (nd-expression-first child)
                 (nd-expression-next e) (nd-expression-next child)
                 (nd-expression-descriptor e) (nd-expression-descriptor child))))))
    e))

(declaim (ftype (function (ep-context nd-expression fixnum) (values)) se-insert-tree))
(defun se-insert-tree (context e direction)
  "insert_connectors(): the connectors of DIRECTION, with how far they reach."
  (if (= 3 (nd-expression-type e))
      (when (= direction (nd-expression-id e))
        (ep-insert context (if (= direction (char-code #\-)) (- (nd-expression-far e)) (nd-expression-far e))
                   (nd-expression-descriptor e)))
      (loop for child = (nd-expression-first e) then (nd-expression-next child) while child
            do (se-insert-tree context child direction)))
  (values))

(declaim (ftype (function (nd-expression fixnum fixnum fixnum boolean) (values)) se-initialize-bounds))
(defun se-initialize-bounds (e w n short all-short)
  "set_connector_farthest_word(): how far each connector may reach."
  (if (= 3 (nd-expression-type e))
      (let* ((limit (condesc-length-limit (nd-expression-descriptor e)))
             (limit (if (or (zerop limit) (and all-short (> limit short))) short limit)))
        (setf (nd-expression-far e) (if (= (nd-expression-id e) (char-code #\-))
                                        (max 0 (- w limit)) (min (1- n) (+ w limit)))))
      (loop for child = (nd-expression-first e) then (nd-expression-next child) while child
            do (se-initialize-bounds child w n short all-short)))
  (values))

(declaim (ftype (function (ep-context simple-vector fixnum) (values)) se-pass))
(defun se-pass (context slots direction)
  (incf (ep-context-passes context))
  (let* ((n (length slots)) (leftward (= direction (char-code #\-))))
    (dotimes (index n)
      (let* ((w (if leftward index (- n index 1))) (slot (svref slots w)) (previous nil))
        (loop for x = (td-slot-expressions slot) then next while x
              for next = (td-x-next x) do
          (let ((e (and (td-x-expression x) (se-purge context w (td-x-expression x) direction))))
            (setf (td-x-expression x) e)
            (cond (e (setf previous x))
                  ((null previous) (setf (td-slot-expressions slot) next))
                  (t (setf (td-x-next previous) next)))))
        ;; insert after pruning every alternative of the word, as C
        (loop for x = (td-slot-expressions slot) then (td-x-next x) while x
              do (se-insert-tree context (td-x-expression x) (char-code (if leftward #\+ #\-)))))))
  (values))

(declaim (ftype (function (sb-sys:system-area-pointer sb-sys:system-area-pointer td-sentence) t) se-prune-expressions))
(defun se-prune-expressions (sent opts state)
  "expression_prune() on the sentence's records: bounds first, then passes
to the left and to the right until one deletes nothing (at least two)."
  (let* ((context (make-ep-context :condescs (sentence-condescs sent)))
         (slots (coerce (td-sentence-slots state) 'simple-vector)) (n (length slots))
         ;; L-2.16b: a sentence with no C sentence has the options' values
         (short (if *ls* (sf-short-length (ls-facts *ls*)) (%ep-short opts)))
         (all-short (if *ls* (sf-all-short (ls-facts *ls*)) (not (zerop (%ep-all-short opts))))))
    (dotimes (w n)
      (loop for x = (td-slot-expressions (svref slots w)) then (td-x-next x) while x
            do (se-initialize-bounds (td-x-expression x) w n short all-short)))
    (loop
      (se-pass context slots (char-code #\-))
      (when (zerop (ep-context-deleted context)) (return))
      (clrhash (ep-context-table context))
      (setf (ep-context-deleted context) 0)
      (se-pass context slots (char-code #\+))
      (when (zerop (ep-context-deleted context)) (return))
      (clrhash (ep-context-table context))
      (setf (ep-context-deleted context) 0))
    (unless *ls* (%ep-stats (ep-context-passes context) (ep-context-total-deleted context)))
    (incf *expression-prunes*)
    (incf *se-prunes*)
    t))

(declaim (ftype (function (sb-sys:system-area-pointer) (or null td-sentence)) se-records))
(defun se-records (s)
  "The sentence S's token records, when its X nodes and expressions are
Lisp's only (C has no copies of them yet)."
  ;; L-2.16b: a sentence with no C sentence has no C copies at all
  (and (or *ls* (plusp (%se-x-pending s))) (gethash (td-id s) *token-sentences*)))

(declaim (ftype (function (sb-sys:system-area-pointer) (values)) se-x-views))
(defun se-x-views (s)
  "Have C's copies of the X nodes and expressions made, before C reads them."
  (when (zerop (%se-x-views-now s)) (error "No C copies of the sentence's expressions"))
  (values))

(sb-alien:define-alien-callable lg-se-x-publish sb-alien:int ((s sb-sys:system-area-pointer))
  (handler-case (td-publish-x s (or (gethash (td-id s) *token-sentences*) (error "Missing native tokenizer result")))
    (error (e) (td-error "expression view" e) -1)))

(declaim (ftype (function () (values)) install-sentence-expressions))
(defun install-sentence-expressions ()
  (%se-x-callback (sb-alien:alien-sap (sb-alien:alien-callable-function 'lg-se-x-publish)))
  (values))
