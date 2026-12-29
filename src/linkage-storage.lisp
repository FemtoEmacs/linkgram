;;;; L-2.14l: native linkage records, costs and ranking ownership. LGPL 2.1.
(in-package #:linkgram)
(declaim (optimize (safety 1) (debug 1) (speed 2)))
(defsap %lk-callbacks "lg_lk_callbacks" sb-alien:void (f :sap) (r :sap))
(defsap %lk-id "lg_lk_id" sb-alien:unsigned-long-long (l :sap))
(defsap %lk-string "lg_lk_string" sb-sys:system-area-pointer (l :sap) (s utf8))
(defsap %lk-capacity "lg_lk_capacity" sb-alien:unsigned-int (l :sap))
(defsap %lk-set-views-pending "lg_lk_set_views_pending" sb-alien:void (l :sap) (v sb-alien:int))
(defsap %lk-views-pending "lg_lk_views_pending" sb-alien:int (l :sap))
(defsap %lk-views-now "lg_lk_views_now" sb-alien:int (l :sap))
(defsap %lk-active "lg_lk_active" sb-alien:void (l :sap) (nw sb-alien:unsigned-int) (nl sb-alien:unsigned-int))
(defsap %lk-word "lg_lk_word" sb-sys:system-area-pointer (l :sap) (i sb-alien:unsigned-int))
(defsap %lk-message "lg_lk_message" sb-sys:system-area-pointer (l :sap))
(defsap %lk-path-count "lg_lk_path_count" sb-alien:unsigned-int (l :sap) (d sb-alien:int))
(defsap %lk-path-word "lg_lk_path_word" sb-sys:system-area-pointer (l :sap) (d sb-alien:int) (i sb-alien:unsigned-int))
(defsap %lk-reset "lg_lk_reset_view" sb-alien:void (l :sap) (nw sb-alien:unsigned-int) (nl sb-alien:unsigned-int) (words sb-alien:int) (np sb-alien:unsigned-int) (nd sb-alien:unsigned-int))
(defsap %lk-fill-word "lg_lk_fill_word" sb-alien:void (l :sap) (i sb-alien:unsigned-int) (d :sap) (text utf8))
(defsap %lk-fill-link "lg_lk_fill_link" sb-alien:void (l :sap) (i sb-alien:unsigned-int) (lw sb-alien:int) (rw sb-alien:int) (lc :sap) (rc :sap) (name utf8) (present sb-alien:int))
(defsap %lk-fill-path "lg_lk_fill_path" sb-alien:void (l :sap) (d sb-alien:int) (i sb-alien:unsigned-int) (w :sap))
(defsap %lk-fill-info "lg_lk_fill_info" sb-alien:void (l :sap) (index sb-alien:int) (violations sb-alien:int) (unused sb-alien:int) (length sb-alien:int) (cost sb-alien:single-float) (dupe sb-alien:int) (long sb-alien:int) (message utf8) (present sb-alien:int))
(defsap %lk-order "lg_lk_order" sb-sys:system-area-pointer (s :sap))
(defsap %lk-order-index "lg_lk_order_index" sb-alien:unsigned-int (a :sap) (i sb-alien:unsigned-int))
(defsap %lk-order-free "lg_lk_order_free" sb-alien:void (a :sap))
(defsap %lk-indices "lg_lk_indices" sb-sys:system-area-pointer (n sb-alien:unsigned-int))
(defsap %lk-index-set "lg_lk_index_set" sb-alien:void (a :sap) (i sb-alien:unsigned-int) (v sb-alien:unsigned-int))
(defsap %lk-reorder "lg_lk_reorder" sb-alien:void (s :sap) (a :sap) (n sb-alien:unsigned-int))
(defsap %lk-keep "lg_lk_keep" sb-alien:void (s :sap) (indices :sap) (total sb-alien:unsigned-int) (kept sb-alien:unsigned-int))
(defstruct lk-link left right lc rc name)
(defstruct lk-record id sentence view links chosen words paths fields cost message gwords)
(defstruct lk-sentence (count 0) order)
(defvar *linkage-records* (make-hash-table :test 'eql))
(defvar *linkage-sentences* (make-hash-table :test 'eql))
(defvar *linkage-storage-errors* nil)
(defsap %lk-id-offset "lg_lk_id_offset" sb-alien:unsigned-int)
(declaim (type fixnum *lk-id-offset*))
(defvar *lk-id-offset* -1 "Where a C linkage holds its record's id (L-2.15e).")
(declaim (ftype (function (sb-sys:system-area-pointer) (unsigned-byte 64)) lk-id))
(defun lk-id (l)
  "The id of the linkage L's record (0 for none), read from L's memory:
not a call into C (lg_lk_id() was the most called C function)."
  (when (minusp *lk-id-offset*) (setf *lk-id-offset* (%lk-id-offset)))
  (sb-sys:sap-ref-64 l *lk-id-offset*))
(defun lk-for (l)
  (unless (null-sap l)
    (let ((id (lk-id l)))
      (unless (zerop id) (or (gethash id *linkage-records*) (error "Missing native linkage owner ~D" id))))))
(defun lk-sentence-for (s) (gethash (sb-sys:sap-int s) *linkage-sentences*))
(defun lk-text (p) (unless (null-sap p) (c-string p)))
(defun lk-native-ref (p) (unless (null-sap p) (kd-row p)))
;; L-2.15a: for post-processing (src/post-process.lisp)
(declaim (ftype (function (sb-sys:system-area-pointer fixnum) t) pd-chosen)
         (ftype (function (sb-sys:system-area-pointer fixnum fixnum) t) pd-connector))
(defun pd-chosen (l w)
  "Word W's chosen disjunct of the linkage L: its record, or C's; NIL for none."
  (let* ((r (lk-for l))
         (d (if r (aref (lk-record-chosen r) w) (%lk-raw-%pd-disjunct l w))))
    (if (and (typep d 'sb-sys:system-area-pointer) (null-sap d)) nil d)))
(defun pd-connector (l i dir)
  "The left (DIR 0) or right connector of link I of the linkage L: its
record, or C's; NIL for none."
  (let* ((r (lk-for l))
         (c (if r
                (let ((link (aref (lk-record-links r) i))) (if (zerop dir) (lk-link-lc link) (lk-link-rc link)))
                (%lk-raw-%pd-link-con l i dir))))
    (if (and (typep c 'sb-sys:system-area-pointer) (null-sap c)) nil c)))
(defun pd-link-text (l i)
  "Link I's label in the linkage L, a Lisp string (NIL for none): its
record's, else C's (L-2.15e: no C copy of the label is asked for)."
  (let ((r (lk-for l)))
    (if r (lk-link-name (aref (lk-record-links r) i)) (pd-string (%lk-raw-%pd-link-name l i)))))
(defsap %lk-info-read "lg_lk_info_read" sb-sys:system-area-pointer (l :sap) (v :sap) (cost :sap))
(defun lk-capture-info (r l)
  "The linkage L's fields, cost and message, into its record R (L-2.15h: in
one call)."
  (unless *lisp-parse-queries*
    (return-from lk-capture-info
      (setf (lk-record-fields r) (coerce (loop for i below 8 collect (%lk-raw-%pd-lget l i)) 'vector)
            (lk-record-cost r) (%lk-raw-%pd-cost l) (lk-record-message r) (lk-text (%lk-message l)))))
  (sb-alien:with-alien ((v (array (sb-alien:signed 64) 8)) (cost sb-alien:single-float))
    (let ((message (%lk-info-read l (sb-alien:alien-sap v) (sb-alien:alien-sap (sb-alien:addr cost))))
          (fields (make-array 8)))
      (dotimes (i 8) (setf (svref fields i) (sb-alien:deref v i)))
      (setf (lk-record-fields r) fields (lk-record-cost r) cost (lk-record-message r) (lk-text message)))))
(defun lk-capture (r l)
  (lk-capture-info r l)
  (let ((nw (aref (lk-record-fields r) 0)) (nl (%lk-capacity l)))
    (setf (lk-record-chosen r) (map 'vector (lambda (i) (lk-native-ref (%lk-raw-%pd-disjunct l i)))
                                   (coerce (loop for i below nw collect i) 'vector))
          (lk-record-words r) (when (and (plusp nw) (not (null-sap (%lk-word l 0))))
                               (coerce (loop for i below nw collect (lk-text (%lk-word l i))) 'vector))
          (lk-record-links r) (coerce (loop for i below nl collect
            (make-lk-link :left (%lk-raw-%pd-link-end l i 0) :right (%lk-raw-%pd-link-end l i 1)
              :lc (lk-native-ref (%lk-raw-%pd-link-con l i 0)) :rc (lk-native-ref (%lk-raw-%pd-link-con l i 1))
              :name (lk-text (%lk-raw-%pd-link-name l i)))) 'vector)
          (lk-record-paths r) (coerce (loop for dir below 2 collect
            (coerce (loop for i below (%lk-path-count l dir) for p = (%lk-path-word l dir i)
                          collect (or (gethash (kd-key p) (car (lk-record-gwords r))) p)) 'vector)) 'vector))) r)
(defun lk-publish-info (r l)
  (let ((f (lk-record-fields r)))
    (%lk-fill-info l (aref f 5) (aref f 2) (aref f 3) (aref f 4) (lk-record-cost r)
                  (aref f 6) (aref f 7) (or (lk-record-message r) "") (if (lk-record-message r) 1 0))))
(declaim (ftype (function (lk-record sb-sys:system-area-pointer &optional t) (eql 1)) lk-publish))
(defun lk-publish (r l &optional lazy)
  "Give the C linkage L the contents of its record R.  LAZY (L-2.15e): only
its sizes and scores; the links, words and paths when C reads them
(lg_lk_views() asks for them again, not lazily)."
  (let* ((chosen (lk-record-chosen r)) (links (lk-record-links r)) (words (lk-record-words r)) (paths (lk-record-paths r)))
    (%lk-reset l (length chosen) (length links) (if words 1 0) (length (aref paths 0)) (length (aref paths 1)))
    (when lazy
      (%lk-set-views-pending l 1)
      (%lk-active l (aref (lk-record-fields r) 0) (aref (lk-record-fields r) 1))
      (lk-publish-info r l)
      (return-from lk-publish 1))
    (%lk-set-views-pending l 0)
    ;; L-2.15g: the paths refer to C's copies of the words
    (td-word-views (lk-record-sentence r))
    ;; L-2.15a: NULL for a record without its C copy yet (the block for
    ;; parsing): lg_kd_parse_views() makes them and publishes again
    (flet ((view (x) (if (or (and (kd-d-p x) (null (kd-d-view x))) (and (kd-c-p x) (null (kd-c-view x))))
                         +null+ (kd-view x))))
      (loop for d across chosen for i from 0 do (%lk-fill-word l i (view d) (if words (aref words i) "")))
      (loop for link across links for i from 0 do
        (%lk-fill-link l i (lk-link-left link) (lk-link-right link) (view (lk-link-lc link)) (view (lk-link-rc link)) (or (lk-link-name link) "") (if (lk-link-name link) 1 0))))
    (dotimes (dir 2) (loop for word across (aref paths dir) for i from 0 do
      (%lk-fill-path l dir i (if (typep word 'sb-sys:system-area-pointer) word
                                (or (gethash word (cdr (lk-record-gwords r))) (error "Missing linkage word view"))))))
    (%lk-active l (aref (lk-record-fields r) 0) (aref (lk-record-fields r) 1))
    (lk-publish-info r l)) 1)
(defun lk-release (id)
  (let ((r (gethash id *linkage-records*)))
    (when r
      (let* ((key (kd-key (lk-record-sentence r))) (s (gethash key *linkage-sentences*)))
        (when s
          (when (lk-sentence-order s) (loop for x across (lk-sentence-order s) for i from 0 when (eq x r) do (setf (aref (lk-sentence-order s) i) nil)))
          (when (zerop (decf (lk-sentence-count s))) (remhash key *linkage-sentences*))))
      (remhash id *linkage-records*))))
(defun lk-action (l id op)
  (let ((r (gethash id *linkage-records*)))
    (when (= op 0)
      (unless r
        (let* ((s (%pd-sentence l)) (key (kd-key s))
               (owner (or (gethash key *linkage-sentences*) (setf (gethash key *linkage-sentences*) (make-lk-sentence)))))
          (setf r (make-lk-record :id id :sentence s :gwords (kd-word-maps s)) (gethash id *linkage-records*) r)
          (incf (lk-sentence-count owner))))
      (lk-capture r l) (setf (lk-record-view r) l) (return-from lk-action (lk-publish r l)))
    (unless r (error "Missing native linkage owner"))
    (setf (lk-record-view r) l)
    (ecase op
      (1 (lk-publish r l))
      (5 (lk-publish r l *lisp-linkage-contents*))
      (3 (lk-capture-info r l) 1)
      (4 (let ((s (lk-record-sentence r)))
           (setf (lk-sentence-order (lk-sentence-for s))
                 (coerce (loop for i below (%pd-sget s 0) for view = (%pd-linkage s i)
                               for row = (lk-for view) do (setf (lk-record-view row) view) collect row) 'vector))) 1))))
(defun lk-access (name l &optional a b)
  (let* ((r (unless (eq name '%pd-dcost) (lk-for l))))
    (flet ((yes (x) (values x t)))
      (case name
        (%pd-dcost
         (let ((d (kd-row l))) (when (kd-d-p d) (yes (kd-d-cost d)))))
        (%pd-lget
         (when r (yes (aref (lk-record-fields r) a))))
        (%pd-lset
         (when r
           (setf (aref (lk-record-fields r) a)
                 (case a
                   ((2 3 4) (- (mod (+ b 32768) 65536) 32768))
                   (6 (if (zerop b) 0 1))
                   (t b)))
           (%lk-raw-%pd-lset l a b) (yes nil)))
        (%pd-cost (when r (yes (lk-record-cost r))))
        (%pd-cost-set
         (when r
           (setf (lk-record-cost r) a)
           (%lk-raw-%pd-cost-set l a) (yes nil)))
        (%pd-disjunct
         (when r (kd-parse-views (lk-record-sentence r)) (yes (kd-view (aref (lk-record-chosen r) a)))))
        (%pd-link-end
         (when r
           (let ((link (aref (lk-record-links r) a)))
             (yes (if (zerop b) (lk-link-left link) (lk-link-right link))))))
        (%pd-link-con
         (when r
           (kd-parse-views (lk-record-sentence r))
           (let ((link (aref (lk-record-links r) a)))
             (yes (kd-view (if (zerop b) (lk-link-lc link) (lk-link-rc link)))))))
        (%pd-link-name
         (when r (let ((text (lk-link-name (aref (lk-record-links r) a)))) (yes (if text (%lk-string l text) +null+)))))
        (t (values nil nil))))))
(defun lk-violation (l p timeout)
  (unless (pd-state-native (pd-state-for p))
    (%pd-foreign-violation l p timeout) (lk-capture-info (lk-for l) l)
    (return-from lk-violation 0))
  (let* ((r (lk-for l)) (state (pd-state-for p)))
    (incf (aref (lk-record-fields r) 2))
    (unless (lk-record-message r)
      (setf (lk-record-message r) (if (plusp timeout) "Timeout during postprocessing"
                                    (if (pd-state-native state) (pd-state-violation state) nil))))
    (lk-publish-info r l)) 0)
(defun lk-deduplicate (s opts order)
  (let ((mode (%pd-dedup-mode)) (valid (%pd-sget s 1)))
    (when (or (= mode 0) (and (minusp mode) (zerop (%pd-sget s 5))
                             (<= (%pd-sget s 3) (%pd-limit opts))) (< valid 2))
      (return-from lk-deduplicate order))
    (let ((kept nil) (indices nil) (duplicates 0) (n (length order)))
      (loop for r across order for i from 0 do
        (if (and (> i 0) (< i valid) (plusp (aref (lk-record-fields r) 6)))
            (progn (%pd-free-linkage s i) (incf duplicates))
            (progn (push r kept) (push i indices))))
      (when (>= duplicates valid) (error "All valid linkages marked as duplicates"))
      (let* ((result (coerce (nreverse kept) 'vector)) (a (%lk-indices (length result))))
        (unwind-protect
             (progn
               (loop for old in (nreverse indices) for i from 0 do (%lk-index-set a i old))
               (%lk-keep s a n (length result))
               (dotimes (field 3) (%pd-sset s field (- (%pd-sget s field) duplicates))))
          (%lk-order-free a)) result))))
(defun lk-sort (s opts)
  (when (or (zerop (%pd-sget s 3)) (and (not (zerop (%pd-sget s 6))) (plusp (%pd-sget s 7)))) (return-from lk-sort 0))
  (let* ((owner (lk-sentence-for s)) (n (%pd-sget s 0))
         (order (coerce (loop for i below n collect (or (lk-for (%pd-linkage s i)) (error "Missing ranked linkage"))) 'vector))
         (a +null+) (indices (%lk-indices n)))
    (setf (lk-sentence-order owner) order)
    (unwind-protect
        (progn
          (loop for r across order for i from 0 for l = (%pd-linkage s i) do
            (setf (aref (lk-record-fields r) 6) 0 (lk-record-view r) l) (lk-publish-info r l))
          (setf a (%lk-order s))
          (when (plusp (%pd-failed s)) (return-from lk-sort -1))
          (let ((sorted (map 'vector (lambda (i) (aref order (%lk-order-index a i))) (coerce (loop for i below n collect i) 'vector))))
            (dotimes (i n) (%lk-index-set indices i (%lk-order-index a i)))
            (%lk-reorder s indices n) (setf (lk-sentence-order owner) sorted)
            (dotimes (i n) (setf (lk-record-view (aref sorted i)) (%pd-linkage s i))))
          (setf (lk-sentence-order owner) (lk-deduplicate s opts (lk-sentence-order owner)))
          (loop for r across (lk-sentence-order owner) for i from 0 do (setf (lk-record-view r) (%pd-linkage s i))) 0)
      (unless (null-sap a) (%lk-order-free a)) (%lk-order-free indices))))
(sb-alien:define-alien-callable lk-callback sb-alien:int ((l sb-sys:system-area-pointer) (id sb-alien:unsigned-long-long) (op sb-alien:int))
  (handler-case (lk-action l id op)
    (error (e) (push (princ-to-string e) *linkage-storage-errors*) (%dict-message (format nil "Native linkage storage: ~A~%" e)) -1)))
(sb-alien:define-alien-callable lk-release-callback sb-alien:void ((id sb-alien:unsigned-long-long)) (lk-release id))
(defun install-linkage-storage ()
  (%lk-callbacks (sb-alien:alien-sap (sb-alien:alien-callable-function 'lk-callback))
                 (sb-alien:alien-sap (sb-alien:alien-callable-function 'lk-release-callback))))
