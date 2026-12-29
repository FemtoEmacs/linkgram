;;;; L-2.14t: linkages made from the native records.  For each linkage of
;;;; a forest built on the native records (src/native-parse.lisp), Lisp does
;;;; what process_linkages() (parse/parse.c) has C do: extract the links
;;;; (extract_links(), src/extract-links.lisp), name them
;;;; (compute_link_names(), linkage/analyze-linkage.c), find the linkage's
;;;; path through the word graph (sane_linkage_morphism(), linkage/sane.c)
;;;; and drop the optional words left out (remove_empty_words(),
;;;; linkage/linkage.c), on the native disjunct, connector and word records;
;;;; then it makes the linkage's record (src/linkage-storage.lisp) and gives
;;;; C its view.  LGPL 2.1; copyright (c) 2004 Daniel Sleator, David
;;;; Temperley and John Lafferty; 2013, 2014 Linas Vepstas; 2014 Amir
;;;; Plivatsky.  See COPYING.
(in-package #:linkgram)
(declaim (optimize (safety 1) (debug 1) (speed 2)))

(defsap %lk-set-process "lg_lk_set_process" sb-alien:void (f :sap))
(defsap %lk-new-id "lg_lk_new_id" sb-alien:unsigned-long-long (l :sap))
(defsap %lk-sent-info "lg_lk_sent_info" sb-alien:long (s :sap) (o :sap) (f sb-alien:int))
(defsap %lk-desc-string "lg_lk_desc_string" sb-sys:system-area-pointer (d :sap))
(defsap %lk-desc-letters "lg_lk_desc_letters" sb-alien:unsigned-long-long (d :sap))
(defsap %lk-desc-uc "lg_lk_desc_uc" sb-alien:int (d :sap) (f sb-alien:int))

(defvar *nl-linkages* 0 "Linkages made from the native records.")
(defvar *nl-rejected* 0 "Linkages the morphology check rejected.")
(defvar *nl-errors* nil)

(defstruct (nl-draft (:constructor make-nl-draft (chosen links)))
  "A linkage being extracted: the disjunct chosen for each word (NIL: a null
word), and C's link array (LINKS, 2N cells) with the number in use.  The
cells past COUNT keep what earlier attempts at this linkage left there, as
in C, whose duplicate comparator can read them."
  (chosen #() :type simple-vector :read-only t)
  (links #() :type simple-vector :read-only t)
  (count 0 :type fixnum))

(declaim (ftype (function (ex-state sb-sys:system-area-pointer fixnum) simple-vector) nl-link-buffer))
(defun nl-link-buffer (state l n)
  "C's link array of the linkage L: zeroed when partial_init_linkage()
makes it, kept when a rejected attempt is retried in it."
  (let ((table (or (ex-state-buffers state) (setf (ex-state-buffers state) (make-hash-table :test 'eql)))))
    (or (gethash (sb-sys:sap-int l) table)
        (setf (gethash (sb-sys:sap-int l) table)
              (let ((v (make-array (* 2 n))))
                (dotimes (i (length v) v) (setf (svref v i) (make-lk-link :left 0 :right 0))))))))

(declaim (ftype (function (t t t t) t) nl-issue-choice))
(defun nl-issue-choice (state draft pc set)
  "issue_links_for_choice(): the choice PC of the parse set SET adds its
chosen disjunct and up to two links (ex-issue-choice, into DRAFT)."
  (declare (type nl-draft draft))
  (let ((md (ex-choice-md pc)) (chosen (nl-draft-chosen draft)))
    (dotimes (dir 2)
      (let ((lc (if (zerop dir) (ex-set-le set) (ex-tracon md (ex-choice-rid pc) 1))))
        (unless (ex-zero-p lc)
          (let* ((side (ex-set-for state (if (zerop dir) (ex-choice-left pc) (ex-choice-right pc))))
                 (w (if (zerop dir) (ex-set-rw side) (ex-set-lw side))))
            (declare (type fixnum w))
            (unless (< -1 w (length chosen)) (error "Chosen word is outside linkage"))
            (setf (svref chosen w) md)
            (let ((rc (if (zerop dir) (ex-tracon md (ex-choice-lid pc) 0) (ex-set-re set))))
              (unless (ex-zero-p rc)
                (let ((links (nl-draft-links draft)) (i (nl-draft-count draft)))
                  (when (>= i (length links)) (error "Linkage array is full"))
                  ;; issue_link() sets the ends; the name stays until named
                  (let ((cell (svref links i)))
                    (setf (lk-link-left cell) (ex-set-lw side) (lk-link-right cell) (ex-set-rw side)
                          (lk-link-lc cell) lc (lk-link-rc cell) rc)))
                (incf (nl-draft-count draft))))))))))


;;; Link names (intersect_strings)

(declaim (ftype (function (ex-state kd-c kd-c) simple-string) nl-link-name))
(defun nl-link-name (state lc rc)
  "The name of a link: what its two connectors have in common, the
head/dependent mark ignored; '*' for a letter only one of them has."
  (declare (ignore state))
  ;; the descriptors are the dictionary's records (src/condesc.lisp)
  (let* ((d1 (kd-c-desc lc)) (d2 (kd-c-desc rc))
         (l1 (ash (condesc-letters d1) -1)) (l2 (ash (condesc-letters d2) -1))
         (label (logior l1 l2)))
    (declare (type (unsigned-byte 63) l1 l2 label))
    (cond ((= label l1) (subseq (condesc-string d1) (condesc-uc-start d1)))
          ((= label l2) (subseq (condesc-string d2) (condesc-uc-start d2)))
          (t (with-output-to-string (out)
               (write-string (condesc-string d1) out :start (condesc-uc-start d1)
                             :end (+ (condesc-uc-start d1) (condesc-uc-length d1)))
               (loop (let ((code (logand label 127)))
                       (write-char (if (zerop code) #\* (code-char code)) out))
                     (setf label (ash label -7))
                     (when (zerop label) (return))))))))


;;; remap_linkages()

(declaim (ftype (function (simple-vector fixnum (simple-array fixnum (*))) fixnum) nl-remap-links))
(defun nl-remap-links (links count remap)
  "remap_linkages(): renumber the first COUNT links in place, as C does,
dropping those without a name or with a word dropped (REMAP -1), and
swapping the connectors of each kept link with those of the cell it moves
to.  Returns the new number of links."
  (let ((m 0))
    (declare (type fixnum m))
    (dotimes (i count m)
      (let ((old (svref links i)))
        (when (and (lk-link-name old)
                   (/= -1 (aref remap (lk-link-right old))) (/= -1 (aref remap (lk-link-left old))))
          (let ((new (svref links m)))
            (setf (lk-link-left new) (aref remap (lk-link-left old))
                  (lk-link-right new) (aref remap (lk-link-right old)))
            (rotatef (lk-link-lc new) (lk-link-lc old))
            (rotatef (lk-link-rc new) (lk-link-rc old))
            (setf (lk-link-name new) (lk-link-name old)))
          (incf m))))))


;;; The linkage's path through the word graph (sane_linkage_morphism)

(declaim (inline nl-index nl-infrastructure-p nl-next))
(defun nl-index (w) (the fixnum (aref (the simple-vector (td-word-fields w)) 6)))
(defun nl-infrastructure-p (w) (= 3 (the fixnum (aref (the simple-vector (td-word-fields w)) 2))))
(defun nl-next (w) (or (aref (the simple-vector (td-word-lists w)) 0) #()))

(declaim (ftype (function ((and vector (not simple-array)) (or null simple-vector) t td-word) (values)) nl-path-append))
(defun nl-path-append (queue path current p)
  "wordgraph_path_append(): queue word P, with PATH followed by CURRENT
(unless it is P).  A word already queued keeps the path that ends with the
lower word index (the shorter one)."
  (let ((pos (position p queue :key #'car :test #'eq)))
    (when (and pos path)
      (let ((old (cdr (aref queue pos))))
        (declare (type simple-vector old))
        (when (<= (nl-index (svref old (1- (length old)))) (nl-index (svref path (1- (length path)))))
          (return-from nl-path-append (values)))))
    (let ((new (cond ((null current) path)
                     ((eq p current) path)
                     (path (concatenate 'simple-vector path (vector current)))
                     (t (vector current)))))
      (if pos
          (setf (aref queue pos) (cons p new))
          (vector-push-extend (cons p new) queue)))
    (values)))

(declaim (ftype (function (sb-sys:system-area-pointer simple-vector simple-vector fixnum simple-vector) fixnum) nl-islands))
(defun nl-islands (s chosen links count path)
  "num_islands(): the number of islands of the linkage, less one."
  (let* ((n (length chosen)) (no -2)
         (prev (make-array n :element-type 'fixnum)) (next (make-array n :element-type 'fixnum))
         (inum -1) (k 0))
    (declare (type fixnum n inum k))
    (dotimes (w n) (setf (aref prev w) w (aref next w) w))
    (dotimes (i count)
      (let* ((link (svref links i)) (lw (lk-link-left link)) (rw (lk-link-right link)))
        (declare (type fixnum lw rw))
        (let ((iw (aref next lw)))
          (loop until (or (= iw rw) (= iw lw)) do (setf iw (aref next iw)))
          (unless (= iw rw)
            (let ((nextl (aref next lw)) (prevr (aref prev rw)))
              (setf (aref next lw) rw (aref prev rw) lw
                    (aref next prevr) nextl (aref prev nextl) prevr))))))
    (dotimes (w n)
      (if (or (>= k (length path)) (/= (nl-index (svref path k)) w))
          (progn
            (unless (= (aref prev w) (aref next w)) (error "A skipped optional word found in an island"))
            (unless (and (null (svref chosen w)) (plusp (slot-optional s w)))
              (error "A matching disjunct found for a skipped optional word"))
            (setf (aref prev w) no))
          (progn
            (incf k)
            (unless (= (aref prev w) no)
              (incf inum)
              (loop for iw = w then (aref next iw)
                    until (= (aref prev iw) no)
                    do (setf (aref prev iw) no))))))
    inum))

;; L-2.15h: what a linkage made in Lisp reads of the sentence and options,
;; the same for every linkage of a forest: read once (kept by the forest's
;; ex-state), not by a call for each linkage.
(declaim (ftype (function (sb-sys:system-area-pointer sb-sys:system-area-pointer) simple-vector) nl-sentence-info))
(defun nl-sentence-info (s o)
  "lg_lk_sent_info() fields 0 to 4 (null count, length, islands, a regex
morphology, generation), and lg_ex_verifying()."
  (vector (%lk-sent-info s o 0) (%lk-sent-info s o 1) (%lk-sent-info s o 2)
          (%lk-sent-info s o 3) (%lk-sent-info s o 4) (%ex-verifying)))
(defvar *nl-info* nil "The NL-SENTENCE-INFO of the linkage being made, or NIL.")
(declaim (ftype (function (sb-sys:system-area-pointer sb-sys:system-area-pointer) simple-vector) nl-info))
(defun nl-info (s o)
  (or *nl-info* (nl-sentence-info s o)))
;; (with *LISP-PARSE-QUERIES* NIL, *NL-INFO* is NIL and each reader asks C)
(declaim (ftype (function (sb-sys:system-area-pointer sb-sys:system-area-pointer td-sentence hash-table
                                                      simple-vector simple-vector fixnum)
                          (or null simple-vector))
                nl-sane-path))
(defun nl-sane-path (s o tokens forward chosen links count)
  "sane_linkage_morphism() without SANEMORPHISM (the caller leaves that
to C): the path through the word graph that the chosen disjuncts follow,
in order, null words included, or NIL when there is none or the null
words are not what the parse counted."
  (let* ((info (nl-info s o)) (null-count (svref info 0)) (length (svref info 1))
         (islands (plusp (the fixnum (svref info 2))))
         (root (svref (td-sentence-words tokens) 0))
         (wp-new (make-array 8 :adjustable t :fill-pointer 0)) (wp-old nil)
         (match t) (null-found 0) (final nil))
    (declare (type fixnum null-count length null-found))
    (loop for next across (nl-next root) do (nl-path-append wp-new nil nil next))
    (when (zerop (length wp-new)) (error "Path word queue is empty"))
    (dotimes (i (length chosen))
      (when (zerop (length wp-new)) (setf match nil) (return))
      (setf wp-old wp-new wp-new (make-array (max 8 (length wp-old)) :adjustable t :fill-pointer 0))
      (let ((cdj (svref chosen i)))
        (if (null cdj)
            ;; a null word matches any word: go on along every path
            (let ((optional-found nil))
              (setf match nil)
              (loop for (word . path) across wp-old
                    do (if (or (nl-infrastructure-p word) (> (nl-index word) i))
                           (progn
                             (unless (plusp (slot-optional s i)) (error "Null word ~D is not optional" i))
                             (nl-path-append wp-new path word word)
                             (setf match t optional-found t))
                           (loop for next across (nl-next word)
                                 do (unless (nl-infrastructure-p word) (setf match t))
                                    (nl-path-append wp-new path word next))))
              (unless optional-found
                (incf null-found)
                (when (and (> null-found null-count) (/= null-count (1- length)))
                  (setf match nil) (return))))
            (progn
              (unless match
                (%dict-message (format nil "Error: Internal error: Too many words in the linkage.~%"))
                (return))
              (setf match nil)
              (let ((origins (or (kd-d-origins cdj) #())))
                (loop for (word . path) across wp-old
                      do (when (find word origins
                                     :test (lambda (w o)
                                             (eq w (if (typep o 'sb-sys:system-area-pointer)
                                                       (or (gethash (kd-key o) forward)
                                                           (error "An origin outside the native word graph"))
                                                       o))))
                           (setf match t)
                           (loop for next across (nl-next word) do (nl-path-append wp-new path word next)))))
              (unless match (return))))))
    (when match
      (setf match nil)
      (loop for entry across wp-new
            when (nl-infrastructure-p (car entry)) do (setf match t final (cdr entry)) (return)))
    (when match
      (let ((found (if islands
                       (ldb (byte 32 0) (nl-islands s chosen links count (or final #())))
                       null-found)))
        (when (and (/= found null-count) (/= null-count (1- length)) (/= found length))
          (setf match nil))))
    (and match (or final #()))))

(declaim (ftype (function (sb-sys:system-area-pointer simple-vector simple-vector fixnum simple-vector)
                          (values simple-vector fixnum))
                nl-remove-empty-words))
(defun nl-remove-empty-words (s chosen links count path)
  "remove_empty_words(): drop the optional words the path skips, then
remap_linkages(): renumber the links in place, as C does, swapping the
connectors of each kept link with those of the cell it moves to.  Returns
the chosen disjuncts and the number of links."
  (let* ((n (length chosen)) (remap (make-array n :element-type 'fixnum)) (kept '()) (j 0) (k 0))
    (declare (type fixnum n j k))
    (dotimes (i n)
      (if (or (>= k (length path)) (/= (nl-index (svref path k)) i))
          (progn
            (unless (and (null (svref chosen i)) (plusp (slot-optional s i)))
              (error "A matching disjunct found for a skipped optional word"))
            (setf (aref remap i) -1))
          (progn (push (svref chosen i) kept) (setf (aref remap i) j) (incf j) (incf k))))
    (if (= j n)
        (values chosen count)
        (values (coerce (nreverse kept) 'simple-vector) (nl-remap-links links count remap)))))


;;; The linkage's record

(declaim (ftype (function (sb-sys:system-area-pointer sb-sys:system-area-pointer simple-vector simple-vector fixnum
                                                      simple-vector t)
                          t)
                nl-adopt))
(defun nl-adopt (s l chosen links count path gwords)
  "lg_lk_adopt() for a linkage made in Lisp: its record, then C's view."
  (let ((id (%lk-new-id l)))
    (when (zerop id) (error "No linkage id left"))
    (let* ((key (kd-key s))
           (owner (or (gethash key *linkage-sentences*) (setf (gethash key *linkage-sentences*) (make-lk-sentence))))
           (r (make-lk-record :id id :sentence s :gwords gwords)))
      (setf (gethash id *linkage-records*) r)
      (incf (lk-sentence-count owner))
      (lk-capture-info r l)
      (setf (aref (lk-record-fields r) 0) (length chosen)
            (aref (lk-record-fields r) 1) count
            (lk-record-chosen r) chosen
            (lk-record-words r) nil
            ;; all of C's cells, as lk-capture reads them
            (lk-record-links r) (map 'simple-vector #'copy-lk-link links)
            (lk-record-paths r) (vector path #())
            (lk-record-view r) l)
      (lk-publish r l *lisp-linkage-contents*))))

(declaim (ftype (function (sb-sys:system-area-pointer sb-sys:system-area-pointer sb-sys:system-area-pointer
                                                      sb-sys:system-area-pointer)
                          fixnum)
                nl-process))
(defun nl-process (s p l o)
  "One iteration of process_linkages(): 1 when the linkage is made and
adopted, 0 when the morphology check rejects it, 2 when C should make it
(a forest on C's copies, SANEMORPHISM, generation, C's comparisons)."
  (let ((state (gethash (sb-sys:sap-int p) *extraction-states*))
        (tokens (gethash (td-id s) *token-sentences*)))
    (unless (and *lisp-native-linkages* state (ex-state-native-records state) tokens)
      (return-from nl-process 2))
    (let ((info (if *lisp-parse-queries*
                    (or (ex-state-info state) (setf (ex-state-info state) (nl-sentence-info s o)))
                    (setf (ex-state-info state) (nl-sentence-info s o)))))
      (unless (and (zerop (the fixnum (svref info 3))) (zerop (the fixnum (svref info 4))) (zerop (the fixnum (svref info 5))))
        (return-from nl-process 2)))
    (let* ((*nl-info* (and *lisp-parse-queries* (ex-state-info state))) (n (svref (ex-state-info state) 1))
           (block (gethash (kd-key s) *kd-parse-blocks*))
           (gwords (if block (kd-block-gwords block) (kd-word-maps s)))
           (links (nl-link-buffer state l n))
           (draft (make-nl-draft (make-array n :initial-element nil) links)))
      (let ((*ex-draft* draft)) (extract-linkage p l))
      (let ((chosen (nl-draft-chosen draft)) (count (nl-draft-count draft)))
        ;; compute_link_names()
        (dotimes (i count)
          (let ((link (svref links i)))
            (setf (lk-link-name link) (nl-link-name state (lk-link-lc link) (lk-link-rc link)))))
        (let ((path (nl-sane-path s o tokens (car gwords) chosen links count)))
          (unless path (incf *nl-rejected*) (return-from nl-process 0))
          (multiple-value-bind (chosen count) (nl-remove-empty-words s chosen links count path)
            (nl-adopt s l chosen links count path gwords)
            (remhash (sb-sys:sap-int l) (ex-state-buffers state))
            (incf *nl-linkages*)
            1))))))

(declaim (ftype (function (sb-sys:system-area-pointer sb-sys:system-area-pointer sb-sys:system-area-pointer
                                                      sb-sys:system-area-pointer)
                          fixnum)
                nl-process-guarded))
(defun nl-process-guarded (s p l o)
  "NL-PROCESS, a Lisp error in it giving -1 (and its message)."
  (handler-case (nl-process s p l o)
    (error (e) (push (princ-to-string e) *nl-errors*)
      (ignore-errors (%dict-message (format nil "Error: linkgram: linkage made from the native records: ~A~%" e)))
      -1)))

(sb-alien::define-alien-callable lg-nl-process sb-alien:int
    ((s sb-sys:system-area-pointer) (p sb-sys:system-area-pointer) (l sb-sys:system-area-pointer)
     (o sb-sys:system-area-pointer))
  (nl-process-guarded s p l o))

;;; The displayed words (compute_chosen_words)

(defsap %lk-set-display "lg_lk_set_display" sb-alien:void (f :sap))
(defsap %lk-display-info "lg_lk_display_info" sb-alien:long (s :sap) (o :sap) (f sb-alien:int))
(defsap %lk-null-join "lg_lk_null_join" sb-sys:system-area-pointer (s :sap) (subword utf8) (words :sap) (n sb-alien:unsigned-int))

(defvar *nl-displays* 0 "Linkages whose displayed words Lisp made.")

;; Morpheme types and word status bits (tokenize/tok-structures.h)
(defconstant +nl-mt-wall+ 4)
(defconstant +nl-mt-punc+ 10)
(defconstant +nl-mt-prefix+ 128)
(defconstant +nl-mt-middle+ 256)
(defconstant +nl-mt-suffix+ 512)
(defconstant +nl-ws-guess+ 14 "WS_REGEX|WS_SPELL|WS_RUNON")
(defconstant +nl-ws-indict+ 64)

(declaim (inline nl-type nl-status)
         (ftype (function (td-word) fixnum) nl-type nl-status))
(defun nl-type (w) (the fixnum (aref (the simple-vector (td-word-fields w)) 2)))
(defun nl-status (w) (the fixnum (aref (the simple-vector (td-word-fields w)) 0)))

(declaim (ftype (function (simple-string) (or null fixnum)) nl-subscript))
(defun nl-subscript (text)
  "get_word_subscript(): where the last SUBSCRIPT_MARK (^C) is."
  (position (code-char 3) text :from-end t))

(declaim (ftype (function (simple-string fixnum fixnum) simple-string) nl-unmarked))
(defun nl-unmarked (text type infix)
  "add_morpheme_unmarked(): a morpheme without its subscript, nor its
infix mark when it has one."
  (let ((sm (or (nl-subscript text) (length text))) (mark (code-char infix)))
    (cond ((and (= type +nl-mt-prefix+) (plusp sm) (char= mark (char text (1- sm)))) (subseq text 0 (1- sm)))
          ((and (= type +nl-mt-suffix+) (plusp (length text)) (char= mark (char text 0))) (subseq text 1 (max 1 sm)))
          ((= type +nl-mt-middle+) (subseq text (min 1 (length text)) (max (min 1 (length text)) (1- sm))))
          (t (subseq text 0 sm)))))

(declaim (ftype (function (td-word (or null td-word)) (or null td-word)) nl-sentence-word))
(defun nl-sentence-word (root w)
  "wg_get_sentence_word(): the sentence word W was split from (itself
when it was not split); NIL for the word graph's ends."
  (when (and w (/= 3 (nl-type w)))
    (loop until (eq (td-word-parent w) root)
          do (setf w (or (td-word-parent w) (error "NULL unsplit word"))))
    w))

(declaim (ftype (function (lk-record sb-sys:system-area-pointer sb-sys:system-area-pointer) boolean) nl-display))
(defun nl-display (r l o)
  "compute_chosen_words() on the linkage's record, when the morphology is
shown (no infix mark, or display_morphology): the displayed words, the
display path, null words in brackets (one, a whole null alternative, or
null morphemes joined into one word-graph node, which C makes), idiom
subscripts dropped, subscript marks printed as dots, guess marks; then
the inner words of null blocks dropped and the links renumbered.  NIL when
C should do it."
  (let* ((s (lk-record-sentence r)) (fields (lk-record-fields r))
         (n (aref fields 0)) (chosen (lk-record-chosen r))
         (path (svref (lk-record-paths r) 0))
         (tokens (gethash (td-id s) *token-sentences*))
         (infix (%lk-display-info s o 0)) (display-morphology (plusp (%lk-display-info s o 1))))
    (declare (type fixnum n infix) (type simple-vector chosen path))
    (unless (and tokens (zerop (%lk-display-info s o 3))
                 (or (zerop infix) display-morphology)
                 (= n (length chosen)) (= n (length path))
                 (every (lambda (d) (or (null d) (kd-d-p d))) chosen)
                 (every #'td-word-p path))
      (return-from nl-display nil))
    (let ((root (svref (td-sentence-words tokens) 0))
          (words (make-array n :initial-element nil)) (display '())
          (nb-start -1) (nbsize 0))
      (declare (type fixnum nb-start nbsize))
      (dotimes (i n)
        (let* ((cdj (svref chosen i)) (w (svref path i))
               (nw (if (< (1+ i) n) (svref path (1+ i)) nil))
               (sw (nl-sentence-word root w)) (text nil))
          (declare (type td-word w))
          (block word
            (if (null cdj)
                (let ((at-end (or (null nw) (not (eq (nl-sentence-word root (td-word-parent nw)) sw)))))
                  (incf nbsize)
                  (when (minusp nb-start) (setf nb-start i))
                  ;; accumulate the null words of this alternative
                  (when (and (not at-end) (null (svref chosen (1+ i)))
                             (eq (= (nl-type w) +nl-mt-punc+) (= (nl-type nw) +nl-mt-punc+)))
                    (return-from word))
                  (cond ((= nbsize 1)
                         (setf text (nl-unmarked (td-word-text w) (nl-type w) infix))
                         (push w display))
                        ((and (eq (td-word-alternative (svref path nb-start)) (svref path nb-start)) at-end)
                         ;; a whole null alternative: the sentence word
                         (setf text (td-word-text sw))
                         (push sw display))
                        (t
                         ;; null morphemes joined into one node of the word graph
                         (let* ((start (- i nbsize -1))
                                (joined (apply #'concatenate 'string
                                               (loop for k from start to i
                                                     collect (nl-unmarked (td-word-text (svref path k))
                                                                          (nl-type (svref path k)) infix))))
                                (back (progn (td-word-views s) (cdr (lk-record-gwords r)))))
                           (sb-alien:with-alien ((views (array sb-sys:system-area-pointer 256)))
                             (loop for k from start to i for j from 0
                                   do (setf (sb-alien:deref views j)
                                            (or (gethash (svref path k) back) (error "Missing linkage word view"))))
                             (push (%lk-null-join s joined (sb-alien:alien-sap (sb-alien:addr views)) nbsize) display))
                           (setf text joined))))
                  (setf nb-start -1 nbsize 0)
                  (unless (= (nl-type w) +nl-mt-wall+)
                    (setf text (concatenate 'string "[" text "]"))))
                (let* ((tx (kd-d-text cdj)) (sm (nl-subscript tx)))
                  (declare (type simple-string tx))
                  ;; get rid of the ".I" of idioms
                  (when (and sm (= (length tx) (+ sm 3)) (char= (char tx (1+ sm)) #\_) (char= (char tx (+ sm 2)) #\I))
                    (setf tx (subseq tx 0 sm) sm (nl-subscript tx)))
                  (push w display)
                  (let ((dotted (copy-seq tx)) (status (nl-status w)))
                    (when sm (setf (char dotted sm) #\.))
                    (if (and (zerop (logand status +nl-ws-guess+)) (logtest status +nl-ws-indict+))
                        (setf text dotted)
                        (let ((mark (case (logand status +nl-ws-guess+)
                                      (4 #\~) (8 #\&) (2 #\!) (0 #\?)
                                      (t (error "Missing 'case: ~2,'0X'" (logand status +nl-ws-guess+)))))
                              (regex (if (or (null (td-word-regex w)) (not display-morphology)) "" (td-word-regex w))))
                          (setf text (concatenate 'string (subseq tx 0 (or sm (length tx))) "[" (string mark) regex "]"
                                                  (if sm (subseq dotted sm) "")))))))))
          (setf (svref words i) text)))
      ;; keep the words shown; renumber the links
      (let ((remap (make-array n :element-type 'fixnum)) (kept-words '()) (kept-chosen '()) (j 0))
        (declare (type fixnum j))
        (dotimes (i n)
          (if (svref words i)
              (progn (push (svref words i) kept-words) (push (svref chosen i) kept-chosen)
                     (setf (aref remap i) j) (incf j))
              (setf (aref remap i) -1)))
        (setf (aref fields 1) (nl-remap-links (lk-record-links r) (aref fields 1) remap)
              (aref fields 0) j
              (aref fields 7) (if (>= j (%lk-display-info s o 2)) 1 0)
              (lk-record-words r) (coerce (nreverse kept-words) 'simple-vector)
              (lk-record-chosen r) (coerce (nreverse kept-chosen) 'simple-vector)
              (lk-record-paths r) (vector path (coerce (nreverse display) 'simple-vector))
              (lk-record-view r) l)
        (lk-publish r l *lisp-linkage-contents*)
        (incf *nl-displays*)
        t))))

(sb-alien::define-alien-callable lg-nl-display sb-alien:int
    ((l sb-sys:system-area-pointer) (o sb-sys:system-area-pointer))
  (handler-case (let ((r (lk-for l)))
                  (if (and *lisp-native-linkages* r (nl-display r l o)) 1 2))
    (error (e) (push (princ-to-string e) *nl-errors*)
      (ignore-errors (%dict-message (format nil "Error: linkgram: displayed words made from the native records: ~A~%" e)))
      -1)))

(declaim (ftype (function () (values)) install-native-linkages))
(defun install-native-linkages ()
  (%lk-set-process (sb-alien:alien-sap (sb-alien:alien-callable-function 'lg-nl-process)))
  (%lk-set-display (sb-alien:alien-sap (sb-alien:alien-callable-function 'lg-nl-display)))
  (values))
