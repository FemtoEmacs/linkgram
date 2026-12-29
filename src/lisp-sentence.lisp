;;;; L-2.16a: a sentence with no C sentence -- first stage, the split.
;;;;
;;;; Since L-1 the parse has been driven by C: sentence_create() and
;;;; sentence_split()/sentence_parse() make a C sentence, and C calls Lisp
;;;; back for each phase, the Lisp phases keeping their data in records
;;;; keyed by the C sentence's address.  The end of the port (README,
;;;; "Convergence", milestone M1) is a parse that Lisp drives with no C
;;;; sentence at all.  A LISP-SENTENCE stands for the sentence: its HANDLE
;;;; takes the place of the C sentence's address where the records are
;;;; keyed by it, and *LS*, bound while Lisp works on the sentence, tells
;;;; the phases to read what they asked C about the sentence from the
;;;; sentence and from its dictionary's SENTENCE-FACTS (src/token-records.lisp),
;;;; read once when the dictionary opens (LS-PREPARE).
;;;;
;;;; This stage splits the sentence (sentence_split(): the tokenizer, the
;;;; flattening into slots, the expressions' lookup, the import of the
;;;; records) with no call into C, but for the locale's class of a character
;;;; not met before (asked of the facts' C sentence, once a character).
;;;; tests/lisp-sentence-test.lisp compares its records with those of C's
;;;; split, and counts the calls into C.
(in-package #:linkgram)
(declaim (optimize (safety 1) (debug 1) (speed 1)))

(declaim (ftype (function (&optional (or string pathname)) t) open-dictionary))

(declaim (ftype (function (sb-sys:system-area-pointer symbol) t) ls-knowledge ls-ct-knowledge))
;; *SENTENCE-FACTS*: src/lg.lisp, the open dictionary's facts (LS-PREPARE)
(declaim (type (or null sentence-facts) *sentence-facts*))

(declaim (type fixnum *ls-handles*))
(defvar *ls-handles* 0 "The last handle's number (1 to 254).")

(declaim (ftype (function () (values)) ls-prepare))
(defun ls-prepare ()
  "Read the open dictionary's SENTENCE-FACTS: split a C sentence once (C
publishes the dictionary's Lisp data and sets up the dialect for the
options then), keep it for the facts, and ask a fresh one whether Lisp
imports a sentence's tokens."
  (when *sentence-facts*
    (%sentence-delete (sb-sys:int-sap (sf-sentence *sentence-facts*)))
    (setf *sentence-facts* nil))
  (let ((s (%sentence-create "x" *dictionary*)) (fresh (%sentence-create "x" *dictionary*)))
    (when (or (null-sap s) (null-sap fresh)) (error "linkgram: sentence_create failed"))
    (unwind-protect
         (progn
           (when (minusp (%sentence-split s *options*)) (error "linkgram: the facts' sentence did not split"))
           (let* ((state (gethash (td-id *dictionary*) *token-dictionaries*))
                  (tags (if state (length (td-dictionary-tags state)) 0))
                  (costs (make-array (1+ tags) :element-type 'single-float)))
             ;; the tags are numbered from 1 (C's table has no tag 0, whose
             ;; cost it gives as 10000)
             (setf (aref costs 0) 10000.0f0)
             (loop for i from 1 to tags do (setf (aref costs i) (%se-dialect-cost *options* i)))
             (setf *sentence-facts*
                   (make-sentence-facts :tok-flags (%tok-flags s) :lookup-flags (%lx-flags s)
                                        :short-length (%ep-short *options*)
                                        :all-short (/= 0 (%ep-all-short *options*))
                                        :no-mlink (plusp (%ap-no-mlink))
                                        :pp-enabled (plusp (%ap-pp-enabled s *options*))
                                        :knowledge (sb-sys:sap-int (%pr-sentence s))
                                        :rule-uses-native (and (not (null-sap (%pr-sentence s)))
                                                               (plusp (%pd-rule-uses-native (%pr-sentence s))))
                                        :min-len-encoding (so-field s 8)
                                        :cost-cutoff (let ((c (%so-get-cost *options*)))
                                                       (if (= c -10000.0f0) (%so-default-cost s) c))
                                        :max-disjuncts (let ((m (%so-option-raw *options* 1)))
                                                         (if (= m #x7fffffff) (%so-default s 1) m))
                                        :islands-ok (/= 0 (%so-option-raw *options* 4))
                                        :tracing (plusp (%kp-tracing))
                                        :length-limit (%so-length-limit)
                                        :min-len-multi-pruning (so-field s 9)
                                        :min-null-count (%so-option-raw *options* 2)
                                        :max-null-count (%so-option-raw *options* 3)
                                        :max-parse-time (%so-option-raw *options* 14)
                                        :power-test-mode (plusp (%cp-get s *options* 15))
                                        :count-test-mode (plusp (%cp-get s *options* 16))
                                        :linkage-limit (%so-option-raw *options* 10)
                                        :repeatable-rand (/= 0 (%so-option-raw *options* 7))
                                        :postprocessor (not (null-sap (%pd-processor s)))
                                        :twopass-length (%so-option-raw *options* 9)
                                        :dedup-mode (%pd-dedup-mode)
                                        :shuffle (plusp (%pd-sget s 7))
                                        :pp-sets (ls-knowledge s 'pr-native-sets)
                                        :pp-rules (ls-knowledge s 'pr-native-rules)
                                        :pp-starters (ls-knowledge s 'ps-native-starters)
                                        :display-infix (ap-infix s)
                                        :display-morphology (plusp (%lk-display-info s *options* 1))
                                        :remove-zzz (plusp (%lk-display-info s *options* 3))
                                        :ct-sets (ls-ct-knowledge s 'pr-native-sets)
                                        :ct-rules (ls-ct-knowledge s 'pr-native-rules)
                                        :ct-starters (ls-ct-knowledge s 'ps-native-starters)
                                        :regex-morphology (ap-regex-morphology s *options*)
                                        :generation (%lk-sent-info s *options* 4)
                                        :zzz (sb-sys:sap-int (%lx-zzz s))
                                        :infix (ap-infix s) :pre-suf (ap-pre-suf s)
                                        :will-import (plusp (%se-will-import fresh))
                                        :indexed (/= 0 (%nd-indexed (%lx-dict s)))
                                        :dialect-costs costs
                                        :sentence (sb-sys:sap-int s)
                                        :dictionary (sb-sys:sap-int *dictionary*)))))
      (%sentence-delete fresh)
      (unless *sentence-facts* (%sentence-delete s))))
  (values))

(defsap %ls-ct-knowledge "lg_ct_knowledge" sb-sys:system-area-pointer (s :sap))
(declaim (ftype (function (sb-sys:system-area-pointer symbol) t) ls-ct-knowledge))
(defun ls-ct-knowledge (s reader)
  "LS-KNOWLEDGE of the dictionary's constituent knowledge (L-2.16e)."
  (let ((k (%ls-ct-knowledge s)))
    (unless (null-sap k)
      (or (funcall reader k) :c))))

(declaim (ftype (function (sb-sys:system-area-pointer symbol) t) ls-knowledge))
(defun ls-knowledge (s reader)
  "What READER (PR-NATIVE-SETS, PR-NATIVE-RULES, PS-NATIVE-STARTERS) gives
of the post-processing knowledge of the C sentence S, read once; NIL
when the sentence has no post-processor."
  (let ((p (%pd-processor s)))
    (unless (null-sap p)
      ;; :C: the knowledge is C's (its sentences are C's to parse)
      (or (funcall reader (%pd-rule-uses-knowledge p)) :c))))

(declaim (ftype (function () (unsigned-byte 64)) ls-new-handle))
(defun ls-new-handle ()
  "A handle for a new sentence: 16 N + 1, N from 1 to 254 in turn."
  (setf *ls-handles* (1+ (mod *ls-handles* 254)))
  (1+ (* 16 *ls-handles*)))

(declaim (ftype (function (sb-sys:system-area-pointer) (values)) ls-release))
(defun ls-release (s)
  "Forget the records kept for the sentence whose handle is S."
  (let ((id (sb-sys:sap-int s)))
    (remhash id *tg-pending*)
    (remhash id *token-sentences*)
    (remhash id *se-pending*))
  (values))

(declaim (ftype (function (lisp-sentence) (values fixnum (or null td-sentence))) ls-split))
(defun ls-split (ls)
  "sentence_split() of LS with no C sentence: 0 and the sentence's records
(its words, slots and X nodes with their expressions), as C's split leaves
them; -1 when it has no words, -2 with a word that has no expression; -3
when this split cannot be Lisp's (a dictionary that splits words at
random or generates; text Lisp does not make records for)."
  (let* ((*ls* ls) (s (sb-sys:int-sap (ls-handle ls))))
    (ls-release s)
    (unless (sf-will-import (ls-facts ls)) (return-from ls-split (values -3 nil)))
    (let ((words (tokenize s)))
      ;; no words: the tokenizer has already let its records go
      (unless (= words 1) (ls-release s) (return-from ls-split (values (if (zerop words) -1 -3) nil)))
      (unless (tg-for s) (ls-release s) (return-from ls-split (values -3 nil))))
    (let ((*sent* s) (*tg* (tg-for s))) (wg-flatten s))
    (unless (lookup-expressions s *options*)
      ;; the records stay, for the diagnostics (the unknown words)
      (td-import-tokens s)
      (return-from ls-split (values -2 nil)))
    (unless (= 1 (td-import-tokens s)) (ls-release s) (return-from ls-split (values -3 nil)))
    (let ((state (gethash (td-id s) *token-sentences*)))
      ;; as TD-PUBLISH-TOKENS leaves them, with no C copies of the words
      (setf (td-sentence-maps state) (cons (make-hash-table :test 'eql) (make-hash-table :test 'eq))
            (td-sentence-optional state) nil
            (ls-length ls) (length (td-sentence-slots state)))
      (values 0 state))))

(declaim (ftype (function (string) lisp-sentence) make-ls))
(defun make-ls (text)
  "A sentence of TEXT for the open dictionary, with no C sentence."
  (unless *dictionary* (open-dictionary))
  (unless (and *sentence-facts* (= (sf-dictionary *sentence-facts*) (sb-sys:sap-int *dictionary*)))
    (setf *sentence-facts* nil)
    (ls-prepare))
  (make-lisp-sentence (coerce text 'simple-string) (ls-new-handle) *sentence-facts*))

;;; L-2.16b: the disjuncts, the pruning and the packing for parsing

(declaim (ftype (function (lisp-sentence) fixnum) ls-prepare-parse))
(defun ls-prepare-parse (ls)
  "What sentence_parse() does before the parse loop, for LS once split:
-2 when it is too long, -3 when its disjuncts cannot be Lisp's (the
options trim them at random), else 0 after expression_prune()."
  (let* ((*ls* ls) (s (sb-sys:int-sap (ls-handle ls)))
         (state (or (gethash (td-id s) *token-sentences*) (error "The sentence is not split"))))
    (cond ((>= (ls-length ls) (sf-length-limit (ls-facts ls))) -2)
          ((/= 0 (sf-max-disjuncts (ls-facts ls))) -3)
          (t ;; resources_reset()
             (setf (ls-started ls) (get-internal-run-time) (ls-timer-expired ls) nil)
             (se-prune-expressions s *options* state)
             0))))

(declaim (ftype (function (lisp-sentence) kd-block) ls-build))
(defun ls-build (ls)
  "build_sentence_disjuncts() and pack_sentence_for_pruning() for LS: its
block for pruning, made in Lisp (NATIVE-PACK) as for a C sentence."
  (let* ((*ls* ls) (s (sb-sys:int-sap (ls-handle ls)))
         (b (make-kd-block :sent s :gwords (kd-word-maps s) :pruning t :views nil))
         (p (let ((*disjunct-cost-cutoff* (sf-cost-cutoff (ls-facts ls)))) (native-pack s b))))
    (setf (ls-pruning-block ls) (native-pack-install b p))))

(declaim (ftype (function (lisp-sentence fixnum) (values fixnum t)) ls-prune))
(defun ls-prune (ls level)
  "pp_and_power_prune() of LS's block for pruning at LEVEL (the null count
pruned for, MAX_SENTENCE for the last pruning): the fewest null words
expected, and, when the sentence is to be parsed, each word's number of
connector types on each side (ncu, two vectors), else NIL."
  (let* ((*ls* ls) (b (or (ls-pruning-block ls) (error "No block for pruning")))
         (n (ls-length ls))
         (pc (sb-sys:int-sap (+ (ls-handle ls) 2))) (ml (sb-sys:int-sap (+ (ls-handle ls) 4)))
         (p (make-kd-prune :ptr pc :block b :fields (make-array 12 :initial-element 0)
                           :nulls (make-array n :initial-element 0)
                           :ml (make-array (list n 4 2) :initial-element 0)
                           :ml-pointer ml :tables (make-array (list 2 n)))))
    (setf (aref (kd-prune-fields p) 0) level
          (aref (kd-prune-fields p) 2) (if (sf-islands-ok (ls-facts ls)) 1 0))
    (dotimes (w n) (dotimes (dir 2) (setf (aref (kd-prune-tables p) dir w) (make-hash-table :test 'eql))))
    (kd-power-tables b (kd-prune-tables p))
    (let ((min-nulls (let ((*kd-current* p)) (prune-disjuncts pc +null+ *options* ml))))
      (when (minusp min-nulls) (error "Pruning failed"))
      (values min-nulls
              (when (plusp (aref (kd-prune-fields p) 11))
                ;; get_num_con_uc(): the shallow connector types left in each
                ;; word's power tables
                (let ((ncu (vector (make-array n :element-type 'fixnum) (make-array n :element-type 'fixnum))))
                  (dotimes (w n ncu)
                    (dotimes (dir 2)
                      (let ((count 0))
                        (maphash (lambda (key list) (declare (ignore key))
                                   (when (and list (plusp (aref (kd-c-fields (first list)) 5))) (incf count)))
                                 (aref (kd-prune-tables p) dir w))
                        (setf (aref (svref ncu dir) w) count))))))))))

(declaim (ftype (function (lisp-sentence) nx-pack) ls-pack-parse))
(defun ls-pack-parse (ls)
  "pack_sentence_for_parsing() of LS's pruned block: the block for parsing
(kept in LS as a KD-BLOCK; the packing is returned)."
  (let* ((*ls* ls)
         (p (native-parse-pack (or (ls-pruning-block ls) (error "No block for pruning")) (ls-length ls)
                               (sf-min-len-encoding (ls-facts ls)))))
    (setf (ls-parse-block ls)
          (native-parse-install (make-kd-block :sent (sb-sys:int-sap (ls-handle ls)) :pruning nil :views nil
                                               :gwords (kd-block-gwords (ls-pruning-block ls)))
                                p))
    p))

;;; L-2.16c: the count, and the parse loop over null counts

(declaim (ftype (function (lisp-sentence) boolean) ls-resources-exhausted-p))
(defun ls-resources-exhausted-p (ls)
  "resources_exhausted(): whether the parse has used more CPU time than the
options allow (and once so, it stays so)."
  (let ((limit (sf-max-parse-time (ls-facts ls))))
    (or (ls-timer-expired ls)
        (and (>= limit 0)
             (> (- (get-internal-run-time) (ls-started ls)) (* limit internal-time-units-per-second))
             (setf (ls-timer-expired ls) t)))))

(defun ls-panic-p (ls)
  "is_panic() for the count of LS: whether it must stop, the resources
being checked every 2^18 calls, as C checks them."
  (cond ((ls-exhausted ls) t)
        (t (let ((timer (logand #xFFFFFFFF (1+ (ls-checktimer ls)))))
             (setf (ls-checktimer ls) timer)
             (when (and (zerop (logand timer #x3FFFF)) (ls-resources-exhausted-p ls))
               (setf (ls-exhausted ls) t))
             (ls-exhausted ls)))))

(defun ls-count-linkages (c m)
  "do_parse() for the sentence with no C sentence being parsed: the
linkages of its block for parsing with its null count, counted on a new
memo with the matcher M; C, the count's key."
  (declare (type np-matcher m))
  (let* ((ls *ls*) (nulls (ls-null-count ls)) (size (1+ (np-matcher-max-tracon m)))
         (k (make-np-count (sb-sys:sap-int c) m (make-hash-table :test 'eql)
                           (vector (make-array size :initial-element nil) (make-array size :initial-element nil))
                           ;; is_short: no word vectors for a sentence of up to 10 words
                           (<= (ls-length ls) 10) (sf-islands-ok (ls-facts ls)) nulls)))
    (setf (ls-exhausted ls) nil (ls-checktimer ls) 0 (ls-count ls) k)
    (prog1 (np-range k -1 (np-matcher-length m) nil nil (1+ nulls))
      (incf *count-runs*) (incf *np-counts*))))

;;; L-2.16d: the extraction and the linkages

(defconstant +ls-max-tries+ 250000 "MAX_TRIES: random picks beyond the linkage limit.")

(declaim (ftype (function (lisp-sentence ex-state fixnum) (values)) ls-extract))
(defun ls-extract (ls state index)
  "extract_links() of the linkage INDEX (negative: picked at random, the
index seeding rand_r(), as with a repeatable generator) from the forest
STATE, into *EX-DRAFT*."
  (unless (sf-repeatable-rand (ls-facts ls)) (error "A random generator that is not repeatable"))
  (if (minusp index)
      (ex-list-random state nil (ex-state-root state) (logand #xffffffff index))
      (ex-list-links state nil (ex-state-root state) index))
  (values))

(declaim (ftype (function (lisp-sentence fixnum) fixnum) ls-make-linkages))
(defun ls-make-linkages (ls found)
  "setup_linkages() and process_linkages() for LS's last count, which found
FOUND linkages: the forest (mk_parse_set), then the linkages, as many as
the linkage limit allows (picked at random when there are more, or when
the count overflowed), each made from the forest, named, given its path
through the word graph and its empty words removed, those whose words
follow no path rejected.  Keeps them in LS, and returns their number."
  (let* ((*ls* ls) (f (ls-facts ls)) (s (sb-sys:int-sap (ls-handle ls)))
         (pex (sb-sys:int-sap (+ (ls-handle ls) 8)))
         (nc (ls-null-count ls)) (n (ls-length ls))
         (state (make-ex-state :sent s :native t))
         (info (vector nc n (if (sf-islands-ok f) 1 0) (sf-regex-morphology f) (sf-generation f) 0))
         (made '()))
    (unless (and (zerop (sf-regex-morphology f)) (zerop (sf-generation f)))
      (error "A morphology or generation that C's linkages handle"))
    (setf (gethash (sb-sys:sap-int pex) *extraction-states*) state)
    (unwind-protect
         (let ((overflow (np-build-extraction pex (sb-sys:int-sap (ls-matcher-key ls)) (ls-count ls) nc)))
           (when (minusp overflow) (error "The forest failed"))
           (setf (ls-overflowed ls) (= overflow 1))
           (let* ((limit (sf-linkage-limit f)) (alloced (min found limit))
                  (pick-randomly (or (ls-overflowed ls) (> found limit)))
                  (maxtries (if pick-randomly (min (+ alloced +ls-max-tries+) found) alloced))
                  (gwords (kd-block-gwords (ls-parse-block ls)))
                  (tokens (gethash (td-id s) *token-sentences*))
                  (buffers (make-hash-table :test 'eql))
                  (in 0) (itry 0))
             (declare (type fixnum limit alloced maxtries in itry))
             (setf (ex-state-info state) info)
             (when (plusp alloced)
               (loop while (< itry maxtries) do
                 (let* ((index (if pick-randomly (- (1+ itry)) itry))
                        ;; C's link array of this slot: kept while its linkage is retried
                        (links (or (gethash in buffers)
                                   (setf (gethash in buffers)
                                         (let ((v (make-array (* 2 n))))
                                           (dotimes (i (length v) v) (setf (svref v i) (make-lk-link :left 0 :right 0)))))))
                        (draft (make-nl-draft (make-array n :initial-element nil) links)))
                   (let ((*ex-draft* draft)) (ls-extract ls state index))
                   (let ((chosen (nl-draft-chosen draft)) (count (nl-draft-count draft)))
                     (dotimes (i count)
                       (let ((link (svref links i)))
                         (setf (lk-link-name link) (nl-link-name state (lk-link-lc link) (lk-link-rc link)))))
                     (let ((path (let ((*nl-info* info)) (nl-sane-path s *options* tokens (car gwords) chosen links count))))
                       (when path
                         (multiple-value-bind (chosen count) (nl-remove-empty-words s chosen links count path)
                           (push (make-ls-linkage index chosen (map 'simple-vector #'copy-lk-link links) count path) made)
                           (remhash in buffers)
                           (incf in)
                           (when (>= in alloced) (return)))))))
                 (incf itry)))))
      (remhash (sb-sys:sap-int pex) *extraction-states*))
    (setf (ls-linkages ls) (coerce (nreverse made) 'simple-vector))
    (length (ls-linkages ls))))

;;; L-2.16d: the post-processing and the sorting

(declaim (ftype (function (ls-linkage) pd-result) ls-pd-read))
(defun ls-pd-read (l)
  "PD-READ-LINKAGE of a linkage of a sentence with no C sentence."
  (let* ((n (ls-linkage-count l)) (w (length (ls-linkage-chosen l)))
         (a (make-array n)) (b (make-array n)) (names (make-array n)))
    (dotimes (i n)
      (let ((link (svref (ls-linkage-links l) i)))
        (setf (aref a i) (lk-link-left link) (aref b i) (lk-link-right link) (aref names i) (lk-link-name link))))
    (make-pd-result :left a :right b :names names :graph (make-array w :initial-element nil)
                    :visited (make-array w :initial-element nil))))

(declaim (ftype (function (pd-state ls-linkage boolean) (values)) ls-post-process-domain))
(defun ls-post-process-domain (state l long)
  "POST-PROCESS-DOMAIN (do_post_process()) of the linkage L: the rules
checked, the domains built; the state's violation the first rule failed."
  (let ((r (ls-pd-read l)))
    (pd-refresh-seen state +null+)
    (when (and long (not (pd-state-pruned state))) (pd-prune-rules state +null+))
    (setf (pd-state-pruned state) t)
    (let ((bad (pd-first-failure state +null+ r 0 t)) (code 0))
      (if bad
          (setf code -1)
          (progn (pd-build-graph state r) (pd-build-domains state r) (pd-domain-forest r)
                 (loop for kind below 4 for rule = (pd-first-failure state +null+ r kind)
                       when rule do (setf bad rule code 1) (return))))
      (setf (pd-state-result state) r (pd-state-materialized state) nil)
      (when (= code -1) (incf (pd-state-global-firing state)))
      (when (= code 1) (incf (pd-state-local-firing state)))
      (setf (pd-state-violation state) (and bad (pd-rule-message bad)))))
  (values))

(declaim (ftype (function (ls-linkage) (values)) ls-score))
(defun ls-score (l)
  "linkage_score(): the unused words, the disjuncts' cost, the links' length."
  (let ((unused 0) (cost 0.0f0) (length 0))
    (declare (type fixnum unused length) (type single-float cost))
    (loop for d across (ls-linkage-chosen l)
          do (if (null d) (incf unused) (setf cost (+ cost (kd-d-cost d)))))
    (dotimes (i (ls-linkage-count l))
      (let ((link (svref (ls-linkage-links l) i)))
        (incf length (- (lk-link-right link) (lk-link-left link) 1))))
    (setf (ls-linkage-unused l) unused (ls-linkage-link-cost l) length (ls-linkage-cost l) cost))
  (values))

(declaim (ftype (function (ls-linkage pd-state boolean) (values)) ls-violation))
(defun ls-violation (l state timeout)
  "A violation of the linkage L: counted, with its message, the first one's."
  (incf (ls-linkage-violations l))
  (unless (ls-linkage-message l)
    (setf (ls-linkage-message l) (if timeout "Timeout during postprocessing" (pd-state-violation state))))
  (values))

(declaim (ftype (function (lisp-sentence) fixnum) ls-post-process))
(defun ls-post-process (ls)
  "post_process_linkages() of LS's linkages: the valid ones."
  (let* ((f (ls-facts ls)) (linkages (ls-linkages ls)) (n (length linkages)) (valid n) (processed 0) (in 0)
         (twopass (>= (ls-length ls) (sf-twopass-length f))))
    (declare (type fixnum n valid processed in))
    (unless (sf-postprocessor f)
      (setf (ls-post-processed ls) valid)
      (loop for l across linkages do (ls-score l))
      (return-from ls-post-process valid))
    (let ((state (or (ls-pp-state ls)
                     (setf (ls-pp-state ls) (make-pd-state :native t :sets (sf-pp-sets f) :rules (sf-pp-rules f)
                                                           :starters (sf-pp-starters f))))))
      (when twopass
        (dotimes (i n)
          (let ((l (svref linkages i)))
            (when (zerop (ls-linkage-violations l))
              (dotimes (k (ls-linkage-count l))
                (let ((name (lk-link-name (svref (ls-linkage-links l) k))))
                  (when name (setf (gethash name (pd-state-seen-names state)) t))))
              (when (and (= (mod i 512) 511) (ls-resources-exhausted-p ls)) (return))))))
      (loop while (< in n) do
        (let ((l (svref linkages in)))
          (when (zerop (ls-linkage-violations l))
            (ls-post-process-domain state l twopass)
            (when (pd-state-violation state) (decf valid) (ls-violation l state nil))
            (incf processed) (ls-score l)
            (when (and (= (mod in 512) 511) (ls-resources-exhausted-p ls)) (return))))
        (incf in))
      ;; C marks the current linkage too if the timer ended that iteration
      (loop for i from in below n for l = (svref linkages i)
            when (zerop (ls-linkage-violations l)) do (decf valid) (ls-violation l state t))
      (setf (ls-post-processed ls) processed)
      valid)))

(declaim (ftype (function (ls-linkage ls-linkage) fixnum) ls-compare))
(defun ls-compare (a b)
  "VDAL_compare_linkages() (COMPARE-POST-LINKAGES): fewer violations, fewer
unused words, a lower cost, shorter links, fewer words first; else the
links, their names, the chosen disjuncts and the connectors, B marked a
duplicate when they are all the same."
  (macrolet ((by (reader) `(let ((d (- (,reader a) (,reader b)))) (unless (zerop d) (return-from ls-compare d)))))
    (by ls-linkage-violations)
    (by ls-linkage-unused)
    (let ((d (coerce (- (ls-linkage-cost a) (ls-linkage-cost b)) 'double-float)))
      (when (> d 1.0d-6) (return-from ls-compare 1))
      (when (< d -1.0d-6) (return-from ls-compare -1)))
    (by ls-linkage-link-cost)
    (let ((d (- (length (ls-linkage-chosen a)) (length (ls-linkage-chosen b))))) (unless (zerop d) (return-from ls-compare d))))
  (when (plusp (ls-linkage-violations a)) (return-from ls-compare 0))
  (let ((la (ls-linkage-links a)) (lb (ls-linkage-links b)) (n (ls-linkage-count a)))
    (dotimes (i n)
      (let ((x (svref la i)) (y (svref lb i)))
        (let ((d (- (lk-link-left x) (lk-link-left y)))) (unless (zerop d) (return-from ls-compare d)))
        (let ((d (- (lk-link-right x) (lk-link-right y)))) (unless (zerop d) (return-from ls-compare d)))))
    (dotimes (i n)
      (let ((d (pd-string-compare (lk-link-name (svref la i)) (lk-link-name (svref lb i)))))
        (unless (zerop d) (return-from ls-compare d))))
    (loop for x across (ls-linkage-chosen a) for y across (ls-linkage-chosen b)
          do (cond ((null x) (when y (return-from ls-compare 1)))
                   ((null y) (return-from ls-compare -1))
                   ((eq x y))
                   (t (let ((d (pd-text-compare (kd-d-text x) (kd-d-text y))))
                        (unless (zerop d) (return-from ls-compare d))))))
    (dotimes (i n)
      (dotimes (dir 2)
        (let ((x (if (zerop dir) (lk-link-lc (svref la i)) (lk-link-rc (svref la i))))
              (y (if (zerop dir) (lk-link-lc (svref lb i)) (lk-link-rc (svref lb i)))))
          (unless (eq x y)
            (unless (= (pd-connector-desc x) (pd-connector-desc y))
              (return-from ls-compare (pd-text-compare (pd-connector-name x) (pd-connector-name y))))
            (let ((d (- (pd-connector-multi x) (pd-connector-multi y)))) (unless (zerop d) (return-from ls-compare d))))))))
  (setf (ls-linkage-dupe b) t)
  0)

(declaim (ftype (function (simple-vector function) simple-vector) ls-merge-sort))
(defun ls-merge-sort (v compare)
  "qsort() as glibc's merge sort does it (msort_with_tmp()): the first half
sorted, then the second, then merged, an element of the first half taken
while COMPARE of it and the second's is not positive.  The order is that
of C's sort, and so are the pairs compared (whose duplicates the
comparison marks).
The lengths of both halves are variables, and B's type is declared: SBCL
2.6.11 compiles the merge wrongly when its loops compute N - N1 themselves
(it stopped after one element; SBCL 2.2.9 does not), which sent nearly
every sentence back to C (tests/merge-sort-test.lisp)."
  (labels ((msort (b)
             (declare (type simple-vector b))
             (let ((n (length b)))
               (if (<= n 1)
                   b
                   (let* ((n1 (floor n 2)) (n2 (- n n1))
                          (b1 (msort (subseq b 0 n1))) (b2 (msort (subseq b n1)))
                          (out (make-array n)) (i 0) (j 0) (k 0))
                     (declare (type fixnum n1 n2 i j k))
                     (loop while (and (< i n1) (< j n2))
                           do (if (<= (the fixnum (funcall compare (svref b1 i) (svref b2 j))) 0)
                                  (progn (setf (svref out k) (svref b1 i)) (incf i))
                                  (progn (setf (svref out k) (svref b2 j)) (incf j)))
                              (incf k))
                     (loop while (< i n1) do (setf (svref out k) (svref b1 i)) (incf i) (incf k))
                     (loop while (< j n2) do (setf (svref out k) (svref b2 j)) (incf j) (incf k))
                     out)))))
    (msort v)))

(declaim (ftype (function (lisp-sentence) (values)) ls-sort))
(defun ls-sort (ls)
  "sort_linkages(): LS's linkages in order, best first, and those a
comparison found the same as another removed (deduplicate_linkages())
when the duplicates' mode asks for it."
  (let* ((f (ls-facts ls)) (linkages (ls-linkages ls)))
    (when (zerop (ls-found ls)) (return-from ls-sort (values)))
    (loop for l across linkages do (setf (ls-linkage-dupe l) nil))
    (let* ((sorted (ls-merge-sort linkages #'ls-compare)) (valid (ls-valid ls)) (mode (sf-dedup-mode f)))
      (setf (ls-linkages ls) sorted)
      (unless (or (= mode 0)
                  (and (minusp mode) (not (ls-overflowed ls)) (<= (ls-found ls) (sf-linkage-limit f)))
                  (< valid 2))
        (let ((kept '()) (duplicates 0))
          (loop for l across sorted for i from 0
                do (if (and (> i 0) (< i valid) (ls-linkage-dupe l)) (incf duplicates) (push l kept)))
          (when (>= duplicates valid) (error "All valid linkages marked as duplicates"))
          (setf (ls-linkages ls) (coerce (nreverse kept) 'simple-vector)
                (ls-valid ls) (- valid duplicates)
                (ls-post-processed ls) (- (ls-post-processed ls) duplicates))))))
  (values))

(declaim (ftype (function (ls-linkage) list) ls-sorted-form))
(defun ls-sorted-form (l)
  (list (ls-linkage-form (ls-linkage-chosen l) (ls-linkage-links l) (ls-linkage-count l) (ls-linkage-path l))
        (ls-linkage-violations l) (ls-linkage-unused l) (ls-linkage-link-cost l) (ls-linkage-cost l)
        (ls-linkage-dupe l) (ls-linkage-message l)))

(declaim (ftype (function (lisp-sentence fixnum fixnum) (values fixnum fixnum fixnum)) ls-classic-parse))
(defun ls-classic-parse (ls min-null max-null)
  "classic_parse() of LS, prepared (LS-PREPARE-PARSE), with null counts
from MIN-NULL to MAX-NULL, as LISP-CLASSIC-PARSE does for a C sentence:
the linkages counted, the valid ones and the null count it stopped at.
Its linkages are made (LS-MAKE-LINKAGES) and post-processed
(LS-POST-PROCESS), and sorted at the end (LS-SORT)."
  (let* ((*ls* ls) (f (ls-facts ls)) (s (sb-sys:int-sap (ls-handle ls)))
         (key (sb-sys:int-sap (+ (ls-handle ls) 6)))
         (hook *parse-loop-hook*)
         (current-prune-level -1) (needed-prune-level min-null) (more-pruning-possible nil)
         (n-words (ls-length ls))
         (max-null-count (min max-null n-words))
         (one-step-parse (/= min-null max-null-count))
         (max-prune-level max-null-count)
         (optimize-pruning t) (pruning-alive t) (matcher nil) (found 0) (valid 0)
         (nl min-null))
    (declare (type fixnum current-prune-level needed-prune-level n-words max-null-count max-prune-level found valid nl))
    (when (sf-islands-ok f) (setf optimize-pruning nil))
    (when (< n-words (sf-min-len-multi-pruning f)) (setf optimize-pruning nil))
    (unless optimize-pruning
      (if (zerop min-null)
          (setf max-prune-level 0)
          (setf needed-prune-level +cp-max-sentence+ one-step-parse nil)))
    (when hook (funcall hook s :begin min-null max-null))
    (ls-build ls)
    ;; keep the disjuncts for a parse with a higher null count
    (when one-step-parse (kd-snapshot (ls-pruning-block ls)))
    (block cleanup
      (loop while (<= nl max-null-count)
            do (block iteration
                 (setf (ls-null-count ls) nl found 0 valid 0
                       (ls-found ls) 0 (ls-valid ls) 0 (ls-post-processed ls) 0 (ls-overflowed ls) nil)
                 (when (> needed-prune-level current-prune-level)
                   (setf current-prune-level needed-prune-level)
                   (if (< needed-prune-level max-prune-level)
                       (incf needed-prune-level)
                       (setf needed-prune-level +cp-max-sentence+))
                   (when more-pruning-possible (kd-restore (ls-pruning-block ls)))
                   (setf more-pruning-possible (and one-step-parse (/= current-prune-level +cp-max-sentence+)))
                   (multiple-value-bind (expected ncu) (ls-prune ls current-prune-level)
                     (declare (type fixnum expected))
                     (when ncu
                       (setf (ls-ncu ls) ncu)
                       (when hook (funcall hook s :ncu ncu nil)))
                     (when hook (funcall hook s :pruned current-prune-level expected))
                     (when (> expected nl)
                       (setf nl (1- expected))
                       ;; with all words null there is no linkage
                       (when (= nl (1- n-words)) (decf nl))
                       (return-from iteration))))
                 (when pruning-alive
                   (ls-pack-parse ls)
                   ;; no more pruning: its block is not needed any more
                   (unless more-pruning-possible (setf pruning-alive nil))
                   (when hook (funcall hook s :packed nl (ls-parse-block ls)))
                   (setf matcher (np-build-matcher key s key) (ls-matcher-key ls) (sb-sys:sap-int key))
                   (when (ls-resources-exhausted-p ls) (return-from cleanup)))
                 (setf (ls-linkages ls) #()
                       found (ls-count-linkages key matcher))
                 (when hook (funcall hook s :counted nl found))
                 (setf (ls-found ls) found)
                 ;; a timeout leaves a partial count: none
                 (when (ls-resources-exhausted-p ls) (setf found 0 (ls-found ls) 0) (return-from cleanup))
                 (when (plusp found)
                   (ls-make-linkages ls found)
                   (when hook
                     (funcall hook s :linkages (length (ls-linkages ls))
                              (map 'list (lambda (l) (ls-linkage-form (ls-linkage-chosen l) (ls-linkage-links l)
                                                                      (ls-linkage-count l) (ls-linkage-path l)))
                                   (ls-linkages ls))))
                   (setf valid (ls-post-process ls) (ls-valid ls) valid)
                   (when hook (funcall hook s :valid nl valid))
                   (when (ls-resources-exhausted-p ls)
                     (setf found 0 valid 0 (ls-found ls) 0 (ls-valid ls) 0 (ls-post-processed ls) 0)
                     (return-from cleanup))
                   ;; the first null count with a valid linkage ends the loop
                   (when (plusp valid) (return))))
               (incf nl))
      (ls-sort ls)
      (when hook
        (funcall hook s :sorted (ls-valid ls)
                 (and (plusp (ls-found ls)) (map 'list #'ls-sorted-form (ls-linkages ls))))))
    (values (ls-found ls) (ls-valid ls) (ls-null-count ls))))

;;; L-2.16e: the result

(declaim (ftype (function (lisp-sentence ls-linkage) (values simple-vector simple-vector ls-linkage boolean)) ls-display))
(defun ls-display (ls l)
  "compute_chosen_words() (NL-DISPLAY) for the linkage L of LS: the words
shown, the display path (words of the graph; null morphemes joined into
a new one), and the linkage as shown (its chosen disjuncts and links
renumbered, the inner words of null blocks dropped), and whether the
sentence is long (is_sent_long)."
  (let* ((f (ls-facts ls)) (infix (sf-display-infix f)) (display-morphology (sf-display-morphology f))
         (chosen (ls-linkage-chosen l)) (path (ls-linkage-path l)) (n (length chosen))
         (tokens (gethash (ls-handle ls) *token-sentences*))
         (root (svref (td-sentence-words tokens) 0))
         (words (make-array n :initial-element nil)) (display '())
         (nb-start -1) (nbsize 0))
    (declare (type fixnum infix n nb-start nbsize))
    (when (or (sf-remove-zzz f) (and (/= 0 infix) (not display-morphology)) (/= n (length path)))
      (error "Displayed words that C makes"))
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
                (when (and (not at-end) (null (svref chosen (1+ i)))
                           (eq (= (nl-type w) +nl-mt-punc+) (= (nl-type nw) +nl-mt-punc+)))
                  (return-from word))
                (cond ((= nbsize 1)
                       (setf text (nl-unmarked (td-word-text w) (nl-type w) infix))
                       (push w display))
                      ((and (eq (td-word-alternative (svref path nb-start)) (svref path nb-start)) at-end)
                       (setf text (td-word-text sw))
                       (push sw display))
                      (t
                       ;; wordgraph_null_join(): a new node from the first
                       ;; word's start to the last's end
                       (let* ((start (- i nbsize -1))
                              (joined (apply #'concatenate 'string
                                             (loop for k from start to i
                                                   collect (nl-unmarked (td-word-text (svref path k))
                                                                        (nl-type (svref path k)) infix))))
                              (fields (copy-seq (td-word-fields (svref path start)))))
                         (setf (svref fields 7) (svref (td-word-fields (svref path start)) 7)
                               (svref fields 8) (svref (td-word-fields (svref path i)) 8))
                         (push (make-td-word :text joined :label "NJ" :fields fields) display)
                         (setf text joined))))
                (setf nb-start -1 nbsize 0)
                (unless (= (nl-type w) +nl-mt-wall+)
                  (setf text (concatenate 'string "[" text "]"))))
              (let* ((tx (kd-d-text cdj)) (sm (nl-subscript tx)))
                (declare (type simple-string tx))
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
    (let ((remap (make-array n :element-type 'fixnum)) (kept-words '()) (kept-chosen '()) (j 0)
          (links (map 'simple-vector #'copy-lk-link (ls-linkage-links l))))
      (declare (type fixnum j))
      (dotimes (i n)
        (if (svref words i)
            (progn (push (svref words i) kept-words) (push (svref chosen i) kept-chosen)
                   (setf (aref remap i) j) (incf j))
            (setf (aref remap i) -1)))
      (let ((count (nl-remap-links links (ls-linkage-count l) remap)))
        (values (coerce (nreverse kept-words) 'simple-vector)
                (coerce (nreverse display) 'simple-vector)
                (make-ls-linkage (ls-linkage-index l) (coerce (nreverse kept-chosen) 'simple-vector)
                                 links count path)
                (>= j (sf-twopass-length f)))))))

(declaim (ftype (function (lisp-sentence simple-vector ls-linkage boolean) (or null simple-string)) ls-tree-text))
(defun ls-tree-text (ls words shown long)
  "linkage_print_constituent_tree(l, 1) (NATIVE-TREE-TEXT) of the linkage
SHOWN, whose displayed words are WORDS: its domains under the constituent
knowledge, then the phrases; NIL with no constituent knowledge."
  (let ((f (ls-facts ls)))
    (unless (sf-ct-rules f) (return-from ls-tree-text nil))
    (let* ((state (or (ls-ct-state ls)
                      (setf (ls-ct-state ls) (make-pd-state :native t :sets (sf-ct-sets f) :rules (sf-ct-rules f)
                                                            :starters (sf-ct-starters f)))))
           (key (sb-sys:int-sap (+ (ls-handle ls) 10)))
           (nw (length words)) (nl (ls-linkage-count shown)) (links (ls-linkage-links shown))
           (ctx (make-ct-context
                 :words (map 'vector (lambda (w)
                                       (let ((octets (sb-ext:string-to-octets w :external-format :utf-8)))
                                         (map 'simple-string #'code-char (subseq octets 0 (min 1023 (length octets))))))
                             words)
                 :left (map 'vector (lambda (i) (lk-link-left (svref links i))) (loop for i below nl collect i))
                 :right (map 'vector (lambda (i) (lk-link-right (svref links i))) (loop for i below nl collect i))
                 :labels (map 'vector (lambda (i) (let ((name (lk-link-name (svref links i))))
                                                    (and name (map 'string #'code-char
                                                                   (sb-ext:string-to-octets name :external-format :utf-8)))))
                              (loop for i below nl collect i))
                 :types (make-array nw :initial-element nil)
                 :phrases (make-array 0 :adjustable t :fill-pointer 0) :capacity (+ nw nl))))
      (ls-post-process-domain state shown long)
      (setf (gethash (sb-sys:sap-int key) *post-process-states*) state)
      (unwind-protect
           (progn
             (ct-word-types ctx)
             (ct-read-domains ctx key)
             (dolist (case '(("SBAR" "S" "S" :opener) ("PP" "S" "S" :ppopen) ("S" "S" "S" :partopen)
                             ("VP" "S" "NP" :s) ("SBAR" "NP" "NP" :relative) ("VP" "NP" "NP" :modifier)
                             ("PP" "NP" "NP" :modifier) ("NP" "NP" "NP" :appos) ("NP" "SINV" "VP" :inversion)))
               (apply #'ct-complements ctx case))
             (ct-subordinates ctx) (ct-repair-nesting ctx) (ct-merge ctx) (ct-final-fixes ctx)
             (let ((root (ct-parse-flat (ct-flat-output ctx))))
               (ct-assign-spans root 0)
               (let ((text (ct-print-tree root t)))
                 (sb-ext:octets-to-string (map '(vector (unsigned-byte 8)) #'char-code text) :external-format :utf-8))))
        ;; post_process_clear()
        (setf (pd-state-result state) nil (pd-state-materialized state) nil)
        (remhash (sb-sys:sap-int key) *post-process-states*)))))

(declaim (ftype (function (lisp-sentence fixnum fixnum boolean) result) ls-result))
(defun ls-result (ls linkages null-count timed-out)
  "The RESULT of LS's best linkage (LINKAGE-RESULT): its words, their
spans (characters), its links and its constituent tree."
  (let* ((*ls* ls) (text (ls-text ls)) (n (length text))
         (chars (make-array (1+ (* 4 n)) :element-type 'fixnum :initial-element -1)))
    ;; the characters before each byte offset that starts one
    (let ((b 0))
      (declare (type fixnum b))
      (dotimes (i n)
        (setf (aref chars b) i)
        (incf b (char-bytes (char text i))))
      (setf (aref chars b) n))
    (when (zerop (ls-post-processed ls)) (error "linkgram: linkage_create failed on ~S" text))
    (multiple-value-bind (words display shown long) (ls-display ls (svref (ls-linkages ls) 0))
      (let* ((spans (map 'simple-vector
                         (lambda (g)
                           (let* ((start (svref (td-word-fields g) 7)) (end (svref (td-word-fields g) 8))
                                  (a (if (<= 0 start (* 4 n)) (aref chars start) -1))
                                  (b (if (<= 0 end (* 4 n)) (aref chars end) -1)))
                             (and (<= 0 a b n) (< a b) (cons a b))))
                         display))
             (links (loop for i below (ls-linkage-count shown)
                          collect (let ((link (svref (ls-linkage-links shown) i)))
                                    (make-link (coerce (lk-link-name link) 'simple-string)
                                               (lk-link-left link) (lk-link-right link)))))
             (tree-text (ls-tree-text ls words shown long)))
        (unless tree-text (error "Post-processing failed while building the constituent tree"))
        (make-result text linkages timed-out (map 'simple-vector (lambda (w) (coerce w 'simple-string)) words)
                     spans null-count links (read-tree tree-text))))))

(declaim (ftype (function (lisp-sentence fixnum fixnum) fixnum) ls-parse-once))
(defun ls-parse-once (ls min-null max-null)
  "sentence_parse() of LS, split, with null counts from MIN-NULL to
MAX-NULL: the valid linkages, or a negative code."
  (let ((code (ls-prepare-parse ls)))
    (if (minusp code)
        code
        (progn (ls-classic-parse ls min-null max-null) (ls-valid ls)))))

(defvar *lisp-sentence-errors* nil "Errors of parses with no C sentence (then made by C).")

(declaim (ftype (function (string boolean boolean) (or null result)) ls-parse))
(defun ls-parse (text partial diagnostics)
  "PARSE of TEXT with no C sentence (L-2.16e), as PARSE does it through C:
NIL when this sentence is C's to parse."
  (let* ((ls (make-ls text)) (s (sb-sys:int-sap (ls-handle ls))) (f (ls-facts ls)))
    ;; max_disjuncts trims the disjuncts at random, with C's generator; a
    ;; post-processing or constituent knowledge in C is C's to use
    (unless (and (zerop (sf-max-disjuncts f))
                 (not (member :c (list (sf-pp-sets f) (sf-pp-rules f) (sf-pp-starters f)
                                       (sf-ct-sets f) (sf-ct-rules f) (sf-ct-starters f)))))
      (return-from ls-parse nil))
    (unwind-protect
         (handler-case
             (let ((code (ls-split ls)))
               (when (= code -3) (return-from ls-parse nil))
               (let* ((n (if (minusp code) -1 (ls-parse-once ls (sf-min-null-count f) (sf-max-null-count f))))
                      (timed-out (ls-timer-expired ls))
                      (r (cond ((plusp n) (ls-result ls n 0 timed-out))
                               ((or (not partial) (minusp n))
                                (make-result (coerce text 'simple-string) 0 timed-out #() #() 0 '() nil))
                               (t (let ((m (ls-parse-once ls (sf-min-null-count f) 1000)))
                                    (if (plusp m)
                                        (ls-result ls 0 (ls-null-count ls) (or timed-out (ls-timer-expired ls)))
                                        (make-result (coerce text 'simple-string) 0 (or timed-out (ls-timer-expired ls))
                                                     #() #() 0 '() nil)))))))
                 (when diagnostics
                   (let ((*ls* ls)) (setf (result-diagnostics r) (sentence-diagnostics s r n))))
                 r))
           (error (e)
             (push (cons text (princ-to-string e)) *lisp-sentence-errors*)
             nil))
      (ls-release s))))

;;; The records as data, to compare a split with C's

(declaim (ftype (function (simple-vector) list) ls-block-form))
(defun ls-block-form (heads)
  "A block of disjuncts (its words' first disjuncts, HEADS) as a list: for
each word, its disjuncts in order, each with its word, cost, word origins
(their numbers), and its connectors on each side (descriptor, fields and
word origins)."
  (labels ((origins (v) (and v (map 'list (lambda (w) (if (td-word-p w) (td-word-number w) w)) v)))
           (connectors (c) (loop while c
                                 collect (list (and (kd-c-desc c) (condesc-string (kd-c-desc c)))
                                               (coerce (kd-c-fields c) 'list) (origins (kd-c-origins c)))
                                 do (setf c (kd-c-next c)))))
    (loop for head across heads
          collect (loop for d = head then (kd-d-next d) while d
                        collect (list (kd-d-text d) (kd-d-cost d) (origins (kd-d-origins d))
                                      (connectors (kd-d-left d)) (connectors (kd-d-right d)))))))

(declaim (ftype (function (t) t) ls-text-form))
(defun ls-text-form (x)
  (if (typep x 'sb-sys:system-area-pointer) (if (null-sap x) nil (c-string x)) x))

(declaim (ftype (function ((or null nd-expression)) list) ls-expression-form))
(defun ls-expression-form (e)
  "An expression record as a list: its fields, its connector's descriptor
(number and name) and its operands."
  (when e
    (let ((d (nd-expression-descriptor e)))
      (list (nd-expression-type e) (nd-expression-position e) (nd-expression-tag e) (nd-expression-id e)
            (nd-expression-far e) (nd-expression-cost e)
            (and d (list (condesc-con-num d) (condesc-string d)))
            (loop for c = (nd-expression-first e) then (nd-expression-next c) while c
                  collect (ls-expression-form c))))))

(declaim (ftype (function (td-sentence) list) ls-records-form))
(defun ls-records-form (state)
  "A sentence's records as a list: its words (references between words as
their numbers), then its slots with their X nodes."
  (let* ((words (td-sentence-words state)) (index (make-hash-table :test 'eq)))
    (loop for w across words for i from 0 do (setf (gethash w index) i))
    (labels ((ref (w) (if (td-word-p w) (gethash w index) w))
             (refs (v) (and v (map 'list #'ref v))))
      (list
       (loop for w across words
             collect (list (ls-text-form (td-word-text w)) (ls-text-form (td-word-label w))
                           (ls-text-form (td-word-regex w)) (td-word-number w)
                           (coerce (td-word-fields w) 'list) (ref (td-word-parent w)) (ref (td-word-alternative w))
                           (map 'list (lambda (l) (if (vectorp l) (refs l) l)) (td-word-lists w))))
       (loop for slot across (td-sentence-slots state)
             collect (list (ls-text-form (td-slot-unsplit slot)) (td-slot-optional slot)
                           (and (td-slot-alternatives slot) (map 'list #'ls-text-form (td-slot-alternatives slot)))
                           (refs (td-slot-words slot))
                           (loop for x = (td-slot-expressions slot) then (td-x-next x) while x
                                 collect (list (ls-text-form (td-x-text x)) (ref (td-x-word x))
                                               (ls-expression-form (td-x-expression x))))))))))

(declaim (ftype (function (string) (values fixnum list)) c-split-form))
(defun c-split-form (text)
  "C's split of TEXT (sentence_split(), the C sentence driving the Lisp
phases): its code and its records as LS-RECORDS-FORM gives them."
  (let ((s (%sentence-create text *dictionary*)))
    (when (null-sap s) (error "linkgram: sentence_create failed"))
    (unwind-protect
         (let* ((code (%sentence-split s *options*))
                (state (gethash (td-id s) *token-sentences*)))
           (values code (and (zerop code) state (ls-records-form state))))
      (%sentence-delete s))))
