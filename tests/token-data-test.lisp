;;;; L-2.14j: C/native token graphs, slots, affixes and dialect data.
;;;; Run from ~/linkgram: make && sbcl --script tests/token-data-test.lisp
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
;; L-2.16e: this test checks the parse that a C sentence drives (the
;; components through C's entry points), not PARSE's sentence with no C
;; sentence (tests/lisp-sentence-test.lisp)
(setf *lisp-sentence-parse* nil)
(defsap %td-split "sentence_split" sb-alien:int (s :sap) (o :sap))
(defsap %td-delete-dict "dictionary_delete" sb-alien:void (d :sap))
(defsap %td-delete-options "parse_options_delete" sb-alien:void (o :sap))
(defsap %td-dump "lg_tok_dump" sb-sys:system-area-pointer (s :sap))
(defsap %td-free-dump "lg_tok_dump_free" sb-alien:void (p :sap))
(defsap %td-setup "lg_md_setup_view" sb-alien:int (d :sap) (o :sap))
(defsap %td-set-conf "parse_options_set_dialect" sb-alien:void (o :sap) (conf utf8))
(defsap %td-records "lg_md_records" sb-alien:unsigned-int (d :sap) (k sb-alien:int))
(defsap %td-cost-reader "lg_md_cost_value" sb-alien:single-float (o :sap) (i sb-alien:unsigned-int))
(defsap %td-create-bytes "sentence_create" sb-sys:system-area-pointer (text :sap) (d :sap))
(defvar *td-checks* 0)
(defun td-check (ok message) (incf *td-checks*) (unless ok (error "Native token data: ~A" message)))
(defun td-dump (s)
  (let ((p (%td-dump s))) (unwind-protect (c-string p) (%td-free-dump p))))
(defun td-split-dump (d o text)
  (let ((s (%sentence-create text d)))
    (unwind-protect (let ((code (%td-split s o))) (list code (td-dump s))) (%sentence-delete s))))
(defun td-parse-signature (d o text)
  (let ((*dictionary* d) (*options* o))
    (let ((r (parse text :partial t :diagnostics t)))
      (td-check (not (result-timed-out r)) (list :timeout text))
      (list (result-linkages r) (result-null-count r) (coerce (result-words r) 'list) (result-tree r)
            (mapcar (lambda (l) (list (link-label l) (link-left l) (link-right l))) (result-links r))
            (result-diagnostics r)))))
(defun td-probe-lifetime ()
  (let ((*lisp-storage* t))
    (open-dictionary)
    (let* ((d *dictionary*) (o *options*) (s +null+) (state (td-state d)) (weak nil))
      (unwind-protect
          (progn
            (dotimes (k 3) (td-check (zerop (%td-records d k)) "Original C affix/tag/dialect tables released at import"))
            (td-check (and (td-affix-p (td-dictionary-affix state)) (plusp (length (td-dictionary-tags state)))) "Native dictionary data present")
            (setf s (%sentence-create "John didn't see (a mouse)." d))
            (td-check (zerop (%td-split s o)) "Ownership fixture split")
            (td-check (= 1 (%nt-native s)) "Native graph and slots selected")
            (td-check (zerop (%md-has-cost o)) "No retained C dialect cost array")
            (let* ((tokens (gethash (td-id s) *token-sentences*))
                   (cost (gethash (td-id o) *dialect-options*)))
              (dolist (object (list state (td-dictionary-tags state) (td-dictionary-affix state)
                                    (td-dictionary-dialect state) tokens (td-sentence-words tokens)
                                    (td-sentence-slots tokens) (aref (td-sentence-words tokens) 1)
                                    cost (td-cost-costs cost) (td-cost-conf cost)))
                (push (sb-ext:make-weak-pointer object) weak))
              (let ((before (td-dump s)))
                (sb-ext:gc :full t)
                (td-check (string= before (td-dump s)) "C graph view survives moving collection")
                (td-check (= 1 (%nt-refresh s)) "Graph and slot views rebuilt from native objects")
                (td-check (string= before (td-dump s)) "Every graph field, hierarchy, slot and expression survives reconstruction")))
            weak)
        (unless (null-sap s) (%sentence-delete s))
        (%td-delete-dict d) (%td-delete-options o)
        (setf *dictionary* nil *options* nil)))))
(let ((weak (td-probe-lifetime)))
  (collect-retired-objects)
  (td-check (every (lambda (p) (null (sb-ext:weak-pointer-value p))) weak) "Native graph cycles, slots, affixes, dialects and cost vectors collected"))
(td-check (zerop (hash-table-count *token-dictionaries*)) "Dictionary metadata registry empty")
(td-check (zerop (hash-table-count *token-sentences*)) "Sentence graph registry empty")
(td-check (zerop (hash-table-count *dialect-options*)) "Option cost registry empty")
(let ((c +null+) (n +null+) (co +null+) (no +null+))
  (unwind-protect
      (progn
        (let ((*lisp-storage* nil)) (open-dictionary) (setf c *dictionary* co *options*))
        (let ((*lisp-storage* t)) (open-dictionary) (setf n *dictionary* no *options*))
        ;; The expected graphs come from unmodified C storage, independently
        ;; of which translated algorithms are used to construct them.
        (dolist (text '("" "The cats ran." "John didn't see (a mouse)." "The café serves coffee."
                        "\"T\" this is a flattening test" "The 12ft pole weighs 7gram."
                        "John's dogs can't run..." "A (very) small [test]." "Who saw whom?"
                        "The man who came and the woman who left saw the cats and dogs."
                        "These tools helps me write." "Glorp sings."))
          (td-check (equal (td-split-dump c co text) (td-split-dump n no text)) (list :canonical-tokenization text))
          (td-check (equal (td-parse-signature c co text) (td-parse-signature n no text)) (list :parse text)))
        (with-open-file (in (merge-pathnames "tests/token-sentences.txt" *root*) :external-format :utf-8)
          (loop for text = (read-line in nil nil) for i from 0 while text do
            (td-check (equal (td-split-dump c co text) (td-split-dump n no text)) (list :corpus-tokenization i))))
        (dolist (conf '("" "headline" "no-headline" "headline:0.5" "bad-spelling:99"))
          (%td-set-conf co conf) (%td-set-conf no conf)
          (td-check (= (%td-setup c co) (%td-setup n no) 1) (list :dialect-setup conf))
          (td-check (zerop (%md-has-cost no)) "Dialect option costs stay native")
          (loop for i from 1 to (%md-tag-count c) do
            (td-check (= (sb-kernel:single-float-bits (%td-cost-reader co i))
                         (sb-kernel:single-float-bits (%td-cost-reader no i))) (list :dialect-cost conf i)))
          (dolist (text '("The cat sleeps." "The café serves coffee." "Cats run."))
            (td-check (equal (td-parse-signature c co text) (td-parse-signature n no text)) (list :dialect-parse conf text))))
        (%td-set-conf co "") (%td-set-conf no "")
;; Malformed UTF-8 keeps the original raw-byte backend, including
;; its return code and byte-for-byte output. It is selected before
;; native graph ownership begins, rather than after a failed import.
(let* ((bytes #(65 32 98 97 100 32 255 254 32 119 111 114 100 46 0))
       (buf (sb-alien:make-alien (sb-alien:unsigned 8) (length bytes))))
  (unwind-protect
      (progn
        (dotimes (i (length bytes)) (setf (sb-alien:deref buf i) (aref bytes i)))
        (let ((results nil))
          (dolist (pair (list (cons c co) (cons n no)))
            (let ((s (%td-create-bytes (sb-alien:alien-sap buf) (car pair))))
              (unwind-protect
                  (let* ((code (%td-split s (cdr pair))) (p (%td-dump s)))
                    (push (unwind-protect (list code (sb-alien::c-string-to-string p :latin-1 'character)) (%td-free-dump p)) results)
                    (td-check (zerop (%nt-native s)) "Raw-byte input selects C graph storage"))
                (%sentence-delete s))))
          (td-check (equal (first results) (second results)) "Malformed UTF-8 preserves original C behavior")))
    (sb-alien:free-alien buf)))
        ;; Native affix strings drive the next C view; string case matters.
        (let* ((meta (td-state n)) (affix (td-dictionary-affix meta))
               (class (aref (td-affix-classes affix) 7)) (old (td-class-strings class))
               (a (td-affix-pointer affix)) (patterns (progn (%ap-views-now n) (count-if #'identity *patterns*))))
          (unwind-protect
              (dolist (value '("tdQuote" "TDQUOTE"))
                (setf (td-class-strings class) (vector value))
                (td-check (= 1 (td-publish-metadata n)) "Changed affix metadata published")
                (td-check (string= value (%md-af-string a 7 0)) "C consumer reads native affix string with exact case")
                (td-check (= patterns (count-if #'identity *patterns*)) "Affix refresh releases old compiled patterns"))
            (setf (td-class-strings class) old) (td-publish-metadata n)))
;; Fail in the middle of constructing a class regex view. The next
;; boundary must clear its partially filled arrays and rebuild safely.
(let* ((class (aref (td-affix-classes (td-dictionary-affix (td-state n))) 7))
       (old (td-class-strings class)) (saved (symbol-function 'td-export-regex))
       (*token-data-errors* nil) (ran nil))
  (unwind-protect
      (progn
        (setf (td-class-strings class) (vector "partial-view-test"))
        (setf (symbol-function 'td-export-regex)
              (lambda (&rest args) (apply saved args) (setf ran t) (error "Injected partial regex view failure")))
        ;; L-2.17d: C's copy of the patterns is made when C reads them
        (td-check (= 1 (td-publish-metadata n)) "Changed affix metadata to be copied")
        (td-check (zerop (%ap-views-now n)) "Partial metadata publication is an error")
        (td-check (zerop (%md-af-count (td-affix-pointer (td-dictionary-affix (td-state n))) 7 0))
                  "C is left with empty affix classes")
        (td-check ran "Failure occurred after an actual C regex allocation"))
    (setf (symbol-function 'td-export-regex) saved (td-class-strings class) old)
    (td-check (= 1 (td-publish-metadata n)) "Affix metadata to be copied again")
    (td-check (= 1 (%ap-views-now n)) "Partial regex arrays cleared and rebuilt")))
        ;; Native cost edits and native option configuration are authoritative.
        (td-check (= 1 (%td-setup n no)) "Native costs prepared")
        (let* ((data (gethash (td-id no) *dialect-options*)) (vector (td-cost-costs data)) (old (aref vector 0)))
          (unwind-protect
              (progn
                (setf (aref vector 0) 0.375f0)
                (td-check (= 0.375f0 (%td-cost-reader no 1)) "Cost reader sees native vector edit")
                (td-check (= 1 (%td-setup n no)) "Native edited costs survive setup cache")
                (td-check (= 0.375f0 (%td-cost-reader no 1)) "Cached cost view is generated from native vector")
                (let ((other (%options-create)))
                  (unwind-protect
                      (progn
                        (%td-set-conf other "headline")
                        (td-check (= 1 (%td-setup n other)) "Second option set prepared independently")
                        (td-check (= 1 (%td-setup n no)) "First native cost table restored after other options")
                        (td-check (= 0.375f0 (%td-cost-reader no 1)) "Alternating options preserve authoritative native costs"))
                    (%td-delete-options other))))
            (setf (aref (td-cost-costs (gethash (td-id no) *dialect-options*)) 0) old)))
        (let ((data (gethash (td-id no) *dialect-options*)))
          (setf (td-cost-conf data) "headline")
          (td-check (= 1 (%td-setup n no)) "Native option configuration recomputed")
          (td-check (string= "headline" (%md-conf no)) "C configuration is a native-owned value's view"))
        (%td-set-conf no "")
        ;; Mutate graph/slot values and a slot expression before parser use.
        (let ((s (%sentence-create "The cats ran." n)))
          (unwind-protect
              (progn
                (td-check (zerop (%td-split s no)) "Mutation sentence split")
                (let* ((data (gethash (td-id s) *token-sentences*))
                       (word (aref (td-sentence-words data) 1))
                       (slot (aref (td-sentence-slots data) 1)) (before (td-dump s))
                       (label (td-word-label word)) (optional (td-slot-optional slot)))
                  (setf (td-word-label word) "native-token-label" (td-slot-optional slot) (if (zerop optional) 1 0))
                  (td-check (= 1 (%nt-refresh s)) "Mutated native tokens exported")
                  (td-check (search "native-token-label" (td-dump s)) "Graph label change reaches C reader")
                  (td-check (= (td-slot-optional slot) (%nt-optional s 1)) "Slot optional flag reaches C reader")
                  (setf (td-word-label word) label (td-slot-optional slot) optional)
                  (td-check (= 1 (%nt-refresh s)) "Native tokens restored")
                  (td-check (string= before (td-dump s)) "Restored canonical token result matches exactly")
(let ((*token-data-errors* nil))
  (unwind-protect
      (progn
        (setf (td-word-label word) 42)
        ;; L-2.15g: the words' copies made at once ...
        (let ((*lisp-word-copies* nil))
          (td-check (zerop (%nt-refresh s)) "Partial token-view write rejected")
          (td-check (minusp (%sentence-parse s no)) "Parser rejects incomplete token views"))
        ;; ... or when a C reader asks for them
        (td-check (= 1 (%nt-refresh s)) "Lazy token view: the slots exported")
        (td-check (zerop (%nt-word-views-now s)) "Lazy word-view write rejected"))
    (setf (td-word-label word) label)
    (td-check (= 1 (%nt-refresh s)) "Partial graph views cleared and rebuilt"))
  (td-check (string= before (td-dump s)) "Repaired token view matches original result"))
                  (let ((wall (aref (td-sentence-slots data) 0)))
                    (setf (td-x-expression (td-slot-expressions wall))
                          (make-nd-expression :type 2 :position 0 :tag 0 :id 0 :far 0 :cost 0.0f0))
                    (td-check (= 1 (%nt-refresh s)) "Changed slot expression exported")
                    (td-check (zerop (%sentence-parse s no)) "Native slot expression edit changes actual parser result"))))
            (%sentence-delete s)))
        ;; Fail after native import and after view writes; never retry
        ;; the failed result through C, and release the canonical graph on close.
        (dolist (name '(td-import-tokens td-publish-tokens))
          (let ((saved (symbol-function name)) (*token-data-errors* nil))
            (unwind-protect
                (progn
                  (setf (symbol-function name) (lambda (s) (funcall saved s) (error "Injected tokenizer data failure")))
                  (let ((s (%sentence-create "The cats ran." n)))
                    (unwind-protect (td-check (minusp (%td-split s no)) (list :failed-native-token-stage name)) (%sentence-delete s)))
                  (td-check (zerop (hash-table-count *token-sentences*)) "Failed token stage releases native graph"))
              (setf (symbol-function name) saved))))
        (dolist (name '(td-publish-metadata td-transfer-costs td-read-cost))
          (let ((saved (symbol-function name)) (*token-data-errors* nil))
            (unwind-protect
                (progn
                  (setf (symbol-function name) (lambda (&rest args) (apply saved args) (error "Injected metadata boundary failure")))
                  (td-check (minusp (first (td-split-dump n no "teh cat sleeps."))) (list :failed-metadata-stage name))
                  (td-check (zerop (%md-has-cost no)) "Failed metadata boundary retains no C cost view"))
              (setf (symbol-function name) saved))))
        (td-check (equal (td-parse-signature c co "The cats ran.") (td-parse-signature n no "The cats ran.")) "Parsing recovers after injected failures"))
    (unless (null-sap c) (%td-delete-dict c) (%td-delete-options co))
    (unless (null-sap n) (%td-delete-dict n) (%td-delete-options no))
    (setf *dictionary* nil *options* nil)))
(td-check (zerop (hash-table-count *token-dictionaries*)) "All native dictionary metadata released")
(td-check (zerop (hash-table-count *token-sentences*)) "All native tokenizer graphs released")
(td-check (zerop (hash-table-count *dialect-options*)) "All native option data released")
(td-check (null *token-data-errors*) "No unexpected native data errors")
(format t "PASS token-data: ~D checks; C/native graphs, slots, affixes, dialects, GC, mutation and failures~%" *td-checks*)
