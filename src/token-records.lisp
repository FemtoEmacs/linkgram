;;;; Copyright (c) 2004 Daniel Sleator, Davy Temperley and John Lafferty.
;;;; Copyright (c) 2009, 2012-2014 Linas Vepstas; 2014 Amir Plivatsky.
;;;; Translation under LGPL 2.1; see COPYING and the original C notices.
;;;; L-2.15f: the tokenizer's words made as Lisp records.
;;;;
;;;; A sentence's words (Gwords: the sentence words, the alternatives the
;;;; tokenizer splits them into, the edges between them) and its slots (the
;;;; flattened word array, each slot's words, alternatives and X nodes)
;;;; were C objects built by the Lisp tokenizer (src/tokenize.lisp,
;;;; src/wordgraph.lisp, src/lookup-exprs.lisp) through C calls, which the
;;;; tokenizer's import then read back into Lisp records (TD-WORD, TD-SLOT,
;;;; TD-X; src/token-data.lisp) before giving C copies of them again.  Now
;;;; the tokenizer, the flattening and the lookup make the records
;;;; themselves (a TG, kept from one phase to the next in *TG-PENDING*), the
;;;; import takes them as they are, and C gets its copies once, at the end
;;;; (TD-PUBLISH-TOKENS).
;;;;
;;;; The tokenizer's operations on a word and on the sentence's graph
;;;; (src/token-graph.lisp) work on a record (a TD-WORD, while *TG* is the
;;;; sentence's TG) or on C's Gword (a SAP), as before.  C's Gwords are
;;;; still made when *LISP-TOKEN-RECORDS* is NIL (the oracle), for a
;;;; dictionary that splits words at random (anysplit, which C does on its
;;;; Gwords), for a generation dictionary (whose categories are C's
;;;; expressions), and for a sentence whose records are not imported (C's
;;;; own storage, or text that is not UTF-8).
(in-package #:linkgram)
(declaim (optimize (safety 1) (debug 1) (speed 2)))

;;; The records (used by src/token-data.lisp, src/native-linkage.lisp ...)

;; Integer fields: 0 status, 1 tokenizing step, 2 morpheme type, 3 split
;; counter, 4 issued unsplit, 5 hierarchy depth, 6 slot (sent_wordidx),
;; 7 start and 8 end byte offsets in the sentence (-1: none).  Lists:
;; 0 next words, 1 previous words, 2 hierarchy position, 3 null subwords
;; (NIL: none, as C's NULL; else a simple vector).
(defstruct td-word text label regex number fields parent alternative lists)
(defstruct td-x text word expression next)
(defstruct td-slot unsplit optional alternatives words expressions)
(defstruct td-sentence words slots
  ;; L-2.15f: the maps between the words' C copies and their records, made
  ;; with the copies (KD-WORD-MAPS)
  maps
  ;; L-2.15g: each slot's optional flag (0 or 1), for the parser
  (optional nil :type (or null (simple-array fixnum (*)))))

;;; L-2.16a: a sentence with no C sentence (src/lisp-sentence.lisp)

(defstruct (sentence-facts (:conc-name sf-))
  "What a sentence's split asks C about its dictionary and options, read
once when the dictionary opens (LS-PREPARE): the tokenizer's flags
(lg_tok_flags()), the lookup's (lg_lx_flags()), the address of the ZZZ
connector's name (0: none), the infix mark, whether the affix file has
PRE/SUF classes, whether Lisp imports the tokens (and so makes records),
whether C looks words up in the Lisp index, and each dialect tag's cost
for the options."
  (tok-flags 0 :type fixnum)
  (lookup-flags 0 :type fixnum)
  (zzz 0 :type (unsigned-byte 64))
  (infix 0 :type fixnum)
  (pre-suf 0 :type fixnum)
  (will-import nil :type boolean)
  (indexed nil :type boolean)
  (dialect-costs (make-array 0 :element-type 'single-float) :type (simple-array single-float (*)))
  ;; the address of a C sentence of the dictionary, kept open (and split
  ;; once) for what C still tells about the dictionary: the locale's class
  ;; of a character not met before (L-2.16a)
  (sentence 0 :type (unsigned-byte 64))
  ;; the address of the dictionary they are about
  (dictionary 0 :type (unsigned-byte 64))
  ;; L-2.16b: what the preparation and the pruning ask C: the options'
  ;; short_length and all_short, the "no-mlink" test, whether pruning by
  ;; the post-processing rules is on (a post-processor and
  ;; perform_pp_prune), the address of the post-processing knowledge, the
  ;; sentence's min_len_encoding, the options' disjunct cost, max_disjuncts
  ;; and islands_ok, and the pruning's test mode
  (short-length 0 :type fixnum)
  (all-short nil :type boolean)
  (no-mlink nil :type boolean)
  (pp-enabled nil :type boolean)
  (knowledge 0 :type (unsigned-byte 64))
  (min-len-encoding 0 :type fixnum)
  (cost-cutoff 0.0f0 :type single-float)
  (max-disjuncts 0 :type fixnum)
  (islands-ok nil :type boolean)
  (tracing nil :type boolean)
  ;; whether the knowledge's rule uses are counted in Lisp
  (rule-uses-native nil :type boolean)
  ;; MAX_SENTENCE, the length a sentence must stay below
  (length-limit 0 :type fixnum)
  ;; L-2.16c: the parse loop's: the sentence's min_len_multi_pruning, the
  ;; options' min and max null counts and max_parse_time (seconds, -1:
  ;; none), and the power and count test modes
  (min-len-multi-pruning 0 :type fixnum)
  (min-null-count 0 :type fixnum)
  (max-null-count 0 :type fixnum)
  (max-parse-time -1 :type fixnum)
  (power-test-mode nil :type boolean)
  (count-test-mode nil :type boolean)
  ;; L-2.16d: the linkages': the options' linkage_limit and
  ;; repeatable_rand; whether the affix file has patterns (a regex
  ;; morphology) and whether the dictionary generates (lg_lk_sent_info()
  ;; fields 3 and 4)
  (linkage-limit 0 :type fixnum)
  (repeatable-rand t :type boolean)
  (regex-morphology 0 :type fixnum)
  (generation 0 :type fixnum)
  ;; the post-processing's: whether the sentence has a post-processor, the
  ;; options' twopass_length, the duplicates' mode (lg_pp_dedup_mode()),
  ;; whether the dictionary shuffles the linkages; the knowledge's sets,
  ;; rules and domain starters as Lisp records (src/pp-rules.lisp)
  (postprocessor nil :type boolean)
  (twopass-length 0 :type fixnum)
  (dedup-mode 0 :type fixnum)
  (shuffle nil :type boolean)
  (pp-sets nil) (pp-rules nil) (pp-starters nil)
  ;; L-2.16e: the displayed words': the infix mark (0: none), the options'
  ;; display_morphology, the "removeZZZ" test (lg_lk_display_info()); the
  ;; constituent knowledge's sets, rules and domain starters (NIL: none)
  (display-infix 0 :type fixnum)
  (display-morphology nil :type boolean)
  (remove-zzz nil :type boolean)
  (ct-sets nil) (ct-rules nil) (ct-starters nil))

(defstruct (lisp-sentence (:conc-name ls-) (:constructor make-lisp-sentence (text handle facts)))
  "A sentence parsed without a C sentence (L-2.16a): its TEXT; its HANDLE,
the address that stands for it where Lisp keys a sentence's data by its C
sentence's (an odd number below 4096: never a C object's, and never
readable, so a C call made with it fails at once); its dictionary's FACTS."
  (text "" :type simple-string)
  (handle 0 :type (unsigned-byte 64))
  (facts (make-sentence-facts) :type sentence-facts)
  ;; L-2.16b: its number of slots (sent->length) and its null count
  ;; (sent->null_count)
  (length 0 :type fixnum)
  (null-count 0 :type fixnum)
  ;; its blocks of disjuncts (KD-BLOCKs, src/prune-access.lisp): packed for
  ;; pruning, and packed for parsing (an NX-PACK until installed)
  (pruning-block nil)
  (parse-block nil)
  ;; L-2.16c: the connector counts the last pruning left (C's ncu), as the
  ;; matcher leaves them (its tables' sizes); the parse's resources (when
  ;; it started, CPU time in internal units, and whether they ran out); the
  ;; count's checks of them (its checktimer) and whether it stopped
  (ncu nil)
  (started 0 :type integer)
  (timer-expired nil :type boolean)
  (checktimer 0 :type fixnum)
  (exhausted nil :type boolean)
  ;; the last count (an NP-COUNT, src/native-parse.lisp), for the extraction
  (count nil)
  ;; L-2.16d: the matcher's key; whether the count overflowed (the parse
  ;; set did); the linkages made from the last count (LS-LINKAGE records)
  (matcher-key 0 :type (unsigned-byte 64))
  (overflowed nil :type boolean)
  (linkages #() :type simple-vector)
  ;; the post-processor's state (a PD-STATE), kept from one parse to the
  ;; next, as C's sentence keeps its post-processor
  (pp-state nil)
  ;; the parse's counts: linkages found, valid, post-processed
  (found 0 :type fixnum) (valid 0 :type fixnum) (post-processed 0 :type fixnum)
  ;; L-2.16e: the constituent post-processor's state (a PD-STATE)
  (ct-state nil))

(declaim (type (or null lisp-sentence) *ls*))
(defvar *ls* nil
  "The sentence being split with no C sentence (src/lisp-sentence.lisp),
or NIL: where the tokenizer and the lookup would ask C about the
sentence, they read it here.")

(defstruct (ls-linkage (:constructor make-ls-linkage (index chosen links count path)))
  "A linkage of a sentence with no C sentence (L-2.16d): its index (as
C's lifo index: negative when picked at random), each word's chosen
disjunct (a KD-D, or NIL for a null word), its link cells (LK-LINKs;
the first COUNT in use) and its path through the word graph (TD-WORDs)."
  (index 0 :type fixnum)
  (chosen #() :type simple-vector)
  (links #() :type simple-vector)
  (count 0 :type fixnum)
  (path #() :type simple-vector)
  ;; its post-processing and score: violations, unused words, link length,
  ;; disjunct cost, whether a duplicate, the violation's message
  (violations 0 :type fixnum)
  (unused 0 :type fixnum)
  (link-cost 0 :type fixnum)
  (cost 0.0f0 :type single-float)
  (dupe nil :type boolean)
  (message nil :type (or null string)))

(defvar *parse-loop-hook* nil
  "NIL, or a function the parse loop of a C sentence calls at each step,
for tests/lisp-sentence-test.lisp to compare a sentence with no C
sentence with it (L-2.16b): with the sentence, a keyword and two values:
:BEGIN, the min and max null counts; :NCU, the connector counts a pruning
left; :PRUNED, after a pruning, its level and its result; :PACKED, after
the packing for parsing, the null count and the block (a KD-BLOCK);
:COUNTED, the null count and the linkages counted; :LINKAGES, how many were made
and each one's LS-LINKAGE-FORM (L-2.16d); :VALID, the null count
and the valid linkages (L-2.16c).  A sentence with no C sentence calls it
at the same steps.")

(declaim (ftype (function () sb-sys:system-area-pointer) tok-dict-sent))
(defun tok-dict-sent ()
  "The C sentence to ask about the dictionary of the sentence being split
(its locale, its affix classes and patterns): the sentence itself, or,
for a sentence with no C sentence, its facts' sentence."
  (if *ls* (sb-sys:int-sap (sf-sentence (ls-facts *ls*))) (symbol-value '*sent*)))

(defstruct (tg (:constructor make-tg (text)))
  "A sentence's words and slots being made in Lisp (L-2.15f): TEXT, the
sentence; WORDS in the order made (C's allocation chain, the root first);
the QUEUE of words still to split; the SLOTS."
  (text "" :type simple-string)
  (words (make-array 32 :adjustable t :fill-pointer 0) :type (and vector (not simple-array)))
  (queue '() :type list)
  (queue-tail '() :type list)
  (slots (make-array 16 :adjustable t :fill-pointer 0) :type (and vector (not simple-array))))

(defvar *tg* nil
  "The TG of the sentence whose words are being made, or NIL when they are
C's Gwords.")
(defvar *tg-pending* (make-hash-table :test 'eql)
  "Each sentence's TG (by the sentence's address), from its tokenizer to
the import of its records.")
(defvar *tg-sentences* 0 "Sentences whose words were made as Lisp records.")

(declaim (ftype (function (sb-sys:system-area-pointer) (or null tg)) tg-for))
(defun tg-for (sent)
  "The TG of the sentence SENT, while its words are being made in Lisp."
  (values (gethash (sb-sys:sap-int sent) *tg-pending*)))

;;; Words: a TD-WORD, or C's Gword (a SAP)

(declaim (inline gnull-p gsame-p no-word)
         (ftype (function (t) boolean) gnull-p) (ftype (function (t t) boolean) gsame-p)
         (ftype (function () t) no-word))
(defun gnull-p (w)
  "Whether W is no word: NIL, or a null pointer."
  (or (null w) (and (typep w 'sb-sys:system-area-pointer) (zerop (sb-sys:sap-int w)))))
(defun gsame-p (a b)
  "Whether A and B are the same word."
  (if (or (null a) (null b) (td-word-p a) (td-word-p b)) (eq a b)
      (= (sb-sys:sap-int a) (sb-sys:sap-int b))))
(defun no-word ()
  "No word: NIL for records, a null pointer for C's Gwords."
  (if *tg* nil (sb-sys:int-sap 0)))
