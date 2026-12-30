;;;; lg.lisp -- Link Grammar's C library (build/liblinkgram), called from SBCL.
;;;;
;;;;   (load "src/lg.lisp")
;;;;   (linkgram:parse "What did you read?")  =>  a LINKGRAM:RESULT
;;;;
;;;; Stage 2 of linkgram: the parsing is still C's (c/, built by make into
;;;; build/liblinkgram.so or .dylib), called through sb-alien, SBCL's own
;;;; interface to C (nothing to install).  Only Link Grammar's public API
;;;; (link-includes.h) is used, and, since stage 3, lg_set_regex_callbacks
;;;; (c/link-grammar/dict-common/regex-morph.c): the patterns that guess the
;;;; class of a word the dictionary lacks (data/en/4.0.regex) and split off
;;;; punctuation (4.0.affix) are matched here, in Lisp, with the vendored
;;;; CL-PPCRE (src/regex-file.lisp); C calls back for each.  A parse gives the number of complete
;;;; linkages (no word left out) and, for the best of them, its words, links
;;;; and constituent tree, as Lisp data; the C objects are freed before
;;;; PARSE returns.

(load (merge-pathnames "load-ppcre.lisp" *load-truename*))
(load (merge-pathnames "regex-file.lisp" *load-truename*))

(defpackage #:linkgram
  (:use #:common-lisp)
  (:export #:open-dictionary #:parse #:verdict
           #:result #:result-text #:result-linkages #:result-timed-out #:result-words
           #:result-spans #:result-null-count #:result-links #:result-tree #:result-diagnostics
           #:link #:link-label #:link-left #:link-right
           #:*max-parse-seconds* #:*lisp-regex* #:*regex-matches* #:*patterns*
           #:*lisp-dictionary* #:dump-dictionary #:*lisp-disjuncts* #:dump-disjuncts
           #:*lisp-storage* #:*lisp-constituents* #:*lisp-post-process* #:*lisp-extraction* #:*lisp-fast-match* #:*lisp-count* #:*lisp-pruning* #:*lisp-power-prune* #:*lisp-expression-prune* #:*lisp-tokenizer* #:*lisp-wordgraph* #:*lisp-flatten* #:*lisp-lookup* #:*lisp-word-index* #:*lisp-condesc* #:*lisp-result* #:*lisp-sentence-expressions* #:*lisp-linkage-contents* #:*lisp-token-records* #:*lisp-word-copies* #:*lisp-parse-queries* #:*lisp-sentence-parse* #:*lisp-pattern-chains* #:*lisp-dictionary-records* #:*lisp-word-patterns* #:*linkage-limit*))
(in-package #:linkgram)

(declaim (optimize (safety 1) (debug 1) (speed 1)))

(defun root-of (truename)
  "The linkgram folder that TRUENAME (a file one level inside it, such as
src/lg.lisp or build/linkgram-rasp) sits in."
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults truename))))

(defun library-pathname (root)
  "The C library that make builds, under ROOT."
  (merge-pathnames (cond ((member :win32 *features*) "build/liblinkgram.dll") ((member :darwin *features*) "build/liblinkgram.dylib") (t "build/liblinkgram.so")) root))

(defparameter *root* (root-of *load-truename*) "The linkgram folder.")

(defparameter *library* (library-pathname *root*) "The C library that make builds.")

(unless (probe-file *library*)
  (error "linkgram: ~A is missing: run make in ~A" (namestring *library*) (namestring *root*)))
;; :dont-save t: build/linkgram-rasp (saved with *root* and *library* tied to
;; where make built it) recomputes both and reopens the library itself, at
;; the top of rasp-main, from wherever it is actually running -- not from
;; this build-time path, frozen into every other saved image otherwise.
(sb-alien:load-shared-object (namestring *library*) :dont-save t)

;;; The C functions (link-includes.h).  Dictionaries, options, sentences and
;;; linkages are opaque pointers; strings are UTF-8.

(sb-alien:define-alien-type utf8 (sb-alien:c-string :external-format :utf-8))

(defvar *c-calls* nil
  "When tools/c-calls.lisp loads linkgram, a table of the calls into C:
(C function . calling Lisp function) to the number of calls.")

(defmacro defc (lisp-name c-name result &rest args)
  "LISP-NAME calls the C function C-NAME.  Every call from Lisp into C goes
through a function defined here; tools/c-calls.lisp counts them, with the
symbol CL-USER::*LINKGRAM-COUNT-C-CALLS* bound to true while it loads."
  (if (and (boundp (find-symbol "*LINKGRAM-COUNT-C-CALLS*" :cl-user))
           (symbol-value (find-symbol "*LINKGRAM-COUNT-C-CALLS*" :cl-user)))
      (let ((raw (intern (concatenate 'string "%C-RAW-" (symbol-name lisp-name)) :linkgram))
            (vars (mapcar #'first args)))
        `(progn
           (sb-alien:define-alien-routine (,c-name ,raw) ,result ,@args)
           (declaim (notinline ,lisp-name))
           (defun ,lisp-name ,vars
             (when *c-calls* (c-call-note ,c-name))
             (,raw ,@vars))))
      `(progn
         (declaim (inline ,lisp-name))
         (sb-alien:define-alien-routine (,c-name ,lisp-name) ,result ,@args))))

(declaim (ftype (function (string) (values)) c-call-note))
(defun c-call-note (c-name)
  "Count a call of C-NAME by the Lisp function that made it."
  (let ((caller (third (sb-debug:list-backtrace :count 3))))
    (incf (gethash (cons c-name (if (consp caller) (first caller) caller)) *c-calls* 0)))
  (values))

(defc %set-data-dir "dictionary_set_data_dir" sb-alien:void (path utf8))
(defc %dictionary-create "dictionary_create_lang" sb-sys:system-area-pointer (lang utf8))
(defc %options-create "parse_options_create" sb-sys:system-area-pointer)
(defc %set-verbosity "parse_options_set_verbosity" sb-alien:void (o sb-sys:system-area-pointer) (v sb-alien:int))
(defc %set-min-null "parse_options_set_min_null_count" sb-alien:void (o sb-sys:system-area-pointer) (v sb-alien:int))
(defc %set-max-null "parse_options_set_max_null_count" sb-alien:void (o sb-sys:system-area-pointer) (v sb-alien:int))
(defc %set-islands "parse_options_set_islands_ok" sb-alien:void (o sb-sys:system-area-pointer) (v sb-alien:int))
(defc %set-max-time "parse_options_set_max_parse_time" sb-alien:void (o sb-sys:system-area-pointer) (v sb-alien:int))
(defc %set-linkage-limit "parse_options_set_linkage_limit" sb-alien:void (o sb-sys:system-area-pointer) (v sb-alien:int))
(defc %timer-expired "parse_options_timer_expired" sb-alien:unsigned-char (o sb-sys:system-area-pointer))
(defc %sentence-create "sentence_create" sb-sys:system-area-pointer (s utf8) (d sb-sys:system-area-pointer))
(defc %sentence-parse "sentence_parse" sb-alien:int (s sb-sys:system-area-pointer) (o sb-sys:system-area-pointer))
(defc %sentence-split "sentence_split" sb-alien:int (s sb-sys:system-area-pointer) (o sb-sys:system-area-pointer))
(defvar *dictionary* nil "The open dictionary: a C pointer, or NIL.")
(defvar *options* nil "The parse-options compatibility handle, or NIL; native state is Lisp-owned.")
(declaim (ftype (function () (values)) ls-prepare))
(defvar *sentence-facts* nil
  "The open dictionary's SENTENCE-FACTS (src/lisp-sentence.lisp), or NIL.")
(defc %sentence-delete "sentence_delete" sb-alien:void (s sb-sys:system-area-pointer))
(defc %linkage-create "linkage_create" sb-sys:system-area-pointer
  (k sb-alien:int) (s sb-sys:system-area-pointer) (o sb-sys:system-area-pointer))
(defc %linkage-delete "linkage_delete" sb-alien:void (l sb-sys:system-area-pointer))
(defc %num-words "linkage_get_num_words" sb-alien:unsigned-long (l sb-sys:system-area-pointer))
(defc %num-links "linkage_get_num_links" sb-alien:unsigned-long (l sb-sys:system-area-pointer))
(defc %word "linkage_get_word" utf8 (l sb-sys:system-area-pointer) (i sb-alien:unsigned-long))
(defc %char-start "linkage_get_word_char_start" sb-alien:int (l sb-sys:system-area-pointer) (i sb-alien:unsigned-long))
(defc %char-end "linkage_get_word_char_end" sb-alien:int (l sb-sys:system-area-pointer) (i sb-alien:unsigned-long))
(defc %null-count "sentence_null_count" sb-alien:int (s sb-sys:system-area-pointer))
(defc %link-label "linkage_get_link_label" utf8 (l sb-sys:system-area-pointer) (i sb-alien:unsigned-long))
(defc %link-lword "linkage_get_link_lword" sb-alien:unsigned-long (l sb-sys:system-area-pointer) (i sb-alien:unsigned-long))
(defc %link-rword "linkage_get_link_rword" sb-alien:unsigned-long (l sb-sys:system-area-pointer) (i sb-alien:unsigned-long))
;; the tree comes back as a C string that must be freed by the library
(defc %tree "linkage_print_constituent_tree" sb-sys:system-area-pointer
  (l sb-sys:system-area-pointer) (mode sb-alien:int))
(defc %free-tree "linkage_free_constituent_tree_str" sb-alien:void (s sb-sys:system-area-pointer))

;; stage 3: C matches the patterns through these three Lisp functions
(defc %set-regex-callbacks "lg_set_regex_callbacks" sb-alien:void
  (compile sb-sys:system-area-pointer) (match sb-sys:system-area-pointer)
  (release sb-sys:system-area-pointer))

;;; The patterns, in Lisp (stage 3).  C gives each pattern once, as it
;;; reads the dictionary, and gets back its number here; then, for a word,
;;; asks whether pattern N matches it, and where its groups are, in bytes
;;; of the word's UTF-8 (C's offsets), as POSIX regexec says them: -1 for a
;;; group that did not take part.  A Lisp error becomes C's error code (-1):
;;; it never unwinds through C.

(defparameter *lisp-regex* t
  "Match Link Grammar's patterns in Lisp (CL-PPCRE).  NIL: in C, with the C
library's POSIX regex, as the oracle does.  Read when the dictionary opens.")

(declaim (type (and (vector t) (not simple-array)) *patterns*))
(defvar *patterns* (make-array 64 :adjustable t :fill-pointer 0)
  "The scanners of the patterns C compiled, by number (NIL: released).")

(declaim (type fixnum *regex-matches*))
(defvar *regex-matches* 0
  "How many times Lisp matched a pattern: asked by C, or walking a chain of
patterns itself (src/tokenize.lisp, L-2.15i).")

(declaim (ftype (function (simple-string fixnum) fixnum) utf8-offset))
(defun utf8-offset (s k)
  "The byte offset in S's UTF-8 of its character K."
  (let ((bytes 0))
    (declare (type fixnum bytes))
    (dotimes (i k bytes)
      (let ((code (char-code (char s i))))
        (incf bytes (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4)))))))

(sb-alien::define-alien-callable lg-regex-compile sb-alien:int ((pattern utf8))
  (handler-case
      (progn
        (vector-push-extend (link-grammar-regex:compile-pattern (coerce pattern 'simple-string)) *patterns*)
        (1- (fill-pointer *patterns*)))
    (error () -1)))

;; STARTS and ENDS are C's int arrays (regmatch_t offsets), taken as plain
;; pointers and written with SIGNED-SAP-REF-32: a (* int) alien written with
;; DEREF had its type resolved at run time, through SBCL's interpreter, and
;; cost 80% of this callback (L-2.14o).
(sb-alien::define-alien-callable lg-regex-match sb-alien:int
    ((n sb-alien:int) (word sb-sys:system-area-pointer) (starts sb-sys:system-area-pointer) (ends sb-sys:system-area-pointer)
     (k sb-alien:int))
  (handler-case
      ;; WORD is decoded here, under the handler: as a UTF8 argument, one that
      ;; is not UTF-8 stopped the program before this body began
      (let ((scanner (aref *patterns* n))
            (word (coerce (sb-alien::c-string-to-string word :utf-8 'character) 'simple-string)))
        (declare (type function scanner) (type fixnum n k) (type simple-string word))
        (incf *regex-matches*)
        (multiple-value-bind (start end group-starts group-ends) (cl-ppcre:scan scanner word)
          (cond ((null start) 0)
                (t (dotimes (i k)
                     (multiple-value-bind (a b)
                         (cond ((= i 0) (values start end))
                               ((and group-starts (<= i (length group-starts)) (aref group-starts (1- i)))
                                (values (aref group-starts (1- i)) (aref group-ends (1- i))))
                               (t (values nil nil)))
                       (setf (sb-sys:signed-sap-ref-32 starts (* 4 i)) (if a (utf8-offset word a) -1)
                             (sb-sys:signed-sap-ref-32 ends (* 4 i)) (if b (utf8-offset word b) -1))))
                   1))))
    (error () -1)))

(sb-alien::define-alien-callable lg-regex-release sb-alien:void ((n sb-alien:int))
  (when (< -1 n (fill-pointer *patterns*))
    (setf (aref *patterns* n) nil)))

(declaim (ftype (function () t) install-lisp-regex))
(defun install-lisp-regex ()
  "Give C the three functions: from now on, the patterns are Lisp's."
  (flet ((sap (name) (sb-alien:alien-sap (sb-alien::alien-callable-function name))))
    (%set-regex-callbacks (sap 'lg-regex-compile) (sap 'lg-regex-match) (sap 'lg-regex-release))))

;;; The dictionary files, read in Lisp (stage L-1.2): src/dict.lisp

(defparameter *lisp-dictionary* t
  "Read Link Grammar's dictionary files in Lisp (src/dict.lisp).  NIL: with
C's reader, as the oracle does.  Read when the dictionary opens.")

;; one compilation unit: its reader and its error messages call each other
(with-compilation-unit ()
  (load (merge-pathnames "dictionary-types.lisp" *load-truename*))
  (load (merge-pathnames "dict.lisp" *load-truename*)))

;;; A word's disjuncts, built in Lisp (stage L-1.3): src/disjuncts.lisp

(defparameter *lisp-disjuncts* t
  "Build the words' disjuncts in Lisp (src/disjuncts.lisp).  NIL: in C, as
the oracle does.  Read when the dictionary opens.")

(load (merge-pathnames "disjuncts.lisp" *load-truename*))

;;; Tokenizer completed in Lisp (L-1.4 splitting, L-1.5 graph and rules).

(defparameter *lisp-tokenizer* t
  "Run the Lisp tokenizer (splitting, Wordgraph, flattening and rules). NIL
selects the original C pipeline. Read when the dictionary opens.")

(defparameter *lisp-wordgraph* t "Build alternatives in Lisp; NIL selects the C oracle.")
(defparameter *lisp-flatten* t "Line up graph paths in Lisp; NIL selects C.")
(defparameter *lisp-lookup* t "Find each token's rules in Lisp; NIL selects C.")
(defparameter *lisp-sentence-parse* t
  "L-2.16e: PARSE parses with no C sentence (src/lisp-sentence.lisp): the
split, the pruning, the count, the linkages, their post-processing and the
result all in Lisp, with no call into C; C parses a sentence only when
the Lisp sentence cannot (a dictionary that splits words at random or
generates, text that is not UTF-8, options that trim the disjuncts at
random) or fails (*LISP-SENTENCE-ERRORS*).  NIL: C's sentence drives the
parse, as before.  Read for each sentence.")

(defparameter *lisp-parse-queries* t
  "L-2.15h: what the parse asks C again and again is answered without a
call for each question: the count's resource check, the extractor's
failure, the linkages' places, a linkage's fields, the sentence's and the
options' fields, what the linkages read of the sentence, the
post-processing of each linkage (called directly, not through C).  NIL: a
call each time, as before.  Read for each question.")
(defparameter *lisp-pattern-chains* t
  "L-2.15i: the tokenizer walks the chains of patterns (the regex file's,
the affix classes') in Lisp, with the scanners C had Lisp compile
(src/tokenize.lisp, \"Patterns\"); NIL: C's match_regex() and
matchspan_regex(), with a call back to Lisp for each pattern.")

(defparameter *lisp-token-records* t
  "L-2.15f: make a sentence's words, slots and X nodes as Lisp records in
the tokenizer, the flattening and the lookup (src/token-records.lisp), C's
copies made once, when the tokenizer's phases are over; NIL: as C's Gwords,
which the import reads back (the oracle).  Read for each sentence.")
(with-compilation-unit ()
  (load (merge-pathnames "token-records.lisp" *load-truename*))
  (load (merge-pathnames "tokenize.lisp" *load-truename*))
  (load (merge-pathnames "wordgraph.lisp" *load-truename*))
  (load (merge-pathnames "lookup-exprs.lisp" *load-truename*))
  (load (merge-pathnames "token-graph.lisp" *load-truename*)))

(defparameter *lisp-condesc* t
  "Set the connector descriptors up in Lisp (src/condesc.lisp); NIL: C's
condesc_setup(), the oracle.  Read when the dictionary opens.")
(load (merge-pathnames "condesc.lisp" *load-truename*))

(defparameter *lisp-expression-prune* t
  "Initialize connector bounds and prune expressions in Lisp; NIL selects C.
Read when the dictionary opens.")
(load (merge-pathnames "exprune.lisp" *load-truename*))
(defparameter *lisp-power-prune* t "Run power pruning in Lisp; NIL selects the C oracle.")
(load (merge-pathnames "rule-access.lisp" *load-truename*))
(load (merge-pathnames "prune-access.lisp" *load-truename*))
(load (merge-pathnames "power-prune.lisp" *load-truename*))
(defparameter *lisp-pruning* t "Mandatory-link, PP-rule pruning and coordination in Lisp; NIL selects C.")
(load (merge-pathnames "pruning.lisp" *load-truename*))
(defparameter *lisp-storage* t "Use ordinary Lisp objects for migrated parser storage.")
(load (merge-pathnames "storage.lisp" *load-truename*))
(defparameter *lisp-word-index* t
  "Look words up in Lisp's copy of the dictionary's word tree
(src/word-index.lisp); NIL: in C's tree, the oracle.  Read when the
dictionary opens.")
(load (merge-pathnames "dictionary-storage.lisp" *load-truename*))
(load (merge-pathnames "word-index.lisp" *load-truename*))
(defparameter *lisp-dictionary-records* t
  "L-2.17a: make the dictionary's words and expressions as Lisp records
while its files are read (src/dictionary-records.lisp), C's copies made
only for a C reader; NIL: C makes them and the import reads them back.
Read when the dictionary opens.")
(load (merge-pathnames "dictionary-records.lisp" *load-truename*))
(defparameter *lisp-sentence-expressions* t
  "Keep a sentence's expressions as Lisp records from the lookup to the
disjuncts (src/sentence-expressions.lisp), C's copies made only for a C
reader; NIL: C's nodes throughout, the oracle.  Read for each sentence.")
(defparameter *lisp-word-copies* t
  "L-2.15g: C gets copies of a sentence's words (its Gwords and its slots'
words) only when a C reader asks for them (lg_nt_word_views()); NIL: at
once, after the tokenizer, as before.  Read for each sentence.")
(load (merge-pathnames "token-data.lisp" *load-truename*))
(defparameter *lisp-word-patterns* t
  "L-2.17d: read the word patterns (4.0.regex) and the affix file
(4.0.affix) in Lisp (src/word-patterns.lisp), C's copy made only for a C
reader; NIL: C reads them.  Read when the dictionary opens.")
(load (merge-pathnames "sentence-expressions.lisp" *load-truename*))
(load (merge-pathnames "disjunct-storage.lisp" *load-truename*))
(load (merge-pathnames "native-prune.lisp" *load-truename*))
(defparameter *lisp-count* t "Count linkages in Lisp; NIL selects C. Read when the dictionary opens.")
(defparameter *lisp-native-parse* t
  "Match, count and build the parse forest on the native records
(src/native-parse.lisp) when C counts and extracts in Lisp without
comparing; NIL: on C's copies (src/fast-match.lisp, count.lisp,
extract-links.lisp).  Read when each matcher is built.")
(load (merge-pathnames "count.lisp" *load-truename*))
(defparameter *lisp-fast-match* t "Build and search fast-matcher tables in Lisp; NIL selects C.")
(load (merge-pathnames "fast-match.lisp" *load-truename*))
(defparameter *lisp-extraction* t "Build parse forests and extract linkages in Lisp; NIL selects C.")
(load (merge-pathnames "extract-links.lisp" *load-truename*))
(load (merge-pathnames "native-parse.lisp" *load-truename*))
(defparameter *lisp-post-process* t "Post-process and rank linkages in Lisp; NIL selects C.")
(load (merge-pathnames "pp-lexer.lisp" *load-truename*))
(load (merge-pathnames "pp-starts.lisp" *load-truename*))
(load (merge-pathnames "linkage-access.lisp" *load-truename*))
(load (merge-pathnames "post-process.lisp" *load-truename*))
(defparameter *lisp-linkage-contents* t
  "L-2.15e: a linkage made in Lisp keeps its links, words and paths in its
record; C gets copies of them only when it reads them (lg_lk_views()).
NIL: C gets them at once, as before.")
(load (merge-pathnames "linkage-storage.lisp" *load-truename*))
(defparameter *lisp-native-linkages* t
  "Make each linkage in Lisp from the native records (src/native-linkage.lisp):
extraction, link names, the morphology path and empty words; NIL: C does
them on its copies.  Read for each linkage.")
(load (merge-pathnames "native-linkage.lisp" *load-truename*))
(load (merge-pathnames "word-patterns.lisp" *load-truename*))
(load (merge-pathnames "pp-rules.lisp" *load-truename*))

(defparameter *lisp-constituents* t "Build and print constituent trees in Lisp; NIL selects C.")
(load (merge-pathnames "constituents.lisp" *load-truename*))
(defparameter *lisp-parse-loop* t
  "Run the parse loop (classic_parse()) in Lisp (src/parse-loop.lisp); NIL:
C's, the oracle.  Read for each sentence.")
(declaim (ftype (function (sb-sys:system-area-pointer sb-sys:system-area-pointer) (values)) lisp-parse-loop-guarded))
(load (merge-pathnames "sentence-storage.lisp" *load-truename*))
;; L-2.14p: disjuncts built and packed in Lisp; L-2.14q: the parser's
(defparameter *lisp-native-pack* t
  "Build and pack the disjuncts for pruning in Lisp (src/native-disjuncts.lisp);
NIL: in C, as the oracle does.  Read when the dictionary opens.")
(load (merge-pathnames "native-disjuncts.lisp" *load-truename*))
(load (merge-pathnames "parse-loop.lisp" *load-truename*))


;;; Lisp data

(defstruct (link (:constructor make-link (label left right)))
  "A link of a linkage: its label (\"Ss\", \"O\" ...) and the places of its words."
  (label "" :type simple-string :read-only t)
  (left 0 :type fixnum :read-only t)
  (right 0 :type fixnum :read-only t))

(defstruct (result (:constructor make-result (text linkages timed-out words spans null-count links tree)))
  "A sentence parsed: TEXT; the number of complete LINKAGES (0: rejected);
TIMED-OUT when the time limit stopped the parse; and for the best linkage,
its WORDS (a vector, LEFT-WALL first), their SPANS in TEXT ((start . end),
in characters; NIL for the walls), NULL-COUNT (words it leaves out: 0 for a
complete linkage), LINKS and constituent TREE (a Lisp list, (S (NP ...)
...)).  A rejected sentence has no linkage unless PARSE was asked for a
partial one (:partial t)."
  (text "" :type simple-string :read-only t)
  (linkages 0 :type fixnum :read-only t)
  (timed-out nil :type boolean :read-only t)
  (words #() :type simple-vector :read-only t)
  (spans #() :type simple-vector :read-only t)
  (null-count 0 :type fixnum :read-only t)
  (links '() :type list :read-only t)
  (tree nil :type t :read-only t)
  (diagnostics nil :type list))


(defparameter *linkage-limit* 100
  "How many of a sentence's linkages the parser examines (post-processing) when it
has more: a random sample of them.  100, Link Grammar's own default, for
the comparisons with C; build/linkgram-rasp, for Chezweb, uses 10000: a
long sentence can have two billion linkages, all of the first 100 drawn
refused by post-processing, and the sentence rejected though it has valid
ones (McCulloch's question, 1 December 2026).  Read when the dictionary
opens.")

(defparameter *max-parse-seconds* 30
  "C's time limit for one sentence: past it, the parse stops (RESULT-TIMED-OUT).")

(declaim (ftype (function (&optional (or string pathname)) t) open-dictionary))
(defun open-dictionary (&optional (data (merge-pathnames "data/" *root*)))
  "Open the English dictionary of the folder DATA (data/en inside it) and
set the options linkgram uses: no word left out (null count 0), no
islands, quiet."
  (install-sentence-storage)
  ;; the options first: setting the verbosity also quiets the dictionary's
  ;; messages (Link Grammar keeps it in a global)
  (let ((o (%options-create)))
    (when (null-sap o) (error "Could not create native parse options"))
    (%set-verbosity o 0)
    (%set-min-null o 0)
    (%set-max-null o 0)
    (%set-islands o 0)
    (%set-max-time o *max-parse-seconds*)
    (%set-linkage-limit o *linkage-limit*)
    (setf *options* o))
  (when *lisp-regex* (install-lisp-regex))
  (if *lisp-dictionary* (install-lisp-dictionary) (uninstall-lisp-dictionary))
  (if *lisp-disjuncts* (install-lisp-disjuncts) (uninstall-lisp-disjuncts))
  (if *lisp-tokenizer* (install-lisp-tokenizer) (uninstall-lisp-tokenizer))
  (install-dictionary-storage)
  (install-condesc)
  (install-token-data)
  (install-word-patterns)
  (install-sentence-expressions)
  (install-disjunct-storage)
  (install-linkage-storage)
  (install-native-linkages)
  (install-expression-prune)
  (install-power-prune)
  (install-pruning)
  (install-count)
  (install-fast-match)
  (install-extraction)
  (install-post-process)
  (install-constituents)
  (install-native-pack)
  (%set-data-dir (namestring (truename data)))
  (let ((d (%dictionary-create "en")))
    (when (zerop (sb-sys:sap-int d)) (error "linkgram: no English dictionary in ~A" data))
    (setf *dictionary* d))
  ;; L-2.16e: what the sentences with no C sentence read of the dictionary
  ;; and the options, read now, with the dictionary
  (when *lisp-sentence-parse* (setf *sentence-facts* nil) (ls-prepare))
  t)

(declaim (ftype (function (string) t) read-tree))
(defun read-tree (text)
  "C's constituent tree (\"(S (NP you) (VP read))\") as a Lisp list of
strings: words keep their case and punctuation."
  (let ((i 0) (n (length text)))
    (declare (type fixnum i n))
    (labels ((skip () (loop while (and (< i n) (member (char text i) '(#\Space #\Newline #\Tab))) do (incf i)))
             (token ()
               (let ((start i))
                 (loop while (and (< i n) (not (member (char text i) '(#\Space #\Newline #\Tab #\( #\)))))
                       do (incf i))
                 (subseq text start i)))
             (node ()
               (skip)
               (cond ((>= i n) nil)
                     ((char= (char text i) #\()
                      (incf i)
                      (let ((items '()))
                        (loop (skip)
                              (cond ((>= i n) (return))
                                    ((char= (char text i) #\)) (incf i) (return))
                                    (t (push (node) items))))
                        (nreverse items)))
                     (t (token)))))
      (node))))

(declaim (ftype (function (sb-sys:system-area-pointer simple-string fixnum fixnum boolean) result) linkage-result))
(defparameter *lisp-result* t
  "Read the best linkage's words, spans, links and constituent tree from its
Lisp record (NATIVE-LINKAGE-RESULT); NIL: through C's linkage API, the
oracle.  Read for each sentence.")

(declaim (ftype (function (sb-sys:system-area-pointer sb-sys:system-area-pointer) (or null simple-string))
                native-tree-text))
(defun native-tree-text (s l)
  "linkage_print_constituent_tree(l, 1) made in Lisp, as the text C would
give: NIL when post-processing failed (C gives NULL)."
  (when (plusp (%pd-failed s)) (return-from native-tree-text nil))
  (handler-case
      (multiple-value-bind (flat expected-spans) (constituent-flat l)
        (let ((root (ct-parse-flat flat)))
          (ct-assign-spans root 0)
          (when (and expected-spans (not (string= expected-spans (ct-span-string root))))
            (error "Constituent node spans differ from C"))
          ;; C gets these characters as bytes and gives them back as UTF-8
          (let ((text (ct-print-tree root t)))
            (sb-ext:octets-to-string (map '(vector (unsigned-byte 8)) #'char-code text) :external-format :utf-8))))
    (error (e) (push (princ-to-string e) *constituent-errors*)
      (%dict-message (format nil "linkgram constituents: ~A~%" e)) (%pd-fail l) nil)))

(declaim (ftype (function (sb-sys:system-area-pointer) (function (fixnum) fixnum)) byte-to-char-counter))
(defun byte-to-char-counter (s)
  "A function giving, for a byte offset into the sentence S's text, the
number of characters before it (linkage_get_word_char_start()), -1 when
those bytes are not UTF-8."
  (let* ((p (%tok-orig s))
         (n (loop for i of-type fixnum from 0 until (zerop (sb-sys:sap-ref-8 p i)) finally (return i)))
         (bytes (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n) (setf (aref bytes i) (sb-sys:sap-ref-8 p i)))
    (lambda (pos)
      (declare (fixnum pos))
      (if (<= 0 pos n)
          (handler-case (length (sb-ext:octets-to-string bytes :end pos :external-format :utf-8))
            (error () -1))
          -1))))

(declaim (ftype (function (sb-sys:system-area-pointer sb-sys:system-area-pointer simple-string fixnum fixnum boolean)
                          (or null result))
                native-linkage-result))
(defun native-linkage-result (s l text linkages null-count timed-out)
  "The best linkage L of sentence S as a RESULT, read from its Lisp record
(the words and display path made in Lisp, src/native-linkage.lisp); NIL
when it has none, and C's linkage API is read instead."
  (let ((r (and *lisp-result* (lk-for l))))
    (when (and r (lk-record-words r) *lisp-constituents* (zerop (%ct-verifying)))
      (let* ((fields (lk-record-fields r)) (n (aref fields 0)) (count (aref fields 1))
             (words (map 'simple-vector (lambda (w) (coerce w 'simple-string)) (lk-record-words r)))
             (display (svref (lk-record-paths r) 1))
             (chars (byte-to-char-counter s))
             (spans (coerce (loop for i below n
                                  collect (let* ((g (svref display i))
                                                 (start (if (typep g 'sb-sys:system-area-pointer) (%wg-int s g 7)
                                                            (aref (td-word-fields g) 7)))
                                                 (end (if (typep g 'sb-sys:system-area-pointer) (%wg-int s g 8)
                                                          (aref (td-word-fields g) 8)))
                                                 (a (funcall chars start)) (b (funcall chars end)))
                                            (and (<= 0 a b (length text)) (< a b) (cons a b))))
                            'simple-vector))
             (links (loop for i below count
                          collect (let ((link (svref (lk-record-links r) i)))
                                    (make-link (coerce (lk-link-name link) 'simple-string)
                                               (lk-link-left link) (lk-link-right link)))))
             (tree-text (native-tree-text s l)))
        (unless (= n (length words)) (error "The linkage record has ~D words for ~D" (length words) n))
        (unless tree-text (error "Post-processing failed while building the constituent tree"))
        (make-result text linkages timed-out words spans null-count links (read-tree tree-text))))))

(defun linkage-result (s text linkages null-count timed-out)
  "The best linkage of sentence S as a RESULT."
  (let ((l (%linkage-create 0 s *options*)))
    (when (zerop (sb-sys:sap-int l)) (error "linkgram: linkage_create failed on ~S" text))
    (unwind-protect
         (or (native-linkage-result s l text linkages null-count timed-out)
         (let* ((n (%num-words l))
                (words (coerce (loop for i below n collect (coerce (%word l i) 'simple-string)) 'simple-vector))
                (spans (coerce (loop for i below n
                                     collect (let ((a (%char-start l i)) (b (%char-end l i)))
                                               (and (<= 0 a b (length text)) (< a b) (cons a b))))
                               'simple-vector))
                (links (loop for i below (%num-links l)
                             collect (make-link (coerce (%link-label l i) 'simple-string)
                                                (%link-lword l i) (%link-rword l i))))
                (tree-sap (%tree l 1))
                (tree (unwind-protect
                           (progn (when (null-sap tree-sap) (error "Post-processing failed while building the constituent tree"))
                             (read-tree (sb-alien::c-string-to-string tree-sap :utf-8 'character)))
                        (%free-tree tree-sap))))
           (make-result text linkages timed-out words spans null-count links tree)))
      (%linkage-delete l))))

(defun sentence-diagnostics (s r code)
  "Dictionary fallback candidates and omitted words are clues, not errors."
  (let ((unknown nil) (guessed nil) (omitted nil))
    (flet ((note (status word)
             (cond ((logtest status 1) (pushnew word unknown :test #'string=))
                   ((and (logtest status +ws-regex+) (not (logtest status +ws-indict+)))
                    (pushnew word guessed :test #'string=)))))
      ;; L-2.15g: the slots' words from the sentence's records, when it has them
      (let ((state (gethash (td-id s) *token-sentences*)))
        (if state
            (loop for slot across (td-sentence-slots state) do
              (loop for w across (or (td-slot-words slot) #()) do
                (note (svref (td-word-fields w) 0) (td-word-text w))))
            ;; L-2.16e: a sentence with no C sentence and no records has no words
            (dotimes (i (if *ls* 0 (%wg-length s)))
              (loop for j from 0 for w = (%lx-gword s i j) until (null-sap w) do
                (note (%tok-status w) (%tok-subword w)))))))
    (loop for word across (result-words r) for span across (result-spans r)
          when (and span (plusp (result-null-count r)) (> (length word) 2)
                    (char= (char word 0) #\[)
                    (char= (char word (1- (length word))) #\]))
            do (push (subseq (result-text r) (car span) (cdr span)) omitted))
    (list (list "status" (cond ((minusp code) "error")
                               ((plusp (result-linkages r)) "accepted")
                               ((result-timed-out r) "timeout") (t "rejected")))
          (list "timed-out" (if (result-timed-out r) "yes" "no"))
          (list "parser-code" (format nil "~D" code))
          (cons "unknown" (nreverse unknown))
          (cons "guessed" (nreverse guessed))
          (cons "omitted" (nreverse omitted)))))

(declaim (ftype (function (string &key (:partial boolean) (:diagnostics boolean)) result) parse)
         (ftype (function (string boolean boolean) (or null result)) ls-parse))

(defun parse (text &key partial diagnostics)
  "Parse TEXT, one sentence.  With PARTIAL, a sentence with no complete
linkage is parsed again letting words out, and its best partial linkage is
returned (RESULT-LINKAGES stays 0, RESULT-NULL-COUNT says how many words
were left out): what a grammar checker shows for a rejected sentence."
  (unless *dictionary* (open-dictionary))
  (let ((r (and *lisp-sentence-parse* (ls-parse text partial diagnostics))))
    (when r (return-from parse r)))
  (let* ((text (coerce text 'simple-string))
         (s (%sentence-create text *dictionary*)))
    (when (zerop (sb-sys:sap-int s)) (error "linkgram: sentence_create failed on ~S" text))
    (unwind-protect
         (let* ((n (%sentence-parse s *options*))
                (timed-out (/= 0 (%timer-expired *options*))))
           (let ((r
                   (cond ((plusp n) (linkage-result s text n 0 timed-out))
                         ((or (not partial) (minusp n))
                          (make-result text 0 timed-out #() #() 0 '() nil))
                         (t
                          (%set-max-null *options* 1000)
                          (unwind-protect
                               (let* ((m (%sentence-parse s *options*))
                                      (partial-timeout (/= 0 (%timer-expired *options*))))
                                 (if (plusp m)
                                     (linkage-result s text 0 (%null-count s) (or timed-out partial-timeout))
                                     (make-result text 0 (or timed-out partial-timeout) #() #() 0 '() nil)))
                            (%set-max-null *options* 0))))))
             (when diagnostics (setf (result-diagnostics r) (sentence-diagnostics s r n)))
             r))
      (%sentence-delete s))))

(declaim (ftype (function (string) (member 0 1 2)) verdict))
(defun verdict (text)
  "1 when TEXT has a complete linkage, 0 when it has none, 2 when the time
ran out first: what tests/lg-judge.c prints."
  (let ((r (parse text)))
    (cond ((result-timed-out r) 2)
          ((plusp (result-linkages r)) 1)
          (t 0))))

(declaim (ftype (function ((or string pathname)) t) dump-dictionary))
(defun dump-dictionary (path)
  "Write the open dictionary, all of it, to PATH (lg_dict_dump in
c/link-grammar/lg-dict-dump.c): to compare the one Lisp read with C's."
  (unless *dictionary* (open-dictionary))
  (when (zerop (%dict-dump *dictionary* (namestring path)))
    (error "linkgram: cannot write ~A" path))
  t)

(declaim (ftype (function ((or string pathname) &key (:max-cost single-float) (:max-written fixnum)
                            (:max-clauses double-float))
                          t)
                dump-disjuncts))
(defun dump-disjuncts (path &key (max-cost 2.7f0) (max-written 200) (max-clauses 1d20))
  "Write the disjuncts of every expression of the open dictionary to PATH
(lg_dict_dump_disjuncts in c/link-grammar/lg-dict-dump.c), up to MAX-COST
(2.7, Link Grammar's default): those of an expression with at most
MAX-WRITTEN disjuncts written out, the others hashed; expressions that
would make more than MAX-CLAUSES clauses skipped.  To compare the ones
Lisp builds with C's."
  (unless *dictionary* (open-dictionary))
  (when (zerop (%dict-dump-disjuncts *dictionary* (namestring path) max-cost max-written max-clauses))
    (error "linkgram: cannot write ~A" path))
  t)

;; L-2.16a: a sentence with no C sentence (L-2.16e: loaded last, as it
;; makes the RESULT that PARSE gives)
(load (merge-pathnames "lisp-sentence.lisp" *load-truename*))
