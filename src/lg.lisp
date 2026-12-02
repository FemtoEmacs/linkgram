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
           #:*lisp-expression-prune* #:*lisp-tokenizer* #:*lisp-wordgraph* #:*lisp-flatten* #:*lisp-lookup* #:*linkage-limit*))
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

(defmacro defc (lisp-name c-name result &rest args)
  `(progn
     (declaim (inline ,lisp-name))
     (sb-alien:define-alien-routine (,c-name ,lisp-name) ,result ,@args)))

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
(defvar *regex-matches* 0 "How many times C asked Lisp to match a pattern.")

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

(sb-alien::define-alien-callable lg-regex-match sb-alien:int
    ((n sb-alien:int) (word utf8) (starts (* sb-alien:int)) (ends (* sb-alien:int)) (k sb-alien:int))
  (handler-case
      (let ((scanner (aref *patterns* n)) (word (coerce word 'simple-string)))
        (declare (type function scanner))
        (incf *regex-matches*)
        (multiple-value-bind (start end group-starts group-ends) (cl-ppcre:scan scanner word)
          (cond ((null start) 0)
                (t (dotimes (i k)
                     (multiple-value-bind (a b)
                         (cond ((= i 0) (values start end))
                               ((and group-starts (<= i (length group-starts)) (aref group-starts (1- i)))
                                (values (aref group-starts (1- i)) (aref group-ends (1- i))))
                               (t (values nil nil)))
                       (setf (sb-alien:deref starts i) (if a (utf8-offset word a) -1)
                             (sb-alien:deref ends i) (if b (utf8-offset word b) -1))))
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
(with-compilation-unit () (load (merge-pathnames "dict.lisp" *load-truename*)))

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
(with-compilation-unit ()
  (load (merge-pathnames "tokenize.lisp" *load-truename*))
  (load (merge-pathnames "wordgraph.lisp" *load-truename*))
  (load (merge-pathnames "lookup-exprs.lisp" *load-truename*)))

(defparameter *lisp-expression-prune* t
  "Initialize connector bounds and prune expressions in Lisp; NIL selects C.
Read when the dictionary opens.")
(load (merge-pathnames "exprune.lisp" *load-truename*))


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

(defvar *dictionary* nil "The open dictionary: a C pointer, or NIL.")
(defvar *options* nil "The parse options: a C pointer, or NIL.")

(defparameter *linkage-limit* 100
  "How many of a sentence's linkages C examines (post-processing) when it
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
  ;; the options first: setting the verbosity also quiets the dictionary's
  ;; messages (Link Grammar keeps it in a global)
  (let ((o (%options-create)))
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
  (install-expression-prune)
  (%set-data-dir (namestring (truename data)))
  (let ((d (%dictionary-create "en")))
    (when (zerop (sb-sys:sap-int d)) (error "linkgram: no English dictionary in ~A" data))
    (setf *dictionary* d))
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
(defun linkage-result (s text linkages null-count timed-out)
  "The best linkage of sentence S as a RESULT."
  (let ((l (%linkage-create 0 s *options*)))
    (when (zerop (sb-sys:sap-int l)) (error "linkgram: linkage_create failed on ~S" text))
    (unwind-protect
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
                           (read-tree (sb-alien::c-string-to-string tree-sap :utf-8 'character))
                        (%free-tree tree-sap))))
           (make-result text linkages timed-out words spans null-count links tree))
      (%linkage-delete l))))

(defun sentence-diagnostics (s r code)
  "Dictionary fallback candidates and omitted words are clues, not errors."
  (let ((unknown nil) (guessed nil) (omitted nil))
    (dotimes (i (%wg-length s))
      (loop for j from 0 for w = (%lx-gword s i j) until (null-sap w) do
        (let ((status (%tok-status w)) (word (%tok-subword w)))
          (cond ((logtest status 1) (pushnew word unknown :test #'string=))
                ((and (logtest status +ws-regex+) (not (logtest status +ws-indict+)))
                 (pushnew word guessed :test #'string=))))))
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

(declaim (ftype (function (string &key (:partial boolean) (:diagnostics boolean)) result) parse))
(defun parse (text &key partial diagnostics)
  "Parse TEXT, one sentence.  With PARTIAL, a sentence with no complete
linkage is parsed again letting words out, and its best partial linkage is
returned (RESULT-LINKAGES stays 0, RESULT-NULL-COUNT says how many words
were left out): what a grammar checker shows for a rejected sentence."
  (unless *dictionary* (open-dictionary))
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
