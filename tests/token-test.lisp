;;;; token-test.lisp -- sentences split into words in Lisp against C's splitting.
;;;;
;;;; Run from the linkgram folder (make check runs it):
;;;;
;;;;   sbcl --script tests/token-test.lisp [SENTENCES]
;;;;
;;;; Stage L-1.4: src/tokenize.lisp splits sentences into words in place of
;;;; C's separate_sentence() and separate_word().  This splits every
;;;; sentence of SENTENCES (one a line; tests/token-sentences.txt by
;;;; default) twice, by C (the oracle) and by Lisp, through Link Grammar's
;;;; sentence_split(), and compares everything that came out
;;;; (lg_tok_dump(), c/link-grammar/lg-token-dump.c): every word of the
;;;; Wordgraph, with its string, place, label, type, status, regex and
;;;; links, and the sentence's words as the parser gets them, with their
;;;; alternatives and dictionary entries.  Then it checks that a sentence
;;;; that is not valid UTF-8 is left to C.
;;;;
;;;; tests/token-sentences.txt: the English test corpora of Link Grammar
;;;; 5.13.2 (data/en/corpus-*.batch: basic, fixes, failures, biolg, voa,
;;;; fix-long, fix-needed; LGPL 2.1, as the rest of Link Grammar), their
;;;; commands and comments left out, then twenty sentences written for
;;;; this test (units, money, quotes, contractions, capitals, abbreviations,
;;;; bullets, emoticons).  The exit code is 0 when all agree.

(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)

(declaim (optimize (safety 1) (debug 1) (speed 1)))

(defc %sentence-split "sentence_split" sb-alien:int (s sb-sys:system-area-pointer) (o sb-sys:system-area-pointer))
(defc %tok-dump "lg_tok_dump" sb-sys:system-area-pointer (s sb-sys:system-area-pointer))
(defc %tok-dump-free "lg_tok_dump_free" sb-alien:void (p sb-sys:system-area-pointer))
(defc %sentence-create-bytes "sentence_create" sb-sys:system-area-pointer
  (text sb-sys:system-area-pointer) (d sb-sys:system-area-pointer))

(declaim (ftype (function (sb-sys:system-area-pointer boolean) (values fixnum string)) split-dump))
(defun split-dump (text lisp)
  "Split the sentence TEXT (a C string) with C's or Lisp's tokenizer: what
sentence_split() returned, and lg_tok_dump()."
  (if lisp (install-lisp-tokenizer) (uninstall-lisp-tokenizer))
  (let ((s (%sentence-create-bytes text *dictionary*)))
    (unwind-protect
         (let* ((rc (%sentence-split s *options*))
                (p (%tok-dump s)))
           ;; the bytes as they are (latin-1): a sentence need not be valid UTF-8
           (values rc (prog1 (sb-alien::c-string-to-string p :latin-1 'character) (%tok-dump-free p))))
      (%sentence-delete s))))

(declaim (ftype (function (string) list) compare-sentence))
(defun compare-sentence (sentence)
  "NIL when C and Lisp split SENTENCE alike, else (sentence c lisp)."
  (let ((text (sb-alien:make-alien-string sentence :external-format :utf-8)))
    (unwind-protect
         (multiple-value-bind (crc cdump) (split-dump (sb-alien:alien-sap text) nil)
           (multiple-value-bind (lrc ldump) (split-dump (sb-alien:alien-sap text) t)
             (if (and (= crc lrc) (string= cdump ldump))
                 nil
                 (list sentence (format nil "~D~%~A" crc cdump) (format nil "~D~%~A" lrc ldump)))))
      (sb-alien:free-alien text))))

(declaim (ftype (function (string string) string) first-difference))
(defun first-difference (a b)
  "The line where A and B start to differ, from each."
  (let ((i (or (mismatch a b) 0)))
    (flet ((line-at (s) (let* ((start (1+ (or (position #\Newline s :end (min i (length s)) :from-end t) -1)))
                               (end (or (position #\Newline s :start (min i (length s))) (length s))))
                          (subseq s start end))))
      (format nil "C:    ~A~%    Lisp: ~A" (line-at a) (line-at b)))))

(setf *max-parse-seconds* 1000)
(open-dictionary)
(let* ((file (or (second sb-ext:*posix-argv*)
                 (namestring (merge-pathnames "tests/token-sentences.txt" *root*))))
       (sentences (with-open-file (in file :external-format :utf-8)
                    (loop for line = (read-line in nil nil) while line
                          when (plusp (length (string-trim " " line))) collect line)))
       (failures nil))
  ;; Each module must agree independently, not just cancel another's error.
  (dolist (mode '(("L-1.4 baseline" nil nil nil)
                  ("Lisp Wordgraph" t nil nil)
                  ("Lisp flattening" nil t nil)
                  ("Lisp expression lookup" nil nil t)
                  ("L-1.5 complete" t t t)))
    (destructuring-bind (name graph flatten lookup) mode
      (let* ((*lisp-wordgraph* graph) (*lisp-flatten* flatten) (*lisp-lookup* lookup)
             (before (list *alternatives-built* *graphs-flattened* *sentences-looked-up*))
             (start (get-internal-real-time))
             (different (loop for text in sentences for diff = (compare-sentence text) when diff collect diff))
             (counts (mapcar #'- (list *alternatives-built* *graphs-flattened* *sentences-looked-up*) before)))
        (format t "~A: ~D/~D graphs, slots and expression digests match C (~,1F s); Lisp calls [alternatives/flatten/lookup] ~{~D~^/~}~%"
                name (- (length sentences) (length different)) (length sentences)
                (/ (- (get-internal-real-time) start) internal-time-units-per-second) counts)
        (loop for enabled in (list graph flatten lookup) for count in counts do
          (unless (if enabled (plusp count) (zerop count))
            (push (list name "The selected implementation did not run" count) failures)))
        (dolist (d (subseq different 0 (min 10 (length different))))
          (format t "  ~S~%    ~A~%" (first d) (first-difference (second d) (third d))))
        (when different (push (list name (length different)) failures)))))
  ;; Unequal paths at the terminator and nested punctuation exercise the
  ;; hierarchy ordering and the empty slots on shorter alternatives.
  (dolist (text '("" "   " "don't" "\"T\" this is a flattening test"
                  "The answer is \"don't\"." "John doesn't; Mary can't."
                  "I saw (\"12ft\") and [2]." "Kelvin can't read BRCA1-positive."))
    (let ((diff (compare-sentence text)))
      (when diff (push (list "boundary case" text (first-difference (second diff) (third diff))) failures))))
  (format t "Boundary cases: empty input, nested punctuation, unequal terminal paths and UTF-8~%")
  ;; U+FFFD is itself valid Unicode; only undecodable bytes leave Lisp.
  (let* ((before *sentences-tokenized*) (diff (compare-sentence "A literal � is valid UTF-8.")))
    (when (or diff (/= (1+ before) *sentences-tokenized*))
      (push "Valid U+FFFD was not tokenized correctly in Lisp" failures)))
  (format t "Literal U+FFFD: valid UTF-8 stays in Lisp~%")
  ;; Invalid input must use C for the whole pipeline, even with every Lisp
  ;; callback registered. Check all three new counters, not only the splitter.
  (let* ((bytes #(65 32 98 97 100 32 255 254 32 119 111 114 100 46 0))
         (text (sb-alien:make-alien (sb-alien:unsigned 8) (length bytes)))
         (before (list *sentences-tokenized* *alternatives-built* *graphs-flattened* *sentences-looked-up*)))
    (unwind-protect
         (progn
           (dotimes (i (length bytes)) (setf (sb-alien:deref text i) (aref bytes i)))
           (multiple-value-bind (crc cdump) (split-dump (sb-alien:alien-sap text) nil)
             (multiple-value-bind (lrc ldump) (split-dump (sb-alien:alien-sap text) t)
               (let ((ok (and (= crc lrc) (string= cdump ldump)
                              (equal before (list *sentences-tokenized* *alternatives-built* *graphs-flattened* *sentences-looked-up*)))))
                 (format t "Invalid UTF-8: ~:[FAIL~;all tokenizer stages left to C~]~%" ok)
                 (unless ok (push "Invalid UTF-8" failures))))))
      (sb-alien:free-alien text)))
  ;; Negative control: a changed rule cost, with the same entry name, must
  ;; change the dump. This checks that we really compare rules, not labels.
  (install-lisp-tokenizer)
  (let ((s (%sentence-create "I read it." *dictionary*)))
    (unwind-protect
         (progn
           (assert (= 0 (%sentence-split s *options*)))
           (let* ((p (%tok-dump s))
                  (before (prog1 (c-string p) (%tok-dump-free p)))
                  (e (%lx-xexp (%lx-slot s 0))))
             (%lx-cost e (+ 1.0f0 (%exp-cost e)))
             (let* ((p (%tok-dump s)) (after (prog1 (c-string p) (%tok-dump-free p))))
               (unless (and (search "exp=" before) (not (string= before after)))
                 (push "Expression digest missed a changed rule cost" failures))
               (format t "Rule-cost mutation: ~:[FAIL~;detected despite unchanged entry names~]~%" (not (string= before after))))))
      (%sentence-delete s)))
  ;; A callback failure after word splitting must fail, not silently retry
  ;; the C flattening algorithm on a partly changed sentence.
  (let ((saved (symbol-function 'wg-flatten)) (errors *tokenizer-errors*)
        (s (%sentence-create "I read it." *dictionary*)))
    (unwind-protect
         (progn
           (setf (symbol-function 'wg-flatten) (lambda (sent) (declare (ignore sent)) (error "expected flatten test failure")))
           (unless (= -1 (%sentence-split s *options*)) (push "C retried after callback failure" failures))
           (unless (> (length *tokenizer-errors*) (length errors)) (push "Missing callback error" failures))
           (format t "Injected flattening error: sentence rejected without a C retry~%"))
      (setf (symbol-function 'wg-flatten) saved *tokenizer-errors* errors)
      (%sentence-delete s)))
  (let ((saved (symbol-function 'wg-issue)) (errors *tokenizer-errors*)
        (s (%sentence-create "I read it." *dictionary*)))
    (unwind-protect
         (progn
           (setf (symbol-function 'wg-issue) (lambda (&rest args) (declare (ignore args)) (error "expected graph test failure")))
           (unless (= -1 (%sentence-split s *options*)) (push "C retried after graph callback failure" failures))
           (unless (> (length *tokenizer-errors*) (length errors)) (push "Missing graph callback error" failures))
           (format t "Injected graph error: sentence rejected without dereferencing a failed result~%"))
      (setf (symbol-function 'wg-issue) saved *tokenizer-errors* errors)
      (%sentence-delete s)))
  (when *tokenizer-errors* (push (list "Unexpected Lisp callback errors" *tokenizer-errors*) failures))
  (dolist (f failures) (format t "FAIL ~S~%" f))
  (sb-ext:exit :code (if failures 1 0)))
