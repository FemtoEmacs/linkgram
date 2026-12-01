;;;; tokenize.lisp -- a sentence split into words, in Lisp.
;;;;
;;;; Stage L-1.4 of linkgram: a translation of the word splitting of
;;;; link-grammar/tokenize/tokenize.c (Link Grammar 5.13.2, LGPL 2.1):
;;;; separate_sentence() and separate_word(), with strip_left(),
;;;; strip_right(), issue_r_stripped(), split_mpunc(), morpheme_split(),
;;;; suffix_split(), mprefix_split(), the capitalization and the regex
;;;; guesses.  src/lg.lisp loads this file; when it opens the dictionary, C's
;;;; separate_sentence() calls TOKENIZE below for every sentence.
;;;;
;;;; The sentence is cut at white space into words; then each word is split
;;;; in every way the affix file allows: punctuation off its left
;;;; ("(word" -> "(" "word") and right ("word," -> "word" ","), units off a
;;;; number ("12ft" -> "12" "ft"), punctuation in its middle, contractions
;;;; and suffixes ("you've" -> "you" "'ve"), a lower-case version of a
;;;; capitalized word at the start of a sentence, and the dictionary's
;;;; patterns for a word it lacks.  Each way is an alternative, and the
;;;; parser chooses among them. Since L-1.5, src/wordgraph.lisp builds these
;;;; alternatives and flattens them into word slots; src/lookup-exprs.lisp
;;;; finds each word's rules. Only storage and primitive dictionary access
;;;; remain in the C bridge. Setting the L-1.5 switches to NIL retains the
;;;; L-1.4 C-backed stages for independent oracle comparisons.
;;;;
;;;; C works on UTF-8 bytes, this on characters: every comparison here is
;;;; one where both give the same answer (a UTF-8 string that ends with, or
;;;; starts with, another one does so at a character boundary); byte counts
;;;; are computed where C's arithmetic on them matters (mprefix_split), and
;;;; byte offsets from C (pattern matches, positions in the sentence) are
;;;; converted.  The character classes (white space, upper case, lower case)
;;;; are the C library's, in the dictionary's locale, as in C.  A sentence
;;;; that is not valid UTF-8 is left to C.  The spelling guesses are left out,
;;;; as in linkgram's C build (no Hunspell or Aspell).

(in-package #:linkgram)

(declaim (optimize (safety 1) (debug 1) (speed 1)))

(defmacro defsap (lisp-name c-name result &rest args)
  "A C function whose pointer arguments are system-area-pointers."
  `(defc ,lisp-name ,c-name ,result
     ,@(mapcar (lambda (a) (if (eq (second a) :sap) (list (first a) 'sb-sys:system-area-pointer) a)) args)))

(defc %set-tokenizer "lg_set_tokenizer" sb-alien:void (f sb-sys:system-area-pointer))
(defsap %wg-enable "lg_wg_enable" sb-alien:void (s :sap))
(defsap %wg-has-error "lg_wg_has_error" sb-alien:int (s :sap))
(defsap %tok-orig "lg_tok_orig" sb-sys:system-area-pointer (s :sap))
(defsap %tok-flags "lg_tok_flags" sb-alien:int (s :sap))
(defsap %tok-is-space "lg_tok_is_space" sb-alien:int (s :sap) (wc sb-alien:int))
(defsap %tok-is-upper "lg_tok_is_upper" sb-alien:int (s :sap) (wc sb-alien:int))
(defsap %tok-to-lower "lg_tok_to_lower" sb-alien:int (s :sap) (wc sb-alien:int))
(defsap %tok-wordgraph-create "lg_tok_wordgraph_create" sb-alien:void (s :sap))
(defsap %tok-wordgraph-terminator "lg_tok_wordgraph_terminator" sb-alien:void (s :sap))
(defsap %tok-wordgraph-delete "lg_tok_wordgraph_delete" sb-alien:void (s :sap))
(defsap %tok-add-gword "lg_tok_add_gword" sb-alien:void
  (s :sap) (start sb-alien:int) (end sb-alien:int) (w utf8) (mt sb-alien:int))
(defsap %tok-queue-word "lg_tok_queue_word" sb-sys:system-area-pointer (s :sap))
(defsap %tok-remqueue "lg_tok_remqueue" sb-alien:void (s :sap))
(defsap %tok-first-word "lg_tok_first_word" sb-sys:system-area-pointer (s :sap))
(defsap %tok-subword "lg_tok_subword" utf8 (w :sap))
(defsap %tok-status "lg_tok_status" sb-alien:unsigned-int (w :sap))
(defsap %tok-add-status "lg_tok_add_status" sb-alien:void (w :sap) (st sb-alien:unsigned-int))
(defsap %tok-step "lg_tok_step" sb-alien:int (w :sap))
(defsap %tok-set-step "lg_tok_set_step" sb-alien:void (w :sap) (step sb-alien:int))
(defsap %tok-morpheme-type "lg_tok_morpheme_type" sb-alien:int (w :sap))
(defsap %tok-set-morpheme-type "lg_tok_set_morpheme_type" sb-alien:void (w :sap) (mt sb-alien:int))
(defsap %tok-prev0 "lg_tok_prev0" sb-sys:system-area-pointer (w :sap))
(defsap %tok-next0 "lg_tok_next0" sb-sys:system-area-pointer (w :sap))
(defsap %tok-regex-name "lg_tok_regex_name" sb-sys:system-area-pointer (w :sap))
(defsap %tok-set-regex-name "lg_tok_set_regex_name" sb-alien:void (w :sap) (name :sap))
(defsap %tok-dict-has-word "lg_tok_dict_has_word" sb-alien:int (s :sap) (w utf8))
(defsap %tok-word-is-known "lg_tok_word_is_known" sb-alien:int (s :sap) (w utf8))
(defsap %tok-word-contains "lg_tok_word_contains" sb-alien:int (s :sap) (w utf8) (macro utf8))
(defc %tok-is-macro "lg_tok_is_macro" sb-alien:int (w utf8))
(defsap %tok-match-regex "lg_tok_match_regex" sb-sys:system-area-pointer (s :sap) (w utf8))
(defsap %tok-afclass-length "lg_tok_afclass_length" sb-alien:int (s :sap) (cn sb-alien:int))
(defsap %tok-afclass-nregexes "lg_tok_afclass_nregexes" sb-alien:int (s :sap) (cn sb-alien:int))
(defsap %tok-afclass-string "lg_tok_afclass_string" utf8 (s :sap) (cn sb-alien:int) (i sb-alien:int))
(defsap %tok-afclass-match "lg_tok_afclass_match" sb-alien:int
  (s :sap) (cn sb-alien:int) (rnum sb-alien:int) (w utf8) (start (* sb-alien:int)) (end (* sb-alien:int)))
(defsap %tok-anysplit "lg_tok_anysplit" sb-alien:int (s :sap) (w :sap))
(defsap %tok-issue "lg_tok_issue" sb-sys:system-area-pointer
  (s :sap) (unsplit :sap) (label utf8)
  (prefnum sb-alien:int) (prefix :sap) (stemnum sb-alien:int) (stem :sap)
  (suffnum sb-alien:int) (suffix :sap))
(defsap %tok-tokenization-done "lg_tok_tokenization_done" sb-alien:void (s :sap) (w :sap))
(defsap %tok-set-alt-status "lg_tok_set_alt_status" sb-alien:void (s :sap) (w :sap))
(defsap %tok-alt-word-at "lg_tok_alt_word_at" sb-sys:system-area-pointer
  (s :sap) (w :sap) (position sb-alien:unsigned-int))
(defsap %tok-contraction-warning "lg_tok_contraction_warning" sb-alien:void (s :sap) (w utf8))

;;; Link Grammar's constants (tok-structures.h, dict-affix.h)

(defconstant +mt-word+ 1)
(defconstant +mt-feature+ 2)
(defconstant +mt-infrastructure+ 3)
(defconstant +mt-wall+ 4)
(defconstant +mt-contr+ 9)
(defconstant +ws-regex+ 2)
(defconstant +ws-spell+ 4)
(defconstant +ws-runon+ 8)
(defconstant +ws-indict+ 64)
(defconstant +ws-firstupper+ 128)
(defconstant +ts-done+ 6)
(defconstant +afdict-rpunc+ 0)
(defconstant +afdict-lpunc+ 1)
(defconstant +afdict-mpunc+ 2)
(defconstant +afdict-units+ 3)
(defconstant +afdict-suf+ 4)
(defconstant +afdict-pre+ 5)
(defconstant +afdict-mpre+ 6)
(defconstant +afdict-quotes+ 7)
(defconstant +afdict-bullets+ 8)
(defconstant +afdict-stemsubscr+ 10)
(defconstant +max-strip+ 10)
(defconstant +max-strip-alt+ 5)

(defparameter +subscript-mark+ (code-char 3) "SUBSCRIPT_MARK: a dictionary word's dot, inside.")

(declaim (type sb-sys:system-area-pointer *sent*))
(defvar *sent* (sb-sys:int-sap 0) "The sentence being split.")
(declaim (type fixnum *flags*))
(defvar *flags* 0 "lg_tok_flags() of the sentence's dictionary.")

(declaim (inline null-sap flag))
(defun null-sap (p) (zerop (sb-sys:sap-int p)))
(defun flag (bit) (logtest bit *flags*))

;;; UTF-8

(declaim (ftype (function (sb-sys:system-area-pointer) (or null simple-string)) read-utf8))
(defun read-utf8 (p)
  "The NUL-terminated string at P, or NIL when it is not valid UTF-8."
  (let ((bytes (loop for i from 0 for b = (sb-sys:sap-ref-8 p i) until (zerop b) collect b)))
    (handler-case
        (coerce (sb-ext:octets-to-string (coerce bytes '(vector (unsigned-byte 8)))
                                         :external-format '(:utf-8 :replacement nil))
                'simple-string)
      (error () nil))))

(declaim (ftype (function (character) fixnum) char-bytes))
(defun char-bytes (ch)
  (let ((code (char-code ch)))
    (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4))))

(declaim (ftype (function (string &optional fixnum fixnum) fixnum) byte-length))
(defun byte-length (s &optional (start 0) (end (length s)))
  (loop for i from start below end sum (char-bytes (char s i)) fixnum))

(declaim (ftype (function (string fixnum) fixnum) byte->char))
(defun byte->char (s byte)
  "The character index of S at its byte offset BYTE."
  (let ((b 0))
    (declare (type fixnum b))
    (dotimes (i (length s) (length s))
      (when (>= b byte) (return i))
      (incf b (char-bytes (char s i))))))

;;; Small helpers of tokenize.c

(declaim (ftype (function (string) boolean) dict-has-word-p word-is-known-p))
(defun dict-has-word-p (w) (/= 0 (%tok-dict-has-word *sent* w)))
(defun word-is-known-p (w) (/= 0 (%tok-word-is-known *sent* w)))

(declaim (ftype (function (string) boolean) utf8-upper-p))
(defun utf8-upper-p (s)
  "is_utf8_upper(): is the first character upper case (the locale's)?"
  (and (plusp (length s)) (/= 0 (%tok-is-upper *sent* (char-code (char s 0))))))

(declaim (ftype (function (string) simple-string) downcase-first))
(defun downcase-first (s)
  "downcase_utf8_str(): S with its first character in lower case."
  (let ((out (copy-seq (coerce s 'simple-string))))
    (when (plusp (length out))
      (setf (char out 0) (code-char (%tok-to-lower *sent* (char-code (char out 0))))))
    out))

(declaim (ftype (function (string) fixnum) bare-length))
(defun bare-length (affix)
  "strcspn(affix, subscript mark): the affix without its subscript."
  (or (position +subscript-mark+ affix) (length affix)))

(declaim (ftype (function (fixnum) list) afclass))
(defun afclass (cn)
  "The affix class CN: (strings length nregexes)."
  (let ((n (%tok-afclass-length *sent* cn)))
    (list (coerce (loop for i below n collect (coerce (%tok-afclass-string *sent* cn i) 'simple-string))
                  'simple-vector)
          n
          (%tok-afclass-nregexes *sent* cn))))

(declaim (ftype (function (fixnum fixnum string) (values boolean fixnum fixnum)) afclass-match))
(defun afclass-match (cn rnum w)
  "matchspan_regex() with pattern RNUM of class CN on W: match, start, end
(characters)."
  (sb-alien:with-alien ((start sb-alien:int 0) (end sb-alien:int 0))
    (if (/= 0 (%tok-afclass-match *sent* cn rnum w (sb-alien:addr start) (sb-alien:addr end)))
        (values t (byte->char w start) (byte->char w end))
        (values nil 0 0))))

(declaim (ftype (function (string) boolean) contraction-word-p))
(defun contraction-word-p (s)
  "is_contraction_word()."
  (and (not (flag 8))
       (or (search "'" s) (search "’" s))
       t))

(declaim (ftype (function (string) (or null sb-sys:system-area-pointer)) match-regex))
(defun match-regex (w)
  (let ((p (%tok-match-regex *sent* w)))
    (if (null-sap p) nil p)))

(declaim (ftype (function (sb-sys:system-area-pointer) simple-string) c-string))
(defun c-string (p) (coerce (sb-alien::c-string-to-string p :utf-8 'character) 'simple-string))

(declaim (ftype (function (string sb-sys:system-area-pointer) boolean) regex-guess))
(defun regex-guess (word gword)
  "regex_guess()."
  (let ((name (match-regex word)))
    (when (and name (dict-has-word-p (c-string name)))
      (%tok-add-status gword +ws-regex+)
      (%tok-set-regex-name gword name)
      t)))

(declaim (ftype (function (string) boolean) entity-p common-entity-p))
(defun entity-p (s)
  "is_entity()."
  (or (= 1 (%tok-word-contains *sent* s "<marker-entity>"))
      (let ((name (match-regex s)))
        (and name (/= 0 (%tok-word-contains *sent* (c-string name) "<marker-entity>"))))))
(defun common-entity-p (s)
  (= 1 (%tok-word-contains *sent* s "<marker-common-entity>")))

(declaim (ftype (function (list) sb-sys:system-area-pointer) string-array))
(defun string-array (strings)
  "A C array of C strings (to free with FREE-STRING-ARRAY)."
  (let* ((n (length strings))
         (a (sb-alien:make-alien sb-sys:system-area-pointer (max 1 n))))
    (loop for s in strings for i from 0
          do (setf (sb-alien:deref a i)
                   (sb-alien:alien-sap (sb-alien:make-alien-string s :external-format :utf-8))))
    (sb-alien:alien-sap a)))

(declaim (ftype (function (sb-sys:system-area-pointer fixnum) t) free-string-array))
(defun free-string-array (p n)
  (let ((a (sb-alien:sap-alien p (* sb-sys:system-area-pointer))))
    (dotimes (i n) (sb-alien:free-alien (sb-alien:sap-alien (sb-alien:deref a i) (* sb-alien:char))))
    (sb-alien:free-alien a)))

(declaim (ftype (function (sb-sys:system-area-pointer string list list list) sb-sys:system-area-pointer) issue))
(defun issue (unsplit label prefixes stems suffixes)
  "issue_word_alternative(): the alternative PREFIXES STEMS SUFFIXES of the
word UNSPLIT (a Gword); its first word, or a null pointer."
  (let ((p (string-array prefixes)) (s (string-array stems)) (x (string-array suffixes)))
    (unwind-protect
         (let ((result (%tok-issue *sent* unsplit label (length prefixes) p (length stems) s (length suffixes) x)))
           (when (/= 0 (%wg-has-error *sent*)) (error "Wordgraph callback failed"))
           result)
      (free-string-array p (length prefixes))
      (free-string-array s (length stems))
      (free-string-array x (length suffixes)))))

;;; strip_left(), strip_right(), issue_r_stripped(), split_mpunc()

(declaim (ftype (function (simple-string simple-vector) (values fixnum fixnum)) strip-left))
(defun strip-left (w stripped)
  "strip_left(): the punctuation off W's left, into STRIPPED; the position
in W where the rest starts, and how many were stripped."
  (unless (flag 4) (return-from strip-left (values 0 0)))
  (destructuring-bind (strings l nregexes) (afclass +afdict-lpunc+)
    (declare (type simple-vector strings) (type fixnum l nregexes))
    (let ((pos 0) (n 0) (i 0))
      (declare (type fixnum pos n i))
      (loop
        (let ((rnum 0))
          (declare (type fixnum rnum))
          (setf i 0)
          (loop while (< i l)
                do (let ((match nil) (affix "") (sz 0) (rest (subseq w pos)))
                     (if (< i (- l nregexes))
                         (progn
                           (setf affix (svref strings i) sz (bare-length affix))
                           (when (>= (length rest) sz)
                             (setf match (string= rest affix :end1 sz :end2 sz))))
                         (progn
                           (multiple-value-bind (found start end) (afclass-match +afdict-lpunc+ rnum rest)
                             (when (and found (/= start 0)) (setf found nil))
                             (when found
                               (setf sz (- end start) affix (subseq rest 0 sz) match t)))
                           (incf rnum)))
                     (when match
                       (setf (svref stripped n) affix)
                       (incf n)
                       (incf pos sz)
                       (return)))
                   (incf i)))
        (unless (and (/= i l) (< n (1- +max-strip+))) (return)))
      (values pos n))))

(declaim (ftype (function (simple-string fixnum simple-array fixnum fixnum boolean)
                          (values boolean fixnum fixnum))
                strip-right))
(defun strip-right (w wend stripped n classnum rootdigit)
  "strip_right(): punctuation or units (CLASSNUM) off the right of W, up to
WEND, into STRIPPED (alternatives x positions) from position N: whether
something was stripped, the new end and the new count."
  (unless (flag 4) (return-from strip-right (values nil wend n)))
  (when (>= n (1- +max-strip+)) (return-from strip-right (values nil wend n)))
  (destructuring-bind (rword l nregexes) (afclass classnum)
    (declare (type simple-vector rword) (type fixnum l nregexes))
    (let ((temp wend) (nrs 0) (i 0))
      (declare (type fixnum temp nrs i))
      (loop
        (let ((altn 0) (rnum 0))
          (declare (type fixnum altn rnum))
          (setf i 0)
          (loop while (< i l)
                do (if (< i (- l nregexes))
                       (let* ((te (svref rword i)) (len (bare-length te)))
                         (when (and (>= temp len) (string= w te :start1 (- temp len) :end1 temp :end2 len))
                           (block found
                             (when (= altn 0)
                               (setf (aref stripped 1 (+ n nrs)) nil)
                               (cond ((and (< len (length te)) (char= (char te len) +subscript-mark+))
                                      (setf (aref stripped 0 (+ n nrs)) (subseq te 0 len)))
                                     (t (setf (aref stripped 0 (+ n nrs)) te)
                                        (incf nrs)
                                        (decf temp len)
                                        (return)))
                               (setf altn 1))
                             (setf (aref stripped altn (+ n nrs)) te)
                             (when (< altn (1- +max-strip-alt+))
                               (setf (aref stripped (1+ altn) (+ n nrs)) nil))
                             (let ((next (and (< (1+ i) l) (svref rword (1+ i)))))
                               (if (and next (>= (length next) len) (string= next te :end1 len :end2 len))
                                   (progn
                                     (incf altn)
                                     (when (>= altn +max-strip-alt+) (return)))
                                   (progn (incf nrs) (decf temp len) (return)))))))
                       (when (/= classnum +afdict-units+)
                         (let ((word (subseq w 0 temp)))
                           (multiple-value-bind (found start end) (afclass-match classnum rnum word)
                             (when (and found (/= end (length word))) (setf found nil))
                             (when found
                               (setf (aref stripped 0 (+ n nrs)) (subseq word start)
                                     (aref stripped 1 (+ n nrs)) nil)
                               (incf nrs)
                               (decf temp (- end start))
                               (return))
                             (incf rnum)))))
                   (incf i)))
        (unless (and (< i l) (> temp 0) rootdigit (< (+ n nrs) +max-strip+)) (return)))
      (let ((sz temp))
        (when (and (= sz 0) (= nrs 1)) (return-from strip-right (values nil wend n)))
        (when (and rootdigit (> sz 0) (not (char<= #\0 (char w (1- temp)) #\9)))
          (return-from strip-right (values nil wend n)))
        (values (> nrs 0) temp (+ n nrs))))))

(declaim (ftype (function (sb-sys:system-area-pointer string simple-array fixnum string) t) issue-r-stripped))
(defun issue-r-stripped (unsplit w r-stripped n label)
  "issue_r_stripped(): the alternative W followed by the stripped tokens
(the last stripped first), and the subscripted alternatives of each."
  (let* ((rtokens (append (if (plusp (length w)) (list w) '())
                          (loop for i from (1- n) downto 0 collect (aref r-stripped 0 i))))
         (ntokens (length rtokens))
         (alt (issue unsplit label '() rtokens '())))
    (wg-status-alt *sent* alt)
    (dotimes (i n)
      (let ((position (- n i 1)))
        (when (> ntokens n) (incf position))
        (let ((add-alt (wg-ordinal *sent* alt position)))
          (when (null-sap add-alt) (return-from issue-r-stripped nil))
          (%tok-set-step add-alt +ts-done+)
          ;; a subscripted alternative is not a substring of its word: its
          ;; label starts with ~ (REPLACEMENT_MARK) for the positions' sake
          (let ((replabel (let ((l (copy-seq label)))
                            (when (aref r-stripped 1 i) (setf (char l 0) #\~))
                            l)))
            (loop for k from 1 below +max-strip-alt+
                  while (aref r-stripped k i)
                  do (wg-finish-alt
                      *sent* (issue add-alt replabel '() (list (aref r-stripped k i)) '())))))))))

(declaim (ftype (function (simple-vector fixnum fixnum fixnum string) (values boolean fixnum fixnum)) mpunc-find))
(defun mpunc-find (strings l nregexes rnum w)
  "mpunc_find(): the fixed MPUNC strings (RNUM < 0) or pattern RNUM in W,
not at its start or end: found, start, end."
  (multiple-value-bind (found start end)
      (if (< rnum 0)
          ;; matchspan_fixed(): the first affix found, at its first place
          ;; after W's first character
          (block fixed
            (dotimes (i (- l nregexes) (values nil 0 0))
              (let* ((affix (svref strings i)) (sz (bare-length affix)))
                (loop for f-start from 1 below (length w)
                      do (let ((f-end (+ f-start sz)))
                           (when (> f-end (length w)) (return))
                           (when (string= w affix :start1 f-start :end1 f-end :end2 sz)
                             (return-from fixed (values t f-start f-end))))))))
          (afclass-match +afdict-mpunc+ rnum w))
    (if (and found (or (= start 0) (= end (length w))))
        (values nil start end)
        (values found start end))))

(declaim (ftype (function (simple-string) list) split-mpunc))
(defun split-mpunc (word)
  "split_mpunc(): WORD split at the punctuation in its middle, or ()."
  (unless (flag 4) (return-from split-mpunc '()))
  (when (<= (length word) 2) (return-from split-mpunc '()))
  (destructuring-bind (strings l nregexes) (afclass +afdict-mpunc+)
    (let ((split '()) (nsplit 0) (w word))
      (declare (type fixnum nsplit))
      (loop while (plusp (length w))
            do (let ((start most-positive-fixnum) (end 0))
                 (loop for rnum from -1 below nregexes
                       do (multiple-value-bind (found ms me) (mpunc-find strings l nregexes rnum w)
                            (when (and found (or (< ms start) (and (= ms start) (> me end))))
                              (setf start ms end me))))
                 (when (= start most-positive-fixnum) (return))
                 (let ((affix (if (= start end) nil (subseq w start end))))
                   (when (/= start 0)
                     (when (>= nsplit (1- +max-strip+)) (return-from split-mpunc '()))
                     (push (subseq w 0 start) split)
                     (incf nsplit))
                   (when affix
                     (when (>= nsplit (1- +max-strip+)) (return-from split-mpunc '()))
                     (push affix split)
                     (incf nsplit)))
                 (setf w (subseq w end))))
      (when (and (plusp nsplit) (plusp (length w)))
        (push w split))
      (nreverse split))))

;;; Affixes: suffix_split(), mprefix_split(), morpheme_split()

(declaim (ftype (function ((or null sb-sys:system-area-pointer) (or null string) string (or null string)) boolean)
                add-alternative-with-subscr))
(defun add-alternative-with-subscr (unsplit prefix word suffix)
  "add_alternative_with_subscr()."
  (destructuring-bind (stemsubscr count nregexes) (afclass +afdict-stemsubscr+)
    (declare (ignore nregexes) (type fixnum count))
    (let ((in-dict nil))
      (if (= count 0)
          (if unsplit
              (progn (setf in-dict t)
                     (issue unsplit "AWS" (if prefix (list prefix) '()) (list word) (if suffix (list suffix) '())))
              (setf in-dict (dict-has-word-p word)))
          (dotimes (si count)
            (let ((w (concatenate 'string word (svref stemsubscr si))))
              (when (dict-has-word-p w)
                (setf in-dict t)
                (when unsplit
                  (unless suffix (error "linkgram: a stem subscript with no suffix (C would crash)"))
                  (issue unsplit "AWS" (if prefix (list prefix) '()) (list w) (list suffix)))))))
      in-dict)))

(declaim (ftype (function ((or null sb-sys:system-area-pointer) string) boolean) suffix-split))
(defun suffix-split (unsplit w)
  "suffix_split(): W split into a stem and a suffix, or a prefix and the rest."
  (unless (flag 4) (return-from suffix-split nil))
  (destructuring-bind (prefix p-strippable p-nregexes) (afclass +afdict-pre+)
    (declare (ignore p-nregexes) (type fixnum p-strippable))
    (destructuring-bind (suffix s-strippable s-nregexes) (afclass +afdict-suf+)
      (declare (ignore s-nregexes) (type fixnum s-strippable))
      (let ((can-split nil) (len (length w)))
        (loop for i from 0 to s-strippable
              do (let ((did-split nil) (suflen 0) (suf nil))
                   (declare (type fixnum suflen))
                   (block this-suffix
                     (if (< i s-strippable)
                         (progn
                           (setf suf (svref suffix i) suflen (length suf))
                           (when (< len (1+ suflen)) (return-from this-suffix))
                           (when (string= w suf :start1 (- len suflen))
                             (let ((newword (subseq w 0 (- len suflen))))
                               (when (or (and (contraction-word-p w) (word-is-known-p newword))
                                         (dict-has-word-p newword))
                                 (setf did-split t)
                                 (when (add-alternative-with-subscr unsplit nil newword suf)
                                   (setf can-split t))))))
                         (setf suflen 0 suf nil))
                     (when (or did-split (= 0 suflen))
                       (dotimes (j p-strippable)
                         (let* ((pre (svref prefix j)) (prelen (length pre)))
                           (when (and (< (+ suflen prelen) len)
                                      (string= w pre :end1 prelen))
                             (let ((newword (subseq w prelen)))
                               (when (dict-has-word-p newword)
                                 (when (add-alternative-with-subscr unsplit pre newword suf)
                                   (setf can-split t)))))))))))
        can-split))))

(declaim (ftype (function ((or null sb-sys:system-area-pointer) simple-string) boolean) mprefix-split))
(defun mprefix-split (unsplit word)
  "mprefix_split(): the Hebrew prefixes (MPRE) of WORD."
  (unless (flag 4) (return-from mprefix-split nil))
  (destructuring-bind (mprefix mp-strippable nregexes) (afclass +afdict-mpre+)
    (declare (ignore nregexes) (type fixnum mp-strippable))
    (when (= 0 mp-strippable) (return-from mprefix-split nil))
    (let ((pseen (make-array mp-strippable :initial-element nil))
          (split-prefix (make-array 5 :initial-element ""))
          (split-prefix-i 0) (w word) (sz 0) (in-dict nil) (split-check (null unsplit))
          (vav "ו") (pfound -1) (i 0))
      (declare (type fixnum split-prefix-i sz pfound i))
      (flet ((vav-p (s) (and (plusp (length s)) (char= (char s 0) (char vav 0)))))
        (loop
          (setf pfound -1)
          (setf i 0)
          (loop while (< i mp-strippable)
                do (block this
                     (when (svref pseen i) (return-from this))
                     (when (and (> split-prefix-i 0) (vav-p (svref mprefix i)) (vav-p w))
                       (return-from this))
                     (let* ((pre (svref mprefix i)) (plen (length pre)))
                       ;; bytes, as C counts them
                       (setf sz (- (byte-length w) (byte-length pre)))
                       (when (and (>= (length w) plen) (string= w pre :end1 plen))
                         (when (= -1 pfound) (setf pfound i))
                         (let ((newword (subseq w plen)))
                           (when (and (not (vav-p pre)) (vav-p newword))
                             (unless (vav-p (subseq newword 1)) (return-from this))
                             (when (> (byte-length newword) 3) (setf newword (subseq newword 1))))
                           (setf (svref pseen i) t
                                 (svref split-prefix split-prefix-i) pre)
                           (when (= 0 sz)
                             (setf in-dict t)
                             (when split-check (return-from mprefix-split t))
                             (wg-finish-alt
                              *sent* (issue unsplit "MPW" (coerce (subseq split-prefix 0 (1+ split-prefix-i)) 'list) '() '()))
                             (return))
                           (when (word-is-known-p newword)
                             (setf in-dict t)
                             (when split-check (return-from mprefix-split t))
                             (wg-finish-alt
                              *sent* (issue unsplit "MPS" (coerce (subseq split-prefix 0 (1+ split-prefix-i)) 'list)
                                            (list newword) '())))))))
                   (incf i))
          (when (and (/= -1 pfound) (/= i pfound))
            (setf (svref split-prefix split-prefix-i) (svref mprefix pfound))
            (setf w (subseq w (length (svref mprefix pfound)))))
          (incf split-prefix-i)
          (unless (and (> sz 0) (/= -1 pfound) (< split-prefix-i 5)) (return))))
      in-dict)))

(declaim (ftype (function (fixnum string) boolean) in-afdict-class-p))
(defun in-afdict-class-p (cn s)
  "in_afdict_class(): is S's first character one of class CN's?"
  (and (/= 0 (%tok-afclass-length *sent* cn))
       (let ((chars (%tok-afclass-string *sent* cn 0)))
         (if (zerop (length s)) t (and (find (char s 0) chars) t)))))

(declaim (ftype (function (sb-sys:system-area-pointer) boolean) capitalizable-p))
(defun capitalizable-p (word)
  "is_capitalizable(): may WORD be capitalized by convention (after the
start of the sentence, a colon, a period, a bullet, a quote ...)?"
  (when (flag 16) (return-from capitalizable-p nil))
  (let* ((prev (%tok-prev0 word)) (mt (%tok-morpheme-type prev)))
    (when (or (= mt +mt-wall+) (= mt +mt-infrastructure+)) (return-from capitalizable-p t))
    (let ((p (%tok-subword prev)))
      (or (and (member p '(":" "." "..." "…" "?" "!" "？" "！") :test #'string=) t)
          (in-afdict-class-p +afdict-bullets+ p)
          (in-afdict-class-p +afdict-quotes+ p)))))

(declaim (ftype (function ((or null sb-sys:system-area-pointer) simple-string) boolean) morpheme-split))
(defun morpheme-split (unsplit word)
  "morpheme_split()."
  (if (and (flag 4) (< 0 (%tok-afclass-length *sent* +afdict-mpre+)))
      (mprefix-split unsplit word)
      (let ((can-split (suffix-split unsplit word)))
        (when (and unsplit (utf8-upper-p word) (capitalizable-p unsplit)
                   (not (logtest (%tok-status unsplit) (logior +ws-spell+ +ws-runon+))))
          (when (suffix-split unsplit (downcase-first word)) (setf can-split t)))
        can-split)))

(declaim (ftype (function (boolean sb-sys:system-area-pointer string) t) issue-dictcap))
(defun issue-dictcap (is-cap unsplit word)
  "issue_dictcap()."
  (let ((altp (issue unsplit "~dictcap" '() (list (if is-cap "<1stCAP>" "<nonCAP>") word) '())))
    (when (null-sap altp)
      (%dict-message (format nil "Warning: Word ~A: Internal error: Issuing ~A failed~%"
                             word (if is-cap "<1stCAP>" "<nonCAP>")))
      (return-from issue-dictcap nil))
    (%tok-add-status altp +ws-indict+)
    (%tok-set-morpheme-type altp +mt-feature+)
    (%tok-set-step altp +ts-done+)
    (let ((name (%tok-regex-name unsplit)))
      (if (and is-cap (not (null-sap name)))
          (let ((next (%tok-next0 altp)))
            (%tok-add-status next +ws-regex+)
            (%tok-set-regex-name next name))
          (%tok-add-status altp +ws-firstupper+)))))

;;; separate_word()

(declaim (ftype (function (sb-sys:system-area-pointer) t) separate-word))
(defun separate-word (unsplit)
  "separate_word(): the word UNSPLIT split in every possible way, each an
alternative of it in the Wordgraph."
  (let* ((word (coerce (%tok-subword unsplit) 'simple-string))
         (word-is-known nil) (word-can-split nil) (word-can-lrmsplit nil)
         (lc-word-is-in-dict nil) (downcase "")
         (x-stripped (make-array +max-strip+ :initial-element nil))
         (n-stripped 0))
    (declare (type fixnum n-stripped))
    (when (dict-has-word-p word)
      (issue unsplit "W" '() (list word) '())
      (%tok-add-status unsplit +ws-indict+)
      (setf word-is-known t)
      (when (and (flag 32) (/= 0 (%tok-is-macro word)))
        (%tok-set-step unsplit +ts-done+)))

    (unless (or (logtest (%tok-status unsplit) (logior +ws-spell+ +ws-runon+))
                (= (%tok-step unsplit) +ts-done+))
      (when (= (%tok-morpheme-type unsplit) +mt-contr+)
        (unless word-is-known (%tok-contraction-warning *sent* word))
        (return-from separate-word nil))

      ;; left punctuation
      (multiple-value-bind (wp n) (strip-left word x-stripped)
        (setf n-stripped n)
        (when (/= wp 0)
          (when (>= n-stripped (1- +max-strip+)) (return-from separate-word nil))
          (when (< wp (length word))
            (setf (svref x-stripped n-stripped) (subseq word wp))
            (incf n-stripped))
          (issue unsplit "rL" '() (coerce (subseq x-stripped 0 n-stripped) 'list) '())
          (when (and (= wp (length word)) (= n-stripped 1))
            (return-from separate-word nil))
          (setf n-stripped 0 word-can-lrmsplit t)))

      ;; right punctuation and units
      (let ((r-stripped (make-array (list +max-strip-alt+ +max-strip+) :initial-element nil))
            (wend (length word)) (units-wend nil) (units-n-stripped 0)
            (seen-word "") (temp-word "") (stripped nil))
        (declare (type fixnum wend units-n-stripped))
        (loop
          (let ((temp-n n-stripped) (temp-wend wend))
            (multiple-value-setq (stripped wend n-stripped)
              (strip-right word wend r-stripped n-stripped +afdict-rpunc+ nil))
            (when stripped
              (setf temp-word (subseq word 0 wend))
              (when (dict-has-word-p temp-word) (return))
              (setf wend temp-wend n-stripped temp-n)))
          (setf units-wend wend units-n-stripped n-stripped)
          (multiple-value-setq (stripped wend n-stripped)
            (strip-right word wend r-stripped n-stripped +afdict-units+ t))
          (unless stripped
            (setf units-wend nil)
            (multiple-value-setq (stripped wend n-stripped)
              (strip-right word wend r-stripped n-stripped +afdict-rpunc+ nil)))
          (setf temp-word (subseq word 0 wend))
          (when (string= temp-word seen-word) (return))
          (setf seen-word temp-word)
          (unless (and (null units-wend) stripped (/= wend 0) (not (dict-has-word-p temp-word)))
            (return)))
        (when (>= n-stripped (1- +max-strip+)) (return-from separate-word nil))
        (when (and (/= units-n-stripped 0) units-wend (/= units-wend 0))
          (setf temp-word (subseq word 0 units-wend))
          (when (word-is-known-p temp-word)
            (issue-r-stripped unsplit temp-word r-stripped units-n-stripped "rR2")
            (setf word-can-lrmsplit t)))
        (when (> n-stripped 0)
          (setf temp-word (subseq word 0 wend))
          (when (or (not (word-is-known-p word)) (= wend 0) (word-is-known-p temp-word))
            (issue-r-stripped unsplit temp-word r-stripped n-stripped "rR3")
            (setf word-can-lrmsplit t)))))

    ;; punctuation in the middle
    (let ((split (split-mpunc word)))
      (when split
        (issue unsplit "M" '() split '())
        (setf word-can-lrmsplit t)))

    (when (and (flag 8) (not word-can-lrmsplit))
      (%tok-anysplit *sent* unsplit))

    (setf word-can-split (morpheme-split unsplit word))

    (when (and (not word-is-known) (or (not word-can-split) (contraction-word-p word)))
      (regex-guess word unsplit))

    ;; capitalization
    (when (utf8-upper-p word)
      (if (not (flag 64))
          (let ((capitalizable (capitalizable-p unsplit)))
            (when capitalizable
              (setf downcase (downcase-first word)
                    lc-word-is-in-dict (dict-has-word-p downcase))
              (when lc-word-is-in-dict
                (let ((lc (issue unsplit "LC" '() (list downcase) '())))
                  (when (null-sap lc)
                    (%dict-message (format nil "Warning: Word ~A: Internal error: Issuing lc failed~%" downcase))
                    (return-from separate-word nil))
                  (%tok-add-status lc +ws-firstupper+))))
            (when (and (not word-can-split) (not word-is-known)
                       (or (not capitalizable)
                           (and lc-word-is-in-dict
                                (or (common-entity-p downcase) (entity-p word)))))
              (unless (null-sap (%tok-regex-name unsplit))
                (issue unsplit "REuc" '() (list word) '())
                (setf word-is-known t)))
            (when lc-word-is-in-dict (setf word-is-known t)))
          (progn
            (unless (and (dict-has-word-p "<1stCAP>") (dict-has-word-p "<nonCAP>"))
              (%dict-message (format nil "Error: Missing <1stCAP>/<nonCAP>in the dict~%"))
              (return-from separate-word nil))
            (let ((name (%tok-regex-name unsplit)))
              (when (and (not (logtest (%tok-status unsplit) +ws-indict+))
                         (not (null-sap name))
                         (search "CAPITALIZED" (c-string name)))
                (issue-dictcap t unsplit word)))
            (setf downcase (downcase-first word))
            (when (word-is-known-p downcase)
              (issue-dictcap nil unsplit downcase))
            (setf word-is-known t))))

    ;; a pattern's guess for a word the dictionary lacks
    (unless (or word-is-known lc-word-is-in-dict
                (and word-can-split (not (contraction-word-p word))))
      (unless (null-sap (%tok-regex-name unsplit))
        (issue unsplit "RE" '() (list word) '())))
    nil))

;;; separate_sentence()

(declaim (type fixnum *sentences-tokenized*))
(defvar *sentences-tokenized* 0 "How many sentences the Lisp tokenizer split.")

(declaim (ftype (function (sb-sys:system-area-pointer) fixnum) tokenize))
(defun tokenize (sent)
  "separate_sentence(): 1 when the sentence has words, 0 when not, -1 to
leave it to C (it is not valid UTF-8)."
  (let* ((*sent* sent)
         (text (read-utf8 (%tok-orig sent))))
    (when (null text) (return-from tokenize -1))
    (let ((*flags* (%tok-flags sent)) (n (length text)) (i 0)
          (bytes (make-array (1+ (length text)) :element-type 'fixnum)))
      (declare (type fixnum n i))
      (incf *sentences-tokenized*)
      (%wg-enable sent)
      ;; the byte offset of each character, for the words' positions
      (loop with b fixnum = 0 for k from 0 below n
            do (setf (aref bytes k) b) (incf b (char-bytes (char text k)))
            finally (setf (aref bytes n) b))
      (if *lisp-wordgraph* (wg-create sent) (%tok-wordgraph-create sent))
      (when (flag 1) (if *lisp-wordgraph* (wg-add-sentence-word sent -1 -1 "LEFT-WALL" +mt-wall+)
                     (%tok-add-gword sent -1 -1 "LEFT-WALL" +mt-wall+)))
      (flet ((space-p (k) (/= 0 (%tok-is-space sent (char-code (char text k))))))
        (loop
          (loop while (and (< i n) (space-p i)) do (incf i))
          (when (>= i n) (return))
          (let ((j i))
            (declare (type fixnum j))
            (loop while (and (< j n) (not (space-p j))) do (incf j))
            (if *lisp-wordgraph* (wg-add-sentence-word sent (aref bytes i) (aref bytes j) (subseq text i j) +mt-word+)
                (%tok-add-gword sent (aref bytes i) (aref bytes j) "" +mt-word+))
            (setf i j)
            (when (>= i n) (return)))))
      (when (flag 2) (if *lisp-wordgraph* (wg-add-sentence-word sent -1 -1 "RIGHT-WALL" +mt-wall+)
                     (%tok-add-gword sent -1 -1 "RIGHT-WALL" +mt-wall+)))
      (if *lisp-wordgraph* (wg-terminator sent) (%tok-wordgraph-terminator sent))
      (loop for word = (%tok-queue-word sent)
            until (null-sap word)
            do (if (= (%tok-step word) +ts-done+)
                   (if *lisp-wordgraph* (wg-remqueue sent) (%tok-remqueue sent))
                   (progn (separate-word word)
                          (%tok-set-step word +ts-done+))))
      ;; a word of the sentence, not only the walls?
      (loop for word = (%tok-first-word sent) then (%tok-next0 word)
            until (null-sap (%tok-next0 word))
            do (let ((mt (%tok-morpheme-type word)))
                 (when (and (/= mt +mt-infrastructure+) (/= mt +mt-wall+))
                   (return-from tokenize 1))))
      (%tok-wordgraph-delete sent)
      0)))

(sb-alien::define-alien-callable lg-tokenize sb-alien:int ((sent sb-sys:system-area-pointer))
  (handler-case (tokenize sent)
    (error (e)
      (ignore-errors (%dict-message (format nil "Error: linkgram: ~A~%" e)))
      0)))

(declaim (ftype (function () t) install-lisp-tokenizer uninstall-lisp-tokenizer))
(defun install-lisp-tokenizer ()
  "From now on, sentences are split into words here."
  (install-lisp-wordgraph)
  (%set-tokenizer (sb-alien:alien-sap (sb-alien::alien-callable-function 'lg-tokenize))))

(defun uninstall-lisp-tokenizer ()
  "C splits the sentences again (for the comparison with C)."
  (uninstall-lisp-wordgraph)
  (%set-tokenizer (sb-sys:int-sap 0)))
