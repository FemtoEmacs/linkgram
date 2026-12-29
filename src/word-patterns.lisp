;;;; L-2.17d: the word patterns (4.0.regex) and the affix file (4.0.affix),
;;;; read and prepared in Lisp.
;;;; Copyright (c) 2004 Daniel Sleator, David Temperley and John Lafferty.
;;;; Copyright (c) 2005 Sampo Pyysalo.
;;;; Copyright (c) 2008-2014 Linas Vepstas; 2014, 2015 Amir Plivatsky.
;;;; Translation under LGPL 2.1; see COPYING and the original C notices.
;;;;
;;;; The patterns guess the class of a word the dictionary lacks; the affix
;;;; file lists what is split off a word (punctuation, units, prefixes and
;;;; suffixes), in 17 classes.  Until L-2.17c C read both, prepared them and
;;;; kept them, and the import (src/token-data.lisp) read the affix classes
;;;; back.  Here AP-READ, called by C when the dictionary's words are read,
;;;; does what read-regex.c, load_regexes(), load_affix() and afdict_init()
;;;; do, in the same order and with the same messages, and leaves the result
;;;; in the ND-DICTIONARY for the import.
;;;;
;;;; C has neither the patterns nor the classes: a C reader of them goes
;;;; through lg_ap_views(), and Lisp gives C a copy then (AP-PUBLISH); no
;;;; parse does.  A dictionary that splits words at random (REGPARTS) gets
;;;; its copy at once, for anysplit.c.  *LISP-WORD-PATTERNS* NIL, or any of
;;;; the parts this needs left to C (AP-READY-P), has C read both files.
;;;; tests/word-patterns-test.lisp and tests/dict-test.lisp compare with C.
(in-package #:linkgram)
(declaim (optimize (safety 1) (debug 1) (speed 2)))

(defsap %ap-callbacks "lg_ap_callbacks" sb-alien:void (read :sap) (publish :sap))
(defsap %ap-shell "lg_ap_shell" sb-sys:system-area-pointer (d :sap) (name utf8))
(defsap %ap-pending "lg_ap_pending" sb-alien:int (d :sap))
(defsap %ap-views-now "lg_ap_views_now" sb-alien:int (d :sap))
(defsap %ap-clear-patterns "lg_ap_clear_patterns" sb-alien:void (d :sap))

(declaim (type fixnum *ap-dictionaries*))
(defvar *ap-dictionaries* 0 "Dictionaries whose patterns and affix file were read in Lisp.")

(defconstant +max-pattern-name+ 50 "MAX_REGEX_NAME_LENGTH in read-regex.c, in bytes.")
(defconstant +max-pattern+ 10240 "MAX_REGEX_LENGTH, in bytes.")
(defconstant +class-count+ 17 "AFDICT_NUM_ENTRIES in dict-affix.h.")
(defconstant +afdict-infixmark+ 9)
(defconstant +afdict-sanemorphism+ 11)
(defconstant +afdict-regparts+ 16)
(declaim (type simple-vector *class-names* *strippable*))
(defparameter *class-names*
  #("RPUNC" "LPUNC" "MPUNC" "UNITS" "SUF" "PRE" "MPRE" "QUOTES" "BULLETS" "INFIXMARK"
    "STEMSUBSCR" "SANEMORPHISM" "REGPRE" "REGMID" "REGSUF" "REGALTS" "REGPARTS")
  "afdict_classname[].")
(defparameter *strippable* (vector +afdict-units+ +afdict-lpunc+ +afdict-rpunc+ +afdict-mpunc+)
  "affix_strippable[]: the classes split off, in C's order.")

(declaim (ftype (function (string &rest t) (values)) ap-message))
(defun ap-message (control &rest arguments)
  "prt_error()."
  (%dict-message (apply #'format nil control arguments))
  (values))

(declaim (ftype (function (sb-sys:system-area-pointer) boolean) ap-ready-p))
(defun ap-ready-p (d)
  "Whether the patterns and affixes of the dictionary D can be Lisp's: its
words are, and so are the matching and the tokenizer's data."
  (let ((nd (gethash (td-id d) *native-dictionaries*)))
    (and *lisp-word-patterns* *lisp-regex* *lisp-storage* nd (nd-dictionary-index nd) t)))

;;; Patterns

(declaim (ftype (function (td-regex) boolean) ap-compile))
(defun ap-compile (r)
  "reg_comp() and check_capture_group(): R's scanner; NIL, with C's message,
when the pattern, or its capture group, is not valid."
  (flet ((scanner (pattern)
           (handler-case (link-grammar-regex:compile-pattern pattern)
             (error ()
               (ap-message "Error: Failed to compile regex: \"~A\" (pattern \"~A\") in Lisp~%"
                           (td-regex-name r) pattern)
               nil))))
    (let* ((pattern (coerce (the string (td-regex-pattern r)) 'simple-string))
           (group (td-regex-group r)) (scanner (scanner pattern)))
      (declare (fixnum group))
      (when (and scanner
                 (or (<= group 0) (scanner (format nil "~A\\~D" pattern group))))
        (setf (td-regex-scanner r) scanner)
        t))))

(declaim (ftype (function (octets fixnum) fixnum) ap-character-length))
(defun ap-character-length (v i)
  "utf8_charlen() at the byte I of V: 0 at its end, -1 when no character
starts there."
  (if (>= i (length v)) 0
      (let ((c (aref v i)))
        (cond ((zerop c) 0) ((< c #x80) 1) ((<= #xc2 c #xdf) 2) ((<= #xe0 c #xef) 3) ((<= #xf0 c #xf4) 4)
              (t -1)))))

(declaim (ftype (function (octets string fixnum string) (or null octets)) ap-expand))
(defun ap-expand (v file line name)
  "expand_character_ranges(): the pattern V with each range of characters of
two or more bytes that differ in the last byte only written out.  NIL,
with C's message, when V is not UTF-8.  C stops at a range it does not
write out, and leaves the rest of its buffer as it was."
  (let ((out (make-array (length v) :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (n (length v)) (p 0))
    (declare (fixnum n p))
    (labels ((byte-at (i) (declare (fixnum i)) (if (< i n) (aref v i) 0))
             (bad ()
               (ap-message "Error: File \"~A\", line ~D: \"~A\": Bad utf8 in definition.~%" file line name)
               (return-from ap-expand nil))
             (stop ()
               (return-from ap-expand
                 (if (< (length out) n) (concatenate 'octets out (subseq v (length out))) (coerce out 'octets)))))
      (loop
        (let* ((b p) (size (ap-character-length v b)))
          (declare (fixnum b size))
          (when (minusp size) (bad))
          (loop for i from b below (min n (+ b size)) do (vector-push-extend (aref v i) out))
          (incf p size)
          (when (and (> size 1) (= (byte-at p) (char-code #\-))
                     (not (member (byte-at (1+ p)) '(0 91 92 93)))) ; the end, [, \ or ]
            (incf p)
            (let ((end (ap-character-length v p)) (prefix (1- size)))
              (declare (fixnum end prefix))
              (when (minusp end) (bad))
              (when (or (/= size end)
                        (loop for i from 0 below prefix thereis (/= (byte-at (+ b i)) (byte-at (+ p i))))
                        (> (byte-at (+ b prefix)) (byte-at (+ p prefix))))
                (stop))
              (loop for last from (1+ (byte-at (+ b prefix))) to (byte-at (+ p prefix)) do
                (when (> (1+ size) (- +max-pattern+ (length out))) (return-from ap-expand v))
                (loop for i from b below (+ b prefix) do (vector-push-extend (aref v i) out))
                (vector-push-extend last out))
              (incf p size)))
          (when (zerop (byte-at p)) (return (coerce out 'octets))))))))

(declaim (ftype (function (string) (values list boolean)) ap-read-patterns))
(defun ap-read-patterns (file)
  "read_regex_file(): the patterns of FILE, in its order, as TD-REGEXes not
compiled; the second value is NIL, after C's message, when it cannot be
read."
  (let ((v (dr-file-octets file)) (i 0) (line 1) (expand t) (patterns '()))
    (declare (type (or null octets) v) (fixnum i line))
    (unless v
      (ap-message "Error: Cannot open regex file ~A.~%" file)
      (return-from ap-read-patterns (values nil nil)))
    (labels ((next () (if (< i (length v)) (prog1 (aref v i) (incf i)) -1))
             (space-p (c) (declare (fixnum c)) (or (= c 32) (<= 9 c 13)))
             (fail (what)
               (ap-message "Error: File \"~A\", line ~D: ~A~%" file line what)
               (return-from ap-read-patterns (values nil nil)))
             (after () ; the next byte that is no white space
               (let ((c (next)))
                 (declare (fixnum c))
                 (loop while (space-p c) do (when (= c 10) (incf line)) (setf c (next)))
                 c)))
      (loop
        (let ((c (after)) (name (make-array 50 :element-type '(unsigned-byte 8) :fill-pointer 0))
              (pattern (make-array 100 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
              (negative 0))
          (declare (fixnum c))
          (loop while (= c (char-code #\%)) do
            (loop until (or (= c -1) (= c 10)) do (setf c (next)))
            (incf line)
            (setf c (after)))
          (when (= c -1) (return (values (nreverse patterns) t)))
          ;; the name
          (loop
            (when (>= (length name) (1- +max-pattern-name+)) (fail "Regex name too long."))
            (vector-push c name)
            (setf c (next))
            (when (or (space-p c) (= c (char-code #\:)) (= c -1)) (return)))
          (loop while (space-p c) do (when (= c 10) (incf line)) (setf c (next)))
          (unless (= c (char-code #\:)) (fail "Regex missing colon."))
          (setf c (after))
          (when (= c (char-code #\!)) (setf negative 1 c (after)))
          (unless (= c (char-code #\/)) (fail "Regex missing leading slash."))
          ;; the pattern, to a slash with no backslash before it; \/ is a slash
          (loop with previous of-type fixnum = 0 do
            (when (> (length pattern) (1- +max-pattern+)) (fail "Regex too long."))
            (setf previous c c (next))
            (cond ((and (= c (char-code #\/)) (= previous (char-code #\\)))
                   (setf (aref pattern (1- (length pattern))) c))
                  ((or (= c (char-code #\/)) (= c -1)) (return))
                  (t (vector-push-extend c pattern))))
          (when (= c -1) (fail "Regex missing trailing slash."))
          (let ((name (dr-text (coerce name 'octets))) (pattern (coerce pattern 'octets)))
            (cond ((string= name "NO-EXPAND") (setf expand nil))
                  (t (let ((pattern (if expand (ap-expand pattern file line name) pattern)))
                       (unless pattern (return (values nil nil)))
                       (push (make-td-regex :name name :pattern (dr-text pattern) :neg negative :group -1)
                             patterns))))))))))

(declaim (ftype (function (list) simple-vector) ap-chain))
(defun ap-chain (patterns)
  "The compiled PATTERNS as the tokenizer's chain (src/tokenize.lisp)."
  (map 'simple-vector
       (lambda (r) (make-rx-node (td-regex-scanner r) (/= 0 (the fixnum (td-regex-neg r))) (td-regex-group r)
                                 (coerce (the string (td-regex-name r)) 'simple-string) 0))
       patterns))

(declaim (ftype (function (word-index string) boolean) ap-word-p))
(defun ap-word-p (index word)
  "dict_has_word()."
  (not (minusp (wi-exists index (wi-octets word)))))

;;; The affix file

(declaim (ftype (function (string) fixnum) ap-group))
(defun ap-group (s)
  "get_affix_regex_cg(): the capture group N of /regex/.\\N, else -1; the
dot may be the subscript mark, as the reader leaves it."
  (let ((end (position #\/ s :from-end t)))
    (if (and end (char= (char s 0) #\/) (>= end 3) (> (length s) (+ end 3))
             (or (char= (char s (1+ end)) #\.) (char= (char s (1+ end)) +subscript-mark+))
             (char= (char s (+ end 2)) #\\)
             (char<= #\0 (char s (+ end 3)) #\9))
        (- (char-code (char s (+ end 3))) (char-code #\0))
        -1)))

(defun ap-insert (b words e line)
  "load_affix(): WORDS go into the class their one connector names.  Each
class is a list, the last one read first: the order C gives it in
afdict_init()."
  (let ((classes (the simple-vector (dr-builder-classes b)))
        (con (when (= 3 (nd-expression-type e)) (condesc-string (nd-expression-descriptor e))))
        (file (%dict-name (dr-builder-dict b))))
    (dolist (node words)
      (unless con
        (ap-message "Warning: Word \"~A\" found near line ~D of ~A.~%~CWord has more than one connector.~%~CThis word will be ignored.~%"
                    (dr-node-word node) line file #\Tab #\Tab)
        (return))
      (let* ((octets (dr-node-octets node)) (class (position con *class-names* :test #'equal))
             ;; an idiom, such as a unit of two words: only its first word
             ;; can be split off a word
             (end (when (dr-underbar-p octets) (position (char-code #\_) octets :start 1))))
        (if class
            (push (if end (dr-text (subseq octets 0 end)) (dr-node-word node)) (svref classes class))
            (ap-message "Warning: Unknown class name ~A found near line ~D of ~A.~%~CThis class name will be ignored.~%"
                        con line file #\Tab)))))
  (values))

(declaim (ftype (function (sb-sys:system-area-pointer string) (or null simple-vector)) ap-read-classes))
(defun ap-read-classes (shell file)
  "dictionary_six() of the affix FILE: each class's list, or NIL after an
error.  SHELL is the dictionary C keeps for it."
  (let ((v (dr-file-octets file)) (classes (make-array +class-count+ :initial-element '())))
    (declare (type (or null octets) v))
    (unless v
      (ap-message "Error: Could not open dictionary \"~A\"~%" file)
      (return-from ap-read-classes nil))
    (let ((*dr-builder* (make-dr-builder shell (/= 0 (%nd-char-signed)) nil)))
      (setf (dr-builder-classes *dr-builder*) classes)
      (and (read-dictionary-text shell (dr-text (subseq v 0 (position 0 v)))) classes))))

(declaim (ftype (function (word-index character) (values list list)) ap-dictionary-affixes))
(defun ap-dictionary-affixes (index mark)
  "get_dict_affixes(): the prefixes (MARK last) and the suffixes (MARK
first) among the dictionary's words, from the last word to the first."
  (let ((words (word-index-words index)) (code (char-code mark))
        (last (make-array 0 :element-type '(unsigned-byte 8))) (prefixes '()) (suffixes '()))
    (declare (type octets last))
    (loop for i of-type fixnum from (1- (length words)) downto 0 do
      (let* ((word (the octets (svref words i))) (w (subseq word 0 (position 3 word :from-end t))) (n (length w)))
        (declare (type octets w))
        (unless (or (zerop n) (equalp w last))
          (cond ((= code (aref w 0)) (push (dr-text (subseq w 1)) suffixes))
                ((= code (aref w (1- n))) (push (dr-text (subseq w 0 (1- n))) prefixes)))
          (setf last w))))
    (values (nreverse prefixes) (nreverse suffixes))))

(declaim (ftype (function (list) list) ap-split-order))
(defun ap-split-order (strings)
  "STRINGS sorted by split_order(): the longest first (in bytes, without
subscript), so that 7gram loses gram before m; equal ones together; the
patterns last, in the file's order."
  (flet ((key (s)
           (let ((octets (wi-octets s)))
             (list s (and (minusp (ap-group s)) (subseq octets 0 (position 3 octets))))))
         (before (a b)
           (let ((x (second a)) (y (second b)))
             (declare (type (or null octets) x y))
             (cond ((null x) nil)
                   ((null y) t)
                   ((/= (length x) (length y)) (> (length x) (length y)))
                   (t (let ((i (mismatch x y))) (and i (< (aref x i) (aref y i)))))))))
    (mapcar #'first (stable-sort (mapcar #'key strings) #'before))))

(declaim (ftype (function (sb-sys:system-area-pointer simple-vector string word-index simple-vector) (or null td-affix))
                ap-prepare))
(defun ap-prepare (shell lists file index chain)
  "afdict_init(): the affix data of the class LISTS, or NIL after an error.
INDEX and CHAIN are the dictionary's words and patterns."
  (let ((pre-suf nil) (roots '()) (failed nil)
        (class-regexes (make-array +class-count+ :initial-element '())))
    (flet ((name (class) (svref *class-names* class)))
      ;; what marks a prefix or a suffix among the dictionary's words
      (let ((marks (svref lists +afdict-infixmark+)))
        (when (or (rest marks) (and marks (/= 1 (byte-length (first marks)))))
          (ap-message "Error: afdict_init: Invalid value for class ~A in file ~A (should have been one ASCII punctuation - ignored)~%"
                      (name +afdict-infixmark+) file)
          (setf marks '()))
        (cond ((null marks) (setf marks (list ""))) ; one that never matches
              ((or (svref lists +afdict-pre+) (svref lists +afdict-suf+)) (setf pre-suf t))
              (t (multiple-value-bind (prefixes suffixes)
                     (ap-dictionary-affixes index (char (the string (first marks)) 0))
                   (setf (svref lists +afdict-pre+) prefixes (svref lists +afdict-suf+) suffixes))))
        (setf (svref lists +afdict-infixmark+) marks))
      ;; the pattern of a word's morphemes
      (let ((morphemes (svref lists +afdict-sanemorphism+)))
        (when morphemes
          (let ((r (make-td-regex :name (name +afdict-sanemorphism+) :neg 0 :group -1
                                  :pattern (format nil "^(~A)+$" (first morphemes)))))
            (setf roots (list r))
            (unless (ap-compile r)
              (ap-message "Error: afdict_init: Failed to compile regex /~A/ in file \"~A\"~%"
                          (name +afdict-sanemorphism+) file)
              (setf failed t)))))
      (loop for class across *strippable* do
        (unless (= class +afdict-units+)
          (dolist (s (svref lists class))
            (declare (type simple-string s))
            (let ((group (ap-group s)))
              (unless (minusp group)
                ;; between the slash and the last five characters, /.\N and one
                (let ((r (make-td-regex :name s :neg 0 :group group
                                        :pattern (subseq s 1 (- (length s) 4)))))
                  (unless (ap-compile r)
                    (ap-message "Error: afdict_init: Class ~A in file ~A: regex \"~A\" Failed to compile~%"
                                (name class) file s)
                    (return-from ap-prepare nil))
                  (push r (svref class-regexes class))))))
          (setf (svref class-regexes class) (nreverse (svref class-regexes class))))
        (setf (svref lists class) (ap-split-order (svref lists class))))
      ;; what is split off must be a word (the units are the dictionary's)
      (loop for class across *strippable* unless (= class +afdict-units+) do
        (let ((unknown (loop for s in (svref lists class)
                             unless (or (not (minusp (ap-group s))) (ap-word-p index s)
                                        (let ((rn (rx-match chain (coerce (the string s) 'simple-string) -1)))
                                          (and rn (ap-word-p index (rx-node-name rn)))))
                               collect (substitute #\. +subscript-mark+ (the string s)))))
          (when unknown
            (ap-message "Warning: afdict_init: Class ~A in file ~A: Token(s) not in the dictionary:~{ \"~A\"~}~%"
                        (name class) file unknown))))
      ;; the characters of all the definitions together, in the first one
      (loop for class in (list +afdict-quotes+ +afdict-bullets+) for strings = (svref lists class) do
        (when (rest strings)
          (setf (svref lists class) (cons (apply #'concatenate 'string strings) (rest strings)))))
      (unless failed
        (make-td-affix :pointer shell :pre (if pre-suf 1 0) :roots roots :native t
                       :classes (map 'vector
                                     (lambda (strings regexes)
                                       (make-td-class :strings (map 'vector (lambda (s) (coerce (the string s) 'simple-string))
                                                                    strings)
                                                      :regexes (coerce (the list regexes) 'vector)))
                                     lists class-regexes))))))

;;; From C, in dictionary_six_str(), when the words are read

(declaim (ftype (function (sb-sys:system-area-pointer string string) (member -1 0 1)) ap-read)
         (ftype (function (sb-sys:system-area-pointer) (eql 1)) ap-publish))
(defun ap-read (d regex-file affix-file)
  "The patterns and affixes of the dictionary D: 1; 0 after an error; -1 to
have C read them."
  (unless (ap-ready-p d) (return-from ap-read -1))
  (let* ((nd (nd-state d)) (index (the word-index (nd-dictionary-index nd))))
    (multiple-value-bind (patterns read) (ap-read-patterns regex-file)
      (unless read (return-from ap-read 0))
      ;; load_regexes()
      (dolist (r patterns)
        (unless (ap-compile r) (return-from ap-read 0))
        (unless (ap-word-p index (td-regex-name r))
          (ap-message "Error: Regex name \"~A\" not found in dictionary!~%" (td-regex-name r))))
      (let* ((shell (%ap-shell d affix-file)) (lists (ap-read-classes shell affix-file)))
        (unless lists
          (ap-message "Error: Could not open affix file ~A~%" affix-file)
          (return-from ap-read 0))
        (let ((affix (ap-prepare shell lists affix-file index (ap-chain patterns))))
          (unless affix (return-from ap-read 0))
          (setf (nd-dictionary-patterns nd) (cons patterns affix))
          (incf *ap-dictionaries*)
          (cond ((zerop (length (td-class-strings (aref (td-affix-classes affix) +afdict-regparts+))))
                 (%ap-set-pending d)
                 1)
                ;; anysplit.c works on C's copy; when the classes do not suit
                ;; it, it has said why
                (t (handler-case (ap-publish d) (error () 0)))))))))

;;; For the tokenizer (src/tokenize.lisp): NIL when the data is C's

(declaim (ftype (function (sb-sys:system-area-pointer) (or null td-dictionary)) ap-state))
(defun ap-state (sent)
  "The data of SENT's dictionary, when its affixes are Lisp's."
  (let* ((state (gethash (td-id (if *ls* *dictionary* (%lx-dict sent))) *token-dictionaries*))
         (affix (and state (td-dictionary-affix state))))
    (and affix (td-affix-native affix) state)))

(defun ap-class (sent class)
  "The affix CLASS, as AFCLASS gives it."
  (let ((state (ap-state sent)))
    (when state
      (let ((c (aref (the vector (td-affix-classes (td-dictionary-affix state))) class)))
        (list (map 'simple-vector (lambda (s) (coerce (the string s) 'simple-string)) (td-class-strings c))
              (length (the vector (td-class-strings c))) (length (the vector (td-class-regexes c))))))))
(defun ap-class-chain (sent class n)
  "The chain of the affix CLASS's pattern N."
  (let ((state (ap-state sent)))
    (when state
      (ap-chain (list (aref (the vector (td-class-regexes (aref (the vector (td-affix-classes (td-dictionary-affix state)))
                                                                class)))
                            n))))))
(defun ap-dictionary-chain (sent)
  "The chain of the dictionary's patterns."
  (let ((state (ap-state sent))) (when state (ap-chain (td-dictionary-patterns state)))))
(defun ap-name-address (sent name)
  "The address of C's string of the pattern's NAME, for a word C keeps."
  (wi-with-c-string (wi-octets name)
    (lambda (text) (sb-sys:sap-int (%nd-intern (if *ls* *dictionary* (%lx-dict sent)) text)))))

(defun ap-infix (sent)
  "INFIX_MARK: the code of the mark of the prefixes and suffixes, or 0."
  (let ((state (ap-state sent)))
    (if (null state) (%wg-infix sent)
        (let* ((strings (the vector (td-class-strings (aref (the vector (td-affix-classes (td-dictionary-affix state)))
                                                            +afdict-infixmark+))))
               (mark (if (plusp (length strings)) (aref strings 0) "")))
          (declare (type string mark))
          (if (plusp (length mark)) (aref (wi-octets mark) 0) 0)))))
(defun ap-pre-suf (sent)
  "pre_suf_class_exists: 1 when the affix file lists prefixes or suffixes."
  (let ((state (ap-state sent)))
    (if state (td-affix-pre (td-dictionary-affix state)) (%wg-pre-suf sent))))
(defun ap-regex-morphology (sent options)
  "Whether the affix file has a pattern of a word's morphemes (1 or 0)."
  (let ((state (ap-state sent)))
    (if state (if (td-affix-roots (td-dictionary-affix state)) 1 0) (%lk-sent-info sent options 3))))

;;; A copy for C, when a C reader asks for it

(defun ap-publish (d)
  "Give C the patterns and affixes of the dictionary D as they are now."
  (let* ((state (gethash (td-id d) *token-dictionaries*))
         ;; before the import, they are with the dictionary's words
         (data (if state (cons (td-dictionary-patterns state) (td-dictionary-affix state))
                   (or (nd-dictionary-patterns (nd-state d)) (error "Missing native patterns")))))
    (%ap-clear-patterns d)
    (td-export-affix (cdr data))
    (dolist (r (car data)) (td-export-regex d -1 0 r))
    1))

(sb-alien:define-alien-callable lg-ap-read sb-alien:int
    ((d sb-sys:system-area-pointer) (regex-file utf8) (affix-file utf8))
  (handler-case (ap-read d regex-file affix-file)
    (error (e) (ap-message "Error: linkgram: ~A~%" e) 0)))
(sb-alien:define-alien-callable lg-ap-publish sb-alien:int ((d sb-sys:system-area-pointer))
  (handler-case (ap-publish d)
    (error (e)
      ;; the next sentence publishes them again (TD-PUBLISH-METADATA)
      (let ((state (gethash (td-id d) *token-dictionaries*))) (when state (setf (td-dictionary-published state) nil)))
      (td-error "pattern view" e) -1)))

(declaim (ftype (function () (values)) install-word-patterns))
(defun install-word-patterns ()
  "C asks Lisp for the patterns and affixes of the dictionaries opened from
now on; the switches are read then (AP-READY-P)."
  (flet ((sap (name) (sb-alien:alien-sap (sb-alien:alien-callable-function name))))
    (%ap-callbacks (sap 'lg-ap-read) (sap 'lg-ap-publish)))
  (values))
