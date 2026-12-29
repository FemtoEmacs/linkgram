;;;; dict.lisp -- Link Grammar's dictionary files (4.0.dict, 4.0.affix), read in Lisp.
;;;;
;;;; Stage L-1.2 of linkgram: a translation of link-grammar/dict-file/read-dict.c
;;;; (Link Grammar 5.13.2, LGPL 2.1): its tokens, expressions and entries.
;;;; src/lg.lisp loads this file; when it opens the dictionary, C's
;;;; read_dictionary() calls READ-DICTIONARY below for each dictionary file
;;;; (the dictionary, its #included files, the affix file), and this reader
;;;; builds the same C structures as the C reader, by the same steps, with the
;;;; functions lg_dict_*() of read-dict.c, which do what the C reader does at
;;;; each one: make a connector, look a macro up, join operands, insert the
;;;; words of an entry.  What is Lisp is the reading: what is a token, a
;;;; comment, a quoted word, a connector, an expression, an entry, a word
;;;; file, #define and #include, and the errors.  tests/dict-test.lisp
;;;; compares the dictionary built this way with the one C's reader builds.
;;;;
;;;; The format (read-dict.c's own description, shortened): % starts a
;;;; comment, to the end of the line.  An entry is words, a colon, an
;;;; expression, a semicolon.  The expression's operators are & (and), |
;;;; (or), ^ (sym: A ^ B is (A & B) or (B & A)); its brackets ( ), { }
;;;; (optional) and [ ] (a cost: 1, or the number after it, or a dialect
;;;; name).  Its terminals are connectors (@ for a multi-connector, an upper
;;;; case name, a lower case subscript, then +, - or $ for both) and words
;;;; defined before (macros, <noun-main-s>).  A word /en/words/... is a file
;;;; of words.  Special characters: ( ) { } ; [ ] & ^ | :.  A word may be
;;;; quoted with ", up to a " before white space, a colon or a semicolon.

(in-package #:linkgram)

(declaim (optimize (safety 1) (debug 1) (speed 1)))

;;; The C side (read-dict.c, the end)

(defc %set-dictionary-reader "lg_set_dictionary_reader" sb-alien:void (reader sb-sys:system-area-pointer))
(defc %dict-set-line "lg_dict_set_line" sb-alien:void (d sb-sys:system-area-pointer) (line sb-alien:int))
(defc %dict-name "lg_dict_name" utf8 (d sb-sys:system-area-pointer))
(defc %dict-message "lg_dict_message" sb-alien:void (text utf8))
(defc %dict-connector "lg_dict_connector" sb-sys:system-area-pointer (d sb-sys:system-area-pointer) (token utf8))
(defc %dict-word-ref "lg_dict_word_ref" sb-sys:system-area-pointer
  (d sb-sys:system-area-pointer) (token utf8) (status (* sb-alien:int)))
(defc %dict-zeroary "lg_dict_zeroary" sb-sys:system-area-pointer (d sb-sys:system-area-pointer))
(defc %dict-optional "lg_dict_optional" sb-sys:system-area-pointer (d sb-sys:system-area-pointer) (e sb-sys:system-area-pointer))
(defc %dict-add-cost "lg_dict_add_cost" sb-alien:int (e sb-sys:system-area-pointer) (token utf8))
(defc %dict-add-one "lg_dict_add_one" sb-alien:void (e sb-sys:system-area-pointer))
(defc %dict-dialect "lg_dict_dialect" sb-sys:system-area-pointer
  (d sb-sys:system-area-pointer) (e sb-sys:system-area-pointer) (token utf8) (bad (* sb-alien:char)))
(defc %dict-sym-and "lg_dict_sym_and" sb-alien:void
  (d sb-sys:system-area-pointer) (tail sb-sys:system-area-pointer) (e sb-sys:system-area-pointer))
(defc %dict-join "lg_dict_join" sb-sys:system-area-pointer
  (d sb-sys:system-area-pointer) (first sb-sys:system-area-pointer) (op sb-alien:int))
(defc %dict-first-operand "lg_dict_first_operand" sb-sys:system-area-pointer (e sb-sys:system-area-pointer))
(defc %dict-exp-type "lg_dict_exp_type" sb-alien:int (e sb-sys:system-area-pointer))
(defc %dict-chain "lg_dict_chain" sb-alien:void (tail sb-sys:system-area-pointer) (e sb-sys:system-area-pointer))
(defc %dict-word "lg_dict_word" sb-sys:system-area-pointer
  (d sb-sys:system-area-pointer) (dn sb-sys:system-area-pointer) (token utf8))
(defc %dict-word-file "lg_dict_word_file" sb-sys:system-area-pointer
  (d sb-sys:system-area-pointer) (dn sb-sys:system-area-pointer) (token utf8))
(defc %dict-free-words "lg_dict_free_words" sb-alien:void (dn sb-sys:system-area-pointer))
(defc %dict-define "lg_dict_define" sb-alien:void (d sb-sys:system-area-pointer) (name utf8) (value utf8))
(defc %dict-include "lg_dict_include" sb-alien:int (d sb-sys:system-area-pointer) (file utf8))
(defc %dict-insert "lg_dict_insert" sb-alien:void
  (d sb-sys:system-area-pointer) (dn sb-sys:system-area-pointer) (e sb-sys:system-area-pointer))
(defc %dict-finish "lg_dict_finish" sb-alien:void (d sb-sys:system-area-pointer))
(defc %dict-dump "lg_dict_dump" sb-alien:int (d sb-sys:system-area-pointer) (path utf8))

(defconstant +or-type+ 1 "OR_type in dict-structures.h.")
(defconstant +and-type+ 2 "AND_type.")
(defconstant +max-token-length+ 250 "MAX_TOKEN_LENGTH in dict-common.h, in bytes.")

(define-condition dict-failure (error) ()
  (:documentation "A dictionary file that cannot be read: the message went to
Link Grammar's error handler already."))

(declaim (inline null-sap-p))
(defun null-sap-p (sap) (zerop (sb-sys:sap-int sap)))


;;; The cursor: read-dict.c's FileCursor

(defstruct (cursor (:constructor make-cursor (dict text)))
  (dict +null+ :type sb-sys:system-area-pointer)
  ;; L-2.17a: the DR-BUILDER that takes the records, or NIL for C's nodes
  (builder nil :type (or null dr-builder))
  (text "" :type simple-string)
  (pin 0 :type fixnum)                 ; the next character to read
  (line 1 :type fixnum)                ; dict->line_number
  (token "" :type simple-string)
  (special nil :type boolean)          ; the token is one of (){};[]&^|:
  (got-it nil :type (or null character)) ; already_got_it: a special read ahead
  (recursive-error nil :type boolean))

(declaim (ftype (function (cursor) character) next-char))
(defun next-char (c)
  "*(pin++): the character at PIN, NUL past the end; PIN moves on."
  (let ((i (cursor-pin c)) (text (cursor-text c)))
    (setf (cursor-pin c) (1+ i))
    (if (< i (length text)) (schar text i) (code-char 0))))

(declaim (ftype (function (cursor) character) peek-char-at-pin))
(defun peek-char-at-pin (c)
  (let ((i (cursor-pin c)) (text (cursor-text c)))
    (if (< i (length text)) (schar text i) (code-char 0))))

(declaim (ftype (function (cursor) character) previous-char))
(defun previous-char (c)
  "pin[-1]: the last character read (NUL when the end was read)."
  (let ((i (1- (cursor-pin c))) (text (cursor-text c)))
    (if (and (>= i 0) (< i (length text))) (schar text i) (code-char 0))))

(declaim (inline nul-p))
(defun nul-p (ch) (char= ch (code-char 0)))

(declaim (ftype (function (character) boolean) space-char-p))
(defun space-char-p (ch)
  "lg_isspace: an ASCII white space (C's isspace below 127)."
  (and (member ch '(#\Space #\Tab #\Newline #\Return #\Page #.(code-char 11))) t))

(declaim (ftype (function (character) boolean) special-char-p))
(defun special-char-p (ch)
  (and (find ch "(){};[]&^|:") t))

(declaim (ftype (function (character) fixnum) utf8-length))
(defun utf8-length (ch)
  (let ((code (char-code ch)))
    (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4))))

(declaim (ftype (function (cursor boolean) character) get-character))
(defun get-character (c quote-mode)
  "The next character, comments (% to the end of the line) left out unless
QUOTE-MODE; newlines counted."
  (loop
    (let ((ch (next-char c)))
      (cond ((and (char= ch #\%) (not quote-mode))
             (loop until (or (nul-p ch) (char= ch #\Newline)) do (setf ch (next-char c)))
             (when (nul-p ch) (return ch))
             (incf (cursor-line c)))
            (t (when (char= ch #\Newline) (incf (cursor-line c)))
               (return ch))))))

(declaim (ftype (function (cursor) boolean) link-advance))
(defun link-advance (c)
  "The next token into CURSOR-TOKEN (\"\" at the end).  NIL after an error."
  (setf (cursor-special c) nil)
  (when (cursor-got-it c)
    (let ((ch (cursor-got-it c)))
      (setf (cursor-special c) (special-char-p ch)
            (cursor-token c) (string ch)
            (cursor-got-it c) nil)
      (return-from link-advance t)))
  (let ((ch (loop for ch = (get-character c nil) while (space-char-p ch) finally (return ch)))
        (quote-mode nil)
        (bytes 0)
        (out (make-string-output-stream)))
    (declare (type fixnum bytes))
    (flet ((finish (token) (setf (cursor-token c) (coerce token 'simple-string)) t)
           (put (ch) (write-char ch out) (incf bytes (utf8-length ch))))
      (loop
        (when (> bytes (- +max-token-length+ 3))
          ;; the token so far is the one the message shows, as in C
          (setf (cursor-token c) (coerce (get-output-stream-string out) 'simple-string))
          (dict-error c "Token too long.")
          (return nil))
        (cond
          (quote-mode
           (let ((after (peek-char-at-pin c)))
             (cond ((and (char= ch #\") (or (char= after #\:) (char= after #\;) (space-char-p after)))
                    (return (finish (get-output-stream-string out))))
                   ((nul-p ch)
                    (setf (cursor-token c) (coerce (get-output-stream-string out) 'simple-string))
                    (dict-error c "EOF while reading quoted token.")
                    (return nil))
                   (t (put ch)))))
          ((and (< (char-code ch) 128) (special-char-p ch))
           (cond ((zerop bytes)
                  (setf (cursor-special c) t)
                  (return (finish (string ch))))
                 (t (setf (cursor-got-it c) ch)
                    (return (finish (get-output-stream-string out))))))
          ((nul-p ch) (return (finish "")))
          ((space-char-p ch) (return (finish (get-output-stream-string out))))
          ((char= ch #\") (setf quote-mode t))
          (t (put ch)))
        (setf ch (get-character c quote-mode))))))

;;; Errors, as read-dict.c writes them

(declaim (ftype (function (cursor string &optional (or null string)) null) dict-error))
(defun dict-error (c text &optional text2)
  "Write the error, with the next five tokens, as dict_error2() does."
  (unless (cursor-recursive-error c)
    (setf (cursor-recursive-error c) t)
    (let ((saved (copy-cursor c))
          (tokens (with-output-to-string (out)
                    (loop repeat 5
                          while (plusp (length (cursor-token c)))
                          do (format out "\"~A\" " (cursor-token c))
                             (unless (link-advance c) (return))))))
      (setf (cursor-token c) (cursor-token saved) (cursor-special c) (cursor-special saved)
            (cursor-pin c) (cursor-pin saved) (cursor-got-it c) (cursor-got-it saved)
            (cursor-line c) (cursor-line saved))
      (%dict-message (if text2
                         (format nil "Error: While parsing dictionary \"~A\":~%~A \"~A\"~%~C Line ~D, next tokens: ~A~%"
                                 (%dict-name (cursor-dict c)) text text2 #\Tab (cursor-line c) tokens)
                         (format nil "Error: While parsing dictionary \"~A\":~%~A~%~C Line ~D, next tokens: ~A~%"
                                 (%dict-name (cursor-dict c)) text #\Tab (cursor-line c) tokens))))
    (setf (cursor-recursive-error c) nil))
  nil)

(declaim (ftype (function (cursor string) null) dict-warning))
(defun dict-warning (c text)
  (%dict-message (format nil "Warning: ~A~%~Cline ~D, current token = \"~A\"~%"
                         text #\Tab (cursor-line c) (cursor-token c)))
  nil)

(defmacro fail (form)
  "FORM's error has been written: give up the entry."
  `(progn ,form (signal-dict-error)))

(defun signal-dict-error () (error 'dict-failure))

(defmacro advance (c)
  `(unless (link-advance ,c) (signal-dict-error)))

(declaim (ftype (function (cursor character) boolean) is-equal))
(defun is-equal (c ch)
  (and (cursor-special c) (= (length (cursor-token c)) 1) (char= (char (cursor-token c) 0) ch)))

;;; Connectors

(declaim (ftype (function (character) boolean) connector-name-char-p connector-subscript-char-p))
(defun connector-name-char-p (ch) (or (char<= #\A ch #\Z) (char= ch #\_)))
(defun connector-subscript-char-p (ch) (or (char<= #\a ch #\z) (char<= #\0 ch #\9) (char= ch #\*)))

(declaim (ftype (function (cursor simple-string) boolean) check-connector))
(defun check-connector (c s)
  "check_connector(): is S a valid connector?  Writes why not."
  (let ((n (length s)) (i 0))
    (declare (type fixnum n i))
    (when (< n 1) (dict-error c "Expecting a connector.") (return-from check-connector nil))
    (unless (find (char s (1- n)) "+-$")
      (dict-error c "A connector must end in a \"+\", \"-\" or \"$\".")
      (return-from check-connector nil))
    (flet ((at (k) (if (< k n) (char s k) (code-char 0))))
      (when (char= (at i) #\@) (incf i))
      (when (member (at i) '(#\h #\d)) (incf i))
      (unless (connector-name-char-p (at i))
        (dict-error c (format nil "Invalid character in connector (connectors must start with an uppercase letter after an optional \"h\" or \"d\"):")
                    (string (at i)))
        (return-from check-connector nil))
      (when (char= (at i) #\_)
        (dict-error c "Invalid character in connector (an initial \"_\" is reserved for internal use).")
        (return-from check-connector nil))
      (loop do (incf i) while (connector-name-char-p (at i)))
      ;; every character but the last (the direction) is a subscript
      (loop while (< (1+ i) n)
            do (unless (connector-subscript-char-p (at i))
                 (dict-error c "Invalid character in connector subscript (only lowercase letters, digits, and \"*\" are allowed):"
                             (string (at i)))
                 (return-from check-connector nil))
               (incf i))
      t)))

;;; What the reader makes: Lisp records (L-2.17a, src/dictionary-records.lisp), or C's nodes through lg_dict_*().  A node or a list of
;;; words is a record or a list there, a C pointer here.

(declaim (ftype (function (cursor simple-string) (values t fixnum)) read-word-reference))
(defun read-word-reference (c token)
  "The expression of the word TOKEN, and 0; or 1 when it is not defined, 2
when it is defined twice."
  (if (cursor-builder c)
      (dr-word-reference (cursor-builder c) token)
      (sb-alien:with-alien ((status sb-alien:int 0))
        (let ((e (%dict-word-ref (cursor-dict c) token (sb-alien:addr status)))) (values e status)))))

(declaim (ftype (function (cursor t simple-string) (values t fixnum)) read-dialect-tag))
(defun read-dialect-tag (c e token)
  "E tagged with the dialect name TOKEN; NIL and the bad character's code
when it is no name."
  (if (cursor-builder c)
      (dr-dialect (cursor-builder c) e token)
      (sb-alien:with-alien ((bad sb-alien:char 0))
        (let ((tagged (%dict-dialect (cursor-dict c) e token (sb-alien:addr bad))))
          (if (null-sap-p tagged) (values nil (logand bad 255)) (values tagged 0))))))

(declaim (ftype (function (cursor) t) make-connector))
(defun make-connector (c)
  "make_connector(): a node for the token, a connector or a word defined
before; then the next token."
  (let* ((token (cursor-token c))
         (last (if (plusp (length token)) (char token (1- (length token))) (code-char 0)))
         (dict (cursor-dict c))
         (n (cond ((not (find last "+-$"))
                   ;; a word: a macro, or any word defined before
                   (multiple-value-bind (e status) (read-word-reference c token)
                     (progn
                       (case status
                         (0 e)
                         (1 (fail (dict-error c (format nil "Perhaps missing + or - in a connector.~%Or perhaps you forgot the subscript on a word.~%Or perhaps the word is used before it is defined:") token)))
                         (t (fail (dict-error c "Referencing a duplicate word:" token)))))))
                  ((not (check-connector c token)) (signal-dict-error))
                  ((cursor-builder c) (dr-connector (cursor-builder c) token))
                  (t (%dict-connector dict token)))))
    (advance c)
    n))

;;; Expressions

(declaim (ftype (function (string) boolean) number-token-p))
(defun number-token-p (s)
  "is_number(): an optional sign, then digits and points only (not empty)."
  (and (plusp (length s))
       (let ((start (if (find (char s 0) "+-") 1 0)))
         (every (lambda (ch) (or (digit-char-p ch) (char= ch #\.))) (subseq s start)))))

(declaim (ftype (function (cursor character string) t) expect))
(defun expect (c ch what)
  (unless (is-equal c ch) (fail (dict-error c what)))
  (advance c))

(declaim (ftype (function (cursor) t) make-expression))
(defun make-expression (c)
  "make_expression(): the expression that starts at the current token; at
the end the token is the first one after it."
  (let ((dict (cursor-dict c)) (records (cursor-builder c))
        (head nil) (tail nil) (sym-and nil))
    (loop
      (let ((nl
              (cond
                ((is-equal c #\()
                 (advance c)
                 (prog1 (make-expression c) (expect c #\) "Expecting a \")\".")))
                ((is-equal c #\{)
                 (advance c)
                 (let ((e (make-expression c)))
                   (expect c #\} "Expecting a \"}\".")
                   (if records (dr-optional e) (%dict-optional dict e))))
                ((is-equal c #\[)
                 (advance c)
                 (let ((e (make-expression c)))
                   (expect c #\] "Expecting a \"]\".")
                   ;; a number after it is its cost; a name, a dialect tag;
                   ;; else the cost is 1
                   (let ((token (cursor-token c)))
                     (cond ((number-token-p token)
                            (unless (if records (dr-add-cost e token) (/= 0 (%dict-add-cost e token)))
                              (dict-warning c (format nil "Invalid cost (using 1.0)~%")))
                            (advance c)
                            e)
                           ((and (string/= token "or") (string/= token "and")
                                 (plusp (length token)) (< (char-code (char token 0)) 128)
                                 (alpha-char-p (char token 0)))
                            (multiple-value-bind (tagged bad) (read-dialect-tag c e token)
                              (when (null tagged)
                                (fail (dict-error c "Invalid character in dialect tag name:"
                                                  (string (code-char bad)))))
                              (advance c)
                              tagged))
                           (t (if records (dr-add-cost e "1") (%dict-add-one e)) e)))))
                ((not (cursor-special c)) (make-connector c))
                ((or (is-equal c #\)) (is-equal c #\])) 
                 (if records (dr-zeroary) (%dict-zeroary dict))) ; "()" or "[]"
                (t (fail (dict-error c "Connector, \"(\", \"[\", or \"{\" expected."))))))
        (cond (sym-and (if records (dr-symmetric-and tail nl) (%dict-sym-and dict tail nl))
                       (setf sym-and nil))
              (tail (if records (setf (nd-expression-next tail) nl) (%dict-chain tail nl))
                    (setf tail nl)))
        ;; the operator
        (let* ((token (cursor-token c))
               (op (cond ((or (is-equal c #\&) (string= token "and")) +and-type+)
                         ((or (is-equal c #\|) (string= token "or")) +or-type+)
                         ((or (is-equal c #\^) (string= token "sym")) (setf sym-and t) +and-type+)
                         (t (return (or head nl))))))
          (cond ((null head) (setf head (if records (dr-join nl nil op) (%dict-join dict nl op))))
                ((/= op (if records (nd-expression-type head) (%dict-exp-type head)))
                 (fail (dict-error c "\"and\" and \"or\" at the same level in an expression."))))
          (advance c)
          (unless tail
            (setf tail (if records (nd-expression-first head) (%dict-first-operand head)))))))))

;;; Entries

(declaim (ftype (function (string) fixnum) affix-regex-group))
(defun affix-regex-group (s)
  "get_affix_regex_cg(): the capture group N of /regex/.\\N, else -1."
  (let ((end (position #\/ s :from-end t)))
    (if (and (plusp (length s)) (char= (char s 0) #\/) end (>= end 3)
             (< (+ end 3) (length s))
             (char= (char s (1+ end)) #\.) (char= (char s (+ end 2)) #\\)
             (digit-char-p (char s (+ end 3))))
        (digit-char-p (char s (+ end 3)))
        -1)))

(declaim (type fixnum *entries-read* *files-read*))
(defvar *entries-read* 0 "Entries the Lisp reader read (#define and #include included).")
(defvar *files-read* 0 "Dictionary files the Lisp reader read.")

(declaim (ftype (function (cursor) boolean) read-entry))
(defun read-entry (c)
  "read_entry(): one entry, its words (or #define, #include) to its
semicolon; NIL after an error."
  (incf *entries-read*)
  (let* ((dict (cursor-dict c)) (records (cursor-builder c)) (dn (if records '() +null+)))
    (handler-case
        (progn
          (loop until (is-equal c #\:)
                do (let ((token (cursor-token c)))
                     (when (cursor-special c) (fail (dict-error c "I expected a word but didn't get it.")))
                     (cond
                       ;; a word file, not "/.v" (division) nor an affix regex
                       ((and (plusp (length token)) (char= (char token 0) #\/)
                             (or (= (length token) 1) (char/= (char token 1) #\.))
                             (minusp (affix-regex-group token)))
                        (%dict-set-line dict (cursor-line c))
                        (multiple-value-bind (new found)
                            (if records (dr-word-file dn token)
                                (let ((new (%dict-word-file dict dn token))) (values new (not (null-sap-p new)))))
                          (unless found
                            (fail (%dict-message (format nil "Error: Cannot open word file \"~A\".~%" token))))
                          (setf dn new)))
                       ((string= token "#include")
                        (advance c)
                        (%dict-set-line dict (cursor-line c))
                        (when (zerop (%dict-include dict (cursor-token c))) (signal-dict-error))
                        (advance c)
                        (when (and (plusp (length (cursor-token c))) (char= (char (cursor-token c) 0) #\;))
                          (advance c))
                        (return-from read-entry t))
                       ((string= token "#define")
                        (advance c)
                        (let ((name (cursor-token c)))
                          (advance c)
                          (%dict-set-line dict (cursor-line c))
                          (%dict-define dict name (cursor-token c))
                          (when records
                            (dr-note-define records name (cursor-token c)))
                          (advance c)
                          (unless (is-equal c #\;)
                            (fail (dict-error c "Expecting \";\" at the end of #define.")))))
                       (t (setf dn (if records (dr-word dn token) (%dict-word dict dn token))))))
                   (advance c))
          (advance c)                  ; the colon
          (let ((n (make-expression c)))
            (unless (is-equal c #\;) (fail (dict-error c "Expecting \";\" at the end of an entry.")))
            (when (if records (null dn) (null-sap-p dn)) (fail (dict-error c "Expecting a token before \":\".")))
            (cond (records (dr-insert records dn n (cursor-line c)))
                  (t (%dict-set-line dict (cursor-line c))
                     (%dict-insert dict dn n)
                     ;; the words are the dictionary's now
                     (setf dn +null+)))
            (link-advance c)))
      (dict-failure ()
        (unless (or records (null-sap-p dn)) (%dict-free-words dn))
        nil))))

(declaim (ftype (function (sb-sys:system-area-pointer simple-string) boolean) read-dictionary-text))
(defun read-dictionary-text (dict text)
  "fread_dict(): every entry of TEXT, a dictionary file."
  (incf *files-read*)
  ;; an included file (C calls back for it) goes into its includer's records
  (let* ((included *dr-builder*) (*dr-builder* (or included (dr-begin dict))) (c (make-cursor dict text)))
    (setf (cursor-builder c) *dr-builder*)
    (and (link-advance c)
         (loop while (not (nul-p (previous-char c)))
               do (unless (read-entry c) (return nil))
               finally (%dict-set-line dict (cursor-line c))
                       (cond (included (dr-balance included))
                             (*dr-builder* (dr-finish *dr-builder*))
                             (t (%dict-finish dict)))
                       (return t)))))

(sb-alien::define-alien-callable lg-read-dictionary sb-alien:int
    ((dict sb-sys:system-area-pointer) (input utf8))
  (handler-case (if (read-dictionary-text dict (coerce input 'simple-string)) 1 0)
    (error (e)
      (%dict-message (format nil "Error: linkgram: ~A~%" e))
      0)))

(declaim (ftype (function () t) install-lisp-dictionary))
(defun install-lisp-dictionary ()
  "From now on, C's read_dictionary() is READ-DICTIONARY-TEXT."
  (%set-dictionary-reader (sb-alien:alien-sap (sb-alien::alien-callable-function 'lg-read-dictionary))))

(declaim (ftype (function () t) uninstall-lisp-dictionary))
(defun uninstall-lisp-dictionary ()
  "C's read_dictionary() reads in C again (for the comparison with C)."
  (%set-dictionary-reader +null+))
