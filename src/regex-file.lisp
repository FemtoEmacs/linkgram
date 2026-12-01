;;;; regex-file.lisp -- Link Grammar's regex file (4.0.regex), read and compiled with CL-PPCRE.
;;;;
;;;; A translation of link-grammar/dict-file/read-regex.c (Link Grammar
;;;; 5.13.2, LGPL 2.1).  The file names the patterns that guess the class of
;;;; a word the dictionary lacks: "<DECADE-DATE>: /^...$/".  Lines, and the
;;;; rest of a line, starting with % are comments.  A pattern is written
;;;; between slashes, "\/" being a slash in it; "!/.../" makes it negative
;;;; (when it matches, the patterns of the same name after it are not
;;;; tried).  C's reader also expands ranges of non-ASCII characters byte by
;;;; byte, for regex libraries that cannot read them; CL-PPCRE reads
;;;; characters, not bytes, so the ranges stay as written.  A "NO-EXPAND"
;;;; entry turns that expansion off in C, and is skipped here.
;;;;
;;;; C compiles the patterns with PCRE2_UTF and PCRE2_UCP: Unicode
;;;; characters, and \w and the POSIX classes ([[:alnum:]], [[:punct:]] ...)
;;;; by Unicode properties.  CL-PPCRE reads Unicode characters, but has no
;;;; POSIX classes (it reads "[[:alnum:]]" as a set of letters, then "]"):
;;;; each [:NAME:] becomes \p{posix-NAME}, a property this file defines as
;;;; PCRE2 does with PCRE2_UCP (its pcre2pattern manual, "POSIX character
;;;; classes"); tests/regex-vs-pcre2.lisp checks that both match alike.

(defpackage #:link-grammar-regex
  (:use #:common-lisp)
  (:export #:regex-entry #:regex-entry-name #:regex-entry-pattern #:regex-entry-negative
           #:regex-entry-scanner #:read-regex-file #:regex-entry-matches-p #:compile-pattern))
(in-package #:link-grammar-regex)

(declaim (optimize (safety 1) (debug 1) (speed 2)))

(defstruct (regex-entry (:constructor make-regex-entry (name pattern negative scanner)))
  (name "" :type simple-string :read-only t)
  (pattern "" :type simple-string :read-only t)
  (negative nil :type boolean :read-only t)
  (scanner #'identity :type function :read-only t))

(declaim (ftype (function (character) symbol) category))
(defun category (c)
  "C's Unicode general category, a keyword such as :LU or :PO."
  (sb-unicode:general-category c))

(declaim (ftype (function (character) boolean)
                posix-alnum posix-alpha posix-upper posix-lower posix-digit posix-punct posix-space
                posix-word))
(defun posix-alpha (c) (and (member (category c) '(:lu :ll :lt :lm :lo)) t))
(defun posix-digit (c) (eq (category c) :nd))
(defun posix-alnum (c) (or (posix-alpha c) (and (member (category c) '(:nd :nl :no)) t)))
(defun posix-upper (c) (eq (category c) :lu))
(defun posix-lower (c) (eq (category c) :ll))
(defun posix-word (c) (or (posix-alnum c) (char= c #\_)))
(defun posix-punct (c)
  ;; PCRE2 with UCP: the P categories, and the S categories below code 128
  ;; (ASCII: so "®" and "±" are not punctuation, measured against PCRE2 10.42)
  (let ((g (category c)))
    (or (and (member g '(:pc :pd :ps :pe :pi :pf :po)) t)
        (and (< (char-code c) 128) (member g '(:sm :sc :sk :so)) t))))
(defun posix-space (c)
  (or (and (member (category c) '(:zs :zl :zp)) t)
      (and (member c '(#\Tab #\Newline #\Vt #\Page #\Return)) t)))

(defparameter *posix-classes*
  '(("alnum" . posix-alnum) ("alpha" . posix-alpha) ("upper" . posix-upper)
    ("lower" . posix-lower) ("digit" . posix-digit) ("punct" . posix-punct)
    ("space" . posix-space) ("word" . posix-word))
  "The POSIX classes the patterns use, and their tests.")

(declaim (ftype (function (string) (or null function)) resolve-property))
(defun resolve-property (name)
  "CL-PPCRE's property resolver: \\p{posix-NAME} is the class [:NAME:]."
  (let ((entry (and (> (length name) 6) (string= "posix-" name :end2 6)
                    (assoc (subseq name 6) *posix-classes* :test #'string=))))
    (if entry
        (symbol-function (cdr entry))
        (error "regex: unknown property ~A" name))))

(declaim (ftype (function (simple-string) simple-string) translate-pattern))
(defun translate-pattern (pattern)
  "PATTERN with each POSIX class [:NAME:] written \\p{posix-NAME}, and \\w as
[\\p{posix-word}], Unicode letters, numbers and _ as PCRE2_UCP has it."
  (let ((out (make-string-output-stream)) (i 0) (n (length pattern)))
    (declare (type fixnum i n))
    (loop while (< i n)
          do (let ((c (char pattern i)))
               (cond ((and (char= c #\\) (< (1+ i) n))
                      (if (char= (char pattern (1+ i)) #\w)
                          (write-string "\\p{posix-word}" out)
                          (progn (write-char c out) (write-char (char pattern (1+ i)) out)))
                      (incf i 2))
                     ((and (char= c #\[) (< (1+ i) n) (char= (char pattern (1+ i)) #\:)
                           (search ":]" pattern :start2 (+ i 2)))
                      (let* ((end (search ":]" pattern :start2 (+ i 2)))
                             (name (subseq pattern (+ i 2) end)))
                        (unless (assoc name *posix-classes* :test #'string=)
                          (error "regex: unknown POSIX class [:~A:] in ~S" name pattern))
                        (format out "\\p{posix-~A}" name)
                        (setf i (+ end 2))))
                     (t (write-char c out) (incf i)))))
    (coerce (get-output-stream-string out) 'simple-string)))

(declaim (ftype (function (simple-string) function) compile-pattern))
(defun compile-pattern (pattern)
  "A CL-PPCRE scanner for PATTERN, one of Link Grammar's (POSIX classes and
\\w as PCRE2_UCP has them)."
  (let ((cl-ppcre:*property-resolver* #'resolve-property))
    (cl-ppcre:create-scanner (translate-pattern pattern))))

(declaim (ftype (function (character) boolean) space-p))
(defun space-p (c)
  (and (member c '(#\Space #\Tab #\Newline #\Return #\Page #\Vt)) t))

(declaim (ftype (function (pathname) list) read-regex-file))
(defun read-regex-file (file)
  "The entries of FILE, in its order, each with its pattern compiled."
  (let* ((text (with-open-file (in file :external-format :utf-8)
                 (let ((s (make-string (file-length in))))
                   (subseq s 0 (read-sequence s in)))))
         (n (length text))
         (i 0)
         (entries '()))
    (declare (type simple-string text) (type fixnum n i))
    (labels ((peek () (if (< i n) (char text i) nil))
             (next () (prog1 (peek) (incf i)))
             (fail (what) (error "~A: ~A, near character ~D" (namestring file) what i)))
      (loop
        ;; whitespace and % comments
        (loop (let ((c (peek)))
                (cond ((null c) (return))
                      ((space-p c) (incf i))
                      ((char= c #\%) (loop for d = (next) until (or (null d) (char= d #\Newline))))
                      (t (return)))))
        (when (null (peek)) (return))
        ;; the name, up to whitespace or a colon
        (let ((start i))
          (loop for c = (peek) while (and c (not (space-p c)) (char/= c #\:)) do (incf i))
          (let ((name (subseq text start i)) (negative nil))
            (loop while (and (peek) (space-p (peek))) do (incf i))
            (unless (eql (next) #\:) (fail "regex missing colon"))
            (loop while (and (peek) (space-p (peek))) do (incf i))
            (when (eql (peek) #\!)
              (setf negative t)
              (incf i)
              (loop while (and (peek) (space-p (peek))) do (incf i)))
            (unless (eql (next) #\/) (fail "regex missing leading slash"))
            ;; the pattern, up to an unescaped slash; \/ is a slash
            (let ((pattern (make-string-output-stream)))
              (loop
                (let ((c (next)))
                  (cond ((null c) (fail "regex missing trailing slash"))
                        ((and (char= c #\\) (eql (peek) #\/)) (write-char #\/ pattern) (incf i))
                        ((char= c #\/) (return))
                        (t (write-char c pattern)))))
              (unless (string= name "NO-EXPAND")
                (let ((p (coerce (get-output-stream-string pattern) 'simple-string)))
                  (push (make-regex-entry (coerce name 'simple-string) p negative
                                          (compile-pattern p))
                        entries))))))))
    (nreverse entries)))

(declaim (ftype (function (regex-entry simple-string) boolean) regex-entry-matches-p))
(defun regex-entry-matches-p (entry word)
  "Does ENTRY's pattern match somewhere in WORD?"
  (and (cl-ppcre:scan (regex-entry-scanner entry) word) t))
