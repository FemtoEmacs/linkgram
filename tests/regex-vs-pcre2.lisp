;;;; regex-vs-pcre2.lisp -- Link Grammar's word patterns: CL-PPCRE against PCRE2.
;;;;
;;;; Run from the linkgram folder (make check runs it):
;;;;
;;;;   sbcl --script tests/regex-vs-pcre2.lisp [WORDS EXPECTED]
;;;;
;;;; Link Grammar guesses the class of a word its dictionary lacks with the
;;;; patterns of data/en/4.0.regex, which its C code matches with PCRE2
;;;; (PCRE2_UTF, PCRE2_UCP).  This reads them with src/regex-file.lisp,
;;;; matches them with the vendored CL-PPCRE, and compares with PCRE2's
;;;; answers, recorded once: tests/regex-expected.txt has, for each word of
;;;; tests/regex-words.txt (31,698 words: BLiMP's, DepBank's, Link Grammar's
;;;; test corpora, two papers, and some numbers, dates and symbols), the
;;;; numbers (from 0, in the file's order) of the patterns PCRE2 matches in
;;;; it.  Every disagreement is reported (all of them with ALL=1 in the
;;;; environment).  The exit code is 0 when all agree.
;;;;
;;;; The recorded answers came from PCRE2 10.42 (30 November 2026).  An SBCL
;;;; whose Unicode tables are older than PCRE2's can disagree on characters
;;;; added since (SBCL 2.2.9 on 140 of them, in a test of every character up
;;;; to U+2FFF); none is among these words.

(load (merge-pathnames "../src/load-ppcre.lisp" *load-truename*))
(load (merge-pathnames "../src/regex-file.lisp" *load-truename*))

(defpackage #:regex-vs-pcre2 (:use #:common-lisp #:link-grammar-regex))
(in-package #:regex-vs-pcre2)

(declaim (optimize (safety 1) (debug 1) (speed 1)))

(defparameter *root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))

(declaim (ftype (function (pathname) list) file-lines))
(defun file-lines (file)
  (with-open-file (in file :external-format :utf-8)
    (loop for line = (read-line in nil nil) while line collect (coerce line 'simple-string))))

(declaim (ftype (function (simple-string) list) numbers))
(defun numbers (line)
  (with-input-from-string (in line)
    (loop for n = (read in nil nil) while n collect n)))

(let* ((args (rest sb-ext:*posix-argv*))
       (words-file (if args (pathname (first args)) (merge-pathnames "tests/regex-words.txt" *root*)))
       (expected-file (if args (pathname (second args)) (merge-pathnames "tests/regex-expected.txt" *root*)))
       (entries (read-regex-file (merge-pathnames "data/en/4.0.regex" *root*)))
       (words (file-lines words-file))
       (expected (file-lines expected-file))
       (disagreements '())
       (start (get-internal-real-time)))
  (unless (= (length words) (length expected))
    (format t "~D words but ~D expected lines~%" (length words) (length expected))
    (sb-ext:exit :code 1))
  (loop for word in words
        for line in expected
        for want-list = (numbers line)
        do (loop for e in entries
                 for k from 0
                 for want = (and (member k want-list) t)
                 for have = (regex-entry-matches-p e word)
                 unless (eq want have)
                   do (push (list (regex-entry-name e) word (if want 'pcre2-only 'cl-ppcre-only))
                            disagreements)))
  (format t "Regex: ~D patterns x ~D words = ~D matches in ~,1F s, ~D disagreements with PCRE2~%"
          (length entries) (length words) (* (length entries) (length words))
          (/ (- (get-internal-real-time) start) internal-time-units-per-second)
          (length disagreements))
  (let ((*print-case* :downcase))
    (dolist (d (subseq (reverse disagreements) 0
                       (min (if (sb-ext:posix-getenv "ALL") (length disagreements) 40) (length disagreements))))
      (format t "  ~S~%" d)))
  (sb-ext:exit :code (if disagreements 1 0)))
