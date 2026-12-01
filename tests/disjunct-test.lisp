;;;; disjunct-test.lisp -- the disjuncts built in Lisp against those C builds.
;;;;
;;;; Run from the linkgram folder (make check runs it):
;;;;
;;;;   sbcl --script tests/disjunct-test.lisp
;;;;   FULL=1 sbcl --script tests/disjunct-test.lisp     every expression
;;;;
;;;; Stage L-1.3: src/disjuncts.lisp expands a word's expression into its
;;;; disjuncts in place of C's build_clause() and build_disjunct().  This
;;;; writes out the disjuncts of every expression of the dictionary (up to
;;;; Link Grammar's default cost, 2.7), built by C (the oracle) and by Lisp,
;;;; each in a process of its own (tests/disjunct-one.lisp), and compares
;;;; the two files: every disjunct's cost and word, and its connectors with
;;;; their names, directions, positions and the sharing of their lists.
;;;; Those of an expression with more than 200 disjuncts are compared by a
;;;; hash of their text.  The expressions that would make more than 20,000
;;;; clauses are left out unless FULL=1 (all 3,435 expressions, 27 million
;;;; disjuncts: about two minutes).  The exit code is 0 when all agree.

(defpackage #:disjunct-test (:use #:common-lisp))
(in-package #:disjunct-test)

(declaim (optimize (safety 1) (debug 1) (speed 1)))

(defparameter *root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*)))
  "The linkgram folder.")

(defparameter *max-clauses* (if (equal (sb-ext:posix-getenv "FULL") "1") "100000000000000000000" "20000"))

(declaim (ftype (function (string) t) start))
(defun start (mode)
  (let ((out (namestring (merge-pathnames (format nil "build/disjuncts-~A.txt" mode) *root*))))
    (when (probe-file out) (delete-file out))
    (sb-ext:run-program sb-ext:*runtime-pathname*
                        (list "--core" (namestring sb-ext:*core-pathname*) "--script"
                              (namestring (merge-pathnames "tests/disjunct-one.lisp" *root*))
                              mode out *max-clauses*)
                        :directory (namestring *root*) :output nil :error nil :wait nil)))

(declaim (ftype (function (string) (or null string)) file-text))
(defun file-text (mode)
  (let ((path (merge-pathnames (format nil "build/disjuncts-~A.txt" mode) *root*)))
    (and (probe-file path)
         (with-open-file (in path :external-format :utf-8)
           (let ((s (make-string (file-length in))))
             (subseq s 0 (read-sequence s in)))))))

(let* ((begin (get-internal-real-time))
       (c (start "c"))
       (l (start "lisp")))
  (sb-ext:process-wait c)
  (sb-ext:process-wait l)
  (let* ((ct (file-text "c"))
         (lt (file-text "lisp"))
         (summary (and ct (let ((i (search "expressions " ct :from-end t)))
                            (string-trim '(#\Newline) (subseq ct i)))))
         (same (and ct lt (string= ct lt))))
    (format t "Disjuncts built in Lisp: ~:[DIFFERENT from C's~;the same as C's~] (~A), in ~,1F s~%"
            same (or summary "no output from C")
            (/ (- (get-internal-real-time) begin) internal-time-units-per-second))
    (unless same
      (format t "  diff ~A ~A~%"
              (merge-pathnames "build/disjuncts-c.txt" *root*)
              (merge-pathnames "build/disjuncts-lisp.txt" *root*)))
    (sb-ext:exit :code (if same 0 1))))
