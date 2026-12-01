;;;; ppcre-tests.lisp -- CL-PPCRE's own test suite, on the vendored copy.
;;;;
;;;; Run from the linkgram folder:   sbcl --script tests/ppcre-tests.lisp
;;;;
;;;; vendor/cl-ppcre/test/ is the release's suite, unchanged: 1,500 cases
;;;; generated from Perl, a check of the optimized character tests, and 100
;;;; simple cases.  It reads its data through FLEXI-STREAMS, another
;;;; library; the only thing it needs from it is a file read as Latin-1, so
;;;; the package FLEX below supplies that, and FLEXI-STREAMS stays out.
;;;; The exit code is 0 when every test passes.

(load (merge-pathnames "../src/load-ppcre.lisp" *load-truename*))

(defpackage #:flex
  (:use #:common-lisp)
  (:export #:octet #:make-flexi-stream))
(in-package #:flex)

(declaim (optimize (safety 3) (debug 2) (speed 0)))

(deftype octet () '(unsigned-byte 8))

(declaim (ftype (function (stream &key (:external-format t)) stream) make-flexi-stream))
(defun make-flexi-stream (binary-stream &key external-format)
  "A character stream over BINARY-STREAM's octets, read as Latin-1 with LF
lines: the one external format the suite uses."
  (declare (ignore external-format))
  (let* ((octets (make-array (file-length binary-stream) :element-type 'octet))
         (n (read-sequence octets binary-stream))
         (text (make-string n)))
    (dotimes (i n) (setf (char text i) (code-char (aref octets i))))
    (make-string-input-stream text)))

(in-package #:cl-user)

(let ((test (merge-pathnames "../vendor/cl-ppcre/test/" *load-truename*)))
  (dolist (f '("packages" "tests" "perl-tests"))
    (load (merge-pathnames (concatenate 'string f ".lisp") test))))

(sb-ext:exit :code (if (funcall (intern "RUN-ALL-TESTS" "CL-PPCRE-TEST")) 0 1))
