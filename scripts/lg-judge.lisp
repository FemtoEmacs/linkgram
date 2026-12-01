;;;; lg-judge.lisp -- Link Grammar's verdict on each sentence, from SBCL.
;;;;
;;;;   sbcl --script scripts/lg-judge.lisp [SECONDS] < SENTENCES
;;;;
;;;; One sentence a line on standard input; on standard output a line per
;;;; sentence: 1 when it has a complete linkage (no word left out), 0 when
;;;; it has none, 2 when the time limit (SECONDS, 30 by default) stopped the
;;;; parse.  The same as the C program tests/c/lg-judge.c, through src/lg.lisp.

(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)

(let ((seconds (second sb-ext:*posix-argv*)))
  (when seconds (setf *max-parse-seconds* (parse-integer seconds))))
(open-dictionary)
(let ((in #+win32 *standard-input* #-win32 (sb-sys:make-fd-stream 0 :input t :external-format :utf-8 :buffering :full)))
  (loop for line = (read-line in nil nil)
        while line
        do (format t "~D~%" (verdict line))
           (finish-output)))
(sb-ext:exit :code 0)
