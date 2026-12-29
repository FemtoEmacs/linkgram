;;;; oracle-test.lisp -- whole parses by linkgram against Link Grammar's C.
;;;;
;;;; Run from the linkgram folder (make check-oracle builds the C program
;;;; and runs it):
;;;;
;;;;   sbcl --script tests/oracle-test.lisp [SENTENCES [SECONDS]]
;;;;
;;;; The module tests compare one stage at a time with C.  This compares the
;;;; end: every sentence of SENTENCES (one a line; tests/judge-sentences.txt
;;;; by default) is parsed by build/lg-oracle (tests/c/lg-oracle.c: the C
;;;; library alone, no Lisp installed, which is Link Grammar's own C) and by
;;;; linkgram with every Lisp module on, and their records are compared:
;;;; the linkage counts of the parse with no word left out and, when it has
;;;; no valid linkage, of the parse that leaves words out; for the first
;;;; three linkages, their costs, violation, words, links and constituent
;;;; tree.  Same dictionary, same options (time limit SECONDS, 30 by
;;;; default; 100 linkages sampled).
;;;;
;;;; A sentence where either side ran out of time is counted apart, not as a
;;;; difference: the two do not take the same time (linkgram is slower, and
;;;; C checks the limit only in some stages, so it can run on past it; see
;;;; README, "Whole parses against C").
;;;; The exit code is 0 when every other sentence is the same.

(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)

(declaim (optimize (safety 1) (debug 1) (speed 1)))

(defc %oracle-found "sentence_num_linkages_found" sb-alien:int (s sb-sys:system-area-pointer))
(defc %oracle-valid "sentence_num_valid_linkages" sb-alien:int (s sb-sys:system-area-pointer))
(defc %oracle-post "sentence_num_linkages_post_processed" sb-alien:int (s sb-sys:system-area-pointer))
(defc %oracle-length "sentence_length" sb-alien:int (s sb-sys:system-area-pointer))
(defc %oracle-unused "linkage_unused_word_cost" sb-alien:int (l sb-sys:system-area-pointer))
(defc %oracle-disjunct-cost "linkage_disjunct_cost" sb-alien:single-float (l sb-sys:system-area-pointer))
(defc %oracle-link-cost "linkage_link_cost" sb-alien:int (l sb-sys:system-area-pointer))
(defc %oracle-violation "linkage_get_violation_name" sb-sys:system-area-pointer (l sb-sys:system-area-pointer))

(defconstant +single-line+ 3 "SINGLE_LINE, the tree on one line (link-includes.h).")

(declaim (ftype (function (sb-sys:system-area-pointer) string) oracle-c-string))
(defun oracle-c-string (p)
  (if (null-sap p) "-" (sb-alien::c-string-to-string p :utf-8 'character)))

(declaim (ftype (function (sb-sys:system-area-pointer fixnum stream) t) oracle-dump))
(defun oracle-dump (s pass out)
  "What lg-oracle.c's dump() writes, for the parse PASS of sentence S."
  (let ((post (%oracle-post s)))
    (format out "P~D found=~D valid=~D post=~D null=~D~%"
            pass (%oracle-found s) (%oracle-valid s) post (%null-count s))
    (dotimes (i (min post 3))
      (let ((l (%linkage-create i s *options*)))
        (if (null-sap l)
            (format out " L~D none~%" i)
            (unwind-protect
                 (progn
                   (format out " L~D unused=~D dis=~,3F link=~D viol=~A~%" i (%oracle-unused l)
                           (%oracle-disjunct-cost l) (%oracle-link-cost l) (oracle-c-string (%oracle-violation l)))
                   (format out "  W")
                   (dotimes (w (%num-words l)) (format out " ~A" (%word l w)))
                   (format out "~%  K")
                   (dotimes (k (%num-links l))
                     (format out " ~A:~D-~D" (%link-label l k) (%link-lword l k) (%link-rword l k)))
                   (let ((tree (%tree l +single-line+)))
                     (format out "~%  T ~A~%" (oracle-c-string tree))
                     (unless (null-sap tree) (%free-tree tree))))
              (%linkage-delete l)))))))

(declaim (ftype (function (string fixnum stream) t) oracle-sentence))
(defun oracle-sentence (line i out)
  "What lg-oracle.c's main loop writes for sentence number I."
  (format out "S~D ~A~%" i line)
  (let ((s (%sentence-create line *dictionary*)))
    (if (null-sap s)
        (format out "nosentence~%")
        (unwind-protect
             (progn
               (%set-min-null *options* 0) (%set-max-null *options* 0)
               (let ((r (%sentence-parse s *options*)))
                 (cond ((/= 0 (%timer-expired *options*)) (format out "TIMEOUT~%"))
                       ((minusp r) (format out "ERR ~D~%" r))
                       (t (oracle-dump s 0 out)
                          (when (zerop (%oracle-valid s))
                            (%set-min-null *options* 1) (%set-max-null *options* (%oracle-length s))
                            (let ((r (%sentence-parse s *options*)))
                              (cond ((/= 0 (%timer-expired *options*)) (format out "TIMEOUT1~%"))
                                    ((minusp r) (format out "ERR1 ~D~%" r))
                                    (t (oracle-dump s 1 out)))))))))
          (%set-min-null *options* 0) (%set-max-null *options* 0)
          (%sentence-delete s)))))

(declaim (ftype (function (string) list) oracle-records))
(defun oracle-records (text)
  "TEXT cut into its sentences' records (each starts with a line S<n>)."
  (let ((records '()) (start nil))
    (loop for pos = 0 then (1+ nl)
          for nl = (position #\Newline text :start pos)
          while nl
          do (when (and (< pos (length text)) (char= (char text pos) #\S)
                        (< (1+ pos) (length text)) (digit-char-p (char text (1+ pos))))
               (when start (push (subseq text start pos) records))
               (setf start pos)))
    (when start (push (subseq text start) records))
    (nreverse records)))

(declaim (ftype (function (string) boolean) oracle-timeout-p))
(defun oracle-timeout-p (record)
  (and (search (format nil "~%TIMEOUT") record) t))

(let* ((file (or (second sb-ext:*posix-argv*) (namestring (merge-pathnames "tests/judge-sentences.txt" *root*))))
       (seconds (parse-integer (or (third sb-ext:*posix-argv*) "30")))
       (program (namestring (merge-pathnames "build/lg-oracle" *root*)))
       (start (get-internal-real-time))
       (c-text (with-output-to-string (out)
                 ;; C finds data/en from the current directory: the linkgram folder
                 (sb-ext:run-program program (list (princ-to-string seconds))
                                     :input file :output out :error nil
                                     :directory (namestring *root*))))
       (c-seconds (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
  (setf *max-parse-seconds* seconds)
  (open-dictionary)
  (let* ((lines (with-open-file (in file :external-format :utf-8)
                  (loop for line = (read-line in nil) while line
                        collect (string-right-trim '(#\Return) line))))
         (start (get-internal-real-time))
         (lisp-text (with-output-to-string (out)
                      (loop for line in lines for i from 0 do (oracle-sentence line i out))))
         (lisp-seconds (/ (- (get-internal-real-time) start) internal-time-units-per-second))
         (c (oracle-records c-text)) (lisp (oracle-records lisp-text))
         (same 0) (timeouts 0) (differing '()))
    (declare (type fixnum same timeouts))
    (unless (= (length c) (length lisp) (length lines))
      (format t "Oracle: C wrote ~D records, Lisp ~D, for ~D sentences~%" (length c) (length lisp) (length lines))
      (sb-ext:exit :code 1))
    (loop for a in c for b in lisp
          do (cond ((string= a b) (incf same))
                   ((or (oracle-timeout-p a) (oracle-timeout-p b)) (incf timeouts))
                   (t (push (cons a b) differing))))
    (format t "Whole parses: ~D of ~D sentences the same as C (~D with a timeout on one side, set apart); C ~,1F s, Lisp ~,1F s~%"
            same (length lines) timeouts c-seconds lisp-seconds)
    (dolist (d (subseq (reverse differing) 0 (min 5 (length differing))))
      (let ((i (or (mismatch (car d) (cdr d)) 0)))
        (format t "  ~A~%    C:    ~A~%    Lisp: ~A~%"
                (subseq (car d) 0 (or (position #\Newline (car d)) (length (car d))))
                (subseq (car d) (max 0 (- i 40)) (min (length (car d)) (+ i 80)))
                (subseq (cdr d) (max 0 (- i 40)) (min (length (cdr d)) (+ i 80))))))
    (sb-ext:exit :code (if differing 1 0))))
