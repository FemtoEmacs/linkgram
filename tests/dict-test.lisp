;;;; dict-test.lisp -- the dictionary read in Lisp against the one C reads.
;;;;
;;;; Run from the linkgram folder (make check runs it):
;;;;
;;;;   sbcl --script tests/dict-test.lisp
;;;;
;;;; Stage L-1.2: src/dict.lisp reads Link Grammar's dictionary files in
;;;; place of C's read-dict.c.  This opens the dictionary twice, read by C
;;;; (the oracle) and by Lisp, writes each out whole (lg_dict_dump: every
;;;; word, its file and its expression, the defines, the tags, the affix
;;;; table) and compares the two texts.  Then the same for each case of
;;;; tests/dict-cases.txt, which adds entries to a copy of the dictionary:
;;;; the features data/en does not use (^, $, #include) and the errors a
;;;; reader must report.  Both readers must succeed or fail alike, with the
;;;; same messages, and build the same dictionary.  The exit code is 0 when
;;;; all agree.

(defpackage #:dict-test (:use #:common-lisp))
(in-package #:dict-test)

(declaim (optimize (safety 1) (debug 1) (speed 1)))

(defparameter *root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*)))
  "The linkgram folder.")

(defparameter *work* (merge-pathnames "build/dict-test/" *root*))

(declaim (ftype (function (pathname) (simple-array (unsigned-byte 8) (*))) file-bytes))
(defun file-bytes (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence b in)
      b)))

(declaim (ftype (function (pathname (simple-array (unsigned-byte 8) (*))) t) write-bytes))
(defun write-bytes (path bytes)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (write-sequence bytes out)))

(declaim (ftype (function (pathname) string) file-text))
(defun file-text (path)
  (sb-ext:octets-to-string (file-bytes path) :external-format :utf-8))

(declaim (ftype (function (pathname) t) read-all))
(defun read-all (path)
  (with-open-file (in path :external-format :utf-8)
    (loop for x = (read in nil in) until (eq x in) collect x)))

(declaim (ftype (function (pathname boolean pathname) t) start-opening))
(defun start-opening (data lisp out)
  "Start opening the dictionary of the folder DATA (DATA/en) in a process of
its own (tests/dict-one.lisp), read in Lisp when LISP, its results in the
files OUT.ok, OUT.messages, OUT.dump.  The process, still running."
  (sb-ext:run-program sb-ext:*runtime-pathname*
                      (list "--core" (namestring sb-ext:*core-pathname*) "--script"
                            (namestring (merge-pathnames "tests/dict-one.lisp" *root*))
                            (namestring data) (if lisp "lisp" "c") (namestring out))
                      :directory (namestring data) :output nil :error nil :wait nil))

(declaim (ftype (function (t pathname) list) opening-result))
(defun opening-result (process out)
  "(ok messages dump-text) of the opening PROCESS, once it has ended."
  (sb-ext:process-wait process)
  (sb-ext:process-close process)
  (let* ((out (namestring out))
         (ok (and (probe-file (concatenate 'string out ".ok"))
                  (first (read-all (pathname (concatenate 'string out ".ok")))))))
    (list ok
          (if (probe-file (concatenate 'string out ".messages"))
              (read-all (pathname (concatenate 'string out ".messages")))
              (list (format nil "(the process ended with code ~D, without its messages)"
                            (sb-ext:process-exit-code process))))
          (if ok (file-text (pathname (concatenate 'string out ".dump"))) ""))))

(declaim (ftype (function (pathname boolean pathname) list) open-and-dump))
(defun open-and-dump (data lisp out)
  (opening-result (start-opening data lisp out) out))

(declaim (ftype (function () list) read-cases))
(defun read-cases ()
  "The cases of tests/dict-cases.txt: (name text files), FILES ((name text) ...)."
  (let ((cases '()))
    (with-open-file (in (merge-pathnames "tests/dict-cases.txt" *root*) :external-format :utf-8)
      (loop for line = (read-line in nil nil)
            while line
            do (cond ((and (>= (length line) 4) (string= "=== " line :end2 4))
                      (push (list (subseq line 4) "" '()) cases))
                     ((null cases))     ; the comments before the first case
                     ((and (>= (length line) 4) (string= "--- " line :end2 4))
                      (push (list (subseq line 4) "") (third (first cases))))
                     ((third (first cases))
                      (let ((f (first (third (first cases)))))
                        (setf (second f) (format nil "~A~A~%" (second f) line))))
                     (t (setf (second (first cases)) (format nil "~A~A~%" (second (first cases)) line))))))
    (mapcar (lambda (c) (list (first c) (second c) (reverse (third c)))) (reverse cases))))

(declaim (ftype (function (string string list) pathname) make-case-folder))
(defun make-case-folder (name text files)
  "A copy of data/ in build/dict-test/NAME/, with TEXT added to en/4.0.dict
and FILES in en/."
  (let ((folder (merge-pathnames (concatenate 'string name "/") *work*))
        (source (merge-pathnames "data/en/" *root*)))
    (dolist (f (directory (merge-pathnames "**/*.*" source)))
      (let ((relative (enough-namestring f source)))
        (when (pathname-name f)
          (write-bytes (merge-pathnames (concatenate 'string "en/" relative) folder) (file-bytes f)))))
    (write-bytes (merge-pathnames "en/4.0.dict" folder)
                 (concatenate '(simple-array (unsigned-byte 8) (*))
                              (file-bytes (merge-pathnames "4.0.dict" source))
                              (sb-ext:string-to-octets (format nil "~%~A" text) :external-format :utf-8)))
    (dolist (f files)
      (write-bytes (merge-pathnames (concatenate 'string "en/" (first f)) folder)
                   (sb-ext:string-to-octets (second f) :external-format :utf-8)))
    folder))

(declaim (ftype (function (string pathname pathname) (values list list)) compare))
(defun compare (name data dumps)
  "Open DATA's dictionary with both readers, writing their files in the
folder DUMPS: NIL when they agree, else why not; and C's result."
  (ensure-directories-exist dumps)
  (dolist (f (directory (merge-pathnames "*.*" dumps)))
    (when (member (pathname-type f) '("ok" "messages" "dump") :test #'equal) (delete-file f)))
  (when (search "c-bug-" name)
    ;; C's reader is wrong there (tests/dict-cases.txt): Lisp alone, which
    ;; must fail with a message
    (let ((l (open-and-dump data t (merge-pathnames "lisp" dumps))))
      (return-from compare
        (values (if (or (first l) (not (find-if (lambda (m) (search "Error:" m)) (second l))))
                    (list name "the Lisp reader did not fail with an error" '() (second l))
                    nil)
                l))))
  ;; both at once
  (let* ((cp (start-opening data nil (merge-pathnames "c" dumps)))
         (lp (start-opening data t (merge-pathnames "lisp" dumps)))
         (c (opening-result cp (merge-pathnames "c" dumps)))
         (l (opening-result lp (merge-pathnames "lisp" dumps))))
    (values
     (cond ((not (eq (first c) (first l)))
            (list name (format nil "C ~:[failed~;succeeded~], Lisp ~:[failed~;succeeded~]" (first c) (first l))
                  (second c) (second l)))
           ((not (equal (second c) (second l)))
            (list name "different messages" (second c) (second l)))
           ((not (string= (third c) (third l)))
            (list name (format nil "different dictionaries: diff ~A ~A"
                               (merge-pathnames "c.dump" dumps) (merge-pathnames "lisp.dump" dumps))))
           ;; a case named error-... must fail, the others must not
           ((not (eq (first c) (not (search "error-" name))))
            (list name (format nil "both ~:[failed~;succeeded~], unlike what the case is for" (first c))
                  (second c) (second l)))
           (t nil))
     c)))

(declaim (ftype (function (list) list) notable))
(defun notable (messages)
  "MESSAGES without those every opening gives (where, the locale)."
  (remove-if (lambda (m) (or (search "ocale" m) (search "Dictionary found" m))) messages))

(let* ((start (get-internal-real-time))
       (failures '())
       (shown '())
       (entries 0))
  (declare (type fixnum entries))
  (multiple-value-bind (r c) (compare "data/en" (merge-pathnames "data/" *root*) (merge-pathnames "data-en/" *work*))
    (when r (push r failures))
    (let ((dump (third c)))
      (when (search "dictionary entries=" dump)
        (setf entries (parse-integer dump :start (+ (search "dictionary entries=" dump) 19) :junk-allowed t)))))
  (let ((cases (read-cases)))
    (dolist (case cases)
      (destructuring-bind (name text files) case
        (multiple-value-bind (r c) (compare name (make-case-folder name text files)
                                            (merge-pathnames (concatenate 'string name "/") *work*))
          (when r (push r failures))
          (push (list name (notable (second c))) shown))))
    (format t "Dictionary read in Lisp: data/en ~:[DIFFERENT from C's~;the same as C's~] (~D words); ~
               ~D of ~D cases the same as C (tests/dict-cases.txt), in ~,1F s~%"
            (not (find "data/en" failures :key #'first :test #'string=)) entries
            (- (length cases) (count "data/en" failures :key #'first :test-not #'string=))
            (length cases)
            (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
  (when (equal (sb-ext:posix-getenv "SHOW") "1")
    (dolist (x (reverse shown))
      (format t "~A:~%~{  ~A~}" (first x) (second x))))
  (dolist (f (reverse failures))
    (format t "  ~A: ~A~%" (first f) (second f))
    (when (cddr f)
      (format t "    C:    ~S~%    Lisp: ~S~%" (third f) (fourth f))))
  (sb-ext:exit :code (if failures 1 0)))
