;;;; Lisp file reads must follow C's process directory on every OS.
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(load (merge-pathnames "platform.lisp" *load-truename*))
(in-package #:linkgram)
(let* ((original (sb-unix:posix-getcwd))
       (folder (merge-pathnames "build/dictionary paths test/" *root*))
       (file (merge-pathnames "sample.words" folder))
       (bytes (make-array 5 :element-type '(unsigned-byte 8)
                           :initial-contents '(97 10 0 206 177)))
       (*default-pathname-defaults* *root*))
  (ensure-directories-exist file)
  (with-open-file (out file :direction :output :if-exists :supersede
                           :element-type '(unsigned-byte 8))
    (write-sequence bytes out))
  (unwind-protect
       (progn
         (test-change-directory folder)
         (dolist (path (list "sample.words" "./sample.words"
                             (sb-ext:native-namestring file)))
           (assert (equalp bytes (dr-file-octets path)) ()
                   "File reads ignored the process directory: ~A" path))
         ;; The real failure: C finds ./en, then Lisp reads en/words/... .
         (test-change-directory (merge-pathnames "data/" *root*))
         (let ((made *dr-dictionaries*))
           (open-dictionary)
           (assert (= (1+ made) *dr-dictionaries*))
           (assert (plusp (result-linkages (parse "The cats ran."))))))
    (test-change-directory original)
    (delete-file file)))
(format t "PASS dictionary paths: relative/absolute files and a moved dictionary~%")
