;;;; Resolve every C function declared by Lisp before the long comparisons.
;;;; Windows must export the internal C helpers as Unix libraries do.
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(load (merge-pathnames "platform.lisp" *load-truename*))
(in-package #:linkgram)
(let ((names nil) (missing nil) (end (gensym "EOF")))
  (labels ((collect-names (form)
             (when (consp form)
               (when (and (symbolp (car form))
                          (member (symbol-name (car form))
                                  '("DEFC" "DEFSAP") :test #'string=)
                          (consp (cdr form)) (consp (cddr form))
                          (symbolp (second form))
                          (stringp (third form)))
                 (pushnew (third form) names :test #'string=))
               (when (and (eq (car form) 'sb-alien:define-alien-routine)
                          (consp (second form))
                          (stringp (first (second form))))
                 (pushnew (first (second form)) names :test #'string=))
               (collect-names (car form))
               (collect-names (cdr form)))))
    ;; These are the project's trusted source files, including #. constants.
    (dolist (file (append (directory (merge-pathnames "src/*.lisp" *root*))
                        (directory (merge-pathnames "tests/*.lisp" *root*))))
      (with-open-file (stream file :external-format :utf-8)
        (loop for form = (read stream nil end)
              until (eq form end) do (collect-names form)))))
  (test-change-directory *root*)
  (let ((file (test-temp-file
               (format nil "linkgram-platform-~D-~D.tmp"
                       (get-universal-time) (random 1000000)))))
    (unwind-protect
         (with-open-file (out file :direction :output :if-exists :error)
           (write-line "test temporary folder" out))
      (when (probe-file file) (delete-file file))))
  (assert (member "resources_reset" names :test #'string=))
  (dolist (name names)
    (unless (handler-case (sb-sys:find-foreign-symbol-address name)
              (error () nil))
      (push name missing)))
  (when missing
    (error "C library does not export: ~{~A~^, ~}"
           (sort missing #'string<)))
  (format t "PASS ffi-symbols: ~D C functions resolve~%" (length names)))
