;;;; load-ppcre.lisp -- CL-PPCRE, from vendor/cl-ppcre, without ASDF or Quicklisp.
;;;;
;;;;   (load "src/load-ppcre.lisp")
;;;;
;;;; Compiles each file of vendor/cl-ppcre (the order of its cl-ppcre.asd)
;;;; into build/cl-ppcre/, when the compiled file is missing or older than
;;;; its source, and loads it.  A WARNING while compiling stops the load:
;;;; nothing is muffled.  Style warnings are printed and counted.

(defpackage #:lg-ppcre-loader (:use #:common-lisp))
(in-package #:lg-ppcre-loader)

(declaim (optimize (safety 3) (debug 2) (speed 0)))

(defparameter *root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*)))
  "The linkgram folder.")

(defparameter *files*
  '("packages" "specials" "util" "errors" "charset" "charmap" "chartest"
    "lexer" "parser" "regex-class" "regex-class-util" "convert" "optimize"
    "closures" "repetition-closures" "scanner" "api")
  "cl-ppcre.asd's components, in its order (:serial t).")

(declaim (ftype (function (string) (values pathname pathname)) source-and-fasl))
(defun source-and-fasl (name)
  (let ((source (merge-pathnames (concatenate 'string "vendor/cl-ppcre/" name ".lisp") *root*))
        (fasl (merge-pathnames (concatenate 'string "build/cl-ppcre/" name "."
                                            (pathname-type (compile-file-pathname "x.lisp")))
                               *root*)))
    (values source fasl)))

(defun load-ppcre ()
  "Compile (when needed) and load CL-PPCRE.  Returns the number of style warnings."
  (let ((style-warnings 0))
    (declare (type fixnum style-warnings))
    ;; one compilation unit: convert.lisp calls PARSE-TREE-SYNONYM, which
    ;; api.lisp defines later; inside one unit SBCL checks for undefined
    ;; functions once, at the end, when everything is defined
    (with-compilation-unit ()
      (dolist (name *files*)
        (multiple-value-bind (source fasl) (source-and-fasl name)
          (when (or (not (probe-file fasl)) (< (file-write-date fasl) (file-write-date source)))
            (ensure-directories-exist fasl)
            ;; compile-file's third value is true after an error or a WARNING
            ;; (not a style warning)
            (multiple-value-bind (output warnings-p failure-p)
                (handler-bind ((style-warning (lambda (c) (declare (ignore c)) (incf style-warnings))))
                  (compile-file source :output-file fasl))
              (declare (ignore output warnings-p))
              (when failure-p
                (when (probe-file fasl) (delete-file fasl))
                (error "cl-ppcre: compiling ~A gave a warning or an error" source))))
          (load fasl))))
    style-warnings))

(load-ppcre)
