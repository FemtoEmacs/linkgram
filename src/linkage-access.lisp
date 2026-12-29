;;;; L-2.14l: native linkage access, with explicit raw C-view readers.
(in-package #:linkgram)
(declaim (ftype function lk-access lk-for lk-sentence-for lk-sort lk-violation))
(defmacro lk-defsap (name cname result &rest args)
  (let ((raw (intern (concatenate 'string "%LK-RAW-" (symbol-name name)) :linkgram))
        (vars (mapcar #'first args)) (answer (gensym)) (handled (gensym)))
    `(progn
       (defsap ,raw ,cname ,result ,@args)
       (declaim (notinline ,name))
       (defun ,name ,vars
         ;; L-2.15e: no list made for each call
         (multiple-value-bind (,answer ,handled) (lk-access ',name ,@vars)
           (if ,handled ,answer (,raw ,@vars)))))))
