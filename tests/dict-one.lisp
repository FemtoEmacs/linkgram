;;;; dict-one.lisp -- one dictionary opened, for tests/dict-test.lisp.
;;;;
;;;;   sbcl --script tests/dict-one.lisp FOLDER c|lisp OUT
;;;;
;;;; Opens the dictionary FOLDER/en, read by C or by Lisp (src/dict.lisp),
;;;; and writes OUT.ok (t or nil), OUT.messages (Link Grammar's messages,
;;;; one s-expression each) and, when it opened, OUT.dump (lg_dict_dump).
;;;; Run with FOLDER as the current directory: Link Grammar looks for the
;;;; dictionary in the current directory (and ./data) first, and keeps the
;;;; first place it finds one for the rest of the process; hence one process
;;;; a dictionary.

(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)

(declaim (optimize (safety 1) (debug 1) (speed 1)))

(defc %error-set-handler "lg_error_set_handler" sb-sys:system-area-pointer
  (handler sb-sys:system-area-pointer) (data sb-sys:system-area-pointer))
(defc %error-formatmsg "lg_error_formatmsg" sb-sys:system-area-pointer (e sb-sys:system-area-pointer))
(defc %free "free" sb-alien:void (p sb-sys:system-area-pointer))

(defvar *messages* '() "Link Grammar's messages, newest first.")

(sb-alien::define-alien-callable lg-collect-message sb-alien:void
    ((e sb-sys:system-area-pointer) (data sb-sys:system-area-pointer))
  (declare (ignore data))
  (let ((text (%error-formatmsg e)))
    (push (sb-alien::c-string-to-string text :utf-8 'character) *messages*)
    (%free text)))

(destructuring-bind (folder mode out) (rest sb-ext:*posix-argv*)
  (%error-set-handler (sb-alien:alien-sap (sb-alien::alien-callable-function 'lg-collect-message))
                      (sb-sys:int-sap 0))
  (if (string= mode "lisp") (install-lisp-dictionary) (uninstall-lisp-dictionary))
  (%set-data-dir folder)
  (let* ((d (%dictionary-create "en"))
         (ok (not (zerop (sb-sys:sap-int d)))))
    (with-open-file (o (concatenate 'string out ".ok") :direction :output :if-exists :supersede)
      (print ok o))
    (with-open-file (o (concatenate 'string out ".messages") :direction :output :if-exists :supersede
                                                             :external-format :utf-8)
      (dolist (m (reverse *messages*)) (print m o)))
    (when ok (%dict-dump d (concatenate 'string out ".dump")))))
