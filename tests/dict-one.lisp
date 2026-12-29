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
  ;; DATA (the handler's own pointer) is not used; a DECLARE here would
  ;; not reach the callback's binding of it (SBCL 2.6 warns)
  data
  (let ((text (%error-formatmsg e)))
    (push (sb-alien::c-string-to-string text :utf-8 'character) *messages*)
    (%free text)))

(defun dict-one (folder mode out)
  "Open FOLDER's dictionary, read as MODE says, and write OUT's files."
  (%set-data-dir folder)
  (let* ((d (%dictionary-create "en"))
         (ok (not (zerop (sb-sys:sap-int d)))))
    (with-open-file (o (concatenate 'string out ".ok") :direction :output :if-exists :supersede)
      (print ok o))
    (with-open-file (o (concatenate 'string out ".messages") :direction :output :if-exists :supersede
                                                             :external-format :utf-8)
      (dolist (m (reverse *messages*)) (print m o)))
    (when (and ok (or (/= *dr-dictionaries* (if (string= mode "lisp") 1 0))
                      (/= *ap-dictionaries* (if (string= mode "lisp") 1 0))))
      (error "The dictionary's words were not made by the reader asked for"))
    (when ok (%dict-dump d (concatenate 'string out ".dump")))))

(destructuring-bind (folder mode out) (rest sb-ext:*posix-argv*)
  (%error-set-handler (sb-alien:alien-sap (sb-alien::alien-callable-function 'lg-collect-message))
                      (sb-sys:int-sap 0))
  (if (string= mode "lisp") (install-lisp-dictionary) (uninstall-lisp-dictionary))
  ;; L-2.14i: compare native entries/expressions with independent C storage.
  ;; L-2.17a: and with the words and expressions made in Lisp, which takes
  ;; the descriptors' setup in Lisp too.
  (let ((*lisp-storage* (string= mode "lisp")) (*lisp-condesc* (string= mode "lisp")))
    (install-dictionary-storage)
    (install-condesc)
    ;; L-2.17d: and the patterns and the affix file; both match the
    ;; patterns in Lisp, so that only the reading differs
    (install-lisp-regex)
    (install-token-data)
    (install-word-patterns)
    (dict-one folder mode out)))
