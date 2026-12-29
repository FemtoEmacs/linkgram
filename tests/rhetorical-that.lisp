;;;; Regression for Chezweb's recorded correct sentences, 30 November 2026.
;;;; "that" introduces a complete clause in "What is X that Y may ...?"
;;;; The new rule must not turn ordinary verbs into clause-taking verbs.
;;;; Run: sbcl --script tests/rhetorical-that.lisp (also in make check).
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)

(defparameter *rhetorical-cases*
  '((1 . "Readers of the present paper may be asking the kind of circular question Warren McCulloch [2] made famous: \"What is a symbol that intelligence may use, and intelligence that it may use a symbol?\"")
    (1 . "What is a symbol that intelligence may use, and intelligence that it may use a symbol?")
    (1 . "What is intelligence that it may use a symbol?")
    (1 . "What is a symbol that intelligence may use?")
    (0 . "What is intelligence that it may uses a symbol?")
    (0 . "What is intelligence that it may a symbol?")
    (0 . "What is intelligence that it use a symbol?")
    (0 . "What is intelligence that it may use a symbol a symbol?")
    (0 . "Intelligence is a faculty that it may use a symbol.")
    ;; These six BLiMP cases caught an overly broad MVs- rule for "that".
    (0 . "Nina anticipated it to be nice that Jacqueline exists.")
    (0 . "Nina obligated it to be nice that Jacqueline exists.")
    (0 . "All pedestrians research those ellipses that Ellen has appreciated that disgusted this actress.")
    (0 . "Veronica investigated that students might remember Julie.")
    (0 . "Every cashier wouldn't investigate that some birds that weren't distracting Steve broke some unicycles.")
    (0 . "Melinda investigated that this girl that looked like those drawings might attack Cindy.")))

(defc %rhetorical-delete-dictionary "dictionary_delete" sb-alien:void
  (d sb-sys:system-area-pointer))
(defc %rhetorical-delete-options "parse_options_delete" sb-alien:int
  (o sb-sys:system-area-pointer))

(setf *linkage-limit* 10000)
(let ((failures 0))
  ;; Exercise both readers and tokenization paths against the same grammar.
  ;; Regex callbacks remain Lisp's, as in the other C-oracle comparisons.
  (dolist (mode '(nil t))
    (setf *lisp-dictionary* mode *lisp-tokenizer* mode *lisp-disjuncts* mode
          *lisp-expression-prune* mode *lisp-power-prune* mode *lisp-pruning* mode *lisp-count* mode *lisp-fast-match* mode *lisp-extraction* mode *lisp-post-process* mode *lisp-constituents* mode)
    (open-dictionary)
    (unwind-protect
         (dolist (test *rhetorical-cases*)
           (let ((have (verdict (cdr test))))
             (unless (= have (car test))
               (incf failures)
               (format t "FAIL ~A: wanted ~D, got ~D: ~A~%"
                       (if mode "Lisp" "C") (car test) have (cdr test)))))
      (progn
        (%rhetorical-delete-dictionary *dictionary*)
        (%rhetorical-delete-options *options*)
        (setf *dictionary* nil *options* nil))))
  (format t "Rhetorical that: ~D cases through C and Lisp, ~D failures~%"
          (length *rhetorical-cases*) failures)
  (sb-ext:exit :code (if (zerop failures) 0 1)))
