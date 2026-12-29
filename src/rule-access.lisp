;;;; L-2.14m: canonical ordered link sets, available to pruning and checking.
(in-package #:linkgram)
;; INDEX: the members grouped by their key (pd-key), as C's pp_linkset
;; hashes them, built from the member list INDEXED; a new member list
;; (setf pr-set-members) is indexed again on the next lookup.
(defstruct pr-set members (capacity 0) (index nil) (indexed nil))
;; The rule and knowledge records are defined here, before pruning.lisp uses
;; their accessors, so that those calls are inlined (post-process.lisp and
;; pp-rules.lisp fill them in).
(defstruct pd-rule kind index selector patterns linkset domain message)
(defstruct pr-knowledge sets rules)
(declaim (ftype function pr-ordered-members pr-for pr-native-rules pr-native-sets pr-bounded-type pr-for-sentence install-pp-rules)
         (ftype (function ((or null simple-string) pr-set t) boolean) pr-in-set))
