;;;; Copyright (c) 2004 Daniel Sleator, Davy Temperley and John Lafferty.
;;;; Copyright (c) 2009, 2012-2014 Linas Vepstas; 2014 Amir Plivatsky.
;;;; Translation under LGPL 2.1; see COPYING and the original C notices.
;;;; L-1.5, lookup-exprs.c (Link Grammar 5.13.2, LGPL 2.1) in SBCL.
;;;; Select rules, copy their trees and line up each slot's expression list.
(in-package #:linkgram)
(declaim (optimize (safety 1) (debug 1) (speed 2)))
(defsap %lx-begin "lg_lx_begin" sb-alien:void (s :sap))
(defsap %lx-end "lg_lx_end" sb-alien:void (s :sap))
(defsap %lx-flags "lg_lx_flags" sb-alien:int (s :sap))
(defsap %lx-gword "lg_lx_gword" sb-sys:system-area-pointer (s :sap) (i sb-alien:unsigned-int) (j sb-alien:unsigned-int))
(defsap %lx-alt "lg_lx_alt" sb-alien:void (s :sap) (i sb-alien:unsigned-int) (w :sap))
(defsap %lx-lookup "lg_lx_lookup" sb-sys:system-area-pointer (s :sap) (text utf8) (wild sb-alien:int))
(defsap %lx-free "lg_lx_free" sb-alien:void (s :sap) (dn :sap))
(defsap %lx-next "lg_lx_next" sb-sys:system-area-pointer (dn :sap))
(defsap %lx-name "lg_lx_name_pointer" sb-sys:system-area-pointer (dn :sap))
(defsap %lx-exp "lg_lx_expression" sb-sys:system-area-pointer (dn :sap))
(defsap %lx-categories "lg_lx_categories" sb-alien:unsigned-int (s :sap))
(defsap %lx-category "lg_lx_category" sb-sys:system-area-pointer (s :sap) (i sb-alien:unsigned-int))
(defsap %lx-intern "lg_lx_intern" sb-sys:system-area-pointer (s :sap) (text utf8) (dict sb-alien:int))
(defsap %lx-new "lg_lx_new" sb-sys:system-area-pointer (s :sap) (w :sap) (text :sap) (e :sap) (next :sap))
(defsap %lx-xnext "lg_lx_xnext" sb-sys:system-area-pointer (x :sap))
(defsap %lx-set-xnext "lg_lx_set_xnext" sb-alien:void (x :sap) (next :sap))
(defsap %lx-xexp "lg_lx_xexp" sb-sys:system-area-pointer (x :sap))
(defsap %lx-set-xexp "lg_lx_set_xexp" sb-alien:void (x :sap) (e :sap))
(defsap %lx-xstring "lg_lx_xstring" utf8 (x :sap))
(defsap %lx-xtype "lg_lx_xtype" sb-alien:int (x :sap))
(defsap %lx-slot "lg_lx_slot" sb-sys:system-area-pointer (s :sap) (i sb-alien:unsigned-int))
(defsap %lx-set-slot "lg_lx_set_slot" sb-alien:void (s :sap) (i sb-alien:unsigned-int) (x :sap))
(defsap %lx-clone "lg_lx_clone" sb-sys:system-area-pointer (s :sap) (e :sap))
(defsap %lx-tag "lg_lx_tag" sb-alien:int (e :sap))
(defsap %lx-dialect "lg_lx_dialect" sb-alien:single-float (e :sap) (opts :sap))
(defsap %lx-cost "lg_lx_cost" sb-alien:void (e :sap) (cost sb-alien:single-float))
(defsap %lx-first "lg_lx_first" sb-alien:void (e :sap) (first :sap))
(defsap %lx-enext "lg_lx_enext" sb-alien:void (e :sap) (next :sap))
(defsap %lx-zzz "lg_lx_zzz" sb-sys:system-area-pointer (s :sap))
(defsap %lx-connector "lg_lx_connector" utf8 (e :sap))
(defsap %lx-new-exp "lg_lx_new_exp" sb-sys:system-area-pointer (s :sap) (type sb-alien:int) (first :sap))
(defsap %lx-zzz-connector "lg_lx_zzz_connector" sb-sys:system-area-pointer (s :sap))
(defvar *sentences-looked-up* 0)
;; L-2.14x: src/word-index.lisp, loaded later
(declaim (ftype (function (string boolean sb-sys:system-area-pointer function) boolean) wi-map-entries))
;; L-2.15d: the sentence's expressions as Lisp records (src/sentence-expressions.lisp)
(defvar *se-pending* (make-hash-table :test 'eql)
  "The Lisp expressions of each sentence's X nodes (by the sentence's and
the node's addresses), from the lookup until the tokenizer's import.")
(defvar *se-lookup* nil "T while the lookup of *SENT* makes Lisp expressions.")
(defvar *se-zzz* nil "The descriptor of the ZZZ connector, for *SENT*'s lookup.")
;; The functions of src/sentence-expressions.lisp, loaded later, are called
;; through their names.
(declaim (ftype (function () t) se-zzz))
(defsap %lx-dict "lg_lx_dict" sb-sys:system-area-pointer (s :sap))

(defun lx-copy-exp (e opts)
  "copy_Exp: duplicate each operand, preserving its order and dialect cost."
  (when (null-sap e) (return-from lx-copy-exp +null+))
  (let ((copy (%lx-clone *sent* e)))
    (unless (= (%exp-type e) +connector-type+)
      (when (and (not (null-sap opts)) (= (%lx-tag e) 1))
        (%lx-cost copy (+ (%exp-cost e) (%lx-dialect e opts))))
      (let ((last +null+))
        (%lx-first copy +null+)
        (loop for child = (%exp-first e) then (%exp-next child) until (null-sap child) do
          (let ((new (lx-copy-exp child opts)))
            (if (null-sap last) (%lx-first copy new) (%lx-enext last new))
            (setf last new)))
        (unless (null-sap last) (%lx-enext last +null+))))
    copy))
(defun lx-word-expressions (w replacement opts generation)
  "Look up a token or its guessed class, reversing entries as C does.
L-2.15f: for a record W (TD-WORD), its X nodes are records (TD-X)."
  (let* ((word (tok-subword w)) (wild (and generation (search "\\*" word)))
         (categories (and wild (string= word "\\*"))) (head (if *tg* nil +null+)))
    (if categories
        (progn
          (assert (plusp (%lx-categories *sent*)))
          (loop for i from 1 to (%lx-categories *sent*) do
            (setf head (%lx-new *sent* w (%lx-intern *sent* (format nil " ~a" (string-downcase (format nil "~x" i))) 1)
                                (lx-copy-exp (%lx-category *sent* i) opts) head))))
        (let* ((lookup-text (if wild
                                (let ((slash (position #\\ word)))
                                  (concatenate 'string (subseq word 0 slash) (subseq word (1+ slash))))
                                (or replacement word)))
               (add (lambda (name copy)
                      (if *tg*
                          ;; L-2.15f: a record, with the expression's record
                          (let* ((text (if (stringp name) name (c-string name)))
                                 (mark (and replacement (position +subscript-mark+ text :from-end t))))
                            (setf head (make-td-x :text (if replacement
                                                            (concatenate 'string word (if mark (subseq text mark) ""))
                                                            text)
                                                  :word w
                                                  :expression (if (funcall 'se-record-p copy) copy
                                                                  (funcall 'se-import-expression copy))
                                                  :next head)))
                      (let* ((text (when replacement (c-string name)))
                             (mark (and text (position +subscript-mark+ text :from-end t)))
                             (name (if replacement
                                       (%lx-intern *sent* (concatenate 'string word (if mark (subseq text mark) "")) 0)
                                       name)))
                        ;; a Lisp record (L-2.15d) is kept beside the C node
                        (if (funcall 'se-record-p copy)
                            (progn (setf head (%lx-new *sent* w name +null+ head))
                                   (funcall 'se-set-x-expression head copy))
                            (setf head (%lx-new *sent* w name copy head))))))))
          ;; L-2.14x: the Lisp word index (src/word-index.lisp), whose
          ;; copies are made from the dictionary's Lisp records (L-2.15c),
          ;; as Lisp records (L-2.15d); or C's
          (unless (if *se-lookup*
                      (funcall 'se-map-entries lookup-text (and wild t) opts add)
                      (wi-map-entries lookup-text (and wild t) opts add))
            (let ((entries (%lx-lookup *sent* lookup-text (if wild 1 0))))
              (unwind-protect
                   (loop for dn = entries then (%lx-next dn) until (null-sap dn) do
                     (funcall add (%lx-name dn) (lx-copy-exp (%lx-exp dn) opts)))
                (%lx-free *sent* entries))))))
    ;; The C oracle asserts here too, including its empty wildcard case.
    (assert (not (gnull-p head)) () "No expressions for ~S" word)
    head))
(defun lx-has-empty-connector (exp depth zzz)
  (cond ((= (%exp-type exp) +connector-type+)
         (and (= (%exp-dir exp) (char-code #\-)) (string= (%lx-connector exp) zzz)))
        ((zerop depth) nil)
        (t (loop for child = (%exp-first exp) then (%exp-next child) until (null-sap child)
                 thereis (lx-has-empty-connector child (1- depth) zzz)))))
(defun lx-join (type a b)
  (%lx-enext a b)
  (%lx-new-exp *sent* type a))
(defun lx-add-empty (x)
  "A quote needs the preceding word to offer an optional ZZZ+ link."
  (when (td-x-p x)
    ;; L-2.15f: X nodes as records
    (unless (= (svref (td-word-fields (td-x-word x)) 2) +mt-wall+)
      (loop for node = x then (td-x-next node) while node do
        (unless (wg-stem-p (td-x-text node))
          (setf (td-x-expression node) (funcall 'se-with-empty (td-x-expression node) (se-zzz))))))
    (return-from lx-add-empty))
  (unless (or (gnull-p x) (= (%lx-xtype x) +mt-wall+))
    (loop for node = x then (%lx-xnext node) until (null-sap node) do
      (unless (wg-stem-p (%lx-xstring node))
       (let ((e (funcall 'se-x-expression node)))
        (if (funcall 'se-record-p e)
            (funcall 'se-set-x-expression node (funcall 'se-with-empty e (se-zzz)))
        (let* ((connector (%lx-zzz-connector *sent*))
               (zero (%lx-new-exp *sent* +and-type+ +null+))
               (optional (lx-join +or-type+ zero connector)))
          (%lx-set-xexp node (lx-join +and-type+ optional (%lx-xexp node))))))))))
(defun lx-catenate (a b)
  (when (or (td-x-p a) (td-x-p b))
    ;; L-2.15f: X nodes as records
    (return-from lx-catenate
      (if (null a) b
          (progn (loop for x = a then (td-x-next x) unless (td-x-next x) do (setf (td-x-next x) b) (return))
                 a))))
  (if (gnull-p a) b
      (progn
        (loop for x = a then (%lx-xnext x) when (null-sap (%lx-xnext x)) do
          (%lx-set-xnext x b) (return))
        a)))
(declaim (ftype (function (sb-sys:system-area-pointer) sb-sys:system-area-pointer) lx-zzz))
(defun lx-zzz (sent)
  "The dictionary's ZZZ connector name (C's string), or a null pointer."
  (if *ls* (sb-sys:int-sap (sf-zzz (ls-facts *ls*))) (%lx-zzz sent)))
(defun se-zzz ()
  "The ZZZ connector's descriptor (*SENT*'s dictionary), once per lookup."
  (or *se-zzz* (setf *se-zzz* (funcall 'se-descriptor-named (funcall 'sentence-condescs *sent*) (c-string (lx-zzz *sent*))))))
(declaim (ftype (function (fixnum) t) lx-slot-x) (ftype (function (fixnum t) t) lx-set-slot-x))
(defun lx-slot-x (i)
  "Slot I's X nodes: records (L-2.15f) or C's."
  (if *tg* (td-slot-expressions (tg-slot i)) (%lx-slot *sent* i)))
(defun lx-set-slot-x (i x)
  (if *tg* (setf (td-slot-expressions (tg-slot i)) x) (%lx-set-slot *sent* i x)))
(defun lookup-expressions (sent opts)
  "Finish tokenization: alternatives, dictionary rules, guesses and quotes."
  (incf *sentences-looked-up*)
  (remhash (sb-sys:sap-int sent) *se-pending*)
  (let* ((*sent* sent) (*tg* (tg-for sent))
         (*se-lookup* (funcall 'se-mode-p sent)) (*se-zzz* nil)
         (flags (if *ls* (sf-lookup-flags (ls-facts *ls*)) (%lx-flags sent))) (generation (logtest flags 4))
         (zzz (lx-zzz sent)) (unknown nil) (n (g-length)))
    (when *se-lookup* (incf (symbol-value '*se-lookups*)))
    (dotimes (i n)
      (loop for j from 0 for w = (g-slot-word i j) until (gnull-p w) do (g-slot-alternative i w)))
    (unless *ls* (%lx-begin sent))
    (unwind-protect
         (dotimes (i n)
           (let ((zzz-added 0))
             (loop for j from 0 for w = (g-slot-word i j) until (gnull-p w) do
               (let* ((word (tok-subword w)) (status (tok-status w))
                      (we (cond
                            ((logtest status +ws-indict+) (lx-word-expressions w nil opts generation))
                            ((logtest status +ws-regex+) (lx-word-expressions w (tok-regex-text w) opts generation))
                            ((and generation (search "\\*" word))
                             (prog1 (lx-word-expressions w nil opts generation) (setf (wi w 0) +ws-indict+)))
                            ((= (logand flags 3) 3)
                             (prog1 (lx-word-expressions w "<UNKNOWN-WORD>" opts generation) (tok-add-status w 1)))
                            (t
                             (%dict-message (if (word-is-known-p word)
                                                (format nil "Internal Error: Word '~A' has bad status~%" word)
                                                (format nil "Error: Word '~A': word is unknown~%" word)))
                             (setf unknown t) nil))))
                 (when we
                   (when (and (/= i zzz-added) (not (null-sap zzz))
                              (let ((e (if *tg* (td-x-expression we) (funcall 'se-x-expression we))))
                                (if (funcall 'se-record-p e)
                                    (funcall 'se-has-empty-connector e 2 (se-zzz))
                                    (lx-has-empty-connector e 2 (c-string zzz)))))
                     (lx-add-empty (lx-slot-x (1- i))) (setf zzz-added i))
                   (lx-set-slot-x i (lx-catenate (lx-slot-x i) we)))))))
      (unless *ls* (%lx-end sent)))
    (not unknown)))
(sb-alien::define-alien-callable lg-lookup-expressions sb-alien:int
    ((sent sb-sys:system-area-pointer) (opts sb-sys:system-area-pointer))
  (handler-case (if (lookup-expressions sent opts) 1 0)
    (error (e) (tokenizer-error sent e) 0)))
