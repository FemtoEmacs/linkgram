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
  "Look up a token or its guessed class, reversing entries as C does."
  (let* ((word (%tok-subword w)) (wild (and generation (search "\\*" word)))
         (categories (and wild (string= word "\\*"))) (head +null+))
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
               (entries (%lx-lookup *sent* lookup-text (if wild 1 0))))
          (unwind-protect
               (loop for dn = entries then (%lx-next dn) until (null-sap dn) do
                 (let* ((name (%lx-name dn))
                        (text (when replacement (c-string name)))
                        (mark (and text (position +subscript-mark+ text :from-end t)))
                        (name (if replacement
                                  (%lx-intern *sent* (concatenate 'string word (if mark (subseq text mark) "")) 0)
                                  name)))
                   (setf head (%lx-new *sent* w name (lx-copy-exp (%lx-exp dn) opts) head))))
            (%lx-free *sent* entries))))
    ;; The C oracle asserts here too, including its empty wildcard case.
    (assert (not (null-sap head)) () "No expressions for ~S" word)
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
  (unless (or (null-sap x) (= (%lx-xtype x) +mt-wall+))
    (loop for node = x then (%lx-xnext node) until (null-sap node) do
      (unless (wg-stem-p (%lx-xstring node))
        (let* ((connector (%lx-zzz-connector *sent*))
               (zero (%lx-new-exp *sent* +and-type+ +null+))
               (optional (lx-join +or-type+ zero connector)))
          (%lx-set-xexp node (lx-join +and-type+ optional (%lx-xexp node))))))))
(defun lx-catenate (a b)
  (if (null-sap a) b
      (progn
        (loop for x = a then (%lx-xnext x) when (null-sap (%lx-xnext x)) do
          (%lx-set-xnext x b) (return))
        a)))
(defun lookup-expressions (sent opts)
  "Finish tokenization: alternatives, dictionary rules, guesses and quotes."
  (incf *sentences-looked-up*)
  (let* ((*sent* sent) (flags (%lx-flags sent)) (generation (logtest flags 4))
         (zzz (%lx-zzz sent)) (unknown nil) (n (%wg-length sent)))
    (dotimes (i n)
      (loop for j from 0 for w = (%lx-gword sent i j) until (null-sap w) do (%lx-alt sent i w)))
    (%lx-begin sent)
    (unwind-protect
         (dotimes (i n)
           (let ((zzz-added 0))
             (loop for j from 0 for w = (%lx-gword sent i j) until (null-sap w) do
               (let* ((word (%tok-subword w)) (status (%tok-status w))
                      (we (cond
                            ((logtest status +ws-indict+) (lx-word-expressions w nil opts generation))
                            ((logtest status +ws-regex+) (lx-word-expressions w (c-string (%tok-regex-name w)) opts generation))
                            ((and generation (search "\\*" word))
                             (prog1 (lx-word-expressions w nil opts generation) (setf (wi w 0) +ws-indict+)))
                            ((= (logand flags 3) 3)
                             (prog1 (lx-word-expressions w "<UNKNOWN-WORD>" opts generation) (%tok-add-status w 1)))
                            (t
                             (%dict-message (if (word-is-known-p word)
                                                (format nil "Internal Error: Word '~A' has bad status~%" word)
                                                (format nil "Error: Word '~A': word is unknown~%" word)))
                             (setf unknown t) nil))))
                 (when we
                   (when (and (/= i zzz-added) (not (null-sap zzz))
                              (lx-has-empty-connector (%lx-xexp we) 2 (c-string zzz)))
                     (lx-add-empty (%lx-slot sent (1- i))) (setf zzz-added i))
                   (%lx-set-slot sent i (lx-catenate (%lx-slot sent i) we)))))))
      (%lx-end sent))
    (not unknown)))
(sb-alien::define-alien-callable lg-lookup-expressions sb-alien:int
    ((sent sb-sys:system-area-pointer) (opts sb-sys:system-area-pointer))
  (handler-case (if (lookup-expressions sent opts) 1 0)
    (error (e) (tokenizer-error sent e) 0)))
