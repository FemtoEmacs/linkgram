;;;; L-2.14k: native access during Lisp pruning, raw functions for C views.
(in-package #:linkgram)
(defvar *kd-current* nil)
;; The native disjunct and connector records (src/disjunct-storage.lisp
;; fills them), defined here so that power pruning, loaded first, can
;; declare slots of these types and inline their accessors.
(defstruct kd-d view next left right origins origin-view original-origins text cost
  ;; L-2.14s: the fast matcher's flags and the counter's cached count, as
  ;; C keeps them in its Disjunct (match_left, match_right, rcount_index,
  ;; lrcount), for src/native-parse.lisp
  (ml nil :type boolean) (mr nil :type boolean)
  (rci 0 :type fixnum) (lrc 0 :type fixnum))
;; DP and DP-OWNER: the pruning record (dp-con) of this connector during one
;; power-pruning callback (DP-OWNER, its dp-context): pruning goes from the
;; native connector to its record directly, without a C address (L-2.14o).
(defstruct kd-c
  (index 0 :type fixnum)
  ;; DESC: the dictionary's descriptor record (src/condesc.lisp, L-2.14y)
  (view nil) (next nil) (desc nil :type (or null condesc))
  (fields (make-array 8 :element-type '(signed-byte 32) :initial-element 0)
   :type (simple-array (signed-byte 32) (8)))
  origins origin-view original-origins (dp nil) (dp-owner nil))
;; VIEWS: whether C has copies of the records (kd-register-views,
;; kd-publish).  A block Lisp packed for pruning has none until a C reader
;; asks (operation 6, kd-ensure-views; L-2.14v).
;; DBASE, CBASE: where C's room for the disjunct and connector copies
;; starts (addresses), kept for copies made after C frees its tracon
;; sharing (L-2.15a: the block for parsing, lazily).
(defstruct kd-block id sent ts pruning disjuncts connectors heads tracons ncu gwords saved (views t)
  (dbase 0 :type (unsigned-byte 64)) (cbase 0 :type (unsigned-byte 64)))
(defstruct kd-prune ptr block fields nulls ml ml-pointer tables)
(defvar *kd-rows* (make-hash-table :test 'eql))
(declaim (ftype function kd-context kd-bucket-list kd-row kd-view)
         (ftype (function (symbol t &optional t t t t) (values t t)) kd-access))
(defmacro kd-defsap (name cname result &rest args)
  (let ((raw (intern (concatenate 'string "%KD-RAW-" (symbol-name name)) :linkgram))
        (vars (mapcar #'first args)) (answer (gensym "ANSWER")) (handled (gensym "HANDLED")))
    `(progn
       (defsap ,raw ,cname ,result ,@args)
       (declaim (notinline ,name))
       (defun ,name ,vars
         (if *kd-current*
             (multiple-value-bind (,answer ,handled) (kd-access ',name ,@vars)
               (if ,handled ,answer (,raw ,@vars)))
             (,raw ,@vars))))))
