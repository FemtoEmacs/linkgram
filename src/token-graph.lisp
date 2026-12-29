;;;; Copyright (c) 2004 Daniel Sleator, Davy Temperley and John Lafferty.
;;;; Copyright (c) 2009, 2012-2014 Linas Vepstas; 2014 Amir Plivatsky.
;;;; Translation under LGPL 2.1; see COPYING and the original C notices.
;;;; L-2.15f: the tokenizer's operations on a word and on the sentence's
;;;; graph (src/token-records.lisp): each works on a record (a TD-WORD, while
;;;; *TG* is the sentence's TG) or on C's Gword (a SAP), as before.  Loaded
;;;; after the C functions they call (src/tokenize.lisp, src/wordgraph.lisp,
;;;; src/lookup-exprs.lisp), which call these in turn.
(in-package #:linkgram)
(declaim (optimize (safety 1) (debug 1) (speed 2)))

(declaim (ftype (function (t) simple-string) tok-subword)
         (ftype (function (t) fixnum) tok-status tok-step tok-morpheme-type)
         (ftype (function (t fixnum) (values)) tok-add-status tok-set-step tok-set-morpheme-type)
         (ftype (function (t) t) tok-prev0 tok-next0 tok-regex-name)
         (ftype (function (t t) (values)) tok-set-regex-name)
         (ftype (function (t) (or null simple-string)) tok-regex-text))
(defun tok-subword (w)
  (if (td-word-p w) (td-word-text w) (coerce (%tok-subword w) 'simple-string)))
(defun tok-status (w)
  (if (td-word-p w) (svref (td-word-fields w) 0) (%tok-status w)))
(defun tok-add-status (w bits)
  (if (td-word-p w)
      (setf (svref (td-word-fields w) 0) (logior bits (the fixnum (svref (td-word-fields w) 0))))
      (%tok-add-status w bits))
  (values))
(defun tok-step (w)
  (if (td-word-p w) (svref (td-word-fields w) 1) (%tok-step w)))
(defun tok-set-step (w step)
  (if (td-word-p w) (setf (svref (td-word-fields w) 1) step) (%tok-set-step w step))
  (values))
(defun tok-morpheme-type (w)
  (if (td-word-p w) (svref (td-word-fields w) 2) (%tok-morpheme-type w)))
(defun tok-set-morpheme-type (w mt)
  (if (td-word-p w) (setf (svref (td-word-fields w) 2) mt) (%tok-set-morpheme-type w mt))
  (values))
(defun tok-prev0 (w)
  "w->prev[0]."
  (if (td-word-p w) (svref (svref (td-word-lists w) 1) 0) (%tok-prev0 w)))
(defun tok-next0 (w)
  "w->next[0], or no word."
  (if (td-word-p w)
      (let ((next (svref (td-word-lists w) 0))) (and next (svref next 0)))
      (%tok-next0 w)))
(defun tok-regex-name (w)
  "W's regex name: a string or NIL (a record), a C string or a null
pointer (C's Gword)."
  (if (td-word-p w) (td-word-regex w) (%tok-regex-name w)))
(defun tok-regex-text (w)
  "W's regex name as a string, or NIL."
  (let ((name (tok-regex-name w)))
    (cond ((null name) nil)
          ((stringp name) (coerce name 'simple-string))
          ((zerop (sb-sys:sap-int name)) nil)
          (t (c-string name)))))
(defun tok-set-regex-name (w name)
  "Set W's regex name to NAME, as TOK-REGEX-NAME gives it (or a C string)."
  (if (td-word-p w)
      (setf (td-word-regex w) (if (stringp name) name (c-string name)))
      (%tok-set-regex-name w name))
  (values))

;;; The graph of the sentence

(declaim (ftype (function (string) td-word) tg-new-word))
(defun tg-new-word (text)
  "gword_new(): a new word of *TG*, numbered and chained as C does."
  (let* ((words (tg-words *tg*))
         (w (make-td-word :text (coerce text 'simple-string) :number (fill-pointer words)
                          :fields (vector 0 0 0 0 0 0 0 -1 -1) :lists (vector nil nil nil nil))))
    (vector-push-extend w words)
    w))
(declaim (ftype (function (t fixnum) list) g-neighbors))
(defun g-neighbors (w side)
  "W's next (SIDE 0) or previous (1) words, in order."
  (if (td-word-p w)
      (let ((v (svref (td-word-lists w) side))) (and v (coerce v 'list)))
      (loop for i from 0 for p = (%wg-neighbor w side i) until (null-sap p) collect p)))
(declaim (ftype (function (t fixnum t) (values)) g-append))
(defun g-append (w side v)
  "gwordlist_append() to W's next (SIDE 0) or previous (1) words."
  (if (td-word-p w)
      (let ((old (svref (td-word-lists w) side)))
        (setf (svref (td-word-lists w) side) (if old (concatenate 'simple-vector old (vector v)) (vector v))))
      (%wg-append w side v))
  (values))
(declaim (ftype (function (t fixnum fixnum t) (values)) g-set-neighbor))
(defun g-set-neighbor (w side i v)
  "W's next (SIDE 0) or previous (1) word I becomes V."
  (if (td-word-p w) (setf (svref (svref (td-word-lists w) side) i) v) (%wg-replace w side i v))
  (values))
(declaim (ftype (function (t) (or null string)) g-label))
(defun g-label (w)
  (if (td-word-p w) (td-word-label w)
      (let ((p (%wg-label w))) (if (null-sap p) nil (c-string p)))))
(declaim (ftype (function (t string) (values)) g-set-label))
(defun g-set-label (w text)
  (if (td-word-p w) (setf (td-word-label w) (coerce text 'simple-string)) (%wg-set-label *sent* w text))
  (values))
(declaim (ftype (function (t list) (values)) g-set-hierarchy))
(defun g-set-hierarchy (w pairs)
  "W's hierarchy position (PAIRS: a word and its alternative, from the
sentence word down) and depth."
  (if (td-word-p w)
      (setf (svref (td-word-lists w) 2) (coerce pairs 'simple-vector)
            (svref (td-word-fields w) 5) (floor (length pairs) 2))
      (let ((a (sb-alien:make-alien sb-sys:system-area-pointer (max 1 (length pairs)))))
        (unwind-protect
             (progn (loop for p in pairs for i from 0 do (setf (sb-alien:deref a i) p))
                    (%wg-hierarchy w (sb-alien:alien-sap a) (length pairs)))
          (sb-alien:free-alien a))))
  (values))

;;; The queue of words to split

(declaim (ftype (function (t) (values)) g-queue))
(defun g-queue (w)
  "gwordqueue_add()."
  (if *tg*
      (let ((cell (list w)))
        (if (tg-queue *tg*) (setf (cdr (tg-queue-tail *tg*)) cell) (setf (tg-queue *tg*) cell))
        (setf (tg-queue-tail *tg*) cell))
      (%wg-queue *sent* w))
  (values))
(declaim (ftype (function () t) g-queue-word))
(defun g-queue-word ()
  "wordgraph_getqueue_word(): the first word of the queue, or no word."
  (if *tg* (car (tg-queue *tg*)) (%tok-queue-word *sent*)))
(declaim (ftype (function () (values)) g-pop))
(defun g-pop ()
  "The queue without its first word."
  (if *tg* (pop (tg-queue *tg*)) (%wg-pop *sent*))
  (values))
(declaim (ftype (function () t) g-root))
(defun g-root ()
  "The sentence's root word (sent->wordgraph)."
  (if *tg* (aref (tg-words *tg*) 0) (%tok-first-word *sent*)))
(declaim (ftype (function () list) g-chain))
(defun g-chain ()
  "The words after the root, in the order made (C's allocation chain)."
  (if *tg*
      (loop for i from 1 below (fill-pointer (tg-words *tg*)) collect (aref (tg-words *tg*) i))
      (loop for w = (%wg-pointer (%tok-first-word *sent*) 2) then (%wg-pointer w 2)
            until (null-sap w) collect w)))

;;; The slots (the flattened word array)

(declaim (ftype (function () fixnum) g-length g-slot-new))
(defun g-length ()
  "The number of slots (sent->length)."
  (if *tg* (fill-pointer (tg-slots *tg*)) (%wg-length *sent*)))
(defun g-slot-new ()
  "word_new(): a new slot; its index."
  (if *tg*
      (vector-push-extend (make-td-slot :optional 0) (tg-slots *tg*))
      (%wg-word-new *sent*)))
(declaim (ftype (function (fixnum) td-slot) tg-slot))
(defun tg-slot (i) (aref (tg-slots *tg*) i))
(declaim (ftype (function (fixnum t) (values)) g-slot-unsplit g-slot-append))
(defun g-slot-unsplit (i w)
  (if *tg* (setf (td-slot-unsplit (tg-slot i)) (td-word-text w)) (%wg-word-unsplit *sent* i w))
  (values))
(defun g-slot-append (i w)
  "gwordlist_append() to slot I's words."
  (if *tg*
      (let* ((slot (tg-slot i)) (old (td-slot-words slot)))
        (setf (td-slot-words slot) (if old (concatenate 'simple-vector old (vector w)) (vector w))))
      (%wg-word-append *sent* i w))
  (values))
(declaim (ftype (function (fixnum) (values)) g-slot-optional))
(defun g-slot-optional (i)
  (if *tg* (setf (td-slot-optional (tg-slot i)) 1) (%wg-word-optional *sent* i))
  (values))
(declaim (ftype (function (fixnum fixnum) t) g-slot-word))
(defun g-slot-word (i j)
  "Slot I's word J, or no word."
  (if *tg*
      (let ((words (td-slot-words (tg-slot i)))) (and words (< j (length words)) (svref words j)))
      (%lx-gword *sent* i j)))
(declaim (ftype (function (fixnum t) (values)) g-slot-alternative))
(defun g-slot-alternative (i w)
  "altappend(): W's text to slot I's alternatives."
  (if *tg*
      (let* ((slot (tg-slot i)) (old (td-slot-alternatives slot)) (text (td-word-text w)))
        (setf (td-slot-alternatives slot) (if old (concatenate 'simple-vector old (vector text)) (vector text))))
      (%lx-alt *sent* i w))
  (values))
