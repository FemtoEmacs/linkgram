;;;; L-2.17a: the records of a dictionary, defined before the code that
;;;; makes them (src/dict.lisp, src/dictionary-records.lisp), sets up their
;;;; connectors (src/condesc.lisp) and reads them (src/dictionary-storage.lisp,
;;;; src/word-index.lisp).
(in-package #:linkgram)
(declaim (optimize (safety 1) (debug 1) (speed 2)))

(defparameter +null+ (sb-sys:int-sap 0))

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defstruct nd-expression type position tag id far cost first next descriptor)
(defstruct nd-entry word file expression index)
(defstruct nd-dictionary
  ;; the entries by the address of their C node (none while TREE-PENDING)
  (entry-table (make-hash-table :test 'eql))
  (expressions (make-hash-table :test 'eql)) (views (make-hash-table :test 'eq)) (index nil) (condescs nil)
  ;; L-2.17a, a dictionary made in Lisp: C has no tree of its words yet; its
  ;; ADDRESS; its connectors' descriptors in the order they were read and
  ;; its LENGTH-LIMIT definitions (src/condesc.lisp); what the C tree's
  ;; readers need besides
  (tree-pending nil) (address 0) (read-condescs nil) (limits nil) (macros #()) (idiom "")
  ;; L-2.17d: the patterns and the TD-AFFIX read in Lisp, until the import
  (patterns nil))
(defvar *native-dictionaries* (make-hash-table :test 'eql))
;;; A dictionary while its files are read (src/dictionary-records.lisp)

(defconstant +idiom-letters+ 15 "IDIOM_LINK_SZ - 1 in dict-common.h.")

(defstruct (dr-node (:include nd-entry) (:constructor make-dr-node (octets word file expression)))
  "A word being read: its entry (WORD, FILE, EXPRESSION), its bytes, and
its place in the tree of words."
  (octets (make-array 0 :element-type '(unsigned-byte 8)) :type octets)
  (left nil :type (or null dr-node))
  (right nil :type (or null dr-node)))

(defstruct (dr-builder (:constructor make-dr-builder (dict signed-char macros-p)))
  "A dictionary being read into records."
  (dict +null+ :type sb-sys:system-area-pointer)
  (signed-char t :type boolean)
  (macros-p t :type boolean)            ; not !test=no-macro-tag
  (root nil :type (or null dr-node))
  (count 0 :type fixnum)                ; dict->num_entries
  (condescs (make-hash-table :test 'equal) :type hash-table) ; by name
  (condesc-list '() :type list)         ; newest first
  (macros '() :type list)               ; the macro tags' names, newest first
  (macro-count 0 :type fixnum)
  (defines '() :type list)              ; (name . value), newest first
  (limits '() :type list)               ; (limit . expression), newest first
  (idiom (make-string +idiom-letters+ :initial-element #\A) :type simple-string)
  (duplicate-words 0 :type fixnum)      ; allow_duplicate_words: 0, 1 or -1
  (duplicate-idioms 0 :type fixnum)
  ;; L-2.17d: the affix file's classes (src/word-patterns.lisp), or NIL
  (classes nil :type (or null simple-vector)))

(declaim (type (or null dr-builder) *dr-builder*))
(defvar *dr-builder* nil "The dictionary being read into records, or NIL.")
;;; What the reader (src/dict.lisp) calls to make them

(declaim (ftype (function (sb-sys:system-area-pointer) (or null dr-builder)) dr-begin))
(declaim (ftype (function (dr-builder list nd-expression fixnum) (values)) ap-insert))
(declaim (ftype (function (dr-builder) (values)) dr-balance))
(declaim (ftype (function (dr-builder) (values)) dr-finish))
(declaim (ftype (function (dr-builder simple-string) nd-expression) dr-connector))
(declaim (ftype (function (nd-expression simple-string) boolean) dr-add-cost))
(declaim (ftype (function (list simple-string) list) dr-word))
(declaim (ftype (function (dr-builder simple-string) (values (or null nd-expression) fixnum)) dr-word-reference))
(declaim (ftype (function (nd-expression nd-expression) (values)) dr-symmetric-and))
(declaim (ftype (function (list simple-string) (values list boolean)) dr-word-file))
(declaim (ftype (function (nd-expression (or null nd-expression) fixnum) nd-expression) dr-join))
(declaim (ftype (function (dr-builder nd-expression simple-string) (values (or null nd-expression) fixnum)) dr-dialect))
(declaim (ftype (function () nd-expression) dr-zeroary))
(declaim (ftype (function (nd-expression) nd-expression) dr-optional))
(declaim (ftype (function (dr-builder list nd-expression fixnum) (values)) dr-insert))
(declaim (ftype (function (dr-builder simple-string simple-string) (values)) dr-note-define))
