;;;; L-2.14i: compare canonical entries/DAGs with C; prove native ownership.
;;;; Run: make && sbcl --script tests/dictionary-storage-test.lisp
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
;; L-2.16e: this test checks the parse that a C sentence drives (the
;; components through C's entry points), not PARSE's sentence with no C
;; sentence (tests/lisp-sentence-test.lisp)
(setf *lisp-sentence-parse* nil)
(defsap %nds-delete "dictionary_delete" sb-alien:void (d :sap))
(defsap %nds-options-delete "parse_options_delete" sb-alien:void (o :sap))
(defsap %nds-lookup "dictionary_lookup_list" sb-sys:system-area-pointer (d :sap) (word utf8))
(defsap %nds-strict "lg_nd_strict" sb-sys:system-area-pointer (d :sap) (word utf8))
(defsap %nds-wild "dictionary_lookup_wild" sb-sys:system-area-pointer (d :sap) (word utf8))
(defsap %nds-free "free_lookup_list" sb-alien:void (d :sap) (n :sap))
(defsap %nds-records "lg_nd_view_records" sb-alien:unsigned-long-long (d :sap))
(defvar *nds-checks* 0)
(defun nds-check (ok message) (incf *nds-checks*) (unless ok (error "Dictionary storage: ~A" message)))
(defun nds-files-equal (a b)
  (with-open-file (x a :element-type '(unsigned-byte 8))
    (with-open-file (y b :element-type '(unsigned-byte 8))
      (and (= (file-length x) (file-length y))
           (let ((bx (make-array 65536 :element-type '(unsigned-byte 8)))
                 (by (make-array 65536 :element-type '(unsigned-byte 8))))
             (loop for nx = (read-sequence bx x) for ny = (read-sequence by y)
                   always (and (= nx ny) (equalp bx by)) while (plusp nx)))))))
(defun nds-signature (d o text)
  (let ((*dictionary* d) (*options* o))
    (let ((r (parse text :partial t :diagnostics t)))
      (nds-check (not (result-timed-out r)) (list :timeout text))
      (list (result-linkages r) (result-null-count r) (coerce (result-words r) 'list)
            (mapcar (lambda (l) (list (link-label l) (link-left l) (link-right l))) (result-links r))
            (result-tree r) (result-diagnostics r)))))
(defun nds-with-lookup (d word function &optional (lookup #'%nds-lookup))
  (let ((list (funcall lookup d word)))
    (unwind-protect (funcall function list) (%nds-free d list))))
(defun nds-lookup-signature (d word lookup)
  (nds-with-lookup d word
    (lambda (list) (loop for n = list then (%nd-right n) until (null-sap n)
                        collect (list (%nd-word n) (%nd-file n) (%nd-field (%nd-expression n) 0)
                                      (%nd-cost (%nd-expression n))))) lookup))
(defun nds-native-parse-mutation (d o)
  (let* ((*dictionary* d) (*options* o) (state (nd-state d))
         (entry (find "LEFT-WALL" (loop for e being the hash-values of (nd-dictionary-entries state) collect e)
                      :key #'nd-entry-word :test #'string=))
         (old (nd-entry-expression entry))
         (baseline (result-linkages (parse "The cat sleeps."))))
    (nds-check (plusp baseline) "Parse mutation fixture initially accepted")
    (unwind-protect
        (progn
          (setf (nd-entry-expression entry)
                (make-nd-expression :type 2 :position 0 :tag 0 :id 0 :far 0 :cost 0.0f0))
          (sb-ext:gc :full t)
          (nds-check (zerop (result-linkages (parse "The cat sleeps.")))
                     "Replacing a native expression changes the actual parse"))
      (setf (nd-entry-expression entry) old))
    (nds-check (= baseline (result-linkages (parse "The cat sleeps."))) "Restoring native expression restores parse")
    (nds-with-lookup d "cat" (lambda (list) (nds-check (not (null-sap list)) "Cache reuse fixture found")))
    (let ((records (%nds-records d)))
      (dotimes (i 100) (nds-with-lookup d "cat" (lambda (list) (declare (ignore list)))))
      (nds-check (= records (%nds-records d)) "Repeated lookups reuse C expression views"))))
(defparameter *nds-prefix*
  (namestring
   (merge-pathnames (format nil "linkgram-dictionary-~D-~D" (get-universal-time) (get-internal-real-time))
                    (pathname (format nil "~A/" (or (sb-ext:posix-getenv "TEMP")
                                                    (sb-ext:posix-getenv "TMPDIR") "/tmp"))))))
(defun nds-ownership ()
  ;; This function returns only weak pointers: the registry is the owner.
  (let ((*lisp-storage* t))
    (open-dictionary)
    (let ((d *dictionary*) (o *options*) (weak nil))
      (unwind-protect
          (let* ((state (nd-state d)) (root (%nd-root d))
                 (entry (gethash (sb-sys:sap-int root) (nd-dictionary-entries state))))
            (nds-check (zerop (%nds-records d)) "Original C expression pool destroyed; no views before first lookup")
            (nds-check (null-sap (%nd-expression root)) "Matching index retains no original expression")
            (push (sb-ext:make-weak-pointer state) weak)
            (push (sb-ext:make-weak-pointer entry) weak)
            (push (sb-ext:make-weak-pointer (nd-entry-expression entry)) weak)
            (push (sb-ext:make-weak-pointer (nd-entry-word entry)) weak)
            (sb-ext:gc :full t)
            (nds-check (plusp (result-linkages (parse "The cat sleeps."))) "Native dictionary survives moving GC")
            ;; L-2.15c: the sentence's copies are made from the Lisp records
            (nds-check (zerop (%nds-records d)) "Parsing makes no C views of the dictionary's expressions")
            weak)
        (%nds-delete d) (%nds-options-delete o)
        (setf *dictionary* nil *options* nil)))))
(let ((weak (nds-ownership)))
  (collect-retired-objects)
  (nds-check (every (lambda (p) (null (sb-ext:weak-pointer-value p))) weak) "Dictionary entries, text and DAGs collected on close")
  (nds-check (zerop (hash-table-count *native-dictionaries*)) "Dictionary registry empty"))
;; Both dictionary readers, independently selecting native/C storage.
(dolist (reader '(nil t))
  (let ((c +null+) (n +null+) (co +null+) (no +null+)
        (a (concatenate 'string *nds-prefix* "-c.dump")) (b (concatenate 'string *nds-prefix* "-lisp.dump")))
    (unwind-protect
        (progn
          (let ((*lisp-storage* nil) (*lisp-dictionary* reader))
            (open-dictionary) (setf c *dictionary* co *options*))
          (let ((*lisp-storage* t) (*lisp-dictionary* reader))
            (open-dictionary) (setf n *dictionary* no *options*))
          (nds-check (and (zerop (%nd-native c)) (= 1 (%nd-native n))) "Storage selection independent of dictionary reader")
          (nds-check (zerop (%nds-records n)) "No C expression views at open")
          (nds-check (= 1 (%dict-dump c a)) "C canonical dump written")
          (nds-check (= 1 (%dict-dump n b)) "Native canonical dump written")
          (nds-check (nds-files-equal a b) "Every entry, macro sharing, cost, tag, idiom, word file and affix matches C")
          (dolist (lookup (list #'%nds-lookup #'%nds-strict #'%nds-wild))
            (dolist (word '("cat" "cat.n" "don't" "UNKNOWN-WORD" "<noun-main>" "café" "not-a-dictionary-entry" "cat.*"))
              (nds-check (equal (nds-lookup-signature c word lookup) (nds-lookup-signature n word lookup))
                         (list :lookup word))))
          (dolist (text '("The cat sleeps." "John didn't see (a mouse)." "The café serves coffee."
                          "The man who came and the woman who left saw the cats and dogs."
                          "These tools helps me write." "Glorp sings."))
            (nds-check (equal (nds-signature c co text) (nds-signature n no text)) (list :parse text)))
          (nds-native-parse-mutation n no)
          ;; Poison a retained C view. A subsequent lookup must rebuild it
          ;; from the Lisp expression, including a change made in Lisp.
          (let* ((state (nd-state n))
                 (entry (nds-with-lookup n "cat"
                          (lambda (list)
                            (unless (null-sap list)
                              (gethash (sb-sys:sap-int (%nd-left list)) (nd-dictionary-entries state))))))
                 (word (nd-entry-word entry)))
            (nds-check entry "Mutation fixture has an exact entry")
            (let* ((expr (nd-entry-expression entry)) (old (nd-expression-cost expr)))
              (unwind-protect
                  (progn
                    (setf (nd-expression-cost expr) (+ old 0.25f0))
                    (nds-with-lookup n word
                      (lambda (list)
                        (nds-check (= (+ old 0.25f0) (%nd-cost (%nd-expression list))) "Native expression mutation reaches C lookup")
                        (%nd-fill (%nd-expression list) (nd-expression-type expr) 0 0 0 0 -99.0f0 +null+ +null+)) #'%nds-strict)
                    (sb-ext:gc :full t)
                    (nds-with-lookup n word (lambda (list)
                      (nds-check (= (+ old 0.25f0) (%nd-cost (%nd-expression list))) "Stale C expression is not authoritative")) #'%nds-strict))
                (setf (nd-expression-cost expr) old)))
            ;; Fault injection must fail, never consult the old C expression.
            ;; L-2.14x: C's lookups read through ND-READ-ENTRY-OF; L-2.15c:
            ;; the parser's lookups copy the records (WI-COPY-EXPRESSION; L-2.15d:
            ;; SE-COPY, into the sentence's own records).
            (let ((saved (symbol-function 'nd-read-entry-of)) (saved-copy (symbol-function 'wi-copy-expression))
                  (saved-se (symbol-function 'se-copy))
                  (*dictionary-storage-errors* nil))
              (unwind-protect
                  (progn
                    (setf (symbol-function 'nd-read-entry-of) (lambda (&rest args) (declare (ignore args)) (error "Injected read failure"))
                          (symbol-function 'wi-copy-expression) (lambda (&rest args) (declare (ignore args)) (error "Injected copy failure"))
                          (symbol-function 'se-copy) (lambda (&rest args) (declare (ignore args)) (error "Injected copy failure")))
                    (nds-with-lookup n word (lambda (list) (nds-check (null-sap list) "Failed native read has no C fallback")))
                    (nds-check *dictionary-storage-errors* "Native read failure recorded")
                    (let* ((*dictionary* n) (*options* no)
                           (r (parse "The cat sleeps." :diagnostics t)))
                      (nds-check (minusp (parse-integer (second (assoc "parser-code" (result-diagnostics r) :test #'string=))))
                                 "Native dictionary failures abort parsing")))
                (setf (symbol-function 'nd-read-entry-of) saved (symbol-function 'wi-copy-expression) saved-copy
                      (symbol-function 'se-copy) saved-se))))
          (nds-check (= 1 (%dict-dump n b)) "Native dump after restoration")
          (nds-check (nds-files-equal a b) "Views rebuilt exactly after mutation and fault tests"))
      (unless (null-sap c) (%nds-delete c) (%nds-options-delete co))
      (unless (null-sap n) (%nds-delete n) (%nds-options-delete no))
      (setf *dictionary* nil *options* nil)
      (dolist (file (list a b)) (when (probe-file file) (delete-file file))))))
;; An import failure releases its partially installed owner and fails open.
;; L-2.17a: the import is for the nodes C makes (a reading that fails in
;; Lisp: tests/dictionary-records-test.lisp).
(let ((saved (symbol-function 'nd-import-dictionary)) (*dictionary-storage-errors* nil)
      (*lisp-dictionary-records* nil))
  (unwind-protect
      (progn
        (install-dictionary-storage)
        (setf (symbol-function 'nd-import-dictionary)
              (lambda (d) (funcall saved d) (error "Injected import failure")))
        (nds-check (null-sap (%dictionary-create "en")) "Failed adoption rejects dictionary")
        (nds-check *dictionary-storage-errors* "Import error recorded")
        (nds-check (zerop (hash-table-count *native-dictionaries*)) "Failed adoption releases Lisp registry"))
    (setf (symbol-function 'nd-import-dictionary) saved)))
(nds-check (null *dictionary-storage-errors*) "No unexpected native storage errors")
(format t "PASS dictionary-storage: ~D checks; C/native dumps, parses, GC, mutation and failures~%" *nds-checks*)
