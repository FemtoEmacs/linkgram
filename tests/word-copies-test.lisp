;;;; L-2.15g: C gets copies of a sentence's words (its Gwords, and its slots'
;;;; unsplit words, alternatives and words) only when a C reader asks for
;;;; them (lg_nt_word_views()).
;;;; sbcl --script tests/word-copies-test.lisp [SENTENCES]
;;;; An ordinary parse makes none; with *lisp-word-copies* on and off (the
;;;; copies made at once, as before), the splits' token dumps and pruned
;;;; expressions' dumps, the parse results (read from the records and
;;;; through C's linkage API) and C's readers of the linkages agree; C's
;;;; parse loop and matchers get the copies they need; a failure to make
;;;; them is a tokenizer error, and is made good later.
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
;; L-2.16e: this test checks the parse that a C sentence drives (the
;; components through C's entry points), not PARSE's sentence with no C
;; sentence (tests/lisp-sentence-test.lisp)
(setf *lisp-sentence-parse* nil)
(defsap %wct-split "sentence_split" sb-alien:int (s :sap) (o :sap))
(defsap %wct-tok-dump "lg_tok_dump" sb-sys:system-area-pointer (s :sap))
(defsap %wct-ep-dump "lg_ep_dump" sb-sys:system-area-pointer (s :sap))
(defsap %wct-free "lg_tok_dump_free" sb-alien:void (p :sap))
(defsap %wct-prepare "lg_exprune_prepare" sb-alien:int (s :sap) (o :sap))
(defsap %wct-field "lg_so_sentence_raw" (sb-alien:signed 64) (s :sap) (f sb-alien:int))
(defsap %wct-diagram "linkage_print_diagram" sb-sys:system-area-pointer (l :sap) (walls sb-alien:int) (width sb-alien:unsigned-long))
(defsap %wct-free-diagram "linkage_free_diagram" sb-alien:void (s :sap))
(defsap %wct-post-processed "sentence_num_linkages_post_processed" sb-alien:int (s :sap))

(defvar *wct-checks* 0)
(declaim (ftype (function (t t) (values)) wct-check))
(defun wct-check (ok message)
  (incf *wct-checks*)
  (unless ok (error "Word copies: ~S" message))
  (values))

(defvar *wct-copies* 0 "Sentences whose words were given to C.")
(let ((saved #'td-publish-words))
  (setf (symbol-function 'td-publish-words)
        (lambda (s state) (incf *wct-copies*) (funcall saved s state))))

(declaim (ftype (function (sb-sys:system-area-pointer) string) wct-string))
(defun wct-string (p)
  (unwind-protect (sb-alien::c-string-to-string p :latin-1 'character) (%wct-free p)))

(declaim (ftype (function (string boolean) list) wct-split))
(defun wct-split (text lazy)
  "Split TEXT; the result, the pending flag, the token dump, the pending
flag after it, the pruning's result and the pruned expressions' dump."
  (let ((*lisp-word-copies* lazy) (s (%sentence-create text *dictionary*)))
    (unwind-protect
         (let ((rc (%wct-split s *options*)))
           (if (zerop rc)
               (let* ((pending (%nt-words-pending s))
                      (tokens (wct-string (%wct-tok-dump s)))
                      (after (%nt-words-pending s)))
                 (list rc pending tokens after (%wct-prepare s *options*) (wct-string (%wct-ep-dump s))))
               (list rc)))
      (%sentence-delete s))))

(declaim (ftype (function (string) list) wct-result))
(defun wct-result (text)
  (let ((r (parse text :partial t :diagnostics t)))
    (list (result-linkages r) (result-null-count r) (coerce (result-words r) 'list) (coerce (result-spans r) 'list)
          (mapcar (lambda (l) (list (link-label l) (link-left l) (link-right l))) (result-links r))
          (result-tree r) (result-diagnostics r))))

(declaim (ftype (function (string boolean) list) wct-diagrams))
(defun wct-diagrams (text lazy)
  "The diagrams and words C gives of the first linkages of TEXT, and the
pending flag before C reads them."
  (let ((*lisp-word-copies* lazy) (s (%sentence-create text *dictionary*)))
    (unwind-protect
         (let* ((code (%sentence-parse s *options*))
                (pending (%nt-words-pending s))
                (n (if (plusp code) (min 3 (%wct-post-processed s)) 0)))
           (list code pending
                 (loop for k below n
                       collect (let ((l (%linkage-create k s *options*)))
                                 (unwind-protect
                                      (list (loop for w below (%num-words l) collect (%word l w))
                                            (list (%char-start l 1) (%char-end l 1))
                                            (let ((p (%wct-diagram l 1 120)))
                                              (prog1 (c-string p) (%wct-free-diagram p))))
                                   (%linkage-delete l))))))
      (%sentence-delete s))))

(open-dictionary)
(let* ((file (or (second sb-ext:*posix-argv*)
                 (namestring (merge-pathnames "tests/token-sentences.txt" *root*))))
       (corpus (with-open-file (in file :external-format :utf-8)
                 (loop for line = (read-line in nil nil) while line
                       unless (zerop (length line)) collect line)))
       (special '("\"T\" this is a flattening test" "The answer is \"don't\"." "John's dogs can't run..."
                  "A (very) small [test]." "The café serves coffee." "Glorp sings." "Kelvin can't read BRCA1-positive."
                  "The man who came and the woman who left saw the cats and dogs." "These tools helps me write."))
       (parsed (append special (subseq corpus 0 (min 1500 (length corpus))))))
  ;; 1. ordinary parses make no copies
  (let ((copies *wct-copies*))
    (dolist (text (subseq parsed 0 (min 600 (length parsed)))) (parse text :partial t))
    (wct-check (= copies *wct-copies*) (list :ordinary-copies (- *wct-copies* copies)))
    (format t "~D ordinary parses: no C copies of the words~%" (min 600 (length parsed))))
  (finish-output)
  ;; 2. results, from the records and through C's API
  (let ((time-lazy 0) (time-at-once 0))
    (dolist (text parsed)
      (let* ((start (get-internal-real-time))
             (lazy (wct-result text))
             (middle (get-internal-real-time))
             (at-once (let ((*lisp-word-copies* nil)) (wct-result text))))
        (incf time-lazy (- middle start))
        (incf time-at-once (- (get-internal-real-time) middle))
        (wct-check (equal lazy at-once) (list :result text))
        (wct-check (equal lazy (let ((*lisp-result* nil)) (wct-result text))) (list :c-api text))))
    (format t "~D results the same with the copies made at once and through C's API; ~,2F s against ~,2F s~%"
            (length parsed) (/ time-lazy internal-time-units-per-second) (/ time-at-once internal-time-units-per-second)))
  (finish-output)
  ;; 3. the splits: C's dumps make the copies, and give what they gave
  (let ((made 0))
    (dolist (text (append special corpus))
      (let ((lazy (wct-split text t)) (at-once (wct-split text nil)))
        (wct-check (= (first lazy) (first at-once)) (list :split text))
        (when (zerop (first lazy))
          (wct-check (and (= 1 (second lazy)) (= 0 (fourth lazy))) (list :lazy-flags text (second lazy) (fourth lazy)))
          (wct-check (and (= 0 (second at-once)) (= 0 (fourth at-once))) (list :at-once-flags text))
          (wct-check (equal (cddr lazy) (cddr at-once)) (list :dumps text))
          (incf made))))
    (format t "Dumps: ~D splits give their words to C on demand, the same as at once~%" made))
  (finish-output)
  ;; 4. C's readers of the linkages (their words, spans and diagrams)
  (let ((read 0))
    (dolist (text (subseq parsed 0 (min 200 (length parsed))))
      (let ((lazy (wct-diagrams text t)) (at-once (wct-diagrams text nil)))
        (when (plusp (first lazy)) (wct-check (= 1 (second lazy)) (list :parse-pending text)))
        (wct-check (equal (cons (first lazy) (cddr lazy)) (cons (first at-once) (cddr at-once))) (list :diagrams text))
        (incf read (length (third lazy)))))
    (format t "C's linkage readers: ~D linkages, the same as with the copies made at once~%" read))
  (finish-output)
  ;; 5. C's parse loop and matchers, on C's copies of the blocks
  (dolist (switch '(*lisp-parse-loop* *lisp-native-parse*))
    (dolist (text (subseq parsed 0 (min 100 (length parsed))))
      (wct-check (equal (progv (list switch) (list nil) (wct-result text)) (wct-result text)) (list switch text)))
    (format t "With ~(~A~) NIL the words' copies are made for C; the same results~%" switch)))
(finish-output)

;;; 6. a failure to make the copies
(let ((s (%sentence-create "The cat chased a mouse." *dictionary*))
      (original (fdefinition 'td-publish-words)))
  (unwind-protect
       (progn
         (wct-check (zerop (%wct-split s *options*)) "Split")
         (wct-check (= 1 (%nt-words-pending s)) "Pending after the split")
         (wct-check (zerop (%wct-field s 10)) "No tokenizer error after the split")
         (setf (fdefinition 'td-publish-words)
               (lambda (&rest args) (declare (ignore args)) (error "Injected word copy failure")))
         (wct-check (zerop (%nt-word-views-now s)) "A failed copy is reported")
         (wct-check (= 1 (%nt-words-pending s)) "A failed copy stays pending")
         (wct-check (= 1 (%wct-field s 10)) "A failed copy is a tokenizer error")
         (setf (fdefinition 'td-publish-words) original)
         (wct-check (= 1 (%nt-word-views-now s)) "The copy is made once the failure is gone")
         (wct-check (zerop (%nt-words-pending s)) "Nothing pending after the copy")
         (wct-check (plusp (length (wct-string (%wct-tok-dump s)))) "The dump reads the copies"))
    (setf (fdefinition 'td-publish-words) original)
    (%sentence-delete s)))
(wct-check (plusp (first (wct-result "The cat chased a mouse."))) "The next sentence parses")
(format t "Failures: a failed copy is reported, stays pending and is made later~%")
(format t "PASS word copies: ~D checks; ~D sentences gave C copies of their words~%" *wct-checks* *wct-copies*)
