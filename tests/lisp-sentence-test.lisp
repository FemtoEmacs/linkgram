;;;; L-2.16a to L-2.16d: a sentence parsed with no C sentence
;;;; (src/lisp-sentence.lisp).
;;;; sbcl --script tests/lisp-sentence-test.lisp [SENTENCES]
;;;; For the corpus sentences (tests/token-sentences.txt, the first 2,000 by
;;;; default) and some made for it: the code and the records (words, slots,
;;;; X nodes and expressions) of the split with no C sentence are those of
;;;; C's split; each step of the parse loop (the pruning, the counts, the
;;;; linkages, their post-processing and their order) is that of C's loop,
;;;; with no null words, then with up to 1,000; and, linkgram loaded with
;;;; every call into C counted, the sentence with no C sentence calls C
;;;; only for the locale's class of a character not met before: not at all
;;;; the second time.
(defvar cl-user::*linkgram-count-c-calls* t)
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)

(defvar *lst-checks* 0)
(declaim (ftype (function (t t) (values)) lst-check))
(defun lst-check (ok message)
  (incf *lst-checks*)
  (unless ok (error "Lisp sentence: ~S" message))
  (values))

;; The steps of the C sentence's parse loop for a text (a parse with no
;; null words, then, if it has no linkage, with up to 1,000), as the loop's
;; hook tells them (src/token-records.lisp, *parse-loop-hook*), each as a
;; list: (:BEGIN min max), (:NCU counts), (:PRUNED level expected),
;; (:PACKED null-count block-form), (:COUNTED null-count linkages),
;; (:LINKAGES made forms), (:VALID null-count valid-linkages), (:SORTED
;; valid forms).
(declaim (ftype (function () (values list function)) lst-recorder))
(defun lst-recorder ()
  "A list to record the steps in, and the hook that records them."
  (let ((steps (list nil)))
    (values steps
            (lambda (s kind a b)
              (declare (ignore s))
              (push (list kind (if (eq kind :ncu) (map 'list (lambda (v) (coerce v 'list)) a) a)
                          (if (eq kind :packed) (ls-block-form (kd-block-heads b)) b))
                    (cdr steps))))))

(declaim (ftype (function (string) list) lst-c-steps))
(defun lst-c-steps (text)
  (multiple-value-bind (steps hook) (lst-recorder)
    (let ((*parse-loop-hook* hook)) (parse text :partial t))
    (reverse (cdr steps))))

(declaim (ftype (function (list) list) lst-runs))
(defun lst-runs (steps)
  "STEPS cut into the parse loop's runs, each from its :BEGIN."
  (let ((runs '()))
    (dolist (step steps (mapcar #'reverse (nreverse runs)))
      (if (eq (first step) :begin) (push (list step) runs) (push step (first runs))))))

(declaim (ftype (function (string list) (values fixnum list fixnum)) lst-split))
(defun lst-split (text steps)
  "Split TEXT with no C sentence, then parse it with the null counts of
each run of C's parse loop in STEPS, recording its own steps: the split's
code, its records, and the number of steps compared with C's."
  (let* ((ls (make-ls text)) (taken 0))
    (multiple-value-bind (code state) (ls-split ls)
      (multiple-value-prog1
          (values code (and state (ls-records-form state))
                  (progn
                    (when state
                      (dolist (run (lst-runs steps))
                        (destructuring-bind (kind min max) (first run)
                          (declare (ignore kind))
                          (lst-check (zerop (ls-prepare-parse ls)) (list :prepare text))
                          (multiple-value-bind (mine hook) (lst-recorder)
                            (let ((*parse-loop-hook* hook))
                              (ls-classic-parse ls min max))
                            (let ((mine (reverse (cdr mine))))
                              (lst-check (= (length mine) (length run)) (list :steps text (length run) (length mine)))
                              (loop for a in run for b in mine
                                    do (lst-check (equalp a b) (list :step text (first a) (second a)))
                                       (incf taken)))))))
                    taken))
        (ls-release (sb-sys:int-sap (ls-handle ls)))))))

(open-dictionary)
(make-ls "x")
(let* ((file (or (second sb-ext:*posix-argv*)
                 (namestring (merge-pathnames "tests/token-sentences.txt" *root*))))
       (sentences (with-open-file (in file :external-format :utf-8)
                    (loop for line = (read-line in nil) for i below 2000 while line
                          unless (zerop (length line)) collect line)))
       (made '("" "   " "Zxqwerty paid 3,500 dollars to Smithson's friends at 10:30am."
               "\"Well,\" she said -- \"it's (sort of) done.\"" "Ångström's café-bar: naïve, 日本 αβγ!"
               "He said:\"no\"; I said:\"yes\"." "x" "...!?" "The U.S.A. won 12ft-4in."))
       (texts (append sentences made))
       (codes (make-hash-table :test 'eql))
       (all-steps (make-hash-table :test 'equal))
       (taken 0) (packed 0) (counted 0) (made 0)
       (first-calls 0))
  ;; the same codes and records as C's split, and the same steps as C's
  ;; parse loop, counting the calls into C
  (dolist (text texts) (setf (gethash text all-steps) (lst-c-steps text)))
  (let ((*c-calls* (make-hash-table :test 'equal)))
    (dolist (text texts)
      (multiple-value-bind (c-code c-form) (let ((*c-calls* nil)) (c-split-form text))
        (multiple-value-bind (code form steps) (lst-split text (gethash text all-steps))
          (incf (gethash code codes 0))
          (incf taken steps)
          (incf packed (count :packed (gethash text all-steps) :key #'first))
          (incf counted (count :counted (gethash text all-steps) :key #'first))
          (incf made (loop for step in (gethash text all-steps) when (eq (first step) :linkages) sum (second step)))
          (lst-check (= code c-code) (list :code text c-code code))
          (lst-check (equal form c-form) (list :records text)))))
    (maphash (lambda (k v)
               (lst-check (member (car k) '("lg_tok_is_space" "lg_tok_is_upper" "lg_tok_to_lower" "lg_wg_alpha")
                                  :test #'string=)
                          (list :c-call k v))
               (incf first-calls v))
             *c-calls*))
  ;; the second time: no call into C at all
  (let ((*c-calls* (make-hash-table :test 'equal)))
    (dolist (text texts) (lst-split text (gethash text all-steps)))
    (let ((calls '())) (maphash (lambda (k v) (push (cons k v) calls)) *c-calls*)
      (lst-check (null calls) (list :c-calls-again calls))))
  ;; L-2.16e: PARSE with no C sentence gives the results C's sentence gives
  (flet ((form (r) (list (result-linkages r) (result-null-count r) (result-words r) (result-spans r)
                         (mapcar (lambda (l) (list (link-label l) (link-left l) (link-right l))) (result-links r))
                         (result-tree r) (result-diagnostics r) (result-timed-out r))))
    (let ((*c-calls* nil))
      (dolist (text texts)
        (let ((c (let ((*lisp-sentence-parse* nil)) (form (parse text :partial t :diagnostics t))))
              (l (let ((*lisp-sentence-parse* t)) (form (parse text :partial t :diagnostics t)))))
          (lst-check (equalp c l) (list :result text c l)))))
    (lst-check (null *lisp-sentence-errors*) (list :lisp-sentence-errors *lisp-sentence-errors*))
    ;; and calls C not at all
    (let ((*c-calls* (make-hash-table :test 'equal)))
      (dolist (text texts) (parse text :partial t :diagnostics t))
      (let ((calls '())) (maphash (lambda (k v) (push (cons k v) calls)) *c-calls*)
        (lst-check (null calls) (list :c-calls-in-parse calls)))))
  (format t "Lisp sentence: ~D splits the same as C's (codes ~{~A~^, ~}); ~D steps of the parse loop (pruning, connector counts, ~D blocks packed for parsing, ~D counts, ~D linkages made, post-processed and sorted, with up to 1,000 null words) the same as C's; ~D results of PARSE the same as C's, with no call into C; ~D checks; calls into C: ~D the first time (a character met for the first time), none the second~%"
          (length texts)
          (let ((l '())) (maphash (lambda (k v) (push (format nil "~D: ~D" k v) l)) codes) (sort l #'string<))
          taken packed counted made (length texts) *lst-checks* first-calls))
