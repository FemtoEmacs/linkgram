;;;; L-2.17d: the word patterns (4.0.regex) and the affix file (4.0.affix)
;;;; read and prepared in Lisp (src/word-patterns.lisp).
;;;; sbcl --script tests/word-patterns-test.lisp [SENTENCES]
;;;; Opens the English dictionary twice, the two files read by C and by
;;;; Lisp, and compares: the patterns and the 17 affix classes, one by one;
;;;; what the patterns say of each word of the sentences; the parses.
;;;; Checks that C has no copy of either file after parsing, that a C reader
;;;; gets the same copy as before, and that a failed copy is an error.  The
;;;; other forms of the files, and their errors: tests/dict-cases.txt.
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)

(defvar *wp-checks* 0)
(declaim (ftype (function (t t) (values)) wp-check))
(defun wp-check (ok message)
  (incf *wp-checks*)
  (unless ok (error "Word patterns: ~S" message))
  (values))

(defsap %wp-match "lg_tok_match_regex" utf8 (s :sap) (w utf8))

(defun wp-patterns (d)
  "C's chain of the patterns of the dictionary D."
  (let ((s (%sentence-create "x" d)))
    (unwind-protect
         (loop for r = (%tok-regex-root s) then (%md-regex-next r) until (null-sap r)
               collect (td-regex-form (td-regex-import r)))
      (%sentence-delete s))))
(defun wp-classes (d)
  "The affix classes of D as Lisp has them."
  (let ((a (td-dictionary-affix (td-state d))))
    (list (td-affix-pre a) (mapcar #'td-regex-form (td-affix-roots a))
          (map 'list (lambda (c) (list (coerce (td-class-strings c) 'list)
                                       (map 'list #'td-regex-form (td-class-regexes c))))
               (td-affix-classes a)))))
(defun wp-c-classes (d)
  "The affix classes of D as C has them."
  (let ((a (%md-affix d)))
    (list (%md-pre-suf a)
          (loop for r = (%md-regex-root a) then (%md-regex-next r) until (null-sap r)
                collect (td-regex-form (td-regex-import r)))
          (loop for c below 17
                collect (list (loop for i below (%md-af-count a c 0) collect (%md-af-string a c i))
                              (loop for i below (%md-af-count a c 1)
                                    collect (td-regex-form (td-regex-import (%md-af-regex a c i)))))))))
(defun wp-result (d facts text)
  (let ((*dictionary* d) (*sentence-facts* facts))
    (let ((r (parse text :partial t :diagnostics t)))
      (list (result-linkages r) (result-null-count r) (coerce (result-words r) 'list)
            (mapcar (lambda (l) (list (link-label l) (link-left l) (link-right l))) (result-links r))
            (result-tree r) (result-diagnostics r)))))

;;; The parts that need no dictionary

(defun wp-regex (name pattern negative)
  (let ((r (make-td-regex :name name :pattern pattern :neg negative :group -1)))
    (wp-check (ap-compile r) (list :compiles pattern))
    r))
;; a negated pattern that matches skips those of its own name only
(let ((chain (ap-chain (list (wp-regex "A" "^x" 1) (wp-regex "A" "y$" 0) (wp-regex "B" "y$" 0)))))
  (flet ((name (w) (let ((rn (rx-match chain w -1))) (and rn (rx-node-name rn)))))
    (wp-check (equal "B" (name "xy")) "The next name after a negated match")
    (wp-check (equal "A" (name "ay")) "No negated match")
    (wp-check (null (name "xa")) "No match")))
(let ((sorted (ap-split-order '("m" "/bb/.\\0" "é" "gram" "dd" "/aa/.\\0" "gramme"))))
  (wp-check (equal '("gramme" "gram" "dd" "é" "m" "/bb/.\\0" "/aa/.\\0") sorted) (list :split-order sorted)))
(loop for (text answer) in '(("/ab/.\\1" 1) ("/a/.\\0" -1) ("/ab/.\\0" 0) ("/a/" -1) ("/.v" -1) ("a/b/.\\1" -1) ("/ab/.\\x" -1) ("/" -1) ("" -1))
      do (wp-check (= answer (ap-group text)) (list :group text)))
(loop for (text answer) in '(("[à-ã]x" "[àáâã]x") ("[a-c]" "[a-c]") ("[à\\-ã]" "[à\\-ã]") ("[à-]" "[à-]"))
      do (wp-check (string= answer (dr-text (ap-expand (wi-octets text) "f" 1 "n"))) (list :expand text)))

;;; The English dictionary

(let (c c-facts)
  (let ((*lisp-word-patterns* nil)) (open-dictionary) (setf c *dictionary* c-facts *sentence-facts*))
  (wp-check (zerop *ap-dictionaries*) "C read the first dictionary's files")
  (setf *sentence-facts* nil)
  (open-dictionary)
  (let* ((n *dictionary*) (n-facts *sentence-facts*) (words (make-hash-table :test 'equal)) (named 0)
         (sentences (with-open-file (in (or (second sb-ext:*posix-argv*)
                                            (merge-pathnames "tests/token-sentences.txt" *root*))
                                        :external-format :utf-8)
                      (loop for line = (read-line in nil) while line unless (zerop (length line)) collect line))))
    (wp-check (= 1 *ap-dictionaries*) "Lisp read the second dictionary's files")
    ;; the facts of the sentences with no C sentence
    (dolist (reader '(sf-infix sf-pre-suf sf-display-infix sf-regex-morphology sf-tok-flags))
      (wp-check (eql (funcall reader c-facts) (funcall reader n-facts)) (list :fact reader)))
    (wp-check (equal (wp-classes c) (wp-classes n)) "The affix classes")
    (wp-check (> (length (wp-patterns c)) 50) "C has the first dictionary's patterns")
    (wp-check (equal (wp-patterns c) (mapcar #'td-regex-form (td-dictionary-patterns (td-state n)))) "The patterns")
    ;; each word of the sentences, as C's chain and Lisp's see it
    (dolist (text sentences)
      (let ((start 0))
        (loop for end = (position #\Space text :start start)
              do (setf (gethash (subseq text start end) words) t)
                 (if end (setf start (1+ end)) (return)))))
    (let ((chain (ap-chain (td-dictionary-patterns (td-state n)))) (s (%sentence-create "x" c)))
      (loop for w being the hash-keys of words
            do (let ((rn (rx-match chain (coerce w 'simple-string) -1)) (name (%wp-match s w)))
                 (when name (incf named))
                 (wp-check (equal name (and rn (rx-node-name rn))) (list :word w :c name))))
      (%sentence-delete s))
    (dolist (text (append (subseq sentences 0 (min 600 (length sentences)))
                          '("Zxqwerty paid 3,500 dollars to Smithson's friends at 10:30am." "((x,y:z)) 12ft \"7gram\"...")))
      (wp-check (equal (wp-result c c-facts text) (wp-result n n-facts text)) (list :parse text)))
    (setf *dictionary* n *sentence-facts* n-facts)
    (wp-check (null *lisp-sentence-errors*) (list :errors *lisp-sentence-errors*))
    ;; no copy in C until it reads one; then the same
    (wp-check (= 1 (%ap-pending n)) "C has no copy after the parses")
    (wp-check (equal (wp-c-classes c) (wp-c-classes n)) "C's copy of the classes")
    (wp-check (equal (wp-patterns c) (wp-patterns n)) "C's copy of the patterns")
    (wp-check (zerop (%ap-pending n)) "C's copy made")
    ;; a failed copy: an error, an empty copy, and a whole one the next time
    (let ((*token-data-errors* nil) (saved (symbol-function 'td-export-regex)) (state (td-state n)))
      (unwind-protect
           (progn
             (setf (symbol-function 'td-export-regex) (lambda (&rest args) args (error "Injected pattern failure")))
             (%ap-set-pending n)
             (wp-check (zerop (%ap-views-now n)) "The failed copy is an error")
             (wp-check (null (wp-patterns n)) "No patterns in C")
             (wp-check (= 1 (length *token-data-errors*)) "The error is kept")
             (wp-check (null (td-dictionary-published state)) "To be copied again"))
        (setf (symbol-function 'td-export-regex) saved)))
    (wp-check (= 1 (td-publish-metadata n)) "Published again")
    (wp-check (equal (wp-patterns c) (wp-patterns n)) "The whole copy again")
    (wp-check (equal (wp-c-classes c) (wp-c-classes n)) "The classes again")
    (format t "PASS word-patterns: ~D checks; ~D patterns, 17 affix classes, ~D words (~D named by a pattern) and the parses the same as C's~%"
            *wp-checks* (length (wp-patterns n)) (hash-table-count words) named)))
