;;;; L-2.15i: the tokenizer walks the chains of patterns in Lisp
;;;; (*lisp-pattern-chains*): the regex file's chain (match_regex()) and the
;;;; affix classes' (matchspan_regex()), with the scanners C had Lisp
;;;; compile, read from C once for each revision of the dictionary's data.
;;;; sbcl --script tests/pattern-chains-test.lisp [SENTENCES]
;;;; Compares, with the switch on and off: the name each word's pattern
;;;; gives (and C's string of it), the span each affix class's pattern
;;;; finds, the parse results of the sentences and of words chosen for their
;;;; patterns; that no pattern is matched through C when the switch is on;
;;;; and that a chain with a pattern Lisp does not have is left to C.
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
;; L-2.16e: this test checks the parse that a C sentence drives (the
;; components through C's entry points), not PARSE's sentence with no C
;; sentence (tests/lisp-sentence-test.lisp)
(setf *lisp-sentence-parse* nil)
;; L-2.17d: here the patterns are C's chains, read into Lisp; the patterns
;; Lisp reads itself are tests/word-patterns-test.lisp's
(setf *lisp-word-patterns* nil)

(defvar *pct-checks* 0)
(declaim (ftype (function (t t) (values)) pct-check))
(defun pct-check (ok message)
  (incf *pct-checks*)
  (unless ok (error "Pattern chains: ~S" message))
  (values))

(declaim (ftype (function (string) list) pct-result))
(defun pct-result (text)
  (let ((r (parse text :partial t :diagnostics t)))
    (list (result-linkages r) (result-null-count r) (coerce (result-words r) 'list) (coerce (result-spans r) 'list)
          (mapcar (lambda (l) (list (link-label l) (link-left l) (link-right l))) (result-links r))
          (result-tree r) (result-diagnostics r) (result-timed-out r))))

(defparameter *pct-words*
  '("3,500" "10:30" "10:30am" "12ft" "$3.50" "3.14159" "1990s" "'90s" "1st" "22nd" "-5" "+7" "50%"
    "http://example.com/a?b=c" "www.example.org" "someone@example.com" "Zxqwerty" "Smithson's"
    "O'Brien" "well-known" "self--made" "x-ray-" "un-American" "C++" "A.B.C." "U.S." ":-)" ";-("
    "\"quoted\"" "(parenthesized)" "[bracketed]" "{braced}" "end." "what?!" "co-op's" "naïve" "Ångström"
    "café-bar" "日本" "αβγ" "1/2" "3-4" "4x4" "#hashtag" "@handle" "e.g." "i.e." "--" "..." "…"
    "zxqwertyly" "zxqwertying" "zxqwerted" "zxqwertiest" "Zxqwerty-Smithson" "MCMXCIV" "x" "Q"
    "1,000,000.00" "10.5%" "3:15:42" "12:00pm" "2026-12-13" "#1" "No.5" "it's" "can't" "y'all"
    "you've" "rock'n'roll" "pre-1990" "mid-'80s" "100km" "5kg" "6'2\"" "$" "%" "&" "*" "a/b"
    ;; the affix file's MPUNC patterns: a comma or colon not between digits
    "red,blue" "a:b" "x,1" "1,y" "foo:bar,baz" "Ab,Cd:Ef" "été,hiver" "1,2:3" ",x" "x:"))

(declaim (ftype (function (string) list) pct-word-answers))
(defun pct-word-answers (word)
  "What the dictionary's chain and each affix class's chains say of WORD,
in a sentence of the word alone."
  (let* ((s (%sentence-create word *dictionary*))
         (*sent* s)
         (*rx-chains* (make-array (1+ +rx-root+) :initial-element nil)))
    (unwind-protect
         (multiple-value-bind (name p) (match-regex word)
           (list* (list name (and p (sb-sys:sap-int p)))
                  (loop for cn below 17
                        for nr = (%tok-afclass-nregexes s cn)
                        nconc (loop for rnum below nr
                                    collect (multiple-value-list (afclass-match cn rnum word))))))
      (%sentence-delete s))))

(open-dictionary)
;; the first parse gives C its view of the dictionary's affix data
(parse "x")
(let* ((file (or (second sb-ext:*posix-argv*)
                 (namestring (merge-pathnames "tests/token-sentences.txt" *root*))))
       (sentences (with-open-file (in file :external-format :utf-8)
                    (loop for line = (read-line in nil) for i below 300 while line
                          unless (zerop (length line)) collect line)))
       (texts (append sentences *pct-words*
                      (list (format nil "~{~A~^ ~}" *pct-words*)
                            "Zxqwerty paid 3,500 dollars to Smithson's friends at 10:30am.")))
       (named 0) (spans 0))
  ;; each word: the same pattern's name, the same C string, the same spans
  (dolist (w *pct-words*)
    (let ((off (let ((*lisp-pattern-chains* nil)) (pct-word-answers w)))
          (before *regex-matches*)
          (on (let ((*lisp-pattern-chains* t)) (pct-word-answers w))))
      (pct-check (equal off on) (list :word w :c off :lisp on))
      (pct-check (> *regex-matches* before) (list :matched-in-lisp w))
      (when (first (first on)) (incf named))
      (incf spans (count-if #'first (rest on)))))
  (pct-check (> named 20) (list :words-named named))
  (pct-check (> spans 8) (list :spans-found spans))
  ;; the parses: the same results; with the switch on, no call from C
  (let ((before *regex-matches*))
    (dolist (text texts)
      (let ((off (let ((*lisp-pattern-chains* nil)) (pct-result text)))
            (on (let ((*lisp-pattern-chains* t)) (pct-result text))))
        (pct-check (equal off on) (list :text text :c off :lisp on))))
    (pct-check (> *regex-matches* before) "Patterns matched"))
  (let ((s (%sentence-create "x" *dictionary*)))
    (unwind-protect
         (let ((*sent* s))
           ;; switched off, or no chains bound: C walks the chain
           (let ((*rx-chains* (make-array (1+ +rx-root+) :initial-element nil)) (*lisp-pattern-chains* nil))
             (pct-check (eq :c (rx-dictionary-chain)) "Switch off: C's chain"))
           (let ((*rx-chains* nil))
             (pct-check (eq :c (rx-dictionary-chain)) "No chains bound: C's chain"))
           ;; a pattern Lisp no longer has: the whole chain is C's
           (let ((*rx-chains* (make-array (1+ +rx-root+) :initial-element nil)))
             (let ((chain (rx-dictionary-chain)))
               (pct-check (and (simple-vector-p chain) (> (length chain) 10)) "The dictionary's chain in Lisp")
               (pct-check (some #'rx-node-negative chain) "The chain has negated patterns")
               (pct-check (every (lambda (rn) (string= (rx-node-name rn)
                                                       (c-string (sb-sys:int-sap (rx-node-address rn)))))
                                 chain)
                          "Each name is C's string")))
           (let* ((place (let ((*rx-chains* (make-array (1+ +rx-root+) :initial-element nil)))
                           (loop for cn below 17
                                 thereis (loop for rnum below (%tok-afclass-nregexes s cn)
                                               for chain = (rx-class-chain cn rnum)
                                               when (simple-vector-p chain)
                                                 return (list cn rnum (rx-node-scanner (svref chain 0)))))))
                  (n (position (third place) *patterns*)))
             (pct-check (and place n) "An affix class's chain in Lisp")
             (setf (aref *patterns* n) nil)
             (unwind-protect
                  (let ((*rx-chains* (make-array (1+ +rx-root+) :initial-element nil)))
                    (pct-check (eq :c (rx-class-chain (first place) (second place)))
                               "A chain with a released pattern is C's"))
               (setf (aref *patterns* n) (third place)))))
      (%sentence-delete s)))
  (format t "Pattern chains: ~D sentences and ~D words, ~D checks (~D words named, ~D spans): C and Lisp agree~%"
          (length sentences) (length *pct-words*) *pct-checks* named spans))
