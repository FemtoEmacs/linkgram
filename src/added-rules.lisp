;;;; added-rules.lisp -- the rules that the user adds (Chezweb's C-x a).
;;;;
;;;; L-2.17j (29 December 2026).  The user puts the cursor on a rejected
;;;; sentence and presses C-x a (add link); this file makes the list of
;;;; rules that would make the sentence acceptable, and the user chooses
;;;; one.  Nothing is ever added without that choice.
;;;;
;;;; The rules are in added-rules.lisp in linkgram's own folder, read when
;;;; the program starts: adding one needs no make.  Three kinds:
;;;;
;;;;   (like "verb without an object, before to"
;;;;         (("reduce" "fall") ("reduces" "falls") ...) :before "to")
;;;;       a word, or a phrase, may stand where another word may: a
;;;;       rejected sentence is parsed again with "falls" in the place of
;;;;       "reduces", and its analysis is written with "reduces"
;;;;   (pattern ("The" (noun "drug") "reduces" ...))
;;;;       a sentence whose words in parentheses may change, each for
;;;;       another word of the same kind
;;;;   (sentence "...")
;;;;       that sentence only
;;;;
;;;; Only build/linkgram-rasp uses them, and only for a sentence that Link
;;;; Grammar rejects: PARSE, its tests and its comparisons with C do not
;;;; know them.

(in-package #:linkgram)

(declaim (optimize (safety 1) (debug 1) (speed 1)))

(defparameter *rules* '()
  "The added rules, in the order they were added.")

(defparameter *suggest-seconds* 12
  "How long the search for rules may take.")

(defparameter *suggest-most* 6
  "How many rules of the first kind are offered.")

;;; ------------------------------------------------------------------
;;; The file
;;; ------------------------------------------------------------------

(declaim (ftype (function () pathname) rules-path))
(defun rules-path ()
  "LINKGRAM_RULES, or added-rules.lisp in linkgram's folder."
  (let ((named (sb-ext:posix-getenv "LINKGRAM_RULES")))
    (if (and named (plusp (length named)))
        (sb-ext:parse-native-namestring named)
        (merge-pathnames "added-rules.lisp" *root*))))

(declaim (ftype (function (t) boolean) rule-p))
(defun rule-p (x)
  "Is X a rule, all of it?  The file may have been edited by hand."
  (flet ((text-p (s) (and (stringp s) (plusp (length s)))))
    (and (consp x) (ignore-errors (list-length x)) (symbolp (first x))
         (let ((kind (symbol-name (first x))))
           (cond ((string-equal kind "like")
                  (and (>= (length x) 3) (text-p (second x)) (consp (third x))
                       (every (lambda (pair) (and (consp pair) (ignore-errors (= 2 (list-length pair)))
                                                  (text-p (first pair)) (text-p (second pair))))
                              (third x))
                       (or (null (cdddr x))
                           (and (= 5 (length x)) (eq (fourth x) :before) (text-p (fifth x))))))
                 ((string-equal kind "sentence") (and (= 2 (length x)) (text-p (second x))))
                 ((string-equal kind "pattern")
                  (and (= 2 (length x)) (consp (second x)) (ignore-errors (list-length (second x)))
                       (every (lambda (w) (or (text-p w)
                                              (and (consp w) (ignore-errors (= 2 (list-length w)))
                                                   (symbolp (first w)) (text-p (second w)))))
                              (second x))))
                 (t nil))))))

(declaim (ftype (function (t string) boolean) kind-p))
(defun kind-p (rule kind) (string-equal (symbol-name (first rule)) kind))

(declaim (ftype (function (stream) list) read-rules))
(defun read-rules (in)
  "The rules on IN, read as data only: no reader evaluation."
  (let ((*read-eval* nil) (*package* (find-package '#:linkgram)))
    (loop for x = (read in nil in) until (eq x in)
          do (unless (rule-p x) (error "not a rule in ~A: ~S" (sb-ext:native-namestring (rules-path)) x))
          collect x)))

(declaim (ftype (function () t) load-rules))
(defun load-rules ()
  "Read the user's file, if there is one.  A file with a fault stops
nothing: the reason goes to standard error, and no rule of it is used."
  (setf *rules*
        (handler-case
            (with-open-file (in (rules-path) :external-format :utf-8 :if-does-not-exist nil)
              (and in (read-rules in)))
          (error (e) (format *error-output* "linkgram: the added rules are not used: ~A~%" e) '()))))

(declaim (ftype (function (t) string) rule-text))
(defun rule-text (rule)
  "RULE as it is written in the file, on one line."
  (let ((*package* (find-package '#:linkgram)) (*print-case* :downcase) (*print-pretty* nil)
        (*print-readably* nil) (*print-length* nil) (*print-level* nil))
    (prin1-to-string rule)))

(declaim (ftype (function (list) t) save-rules))
(defun save-rules (rules)
  "Write RULES beside the file and put it in the file's place, so that a
full disk leaves the old rules."
  (let* ((path (rules-path)) (name (sb-ext:native-namestring path))
         (new (sb-ext:parse-native-namestring (concatenate 'string name ".new"))))
    (with-open-file (out new :direction :output :if-exists :supersede :external-format :utf-8)
      (format out ";;; The rules added with C-x a in Chezweb, one a line.  Link Grammar reads~%")
      (format out ";;; them when it starts: no make is needed.  To take one away, press C-x a~%")
      (format out ";;; on a sentence it accepts, or delete its line.~%")
      (dolist (r rules) (write-line (rule-text r) out)))
    ;; Windows may refuse to rename over a file that is there
    #+win32 (when (probe-file path) (delete-file path))
    (rename-file new path)
    (setf *rules* rules)))

;;; ------------------------------------------------------------------
;;; Words
;;; ------------------------------------------------------------------

(declaim (ftype (function (character) boolean) word-char-p))
(defun word-char-p (c)
  (or (alphanumericp c) (and (member c '(#\' #\- #\_ #\RIGHT_SINGLE_QUOTATION_MARK)) t)))

(declaim (ftype (function (string) list) text-pieces))
(defun text-pieces (text)
  "The words and the marks of TEXT: ((start . end) ...).  A word is a run
of letters, digits, hyphens and apostrophes; anything else but a space is
a piece by itself.  2,500 and 3.5 are one word."
  (let ((n (length text)) (i 0) (out '()))
    (loop
      (loop while (and (< i n) (char= (char text i) #\Space)) do (incf i))
      (when (>= i n) (return (nreverse out)))
      (let ((s i))
        (incf i)
        (when (word-char-p (char text s))
          (loop while (and (< i n)
                           (or (word-char-p (char text i))
                               (and (member (char text i) '(#\. #\,)) (< (1+ i) n)
                                    (digit-char-p (char text (1- i))) (digit-char-p (char text (1+ i))))))
                do (incf i)))
        (push (cons s i) out)))))

(declaim (ftype (function (string) list) word-tags))
(defun word-tags (word)
  "The subscripts of WORD's entries in the dictionary: (\"n\" \"v\" ...);
\"\" for an entry without one."
  (let* ((state (gethash (sb-sys:sap-int *dictionary*) *native-dictionaries*))
         (index (and state (the word-index (wi-of *dictionary* state)))))
    (when index
      (remove-duplicates
       (loop for n in (wi-lookup index (wi-octets word) 0)
             for name = (sb-ext:octets-to-string (the octets (svref (word-index-words index) n)) :external-format :utf-8)
             collect (multiple-value-bind (stem tag) (split-subscript (coerce (substitute #\. (code-char 3) name) 'simple-string))
                       (declare (ignore stem))
                       (if (string= tag "x") "" tag)))
       :test #'string=))))

(declaim (ftype (function (list string) boolean) tagged-p))
(defun tagged-p (tags letter)
  "Has one of TAGS the part of speech LETTER (n, v, a, e ...)?"
  (and (some (lambda (x) (and (plusp (length x)) (char= (char x 0) (char letter 0)))) tags) t))

(declaim (ftype (function (string) boolean) plural-form-p number-word-p capital-p))
(defun plural-form-p (word)
  (let ((n (length word)))
    (or (and (> n 2) (char-equal (char word (1- n)) #\s) (not (char-equal (char word (- n 2)) #\s))
             (not (member word '("this" "his" "its" "analysis" "basis" "hypothesis" "thesis" "synthesis" "crisis" "diagnosis")
                          :test #'string-equal)))
        (and (member word '("people" "men" "women" "children" "mice" "data" "criteria" "phenomena" "analyses" "hypotheses")
                     :test #'string-equal)
             t))))
(defun number-word-p (word)
  (and (plusp (length word)) (digit-char-p (char word 0))
       (every (lambda (c) (or (digit-char-p c) (member c '(#\. #\,)))) word)))
(defun capital-p (word) (and (plusp (length word)) (upper-case-p (char word 0))))

;;; ------------------------------------------------------------------
;;; Applying the rules
;;; ------------------------------------------------------------------

(defstruct (change (:constructor make-change (start end new rule)))
  "The text from START to END read as NEW, by RULE."
  (start 0 :type fixnum :read-only t)
  (end 0 :type fixnum :read-only t)
  (new "" :type string :read-only t)
  (rule nil :type t :read-only t))

(declaim (ftype (function (string string) string) like-case))
(defun like-case (new old)
  "NEW with a capital when OLD, the text it stands for, has one."
  (if (and (capital-p old) (not (capital-p new)))
      (let ((s (copy-seq new))) (setf (char s 0) (char-upcase (char s 0))) s)
      new))

(declaim (ftype (function (string list t) list) rule-changes))
(defun rule-changes (text pieces rule)
  "Where the LIKE rule RULE may change TEXT: a list of CHANGEs."
  (destructuring-bind (label pairs &key before) (rest rule)
    (declare (ignore label))
    (loop for tail on pieces append
      (loop for (old new) in pairs
            for olds = (text-pieces old)
            for k = (length olds)
            when (and (<= k (length tail))
                      (loop for (s . e) in olds for (a . b) in tail
                            always (string-equal old text :start1 s :end1 e :start2 a :end2 b))
                      (or (null before)
                          (let ((next (nth k tail)))
                            (and next (string-equal before (subseq text (car next) (cdr next)))))))
              collect (let ((a (car (first tail))) (b (cdr (nth (1- k) tail))))
                        (make-change a b (like-case new (subseq text a b)) rule))))))

(declaim (ftype (function (string list) string) changed-text))
(defun changed-text (text changes)
  "TEXT with CHANGES made; they are in order and do not overlap."
  (with-output-to-string (out)
    (let ((at 0))
      (dolist (c changes)
        (write-string text out :start at :end (change-start c))
        (write-string (change-new c) out)
        (setf at (change-end c)))
      (write-string text out :start at))))

(declaim (ftype (function (result string list) result) result-as-written))
(defun result-as-written (r text changes)
  "R, the analysis of the changed text, as one of TEXT: its places are
TEXT's, so that its leaves are the words the user wrote."
  (flet ((back (span)
           (let ((shift 0))
             (declare (fixnum shift))
             (dolist (c changes (cons (- (car span) shift) (- (cdr span) shift)))
               (let* ((s (+ (change-start c) shift)) (e (+ s (length (change-new c)))))
                 (cond ((< (car span) s) (return (cons (- (car span) shift) (- (cdr span) shift))))
                       ((< (car span) e) (return (cons (change-start c) (change-end c))))
                       (t (incf shift (- (length (change-new c)) (- (change-end c) (change-start c)))))))))))
    (let ((new (make-result (coerce text 'simple-string) (result-linkages r) (result-timed-out r) (result-words r)
                            (map 'simple-vector (lambda (span) (and span (back span))) (result-spans r))
                            (result-null-count r) (result-links r) (result-tree r))))
      (setf (result-diagnostics new) (result-diagnostics r))
      new)))

(declaim (ftype (function (result) boolean) accepted-p))
(defun accepted-p (r) (and (plusp (result-linkages r)) (not (result-timed-out r))))

(declaim (ftype (function (list) list) change-sets))
(defun change-sets (changes)
  "The sets of CHANGES to try: each alone, then two together, then every
one that does not overlap an earlier one; each in the order of the text."
  (let ((changes (sort (copy-list changes) #'< :key #'change-start)))
    (flet ((apart (a b) (<= (change-end a) (change-start b))))
      (append (mapcar #'list changes)
              (loop for (a . rest) on changes append
                (loop for b in rest when (apart a b) collect (list a b)))
              (let ((all '()))
                (dolist (c changes) (when (or (null all) (apart (first all) c)) (push c all)))
                (and (> (length all) 2) (list (nreverse all))))))))

(declaim (ftype (function (string list &key (:diagnostics t)) t) parse-with-changes))
(defun parse-with-changes (text rules &key diagnostics)
  "The first accepted analysis of TEXT that the LIKE rules in RULES give,
as TEXT's own, and the rules it used; or NIL."
  (let* ((pieces (text-pieces text))
         (changes (loop for rule in rules when (kind-p rule "like") append (rule-changes text pieces rule))))
    (loop for set in (change-sets changes) repeat 60
          do (let ((r (parse (changed-text text set) :diagnostics (and diagnostics t))))
               (when (accepted-p r)
                 (return (values (result-as-written r text set)
                                 (remove-duplicates (mapcar #'change-rule set) :test #'equal))))))))

(declaim (ftype (function (string string) boolean) slot-fits-p))
(defun slot-fits-p (kind word)
  "May WORD stand in a pattern's place of KIND?"
  (flet ((noun-p () (let ((tags (word-tags (string-downcase word)))) (or (tagged-p tags "n") (null tags)))))
    (cond ((string-equal kind "number") (number-word-p word))
          ((string-equal kind "name") (and (capital-p word) t))
          ((string-equal kind "noun") (and (alpha-char-p (char word 0)) (not (capital-p word)) (noun-p) (not (plural-form-p word))))
          ((string-equal kind "nouns") (and (alpha-char-p (char word 0)) (not (capital-p word)) (noun-p) (plural-form-p word)))
          ((string-equal kind "adjective") (tagged-p (word-tags (string-downcase word)) "a"))
          (t nil))))

(declaim (ftype (function (string t) boolean) pattern-fits-p))
(defun pattern-fits-p (text rule)
  (let ((pieces (text-pieces text)) (words (second rule)))
    (and (= (length pieces) (length words))
         (loop for (s . e) in pieces for w in words
               for piece = (subseq text s e)
               always (cond ((consp w) (or (string-equal piece (second w))
                                           (slot-fits-p (symbol-name (first w)) (if (= s (car (first pieces))) (string-downcase piece) piece))))
                            ((member w '("a" "an") :test #'string-equal) (member piece '("a" "an") :test #'string-equal))
                            (t (string-equal piece w))))
         t)))

(declaim (ftype (function (string t) boolean) sentence-fits-p))
(defun sentence-fits-p (text rule)
  (let ((a (text-pieces text)) (b (text-pieces (second rule))))
    (and (= (length a) (length b))
         (loop for (s . e) in a for (p . q) in b
               always (string= text (second rule) :start1 s :end1 e :start2 p :end2 q)))))

(declaim (ftype (function (result) result) accepted-by-rule))
(defun accepted-by-rule (r)
  "R, a partial analysis, as an accepted one, by a pattern or a sentence."
  (let ((new (make-result (result-text r) 1 nil (result-words r) (result-spans r) 0 (result-links r) (result-tree r))))
    (setf (result-diagnostics new)
          (loop for d in (result-diagnostics r)
                collect (cond ((equal (first d) "status") (list "status" "accepted"))
                              ((equal (first d) "timed-out") (list "timed-out" "no"))
                              ((equal (first d) "omitted") (list "omitted"))
                              (t d))))
    new))

(declaim (ftype (function (t) list) pattern-words))
(defun pattern-words (rule)
  "The words of the pattern RULE that may change, each once."
  (remove-duplicates (loop for w in (second rule) when (consp w) collect (second w))
                     :test #'string-equal :from-end t))

(declaim (ftype (function (t) string) rule-title))
(defun rule-title (rule)
  "What RULE says, in a few words."
  (cond ((kind-p rule "like")
         (destructuring-bind (label pairs &key before) (rest rule)
           (destructuring-bind (word like) (first pairs)
             (format nil "\"~A~@[ ~A~]\" like \"~A~@[ ~A~]\": ~A" word before like before label))))
        ((kind-p rule "pattern")
         (format nil "This sentence, and others that differ from it only in these words: ~{~A~^, ~}"
                 (pattern-words rule)))
        (t (format nil "This sentence only"))))

(declaim (ftype (function (string list) t) parse-with-rules))
(defun parse-with-rules (text rules)
  "TEXT's analysis, partial when it is rejected, with its diagnostics, and
the rules of RULES that made it acceptable: none when Link Grammar accepts
it alone.  The diagnostics name them."
  (let ((r (parse text :partial t :diagnostics t)) (used '()))
    (when (and rules (not (accepted-p r)))
      (multiple-value-bind (changed by) (parse-with-changes text rules :diagnostics t)
        (if changed
            (setf r changed used by)
            (let ((rule (find-if (lambda (rule) (cond ((kind-p rule "pattern") (pattern-fits-p text rule))
                                                      ((kind-p rule "sentence") (sentence-fits-p text rule))))
                                 rules)))
              (when rule (setf r (accepted-by-rule r) used (list rule))))))
      (when used
        (setf (result-diagnostics r)
              (append (result-diagnostics r) (list (cons "added-rule" (mapcar #'rule-title used)))))))
    (values r used)))

;;; ------------------------------------------------------------------
;;; The kinds of word a rule may propose
;;; ------------------------------------------------------------------

(defstruct (behaviour (:constructor make-behaviour (name part forms examples)))
  "A use a word may be given.  NAME says it; PART is the part of speech of
the words it is for; FORMS are the words that have it, by form; EXAMPLES
are (FORM TEXT) with ~A for the word: sentences that show the use."
  (name "" :type string :read-only t)
  (part "" :type string :read-only t)
  (forms '() :type list :read-only t)
  (examples '() :type list :read-only t))

(defparameter *behaviours*
  (flet ((verb (name words tail)
           (make-behaviour name "v" (mapcar #'cons '(:base :s :past :part :ing) words)
                           `((:s ,(format nil "It ~~A~A." tail)) (:base ,(format nil "They ~~A~A." tail))
                             (:past ,(format nil "It ~~A~A." tail)) (:ing ,(format nil "It is ~~A~A." tail))
                             (:part ,(format nil "It has ~~A~A." tail))))))
    (list (verb "a verb without an object" '("fall" "falls" "fell" "fallen" "falling") "")
          (verb "a verb with an object" '("destroy" "destroys" "destroyed" "chosen" "destroying") " this")
          (verb "a verb before a clause with that" '("claim" "claims" "claimed" "claimed" "claiming") " that this is new")
          (verb "a verb with two objects" '("give" "gives" "gave" "given" "giving") " them a book")
          (verb "a verb before to and a verb" '("try" "tries" "tried" "tried" "trying") " to read")
          (verb "a verb before an adjective" '("seem" "seems" "seemed" "seemed" "seeming") " new")
          (make-behaviour "a noun that can be counted" "n" '((:noun . "book")) '((:noun "They read about one ~A.") (:noun "Every ~A is new.")))
          (make-behaviour "a noun that needs no article" "n" '((:noun . "water")) '((:noun "They talk about ~A.") (:noun "Much ~A is new.")))
          (make-behaviour "a plural noun" "n" '((:nouns . "books")) '((:nouns "Many ~A are new.")))
          (make-behaviour "an adjective" "a" '((:adjective . "short")) '((:adjective "The result is ~A.") (:adjective "They saw a ~A book.")))
          (make-behaviour "an adjective" "a" '((:adjective . "impossible")) '((:adjective "The result is ~A.") (:adjective "They found it ~A.")))
          (make-behaviour "an adverb" "e" '((:adverb . "quickly")) '((:adverb "They read it ~A.") (:adverb "They ~A read it."))))))

(declaim (ftype (function (string (or null string)) boolean) behaviour-fits-p))
(defun behaviour-fits-p (name next)
  "Is a use named NAME worth offering for a word when NEXT follows it?  A
verb before to, that, two objects or an adjective is offered only when
such a thing does follow."
  (flet ((next-p (&rest words) (and next (member next words :test #'string-equal) t)))
    (cond ((string= name "a verb before a clause with that") (next-p "that"))
          ((string= name "a verb before to and a verb") (next-p "to"))
          ((string= name "a verb with two objects") (next-p "me" "you" "him" "her" "it" "us" "them"))
          ((string= name "a verb before an adjective") (and next (tagged-p (word-tags (string-downcase next)) "a")))
          (t t))))

(declaim (ftype (function (string) list) verb-forms))
(defun verb-forms (word)
  "The forms of the verb WORD, ((:base . \"reduce\") ...): the regular ones
that the dictionary has as verbs, or WORD's own when it is irregular."
  (labels ((verb-p (w) (tagged-p (word-tags w) "v"))
           (cut (w k) (subseq w 0 (- (length w) k)))
           (ends (w s) (let ((k (- (length w) (length s)))) (and (> k 1) (string= s w :start2 k))))
           (all-forms (b)
             (let* ((n (length b)) (last (char b (1- n))) (vowel (lambda (c) (find c "aeiou")))
                    (y (and (> n 1) (char= last #\y) (not (funcall vowel (char b (- n 2))))))
                    (hiss (or (ends b "s") (ends b "x") (ends b "z") (ends b "ch") (ends b "sh")))
                    (stem (cond ((char= last #\e) (cut b 1))
                                (t b)))
                    (double (concatenate 'string b (string last)))
                    (stem (if (and (not (verb-p (concatenate 'string stem "ing"))) (verb-p (concatenate 'string double "ing"))) double stem)))
               (list (cons :base b)
                     (cons :s (cond (y (concatenate 'string (cut b 1) "ies")) (hiss (concatenate 'string b "es")) (t (concatenate 'string b "s"))))
                     (cons :past (if y (concatenate 'string (cut b 1) "ied") (concatenate 'string stem "ed")))
                     (cons :part (if y (concatenate 'string (cut b 1) "ied") (concatenate 'string stem "ed")))
                     (cons :ing (concatenate 'string stem "ing")))))
           (bases (w)
             (append (list w)
                     (when (ends w "ies") (list (concatenate 'string (cut w 3) "y")))
                     (when (ends w "es") (list (cut w 1) (cut w 2)))
                     (when (ends w "s") (list (cut w 1)))
                     (when (ends w "ied") (list (concatenate 'string (cut w 3) "y")))
                     (when (ends w "ed") (list (cut w 1) (cut w 2) (cut w 3)))
                     (when (ends w "ing") (list (concatenate 'string (cut w 3) "e") (cut w 3) (cut w 4))))))
    (dolist (b (bases word))
      (when (and (> (length b) 1) (verb-p b))
        (let ((forms (remove-if-not (lambda (f) (verb-p (cdr f))) (all-forms b))))
          (when (and (find word forms :key #'cdr :test #'string=) (cdr forms)) (return-from verb-forms forms)))))
    (cond ((ends word "ing") (list (cons :ing word)))
          ;; proven, written: a participle that is not a present form too
          ((or (ends word "en") (ends word "wn")) (list (cons :part word)))
          ((find "v-d" (word-tags word) :test #'string=) (list (cons :past word) (cons :part word)))
          (t (list (cons (if (ends word "s") :s :base) word))))))

(declaim (ftype (function (string behaviour) list) word-pairs))
(defun word-pairs (word behaviour)
  "The pairs of a rule by which WORD, in all its forms, is used as BEHAVIOUR
says: ((\"reduces\" \"falls\") ...), or NIL when it has no form in common."
  (let ((forms (cond ((string= (behaviour-part behaviour) "v") (verb-forms word))
                     ((string= (behaviour-part behaviour) "n") (list (cons (if (plural-form-p word) :nouns :noun) word)))
                     ((string= (behaviour-part behaviour) "a") (list (cons :adjective word)))
                     (t (list (cons :adverb word))))))
    (remove-duplicates
     (loop for (form . w) in forms
           for like = (cdr (assoc form (behaviour-forms behaviour)))
           when (and like (string/= like w)) collect (list w like))
     :test #'equal)))

;;; ------------------------------------------------------------------
;;; The list
;;; ------------------------------------------------------------------

(defparameter *small-words*
  '("the" "a" "an" "this" "that" "these" "those" "each" "every" "some" "any" "no" "all" "both" "few" "many" "most" "much"
    "of" "to" "in" "on" "at" "by" "for" "from" "with" "into" "about" "as" "than" "through" "against" "between" "under" "over" "after" "before" "during"
    "and" "or" "but" "nor" "if" "when" "while" "because" "although" "though" "since" "until" "whether" "however" "not"
    "i" "you" "he" "she" "it" "we" "they" "me" "him" "her" "us" "them" "my" "your" "his" "its" "our" "their" "who" "whom" "which" "what" "whose" "where" "how" "why"
    "is" "are" "was" "were" "be" "been" "being" "am" "do" "does" "did" "have" "has" "had" "will" "would" "shall" "should" "can" "could" "may" "might" "must"
    "enough" "other" "own" "same" "following" "there" "here" "so" "such" "very" "too" "also" "more" "less" "one" "two" "don't" "doesn't" "didn't")
  "Words with a grammar of their own: no rule makes one of them behave as
another word.")

(declaim (ftype (function (string) boolean) small-word-p))
(defun small-word-p (w) (and (member w *small-words* :test #'string-equal) t))

(declaim (ftype (function (string) list) wrong-sentences))
(defun wrong-sentences (word)
  "The sentences known to be wrong (the :reject lists of rules/*.lisp and of
data/en/wrong-sentences.txt) that have WORD, a list of its forms' texts."
  (let ((out '()) (*read-eval* nil) (*package* (find-package '#:linkgram)))
    (flet ((note (s) (when (and (stringp s)
                                (some (lambda (p) (string-equal word (subseq s (car p) (cdr p)))) (text-pieces s)))
                       (pushnew s out :test #'string=))))
      (dolist (path (directory (merge-pathnames "rules/*.lisp" *root*)))
        (with-open-file (in path :external-format :utf-8)
          (let ((x (ignore-errors (read in nil nil))))
            (when (and (consp x) (ignore-errors (list-length x)) (evenp (length (cddr x))))
              (mapc #'note (let ((bad (getf (cddr x) :reject))) (and (listp bad) bad)))))))
      (with-open-file (in (merge-pathnames "data/en/wrong-sentences.txt" *root*) :external-format :utf-8 :if-does-not-exist nil)
        (when in (loop for l = (read-line in nil) while l do
          (unless (or (zerop (length l)) (char= (char l 0) #\#)) (note l))))))
    (nreverse out)))

(declaim (ftype (function (t list) (values list list)) rule-effects))
(defun rule-effects (rule examples)
  "The sentences of EXAMPLES that are rejected now and that RULE would make
acceptable, two at most; and the known wrong ones it would."
  (flet ((gained (texts most)
           (loop with n = 0
                 for s in texts while (< n most)
                 when (and (not (accepted-p (parse s))) (parse-with-changes s (list rule))) collect s and do (incf n))))
    (values (gained examples 2)
            (gained (remove-duplicates (loop for (w) in (third rule) append (wrong-sentences (let ((p (first (last (text-pieces w))))) (subseq w (car p) (cdr p)))))
                                       :test #'string=)
                    2))))

(declaim (ftype (function (behaviour list (or null string)) list) example-texts))
(defun example-texts (behaviour pairs before)
  "Sentences that show PAIRS' words used as BEHAVIOUR says."
  (loop for (form text) in (behaviour-examples behaviour)
        for like = (cdr (assoc form (behaviour-forms behaviour)))
        for word = (first (find like pairs :key #'second :test #'string=))
        when word collect (let ((s (format nil text word)))
                            (if before (format nil "~A ~A this." (subseq s 0 (1- (length s))) before) s))))

(declaim (ftype (function (string result) list) pattern-of))
(defun pattern-of (text r)
  "The pattern of TEXT: its nouns, names, adjectives and numbers may change,
as its best partial analysis R reads them; its verbs may not, since a verb
decides what may follow it.  NIL when no word may change."
  (let* ((pieces (text-pieces text)) (first (car (first pieces))) (slots 0))
    (declare (fixnum slots))
    (flet ((tag-at (s)
             (loop for span across (result-spans r) for w across (result-words r)
                   when (and span (= (car span) s))
                     do (return (nth-value 1 (split-subscript (coerce w 'simple-string)))))))
      (let ((words (loop for (s . e) in pieces
                         for w = (subseq text s e)
                         for tag = (or (tag-at s) "")
                         for letter = (if (plusp (length tag)) (char tag 0) #\x)
                         for tags = (and (string= tag "null") (word-tags (string-downcase w)))
                         for before = nil then low
                         for low = (string-downcase w)
                         for kind = (cond ((small-word-p w) nil)
                                          ;; a verb, whatever the partial analysis says:
                                          ;; to match, we hope, being measured
                                          ((and (tagged-p (word-tags low) "v")
                                                (or (member before '("to" "i" "you" "he" "she" "we" "they" "who" "can" "could" "will" "would" "shall"
                                                                     "should" "may" "might" "must" "do" "does" "did" "don't" "doesn't" "didn't"
                                                                     "be" "is" "are" "was" "were" "been" "being")
                                                            :test #'equal)
                                                    (let ((n (length low))) (and (> n 4) (or (string= "ed" low :start2 (- n 2)) (string= "ing" low :start2 (- n 3)))))))
                                           nil)
                                          ((number-word-p w) 'number)
                                          ((not (alpha-char-p (char w 0))) nil)
                                          ((and (capital-p w) (/= s first)) 'name)
                                          ((or (and (char= letter #\n) (string/= tag "null"))
                                               (and tags (tagged-p tags "n") (not (tagged-p tags "v"))))
                                           (if (plural-form-p w) 'nouns 'noun))
                                          ((or (string= tag "a") (and tags (tagged-p tags "a") (not (tagged-p tags "v")))) 'adjective))
                         collect (cond (kind (incf slots) (list kind w)) (t w)))))
        (and (plusp slots) (list 'pattern words))))))

(declaim (ftype (function (string) (values (or null result) list)) suggest)
         (ftype (function (string result) list) suggest-likes))

(defun suggest-likes (text r)
  "The rules of the first kind that make TEXT acceptable: ((RULE EXAMPLES
WRONG) ...).  The words nearest to those that the best partial analysis R
left out are tried first; a rule for one word before one for a phrase."
  (let* ((stop (+ (get-internal-real-time) (* *suggest-seconds* internal-time-units-per-second)))
         (pieces (text-pieces text)) (n (length pieces))
         (omitted (loop for p in pieces for i from 0
                        when (loop for span across (result-spans r) for w across (result-words r)
                                   thereis (and span (<= (car p) (car span)) (< (car span) (cdr p)) (> (length w) 2) (char= (char w 0) #\[)))
                          collect i))
         (found '()) (names '()))
    (labels ((piece (i) (let ((p (nth i pieces))) (subseq text (car p) (cdr p))))
             (far (i) (if omitted (loop for o in omitted minimize (abs (- o i))) 0))
             (late () (or (> (get-internal-real-time) stop) (>= (length found) *suggest-most*)))
             (try (rule behaviour pairs before)
               (when (and (not (late)) (parse-with-changes text (list rule)))
                 (multiple-value-bind (examples wrong) (rule-effects rule (example-texts behaviour pairs before))
                   (push (list rule examples wrong) found)
                   t)))
             (once (key) (unless (member key names :test #'equal) (push key names) t)))
      ;; one word
      (let ((places (loop for i below n for w = (piece i)
                          when (and (> (length w) 2) (alpha-char-p (char w 0)) (not (small-word-p w))) collect i)))
        (dolist (i (stable-sort places #'< :key #'far))
          (let* ((w (piece i)) (low (string-downcase w)) (tags (word-tags low))
                 (next (and (< (1+ i) n) (piece (1+ i)))))
            (dolist (b *behaviours*)
              (when (and (not (late)) (behaviour-fits-p (behaviour-name b) next)
                         (or (tagged-p tags (behaviour-part b))
                                          (and (string= (behaviour-part b) "e") (> (length low) 4) (string= "ly" low :start2 (- (length low) 2)))))
                (let* ((pairs (word-pairs low b)) (label (behaviour-name b)))
                  (when (and pairs (find low pairs :key #'first :test #'string=))
                    ;; the narrow rule first: only before the word that follows
                    ;; here (reduces to); then the wide one
                    (when (and next (string= label "a verb without an object")
                               (member next '("to" "from" "in" "on" "at" "by" "for" "with" "into" "about" "of" "through" "against" "over" "between")
                                       :test #'string-equal))
                      (try (list 'like label pairs :before (string-downcase next)) b pairs (string-downcase next)))
                    (when (and (not (member (list low label) names :test #'equal))
                               (try (list 'like label pairs) b pairs nil))
                      (once (list low label))))))))))
      ;; a phrase of two or three words as one adjective, adverb or noun: no
      ;; article, preposition or other small word in it (but so may end it:
      ;; correctly so)
      (let ((places (loop for i below n append
                      (loop for k from 2 to 3
                            when (and (<= (+ i k) n)
                                      (loop for j from i below (+ i k) always (alpha-char-p (char (piece j) 0)))
                                      (loop for j from i below (+ i k)
                                            never (and (small-word-p (piece j))
                                                       (not (and (= j (+ i k -1)) (string-equal (piece j) "so")))))
                                      ;; no verb inside: a phrase with one is a clause
                                      (loop for j from i below (+ i k)
                                            for tags = (word-tags (string-downcase (piece j)))
                                            never (and (tagged-p tags "v") (not (tagged-p tags "n")) (not (tagged-p tags "a")))))
                              collect (cons i k)))))
        (dolist (place (stable-sort places #'< :key (lambda (p) (loop for j from (car p) below (+ (car p) (cdr p)) minimize (far j)))))
          (let* ((i (car place)) (last (+ i (cdr place) -1))
                 (phrase (let ((p (subseq text (car (nth i pieces)) (cdr (nth last pieces))))) (if (zerop i) (string-downcase p) p)))
                 (end (word-tags (string-downcase (piece last)))))
            (dolist (b *behaviours*)
              (let* ((form (caar (behaviour-forms b))) (like (cdar (behaviour-forms b)))
                     (fits (case form
                             (:noun (and (tagged-p end "n") (string= like "water") (not (plural-form-p (piece last)))))
                             (:nouns (and (tagged-p end "n") (plural-form-p (piece last))))
                             (:adjective (or (tagged-p end "a") (string-equal (piece last) "so")))
                             (:adverb (or (string-equal (piece last) "so") (tagged-p end "e")))
                             (t nil))))
                (when (and fits (not (late)) (not (member (list phrase (behaviour-name b)) names :test #'equal))
                           (let ((pairs (list (list phrase like))))
                             (try (list 'like (behaviour-name b) pairs) b pairs nil)))
                  (once (list phrase (behaviour-name b)))))))))
      ;; those that let a known wrong sentence in come last
      (stable-sort (nreverse found) #'< :key (lambda (f) (if (third f) 1 0))))))

(defun suggest (text)
  "TEXT's analysis, and what to offer for it: NIL when it is accepted, or
the rules that make it acceptable, each (RULE EXAMPLES WRONG)."
  (multiple-value-bind (r used) (parse-with-rules text *rules*)
    (cond (used (values r (mapcar (lambda (rule) (list rule '() '())) used)))
          ((accepted-p r) (values r '()))
          (t (values r (append (suggest-likes text r)
                               (let ((p (pattern-of text r))) (and p (list (list p '() '()))))
                               (list (list (list 'sentence text) '() '()))))))))

;;; ------------------------------------------------------------------
;;; The program's commands
;;; ------------------------------------------------------------------

(declaim (ftype (function (string stream) t) write-suggestions))
(defun write-suggestions (text out)
  "What --suggest writes for TEXT, for Chezweb to read:
     (|link-rules| |rejected|)        or |accepted|, or |added|: accepted by
                                      rules of the user's, which follow
     (|link-rule| TITLE (EXAMPLE ...) (WRONG ...) RULE)   one for each rule"
  (multiple-value-bind (r offers) (suggest text)
    (format out "(~A ~A)~%" (bars "link-rules")
            (bars (cond ((not (accepted-p r)) "rejected") (offers "added") (t "accepted"))))
    (loop for (rule examples wrong) in offers do
      (format out "(~A ~A (~{~A~^ ~}) (~{~A~^ ~}) ~A)~%" (bars "link-rule") (bars (rule-title rule))
              (mapcar #'bars examples) (mapcar #'bars wrong) (bars (rule-text rule))))))

(declaim (ftype (function (stream stream boolean) t) change-rules))
(defun change-rules (in out add)
  "--add-rule and --remove-rule: one rule on IN, added or taken away."
  (let ((rule (first (read-rules in))))
    (unless rule (error "no rule given"))
    ;; never over a file that could not be read: its rules would be lost
    (with-open-file (old (rules-path) :external-format :utf-8 :if-does-not-exist nil)
      (setf *rules* (and old (read-rules old))))
    (let ((there (find (rule-text rule) *rules* :key #'rule-text :test #'string=)))
      (cond (add (unless there (save-rules (append *rules* (list rule)))))
            ((not there) (error "that rule is not in ~A" (sb-ext:native-namestring (rules-path))))
            (t (save-rules (remove there *rules*)))))
    (format out "(~A ~A ~A)~%" (bars (if add "rule-added" "rule-removed"))
            (bars (rule-title rule)) (bars (sb-ext:native-namestring (rules-path))))))
