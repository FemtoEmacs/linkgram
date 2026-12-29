;;;; rasp-format.lisp -- Link Grammar's analyses written as RASP writes its own.
;;;;
;;;; Stage 4 of linkgram.  Chezweb's grammar checker (chezmoi,
;;;; compiled/scripts/grammar.scm) reads RASP's output (rasp.sh -o gt); this
;;;; writes Link Grammar's in the same form, so that the same commands show
;;;; either parser.  For each sentence:
;;;;
;;;;   (|These| |tools| |help| |me| |write| |.|) 4 ; ()
;;;;   tree-rasp: 1
;;;;   (|S| (|NP| |These:0_d| |tools:1_p|) (|VP| |help:2_v| ...) |.:5_x|)
;;;;   gr-list: 1
;;;;   (|ncsubj| |help:2_v| |tools:1_p| _)
;;;;
;;;; The words are the sentence's own (as written, from Link Grammar's
;;;; character offsets), then the number of complete linkages (0: rejected);
;;;; RASP's scores are left empty.  The tree is Link Grammar's constituent
;;;; tree (S, NP, VP, PP, SBAR ...); a leaf is WORD:N_TAG, N the word's place
;;;; (from 0), TAG Link Grammar's subscript (did.v-d: v-d; a word without
;;;; one: x; a word left out of a partial linkage: null).  A rejected
;;;; sentence gets the tree of its best partial linkage, as RASP gives the
;;;; parts it found.  The relations are Link Grammar's links: those that
;;;; correspond to one of RASP's relations get its name, (head dependent),
;;;; the others keep Link Grammar's label; links to the walls and to
;;;; punctuation are left out.

(in-package #:linkgram)

(declaim (optimize (safety 1) (debug 1) (speed 1)))

(declaim (ftype (function (simple-string) (values simple-string simple-string)) split-subscript))
(defun split-subscript (word)
  "WORD's stem and Link Grammar subscript: did.v-d, (did v-d); [x], (x null)."
  (let ((n (length word)))
    (cond ((and (> n 2) (member (char word 0) '(#\[ #\{))) (values (subseq word 1 (1- n)) "null"))
          (t (let ((dot (position #\. word :from-end t)))
               (if (and dot (> dot 0) (< dot (1- n))
                        (lower-case-p (char word (1+ dot)))
                        (every (lambda (c) (or (lower-case-p c) (digit-char-p c) (member c '(#\- #\*))))
                               (subseq word (1+ dot))))
                   (values (subseq word 0 dot) (subseq word (1+ dot)))
                   (values word "x")))))))

(declaim (ftype (function (string) string) bars))
(defun bars (text)
  "TEXT as a |barred| atom."
  (with-output-to-string (out)
    (write-char #\| out)
    (loop for c across text do (when (member c '(#\| #\\)) (write-char #\\ out)) (write-char c out))
    (write-char #\| out)))

(declaim (ftype (function (result) simple-vector) leaf-names))
(defun leaf-names (r)
  "For each word of R's linkage (walls included), its leaf WORD:N_TAG, or
NIL for the walls.  WORD is the text the word covers in the sentence."
  (let* ((words (result-words r)) (spans (result-spans r)) (n (length words))
         (names (make-array n :initial-element nil)))
    (loop with place = 0
          for i from 0 below n
          for span = (aref spans i)
          when span
            do (multiple-value-bind (stem tag) (split-subscript (aref words i))
                 (declare (ignore stem))
                 (setf (aref names i)
                       (format nil "~A:~D_~A" (subseq (result-text r) (car span) (cdr span)) place tag))
                 (incf place)))
    names))

(declaim (ftype (function (simple-string) simple-string) plain-word))
(defun plain-word (w)
  "W with its brackets all written alike, to compare a linkage's word with
the same word in the constituent tree, where Link Grammar writes ( and )
as { and } (constituents.c), and the brackets around a word left out
([the] in the words, {the} in the tree) and after a word that a pattern
guessed (BRCA1[!<CAPITALIZED-WORDS>], BRCA1{!<CAPITALIZED-WORDS>}) differ."
  (map 'simple-string
       (lambda (c) (case c ((#\( #\[ #\{) #\() ((#\) #\] #\}) #\)) (t c)))
       w))

(declaim (ftype (function (t simple-vector simple-vector) t) tree-with-leaves))
(defun tree-with-leaves (tree words names)
  "TREE with each word replaced by its leaf name: the words of the tree are
those of the linkage, in order, but marked differently (plain-word)."
  (let ((j 0))
    (labels ((bare (w) (plain-word (coerce w 'simple-string)))
             (walk (x)
               (cond ((stringp x)
                      (let ((k (position (bare x) words :start j :key (lambda (w) (bare w)) :test #'string=)))
                        (cond ((and k (aref names k)) (setf j (1+ k)) (bars (aref names k)))
                              (t (bars x)))))
                     ((consp x) (cons (bars (car x)) (mapcar #'walk (cdr x))))
                     (t x))))
      (walk tree))))

(declaim (ftype (function (t) string) tree-text))
(defun tree-text (x)
  (if (consp x)
      (format nil "(~{~A~^ ~})" (mapcar #'tree-text x))
      x))

(defparameter *relations*
  ;; (label-prefix relation head) where HEAD says which end of the link is
  ;; the head: :left or :right; the longest prefix that matches wins
  '(("SI" "ncsubj" :left) ("SF" "ncsubj" :right) ("S" "ncsubj" :right)
    ("O" "dobj" :left) ("B" "obj" :right) ("J" "dobj" :left)
    ("D" "det" :right) ("A" "ncmod" :right) ("AN" "ncmod" :right) ("G" "ncmod" :right)
    ("E" "ncmod" :right) ("EA" "ncmod" :right) ("MV" "ncmod" :left) ("M" "ncmod" :left)
    ("I" "aux" :right) ("PP" "aux" :right) ("P" "xcomp" :left) ("TO" "xcomp" :left)
    ("C" "ccomp" :left) ("R" "cmod" :left))
  "Link Grammar's links that match one of RASP's relations.")

(declaim (ftype (function (simple-string) simple-string) label-prefix))
(defun label-prefix (label)
  "The upper-case start of LABEL: Ss*w, S; MVp, MV."
  (subseq label 0 (or (position-if-not #'upper-case-p label) (length label))))

(declaim (ftype (function (simple-string) boolean) skipped-label-p))
(defun skipped-label-p (label)
  "Links to the walls and to punctuation: W, X, RW, CP, Wd ..."
  (let ((p (label-prefix label)))
    (or (string= p "") (char= (char p 0) #\W) (char= (char p 0) #\X)
        (and (member p '("RW" "CP" "CO" "LE") :test #'string=) t))))

(declaim (ftype (function (result simple-vector) list) relation-texts))
(defun relation-texts (r names)
  (loop for link in (result-links r)
        for left = (aref names (link-left link))
        for right = (aref names (link-right link))
        for label = (link-label link)
        when (and left right (not (skipped-label-p label)))
          collect (let* ((p (label-prefix label))
                         (entry (or (find p *relations* :key #'first :test #'string=)
                                    (find-if (lambda (e) (and (> (length p) 1)
                                                              (string= (first e) p :end2 (min (length p) (length (first e))))))
                                             *relations*))))
                    ;; I joins a verb to the infinitive after it: an auxiliary
                    ;; (will, do, to) or a verb with a complement (help write)
                    (when (and entry (string= (first entry) "I")
                               (not (member (string-downcase (split-subscript (aref (result-words r) (link-left link))))
                                            '("will" "would" "shall" "should" "can" "could" "may" "might" "must"
                                              "do" "does" "did" "to" "ought")
                                            :test #'string=)))
                      (setf entry '("I" "xcomp" :left)))
                    (if entry
                        (destructuring-bind (rel head) (rest entry)
                          (let ((h (if (eq head :left) left right)) (d (if (eq head :left) right left)))
                            (cond ((member rel '("ncmod" "xcomp" "ccomp" "cmod") :test #'string=)
                                   (format nil "(~A _ ~A ~A)" (bars rel) (bars h) (bars d)))
                                  ((string= rel "ncsubj")
                                   (format nil "(~A ~A ~A _)" (bars rel) (bars h) (bars d)))
                                  (t (format nil "(~A ~A ~A)" (bars rel) (bars h) (bars d))))))
                        (format nil "(~A ~A ~A)" (bars label) (bars left) (bars right))))))

(defun diagnostic-datum (datum)
  (if (consp datum) (mapcar #'diagnostic-datum datum) (if (null datum) nil (bars datum))))

(declaim (ftype (function (result stream) t) write-rasp))
(defun write-rasp (r out)
  "R as RASP's -o gt output, on OUT."
  (let* ((names (leaf-names r))
         (words (loop for i from 0 below (length names)
                      for span = (aref (result-spans r) i)
                      when span collect (subseq (result-text r) (car span) (cdr span)))))
    (when (null words)
      ;; no linkage at all: the sentence's words as spaces split them
      (setf words (loop with text = (result-text r)
                        for start = (position #\Space text :test-not #'char=) then (position #\Space text :start end :test-not #'char=)
                        for end = (and start (or (position #\Space text :start start) (length text)))
                        while start collect (subseq text start end))))
    (format out "(~{~A~^ ~}) ~D ; ()~%" (mapcar #'bars words) (result-linkages r))
    (when (result-tree r)
      (format out "tree-rasp: 1~%~A~%" (tree-text (tree-with-leaves (result-tree r) (result-words r) names)))
      (format out "gr-list: 1~%")
      (dolist (g (relation-texts r names)) (write-line g out)))
    ;; An additive datum: old consumers can ignore it; Chezweb recognizes
    ;; it before relations. Raw connector links are separate from RASP GRs.
    (when (result-diagnostics r)
      (let ((connectors
              (loop for link in (result-links r)
                    for a = (aref names (link-left link))
                    for b = (aref names (link-right link))
                    when (and a b) collect (list (link-label link) a b))))
        (write-line (tree-text (diagnostic-datum (cons "linkgram-diagnostics"
                                    (append (result-diagnostics r) (list (cons "connectors" connectors)))))) out)))
    (terpri out)))

(defparameter *version*
  (with-open-file (in (merge-pathnames "VERSION" *root*)) (string-trim '(#\Space #\Tab #\Return) (read-line in)))
  "linkgram's version: the left number marks parser improvements; the
right number marks C-to-Lisp translation progress. L-2.6 adds diagnostics
and rule tests at translation milestone 6.")

(declaim (ftype (function () simple-string) version-line))
(defun version-line ()
  (coerce (format nil "Link Grammar ~A (linkgram, from Link Grammar 5.13.2)" *version*) 'simple-string))

(load (merge-pathnames "added-rules.lisp" *load-truename*))

(declaim (ftype (function (string) boolean) option-p))
(defun option-p (name) (and (member name (rest sb-ext:*posix-argv*) :test #'string=) t))

(declaim (ftype (function () t) rasp-main))
(defun rasp-main ()
  "The program build/linkgram-rasp: sentences on standard input, one a line;
their analyses on standard output, in RASP's form.  With --version, the
version line alone (Chezweb shows it when it turns Link Grammar on).  With
--suggest, the rules that would make each sentence acceptable; with
--add-rule or --remove-rule, one rule on standard input is added to the
user's or taken away (added-rules.lisp)."
  (let ((in #+win32 *standard-input* #-win32 (sb-sys:make-fd-stream 0 :input t :external-format :utf-8 :buffering :full))
        (out #+win32 *standard-output* #-win32 (sb-sys:make-fd-stream 1 :output t :external-format :utf-8 :buffering :full)))
    (when (option-p "--version")
      (write-line (version-line) out)
      (finish-output out)
      (sb-ext:exit :code 0))
    ;; *root*/*library* were fixed to where make built this when the image
    ;; was saved (lg.lisp); find this executable's own folder instead, so
    ;; Chezweb can run it from wherever it was unpacked.
    (setf *root* (root-of (truename sb-ext:*runtime-pathname*)))
    (setf *library* (library-pathname *root*))
    (sb-alien:load-shared-object (namestring *library*) :dont-save t)
    (handler-case
        (progn
          ;; more of a long sentence's linkages examined (lg.lisp)
          (let ((*linkage-limit* 10000)) (open-dictionary))
          (cond
            ((option-p "--add-rule") (change-rules in out t))
            ((option-p "--remove-rule") (change-rules in out nil))
            (t
             (load-rules)
             (loop for line = (read-line in nil nil)
                   while line
                   do (let ((text (string-trim '(#\Space #\Tab #\Return) line)))
                        (when (plusp (length text))
                          (if (option-p "--suggest")
                              (write-suggestions text out)
                              (write-rasp (values (parse-with-rules text *rules*)) out)))))))
          (finish-output out)
          (sb-ext:exit :code 0))
      (error (e)
        (format *error-output* "linkgram: ~A~%" e)
        (finish-output out)
        (sb-ext:exit :code 1 :abort t)))))
