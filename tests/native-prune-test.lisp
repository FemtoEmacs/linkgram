;;;; L-2.14v: pruning on the native records, without C copies of the block
;;;; Lisp packed for pruning (src/native-prune.lisp, kd-ensure-views):
;;;; every parse the same as with the copies made (as before), no copy made
;;;; in a normal parse, copies made when a C reader asks, and failures.
;;;; tests/pruning-test.lisp and power-prune-test.lisp compare the pruning
;;;; itself with C, and tests/count-test.lisp its result (the counts).
;;;; sbcl --script tests/native-prune-test.lisp [one-sentence-per-line corpus]
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
(defsap %nrt-post-processed "sentence_num_linkages_post_processed" sb-alien:int (s :sap))
(defsap %nrt-found "sentence_num_linkages_found" sb-alien:int (s :sap))
(defsap %nrt-null-count "sentence_null_count" sb-alien:int (s :sap))
(defvar *nrt-checks* 0)
(defun nrt-check (ok message)
  (incf *nrt-checks*) (unless ok (error "Native prune test: ~S" message)))
(defvar *nrt-made* 0 "C copies made on demand.")
(let ((saved (symbol-function 'kd-ensure-views)))
  (setf (symbol-function 'kd-ensure-views)
        (lambda (b) (unless (kd-block-views b) (incf *nrt-made*)) (funcall saved b))))
(defun nrt-signature (text &optional (limit 25))
  (let ((s (%sentence-create text *dictionary*)))
    (unwind-protect
        (let* ((code (%sentence-parse s *options*))
               (n (if (plusp code) (min limit (%nrt-post-processed s)) 0)))
          (nrt-check (zerop (%timer-expired *options*)) (list :timeout text))
          (list code (%nrt-found s) (%nrt-null-count s)
                (loop for k below n
                      collect (let ((l (%linkage-create k s *options*)))
                                (unwind-protect
                                    (list (loop for i below (%num-words l) collect (%word l i))
                                          (loop for i below (%num-links l)
                                                collect (list (%link-label l i) (%link-lword l i) (%link-rword l i))))
                                  (%linkage-delete l))))))
      (%sentence-delete s))))
(defun nrt-configure (config)
  (%set-min-null *options* (if (eq config :complete) 0 1))
  (%set-max-null *options* (if (eq config :complete) 0 2))
  (%set-islands *options* (if (eq config :islands) 1 0)))
(defun nrt-compare (text)
  (let* ((with (let ((*kd-lazy-views* nil)) (nrt-signature text)))
         (made *nrt-made*)
         (without (nrt-signature text)))
    (nrt-check (equal with without) (list :differs text with without))
    (nrt-check (= made *nrt-made*) (list :copies-made text))))

(open-dictionary)

;;; 1. The same parses, all linkages: complete, null words, islands.
(let* ((file (or (second sb-ext:*posix-argv*) (namestring (merge-pathnames "tests/judge-sentences.txt" *root*))))
       (sentences (with-open-file (in file :external-format :utf-8)
                    (loop for text = (read-line in nil nil) while text
                          unless (zerop (length text)) collect text)))
       (start (get-internal-real-time)))
  (dolist (config '(:complete :nulls :islands))
    (nrt-configure config)
    (dolist (text sentences) (nrt-compare text))
    (format t "Pruning without C copies ~A: ~D sentences the same~%" config (length sentences))
    (finish-output))
  (nrt-configure :complete)
  (format t "No C copy of a block for pruning made in ~D parses, ~,1F s~%" (* 3 (length sentences))
          (/ (- (get-internal-real-time) start) internal-time-units-per-second)))

;;; 2. A C reader gets the copies: C packing for parsing, C's own pruning.
(let ((reference (nrt-signature "The man who came and the woman who left saw the cats and dogs.")))
  ;; Lisp prunes on its records, then declines to pack for parsing: C packs
  ;; from its copies of the pruned block, which it asks for (operation 6)
  (let ((made *nrt-made*) (saved (symbol-function 'kd-prune-release)))
    (unwind-protect
        (progn
          (setf (symbol-function 'kd-prune-release)
                (lambda (pc) (prog1 (funcall saved pc) (setf *lisp-native-pack* nil))))
          (nrt-check (equal reference (nrt-signature "The man who came and the woman who left saw the cats and dogs."))
                     "C packs for parsing from the copies it asked for"))
      (setf (symbol-function 'kd-prune-release) saved *lisp-native-pack* t))
    (nrt-check (> *nrt-made* made) "Copies made for C's packing"))
  (dolist (flag '(*lisp-pruning* *lisp-power-prune*))
    (let ((made *nrt-made*))
      (progv (list flag) '(nil)
        (install-pruning) (install-power-prune)
        (nrt-check (equal reference (nrt-signature "The man who came and the woman who left saw the cats and dogs."))
                   (list :c-pruning flag))
        (nrt-check (> *nrt-made* made) (list :copies-for-c-pruning flag)))
      (install-pruning) (install-power-prune))))
(let ((made *nrt-made*) (reference (nrt-signature "The cats ran.")))
  ;; *lisp-native-pack* NIL after the dictionary opened: Lisp still packs
  ;; for pruning (read at the opening), but not for parsing: C asks
  (let ((*lisp-native-pack* nil))
    (nrt-check (equal reference (nrt-signature "The cats ran.")) "C packs for parsing"))
  (nrt-check (> *nrt-made* made) "Copies made when C packs for parsing"))
(format t "C readers get the copies they ask for~%")

;;; 3. A failure while making the copies rejects the parse; the next is right.
(let ((reference (nrt-signature "The man who came left.")) (saved (symbol-function 'kd-register-views)) (raised 0))
  (unwind-protect
      (let ((*lisp-pruning* nil))
        (install-pruning)
        (setf (symbol-function 'kd-register-views)
              (lambda (b) (if (and (kd-block-pruning b) (zerop raised))
                              (progn (incf raised) (error "expected copy failure"))
                              (funcall saved b))))
        (nrt-check (minusp (first (nrt-signature "The man who came left."))) "A failed copy rejects the parse")
        (nrt-check (= raised 1) "The copy failure was injected"))
    (setf (symbol-function 'kd-register-views) saved *disjunct-storage-errors* nil)
    (install-pruning))
  (nrt-check (equal reference (nrt-signature "The man who came left.")) "The next parse is right"))
(format t "A failure while making the copies rejects the parse~%")
(format t "PASS native pruning without C copies: ~D checks~%" *nrt-checks*)
