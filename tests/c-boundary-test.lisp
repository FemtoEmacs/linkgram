;;;; C may hand Lisp a word that is not UTF-8: the match fails, linkgram goes on.
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
(declaim (ftype (function (list) fixnum) match-bytes))
(defun match-bytes (bytes)
  "What C gets when it asks for a match of the pattern a+ in BYTES."
  (vector-push-extend (link-grammar-regex:compile-pattern "a+") *patterns*)
  (let ((word (make-array (1+ (length bytes)) :element-type '(unsigned-byte 8) :initial-element 0))
        (places (make-array 64 :element-type '(signed-byte 32) :initial-element 0)))
    (replace word bytes)
    (sb-sys:with-pinned-objects (word places)
      (sb-alien:alien-funcall
       (sb-alien:sap-alien (sb-alien:alien-sap (sb-alien::alien-callable-function 'lg-regex-match))
                           (function sb-alien:int sb-alien:int sb-sys:system-area-pointer
                                     sb-sys:system-area-pointer sb-sys:system-area-pointer sb-alien:int))
       (1- (fill-pointer *patterns*)) (sb-sys:vector-sap word)
       (sb-sys:vector-sap places) (sb-sys:sap+ (sb-sys:vector-sap places) 128) 1))))
(loop for (bytes wanted) in '(((98 97 97) 1) ((98) 0) ((195 169 97) 1)
                              ((195) -1) ((97 128) -1) ((240 159) -1) ((195 40 195) -1))
      do (assert (= wanted (match-bytes bytes)) () "Bytes ~S: wanted ~D" bytes wanted))
(format t "PASS C boundary: malformed UTF-8 fails the match only~%")
