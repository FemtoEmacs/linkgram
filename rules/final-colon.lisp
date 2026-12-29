;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule final-colon
  :description "A colon at the end of a sentence."
  :accept
  ("Systems must have the following requirements.")
  :requires-rule
  ("Formal systems must have the following metatheoretical requirements:"
   "He saw it in 1977:")
  :reject
  ("They sleeps:"
   "He slept the:"
   "They slept: :"))
