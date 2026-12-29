;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule make-adjective
  :description "Make, a noun and an adjective: making this comparison impossible."
  :accept
  ("This makes it possible.")
  :requires-rule
  ("However, sequencing destroys the cell being measured, making this comparison impossible."
   "This makes the comparison difficult.")
  :reject
  ("This make the comparison impossible."
   "He wants a gift inexpensive."
   "He sees the comparison impossible."))
