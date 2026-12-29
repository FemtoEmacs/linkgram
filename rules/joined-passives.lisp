;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule joined-passives
  :description "Passive participles joined: derived or proven, broken and stolen."
  :accept
  ("The axiom can be derived and proved."
   "He has broken and stolen it.")
  :requires-rule
  ("No axiom in the system can be derived or proven using the other axioms."
   "It was broken and stolen."
   "It was heard or seen."
   "It was seen, heard, and written by him."
   "It was debugged and rewritten.")
  :reject
  ("It are broken and stolen."
   "He broken and stolen it."
   "It was derive or proven."
   "He was derived or proven or."))
