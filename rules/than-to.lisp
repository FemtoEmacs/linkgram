;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule than-to
  :description "It is faster to run calculations than to build an airplane."
  :accept
  ("It is easier to run calculations than to build an airplane.")
  :requires-rule
  ("After all, it is less expensive and faster for an aerospace engineer to run finite element calculations than to build a prototype airplane."
   "It is faster to run than to walk.")
  :reject
  ("It is old to run than to walk."
   "He is faster to run than to walk."
   "It is faster to runs than to walk."))
