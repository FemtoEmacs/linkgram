;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule however-concessive
  :description "A concessive clause without its verb: However clever the scientists, they fail."
  :accept
  ("However clever the scientists are, they fail.")
  :requires-rule
  ("However clever the scientists designing and implementing a physical symbol system, they would never add enough details to their model to achieve a working representation of the real world, society and language."
   "However great the danger, we must go.")
  :reject
  ("However clever him, he fails."
   "However clever they, they fail."
   "However clever the scientists they fail."
   "However quickly the scientists, they fail."))
