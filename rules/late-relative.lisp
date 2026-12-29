;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule late-relative
  :description "A relative clause after a verb of appearance: machines appeared that don't obey."
  :accept
  ("The man that sleeps came.")
  :requires-rule
  ("Then generative AIs appeared that don't obey unambiguity, consistency and determinism."
   "A man came yesterday who knew the answer."
   "Problems arose that nobody expected.")
  :reject
  ("A machine appeared that obey the rules."
   "Machines appeared that the rules."
   "Machines slept that obey the rules."
   "They exists that sleep."
   "Problems arose that nobody expected them."))
