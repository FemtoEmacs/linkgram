;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule letter-modifier
  :description "A letter that names a thing, before a noun: a C distribution."
  :accept
  ("The GenAI used an open-source distribution."
   "In 1951, he built SNARC (Stochastic Neural Analog Reinforcement Calculator), which is widely considered the world's first artificial self-learning neural network machine.")
  :requires-rule
  ("When implementing the Transformer Architecture in Common Lisp using an open-source C distribution as an oracle, the GenAI used nested lists instead of arrays to represent the weights."
   "He used a C compiler."
   "He used the R package.")
  :reject
  ("A cats sleep."
   "C cats sleeps."
   "He used a C compilers."))
