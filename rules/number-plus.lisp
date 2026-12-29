;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule number-plus
  :description "Ten or more: 10+ million lines."
  :accept
  ("They wrote 10 million lines of code.")
  :requires-rule
  ("Then, while Emacs is extended by more than 10,000 people who collaborated on 10+ million lines of heavily peer-reviewed code, Chezweb is entirely debugged and extended by Generative AI, such as Claude Code, as we will see in the next section."
   "It has 10+ million lines.")
  :reject
  ("They has 10+ million lines."))
