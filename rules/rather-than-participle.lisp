;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule rather-than-participle
  :description "Rather than before a participle or an adjective: computed rather than established."
  :accept
  ("He is tall rather than fat.")
  :requires-rule
  ("This resembles comparing treatment and control groups in a clinical trial, although the cell matches are computed rather than established by random assignment."
   "The matches are computed rather than established."
   "He is happy rather than sad.")
  :reject
  ("He rather than established."))
