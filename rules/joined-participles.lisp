;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule joined-participles
  :description "Participles joined before a noun: treated and untreated cells, the treated and control cultures."
  :accept
  ("The untreated and healthy cells sleep.")
  :requires-rule
  ("Single-cell RNA sequencing measures gene expression in thousands of cells from the treated and control cultures."
   "We match treated and untreated cells."
   "We used treated and control cells.")
  :reject
  ("It comes from the treated and cultures."
   "It comes from the treated and control."))
