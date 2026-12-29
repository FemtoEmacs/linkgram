;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule bare-type
  :description "Type and stage without an article: they differ in cell type or state."
  :accept
  ("They differ in shape or state.")
  :requires-rule
  ("That difference might come from the drug, or the two cells might already differ in cell type or state."
   "They use the latter to match treated and untreated cells with similar characteristics, such as cell type and cell-cycle stage."
   "They differ in blood type.")
  :reject
  ("They differs in cell type."
   "They like cell type."
   "He is in type house."))
