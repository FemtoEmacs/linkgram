;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule en-dash
  :description "Words joined by an en dash: tumor–immune interactions."
  :accept
  ("Models represent human tumor-immune interactions."
   "He came – I think – too late.")
  :requires-rule
  ("However, Perry and colleagues explain that many immunotherapies with promising preclinical results fail in clinical trials, partly because experimental models do not adequately represent human tumor–immune interactions."
   "Models represent tumor–immune interactions.")
  :reject
  ("They represents human tumor–immune interactions."))
