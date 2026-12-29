;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule reduce-to
  :description "The percentage reduces to less than 5%: reduce without an object needs to."
  :accept
  ("The dose reduces the risk to 5%."
   "The percentage falls to less than 5%."
   "The percentage is reducing to zero.")
  :requires-rule
  ("After a few interactions, the percentage reduces to less than 5%."
   "The equation reduces to a sum."
   "The problems reduce to a single question."
   "The percentage has reduced from 10% to 5%.")
  :reject
  ("The percentage reduce to 5%."
   "The problems reduces to a question."
   "The drug reduces."
   "The drug reduces in patients."
   "The percentage reduces to."))
