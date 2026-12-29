;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule correctly-so
  :description "Ten sentences were rejected, most of them correctly so."
  :accept
  ("Ten sentences were rejected, correctly so."
   "They reject many papers, some of them wrongly so.")
  :requires-rule
  ("Ten sentences were rejected, most of them correctly so."
   "Several papers were rejected, one of them unfairly so."
   "Many were criticized, most rightly so."
   "Ten sentences were rejected, and rightly so.")
  :reject
  ("Ten sentences was rejected, most of them correctly so."
   "Ten sentences were rejected, they correctly so."
   "Ten sentences were rejected, them correctly so."))
