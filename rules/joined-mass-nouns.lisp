;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule joined-mass-nouns
  :description "Two nouns, the first a mass noun, as a plural subject: opinion and thought must be checked."
  :accept
  ("The belief that music and water must be checked is old.")
  :requires-rule
  ("The belief that opinion and thought must be checked against logic and mathematics forms the conceptual backbone of Plato's philosophy, and has had a profound impact on modern science and technology."
   "Opinion and music are good.")
  :reject
  ("The belief that opinion and music is are old."))
