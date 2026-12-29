;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule if-not-all
  :description "A correction after a quantifier: many, if not all, requirements."
  :accept
  ("They meet many requirements of a system.")
  :requires-rule
  ("Computers traditionally offer services that meet many, if not all, requirements of a formal system (usually, unambiguity, consistency and determinism):"
   "They meet many, if not all, of the requirements."
   "Many, if not all, cats sleep."
   "They meet many, if not all.")
  :reject
  ("They meets many, if not all, requirements."
   "They meet, if not all, requirements."))
