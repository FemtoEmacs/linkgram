;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule rhetorical-that
  :description "A complete that-clause in a rhetorical What is ...? question."
  :accept ("What is a symbol that intelligence may use?")
  :requires-rule
  ("Readers of the present paper may be asking the kind of circular question Warren McCulloch [2] made famous: \"What is a symbol that intelligence may use, and intelligence that it may use a symbol?\""
   "What is a symbol that intelligence may use, and intelligence that it may use a symbol?"
   "What is intelligence that it may use a symbol?")
  :reject
  ("What is intelligence that it may uses a symbol?"
   "What is intelligence that it may a symbol?"
   "What is intelligence that it use a symbol?"
   "What is intelligence that it may use a symbol a symbol?"
   "Intelligence is a faculty that it may use a symbol."
   "Nina anticipated it to be nice that Jacqueline exists."
   "Nina obligated it to be nice that Jacqueline exists."
   "All pedestrians research those ellipses that Ellen has appreciated that disgusted this actress."
   "Veronica investigated that students might remember Julie."
   "Every cashier wouldn't investigate that some birds that weren't distracting Steve broke some unicycles."
   "Melinda investigated that this girl that looked like those drawings might attack Cindy."))
