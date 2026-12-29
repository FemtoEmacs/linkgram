;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule remark
  :description "A remark in parentheses inside the sentence: safely (we hope) through a backdoor."
  :accept
  ("AI can manipulate it safely (we hope).")
  :requires-rule
  ("Besides the basic coder editor resources written in C, this core includes an integrated clone of Chez Scheme that Generative AI can manipulate safely (we hope) through a special backdoor to Claude and ChatGPT."
   "He came (we hope) from Paris.")
  :reject
  ("It works safely (we hopes) through a backdoor."))
