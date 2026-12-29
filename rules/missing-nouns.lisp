;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule missing-nouns
  :description "Nouns the dictionary lacked, or had only as verbs, and assignment without an article."
  :accept
  ("We saw the cats (dogs).")
  :requires-rule
  ("Given identical initial states (inputs), the system must yield identical results (outputs)."
   "It is established by random assignment."
   "The inverse Radon transform reconstructs images of internal body structures from X-ray attenuation measurements collected at multiple angles."
   "Because common utilities (like ls, cp, and mkdir) are rewritten directly in Elisp, Eshell behaves identically across any operating system Emacs runs on, including Windows, Linux and macOS."
   "The authors of the present paper believe that Generative AI can safely add value to the endeavors of the brilliant scientists who created imaginative tools under the aegis of PSSH."
   "The transform is good."
   "He took an X-ray.")
  :reject
  ("The outputs is good."
   "We saw the outputs is good."
   "The transform reconstruct images."
   "The endeavor are good."))
