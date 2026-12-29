;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule latex-citation
  :description "LaTeX's citation commands: \\cite{key}, \\cite{key1,key2}, \\cite[Book~VII, 527b]{key}."
  :accept ("Their paper describes the original parser."
           "Their paper describes the original parser [2]."
           "John McCarthy discovered the enormous complexity of PSSH very early in the history of AI research \\cite{mccarthy1977}:"
           "The philosopher says that knowledge leads to the truth \\cite[Book~VII, 527b]{plato1935}.")
  :requires-rule
  ("Their paper describes the original parser \\cite{briscoe2002}."
   "Marvin Minsky, whom many consider the paragon of PSSH, wrote a thesis on neural networks \\cite{minsky1954}."
   "Finally, Eaton presents a friendly introduction to the technology \\cite{eaton2024}."
   "This is true \\cite{a2020}."
   "They proved it quickly \\citep{a2020}.")
  :reject
  ("Their paper describe the original parser \\cite{briscoe2002}."
   "Their paper describes the the parser \\cite{briscoe2002}."
   "The parsers \\cite{briscoe2002} is fast."))
