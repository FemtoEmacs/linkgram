;;; Data, not executable Lisp. :requires-rule must be rejected when disabled.
(rule algorithm-order
  :description "The order of an algorithm, O(n), and a formula between dollars, $O(n^2)$."
  :accept
  ("The GenAI replaced many algorithms with fast algorithms.")
  :requires-rule
  ("When porting Chez Scheme to WebAssembly, the GenAI replaced many O(n) algorithms with O(n^2) algorithms."
   "The algorithm is O(n)."
   "It takes O(log(n)) steps."
   "It takes O(n log n) time.")
  :reject
  ("It are O(n)."
   "The O(n algorithm is fast."))
