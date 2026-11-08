;;;; Пара к soft-level3 в воде (план, этап 16).
(sweep soft-level3-water
  :base #p"configs/connectome-water.sexp"
  :vary ((bending-ei :list (0.095))
         (f-max-mid :list (7.1)))
  :design :grid
  :timeout 3600)
