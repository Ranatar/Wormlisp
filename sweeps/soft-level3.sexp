;;;; Мягкая механика на третьем уровне (план, этап 16): вода и агар по Rabets
;;;; с прижимом и контактом.
(sweep soft-level3
  :base #p"configs/connectome-agar.sexp"
  :vary ((bending-ei :list (0.095))
         (f-max-mid :list (7.1))
         (medium :list (1)
                 :interpolate ((c-t 3.3e-3 46) (c-n 5.2e-3 280))))
  :design :grid
  :timeout 3600)
