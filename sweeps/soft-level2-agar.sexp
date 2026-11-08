;;;; Мягкая механика на втором уровне в средах с прижимом и контактом (план,
;;;; этап 16): агар варианта А с сопротивлением по Rabets — то, что станет
;;;; agar-v2; для сравнения — сопротивление варианта А.
(sweep soft-level2-agar
  :base #p"configs/proprio-agar.sexp"
  :vary ((bending-ei :list (0.095))
         (f-max-mid :list (7.1))
         (drag :list (0 1)
               :interpolate ((c-t 3.2 46) (c-n 128 280))))
  :design :grid
  :timeout 3600)
