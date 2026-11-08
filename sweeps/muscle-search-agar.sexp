;;;; Поиск мышцы для роста изгиба на мягкой механике (план, этап 16): та же
;;;; латинская выборка, что в паре muscle-search-water (оси и зерно совпадают),
;;;; — на агаре по Rabets.
(sweep muscle-search-agar
  :base #p"configs/soft-agar.sexp"
  :vary ((f-max-mid :geometric 7 20)
         (tau-ca :linear 100 250)
         (v-max :geometric 5 30)
         (sr-filter :linear 50 250)
         (sr-scale :linear 1 2))
  :design (:latin-hypercube :samples 24 :seed 16)
  :timeout 3600)
