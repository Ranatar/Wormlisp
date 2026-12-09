;;;; Длина поля рецептора на мягкой механике в воде (план, этап 17): пара к
;;;; field-v2-agar.
(sweep field-v2-water
  :base #p"configs/level2-water-v2.sexp"
  :vary ((rf-length :list (0.35 0.4 0.45 0.5)))
  :design :grid
  :timeout 3600)
