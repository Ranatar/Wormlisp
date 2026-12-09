;;;; Второй уровень с медленной почти линейной активацией мышцы (план, этап
;;;; 17): n 2, σ 0,5, τ_Ca 200 мс — на первом уровне такая мышца гасит
;;;; быстрые изгибы, как мышца Бойла (bandwidth-v2-water); сила 18 и 26 мкН,
;;;; сглаживание рецептора 200 и 50 мс.
(sweep slowact-v2-water
  :base #p"configs/level2-water-v2.sexp"
  :vary ((hill-n :list (2))
         (syn-width :list (0.5))
         (tau-ca :list (200))
         (f-max-mid :list (18 26))
         (sr-filter :list (200 50)))
  :design :grid
  :timeout 3600)
