;;;; Усиление рецептора при сильных мышцах (план, этап 17): F_max 18 мкН;
;;;; изгиб в воде должен ограничивать порог (переключение раньше предела
;;;; мышц), а на агаре — гашение по полю.
(sweep gain-v2-water
  :base #p"configs/level2-water-v2.sexp"
  :vary ((f-max-mid :list (18))
         (sr-scale :list (2 3 4.5)))
  :design :grid
  :timeout 3600)
