;;;; Второй уровень в воде на наборах второй версии (план, этап 16): одна точка — базовые значения.
(sweep level2-water-v2
  :base #p"configs/level2-water-v2.sexp"
  :vary ((f-max-mid :list (6.7)))
  :design :grid
  :timeout 3600)
