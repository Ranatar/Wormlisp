;;;; Первый уровень на агаре на наборах второй версии (план, этап 16): одна точка — базовые значения.
(sweep level1-agar-v2
  :base #p"configs/level1-agar-v2.sexp"
  :vary ((f-max-mid :list (6.7)))
  :design :grid
  :timeout 3600)
