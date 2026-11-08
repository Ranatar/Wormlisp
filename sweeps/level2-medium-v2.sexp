;;;; Второй уровень на наборах второй версии от воды к агару (план, этап 16):
;;;; ось medium линейно ведёт C_t и C_n от water-v2 к сопротивлению agar-v2
;;;; (без прижима мениска — он включается только в самом agar-v2).
(sweep level2-medium-v2
  :base #p"configs/level2-water-v2.sexp"
  :vary ((medium :list (0 0.001 0.01 0.1 1)
                 :interpolate ((c-t 3.3e-3 18) (c-n 5.2e-3 280))))
  :design :grid
  :duration 10
  :timeout 3600)
