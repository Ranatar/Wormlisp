;;;; Третий уровень в воде на наборах второй версии (план, этап 16): усиление нервно-мышечного синапса вдвое (мышцы v2 слабее).
(sweep level3-water-v2-nmj
  :base #p"configs/level3-water-v2.sexp"
  :vary ((neuron-nmj-gain :list (6)))
  :design :grid
  :timeout 3600)
