;;;; Третий уровень на агаре на наборах второй версии (план, этап 16): усиление нервно-мышечного синапса вдвое (мышцы v2 слабее).
(sweep level3-agar-v2-nmj
  :base #p"configs/level3-agar-v2.sexp"
  :vary ((neuron-nmj-gain :list (6)))
  :design :grid
  :timeout 3600)
