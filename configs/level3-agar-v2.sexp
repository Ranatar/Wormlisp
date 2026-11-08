;;;; Третий уровень на агаре на наборах второй версии (план, этап 16).
(config level3-agar-v2
  :model worm-3d-connectome
  :params "agar-v2"
  :dt 1d-3
  :duration 16
  :record (:frames-every 0.01)
  :metrics-from 5
  :timeout 3600)
