;;;; Первый уровень на агаре на наборах второй версии (план, этап 16).
(config level1-agar-v2
  :model worm-3d
  :params "agar-v2"
  :dt 1d-3
  :duration 20
  :record (:frames-every 0.04)
  :metrics-from 6
  :timeout 3600)
