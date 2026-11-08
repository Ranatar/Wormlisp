;;;; Третий уровень в воде на наборах второй версии (план, этап 16).
(config level3-water-v2
  :model worm-3d-connectome
  :params "water-v2"
  :dt 5d-4
  :duration 10
  :record (:frames-every 0.01)
  :metrics-from 2
  :timeout 3600)
