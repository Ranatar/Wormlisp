;;;; Второй уровень в воде на наборах второй версии (план, этап 16).
(config level2-water-v2
  :model worm-3d-proprio
  :params "water-v2"
  :dt 5d-4
  :duration 8
  :record (:frames-every 0.01)
  :metrics-from 3
  :timeout 3600)
