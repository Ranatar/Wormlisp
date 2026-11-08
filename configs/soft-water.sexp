;;;; Второй уровень на мягкой механике в воде (план, этап 16): EI 0,095.
(config soft-water
  :model worm-3d-proprio
  :params "water-v1"
  :dt 5d-4
  :duration 8
  :set ((bending-ei 0.095))
  :record (:frames-every 0.01)
  :metrics-from 3
  :timeout 3600)
