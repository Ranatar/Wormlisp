;;;; Второй уровень на мягкой механике на агаре (план, этап 16): EI 0,095,
;;;; C_n по Rabets 2014, C_t 18 — по доле скорости волны трека N2 (этап 16,
;;;; soft-agar-ct), прижим мениска и контакт варианта А.
(config soft-agar
  :model worm-3d-proprio
  :params "agar-a-v1"
  :dt 1d-3
  :duration 14
  :set ((bending-ei 0.095) (c-t 18) (c-n 280))
  :record (:frames-every 0.01)
  :metrics-from 5
  :timeout 3600)
