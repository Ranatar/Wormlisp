;;;; params/agar-v2.sexp — агар 1,7% на мягкой механике (base-v2): C_n — прямое
;;;; измерение Rabets 2014, C_t подобран по доле скорости волны живого червя
;;;; (трек N2, 0,64) на первом уровне с волной и изгибом трека (этап 16,
;;;; soft-agar-ct); прижим мениска и контакт — как в варианте А.

(params agar-v2 :extends base-v2
  (c-t   18      :uN*s/mm^2 :level :fit      :bounds (3.2 46)
         :source "доля скорости волны 0,64 трека N2 при κ·L 8 (этап 16); Rabets 2014: 46 при 100 мкм/с")
  (c-n   280     :uN*s/mm^2 :level :measured :source "Rabets 2014, agar 1.7%, 100 um/s")
  (contact t)
  (meniscus-force 400 :uN/mm :level :estimate :bounds (350 900) :source "Rabets 2014, agar 1.7%")
  (contact-stiffness 1e5 :uN/mm :level :numeric :source "проникновение под f_m меньше 1% радиуса")
  (gen-frequency  0.32  :Hz :level :measured :source "трек N2 на агаре (reference/schafer-n2-agar, этап 14)")
  (gen-wavelength 0.62  nil :level :measured :source "трек N2 на агаре (reference/schafer-n2-agar, этап 14)")
  (gen-ramp       2     :s  :level :numeric))
