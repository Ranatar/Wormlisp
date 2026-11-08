;;;; Мягкая механика, первый уровень (план, этап 16): сила мышц при EI 0,095
;;;; по κ·L 2,9 в воде с волной Fang-Yen; агар по Rabets (C_t 46, C_n 280) с
;;;; волной трека N2.
(sweep soft-level1
  :base #p"configs/rhythm-water.sexp"
  :vary ((medium :list (0 1)
                 :interpolate ((c-t 3.3e-3 46) (c-n 5.2e-3 280) (gen-frequency 1.76 0.32) (gen-wavelength 1.54 0.62)))
         (bending-ei :list (0.095))
         (f-max-mid :list (6 7 8)))
  :design :grid
  :duration 12
  :timeout 3600)
