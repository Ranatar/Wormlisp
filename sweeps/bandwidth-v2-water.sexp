;;;; Полоса пропускания тела с мышцей на мягкой механике (план, этап 17):
;;;; первый уровень в воде, волна 1,5 L на 0,5 / 2 / 4 Гц при сильной мышце
;;;; (18 мкН). Варианты активации: как в базовом наборе (крутая — n 3,
;;;; σ 0,15) и ближе к линейной, как у мышцы Бойла (n 2, σ 0,5); τ_Ca 100 и
;;;; 200 мс. Тело Бойла на 2 и 4 Гц гнётся в 0,39 и 0,13 раза слабее, чем на
;;;; 0,5 Гц (этап 15).
(sweep bandwidth-v2-water
  :base #p"configs/level1-water-v2.sexp"
  :vary ((f-max-mid :list (18))
         (gen-wavelength :list (1.5))
         (gen-frequency :list (0.5 2 4))
         (activation :list (0 1) :interpolate ((hill-n 3 2) (syn-width 0.15 0.5)))
         (tau-ca :list (100 200)))
  :design :grid
  :duration 6
  :timeout 3600)
