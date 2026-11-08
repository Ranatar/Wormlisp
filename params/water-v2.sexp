;;;; params/water-v2.sexp — вода на мягкой механике (base-v2); среда та же,
;;;; что water-v1.

(params water-v2 :extends base-v2
  (c-t   3.3e-3  :uN*s/mm^2 :level :estimate :source "Lighthill 1976 sec. 3.3, R=40um")
  (c-n   5.2e-3  :uN*s/mm^2 :level :estimate :source "Lighthill 1976 sec. 3.3, R=40um")
  (contact nil)
  (gen-frequency  1.76  :Hz :level :measured :source "Fang-Yen 2010, NGM buffer")
  (gen-wavelength 1.54  nil :level :measured :source "Fang-Yen 2010, NGM buffer")
  (gen-ramp       0.5   :s  :level :numeric))
