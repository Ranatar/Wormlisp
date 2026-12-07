;;;; pages/showcase.sexp — прогоны витрины на GitHub Pages.
;;;;
;;;; Каждый прогон считается по своей конфигурации из configs/ под
;;;; идентификатором ID (каталог runs/<id>/) и попадает на страницу с
;;;; подписью TITLE. Первый прогон открывается по умолчанию.
;;;; Сборка — make pages, выкладка — make pages-publish (README, «Витрина
;;;; на GitHub Pages»).

(showcase
  (run "level2-agar-v2"  :config "configs/level2-agar-v2.sexp"
                         :title "Уровень 2 · проприоцепция · агар")
  (run "level2-water-v2" :config "configs/level2-water-v2.sexp"
                         :title "Уровень 2 · проприоцепция · вода")
  (run "level1-agar-v2"  :config "configs/level1-agar-v2.sexp"
                         :title "Уровень 1 · генератор ритма · агар")
  (run "level1-water-v2" :config "configs/level1-water-v2.sexp"
                         :title "Уровень 1 · генератор ритма · вода")
  (run "connectome-agar" :config "configs/connectome-agar.sexp"
                         :title "Уровень 3 · коннектом · агар (наборы v1)"))
