;;;; scripts/make-pages.lisp — витрина Wormlisp для GitHub Pages.
;;;;
;;;; GitHub Pages только раздаёт файлы: счёта, живого режима и списка
;;;; прогонов с сервера там нет. Витрина — это просмотрщик и записанные
;;;; заранее прогоны, которые он открывает по ?run=<id>. Скрипт делает две
;;;; вещи:
;;;;
;;;;   1. считает прогоны из pages/showcase.sexp, которых ещё нет в runs/
;;;;      (готовые, со статусом done, пропускаются; WORM_PAGES_FORCE=1 —
;;;;      считать заново). Каждый прогон — отдельный рабочий процесс SBCL,
;;;;      как в развёртках, с идентификатором из showcase.sexp вместо хэша;
;;;;      рабочих — по ядрам и памяти (WORM_PAGES_WORKERS — задать число);
;;;;   2. собирает каталог _site/: просмотрщик как index.html, lib/,
;;;;      selftest-data.js, каталоги прогонов (meta.json, frames.bin,
;;;;      metrics.csv) и runs/index.json — список прогонов с подписями.
;;;;      По этому файлу просмотрщик понимает, что сервера нет.
;;;;
;;;; Запуск из корня репозитория — make pages; выкладка в ветку gh-pages —
;;;; make pages-publish (scripts/publish-pages.sh).

(asdf:load-system "worm")

(defpackage #:worm.pages (:use #:cl))
(in-package #:worm.pages)

(defun root () (worm.core:project-root))
(defun path (relative) (merge-pathnames relative (root)))

(defun env-flag (name) (let ((v (uiop:getenv name))) (and v (string/= v "") (string/= v "0"))))

(defun load-showcase ()
  "Прогоны витрины: список plist (:id :config :title)."
  (let ((form (worm.batch::read-form (path "pages/showcase.sexp"))))
    (unless (and (consp form) (string= (symbol-name (first form)) "SHOWCASE"))
      (error "pages/showcase.sexp: ожидалась форма (showcase (run …) …)"))
    (loop for entry in (rest form)
          collect (destructuring-bind (run id &key config title) entry
                    (unless (string= (symbol-name run) "RUN")
                      (error "pages/showcase.sexp: ожидалась (run \"id\" :config … :title …), а не ~S" entry))
                    (unless (and (stringp id) (worm.server::safe-name-p id))
                      (error "pages/showcase.sexp: недопустимый идентификатор ~S" id))
                    (list :id id :config config :title (or title id))))))

(defun job-for (entry)
  "Задание рабочего по конфигурации прогона витрины — те же ключи, что у
задания развёртки (worm.batch::expand-sweep), но с постоянным идентификатором."
  (let ((c (worm.batch:load-config (getf entry :config))))
    (list :id (getf entry :id) :sweep "pages"
          :model (getf c :model) :params (getf c :params) :medium (getf c :medium) :rings (getf c :rings)
          :dt (getf c :dt) :neural-every (getf c :neural-every) :duration (getf c :duration)
          :set (getf c :set) :record (getf c :record) :metrics-from (getf c :metrics-from)
          :timeout (getf c :timeout) :point nil)))

(defun done-p (id) (equal (worm.batch:job-status id) "done"))

(defun record-runs (entries)
  (let* ((force (env-flag "WORM_PAGES_FORCE"))
         (todo (remove-if (lambda (e) (and (not force) (done-p (getf e :id)))) entries))
         (w (let ((v (uiop:getenv "WORM_PAGES_WORKERS")))
              (if (and v (string/= v "")) (parse-integer v) (worm.batch::auto-workers))))
         (active '()) (failed '()))
    (dolist (e (set-difference entries todo))
      (format t "~&~A: уже записан, пропускаю~%" (getf e :id)))
    (when todo
      (format t "~&Считаю ~D прогон(а/ов), рабочих: ~D~%" (length todo) w))
    (finish-output)
    (loop
      (loop while (and todo (< (length active) w))
            do (let* ((job (job-for (pop todo)))
                      (job-path (worm.batch::write-job job))
                      (out (make-pathname :type "out" :defaults job-path)))
                 (format t "~&~A: начат~%" (getf job :id)) (finish-output)
                 (push (list job (get-internal-real-time)
                             (uiop:launch-program (worm.batch::worker-command job-path)
                                                  :output out :error-output :output
                                                  :if-output-exists :supersede))
                       active)))
      (when (null active) (return))
      (sleep 1)
      (dolist (slot (copy-list active))
        (destructuring-bind (job started process) slot
          (unless (uiop:process-alive-p process)
            (setf active (remove slot active))
            (let ((id (getf job :id))
                  (s (/ (- (get-internal-real-time) started) internal-time-units-per-second)))
              (if (done-p id)
                  (format t "~&~A: готов за ~D с~%" id (round s))
                  (progn (push id failed)
                         (format t "~&~A: СБОЙ — см. runs/~A/log.txt и jobs/pages/~A.out~%" id id id))))
            (finish-output)))))
    failed))

(defun copy (from to)
  (ensure-directories-exist to)
  (uiop:copy-file from to))

(defun assemble (entries)
  (let ((site (path "_site/")))
    (uiop:delete-directory-tree site :validate t :if-does-not-exist :ignore)
    (copy (path "viewer/worm-viewer.html") (merge-pathnames "index.html" site))
    (copy (path "viewer/selftest-data.js") (merge-pathnames "selftest-data.js" site))
    (dolist (f (directory (path "viewer/lib/*.*")))
      (copy f (merge-pathnames (concatenate 'string "lib/" (file-namestring f)) site)))
    ;; Без .nojekyll GitHub Pages прогоняет сайт через Jekyll.
    (with-open-file (out (merge-pathnames ".nojekyll" site) :direction :output :if-exists :supersede))
    (let ((index '()) (bytes 0))
      (dolist (e entries)
        (let* ((id (getf e :id))
               (dir (worm.batch:run-directory id)))
          (when (done-p id)
            (dolist (name '("meta.json" "frames.bin" "metrics.csv"))
              (let ((from (merge-pathnames name dir)))
                (when (probe-file from)
                  (let ((to (merge-pathnames (format nil "runs/~A/~A" id name) site)))
                    (copy from to)
                    (incf bytes (with-open-file (in to :element-type '(unsigned-byte 8)) (file-length in)))))))
            (let ((h (worm.server::run-entry id dir nil)))
              (setf (gethash "title" h) (getf e :title)
                    ;; набор параметров конфигурации, а не производный набор задания
                    (gethash "params" h) (getf (worm.batch:load-config (getf e :config)) :params))
              (remhash "live" h)
              (push h index)))))
      (setf index (nreverse index))
      (worm.io:write-json-file (merge-pathnames "runs/index.json" site)
                               (worm.io:json-object "static" t
                                                    "default" (if index (gethash "id" (first index)) 'null)
                                                    "revision" (or (ignore-errors (worm.core:git-revision)) 'null)
                                                    "runs" (coerce index 'vector)))
      (format t "~&_site/: ~D прогон(а/ов), ~,1F МБ данных прогонов~%" (length index) (/ bytes 1048576d0)))))

(let* ((entries (load-showcase))
       (failed (record-runs entries)))
  (assemble entries)
  (when failed
    (format t "~&Не записаны: ~{~A~^, ~}~%" failed)
    (finish-output)
    (sb-ext:exit :code 1 :abort t)))
