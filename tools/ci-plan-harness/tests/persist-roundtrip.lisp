;;; persist-roundtrip.lisp — cross-process Tek9/LMDB persistence check.
(load "~/quicklisp/setup.lisp")

(defparameter *persist-root*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-directory-pathname
    (or *load-truename* #p"./tests/persist-roundtrip.lisp"))))

(asdf:load-asd (merge-pathnames "symbolic-ai-multi-objective.asd" *persist-root*))
(asdf:load-system "symbolic-ai-multi-objective" :verbose nil)

(in-package #:symbolic-ai-multi-objective)

(let* ((mode (uiop:getenv "PERSIST_MODE"))
       (path (uiop:getenv "PERSIST_PATH"))
       (workdir (uiop:getenv "PERSIST_WORKDIR")))
  (unless (and mode path)
    (error "PERSIST_MODE and PERSIST_PATH must be set."))
  (cond
    ((string= mode "write")
     (with-kb (kb path)
       (let ((count
               (kb-put-facts
                kb
                (list
                 (list "capability" "bash" '(:available 1))
                 (list "objective" "persist-hits"
                       '(:goal "persist" :metric "hits" :direction "maximize" :weight 1))
                 (list "policy" "persist-cap"
                       '(:goal "persist" :metric "cost" :kind "max" :limit 10
                         :reason "persist-cap"))
                 (list "plan" "persist-echo"
                       (list :goal "persist" :globs '("src/**")
                             :commands '("printf persist-ok")
                             :workdir workdir :cost 3 :enabled 1))
                 (list "plan" "persist-other"
                       (list :goal "persist" :globs '("docs/**")
                             :commands '("printf other")
                             :workdir workdir :cost 3 :enabled 1))))))
         (format t "PERSIST_WRITE ok facts=~D~%" count))))
    ((string= mode "read")
     (with-kb (kb path)
       (let* ((count (kb-count kb))
              (ids (kb-ids kb "plan" :slot :goal :value "persist"))
              (result (solve-kb kb '("src/app.lisp") :goal "persist"))
              (payload (select-plans-payload kb '("src/app.lisp") :goal "persist"))
              (plan (jget payload "typed_plan"))
              (run (execute-typed-plan kb plan
                                       :changed-files '("src/app.lisp")
                                       :execute t))
              (stdout (jget (first (jget (first (jget run "results")) "runs"))
                            "stdout")))
         (unless (and (= count 5)
                      (equal ids '("persist-echo" "persist-other"))
                      (= 1 (solve-result-eligible result))
                      (equal '("persist-echo")
                             (mapcar #'candidate-score-id
                                     (solve-result-ranked result)))
                      (jtrue-p (jget run "accepted"))
                      (jtrue-p (jget run "executed"))
                      (equal "persist-ok" stdout))
           (error "persistence read verification failed: count=~S ids=~S eligible=~S run=~S"
                  count ids (solve-result-eligible result) run))
         (format t "PERSIST_READ ok count=~D top=~A stdout=~A~%"
                 count
                 (candidate-score-id (first (solve-result-ranked result)))
                 stdout))))
    (t
     (error "Unknown PERSIST_MODE ~S" mode))))
