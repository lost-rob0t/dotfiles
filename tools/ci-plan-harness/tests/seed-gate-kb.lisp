;;; seed-gate-kb.lisp — seed the MCP gate KB with deterministic plans.
(load "~/quicklisp/setup.lisp")

(defparameter *seed-root*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-directory-pathname (or *load-truename* #p"./tests/seed-gate-kb.lisp"))))

(asdf:load-asd (merge-pathnames "symbolic-ai-multi-objective.asd" *seed-root*))
(asdf:load-system "symbolic-ai-multi-objective" :verbose nil)

(in-package #:symbolic-ai-multi-objective)

(let* ((args (uiop:command-line-arguments))
       (kb-path (first args))
       (workdir (second args)))
  (unless (and kb-path workdir)
    (error "usage: seed-gate-kb.lisp KB_PATH WORKDIR"))
  (with-kb (kb kb-path)
    (let ((count
            (kb-put-facts
             kb
             (list
              (list "capability" "bash" '(:available 1))
              (list "capability" "python3" '(:available 1))
              (list "objective" "gate-hits"
                    '(:goal "gate" :metric "hits" :direction "maximize" :weight 0.5))
              (list "objective" "gate-cost"
                    '(:goal "gate" :metric "cost" :direction "minimize" :weight 0.5))
              (list "policy" "gate-budget"
                    '(:goal "gate" :metric "cost" :kind "max" :limit 100
                      :reason "gate-budget"))
              (list "plan" "gate-echo"
                    (list :goal "gate"
                          :globs (list (format nil "src/**"))
                          :commands (list "printf gate-ok")
                          :workdir workdir
                          :coverage 10 :cost 1 :enabled 1
                          :requires (list "bash")))
              (list "plan" "gate-disabled"
                    (list :goal "gate"
                          :globs (list (format nil "src/**"))
                          :commands (list "printf disabled")
                          :workdir workdir
                          :coverage 20 :cost 1 :enabled 0
                          :requires (list "bash")))
              (list "plan" "docs-check"
                    (list :goal "gate"
                          :globs (list (format nil "docs/**"))
                          :commands (list "printf docs-ok")
                          :workdir workdir
                          :coverage 5 :cost 1 :enabled 1
                          :requires (list "bash")))))))
      (format t "SEEDED ~D~%" count))))
