;;; run-tests.lisp — real test gates for the symbolic-ai-multi-objective CI
;;; plan harness (LISA + Tek9 + prolog-rlm typed plans).

(load "~/quicklisp/setup.lisp")

(defparameter *tests-root*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-directory-pathname (or *load-truename* #p"./tests/run-tests.lisp"))))

(asdf:load-asd (merge-pathnames "symbolic-ai-multi-objective.asd" *tests-root*))
(asdf:load-system "symbolic-ai-multi-objective" :verbose nil)
(load (merge-pathnames "tests/harness.lisp" *tests-root*))
(load (merge-pathnames "fixtures/dotfiles-ci-plans.lisp" *tests-root*))

(in-package #:symbolic-ai-multi-objective)

;;; ---------------------------------------------------------------------------
;;; Group 1: glob matching used by LISA rule tests
;;; ---------------------------------------------------------------------------

(defun test-glob-matcher ()
  (check-true "glob: nix/** matches nested path"
              (lisa-user::mo-glob-match "nix/**" "nix/home-manager/mods/foo.nix"))
  (check-true "glob: nix/** matches direct child"
              (lisa-user::mo-glob-match "nix/**" "nix/flake.nix"))
  (check-false "glob: nix/** rejects other roots"
               (lisa-user::mo-glob-match "nix/**" "docs/foo.nix"))
  (check-true "glob: **/*.el matches nested elisp"
              (lisa-user::mo-glob-match "**/*.el" "lisp/wiki/kb-roam.el"))
  (check-true "glob: **/*.el matches top-level elisp"
              (lisa-user::mo-glob-match "**/*.el" "foo.el"))
  (check-true "glob: single-star path filter"
              (lisa-user::mo-glob-match ".github/workflows/*.yml"
                                        ".github/workflows/nix.yml"))
  (check-false "glob: single-star does not cross slash"
               (lisa-user::mo-glob-match ".github/workflows/*.yml"
                                         ".github/workflows/sub/nix.yml"))
  (check-true "glob: ? single character"
              (lisa-user::mo-glob-match "tests/t?st.py" "tests/test.py"))
  (check-false "glob: literal mismatch"
               (lisa-user::mo-glob-match "README.org" "docs/README.org")))

;;; ---------------------------------------------------------------------------
;;; Group 2: Tek9 (LMDB) KB CRUD, indexes, counts
;;; ---------------------------------------------------------------------------

(defun test-kb-crud ()
  (with-test-kb (kb "crud")
    (kb-put-fact kb "plan" "p1"
                 '(:goal "ci" :globs ("src/**") :command "echo p1"
                   :cost 10 :enabled 1))
    (let ((fact (kb-get-fact kb "plan" "p1")))
      (check-true "kb: put/get returns fact" fact)
      (check-equal "kb: template preserved" "plan" (kb-fact-template fact))
      (check-equal "kb: id preserved" "p1" (kb-fact-id fact))
      (check-equal "kb: slot value preserved" 10 (kb-fact-slot fact :cost))
      (check-equal "kb: list slot preserved" '("src/**") (kb-fact-slot fact :globs)))
    (check-equal "kb: total count 1" 1 (kb-count kb))
    (check-equal "kb: plan count 1" 1 (kb-count kb "plan"))
    (check-equal "kb: unknown template count 0" 0 (kb-count kb "nope"))
    (check-equal "kb: template ids" '("p1") (kb-ids kb "plan"))
    (check-equal "kb: slot index query id" '("p1")
                 (kb-ids kb "plan" :slot :goal :value "ci"))
    (check-equal "kb: slot index query fact" '("p1")
                 (mapcar #'kb-fact-id
                         (kb-query kb "plan" :slot :goal :value "ci")))
    (check-equal "kb: slot index miss" nil
                 (kb-ids kb "plan" :slot :goal :value "other"))
    (kb-put-fact kb "plan" "p1"
                 '(:goal "ci" :globs ("src/**") :command "echo p1-v2"
                   :cost 25 :enabled 1))
    (check-equal "kb: update keeps total count 1" 1 (kb-count kb))
    (check-equal "kb: update keeps plan count 1" 1 (kb-count kb "plan"))
    (check-equal "kb: update value" 25 (kb-fact-slot (kb-get-fact kb "plan" "p1") :cost))
    (check-equal "kb: old index removed" nil
                 (kb-ids kb "plan" :slot :cost :value 10))
    (check-equal "kb: new index present" '("p1")
                 (kb-ids kb "plan" :slot :cost :value 25))
    (kb-put-fact kb "plan" "p2"
                 '(:goal "docs" :globs ("docs/**") :command "echo p2"
                   :cost 5 :enabled 1))
    (check-equal "kb: total count 2" 2 (kb-count kb))
    (check-equal "kb: ordered ids" '("p1" "p2") (kb-ids kb "plan"))
    (check-true "kb: exists true" (kb-fact-exists-p kb "plan" "p1"))
    (check-true "kb: delete existing returns true" (kb-delete-fact kb "plan" "p1"))
    (check-false "kb: delete missing returns false" (kb-delete-fact kb "plan" "p1"))
    (check-equal "kb: total after delete 1" 1 (kb-count kb))
    (check-equal "kb: plan after delete 1" 1 (kb-count kb "plan"))
    (check-false "kb: deleted fact gone" (kb-get-fact kb "plan" "p1"))
    (check-equal "kb: deleted slot index gone" nil
                 (kb-ids kb "plan" :slot :goal :value "ci"))))

;;; ---------------------------------------------------------------------------
;;; Group 3: persistence across close/reopen in one process
;;; ---------------------------------------------------------------------------

(defun test-kb-persistence ()
  (let* ((dir (merge-pathnames "persist/"
                               (uiop:ensure-directory-pathname *tmp-root*))))
    (ensure-directories-exist dir)
    (unwind-protect
         (progn
           (with-kb (kb dir)
             (kb-put-facts
              kb
              (list (list "plan" "p1" '(:goal "ci" :command "echo p1"
                                        :cost 10 :enabled 1))
                    (list "objective" "o1" '(:metric "hits" :direction "maximize"
                                             :weight 1 :goal "ci")))))
           (check-true "persist: raw LMDB file exists"
                       (probe-file (merge-pathnames "data.mdb" dir)))
           (with-kb (kb dir)
             (check-equal "persist: total count after reopen" 2 (kb-count kb))
             (check-equal "persist: template count after reopen" 1
                          (kb-count kb "plan"))
             (check-equal "persist: indexed query after reopen" '("p1")
                          (kb-ids kb "plan" :slot :goal :value "ci"))
             (check-equal "persist: value after reopen" 10
                          (kb-fact-slot (kb-get-fact kb "plan" "p1") :cost))))
      (ignore-errors
        (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))))

;;; ---------------------------------------------------------------------------
;;; Group 4: LISA veto rules (disabled, capabilities, policy max/min, no match)
;;; ---------------------------------------------------------------------------

(defun test-lisa-policy-capability ()
  (with-test-kb (kb "lisa-rules")
    (kb-put-facts
     kb
     (list
      (list "objective" "obj-hits" '(:metric "hits" :direction "maximize" :weight 1))
      (list "policy" "pol-cost" '(:metric "cost" :kind "max" :limit 50 :reason "budget"))
      (list "policy" "pol-cov" '(:metric "coverage" :kind "min" :limit 40
                                 :reason "coverage-floor"))
      (list "capability" "sbcl" '(:available 1))
      (list "plan" "ok" '(:globs ("src/**") :command "echo ok" :cost 20
                          :coverage 60 :enabled 1 :requires ("sbcl")))
      (list "plan" "disabled" '(:globs ("src/**") :command "echo no" :cost 20
                               :coverage 60 :enabled 0 :requires ("sbcl")))
      (list "plan" "missing-cap" '(:globs ("src/**") :command "echo no" :cost 20
                                   :coverage 60 :enabled 1 :requires ("nonexistent")))
      (list "plan" "over-cost" '(:globs ("src/**") :command "echo no" :cost 80
                                 :coverage 60 :enabled 1 :requires ("sbcl")))
      (list "plan" "under-cov" '(:globs ("src/**") :command "echo no" :cost 20
                                 :coverage 10 :enabled 1 :requires ("sbcl")))
      (list "plan" "both" '(:globs ("src/**") :command "echo no" :cost 80
                            :coverage 10 :enabled 1 :requires ("sbcl")))
      (list "plan" "unmatched" '(:globs ("docs/**") :command "echo no" :cost 20
                                 :coverage 60 :enabled 1 :requires ("sbcl")))))
    (let* ((result (solve-kb kb '("src/a.txt")))
           (vetoes (solve-result-vetoes result)))
      (labels ((vetoes-for (id)
                 (remove-if-not (lambda (v) (string= (veto-record-id v) id))
                                vetoes))
               (has-rule-p (id rule)
                 (not (null (find rule (vetoes-for id)
                                  :key #'veto-record-rule :test #'string=))))
               (has-reason-p (id pattern)
                 (not (null (find pattern (vetoes-for id)
                                  :key #'veto-record-reason
                                  :test (lambda (p r) (search p r)))))))
        (check-equal "lisa: evaluated all 7 plans" 7 (solve-result-evaluated result))
        (check-equal "lisa: one eligible plan" 1 (solve-result-eligible result))
        (check-equal "lisa: vetoed count 6" 6 (solve-result-vetoed result))
        (check-equal "lisa: eligible ranked id" '("ok")
                     (mapcar #'candidate-score-id (solve-result-ranked result)))
        (check-equal "lisa: matches record every enabled matched plan"
                     '(("both" "src/a.txt")
                       ("missing-cap" "src/a.txt")
                       ("ok" "src/a.txt")
                       ("over-cost" "src/a.txt")
                       ("under-cov" "src/a.txt"))
                     (solve-result-matches result))
        (check-true "lisa: disabled rule fired"
                    (has-rule-p "disabled" "ci-reject-disabled"))
        (check-true "lisa: missing capability rule fired"
                    (has-rule-p "missing-cap" "ci-reject-missing-capability"))
        (check-true "lisa: missing capability reason"
                    (has-reason-p "missing-cap" "missing-capability:nonexistent"))
        (check-true "lisa: policy max rule fired"
                    (has-rule-p "over-cost" "ci-reject-policy-max"))
        (check-true "lisa: policy max reason"
                    (has-reason-p "over-cost" "budget:80>50"))
        (check-true "lisa: policy min rule fired"
                    (has-rule-p "under-cov" "ci-reject-policy-min"))
        (check-true "lisa: policy min reason"
                    (has-reason-p "under-cov" "coverage-floor:10<40"))
        (check-equal "lisa: both policies veto twice" 2 (length (vetoes-for "both")))
        (check-true "lisa: unmatched plan filtered"
                    (has-rule-p "unmatched" "engine-match-filter"))
        (check-equal "lisa: vetoes are deduplicated"
                     (length vetoes)
                     (length (remove-duplicates
                              (mapcar (lambda (v)
                                        (list (veto-record-id v)
                                              (veto-record-reason v)
                                              (veto-record-rule v)))
                                      vetoes)
                              :test #'equal)))))))

;;; ---------------------------------------------------------------------------
;;; Group 5: multi-objective weighted scoring + Pareto frontier
;;; ---------------------------------------------------------------------------

(defun candidate-by-id (result id)
  (find id (solve-result-ranked result)
        :key #'candidate-score-id :test #'string=))

(defun test-multi-objective-pareto ()
  (with-test-kb (kb "pareto")
    (kb-put-facts
     kb
     (list
      (list "objective" "o-cov" '(:metric "coverage" :direction "maximize" :weight 0.5))
      (list "objective" "o-cost" '(:metric "cost" :direction "minimize" :weight 0.3))
      (list "objective" "o-risk" '(:metric "risk" :direction "minimize" :weight 0.2))
      (list "plan" "A" '(:globs ("src/**") :command "echo A" :coverage 100 :cost 100 :risk 1))
      (list "plan" "B" '(:globs ("src/**") :command "echo B" :coverage 50 :cost 10 :risk 2))
      (list "plan" "C" '(:globs ("src/**") :command "echo C" :coverage 50 :cost 100 :risk 5))
      (list "plan" "D" '(:globs ("src/**") :command "echo D" :coverage 100 :cost 100 :risk 1))))
    (let* ((result (solve-kb kb '("src/x")))
           (a (candidate-by-id result "A"))
           (b (candidate-by-id result "B"))
           (c (candidate-by-id result "C"))
           (d (candidate-by-id result "D")))
      (check-equal "pareto: eligible 4" 4 (solve-result-eligible result))
      (check-near "pareto: A weighted score 0.7" 0.7d0
                  (candidate-score-weighted-score a))
      (check-near "pareto: B weighted score 0.45" 0.45d0
                  (candidate-score-weighted-score b))
      (check-near "pareto: C weighted score 0.0" 0.0d0
                  (candidate-score-weighted-score c))
      (check-near "pareto: D weighted score 0.7" 0.7d0
                  (candidate-score-weighted-score d))
      (check-near "pareto: A coverage utility 1" 1.0d0
                  (candidate-score-utility-value a "coverage"))
      (check-near "pareto: A cost utility 0" 0.0d0
                  (candidate-score-utility-value a "cost"))
      (check-near "pareto: A risk utility 1" 1.0d0
                  (candidate-score-utility-value a "risk"))
      (check-near "pareto: B risk utility 0.75" 0.75d0
                  (candidate-score-utility-value b "risk"))
      (check-true "pareto: A is Pareto optimal" (candidate-score-pareto-p a))
      (check-true "pareto: B is Pareto optimal" (candidate-score-pareto-p b))
      (check-true "pareto: D ties A and is Pareto optimal"
                  (candidate-score-pareto-p d))
      (check-false "pareto: C is dominated" (candidate-score-pareto-p c))
      (check-equal "pareto: frontier sorted A D B"
                   '("A" "D" "B")
                   (mapcar #'candidate-score-id (solve-result-frontier result)))
      (check-equal "pareto: ranked sorted A D B C"
                   '("A" "D" "B" "C")
                   (mapcar #'candidate-score-id (solve-result-ranked result))))))

;;; ---------------------------------------------------------------------------
;;; Group 6: hits metric from LISA file matches drives objective scores
;;; ---------------------------------------------------------------------------

(defun test-hits-metric ()
  (with-test-kb (kb "hits")
    (kb-put-facts
     kb
     (list
      (list "objective" "o-hits" '(:metric "hits" :direction "maximize" :weight 1))
      (list "plan" "one" '(:globs ("src/**") :command "echo one" :coverage 99))
      (list "plan" "two" '(:globs ("src/**" "docs/**") :command "echo two" :coverage 1))))
    (let* ((result (solve-kb kb '("src/a" "docs/b")))
           (one (candidate-by-id result "one"))
           (two (candidate-by-id result "two")))
      (check-equal "hits: one matched file" 1
                   (candidate-score-metric one "hits"))
      (check-equal "hits: two matched files" 2
                   (candidate-score-metric two "hits"))
      (check-near "hits: one normalized score 0" 0.0d0
                  (candidate-score-weighted-score one))
      (check-near "hits: two normalized score 1" 1.0d0
                  (candidate-score-weighted-score two))
      (check-true "hits: two is Pareto optimal" (candidate-score-pareto-p two))
      (check-false "hits: one is dominated" (candidate-score-pareto-p one))
      (check-equal "hits: matches map sorted" '(("one" "src/a") ("two" "docs/b" "src/a"))
                   (solve-result-matches result)))))

;;; ---------------------------------------------------------------------------
;;; Group 7: missing metrics + batch streaming determinism
;;; ---------------------------------------------------------------------------

(defun test-missing-metric-and-batch-streaming ()
  (with-test-kb (kb "batch")
    (let ((specs
            (list
             (list "objective" "o-risk" '(:metric "risk" :direction "maximize" :weight 1))
             (list "plan" "good" '(:globs ("src/**") :command "echo good" :risk 5))
             (list "plan" "missing" '(:globs ("src/**") :command "echo missing"))))
            (i 0))
      (loop for i from 1 to 10
            do (push (list "plan" (format nil "p~2,'0D" i)
                           (list :globs '("src/**") :command "echo p"
                                 :risk i))
                     specs))
      (kb-put-facts kb specs)
      (let ((result (solve-kb kb '("src/x") :batch-size 3)))
        (check-true "batch: missing metric veto"
                    (not (null (find "missing-metric:risk"
                                     (solve-result-vetoes result)
                                     :key #'veto-record-reason :test #'string=))))
        (check-true "batch: engine validation rule"
                    (not (null (find "engine-metric-validation"
                                     (solve-result-vetoes result)
                                     :key #'veto-record-rule :test #'string=))))
        (check-equal "batch: evaluated 12" 12 (solve-result-evaluated result))
        (check-equal "batch: eligible 11" 11 (solve-result-eligible result))
        (check-equal "batch: 4 batches for 12 at size 3" 4
                     (solve-result-batches result))
        (check-equal "batch: top plan p10" "p10"
                     (candidate-score-id (first (solve-result-ranked result)))))
      (let* ((r1 (solve-kb kb '("src/x") :batch-size 3))
             (r2 (solve-kb kb '("src/x") :batch-size 3))
             (r3 (solve-kb kb '("src/x") :batch-size 20)))
        (check-equal "batch: deterministic ranked ids"
                     (mapcar #'candidate-score-id (solve-result-ranked r1))
                     (mapcar #'candidate-score-id (solve-result-ranked r2)))
        (check-equal "batch: deterministic scores"
                     (mapcar #'candidate-score-weighted-score (solve-result-ranked r1))
                     (mapcar #'candidate-score-weighted-score (solve-result-ranked r2)))
        (check-equal "batch: single batch count" 1 (solve-result-batches r3))
        (check-equal "batch: same ranking across batch sizes"
                     (mapcar #'candidate-score-id (solve-result-ranked r1))
                     (mapcar #'candidate-score-id (solve-result-ranked r3)))))))

;;; ---------------------------------------------------------------------------
;;; Group 8: goal filtering for objectives, policies, and plans
;;; ---------------------------------------------------------------------------

(defun test-goal-filtering ()
  (with-test-kb (kb "goals")
    (kb-put-facts
     kb
     (list
      (list "objective" "obj-global" '(:metric "hits" :direction "maximize" :weight 1))
      (list "objective" "obj-ci" '(:goal "ci" :metric "cost" :direction "minimize" :weight 1))
      (list "objective" "obj-docs" '(:goal "docs" :metric "cost" :direction "minimize" :weight 1))
      (list "policy" "pol-global" '(:metric "cost" :kind "max" :limit 100 :reason "global-cap"))
      (list "policy" "pol-docs" '(:goal "docs" :metric "cost" :kind "max" :limit 50
                                  :reason "docs-cap"))
      (list "plan" "ci-ok" '(:goal "ci" :globs ("src/**") :command "echo ci-ok" :cost 20))
      (list "plan" "ci-expensive" '(:goal "ci" :globs ("src/**") :command "echo ci-exp"
                                    :cost 200))
      (list "plan" "docs-ok" '(:goal "docs" :globs ("src/**") :command "echo docs-ok"
                               :cost 40))
      (list "plan" "docs-expensive" '(:goal "docs" :globs ("src/**") :command "echo docs-exp"
                                      :cost 80))))
    (let ((ci (solve-kb kb '("src/x") :goal "ci"))
          (docs (solve-kb kb '("src/x") :goal "docs")))
      (check-equal "goals: ci objective count 2" 2 (length (solve-result-objectives ci)))
      (check-equal "goals: ci objective ids"
                   '("obj-ci" "obj-global")
                   (mapcar #'objective-id (solve-result-objectives ci)))
      (check-equal "goals: ci evaluated 2" 2 (solve-result-evaluated ci))
      (check-equal "goals: ci eligible 1" 1 (solve-result-eligible ci))
      (check-equal "goals: ci winner" '("ci-ok")
                   (mapcar #'candidate-score-id (solve-result-ranked ci)))
      (check-equal "goals: docs objective ids"
                   '("obj-docs" "obj-global")
                   (mapcar #'objective-id (solve-result-objectives docs)))
      (check-equal "goals: docs evaluated 2" 2 (solve-result-evaluated docs))
      (check-equal "goals: docs eligible 1" 1 (solve-result-eligible docs))
      (check-equal "goals: docs winner" '("docs-ok")
                   (mapcar #'candidate-score-id (solve-result-ranked docs)))
      (check-true "goals: docs policy veto on expensive"
                  (not (null (find "docs-cap:80>50"
                                   (solve-result-vetoes docs)
                                   :key #'veto-record-reason :test #'string=))))
      (check-equal "goals: matches include matched vetoed plans"
                   '(("docs-expensive" "src/x") ("docs-ok" "src/x"))
                   (solve-result-matches docs)))))

;;; ---------------------------------------------------------------------------
;;; Group 9: dotfiles fixture end-to-end + typed plan + dry-run
;;; ---------------------------------------------------------------------------

(defun test-dotfiles-fixture-e2e ()
  (with-test-kb (kb "dotfiles")
    (seed-dotfiles-catalog kb)
    (let* ((changed '("nix/home-manager/mods/llm.nix"
                      "tests/starintel-llm-harness.py"
                      "flake.nix"))
           (result (solve-kb kb changed :goal "dotfiles"))
           (payload (select-plans-payload kb changed :goal "dotfiles"))
           (frontier (mapcar #'candidate-score-id (solve-result-frontier result))))
      (check-equal "fixture: evaluated 9 plans" 9 (solve-result-evaluated result))
      (check-equal "fixture: eligible 3 plans" 3 (solve-result-eligible result))
      (check-true "fixture: frontier contains llm-log-qtile"
                  (member "llm-log-qtile" frontier :test #'string=))
      (check-true "fixture: frontier contains nix"
                  (member "nix" frontier :test #'string=))
      (check-true "fixture: typed plan built and valid"
                  (jtrue-p (jget payload "typed_plan_valid")))
      (let ((plan (jget payload "typed_plan")))
        (check-true "fixture: typed plan has steps" (listp (jget plan "steps")))
        (let ((run (execute-typed-plan kb plan :changed-files changed :execute nil)))
          (check-true "fixture: dry-run accepted" (jtrue-p (jget run "accepted")))
          (check-false "fixture: dry-run not executed" (jtrue-p (jget run "executed")))
          (check-true "fixture: dry-run returns results"
                      (listp (jget run "results"))))))))

;;; ---------------------------------------------------------------------------
;;; Group 10: prolog-rlm custom harness, typed plan validation, execution gate
;;; ---------------------------------------------------------------------------

(defun test-prolog-harness-and-typed-plans ()
  (let ((project-kb (harness-project-kb)))
    (check-equal "harness: project kb project"
                 "ci_plan_harness" (jget (jget project-kb "snapshot") "project"))
    (check-equal "harness: project kb coherence"
                 "coherent" (jget (jget project-kb "snapshot") "coherence"))
    (check-equal "harness: facts count 19"
                 19 (length (jget project-kb "facts")))
    (check-true "harness: tool fact present"
                (not (null (member "typed_plan_tool(ci_run_plan)"
                                   (jget project-kb "facts") :test #'string=)))))
  (let* ((valid-plan (jobj
                      "steps" (list (jobj "op" "tool" "name" "ci_run_plan"
                                          "args" (jobj "plan" "demo") "bind" "p0")
                                    (jobj "op" "final"
                                          "value" (jobj "selected_plans" (list "demo"))))))
         (valid (harness-validate-plan valid-plan))
         (invalid (harness-validate-plan
                   (jobj "steps" (list (jobj "op" "tool" "name" "rm_rf"
                                             "args" (jobj) "bind" "p0")))))
         (bad-text (harness-validate-plan "{not json"))
         (unknown-json (harness-validate-plan
                        (jobj "steps" (list (jobj "op" "final"
                                                  "value" "x"))))))
    (check-true "harness: valid typed plan accepted" (jtrue-p (jget valid "valid")))
    (check-equal "harness: valid plan estimate steps 2"
                 2 (jget (jget valid "estimate") "steps"))
    (check-false "harness: unknown tool rejected" (jtrue-p (jget invalid "valid")))
    (check-true "harness: rejection carries error" (stringp (jget invalid "error")))
    (check-false "harness: malformed plan text rejected" (jtrue-p (jget bad-text "valid")))
    (check-true "harness: final-only plan structurally parses/validates?"
                (jtrue-p (jget unknown-json "valid")))
    (let ((built (harness-build-plan '("alpha" "beta") '("src/x"))))
      (check-true "harness: build-plan valid" (jtrue-p (jget built "valid")))
      (check-equal "harness: built plan steps 3"
                   3 (length (jget (jget built "plan") "steps")))))
  (let* ((workdir (merge-pathnames "execute/" (uiop:ensure-directory-pathname *tmp-root*)))
         (dir (merge-pathnames "execute-kb/" (uiop:ensure-directory-pathname *tmp-root*)))
         (changed '("src/x")))
    (ensure-directories-exist workdir)
    (ensure-directories-exist dir)
    (unwind-protect
         (with-kb (kb dir)
           (kb-put-facts
            kb
            (list
             (list "objective" "o-hits" '(:metric "hits" :direction "maximize" :weight 1))
             (list "plan" "echo-plan"
                   (list :globs '("src/**")
                         :commands (list "printf harness-exec-ok")
                         :workdir (namestring workdir)
                         :coverage 10))
             (list "plan" "other-plan"
                   (list :globs '("docs/**")
                         :commands (list "printf wrong")
                         :workdir (namestring workdir)
                         :coverage 10))))
           (let* ((payload (select-plans-payload kb changed))
                  (plan (jget payload "typed_plan")))
             (check-true "execute: selection plan valid"
                         (jtrue-p (jget payload "typed_plan_valid")))
             (let ((run (execute-typed-plan kb plan :changed-files changed :execute t)))
               (check-true "execute: accepted"
                           (jtrue-p (jget run "accepted")))
               (check-true "execute: executed"
                           (jtrue-p (jget run "executed")))
               (let* ((results (jget run "results"))
                      (first-result (first results))
                      (runs (jget first-result "runs"))
                      (run0 (first runs)))
                 (check-equal "execute: one plan result" 1 (length results))
                 (check-equal "execute: command status 0" 0 (jget run0 "status"))
                 (check-equal "execute: stdout captured" "harness-exec-ok"
                              (jget run0 "stdout"))))
             (let ((tampered (jobj
                              "steps" (list
                                       (jobj "op" "tool" "name" "ci_run_plan"
                                             "args" (jobj "plan" "other-plan") "bind" "p0")
                                       (jobj "op" "final"
                                             "value" (jobj "selected_plans"
                                                           (list "other-plan")))))))
               (let ((run (execute-typed-plan kb tampered :changed-files changed :execute t)))
                 (check-true "execute: tampered plan structurally valid"
                             (jtrue-p (jget run "valid")))
                 (check-false "execute: ineligible plan refused"
                              (jtrue-p (jget run "accepted")))
                 (check-true "execute: refusal explains ineligible id"
                             (search "not eligible" (jget run "error")))))))
      (ignore-errors
        (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))
      (ignore-errors
        (uiop:delete-directory-tree workdir :validate t :if-does-not-exist :ignore)))))

;;; ---------------------------------------------------------------------------
;;; Group 11: large KB (100k facts) via Tek9/LMDB indexes and bounded LISA batches
;;; ---------------------------------------------------------------------------

(defun test-kb-large-lmdb-index ()
  (with-test-kb (kb "large")
    (let* ((start (get-internal-real-time))
           (specs nil)
           (target-plans 50)
           (archive-plans 50000)
           (noise-facts 50000)
           (i 0))
      (loop for i from 1 to noise-facts
            do (push (list "noise" (format nil "n~6,'0D" i)
                           (list :blob (format nil "noise-~D" i)))
                     specs))
      (loop for i from 1 to archive-plans
            do (push (list "plan" (format nil "a~6,'0D" i)
                           (list :goal "archive"
                                 :globs '("archive/**")
                                 :command "echo archive"
                                 :cost (mod i 500)
                                 :coverage (mod i 100)
                                 :enabled 1))
                     specs))
      (loop for i from 1 to target-plans
            do (push (list "plan" (format nil "k~3,'0D" i)
                           (list :goal "large"
                                 :globs (list (format nil "src/**"))
                                 :command "echo target"
                                 :cost (+ 10 i)
                                 :coverage (+ 50 (mod i 50))
                                 :enabled 1))
                     specs))
      (push (list "objective" "large-hits"
                  '(:goal "large" :metric "hits" :direction "maximize" :weight 0.5))
            specs)
      (push (list "objective" "large-cost"
                  '(:goal "large" :metric "cost" :direction "minimize" :weight 0.5))
            specs)
      (push (list "policy" "large-budget"
                  '(:goal "large" :metric "cost" :kind "max" :limit 500 :reason "budget"))
            specs)
      (kb-put-facts kb specs)
      (let ((elapsed (/ (float (- (get-internal-real-time) start))
                        internal-time-units-per-second)))
        (format t "INFO  large-kb insert seconds=~,2F facts=~D~%" elapsed (length specs))
        (check-true "large: insert under 60s" (< elapsed 60.0)))
      (check-equal "large: total count"
                   (+ noise-facts archive-plans target-plans 3)
                   (kb-count kb))
      (check-equal "large: plan count"
                   (+ archive-plans target-plans)
                   (kb-count kb "plan"))
      (check-equal "large: indexed target query returns 50"
                   target-plans
                   (length (kb-query kb "plan" :slot :goal :value "large"
                                     :limit 100)))
      (check-equal "large: archive offset page returns 10"
                   10 (length (kb-query kb "plan" :slot :goal :value "archive"
                                        :offset 10 :limit 10)))
      (let* ((sel-start (get-internal-real-time))
             (result (solve-kb kb '("src/foo.lisp") :goal "large" :batch-size 20))
             (sel-elapsed (/ (float (- (get-internal-real-time) sel-start))
                             internal-time-units-per-second)))
        (format t "INFO  large-kb select seconds=~,2F evaluated=~D~%"
                sel-elapsed (solve-result-evaluated result))
        (check-equal "large: solver evaluates only indexed goal plans"
                     50 (solve-result-evaluated result))
        (check-equal "large: solver batches at 20"
                     3 (solve-result-batches result))
        (check-equal "large: all target plans eligible"
                     50 (solve-result-eligible result))
        (check-equal "large: ranked length 50"
                     50 (length (solve-result-ranked result)))
        (check-true "large: frontier non-empty"
                    (not (null (solve-result-frontier result))))
        (check-true "large: all evaluated plan ids are target namespace"
                    (every (lambda (candidate)
                             (let ((id (candidate-score-id candidate)))
                               (and (>= (length id) 2)
                                    (string= "k" (subseq id 0 1)))))
                           (solve-result-ranked result)))))))

;;; ---------------------------------------------------------------------------
;;; Runner
;;; ---------------------------------------------------------------------------

(defun run-all-tests ()
  (run-test-group "glob-matcher" #'test-glob-matcher)
  (run-test-group "kb-crud" #'test-kb-crud)
  (run-test-group "kb-persistence" #'test-kb-persistence)
  (run-test-group "lisa-policy-capability" #'test-lisa-policy-capability)
  (run-test-group "multi-objective-pareto" #'test-multi-objective-pareto)
  (run-test-group "hits-metric" #'test-hits-metric)
  (run-test-group "missing-metric-and-batch-streaming"
                  #'test-missing-metric-and-batch-streaming)
  (run-test-group "goal-filtering" #'test-goal-filtering)
  (run-test-group "dotfiles-fixture-e2e" #'test-dotfiles-fixture-e2e)
  (run-test-group "prolog-harness-and-typed-plans"
                  #'test-prolog-harness-and-typed-plans)
  (run-test-group "kb-large-lmdb-index" #'test-kb-large-lmdb-index)
  (print-summary)
  (ignore-errors
    (uiop:delete-directory-tree (uiop:ensure-directory-pathname *tmp-root*)
                                :validate t :if-does-not-exist :ignore)))

(run-all-tests)
