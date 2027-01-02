;;; harness.lisp — bridge to the prolog-rlm project-KB custom harness, typed
;;; plan validation, and strictly neuro-symbolic execution.

(in-package #:symbolic-ai-multi-objective)

(defun harness-root ()
  "Directory containing the symbolic-ai-multi-objective system."
  (uiop:ensure-directory-pathname
   (asdf:system-source-directory :symbolic-ai-multi-objective)))

(defun harness-script ()
  (merge-pathnames "prolog/run_harness.sh" (harness-root)))

(defun %temp-json-file (tag)
  (merge-pathnames
   (format nil "ci-harness-~A-~D-~D.json"
           tag (get-universal-time) (random 1000000000))
   (uiop:ensure-directory-pathname "/tmp/opencode/")))

(defun %run-prolog-harness (command input-value)
  "Run the Prolog custom harness command with INPUT-VALUE encoded as JSON and
return the parsed JSON output object."
  (let* ((input-file (%temp-json-file command))
         (output-file (%temp-json-file (format nil "~A-out" command)))
         (input-json (json-encode input-value)))
    (with-open-file (stream input-file
                            :direction :output
                            :if-exists :supersede
                            :if-does-not-exist :create)
      (write-string input-json stream))
    (unwind-protect
         (let ((*default-pathname-defaults* (harness-root)))
           (multiple-value-bind (stdout stderr status)
               (uiop:run-program
                (list "bash" (namestring (harness-script))
                      command
                      (namestring input-file)
                      (namestring output-file))
                :output :string
                :error-output :string
                :ignore-error-status t)
             (declare (ignore stdout))
             (unless (and (integerp status) (zerop status))
               (error "Prolog harness command ~A failed (status ~S): ~A"
                      command status stderr))
             (unless (probe-file output-file)
               (error "Prolog harness command ~A produced no output: ~A"
                      command stderr))
             (json-parse
              (uiop:read-file-string output-file))))
      (ignore-errors (delete-file input-file))
      (ignore-errors (delete-file output-file)))))

(defun harness-project-kb ()
  "Return the prolog-rlm project-KB snapshot and facts from the custom harness."
  (%run-prolog-harness "project-kb" (jobj)))

(defun harness-build-plan (selected-plan-ids changed-files)
  "Ask the Prolog custom harness to build and validate a prolog-rlm typed plan
for SELECTED-PLAN-IDS over CHANGED-FILES."
  (%run-prolog-harness
   "build-plan"
   (jobj "selected_plans" (copy-list selected-plan-ids)
         "changed_files" (copy-list changed-files))))

(defun harness-validate-plan (plan)
  "Validate PLAN (a JSON object or JSON string) through the prolog-rlm typed
plan parser and validator.  Returns the harness result object."
  (let ((payload (if (stringp plan)
                     (jobj "plan_text" plan)
                     (jobj "plan" plan))))
    (%run-prolog-harness "validate-plan" payload)))

(defun %plan-step-list (plan)
  (jget plan "steps"))

(defun %plan-step-op (step)
  (jget step "op"))

(defun %plan-step-tool-name (step)
  (jget step "name"))

(defun %plan-step-plan-id (step)
  "Extract plan id from a ci_run_plan typed-plan step, or NIL."
  (when (and (equal (%plan-step-op step) "tool")
             (equal (%plan-step-tool-name step) "ci_run_plan"))
    (let ((args (jget step "args")))
      (when args
        (let ((plan-id (jget args "plan")))
          (and (stringp plan-id) plan-id))))))

(defun %typed-plan-ids (plan)
  "Return (values step-ids final-ids) referenced by a typed plan."
  (let ((ids nil)
        (final-ids nil))
    (dolist (step (%plan-step-list plan))
      (let ((id (%plan-step-plan-id step)))
        (when id (push id ids))))
    (let ((last-step (car (last (%plan-step-list plan)))))
      (when (and last-step (equal (%plan-step-op last-step) "final"))
        (let* ((value (jget last-step "value"))
               (selected (and value (jget value "selected_plans"))))
          (cond
            ((listp selected)
             (dolist (id selected)
               (when (stringp id) (push id final-ids))))
            ((stringp selected)
             (push selected final-ids))))))
    (values (nreverse ids) (nreverse final-ids))))

(defun %command-list-for-plan (kb plan-id)
  (let* ((fact (kb-get-fact kb "plan" plan-id))
         (commands (and fact (kb-fact-slot fact :commands)))
         (command (and fact (kb-fact-slot fact :command))))
    (cond
      (commands
       (unless (and (listp commands) (every #'stringp commands))
         (error "Plan ~A has invalid :commands." plan-id))
       commands)
      (command
       (unless (stringp command)
         (error "Plan ~A has invalid :command." plan-id))
       (list command))
      (t
       (error "Plan ~A has no command in KB." plan-id)))))

(defun %plan-workdir (kb plan-id)
  (let* ((fact (kb-get-fact kb "plan" plan-id))
         (workdir (and fact (kb-fact-slot fact :workdir))))
    (if (and (stringp workdir) (plusp (length workdir)))
        (uiop:ensure-directory-pathname workdir)
        (uiop:ensure-directory-pathname
         (or (uiop:getenv "CI_HARNESS_WORKDIR")
             "/home/unseen/.dotfiles/")))))

(defun %run-shell-command (command workdir timeout-seconds)
  (let ((full (list "timeout" (format nil "~D" timeout-seconds)
                    "bash" "-c" command)))
    (let ((*default-pathname-defaults* workdir))
      (multiple-value-bind (stdout stderr status)
          (uiop:run-program full
                            :output :string
                            :error-output :string
                            :ignore-error-status t)
        (jobj "command" command
              "workdir" (namestring workdir)
              "status" (if (integerp status) status -1)
              "ok" (jbool (and (integerp status) (zerop status)))
              "stdout" stdout
              "stderr" stderr)))))

(defun semantic-plan-check (kb plan changed-files)
  "Symbolically admit PLAN against the eligible plan set for CHANGED-FILES.
Returns (values accepted-p error-message step-ids)."
  (let ((selection (solve-kb kb changed-files))
        (allowed-ids nil))
    (setf allowed-ids (mapcar #'candidate-score-id (solve-result-ranked selection)))
    (multiple-value-bind (step-ids final-ids) (%typed-plan-ids plan)
      (cond
        ((null step-ids)
         (values nil "typed plan contains no ci_run_plan steps" nil))
        ((or (null final-ids)
             (not (null (set-difference step-ids final-ids :test #'string=)))
             (not (null (set-difference final-ids step-ids :test #'string=))))
         (values nil "final selected_plans must match ci_run_plan step ids" step-ids))
        (t
         (let ((bad (remove-if
                     (lambda (id)
                       (member id allowed-ids :test #'string=))
                     (append step-ids final-ids))))
           (if bad
               (values nil
                       (format nil "plan ids not eligible for changed files: ~{~A~^, ~}"
                               bad)
                       step-ids)
               (values t nil step-ids))))))))

(defun execute-typed-plan (kb plan &key changed-files (execute nil) (timeout 120))
  "Strictly validate PLAN as a prolog-rlm typed plan, then symbolically check
that every referenced plan is eligible for CHANGED-FILES before optionally
executing its trusted KB commands."
  (let ((validation (harness-validate-plan plan)))
    (unless (jtrue-p (jget validation "valid"))
      (return-from execute-typed-plan
        (jobj "valid" :false
              "accepted" :false
              "error" (or (jget validation "error")
                          "typed plan rejected by prolog-rlm validator"))))
    (unless (and (listp changed-files) (every #'stringp changed-files))
      (return-from execute-typed-plan
        (jobj "valid" :true
              "accepted" :false
              "error" "changed_files are required for symbolic plan admission")))
    (let* ((normalized-plan (or (jget validation "plan") plan)))
      (multiple-value-bind (accepted error-message step-ids)
          (semantic-plan-check kb normalized-plan changed-files)
        (unless accepted
          (return-from execute-typed-plan
            (jobj "valid" :true
                  "accepted" :false
                  "error" error-message)))
        (let ((results nil))
          (dolist (plan-id step-ids)
            (let* ((commands (%command-list-for-plan kb plan-id))
                   (workdir (%plan-workdir kb plan-id))
                   (runs
                     (when execute
                       (mapcar (lambda (command)
                                 (%run-shell-command command workdir timeout))
                               commands))))
              (push (if execute
                        (jobj "plan" plan-id
                              "commands" (copy-list commands)
                              "workdir" (namestring workdir)
                              "runs" runs)
                        (jobj "plan" plan-id
                              "commands" (copy-list commands)
                              "workdir" (namestring workdir)))
                    results)))
          (jobj "valid" :true
                "accepted" :true
                "executed" (jbool execute)
                "selected_plans" step-ids
                "results" (nreverse results)))))))
