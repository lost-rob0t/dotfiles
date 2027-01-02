;;; mcp.lisp — MCP stdio server exposing the CI plan harness to agents.

(in-package #:symbolic-ai-multi-objective)

(defparameter *default-kb-path* "/tmp/opencode/ci-plan-harness-kb/")

(defparameter *server-info*
  (jobj "name" "ci-plan-harness" "version" "0.1.0"))

;;; ---------------------------------------------------------------------------
;;; Result serialization
;;; ---------------------------------------------------------------------------

(defun %objective->json (objective)
  (jobj "id" (objective-id objective)
        "metric" (objective-metric objective)
        "direction" (objective-direction objective)
        "weight" (objective-weight objective)
        "goal" (or (objective-goal objective) :null)))

(defun %alist->json (alist)
  (apply #'jobj
         (loop for (key . value) in alist
               append (list key value))))

(defun %candidate->json (candidate)
  (jobj "id" (candidate-score-id candidate)
        "weighted_score" (candidate-score-weighted-score candidate)
        "pareto" (jbool (candidate-score-pareto-p candidate))
        "metrics" (%alist->json (candidate-score-metrics candidate))
        "utility" (%alist->json (candidate-score-utility candidate))))

(defun %veto->json (veto)
  (jobj "id" (veto-record-id veto)
        "reason" (veto-record-reason veto)
        "rule" (veto-record-rule veto)))

(defun %matches->json (matches)
  (apply #'jobj
         (loop for (plan . files) in matches
               append (list plan files))))

(defun %solve-result->json (result)
  (jobj "objectives" (mapcar #'%objective->json (solve-result-objectives result))
        "evaluated" (solve-result-evaluated result)
        "eligible" (solve-result-eligible result)
        "vetoed" (solve-result-vetoed result)
        "batches" (solve-result-batches result)
        "ranked" (mapcar #'%candidate->json (solve-result-ranked result))
        "frontier" (mapcar #'candidate-score-id (solve-result-frontier result))
        "vetoes" (mapcar #'%veto->json (solve-result-vetoes result))
        "matches" (%matches->json (solve-result-matches result))))

(defun select-plans-payload (kb changed-files
                             &key goal (batch-size 500) capabilities)
  "Run symbolic selection and request a validated typed plan from the Prolog
harness.  Returns a JSON object suitable for MCP structuredContent."
  (let* ((result (solve-kb kb changed-files
                           :goal goal :batch-size batch-size
                           :capabilities capabilities))
         (result-json (%solve-result->json result))
         (frontier-ids (mapcar #'candidate-score-id
                               (solve-result-frontier result)))
         (build (if frontier-ids
                    (harness-build-plan frontier-ids changed-files)
                    (jobj "valid" :false
                          "error" "no eligible plans for changed files"))))
    (jobj "changed_files" (copy-list changed-files)
          "goal" (or goal :null)
          "selection" result-json
          "typed_plan_valid" (jbool (jtrue-p (jget build "valid")))
          "typed_plan" (or (jget build "plan") :null)
          "typed_plan_error" (or (jget build "error") :null)
          "typed_plan_estimate" (or (jget build "estimate") :null))))

;;; ---------------------------------------------------------------------------
;;; Tool dispatch
;;; ---------------------------------------------------------------------------

(defun %require-string-list (args key &key allow-missing)
  (let ((value (jget args key)))
    (cond
      ((and (null value) allow-missing) nil)
      ((and (listp value) (every #'stringp value)) value)
      (t (error "Argument ~A must be an array of strings." key)))))

(defun %optional-string (args key)
  (let ((value (jget args key)))
    (cond
      ((or (null value) (eq value :null)) nil)
      ((stringp value) (if (plusp (length value)) value nil))
      (t (error "Argument ~A must be a string." key)))))

(defun %optional-integer (args key default)
  (let ((value (jget args key)))
    (cond
      ((or (null value) (eq value :null)) default)
      ((and (integerp value) (plusp value)) value)
      (t (error "Argument ~A must be a positive integer." key)))))

(defun %tool-ci-select-plans (kb args)
  (let* ((changed (or (%require-string-list args "changed_files") nil))
         (goal (%optional-string args "goal"))
         (batch-size (%optional-integer args "batch_size" 500))
         (capabilities
           (let ((caps (jget args "capabilities")))
             (cond
               ((or (null caps) (eq caps :null)) nil)
               ((and (listp caps) (every #'stringp caps)) caps)
               (t (error "Argument capabilities must be an array of strings."))))))
    (unless changed
      (error "Argument changed_files must be a non-empty array of strings."))
    (select-plans-payload kb changed
                          :goal goal
                          :batch-size batch-size
                          :capabilities capabilities)))

(defun %tool-ci-validate-plan (kb args)
  (let ((plan (jget args "plan")))
    (unless plan
      (error "Argument plan is required."))
    (let* ((validation (harness-validate-plan plan))
           (valid (jtrue-p (jget validation "valid")))
           (normalized (or (jget validation "plan") plan)))
      (if (not valid)
          (jobj "valid" :false
                "accepted" :false
                "error" (or (jget validation "error")
                            "typed plan rejected by prolog-rlm validator"))
          (let ((changed-raw (jget args "changed_files")))
            (if (or (null changed-raw) (eq changed-raw :null))
                (jobj "valid" :true
                      "accepted" :true
                      "plan" normalized)
                (let ((changed (%require-string-list args "changed_files")))
                  (multiple-value-bind (accepted error-message)
                      (semantic-plan-check kb normalized changed)
                    (jobj "valid" :true
                          "accepted" (jbool accepted)
                          "error" (or error-message :null)
                          "plan" normalized)))))))))

(defun %tool-ci-run-plan (kb args)
  (let* ((plan (jget args "plan"))
         (changed (%require-string-list args "changed_files"))
         (execute (jtrue-p (jget args "execute")))
         (timeout (%optional-integer args "timeout" 120)))
    (unless plan
      (error "Argument plan is required."))
    (unless changed
      (error "Argument changed_files is required."))
    (execute-typed-plan kb plan
                        :changed-files changed
                        :execute execute
                        :timeout timeout)))

(defun %tool-ci-kb-stats (kb)
  (jobj "path" (namestring (kb-path kb))
        "total" (kb-count kb)
        "plan" (kb-count kb "plan")
        "objective" (kb-count kb "objective")
        "policy" (kb-count kb "policy")
        "capability" (kb-count kb "capability")))

(defun call-mcp-tool (kb name args)
  "Dispatch one MCP tool call and return a jobj result object."
  (handler-case
      (let ((payload
              (cond
                ((string= name "ci_select_plans")
                 (%tool-ci-select-plans kb args))
                ((string= name "ci_validate_plan")
                 (%tool-ci-validate-plan kb args))
                ((string= name "ci_run_plan")
                 (%tool-ci-run-plan kb args))
                ((string= name "ci_project_kb")
                 (harness-project-kb))
                ((string= name "ci_kb_stats")
                 (%tool-ci-kb-stats kb))
                (t
                 (error "Unknown tool ~A" name)))))
        (jobj "content" (list (jobj "type" "text"
                                    "text" (json-encode payload)))
              "structuredContent" payload
              "isError" :false))
    (error (condition)
      (let ((message (princ-to-string condition)))
        (jobj "content" (list (jobj "type" "text" "text" message))
              "structuredContent" (jobj "error" message)
              "isError" :true)))))

(defun %tool-schema (name description properties required)
  (jobj "name" name
        "description" description
        "inputSchema"
        (jobj "type" "object"
              "properties" (%alist->json properties)
              "required" required
              "additionalProperties" :false)))

(defun mcp-tool-definitions ()
  (list
   (%tool-schema
    "ci_select_plans"
    "Select CI plans from changed files using the Tek9 KB + LISA rules, rank by multi-objective Pareto scoring, and return a validated prolog-rlm typed plan."
    (list (cons "changed_files" (jobj "type" "array" "items" (jobj "type" "string")))
          (cons "goal" (jobj "type" "string"))
          (cons "batch_size" (jobj "type" "integer" "minimum" 1))
          (cons "capabilities" (jobj "type" "array" "items" (jobj "type" "string"))))
    (list "changed_files"))
   (%tool-schema
    "ci_validate_plan"
    "Validate an agent-proposed typed plan through prolog-rlm; optionally check semantic admission against changed_files."
    (list (cons "plan" (jobj "type" "object"))
          (cons "changed_files" (jobj "type" "array" "items" (jobj "type" "string"))))
    (list "plan"))
   (%tool-schema
    "ci_run_plan"
    "Strictly validate a typed plan, symbolically gate its plan ids against changed_files, and optionally execute trusted KB commands."
    (list (cons "plan" (jobj "type" "object"))
          (cons "changed_files" (jobj "type" "array" "items" (jobj "type" "string")))
          (cons "execute" (jobj "type" "boolean"))
          (cons "timeout" (jobj "type" "integer" "minimum" 1)))
    (list "plan" "changed_files"))
   (%tool-schema
    "ci_project_kb"
    "Return the prolog-rlm project-KB snapshot and facts used by the custom harness."
    '()
    '())
   (%tool-schema
    "ci_kb_stats"
    "Return Tek9 KB document counts by template."
    '()
    '())))

;;; ---------------------------------------------------------------------------
;;; JSON-RPC / MCP stdio loop
;;; ---------------------------------------------------------------------------

(defun %write-json-line (object)
  (write-line (json-encode object))
  (finish-output))

(defun %rpc-result (id result)
  (jobj "jsonrpc" "2.0" "id" id "result" result))

(defun %rpc-error (id code message)
  (jobj "jsonrpc" "2.0" "id" id
        "error" (jobj "code" code "message" message)))

(defun %handle-mcp-request (kb message)
  (let* ((id (jget message "id" :null))
         (method (jget message "method"))
         (params (jget message "params")))
    (cond
      ((null method) nil)
      ((or (string= method "notifications/initialized")
           (and (>= (length method) 13)
                (string= "notifications" (subseq method 0 13))))
       nil)
      ((string= method "initialize")
       (%rpc-result
        id
        (jobj "protocolVersion" "2025-11-25"
              "capabilities" (jobj "tools" (jobj "listChanged" :false))
              "serverInfo" *server-info*)))
      ((string= method "ping")
       (%rpc-result id (jobj)))
      ((string= method "tools/list")
       (%rpc-result id (jobj "tools" (mcp-tool-definitions))))
      ((string= method "tools/call")
       (let ((name (jget params "name"))
             (args (or (jget params "arguments") (jobj))))
         (if (and (stringp name)
                  (member name
                          '("ci_select_plans" "ci_validate_plan" "ci_run_plan"
                            "ci_project_kb" "ci_kb_stats")
                          :test #'string=))
             (%rpc-result id (call-mcp-tool kb name args))
             (%rpc-error id -32602 (format nil "Unknown tool: ~S" name)))))
      (t
       (%rpc-error id -32601 (format nil "Method not found: ~A" method))))))

(defun serve-mcp (&key kb-path)
  "Run the MCP JSON-RPC server over stdio until EOF."
  (let ((resolved-kb (or kb-path
                         (uiop:getenv "CI_HARNESS_KB")
                         *default-kb-path*)))
    (with-kb (kb resolved-kb)
      (loop for line = (read-line *standard-input* nil nil)
            while line do
        (let ((trimmed (string-trim '(#\Space #\Tab #\Return) line)))
          (unless (zerop (length trimmed))
            (handler-case
                (let* ((message (json-parse trimmed))
                       (response (%handle-mcp-request kb message)))
                  (when response
                    (%write-json-line response)))
              (error (condition)
                (%write-json-line
                 (%rpc-error :null -32700
                             (format nil "Parse/handle error: ~A"
                                     (princ-to-string condition))))))))))))
