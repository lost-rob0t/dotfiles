;;; ai-project-kb.el --- Project KB and reasoning tools for gptel -*- lexical-binding: t; -*-

(require 'ai-agent-core)
(require 'ai-gptel-tool)
(require 'json)
(require 'seq)
(require 'subr-x)

(defconst ai/project-kb--queries
  '(("invariants" . "invariant")
    ("repairs" . "repair_recipe")
    ("failures" . "failure_mode")
    ("owners" . "owner")
    ("deployment" . "deployment_path"))
  "Fixed, read-only Prolog fact families exposed to gptel.")

(defconst ai/project-kb--reasoning-templates
  '(("hard-problem" . "Solve the problem without exposing private chain-of-thought. Return: goal and constraints; sourced facts; candidate approaches and trade-offs; the smallest reversible next steps; tests or observations that could falsify the approach; remaining uncertainty.")
    ("debug" . "Debug from evidence, not intuition. State the symptom and reproduction; list competing hypotheses; name discriminating probes and expected outcomes; run the cheapest high-information probe first; update the diagnosis; finish with root cause, minimal fix, regression test, and uncertainty.")
    ("design" . "Design against explicit requirements. Separate must-haves from preferences; identify ownership boundaries and invariants; compare at least two viable designs by complexity, failure modes, and reversibility; choose the smallest design that meets requirements; specify interfaces, tests, and migration risks.")
    ("decision" . "Make a traceable decision. State the decision and criteria; distinguish verified facts from assumptions; compare options and consequences; identify the cheapest reversible experiment; state what evidence would change the decision and what remains uncertain.")
    ("review" . "Review adversarially. Identify consequential assumptions; construct concrete counterexamples and failure paths; check security, data loss, concurrency, stale state, and rollback; propose tests that expose each defect; report only evidence-backed findings."))
  "Reusable model-native problem-solving templates.")

(defun ai/project-kb--root ()
  "Return the current project root when it contains a readable KB index."
  (let* ((root (ai/agent--project-root))
         (index (expand-file-name ".prolog/kb/index.pl" root)))
    (unless (file-readable-p index)
      (user-error "No readable .prolog/kb/index.pl in %s" root))
    root))

(defun ai/project-kb--run-swipl (root goal &optional timeout)
  "Run locally constructed GOAL in ROOT.
TIMEOUT bounds the query in seconds."
  (unless (executable-find "swipl")
    (user-error "SWI-Prolog (swipl) is required for project KB tools"))
  (let* ((default-directory root)
         (stdout (generate-new-buffer " *project-kb-stdout*"))
         (stderr (generate-new-buffer " *project-kb-stderr*"))
         (deadline (+ (float-time) (or timeout 30)))
         (process-environment (copy-sequence process-environment))
         (process (make-process
                   :name "project-kb-swipl"
                   :buffer stdout
                   :stderr stderr
                   :command (list (executable-find "swipl") "-q"
                                  "-f" ".prolog/kb/index.pl"
                                  "-g" goal "-t" "halt")
                   :connection-type 'pipe
                   :noquery t
                   :sentinel (lambda (_process _event) nil)))
         timed-out)
    (unwind-protect
        (progn
          (while (and (process-live-p process) (< (float-time) deadline))
            (accept-process-output process 0.1))
          (when (process-live-p process)
            (setq timed-out t)
            (delete-process process)
            (accept-process-output process 0.1))
          (list :exit-code (unless timed-out (process-exit-status process))
                :timed-out timed-out
                :output (with-current-buffer stdout
                          (buffer-substring-no-properties (point-min) (point-max)))
                :stderr (with-current-buffer stderr
                          (buffer-substring-no-properties (point-min) (point-max)))))
      (kill-buffer stdout)
      (kill-buffer stderr))))

(defun ai/project-kb--check-index (root)
  "Fail unless ROOT's durable project KB loads in SWI-Prolog."
  (let ((result (ai/project-kb--run-swipl root "true")))
    (unless (and (not (plist-get result :timed-out))
                 (zerop (or (plist-get result :exit-code) 1)))
      (error "Project KB index did not load: %s"
             (string-trim (concat (plist-get result :output)
                                  (plist-get result :stderr)))))))

(defun ai/project-kb--prolog-atom (text root)
  "Encode TEXT as one canonical Prolog atom using SWI-Prolog in ROOT."
  (unless (and (stringp text)
               (not (string-match-p "[\0-\x1f\x7f]" text)))
    (user-error "KB fact values must be single-line text without control characters"))
  (let* ((escaped (replace-regexp-in-string "'" "''" text t t))
         (goal (format "write_canonical('%s')" escaped))
         (result (ai/project-kb--run-swipl root goal 10)))
    (unless (and (not (plist-get result :timed-out))
                 (zerop (or (plist-get result :exit-code) 1)))
      (error "Could not encode KB fact: %s"
             (string-trim (concat (plist-get result :output)
                                  (plist-get result :stderr)))))
    (string-trim (plist-get result :output))))

(defun ai/project-kb-summary ()
  "Summarize the current project's durable Prolog KB."
  (let* ((root (ai/project-kb--root))
         (files (directory-files-recursively
                 (expand-file-name ".prolog/kb" root) "\\.pl\\'"))
         (relative (mapcar (lambda (file) (file-relative-name file root)) files)))
    (ai/agent--json "ok" t
                    "root" (directory-file-name root)
                    "index" ".prolog/kb/index.pl"
                    "file_count" (length files)
                    "files" (vconcat (seq-take relative 200)))))

(defun ai/project-kb-query (query category &optional limit)
  "Return bounded typed facts from CATEGORY matching literal QUERY text.

QUERY is never evaluated as Prolog."
  (let* ((root (ai/project-kb--root))
         (predicate (cdr (assoc category ai/project-kb--queries)))
         (limit (max 1 (min 100 (or limit 30)))))
    (unless predicate
      (user-error "Unsupported project KB category: %s" category))
    (let* ((goal (format "findnsols(501,K-V,%s(K,V),Facts),forall(member(K-V,Facts),(write_canonical(%s(K,V)),nl))"
                         predicate predicate))
           (result (ai/project-kb--run-swipl root goal)))
      (when (or (plist-get result :timed-out)
                (not (zerop (or (plist-get result :exit-code) 1))))
        (error "Project KB query failed: %s"
               (string-trim (concat (plist-get result :output)
                                    (plist-get result :stderr)))))
      (let* ((needle (string-trim (or query "")))
             (case-fold-search t)
             (all-lines (split-string (plist-get result :output) "\n" t))
             (scan-truncated (> (length all-lines) 500))
             (lines (seq-take all-lines 500))
             (matches (seq-filter
                       (lambda (line)
                         (or (string-empty-p needle)
                             (string-match-p (regexp-quote needle) line)))
                       lines))
             (selected (seq-take matches limit)))
        (ai/agent--json "ok" t
                        "category" category
                        "query" needle
                        "count" (length selected)
                        "truncated" (if (or scan-truncated (> (length matches) limit)) t :json-false)
                        "facts" (apply #'vector selected))))))

(defun ai/project-kb-reasoning-template (category problem)
  "Return reusable reasoning template CATEGORY for PROBLEM."
  (let ((template (cdr (assoc category ai/project-kb--reasoning-templates))))
    (unless template
      (user-error "Unsupported reasoning template: %s" category))
    (when (string-empty-p (string-trim (or problem "")))
      (user-error "Problem must not be empty"))
    (ai/agent--json "ok" t "template" category "problem" problem
                    "instructions" template)))

(defun ai/project-kb-write-fact (category predicate key value source verification)
  "Append one confirmed reusable non-secret typed fact to the project KB."
  (let* ((root (ai/project-kb--root))
         (expected (cdr (assoc category
                               '(("invariants" . "invariant")
                                 ("repairs" . "repair_recipe")
                                 ("failures" . "failure_mode")
                                 ("owners" . "owner")
                                 ("deployment" . "deployment_path")))))
         (directory (expand-file-name ".prolog/kb" root))
         (index (expand-file-name "index.pl" directory))
         (target (expand-file-name "agent-facts.pl" directory))
         (directive ":- consult(\"agent-facts.pl\").")
         (consult-directive "consult(\"agent-facts.pl\")"))
    (unless (and expected (equal predicate expected))
      (user-error "Predicate must match the selected supported KB category"))
    (unless (and (stringp key) (not (string-empty-p (string-trim key)))
                 (stringp value) (not (string-empty-p (string-trim value)))
                 (stringp source) (not (string-empty-p (string-trim source)))
                 (stringp verification) (not (string-empty-p (string-trim verification)))
                 (<= (string-bytes key) 200) (<= (string-bytes value) 2000)
                 (<= (string-bytes source) 500) (<= (string-bytes verification) 500))
      (user-error "Fact and source/verification must be non-empty (key/value/source/evidence max 200/2000/500/500 bytes)"))
    (dolist (text (list key value source verification))
      (when (string-match-p
             "\\(?:sk-[A-Za-z0-9_-]\\{16,\\}\\|gh[pousr]_[A-Za-z0-9_]{20,}\\|github_pat_[A-Za-z0-9_]{20,}\\|xox[baprs]-[A-Za-z0-9-]\\{16,\\}\\|-----BEGIN [A-Z ]*PRIVATE KEY-----\\|Bearer[ \t]+[A-Za-z0-9._~+/-]\\{16,\\}\\)"
             text)
        (user-error "Potential credential detected; do not store secrets in project memory")))
    (ai/project-kb--check-index root)
     (let* ((key-atom (ai/project-kb--prolog-atom key root))
            (value-atom (ai/project-kb--prolog-atom value root))
            (source-atom (ai/project-kb--prolog-atom source root))
            (verification-atom (ai/project-kb--prolog-atom verification root))
            (target-existed (file-exists-p target))
           (existing (if target-existed (ai/agent--read-string target) ""))
           (index-existing (ai/agent--read-string index))
           (index-updated (not (string-match-p (regexp-quote consult-directive) index-existing)))
            (fact-term (format "%s(%s, %s)." expected key-atom value-atom))
            (fact (format "%% source: %s; verification: %s\n%s\n"
                          source-atom verification-atom fact-term))
            (completed nil))
      (when (member fact-term (split-string existing "\n" t))
        (user-error "That exact KB fact already exists"))
      (unwind-protect
          (progn
            (ai/agent--atomic-write target (concat existing fact))
            (when index-updated
              (ai/agent--atomic-write index
                                      (concat (string-remove-suffix "\n" index-existing)
                                              "\n" directive "\n")))
            (let ((load-result
                   (ai/project-kb--run-swipl
                    root
                    "load_files('.prolog/kb/index.pl',[silent(true),if(true)])")))
              (unless (and (not (plist-get load-result :timed-out))
                           (zerop (or (plist-get load-result :exit-code) 1)))
                (error "Project KB index did not reload: %s"
                       (string-trim
                        (concat (plist-get load-result :output)
                                (plist-get load-result :stderr)))))
              (when (or (string-match-p "Syntax error" (plist-get load-result :output))
                        (string-match-p "Syntax error" (plist-get load-result :stderr)))
                (error "Project KB index contains a syntax error")))
            (setq completed t))
        (unless completed
          (if target-existed
              (ai/agent--atomic-write target existing)
            (when (file-exists-p target) (delete-file target)))
          (when index-updated
            (ai/agent--atomic-write index index-existing))))
      (ai/agent--json "ok" t "category" category "predicate" expected
                      "path" (file-relative-name target root)
                      "index_updated" (if index-updated t :json-false)
                      "fact" fact-term
                       "source" source-atom
                       "verification" verification-atom))))

(defun ai/project-kb-register-gptel-tools ()
  "Register project-KB and reusable reasoning tools with gptel."
  (ai/gptel-register-tool
   "ProjectKBSummary" #'ai/project-kb-summary "project-kb"
   "List the current project's durable .prolog/kb files and index."
   :include t :tools 'ai/agent-tools)
  (ai/gptel-register-tool
   "ProjectKBQuery" #'ai/project-kb-query "project-kb"
   "Query fixed, read-only typed facts from .prolog/kb. Categories: invariants, repairs, failures, owners, deployment. Query text only filters returned facts."
   :args '((:name "query" :type string :description "Literal case-insensitive filter; empty returns the category")
           (:name "category" :type string :enum ["invariants" "repairs" "failures" "owners" "deployment"] :description "Allow-listed fact family")
           (:name "limit" :type integer :optional t :description "Maximum matching facts (capped at 100)"))
   :include t :tools 'ai/agent-tools)
  (ai/gptel-register-tool
   "ReasoningTemplate" #'ai/project-kb-reasoning-template "reasoning"
   "Return a structured hard-problem, debugging, design, decision, or adversarial-review template. Guides this model; does not expose chain-of-thought or invoke another model."
   :args '((:name "category" :type string :enum ["hard-problem" "debug" "design" "decision" "review"] :description "Problem-solving template")
           (:name "problem" :type string :description "Problem, proposal, or evidence"))
   :include t :tools 'ai/agent-tools)
  (ai/gptel-register-tool
   "ProjectKBWriteFact" #'ai/project-kb-write-fact "project-kb"
   "Append a verified reusable non-secret fact to the current project's typed KB. Fixed predicate families only, quoted data, append-only, and validated by loading the KB index. A concrete source and verification observation are mandatory and saved with the fact; user confirmation is required."
   :args '((:name "category" :type string :enum ["invariants" "repairs" "failures" "owners" "deployment"] :description "Supported fact family")
           (:name "predicate" :type string :description "Canonical predicate for category")
           (:name "key" :type string :description "Stable subject")
           (:name "value" :type string :description "Verified reusable fact")
           (:name "source" :type string :description "Concrete provenance: path, issue, commit, or other source")
           (:name "verification" :type string :description "Test, command, or observation that verified the fact"))
   :confirm t :include t :tools 'ai/agent-tools))

(provide 'ai-project-kb)
;;; ai-project-kb.el ends here
