;;; package.lisp — public surface of the multi-objective CI plan harness.
(defpackage #:symbolic-ai-multi-objective
  (:use #:cl)
  (:export
   ;; Tek9 (LMDB) knowledge base
   #:kb
   #:kb-p
   #:kb-path
   #:open-kb
   #:close-kb
   #:with-kb
   #:kb-fact
   #:kb-fact-p
   #:kb-fact-template
   #:kb-fact-id
   #:kb-fact-slots
   #:kb-fact-slot
   #:kb-put-fact
   #:kb-put-facts
   #:kb-get-fact
   #:kb-delete-fact
   #:kb-fact-exists-p
   #:kb-count
   #:kb-ids
   #:kb-query
   ;; Objectives and results
   #:objective
   #:objective-p
   #:objective-id
   #:objective-metric
   #:objective-direction
   #:objective-weight
   #:objective-goal
   #:make-objective
   #:objective-from-fact
   #:veto-record
   #:veto-record-p
   #:veto-record-id
   #:veto-record-reason
   #:veto-record-rule
   #:candidate-score
   #:candidate-score-p
   #:candidate-score-id
   #:candidate-score-metrics
   #:candidate-score-utility
   #:candidate-score-weighted-score
   #:candidate-score-pareto-p
   #:candidate-score-metric
   #:candidate-score-utility-value
   #:solve-result
   #:solve-result-p
   #:solve-result-objectives
   #:solve-result-evaluated
   #:solve-result-eligible
   #:solve-result-vetoed
   #:solve-result-vetoes
   #:solve-result-ranked
   #:solve-result-frontier
   #:solve-result-batches
   #:solve-result-matches
   #:solve-kb
   #:select-ci-plans
   ;; JSON helpers
   #:json-parse
   #:json-encode
   #:jobj
   #:jget
   #:jhas-p
   #:jbool
   #:jtrue-p
   #:jfalse-p
   ;; prolog-rlm custom harness / typed plans
   #:harness-root
   #:harness-project-kb
   #:harness-build-plan
   #:harness-validate-plan
   #:semantic-plan-check
   #:execute-typed-plan
   ;; MCP facade
   #:select-plans-payload
   #:call-mcp-tool
   #:mcp-tool-definitions
   #:serve-mcp))
