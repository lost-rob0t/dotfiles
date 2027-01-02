;;; symbolic-ai-multi-objective.asd — LISA + Tek9 CI plan harness with
;;; prolog-rlm project-KB typed plans and an MCP facade.
(asdf:defsystem "symbolic-ai-multi-objective"
  :description "Multi-objective symbolic CI-plan selection on LISA with a Tek9 (LMDB) KB, prolog-rlm typed plans, and MCP."
  :version "0.1.0"
  :author "StarIntel symbolic-design"
  :license "MIT"
  :serial t
  :depends-on ("lisa" "tek9" "jsown" "uiop")
  :components ((:file "src/package")
               (:file "src/json")
               (:file "src/kb")
               (:file "src/rules")
               (:file "src/engine")
               (:file "src/harness")
               (:file "src/mcp")))
