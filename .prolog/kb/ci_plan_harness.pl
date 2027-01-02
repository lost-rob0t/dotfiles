% CI plan harness facts (promoted 2027-01-01 during PR integration).
% Canonical implementation/docs: tools/ci-plan-harness/README.md
ci_plan_harness_owner('tools/ci-plan-harness', 'changed-file CI plan selection harness').
ci_plan_harness_gate('tools/ci-plan-harness/scripts/gate.sh', 'Lisp 139 checks + persistence + prolog harness 12 checks + MCP smoke 23 checks').
ci_plan_harness_mcp_tool('tools/ci-plan-harness', ci_select_plans).
ci_plan_harness_mcp_tool('tools/ci-plan-harness', ci_validate_plan).
ci_plan_harness_mcp_tool('tools/ci-plan-harness', ci_run_plan).
ci_plan_harness_mcp_tool('tools/ci-plan-harness', ci_project_kb).
ci_plan_harness_mcp_tool('tools/ci-plan-harness', ci_kb_stats).
ci_plan_harness_fact('tools/ci-plan-harness',
                     kb('tek9_lmdb', 'documents + template/multi-valued slot indexes')).
ci_plan_harness_fact('tools/ci-plan-harness',
                     symbolic_rules(kb('lisa', 'forward Rete glob matching + veto rules'))).
ci_plan_harness_fact('tools/ci-plan-harness',
                     typed_plan('prolog-rlm', 'project KB snapshot + rlm_plan parse/validate + semantic eligibility gate')).
