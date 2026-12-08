%% llm_tools.pl -- the gptel tool stack (ai-todo, todo-diff, ai-gptel-tool).
%% Promoted 2026-12-07 from the gptel-tools-overhaul run: canonical module
%% layout, registration contract, and the failure modes the overhaul fixed.

canonical_module(ai_todo, 'lisp/llm/ai-todo.el',
    'canonical org-ql query/format core, CRUD, clocking, and the productivity gptel tools; feature ai-todo matches the filename so (require (quote ai-todo)) works').
canonical_module(todo_diff, 'lisp/llm/todo-diff.el',
    'transactional subtree editing tools; requires ai-todo for file resolution and unique-heading lookup').
canonical_module(ai_gptel_tool, 'lisp/llm/ai-gptel-tool.el',
    'shared dedupe-safe gptel tool registration: ai/gptel-register-tool clears name and alias entries before gptel-make-tool').
canonical_module(ai_sced, removed,
    'deleted 2026-12-07: its query/format pipeline duplicated ai-todo; the live function moved to ai-todo.el and its todo_query/todo_today tools were re-registered there').

tool_registration_contract(shared_helper,
    'every gptel tool in this repository registers through ai/gptel-register-tool; registration is idempotent so module reloads never duplicate registry entries').

invariant(llm_tool_registry_dedupe,
    'double-loading any tool module leaves exactly one gptel--known-tools entry per tool name; asserted by scripts/check-llm-elisp before the ERT suite runs').
check(check_llm_elisp,
    'scripts/check-llm-elisp batch-loads the full llm stack with straight repos on load-path, asserts registry dedupe, and runs the llm ERT suite; exit 0 is the gate for lisp/llm changes').

failure_mode(json_serialize_symbol_keys,
    'json-serialize requires interned (symbol) keys on alists; string keys throw wrong-type-argument symbolp, which silently broke every todo-diff JSON tool result until 2026-12-07').
failure_mode(org_planning_single_line,
    'org parses only the first planning line after a heading; writing SCHEDULED and DEADLINE on separate lines hides DEADLINE from org-ql, so ai/todo-write emits both keywords on one line').
failure_mode(org_ql_ts_today,
    'org-ql (ts today) plist-destructures to no keys and degenerates to (ts) any-timestamp; the exact-day form is (ts :on today)').
infra_quirk(elisp_zero_truthy,
    'integer 0 is truthy in elisp, so cl-loop count over numeric totals counts rows instead of values; use cl-loop sum for numeric aggregation').
fix(rlm_start_lazy_key,
    'ai/prolog-rlm--start must not fetch ai/llm--api-key before the swipl check: eager auth-source lookup let gpg failures throw out of a tool whose contract is to call back once; fixed 2026-12-07 with lazy key fetch plus a condition-case around configuration resolution').
