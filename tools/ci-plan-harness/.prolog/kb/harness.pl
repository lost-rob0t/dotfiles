%% Project KB for the CI plan harness (prolog-rlm project_kb convention).
:- module(ci_project_kb, [project_kb_snapshot/2, harness_fact/1]).

%% harness_fact/1 is the durable project knowledge exported as a project KB
%% snapshot to planners/verifiers.
harness_fact(harness_version('0.1.0')).
harness_fact(harness_domain(changed_files_to_ci_plans)).
harness_fact(harness_tool(ci_select_plans)).
harness_fact(harness_tool(ci_validate_plan)).
harness_fact(harness_tool(ci_run_plan)).
harness_fact(harness_tool(ci_project_kb)).
harness_fact(harness_tool(ci_kb_stats)).
harness_fact(typed_plan_tool(ci_run_plan)).
harness_fact(typed_plan_invariant(strictly_neuro_symbolic)).
harness_fact(typed_plan_invariant(symbolic_validation_before_execution)).
harness_fact(typed_plan_invariant(trusted_kb_commands_only)).
harness_fact(ci_kb_template(plan)).
harness_fact(ci_kb_template(objective)).
harness_fact(ci_kb_template(policy)).
harness_fact(ci_kb_template(capability)).
harness_fact(ci_objective_metric(hits)).
harness_fact(ci_objective_metric(cost)).
harness_fact(ci_objective_metric(risk)).
harness_fact(ci_objective_metric(coverage)).

project_kb_snapshot(
    project_snapshot{
        project: ci_plan_harness,
        revision: '0.1.0',
        source: project_kb,
        coherence: coherent
    },
    Facts
) :-
    findall(Fact, harness_fact(Fact), Facts).
