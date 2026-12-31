% Durable dotfiles knowledge base.
% Load every focused KB file from here:
%   ?- consult("index").
%
% Raw per-run execution state lives in .prolog/runs/ (untracked).

:- multifile invariant/2.
:- multifile repair_recipe/2.
:- multifile failure_mode/2.
:- multifile infra_quirk/2.
:- multifile owner/2.
:- multifile deployment_path/2.
% literate_pair/2 facts live in literate_sync.pl (registry) and
% starintel_conky.pl; without multifile, the later file's static
% redefinition silently abolished the earlier registry's facts.
:- multifile literate_pair/2.
% Fact relations shared across KB files; declaring them multifile keeps
% facts from later files from silently abolishing earlier ones.
:- multifile behavior/2.
:- multifile override_note/2.
:- multifile regression_test/2.
:- multifile tasks_org_blocks/1.
:- multifile nix_package/2.
:- multifile fix/2.

:- consult("home_manager_ownership").
:- consult("starintel_admin").
:- consult("nixpkgs_deprecations").
:- consult("literate_sync").
:- consult("gpt_todos_sync").
:- consult("forgejo_ci").
:- consult("prolog_verify_usage").
:- consult("cluster_ops_infra").
:- consult("opencode_commands").
:- consult("opencode_providers").
:- consult("opencode_plugins").
:- consult("doom_ob_babel_async").
:- consult("agentprolog").
:- consult("opencode_worker").
:- consult("emacs_entrypoint").
:- consult("android_doom_reuse").
:- consult("zara_deployment").
:- consult("zara_voice_validation").
:- consult("zara_pairing").
:- consult("llm_log").
:- consult("divergence_incidents").
:- consult("desktop_pointer_incidents").
:- consult("forgejo_remotes").
:- consult("kb_hygiene").
:- consult("worktrees").
:- consult("zara_experts_opencode").
:- consult("agent_rules").
:- consult("agent_issues").
:- consult("qtile_rules").
:- consult("distro_release").
:- consult("doom_gptel_backends").
:- consult("profile_wipe_incident").

:- consult('qtile_monitors.pl').
:- consult('termux_swipl_quirks.pl').
:- consult('pi_extensions.pl').
:- consult("writers").
:- consult("repository_writer").
:- consult("starintel_conky").
:- consult("pi_extension").

:- consult("chatgpt_desktop").
:- consult("osint_ops").
:- consult("llm_tools").
:- consult("pdf2epub").
:- consult("yacy_websearch").
