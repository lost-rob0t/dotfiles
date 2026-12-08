% prolog_verify_usage.pl -- verified gotchas for using prolog-verify in this
% repository. Discovered during the land-ade-master run, 2026-12-07.

% Hand-appending requirement/2 with a double-quoted string ("...") inside
% command(Argv) leaves the requirement permanently 'unknown': prolog-verify
% observe records argv as single-quoted atoms, and SWI strings never unify
% with atoms, so requirement_result/3 finds no matching observation and the
% gate reports 'unknown'. Register requirements through the tool instead:
%   prolog-verify require --id <id> -- <argv...>
% whose atom() writer stores single-quoted atoms that match observations.
verify_usage_rule(requirements_registered_via_require_tool_never_hand_edited).
verify_usage_rule(facts_kb_strings_do_not_unify_with_observed_atoms).

% observe() refuses to record (incomplete_observation + raise) when the
% worktree digest changes during the observed command. Before recording
% evidence, finish ALL repo-side writes first: KB edits, handoff.pl, run
% journals in .prolog/runs/ are digest-excluded, but tracked files under
% .prolog/kb/ and .prolog/handoff.pl are not.
verify_usage_rule(no_repo_writes_while_observations_record).

% -f .prolog/verify.pl runs :- initialization(main, main), which always
% halts; a custom -t goal then dies with a confusing
% create_prolog_flag uninstantiated-arguments error. To query requirement
% status interactively, load with -l and drive from -g:
%   swipl -q -l .prolog/verify.pl -g 'forall(requirement(Id,_),
%     (requirement_status(Id,S,_), format('~w: ~w~n',[Id,S])))' -t 'halt(0)'
verify_usage_rule(query_verify_state_via_load_not_script_mode).
