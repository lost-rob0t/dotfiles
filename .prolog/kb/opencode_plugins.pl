% OpenCode V2 hook plugins: contract, session classification, and the
% agent-worktree enforcement architecture (verified 2026-12-08).
%
% Sources: @opencode/plugin 2.4.6 dist/promise/tool.d.ts (ToolHooks),
% @opencode/schema/dist/session.d.ts, live API inspection
% (/api/session/<id> shows location.directory; subagent rows carry
% parentID), and the deployed rmguard + agentworktree plugins.

% Local hook plugins live one directory deep with a single entry file;
% the dotfiles opencode.hookPlugins attrset installs them and adds the
% directory to programs.opencode.settings.plugins.
plugin_layout('opencode/plugins/<name>/index.ts').
plugin_entry_shape('export default { id, async setup(ctx) }').
hook_registration('ctx.tool.hook("execute.before"|"execute.after", callback)').

% execute.before event: {tool, sessionID, agent, messageID, id, input}.
% input is mutable; throwing an Error denies the call and the message is
% returned to the model as the tool error (rmguard precedent).
deny_mechanism('throw Error from execute.before; message teaches the compliant path').

% Session classification: parentID absent means top-level; subagent
% sessions inherit the parent's location.directory.
plugin_api_field('ctx.session.get({sessionID})', 'location.directory + parentID').
plugin_api_field('session.parentID absent', 'top-level session').

% Path-registered plugins (plain path entries in the plugins list) get NO
% options object; configuration arrives via environment variables read at
% module load (agentworktree reads GIT_WORKTREE_ROOT / defaults to
% ~/git/worktrees). ESM import hoisting means harnesses must set such env
% vars BEFORE a dynamic import, never after a static one.
plugin_options_only_via_object_form(true).
harness_env_order('set env before await import("./plugin.mjs")').

% agentworktree invariant: a mutation whose resolved target lands inside
% the session repo's primary worktree (entry zero of
% `git worktree list --porcelain`) is denied for every session type;
% linked worktrees are always free.
agentworktree_invariant(primary_checkout_agent_read_only).
agentworktree_primary_detector('git worktree list --porcelain entry zero').
agentworktree_gates([file_tool_paths, shell_command_words, delegation_pins_worktree_path]).
agentworktree_readonly_exempt_agents([explore, kb-audit, kb-ingest]).
agentworktree_limit('interpreter mutations (python3 -c, compilers) are not statically classifiable').

% Verification gates for hook plugins.
plugin_check('nix build .#checks.x86_64-linux.agentworktree-classifier').
plugin_check('nix build .#checks.x86_64-linux.rmguard-classifier').
plugin_check('bash scripts/check-literate-sync').
