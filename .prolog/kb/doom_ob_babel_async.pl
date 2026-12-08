% Doom ob-babel async + OpenCode plugin deployment facts (verified 2026-12-08).

% ob-async executes src blocks in a BARE -Q child emacs; ob-async injects
% every org-babel.* variable and re-runs org-babel-do-load-languages with
% the full alist inside the child. One missing ob-<lang> package aborts
% the whole block there; the parent only sees it through the
% async-when-done process sentinel.
ob_async_child_mechanism('bare -Q child + injected org-babel alist + do-load-languages re-run').
ob_async_child_init_seam('async.el async-child-init: a file loaded in every child before the lambda').
ob_async_child_fix('lisp/ob-async-child-init.el: require ob-shell + ignore-errors do-load-languages, children only').

% Phantom babel alist entries abort the PARENT chain too: doom swallows
% the startup error, but every language listed AFTER the missing one
% never loads in the parent (makefile/c were silently dead while
% (graphql . t) referenced the uninstalled ob-graphql).
babel_alist_requires_every_entry_installed(true).
babel_phantom_entries_removed('graphql, ffuf (no package, no blocks anywhere; roam hacking notes reference graphql/ffuf blocks that never worked)').

% org 9.8.9 ob-shell ships native :async comint support (needs :session);
% ob-async remains the path for session-less long-running blocks.
ob_shell_native_async('org 9.8.9 comint async, requires :session').

% Operator etiquette: emacsclient --eval on a daemon busy with org-babel
% blocks HANGS the client (exit 124). Never poke the live daemon with
% evals while long-running blocks execute; diagnose from files instead.
emacs_daemon_probe_rule('no emacsclient evals while async blocks run (operator report 2026-12-08)').

% OpenCode 2.4.1 AND 2.4.4 do not load hook plugins from the plugins
% config array: plain absolute paths, file:/// URLs, and package.json
% exports variants are all inert (verified via standalone canaries).
% Project .opencode/plugins/<name>/ auto-loads reliably, but ONLY as a
% REAL directory - symlinked plugin dirs are skipped by the loader.
opencode_plugin_array_local_dirs_broken('2.4.1 + 2.4.4, path/file://, with and without package.json').
opencode_plugin_working_deploy('project .opencode/plugins/<name>/ as a real copied directory').
opencode_guard_deploy_tool('opencode-guard-init (home.packages): copies agentworktree+rmguard into a repo; re-run to refresh').

% The agentworktree guard denied its own author once: a redirect into
% .git/info/exclude during deployment. .git metadata is plumbing, not
% working-tree content, so the classifier exempts paths under <repo>/.git.
agentworktree_git_metadata_exempt(true).
agentworktree_live_proof('standalone probe: write denied in primary checkout; the model then created ~/git/worktrees/zarathushtra-probe-enforce per the taught workflow (worktree + branch removed after the probe)').
