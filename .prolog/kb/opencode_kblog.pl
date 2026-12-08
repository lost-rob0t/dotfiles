% kblog — end-of-turn session KB serialization (verified 2026-12-07).
% Goal: every OpenCode session lands as ONE private audited Org document in
% the gpt-todos org-roam workspace, without relying on model compliance.

% Trigger chain.
plugin(kblog, 'opencode/plugins/kblog/index.ts').
plugin_trigger(kblog, 'session.idle').
plugin_action(kblog, 'opencode-session-to-org <sessionID>').
plugin_guard(kblog, inflight_per_session).
plugin_guard(kblog, cooldown_per_session, 20000).
plugin_env_off(kblog, 'KBLOG_DISABLE').
plugin_env_cooldown(kblog, 'KBLOG_COOLDOWN_MS').
plugin_nudge(kblog, context_hook,
    'end-of-turn KB policy: .prolog/kb via prolog-project-kb; shared Org via kb-ingest').

% Serialization path (audited writer only).
session_document_path('ai/sessions/<YYYY>/<MM>/<YYYYMMDD>-<session-id>.org').
session_document_id(session_id).
session_writer('kb-roam-write-document', in_place, sha256_guarded).
session_source('opencode-session:<session-id>', stable).  % stable SOURCE prevents per-turn growth
session_update_preserves(['ID', 'AI_TAG']).
session_never_serializes(reasoning_parts).
session_skip(no_user_turns).
session_export_default(raw).          % sanitized stubs are useless as KB
session_export_mode(sanitize, '--sanitize', 'opencode-session:<id> (sanitized export)').

% Deployment.
owns('nix/home-manager/mods/opencode-kblog.org', 'opencode-kblog.nix').
enables(opencodeKblog_enable, 'systems/desktop/home.nix').
depends(kblog, kbRoam_enable, 'opencode-session-to-org CLI comes from kb-roam.nix').

% emacsclient env contract (bug class fixed 2026-12-07 in kb-ingest,
% opencode-session-to-org, roam-censor, roam-publish):
% emacsclient --eval does NOT forward the client environment to the daemon.
% Every KB_ROAM_* variable must be re-set server-side via a generated form
% file; returning values must go through a setq variable read by the outer
% emacsclient --eval form, never through a discarded (progn ... t).
failure_mode(emacsclient_env_forwarding,
    'client env vars are invisible server-side; getenv-based forms read the daemon env and silently target the real workspace or fail with missing-var errors').
failure_mode(daemon_env_residue,
    'each form run setenvs KB_ROAM_* in the SHARED daemon and the value persists; forms clear KB_ROAM_ROOT/PUBLISH_ROOT/MANIFEST before forwarding, and tests reset the daemon env on exit, otherwise the next caller silently targets the previous run tmp root (seen 2026-12-07: session synced into a leftover test root)').
failure_mode(emacsclient_result_capture,
    '(progn (load-file form) t) discards the form value; only a variable read in the outer --eval form returns data to the caller').

% Verification.
check('tests/kblog-trigger.mjs', 'nix build .#checks.x86_64-linux.kblog-trigger').
check('tests/kb-roam-session.sh', 'end-to-end chain: fake opencode CLI -> export -> elisp sync -> org document').
check('bash scripts/check-literate-sync', 'opencode-kblog.org tangles to opencode-kblog.nix').
