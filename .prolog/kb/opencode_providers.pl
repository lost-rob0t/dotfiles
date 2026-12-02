% OpenCode provider wiring on flake: how custom providers are configured,
% verified, and the debugging traps around the shared background service.
% Provenance: feature/opencode-nanogpt-provider branch, 2026-12-01, verified
% end-to-end with the nano-gpt provider (401 from upstream with placeholder
% key proves config -> baseURL -> auth -> request path).

:- multifile infra_quirk/2.
:- multifile repair_recipe/2.

% `opencode models` (and other CLI reads) resolve a server connection to the
% SHARED background service, which serves the LIVE ~/.config/opencode config.
% Redirecting XDG_CONFIG_HOME/XDG_DATA_HOME for the CLI process does NOT
% redirect the model list: the env vars only affect client-side file reads.
infra_quirk(opencode_models_uses_shared_service,
    "opencode models with redirected XDG_* still lists the live config's providers; use `opencode --standalone models` to test a throwaway config").

% Recipe: verifying an opencode.json provider change without touching the
% live generation or the user's running sessions.
repair_recipe(opencode_provider_verify_recipe,
    ["nix build .#homeConfigurations.\"unseen@desktop\".activationPackage --no-link",
     "copy $out/home-files/.config/opencode/opencode.json into a temp XDG_CONFIG_HOME/opencode/",
     "cp the real ~/.local/share/opencode/auth.json into temp XDG_DATA_HOME/opencode/auth.json",
     "XDG_CONFIG_HOME=<tmp> XDG_DATA_HOME=<tmp> opencode --standalone models",
     "expect 401/AI.Error.Authentication from upstream with a placeholder key: that proves the request path"]).

% Config provider entries whose id matches a models.dev registry id merge
% with the registry catalog: options override, models inherit. nano-gpt
% (600+ models) needs NO explicit models list, only baseURL + apiKey.
infra_quirk(opencode_registry_provider_merge,
    "a `provider.<id>` config block merges with the models.dev registry entry by id; registry models appear without declaring `models` (verified for nano-gpt with opencode --standalone)").

% NanoGPT (nano-gpt.com) surfaces auth failures for bad keys as
% AI.Error.Authentication with message "Invalid session" — not a 401 string;
% do not mistake it for an opencode session/database problem.
infra_quirk(nanogpt_invalid_session_is_bad_key,
    "nano-gpt upstream rejects a wrong API key with \"Invalid session\" (AI.Error.Authentication), which reads like an opencode session bug").
