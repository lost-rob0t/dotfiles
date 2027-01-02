% Global OpenCode command system architecture (verified 2026-09-13).

% Four layers; strict dependency direction downward.
layer(slash_commands).
layer(skills).
layer(scripts).
layer(workers).
depends_on(skills, slash_commands).
depends_on(scripts, skills).
depends_on(workers, skills).

% Canonical sources.
literate_source('nix/home-manager/mods/opencode.org', 'nix/home-manager/mods/opencode.nix').
generated_commands_dir('~/.config/opencode/commands').
global_skills_checkout_env('OPENCODE_GLOBAL_SKILLS_CHECKOUT').
global_skills_checkout_default('~/Documents/AI/skills').

% Worker contract: opencode-worker from the skills repo, installed on
% PATH as packages.<system>.opencode-worker (flake output of the
% skills input).
worker_contract(stdin_task, stdout_result, stderr_diagnostics, preserved_exit_status).
worker_hard_rule('model/version/variant/agent-selected children MUST launch through opencode-worker').
worker_model_map('astra-medium', 'openai/gpt-6-astra', medium).
model_resolution_probes('opencode models').

% Hosting workflows.
provider_for('github.com', gh).
provider_for('git.starintel.actor', forgejo_api).
merge_on_green_invariant('merged commit must be the exact verified head; head change invalidates green evidence').
merge_on_green_exit(0, merged).
merge_on_green_exit(2, configuration).
merge_on_green_exit(3, provider_failure).
merge_on_green_exit(4, blocked_or_timeout).
merge_on_green_exit(5, rate_limited).

% Verification gates for the command system.
command_check('nix build .#checks.x86_64-linux.opencode-commands').
command_check('bash scripts/check-literate-sync').
command_name_regex('^[A-Za-z0-9][A-Za-z0-9._-]*$').

% OpenCode 2 CLI config migration (verified 2026-11-13, slice S2a).
opencode_cli_option('programs.opencode.cli', upstream_home_manager).
opencode_cli_file('~/.config/opencode/cli.json').
opencode_cli_schema('https://opencode.ai/v2/cli.json').  % auto-added by the upstream option
opencode_tui_retired('OpenCode 2 ignores tui.json; setting programs.opencode.tui with a v2 package triggers an upstream warning').
opencode_cli_theme_gate('gate the whole theme attr with mkIf outrun.enable; a leaf-level theme.name = mkIf ... leaks theme = {} into the merged option value').
opencode_cli_migration(app_owned_file_collides, 'move an unmanaged regular cli.json aside once before the first switch; OpenCode also rewrites cli.json from the TUI so declarative values win on each activation').
opencode_debris_cleanup(home_activation, 'opencodeLegacyDebris').
opencode_debris_cleanup(removes, ['package.json', 'bun.lock', 'opencode.jsonc']).
opencode_debris_cleanup(guard, 'regular foreign files only; never symlinks').
opencode_debris_cleanup(node_modules, 'real directory with npm .package-lock.json or pnpm .modules.yaml marker only').
opencode_debris_cleanup(known_leftover, 'package-lock.json exists live but is outside the approved removal set; operator decides').
command_check('nix build .#checks.x86_64-linux.ai-client-theme --no-link').

% Intentionally non-mirrored OpenCode surfaces (secrets and runtime state;
% durable policy from Forgejo #350, recorded 2026-11-12). Never import these
% into nix/dotfiles or Home Manager modules.
opencode_not_mirrored('~/.config/opencode/service.json',
    'auto-generated background-service password: per-machine secret, never mirror, commit, or inline in a Home Manager module').
opencode_not_mirrored(oauth_mcp_credentials,
    'provider OAuth tokens and MCP credentials live outside opencode.json by design and are provisioned interactively; never represent them declaratively').
opencode_not_mirrored('~/.local/share/opencode/',
    'runtime sessions, state, and local database in XDG data home; runtime data belongs to the machine, not the dotfiles').
opencode_not_mirrored(config_root_npm_debris,
    'package.json, bun.lock, and node_modules in the config root are vestigial V1 npm debris; V2 plugin dependencies are declared through plugins in opencode.json with npm version pins').
opencode_mirror_rule(never_import_excluded_surfaces).
opencode_mirror_rule(never_commit_secrets_or_inline_service_json_in_modules).
opencode_mirror_gate('bash tests/opencode-nonmirror.sh').
opencode_mirror_gate('nix build .#checks.x86_64-linux.opencode-commands').

% Skills-repo verification entry point: hermetic pytest suite.
skills_repo_tests('python3 -m pytest tests/ -q').
