% Forgejo CI workflow facts verified while repairing PR #243 on 2026-10-24.

% 2026-12: the monolithic gate was split into four parallel jobs (shell-scripts,
% literate-ert, qtile, pi-rlm-ops); image-progress-tests and logos gate on all four.
% The actionlint step stays in shell-scripts.
workflow_gate('Nix / shell-scripts + literate-ert + qtile + pi-rlm-ops', '.github/workflows/nix.yml').
workflow_linter('Nix / shell-scripts', actionlint, 'v1.7.12').
workflow_linter_digest('v1.7.12', '8aca8db96f1b94770f1b0d72b6dddcb1ebb8123cb3712530b08cc387b349a3d8').

% The runner job container has no /var/run/docker.sock. Docker-based
% devops-actions/actionlint failed after checkout; the pinned binary runs
% directly in that container and preserves the lint gate.
runner_constraint('Nix / shell-scripts', no_docker_socket).
workflow_fix('Nix / shell-scripts', pinned_actionlint_binary).

% The logos Home Manager gate forces these pinned sources. Public Forgejo
% URLs let an unauthenticated runner fetch the exact commits.
ci_source_fetch('Nix / logos', quasar, public_forgejo).
ci_source_fetch('Nix / logos', star_lang, public_forgejo).

% Nix logos setup fails before checkout when Cachix resolves against the
% runner default data.forgejo.org; that host has no Cachix repositories.
workflow_fix('Nix / logos', fetch_versioned_upstream_cachix_as_local_actions).

workflow_failure('Nix / logos', monolithic_flake_evaluation_exceeds_2_gib_container_cap).
workflow_fix('Nix / logos', evaluate_each_check_and_package_in_separate_process).

% Facts verified while repairing PR #353 on 2026-11-16.
%
% data.forgejo.org redirects cachix/* to code.forgejo.org, which no longer
% hosts install-nix-action or cachix-action; every step using the short
% cachix/* names failed at action clone time. Fix: clone from github.com into
% .github/ci-actions/ and use local uses: paths (applied to llm-log-qtile,
% gptel-tool-results, main, prolog-rlm-tool, iso, update-flake in PR #353).
workflow_failure(all_workflows, cachix_actions_missing_from_data_forgejo_org).
workflow_fix(all_workflows, clone_cachix_actions_from_github_as_local_actions).

% The runner rewrites actions/checkout fetches of external repositories
% through its internal git proxy http://172.30.0.1:3100/<owner>/<repo>,
% which 404s repos not present in its cache (karthink/gptel,
% lost-rob0t/prolog-rlm). Plain `git clone https://github.com/...` run steps
% are NOT rewritten and work; replace checkout-action external checkouts
% with a --no-checkout clone plus pinned-sha checkout.
workflow_failure(external_repo_checkouts, runner_git_proxy_404s_uncached_repos).
workflow_fix(external_repo_checkouts, plain_git_clone_run_step_with_pinned_sha).
% actions/setup-node@v4 is not in the runner proxy cache either (PR #341
% revival, 2026-11-25): the short ref failed at clone time while
% actions/checkout@v4 works (cached). Same fix: plain git clone from
% github.com into .github/ci-actions/setup-node, then a local uses: path.
% Pin a real ref that exists upstream (--branch v4 resolves: setup-node
% carries a v4 tag).
workflow_failure(actions_setup_node, runner_git_proxy_404s_uncached_action).
workflow_fix(actions_setup_node, clone_setup_node_as_local_action).

% 2026-12-29: qtile axis green on the real runner — the old suite insertion
% plumbing (one upsert_sample per 20k-bucket fixture) dominated CI time.
% Fixture batches inserts into one connection + one transaction; the whole
% suite runs in ~1.4s locally and ~1m20s on the runner. Run 19496:
% shell-scripts/literate-ert/qtile/pi-rlm-ops all success, plus
% image-progress-tests; logos skipped by design (GitHub-only).
workflow_cache_fix(all_workflows, vendored_actions_cache_fail_soft).
workflow_gate_evidence('Nix / shell-scripts + literate-ert + qtile + pi-rlm-ops', green_run_19496).
