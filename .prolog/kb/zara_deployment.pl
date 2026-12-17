zara_deployment_owner(home_manager, 'unseen@flake').
zara_deployment_input(zara, 'flake.lock').
zara_deployment_services(['zara-server.service', 'zara-pair.service', 'zara-wake.service', 'zara-desktop.service']).
zara_deployment_dependency(qwen3_tts_service, zara_tts_provider, 'http://127.0.0.1:7860').
zara_runtime_state(enabled, date('2026-11-02'), operator_request).
qwen3_tts_state(disabled, date('2026-11-02'),
    operator_decision('tts container implicated in the crash investigation; zara runs without voice')).
zara_deployment_invariant(preserve_other_dirty_lock_inputs).
zara_deployment_invariant(compare_service_execstart_to_evaluated_package).
zara_startup_observation(wake_may_retry_before_daemon_ready).
zara_startup_observation(pair_may_fail_before_control_socket_exists).

%% Deployed 2026-11-17 on flake host (verified, gen165, zarathushtra-full k1hmv0w5):
%% flake input zara pin bumped 034d6b23 -> cd6bde72 (314 commits); other lock
%% inputs preserved; [tts] provider llamacpp in hand-managed config.toml
%% (engine defaults cover binary/model/mmproj/ngl; pocket-tts GGUFs on disk).
zara_deployment_trap(systemd_dropin_execstart_override,
    '~/.config/systemd/user/<unit>.service.d/override.conf silently pins a stale
     binary over every HM generation (server+wake pinned 2026-09-27 old pin);
     KB invariant compare_service_execstart_to_evaluated_package cannot pass
     until such drop-ins are removed; archive to /tmp before rm -r the .d dir').
zara_deployment_state(active, date(2026, 11, 17),
    [zara-server, zara-pair, zara-wake, zara-desktop],
    execstart(k1hmv0w5zarathushtra_full, remote_tcp_6060_securitydir)).

%% Deployed 2026-12-16 on flake host (verified, gen205, zarathushtra-full
%% dz1i13xm): flake input zara pin bumped d9ed7f769 -> 6c9bc7fdf (#639
%% wire-floor: ZARA/1 v3 negotiation + oldest-client decode gate, release
%% 0.5.4/versionCode 12, unified release signing; #641 runner env CI fix);
%% other lock inputs preserved (only zara node changed); services restarted
%% healthy after clearing two stale manual instances (see trap below).

%% Deployed 2026-12-17 on flake host (verified, gen209, zarathushtra-full
%% dpz5cd68): flake input zara pin bumped 6c9bc7fdf -> 61ead63d6 (operator
%% batch #647-#661: Prolog slash commands + /goal, background runs, subagents
%% with deny-by-default child tool policy, reasoning stream, transcript
%% expansion); server, pair, desktop, wake all active; 6060 listening; new
%% [BackgroundRuns] seam visible in server journal at startup.
%%
%% New reusable deploy path: global skill zara-deploy (skills input ->
%% 05f984b6) whose script records last-good revert points and automates
%% checkout ff-update -> flake.nix rev pin bump -> lock refresh ->
%% home-manager switch -> trap-aware restart -> unit/port verification.
%% Invokable blocks added to ~/.dotfiles/tasks.org (deploy/status/revert).
%% Revert point for this deploy: pin 6c9bc7fdf, binary dz1i13xm (gen205),
%% stored in ~/.local/state/zara-deploy/last-good.json; `zara-deploy revert`.
%%
%% Forgejo outage during deploy (git.starintel.actor unreachable on ssh:22
%% and https:443): `nix flake update <input>` failed, so both changed nodes
%% (zara, skills) were locked from LOCAL checkouts via
%% `nix flake lock ~/.dotfiles --override-input <name>
%% git+file://<checkout>?rev=<sha>`; locked.url is file:// until re-resolved.
%% Editing the flake.nix rev AFTER seeding the lock makes the node stale
%% (original != declaration) - re-run the override after the flake.nix edit,
%% which the zara-deploy refresh_lock fallback now does automatically.
%%
%% Post-outage canonicalization (2026-12-17, forgejo recovered): `nix flake
%% update zara` re-locked the zara node canonically (same rev 61ead63d6; the
%% URL rev pin held). The skills node STAYS file:// for now: the forgejo
%% skills mirror lags github (tip 1a9a67df vs pushed 05f984b6); re-run
%% `nix flake update skills` only after the mirror catches up, or the pin
%% regresses and uninstalls the zara-deploy skill on the next switch.
%%
%% zara-pair.service failed once during HM activation (upstream #644 again);
%% zara-deploy restart-after-control-socket recovered it. Pre-existing failed
%% units at switch time (unrelated): farm-night-batch.service,
%% home-manager-updater.service. Skills flake.nix skill set is an explicit
%% allowlist: a new skills/<name>/ dir is NOT installed until registered in
%% the skills flake (cost one extra switch to discover).
zara_deployment_state(active, date(2026, 12, 17),
    [zara-server, zara-pair, zara-wake, zara-desktop],
    execstart(dpz5cd68zarathushtra_full, remote_tcp_6060_securitydir)).
zara_deployment_state(active, date(2026, 12, 16),
    [zara-server, zara-pair, zara-wake, zara-desktop],
    execstart(dz1i13xmzarathushtra_full, remote_tcp_6060_securitydir)).

%% Trap (verified 2026-12-16, two distinct stale-instance failure modes after
%% operator-launched pre-pin processes survived unit restarts):
%% 1. lock takeover: a manually launched zara.server from an older env keeps
%%    /run/user/1000/zarathushtra/zara-server.lock; every post-switch unit
%%    start fails exit 2 "another zara-server owns the lock" and systemd
%%    shows activating (auto-restart) while the STALE instance keeps serving
%%    6060 (clients appear connected but the declarative server is down).
%%    Fix: stop unit, TERM the stale pid (cmdline python -m zara.server),
%%    start unit, then restart pair after zara-control.sock appears.
%% 2. desktop single-instance takeover: zara-desktop relays
%%    DesktopControlAlreadyRunning to a live owner of
%%    zara-desktop-control.sock and exits 0 (Result=success, no restart).
%%    An orphaned manual `python -m zara.desktop.app` therefore makes the
%%    systemd unit look permanently inactive-but-clean. Probe with
%%    `ss -xlp | grep zara-desktop-control` (ps grep misses the dot-form
%%    cmdline), TERM the orphan, restart the unit.
%% Detection heuristic for both: pre-switch pid + store env in the lock/
%% socket owner cmdline, socket mtime predating the switch.
%% Also seen twice on 2026-12-16: a no-delta `home-manager switch` re-run
%% stopped zara-desktop.service without starting it again (clean stop, no
%% start line in the unit journal); a manual `systemctl --user start
%% zara-desktop.service` restores it. Check desktop after every switch.
zara_deployment_trap(stale_manual_instance_takeover,
    'operator-launched zara.server / zara.desktop.app processes from older
     envs survive unit restarts: the lock owner crashes the new server with
     exit 2, the control-socket owner makes every new desktop exit 0 via the
     already-running relay; kill the stale pids before judging a new pin').

%% Upstream issues filed 2026-12-16 from this session (zara @ 6c9bc7fdf).
zara_upstream_issue(644, pair_startup_race, 'zara-pair.service hard-fails when activated before zara-server creates the control socket; 5 occurrences across 2026-12-15/16 switches; needs retry/backoff or After= ordering').
zara_upstream_issue(645, desktop_relay_inactive, 'zara-desktop relay-exit 0 to an orphaned control-socket owner leaves the systemd unit inactive (Restart=on-failure cannot recover); operator-launched python -m zara.desktop.app shares the default runtime dir').
zara_server_degraded_scope(llm_credentials_only,
    'OPENROUTER_API_KEY not wired into server unit env; voice+Prolog unaffected').

%% Enabled-state check contract (verified 2026-11-02 re-enable on flake):
%% checks.zara-server and tests/zara-server.nix assert the flake profile
%% ExecStart carries --remote-endpoint tcp://0.0.0.0:6060 + --security-dir,
%% never a primary ' --endpoint ', and the shared desktop profile binds no
%% remote endpoint. checks.zara-all-plugins asserts every pinned registry
%% plugin lands in home.packages plus its discovery and <name>/lib files.
%% tests/zara-workflows.sh greps desktop home.nix for workflows.enable=true,
%% plugins enableAll=true, and qwen3-tts enable/autoStart=false markers
%% (TTS stays disabled while Zara runs).
zara_check_contract(enabled, ['zara-server', 'zara-all-plugins', 'zara-workflows.sh']).
zara_check_swap_rule(disabled_enabled_toggle,
    [flake_nix_check_name, tests/zara-server.nix, tests/zara-workflows.sh,
     docs/wiki/zara.org, docs/wiki/index.org]).
zara_profile_layout(shared_desktop, 'nix/home-manager/systems/desktop/home.nix').
zara_profile_layout(host_listener, 'nix/home-manager/systems/flake/home.nix').

%% Local development toggle (verified 2026-10-20): zara-dev off stops+disables
%% server/pair/desktop/wake (--with-tts adds qwen3-tts); disable is temporary,
%% next home-manager activation reconciles units back to declarative state.
zara_dev_toggle(off, units([server, pair, desktop, wake]), optional(tts)).
zara_dev_toggle(on, enable_now, activation_reconciles_disabled_units).

%% Non-fatal plugin startup failures observed 2026-10-20 with the pinned
%% registry (149b5bff): daemon stays active; plugins.manager only warns.
zara_plugin_startup_failure('zara-aidot', module_not_found('matter_server'),
    scope(pinned_registry_packaging_gap)).
zara_plugin_startup_failure('zara-discord', improper_token_passed,
    scope(secrets_env_token_invalid_or_absent)).

%% Upstream issues filed 2026-11-03 from the flake deploy session (zara @ 034d6b23).
zara_upstream_issue(1527, startup_degraded_warning, 'optional OpenAI credentials absent marks whole runtime degraded').
zara_upstream_issue(1528, kb_intents_discontiguous, 'python_skill_intent/3 needs :- discontiguous (intents.pl:121 vs :160)').
zara_upstream_issue(1492, voice_ingress_queue_full, 'evidence comment added: 13 terminal failures/90min with tts endpoint disabled').
