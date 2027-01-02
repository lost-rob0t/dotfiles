%% agent_issues.pl -- the operator issue ledger, as facts.
%%
%% Every issue the operator reports to an agent MUST be recorded here
%% (same session, while evidence is fresh), and every diagnosis MUST
%% start by querying these records instead of model memory. Machine
%% evidence outranks operator recollection; recollection is recorded
%% as recollection, never silently upgraded to evidence (see the
%% 2026-12-01 correction lesson in desktop_pointer_incidents.pl).
%%
%% Query families (add to the discontiguous list when extending):
%%   agent_issue(Id, Date, Surface, Signature, Status)
%%   agent_issue_evidence(Id, Facts)
%%   agent_issue_root_cause(Id, Cause)          % only machine-confirmed causes
%%   agent_issue_hypothesis(Id, Cause, Status)  % unconfirmed suspects
%%   agent_issue_resolution(Id, Resolution)
%%   agent_issue_outcome(Id, Outcome, Note)

:- discontiguous([agent_issue/5, agent_issue_evidence/2,
                  agent_issue_root_cause/2, agent_issue_hypothesis/3,
                  agent_issue_resolution/2, agent_issue_outcome/3]).

%% ---- ISSUE-0024: auto-save recovery banner in daily Org files ----
%% Operator described this as a backup-file warning, but the running Doom
%% instance had `make-backup-files' nil and an auto-save file newer than
%% ~/Documents/Notes/org/daily/2026-12-29.org. The verified warning path is
%% Emacs after-find-file's "has auto save data; consider M-x recover-this-file"
%% message. Preserve autosave/recovery and suppress just this banner for files
%% below org-directory/daily; do not alter backup policy globally.
agent_issue(org_daily_autosave_recovery_banner_2026_12_29, 2026_12_29, doom_org,
    signature(daily_note_visit_warns_about_newer_autosave_data), resolved).
agent_issue_evidence(org_daily_autosave_recovery_banner_2026_12_29,
    [make_backup_files_nil_in_running_doom,
     auto_save_file_newer_than_daily_org_file,
     after_find_file_emits_recover_this_file_banner,
     ert_daily_scope_and_message_filter_tests_passed,
     literate_sync_passed]).
agent_issue_root_cause(org_daily_autosave_recovery_banner_2026_12_29,
    stale_auto_save_data_triggers_after_find_file_warning).
agent_issue_resolution(org_daily_autosave_recovery_banner_2026_12_29,
    suppress_only_recovery_message_when_visiting_org_directory_daily).
agent_issue_outcome(org_daily_autosave_recovery_banner_2026_12_29,
    verified_in_tests,
    '4 ERT tests cover daily suppression, preserved other messages, outside-daily warning, similar path, and anonymous buffer arguments; check-literate-sync passes').

%% ---- 2026-12-08: Qtile input/focus lag on the desktop (flake) ----
%% Operator report: "a lot of delay between actions in Qtile; most of
%% the time the mouse or window focus is not moving". Distinct from
%% the invisible-pointer amdgpu incidents (2026-11-25/2026-11-27):
%% there the cursor was GONE; here the pointer moves but actions and
%% focus changes lag behind input.
agent_issue(qtile_action_focus_delay_2026_12_08, 2026_12_08, qtile,
    signature(delayed_actions_pointer_and_focus_stall), resolved).

%% First evidence sweep (qtile-debug skill, 2026-12-08 ~01:00 EST):
%% config compiles clean; qtile check passes (mypy/stubtest absent,
%% type checks skipped); service active since 2026-12-07 19:37:51 EST.
%% The qtile.service cgroup holds every qtile-spawned process (conky,
%% starintel-desktop collector + live-feed, emacs --daemon, brave,
%% variety, blueman-applet, aw-qt, picom, polkit, kdeconnect), so
%% cgroup-wide memory/CPU numbers are NOT the WM's numbers.
agent_issue_evidence(qtile_action_focus_delay_2026_12_08,
    [config_compiles_and_checks_clean,
     service_uptime(hours(5.5)),
     cgroup_tasks(1177),
     cgroup_memory(gb(5.2)),
     cgroup_memory_peak(gb(9.1)),
     cgroup_swap(mb(895)),
     cgroup_cpu_total('8h17m over 5h28m ~ 150% of one core'),
     qtile_main_pid_cpu_percent(74.1),
     journal_lag_messages(none)]).

%% Key lead: the WM MAIN process itself burns ~74% CPU continuously.
%% A healthy Qtile main loop idles near 0%; event-loop starvation
%% from a busy callback makes every keybinding, focus change and
%% pointer-driven window action lag. Existing KB rule applies:
%% never_block_the_qtile_event_loop_while_running_git (qtile_rules.pl).
agent_issue_hypothesis(qtile_action_focus_delay_2026_12_08,
    event_loop_starvation_busy_callback, open).

%% Suspects still to rule out (each with a probe, not a guess):
%% - a widget poll or timer doing blocking IO in the main thread
%%   (openrouter_status helper, pinger.py subprocess round-trips);
%% - hook-heavy client_focus/client_mouse event handlers;
%% - a child in the same cgroup starving the WM (swap pressure
%%   visible: 895M in swap, peak 9.1G);
%% - picom compositing latency interacting with focus warps.
%% Next probe: py-spy dump --pid <qtile main pid> (or gdb py-bt)
%% to name the spinning frame before touching any config.
agent_issue_hypothesis(qtile_action_focus_delay_2026_12_08,
    blocking_widget_poll_or_hook, probing).

%% CONFIRMED ROOT CAUSE (2026-12-08 01:25 EST, py-spy 20s raw record at
%% 100 Hz under pkexec, 2026 samples): 97.8% of samples inside
%% _overlaps (openrouter_history.py:148) via query_series ->
%% _window_rows, fed by OpenRouterIOGraph._update's worker threads.
%% The coarsest-first dedup was pairwise: with 127348 minute buckets
%% in the 1y window one query did ~8e9 genexpr iterations. Workers run
%% off-loop but hold the GIL in pure-Python loops, starving the event
%% loop that must dispatch keys, focus and pointer actions. POLL_SECONDS
%% is 1 and _rotate_graph_range cycles all nine TIMEFRAMES.
agent_issue_root_cause(qtile_action_focus_delay_2026_12_08,
    openrouter_history_window_dedup_quadratic_scan).

%% RESOLUTION (worktree feat/symbolic-design-mcp-global): _window_rows
%% now processes granularity groups with a running max-end check inside
%% a group and bisect against the merged disjoint interval set of all
%% coarser groups - same accept set as the pairwise scan (verified by a
%% randomized oracle test), O(n log k). Real-DB-copy timings after the
%% fix: 1d 5 ms, 1mo 131 ms, 1y 267 ms. Full .config/qtile/tests suite
%% 270/270 green; py_compile + qtile check clean.
agent_issue_resolution(qtile_action_focus_delay_2026_12_08,
    groupwise_bisect_dedup_in_window_rows).

%% LIVE ACCEPTANCE (2026-12-08 ~01:45 EST): merged to master, reloaded
%% via IPC. py-spy 12s re-profile: _overlaps samples = 0 (was 97.8%);
%% instantaneous main-process CPU 74% lifetime / busy-loop -> ~28%
%% under a concurrent home-manager switch load. Remaining top frame is
%% _window_rows itself (SQL fetch + linear pass) at ~42% of samples -
%% a candidate follow-up (minute-aligned memo or SQL-side dedup) if
%% the operator wants the CPU lower; not operator-visible lag today.
agent_issue_outcome(qtile_action_focus_delay_2026_12_08,
    confirmed_fixed_live,
    'reload via IPC; _overlaps gone from profiles, main CPU ~28% incl. switch load; IPC healthy').

%% ---- 2026-12-08 observation: zara-pair races zara-server on HM switch ----
%% During the home-manager switch (01:39) zara-pair restarted before
%% zara-server's control socket existed and failed once:
%% "zara-server live security admin is not running at
%% /run/user/1000/zarathushtra/zara-control.sock". A manual restart
%% healed it (active). Recurs on every switch unless the unit gains
%% ordering (After=/Requires=zara-server.service) or retry. Unfixed -
%% recorded so the next HM-switch failure is recognized, not re-diagnosed.
agent_issue(zara_pair_switch_race_2026_12_08, 2026_12_08, home_manager,
    signature(zara_pair_fails_when_switch_restarts_units), open).
agent_issue_evidence(zara_pair_switch_race_2026_12_08,
    [switch_stopped_then_started_zara_pair_before_zara_server_socket,
     manual_restart_healed(active),
     failure_mode_socket_absent_at_exec_start]).

%% ---- 2026-12-08 follow-up: hover focus does not engage ----
%% Operator report after the dedup fix went live: "focus only follows
%% where my mouse clicks, not hover focus". Machine check: this is NOT
%% lag. qtile_focus_policy.py (operator commit 5cf57d97, 2026-09-07,
%% "restore multi-monitor focus policy") deliberately sets
%% FOLLOW_MOUSE_FOCUS = False and installs it over the telemetry seam
%% on every config load. config.py's follow_mouse_focus = True is
%% overridden at load time - the config file value never takes effect.
agent_issue(hover_focus_disabled_2026_12_08, 2026_12_08, qtile,
    signature(focus_follows_click_only_hover_ignored), resolved).
agent_issue_evidence(hover_focus_disabled_2026_12_08,
    [config_py_says_follow_mouse_focus_true,
     focus_policy_module_overrides_to_false_at_load,
     policy_survives_reload_via_telemetry_install_seam,
     policy_committed_without_rationale_body('5cf57d97')]).
agent_issue_root_cause(hover_focus_disabled_2026_12_08,
    deliberate_click_only_focus_policy).
agent_issue_resolution(hover_focus_disabled_2026_12_08,
    enable_follow_mouse_focus_keep_no_warp_no_bring_front_click).
agent_issue_outcome(hover_focus_disabled_2026_12_08,
    confirmed_fixed_live,
    'FOLLOW_MOUSE_FOCUS=True; pointer sweep left/mid/right heads focused Emacs/OC/Brave in order via IPC checks; override-redirect HUDs (Ask Zara) correctly never take WM focus - use real app windows for hover tests').

%% ---- ISSUE-0003: engine root breaks on symlinked checkouts ----
%% Operator-reported distro bug (issues.org, filed 2026-11-15). Repro:
%% the same checkout entered via a symlink reported two different
%% distro_root atoms (bash keeps symlink components, prolog_load_context
%% keeps the entry path), so epoch/identity bookkeeping diverged by
%% entry path. Fixed by canonicalizing at every layer: realpath -e in
%% the distro CLI, canonical_path/2 (realpath(1) subprocess, best
%% effort) in distro/engine/engine.pl loader + set_distro_root/1.
agent_issue(distro_engine_symlink_root_2026_12_14, 2026_12_14, distro,
    signature(distro_root_differs_by_symlink_entry_path), resolved).
agent_issue_evidence(distro_engine_symlink_root_2026_12_14,
    [via_link_reported_link_path_before_fix,
     via_real_reported_real_path_before_fix,
     canonical_realpath_both_entry_paths_after_fix,
     tests_distro_test_scenarios_13_and_14_green]).
agent_issue_root_cause(distro_engine_symlink_root_2026_12_14,
    logical_paths_preserved_by_bash_and_prolog_load_context).
agent_issue_resolution(distro_engine_symlink_root_2026_12_14,
    canonicalize_distro_root_with_realpath_in_cli_and_engine).
agent_issue_outcome(distro_engine_symlink_root_2026_12_14,
    confirmed_fixed_tests,
    'engine epoch + distro_root identical via symlink and real entry paths; worktree-first guard (ISSUE-0019) and ship/merge-on-green (ISSUE-0020) landed in the same stream').

%% ---- paired-android weekly CI failure on master (teardown) ----
%% Operator noticed the red paired-android gate on master HEAD and asked
%% what it was; diagnosed from the run 3212 log: the Android Emacs Paired
%% Build workflow fetches dotfiles anonymously from github.com using
%% GITHUB_REPOSITORY semantics that the forgejo act runner does not
%% provide, so every scheduled run died in its checkout step
%% ("could not read Username for 'https://github.com'"). Operator chose
%% teardown over repair; local build.py packaging path is unchanged.
agent_issue(paired_android_githubisms_2026_12_15, 2026_12_15, forgejo_ci,
    signature(scheduled_paired_build_fails_at_checkout_on_act_runner), resolved).
agent_issue_evidence(paired_android_githubisms_2026_12_15,
    [run_3212_log_fatal_could_not_read_username_for_github_com,
     workflow_used_github_repository_and_anonymous_fetch,
     failure_reproduced_every_monday_cron_0617,
     no_pull_request_trigger_so_never_a_pr_gate]).
agent_issue_root_cause(paired_android_githubisms_2026_12_15,
    github_hosted_runner_assumptions_on_forgejo_act_runner).
agent_issue_resolution(paired_android_githubisms_2026_12_15,
    tear_down_android_emacs_release_and_autobuild_keep_manual_build_py_path).

%% ---- zara-pair enrollment key mismatch after the ~/.local nuke ----
%% An agent nuked ~/.local, destroying the login keyring that held the
%% desktop-flake CURVE keypair while zara-server kept its pre-nuke
%% enrollment state. KeePassXC now serves org.freedesktop.secrets and
%% zara-pair regenerated a fresh keypair into it, but ensure_enrolled's
%% revoke+enroll sequence exits with "device is not actively enrolled"
%% (SecurityStateError from the server's zara/security_state.py), so
%% zara-pair.service stays failed. Server, desktop and wake units are
%% healthy and the daemon listens on tcp://10.50.50.28:6060.
agent_issue(zara_pair_key_mismatch_after_local_nuke_2026_12_18, 2026_12_18, zara_pair,
    signature(pair_client_key_mismatch_server_holds_stale_enrollment), open).
agent_issue_evidence(zara_pair_key_mismatch_after_local_nuke_2026_12_18,
    [zara_pair_status_active_but_key_mismatch,
     bare_rerun_exits_device_is_not_actively_enrolled,
     security_state_py_raises_security_state_error_at_lines_180_189,
     server_desktop_wake_units_active_port_6060_listening,
     keyring_backend_freedesktop_secrets_via_keepassxc]).


%% ---- Forgejo #345: durable Prolog KB loader reports syntax errors ----
%% Operator issue (2026-11-11): swipl -q -l .prolog/kb/index.pl -g halt
%% printed writers.pl syntax errors from an unescaped apostrophe and still
%% exited 0. The quoting was repaired in commit 5d043cc9 (2026-11-15);
%% this change adds the explicit loader-error gate and fixture regression.
agent_issue(forgejo_345_kb_loader_consult_errors_2026_11_11, 2026_11_11, prolog_kb,
    signature(loader_exits_zero_despite_consult_syntax_errors), resolved).
agent_issue_evidence(forgejo_345_kb_loader_consult_errors_2026_11_11,
    [writers_pl_unescaped_apostrophe_repaired_in_5d043cc9,
     swipl_q_l_index_printed_syntax_error_and_exited_zero,
     check_kb_syntax_loader_gate_and_fixture_regression_green]).
agent_issue_root_cause(forgejo_345_kb_loader_consult_errors_2026_11_11,
    unescaped_apostrophe_in_writers_pl_and_no_loader_error_gate).
agent_issue_resolution(forgejo_345_kb_loader_consult_errors_2026_11_11,
    inspect_loader_output_for_errors_and_add_fixture_regression).
agent_issue_outcome(forgejo_345_kb_loader_consult_errors_2026_11_11,
    fixed_tests,
    'writers.pl already clean; scripts/check-kb-syntax now fails on consult ERROR output; tests/check-kb-syntax.sh proves clean and broken fixtures').

%% ---- Forgejo #350: OpenCode surfaces intentionally not mirrored ----
%% Operator durable policy record (2026-11-12): service.json secret, OAuth/MCP
%% credentials, ~/.local/share/opencode runtime state, and config-root npm
%% debris must never be mirrored into declarative dotfiles.
agent_issue(forgejo_350_opencode_non_mirrored_surfaces_2026_11_12, 2026_11_12, opencode,
    signature(opencode_secret_and_runtime_surfaces_must_not_be_mirrored), resolved).
agent_issue_evidence(forgejo_350_opencode_non_mirrored_surfaces_2026_11_12,
    [service_json_is_per_machine_auto_generated_secret,
     oauth_and_mcp_credentials_provisioned_interactively_outside_opencode_json,
     local_share_opencode_is_runtime_state_and_local_database,
     config_root_package_json_bun_lock_node_modules_are_vestigial_v1_debris]).
agent_issue_root_cause(forgejo_350_opencode_non_mirrored_surfaces_2026_11_12,
    machine_local_secret_and_runtime_state_are_not_declarative_configuration).
agent_issue_resolution(forgejo_350_opencode_non_mirrored_surfaces_2026_11_12,
    document_excluded_surfaces_and_enforce_ignore_and_module_regressions).
agent_issue_outcome(forgejo_350_opencode_non_mirrored_surfaces_2026_11_12,
    fixed_tests,
    'policy recorded in opencode.org, opencode-security.org, docs/wiki/opencode-commands.org, and opencode_commands.pl; tests/opencode-nonmirror.sh checks ignored/untracked paths and module absence').

%% ---- 2027-01-01: SMB share 99% full; .recycle held 963GiB retired snapshots ----
%% Operator asked what filled the share, then requested clearing .recycle
%% and a monthly cleanup timer. Root cause: retired hourly starintel
%% snapshots were moved into the share .recycle and never pruned.
agent_issue(share_recycle_full_2027_01_01, 2027_01_01, share_storage,
    signature(smb_share_99_percent_full_recycle_snapshots), resolved).
agent_issue_evidence(share_recycle_full_2027_01_01,
    [df_2tb_share_22g_avail,
     du_recycle_963gib,
     du_recycle_backups_66_starintel_tarballs_hourly_nov1_8,
     du_datasets_745gib_backups_205gib]).
agent_issue_root_cause(share_recycle_full_2027_01_01,
    retired_hourly_snapshots_accumulated_in_share_recycle_without_cleanup).
agent_issue_resolution(share_recycle_full_2027_01_01,
    monthly_starintel_recycle_cleanup_timer_and_manual_clear).
agent_issue_outcome(share_recycle_full_2027_01_01,
    fixed_live,
    'manual clear freed share; monthly timer enabled in Home Manager and pending switch').

%% ---- ISSUE-0008: writeroom-mode left line numbers enabled ----
%% Operator report: entering writeroom-mode kept line numbers until SPC t l.
%% config.org now installs writeroom enable/disable hooks that disable line
%% numbers on entry and restore them on exit only when writeroom disabled them
%% and the user did not manually re-enable them; buffers starting with line
%% numbers off stay off. writeroom-added-width-left stays 0.
agent_issue(doom_writeroom_line_numbers_2027_01_01, 2027_01_01, doom_writeroom,
    signature(line_numbers_remain_enabled_in_writeroom_mode), resolved).
agent_issue_evidence(doom_writeroom_line_numbers_2027_01_01,
    [operator_report_needed_spc_t_l_in_writeroom,
     doom_enables_display_line_numbers_via_prog_text_conf_hooks,
     writeroom_mode_3_12_provides_enable_disable_hooks]).
agent_issue_root_cause(doom_writeroom_line_numbers_2027_01_01,
    no_writeroom_chrome_hook_for_display_line_numbers_mode).
agent_issue_resolution(doom_writeroom_line_numbers_2027_01_01,
    writeroom_enable_disable_hooks_toggle_line_numbers_statefully).
agent_issue_outcome(doom_writeroom_line_numbers_2027_01_01,
    verified_in_tests,
    'ERT tests cover enabled/disabled/manual-reenable transitions; config.org tangles cleanly').

%% ---- ISSUE-0009: Emacs ispell z= failed with no en_US word lists ----
%% Operator error: "No word lists can be found for the language en_US" plus
%% aspell Nroff warning. Root causes: .aspell.conf hardcoded
%% data-dir /home/unseen/.nix-profile/lib/aspell (which hid the Nix profile
%% dictionary lookup), Home Manager only installed raw aspell + aspellDicts
%% instead of the aspellWithDicts wrapper, and nixpkgs removed the
%% en-computers/en-science dictionaries (existing desktop.nix still referenced
%% them). Fixed config explicitly sets aspell + en_US; HM and NixOS desktop use
%% aspellWithDicts with en; .aspell.conf no longer overrides data-dir.
agent_issue(doom_emacs_aspell_en_us_2027_01_01, 2027_01_01, doom_spellcheck,
    signature(ispell_init_process_no_word_lists_for_en_US), resolved).
agent_issue_evidence(doom_emacs_aspell_en_us_2027_01_01,
    [operator_error_no_word_lists_for_en_US,
     stale_dot_aspell_conf_data_dir_path_missing,
     home_manager_installed_unwrapped_aspell_and_aspell_dict_en,
     nixpkgs_removed_en_computers_and_en_science_dicts,
     built_home_manager_aspell_env_lists_en_US_and_ispell_init_succeeds]).
agent_issue_root_cause(doom_emacs_aspell_en_us_2027_01_01,
    [dot_aspell_conf_hardcoded_data_dir_masked_profile_dictionaries,
     raw_aspell_in_emacs_env_did_not_use_wrapped_dictionary_dir]).
agent_issue_resolution(doom_emacs_aspell_en_us_2027_01_01,
    [remove_aspell_data_dir_override,
     install_aspellWithDicts_en_in_home_manager_and_desktop,
     configure_ispell_program_aspell_and_en_US_dictionary]).
agent_issue_outcome(doom_emacs_aspell_en_us_2027_01_01,
    verified_in_tests,
    'built home-manager aspell wrapper lists en_US; built emacs ispell-init-process succeeds with .aspell.conf; ERT covers config, conf override and aspell init').
