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

%% ---- 2026-12-08: Qtile input/focus lag on the desktop (flake) ----
%% Operator report: "a lot of delay between actions in Qtile; most of
%% the time the mouse or window focus is not moving". Distinct from
%% the invisible-pointer amdgpu incidents (2026-11-25/2026-11-27):
%% there the cursor was GONE; here the pointer moves but actions and
%% focus changes lag behind input.
agent_issue(qtile_action_focus_delay_2026_12_08, 2026_12_08, qtile,
    signature(delayed_actions_pointer_and_focus_stall), open).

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
