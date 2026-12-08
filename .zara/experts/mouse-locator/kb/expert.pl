:- module(dotfiles_mouse_locator_expert,
    [ fact/2, observe/2, reset_facts/0, hypothesis/1, next_probe/2,
      verification/2 ]).

/** <module> dotfiles_mouse_locator_expert

Deterministic (model-free) rules for "where is my mouse" on the X11
desktop (triple 1920x1080 head, HDMI-A-0 +0+0, DisplayPort-1 primary
+1920+0, DisplayPort-2 +3840+0; desktop bounding box 5760x1080).

The pack answers two classes of question:

- locate: which monitor / region holds the pointer right now;
- recover: why the pointer is easy to lose and which probe brings it
  back (parked on an edge, parked on a secondary monitor, no locator
  helper installed, parked over a background window or empty desktop,
  stranded in a monitor dead zone).

Observed fact vocabulary (K=V, emitted by probes.sh):

| pointer_x              | integer >= 0 (desktop coords)                    |
| pointer_y              | integer >= 0                                     |
| desktop_w              | integer (bounding box across monitors)           |
| desktop_h              | integer                                          |
| monitor_count          | integer >= 0                                     |
| pointer_monitor_index  | integer 1..monitor_count, 0 = dead zone/unknown  |
| primary_monitor_index  | integer, 0 = unknown                             |
| edge_distance          | integer px to nearest desktop edge               |
| window_under_pointer   | focused|unfocused|none                           |
| pointer_over_desktop   | yes|no                                           |
| idle_seconds           | integer >= 0 (0 when unknown)                    |
| idle_known             | yes|no                                           |
| locate_helper          | warpd|xzoom|none                                 |
| cursor_hider_process   | none|unclutter|xbanish|xhidecursor               |
| picom_running          | yes|no                                           |
| picom_backend          | xrender|glx|egl|other|none                       |
| cursor_theme_resolves  | yes|no                                           |
| gpu_driver             | amdgpu|nvidia|intel|modesetting|other|unknown    |
| invisible_scope        | everywhere|browser_only|idle_hides|visible       |
|                        | (user-observed; omit for location-only queries)  |
| compositor_restart_failed | yes|no (remediation history for H7's ladder)  |
*/

:- dynamic fact/2.
:- discontiguous hypothesis/1.
:- discontiguous next_probe/2.
:- discontiguous verification/2.

observe(Key, Value) :-
    retractall(fact(Key, _)),
    assertz(fact(Key, Value)).

reset_facts :- retractall(fact(_, _)).

% helpers ---------------------------------------------------------------

integer_fact(Key, N) :-
    fact(Key, N),
    integer(N).

multi_monitor :-
    integer_fact(monitor_count, N),
    N >= 2.

pointer_on_primary :-
    integer_fact(pointer_monitor_index, P),
    integer_fact(primary_monitor_index, Prim),
    Prim > 0,
    P =:= Prim.

near_desktop_edge :-
    integer_fact(edge_distance, D),
    D =< 24.

long_idle :-
    fact(idle_known, yes),
    integer_fact(idle_seconds, S),
    S >= 300.

over_background :-
    fact(window_under_pointer, unfocused).
over_background :-
    fact(pointer_over_desktop, yes).

% H1: pointer parked on a desktop edge/corner ---------------------------
% The outer border of the bounding box is where a flung pointer ends up
% (monitor edges, panel launches, throw-to-corner muscle memory).
hypothesis(pointer_parked_on_screen_edge) :-
    near_desktop_edge.
next_probe(pointer_parked_on_screen_edge, move_pointer_inward_or_flash).
verification(pointer_parked_on_screen_edge, pointer_comfortably_inside_desktop).

% H2: pointer on a secondary monitor ------------------------------------
% Three-head rig: focus tends to live on the primary head, the pointer
% drifts to a side monitor and looks "gone".
hypothesis(pointer_on_secondary_monitor) :-
    multi_monitor,
    \+ pointer_on_primary,
    integer_fact(pointer_monitor_index, P),
    P > 0.
next_probe(pointer_on_secondary_monitor, move_pointer_to_primary_monitor_center).
verification(pointer_on_secondary_monitor, pointer_on_primary_monitor).

% H3: no pointer locator helper installed --------------------------------
% Without warpd/xzoom (or an equivalent keybind) a lost pointer needs
% manual hunting on every recurrence.
hypothesis(pointer_lost_no_locator_helper) :-
    fact(locate_helper, none).
next_probe(pointer_lost_no_locator_helper, install_warpd_or_bind_warp_key).
verification(pointer_lost_no_locator_helper, locate_helper_available).

% H4: pointer idle over a background window / empty desktop -------------
% Pointer parked for minutes on a window without focus (or on bare
% desktop); user looked at the focused window, pointer "vanished".
hypothesis(pointer_idle_over_background) :-
    long_idle,
    over_background.
next_probe(pointer_idle_over_background, raise_and_highlight_pointer_window).
verification(pointer_idle_over_background, pointer_window_is_focused).

% H5: pointer stranded in a monitor dead zone ---------------------------
% Coordinates outside every connected monitor (sleep, resolution or
% layout change): the pointer is nowhere visible at all.
hypothesis(pointer_in_monitor_dead_zone) :-
    integer_fact(pointer_monitor_index, 0),
    integer_fact(monitor_count, N),
    N >= 1.
next_probe(pointer_in_monitor_dead_zone, warp_pointer_to_nearest_monitor_center).
verification(pointer_in_monitor_dead_zone, pointer_on_connected_monitor).

% Visibility chains ------------------------------------------------------
% H6-H10 cover "the pointer is hidden/invisible". They only fire when an
% invisible_scope observation says the pointer is actually hidden, so a
% location-only diagnose stays quiet.

pointer_reported_hidden(Scope) :-
    fact(invisible_scope, Scope),
    memberchk(Scope, [everywhere, browser_only, idle_hides]).

% H6: idle-hider daemon (unclutter family) is hiding the pointer.
hypothesis(pointer_hidden_by_idle_hider) :-
    pointer_reported_hidden(_),
    fact(cursor_hider_process, Hider),
    memberchk(Hider, [unclutter, xbanish, xhidecursor]).
next_probe(pointer_hidden_by_idle_hider, move_pointer_or_stop_cursor_hider).
verification(pointer_hidden_by_idle_hider, cursor_visible_without_input).

% H7: compositor lost the hardware cursor plane (classic picom failure
% after DPMS/modeset churn or long uptime); pointer gone on every head.
% Remedy ladder (2026-11-25 incident + Brave-corroborated): first
% `xsetroot -cursor_name left_ptr` to force a cursor redraw (instant,
% no disruption; restored the pointer in omarchy#14561), then restart
% the compositor (Ubuntu discourse standard rung; restored the pointer
% in the 2026-11-25 flake incident).
hypothesis(pointer_hidden_compositor_cursor_plane) :-
    pointer_reported_hidden(everywhere),
    fact(picom_running, yes).
next_probe(pointer_hidden_compositor_cursor_plane, redraw_cursor_then_restart_picom).
verification(pointer_hidden_compositor_cursor_plane, cursor_visible_after_picom_restart).

% H8: Xcursor theme does not resolve to an installed theme directory.
hypothesis(pointer_hidden_cursor_theme_unresolved) :-
    pointer_reported_hidden(_),
    fact(cursor_theme_resolves, no).
next_probe(pointer_hidden_cursor_theme_unresolved, bind_xcursor_theme_to_installed_default).
verification(pointer_hidden_cursor_theme_unresolved, cursor_renders_with_resolved_theme).

% H9: cursor invisible only over Chromium-family content (Brave).
hypothesis(pointer_hidden_chromium_rendering) :-
    pointer_reported_hidden(browser_only).
next_probe(pointer_hidden_chromium_rendering, toggle_browser_hardware_cursor_flag).
verification(pointer_hidden_chromium_rendering, cursor_visible_over_browser_content).

% H10: no compositor, invisible everywhere -> X server sprite itself
% (driver/modeset loss); needs a VT toggle or session restart.
hypothesis(pointer_hidden_x_sprite_lost) :-
    pointer_reported_hidden(everywhere),
    fact(picom_running, no).
next_probe(pointer_hidden_x_sprite_lost, toggle_vt_or_restart_x_session).
verification(pointer_hidden_x_sprite_lost, cursor_visible_after_session_restart).

% H11: amdgpu hardware cursor sprite lost under a live compositor.
% Signature (2026-11-25 flake incident, AMD RX 5500 XT Navi 14, triple
% 1080p heads, X11): pointer invisible on all heads; NONE of the H7/H10
% rungs restored it (xsetroot redraw, picom restart, VT round-trip,
% zara-desktop/zara-pair restart, live xrandr modeset re-apply). X
% truths: 157 windows with zero explicit cursors, Emacs frames
% reported frame-pointer-visible-p=t. Kernel evidence: amdgpu GPU
% reset/device wedged 2026-11-17, fence fallback comp_1.2.1
% 2026-11-23. Known amdgpu X11 failure
% mode (Brave-corroborated 2026-11-25: r/kde 7900 XTX, r/archlinux
% Nvidia->AMD upgrade, r/linux4noobs RX 7000 threads; fix is SWCursor).
% Suspected trigger, UNCONFIRMED: live dslide-present deck while Emacs
% make-pointer-invisible was enabled. App identity is never hardcoded
% into rules; the generic app-pointer-hiding chain keys on observed
% facts only (invisible_scope, gpu_driver, compositor_restart_failed).
% Probe ladder: VT round-trip re-inits the cursor plane instantly on
% the benign variant; when a modeset re-apply also fails, the plane is
% dead driver-side - reboot, then keep it fixed permanently with
% `Option "SWCursor" "on"` in an /etc/X11/xorg.conf.d amdgpu snippet.
% 2026-11-27 recurrence (full signature reproduction): userspace rungs
% failed again, plus two new ones - DPMS force off/on cycle and
% suspend/resume (clean rc=0 resume) - neither restored the pointer.
% A machine reboot was NEVER required (uptime continuous since
% 2026-11-10): an X server restart at 2026-11-27 22:24:53 restored the
% pointer and simultaneously activated the dormant 2026-11-25 SWCursor
% snippet (xorg.conf.d is read only at X startup; the running server
% had predated it since 2026-11-21). No recurrence through 2026-12-01.
% Operational ladder: H7 rungs -> VT round-trip -> X restart
% (logout/login) with the SWCursor snippet on disk; while SWCursor is
% active this failure class cannot recur.
hypothesis(pointer_hidden_amdgpu_cursor_sprite) :-
    pointer_reported_hidden(everywhere),
    fact(gpu_driver, amdgpu),
    fact(compositor_restart_failed, yes).
next_probe(pointer_hidden_amdgpu_cursor_sprite, toggle_vt_then_set_swcursor_permanent).
verification(pointer_hidden_amdgpu_cursor_sprite, cursor_visible_after_vt_toggle_and_swcursor_config).
