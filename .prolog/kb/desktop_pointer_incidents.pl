%% Desktop pointer/cursor incidents on flake and their resolution
%% patterns. First entry: 2026-11-25 invisible pointer on all three
%% heads (see db/social-media-post in starintel-gpt-auto-dig for the
%% operator-facing social presence record).

%% Incident signature: pointer invisible everywhere, X11 qtile + picom 13
%% xrender + amdgpu RX 5500 XT (Navi 14), triple 1080p. Userspace ladder
%% ALL failed: xsetroot -cursor_name left_ptr, picom restart, VT
%% round-trip (Ctrl+Alt+F3/F7), zara-desktop/zara-pair restart, live
%% xrandr modeset re-apply on all outputs.
pointer_incident(2026_11_25,
    signature(pointer_invisible_all_heads),
    userspace_ladder_failed([xsetroot_redraw, picom_restart, vt_round_trip,
                             zara_restart, modeset_reapply])).

%% X-level truths that ruled out the obvious suspects: 157 windows
%% walked with zero explicitly defined cursors (nothing in the tree
%% defines a blank cursor), both Emacs frames reported
%% frame-pointer-visible-p=t, Adwaita cursor theme resolved fine
%% (default index.theme -> Adwaita, 12M cursors dir intact).
pointer_incident_evidence(2026_11_25,
    [no_window_defined_cursor(157),
     emacs_frames_reported_visible(2),
     cursor_theme_resolves(yes)]).

%% Kernel evidence backing the driver-level root cause: amdgpu GPU
%% reset + device wedged (2026-11-17), fence fallback timer expired on
%% ring comp_1.2.1 (2026-11-23). The hardware cursor plane dies with
%% the device and userspace cannot resurrect it.
pointer_incident_root_cause(2026_11_25, amdgpu_cursor_plane_loss).

%% Suspected (UNCONFIRMED) trigger: live dslide-present deck of
%% present.org while Emacs make-pointer-invisible=t. Operator phrasing
%% was "dslide present may have done this" - never record it as a
%% confirmed cause. Emacs probe gotcha for Emacs 31.1: there is NO
%% pointer-invisible function (fboundp nil); the predicate is
%% frame-pointer-visible-p, and it reports intended visibility, not
%% what the X server draws.
pointer_incident_trigger_hypothesis(2026_11_25, dslide_present_pointer_hiding,
    unconfirmed).

%% Resolution: reboot restores the hardware cursor; permanent hardening
%% is /etc/X11/xorg.conf.d/20-amdgpu-swcursor.conf with
%% Option "SWCursor" "on" (written via pkexec tee 2026-11-25, verified
%% on disk). SWCursor makes the X server draw the pointer in software,
%% immune to wedged cursor planes at the cost of a little CPU.
pointer_incident_resolution(2026_11_25, reboot_plus_swcursor_config).
pointer_incident_outcome(2026_11_25, confirmed_fixed,
    'operator confirmed cursor visible after reboot; ledger record 1 confirmed / 0 refuted (2026-11-25)').

%% Recurrence playbook: if pointer invisible again, run the
%% mouse-locator expert pack first:
%%   .zara/experts/bin/zara-expert diagnose mouse-locator \
%%     invisible_scope=everywhere gpu_driver=amdgpu \
%%     compositor_restart_failed=yes
%% Probe ladder order: expert H7 rungs first, then reboot. Skip
%% re-diagnosing picom/zara themes once SWCursor is active.
pointer_recurrence_playbook(expert_first_then_reboot).
