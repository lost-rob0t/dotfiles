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

%% RESOLUTION CORRECTION (2026-12-01): an earlier draft of this file
%% recorded the Nov 25 fix as "cursor visible after reboot". Machine
%% evidence contradicts that: uptime is continuous since 2026-11-10 (no
%% reboot on Nov 25) and the 2026-11-21 X server survived until
%% 2026-11-27 22:24 (no X restart on Nov 25 either). The operator
%% confirms the fix came WITHOUT a reboot, via a specific action he has
%% not named. The Nov 25 restoring action is UNKNOWN; the hardening
%% part of the old record stands: /etc/X11/xorg.conf.d/
%% 20-amdgpu-swcursor.conf with Option "SWCursor" "on" (written via
%% pkexec tee 2026-11-25, verified on disk). SWCursor makes the X
%% server draw the pointer in software, immune to wedged cursor planes
%% at the cost of a little CPU.
pointer_incident_resolution(2026_11_25, unknown_action_no_reboot_no_x_restart).
pointer_incident_outcome(2026_11_25, fixed_recovery_action_unrecorded,
    'operator: fixed without reboot via a specific unnamed action; machine up since 2026-11-10 and the Nov 21 X server survived (correction 2026-12-01)').

%% Hardening gotcha (verified 2026-11-27): xorg.conf.d snippets are read
%% ONLY at X server startup. The Nov 25 SWCursor config sat on disk for
%% two days with zero effect because the running X predated it. It
%% became ACTIVE only when the X server restarted 2026-11-27 22:24:53.
pointer_incident_evidence(2026_11_25,
    [swcursor_config_dormant_until_x_restart(days(2))]).

%% Recurrence 2026-11-27 (~22:00): same signature, hardware cursor plane
%% dead again (SWCursor still dormant). Userspace ladder ALL failed:
%% xsetroot redraw (via nix run nixpkgs#xorg.xsetroot - xsetroot/xset
%% are not installed on this flake), faithful picom restart (pidfile
%% kept consistent), VT round-trip, DPMS force off/on cycle, live
%% xrandr modeset re-apply on all three heads, and suspend/resume
%% (systemctl suspend, clean resume rc=0). No amdgpu errors in the
%% kernel log that day (only unrelated dockerd writeback hung tasks).
pointer_incident(2026_11_27,
    signature(pointer_invisible_all_heads),
    userspace_ladder_failed([xsetroot_redraw, picom_restart, vt_round_trip,
                             dpms_cycle, suspend_resume, modeset_reapply])).

%% Resolution 2026-11-27: X server restart at 22:24:53 (logout/login)
%% restored the cursor AND finally activated the dormant SWCursor
%% config. The machine NEVER rebooted - still up since 2026-11-10.
pointer_incident_resolution(2026_11_27, x_restart_plus_active_swcursor).
pointer_incident_outcome(2026_11_27, confirmed_fixed,
    'X restarted 2026-11-27 22:24:53 with SWCursor active; machine uptime continuous since 2026-11-10').

%% Recurrence playbook: if pointer invisible again, run the
%% mouse-locator expert pack first:
%%   .zara/experts/bin/zara-expert diagnose mouse-locator \
%%     invisible_scope=everywhere gpu_driver=amdgpu \
%%     compositor_restart_failed=yes
%% Probe ladder order: expert H7 rungs (xsetroot redraw, picom
%% restart), then VT round-trip, then X restart (logout/login). A
%% machine reboot is NEVER required - X restart suffices and is what
%% activates SWCursor. Once SWCursor is active (X started after the
%% config existed), this cursor-plane failure class cannot recur: a new
%% invisible-pointer incident is a DIFFERENT failure mode - re-diagnose
%% from scratch (picom, cursor theme, browser-only scopes) instead of
%% assuming the amdgpu plane.
pointer_recurrence_playbook(expert_first_then_x_restart).
