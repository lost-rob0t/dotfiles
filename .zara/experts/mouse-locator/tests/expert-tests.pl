:- use_module(library(plunit)).
:- use_module('../kb/expert').

:- begin_tests(dotfiles_mouse_locator_expert, [setup(reset_facts), cleanup(reset_facts)]).

% H1: pointer parked on a desktop edge/corner
test(pointer_parked_on_edge) :-
    reset_facts,
    observe(pointer_x, 5757),
    observe(pointer_y, 12),
    observe(edge_distance, 3),
    hypothesis(pointer_parked_on_screen_edge),
    next_probe(pointer_parked_on_screen_edge, move_pointer_inward_or_flash),
    verification(pointer_parked_on_screen_edge, pointer_comfortably_inside_desktop).

test(no_edge_diagnosis_when_pointer_inside, [fail]) :-
    reset_facts,
    observe(pointer_x, 1279),
    observe(pointer_y, 396),
    observe(edge_distance, 396),
    hypothesis(pointer_parked_on_screen_edge).

% H2: pointer on a secondary monitor (the 2026-11-25 live signature:
% left HDMI-A-0 at x=1279 while primary DisplayPort-1 sits at index 2)
test(pointer_on_secondary_monitor) :-
    reset_facts,
    observe(monitor_count, 3),
    observe(pointer_monitor_index, 1),
    observe(primary_monitor_index, 2),
    hypothesis(pointer_on_secondary_monitor),
    next_probe(pointer_on_secondary_monitor, move_pointer_to_primary_monitor_center),
    verification(pointer_on_secondary_monitor, pointer_on_primary_monitor).

test(no_secondary_diagnosis_when_on_primary, [fail]) :-
    reset_facts,
    observe(monitor_count, 3),
    observe(pointer_monitor_index, 2),
    observe(primary_monitor_index, 2),
    hypothesis(pointer_on_secondary_monitor).

test(no_secondary_diagnosis_on_single_monitor, [fail]) :-
    reset_facts,
    observe(monitor_count, 1),
    observe(pointer_monitor_index, 1),
    observe(primary_monitor_index, 1),
    hypothesis(pointer_on_secondary_monitor).

% H3: no locator helper installed (live machine: no warpd, no xzoom)
test(no_locator_helper) :-
    reset_facts,
    observe(locate_helper, none),
    hypothesis(pointer_lost_no_locator_helper),
    next_probe(pointer_lost_no_locator_helper, install_warpd_or_bind_warp_key),
    verification(pointer_lost_no_locator_helper, locate_helper_available).

test(helper_present_suppresses_no_helper_chain, [fail]) :-
    reset_facts,
    observe(locate_helper, warpd),
    hypothesis(pointer_lost_no_locator_helper).

% H4: pointer idle over background window or empty desktop
test(idle_over_unfocused_window) :-
    reset_facts,
    observe(idle_known, yes),
    observe(idle_seconds, 420),
    observe(window_under_pointer, unfocused),
    observe(pointer_over_desktop, no),
    once(hypothesis(pointer_idle_over_background)),
    next_probe(pointer_idle_over_background, raise_and_highlight_pointer_window),
    verification(pointer_idle_over_background, pointer_window_is_focused).

test(idle_on_empty_desktop) :-
    reset_facts,
    observe(idle_known, yes),
    observe(idle_seconds, 900),
    observe(pointer_over_desktop, yes),
    observe(window_under_pointer, none),
    hypothesis(pointer_idle_over_background).

test(no_idle_diagnosis_when_recently_active, [fail]) :-
    reset_facts,
    observe(idle_known, yes),
    observe(idle_seconds, 12),
    observe(window_under_pointer, unfocused),
    hypothesis(pointer_idle_over_background).

test(no_idle_diagnosis_when_idle_unknown, [fail]) :-
    reset_facts,
    observe(idle_known, no),
    observe(idle_seconds, 0),
    observe(window_under_pointer, unfocused),
    hypothesis(pointer_idle_over_background).

test(no_idle_diagnosis_over_focused_window, [fail]) :-
    reset_facts,
    observe(idle_known, yes),
    observe(idle_seconds, 420),
    observe(window_under_pointer, focused),
    observe(pointer_over_desktop, no),
    hypothesis(pointer_idle_over_background).

% H5: pointer stranded in a monitor dead zone
test(pointer_in_dead_zone) :-
    reset_facts,
    observe(pointer_x, 7000),
    observe(pointer_y, 500),
    observe(monitor_count, 3),
    observe(pointer_monitor_index, 0),
    hypothesis(pointer_in_monitor_dead_zone),
    next_probe(pointer_in_monitor_dead_zone, warp_pointer_to_nearest_monitor_center),
    verification(pointer_in_monitor_dead_zone, pointer_on_connected_monitor).

test(no_dead_zone_when_pointer_on_monitor, [fail]) :-
    reset_facts,
    observe(monitor_count, 3),
    observe(pointer_monitor_index, 3),
    hypothesis(pointer_in_monitor_dead_zone).

% H7: compositor cursor plane lost (2026-11-25 live signature: pointer
% invisible on all three heads, picom xrender up since Nov 21)
test(compositor_cursor_plane_lost) :-
    reset_facts,
    observe(invisible_scope, everywhere),
    observe(picom_running, yes),
    observe(picom_backend, xrender),
    hypothesis(pointer_hidden_compositor_cursor_plane),
    next_probe(pointer_hidden_compositor_cursor_plane, redraw_cursor_then_restart_picom),
    verification(pointer_hidden_compositor_cursor_plane, cursor_visible_after_picom_restart).

test(no_compositor_chain_without_picom, [fail]) :-
    reset_facts,
    observe(invisible_scope, everywhere),
    observe(picom_running, no),
    hypothesis(pointer_hidden_compositor_cursor_plane).

% H6: idle-hider daemon
test(idle_hider_hides_pointer) :-
    reset_facts,
    observe(invisible_scope, idle_hides),
    observe(cursor_hider_process, unclutter),
    hypothesis(pointer_hidden_by_idle_hider),
    next_probe(pointer_hidden_by_idle_hider, move_pointer_or_stop_cursor_hider),
    verification(pointer_hidden_by_idle_hider, cursor_visible_without_input).

test(no_idle_hider_chain_without_daemon, [fail]) :-
    reset_facts,
    observe(invisible_scope, idle_hides),
    observe(cursor_hider_process, none),
    hypothesis(pointer_hidden_by_idle_hider).

% H8: Xcursor theme does not resolve
test(unresolved_cursor_theme) :-
    reset_facts,
    observe(invisible_scope, everywhere),
    observe(cursor_theme_resolves, no),
    hypothesis(pointer_hidden_cursor_theme_unresolved),
    next_probe(pointer_hidden_cursor_theme_unresolved, bind_xcursor_theme_to_installed_default),
    verification(pointer_hidden_cursor_theme_unresolved, cursor_renders_with_resolved_theme).

test(no_theme_chain_when_theme_resolves, [fail]) :-
    reset_facts,
    observe(invisible_scope, everywhere),
    observe(cursor_theme_resolves, yes),
    hypothesis(pointer_hidden_cursor_theme_unresolved).

% H9: Chromium-only invisible cursor
test(chromium_only_invisible_cursor) :-
    reset_facts,
    observe(invisible_scope, browser_only),
    hypothesis(pointer_hidden_chromium_rendering),
    next_probe(pointer_hidden_chromium_rendering, toggle_browser_hardware_cursor_flag),
    verification(pointer_hidden_chromium_rendering, cursor_visible_over_browser_content).

% H10: X sprite loss without a compositor
test(x_sprite_lost_without_compositor) :-
    reset_facts,
    observe(invisible_scope, everywhere),
    observe(picom_running, no),
    hypothesis(pointer_hidden_x_sprite_lost),
    next_probe(pointer_hidden_x_sprite_lost, toggle_vt_or_restart_x_session),
    verification(pointer_hidden_x_sprite_lost, cursor_visible_after_session_restart).

test(x_sprite_chain_excluded_when_compositor_present, [fail]) :-
    reset_facts,
    observe(invisible_scope, everywhere),
    observe(picom_running, yes),
    hypothesis(pointer_hidden_x_sprite_lost).

% Visibility chains must not fire for location-only queries (no
% invisible_scope fact observed).
test(no_visibility_chain_for_location_only_query) :-
    reset_facts,
    observe(pointer_x, 1279),
    observe(pointer_y, 396),
    observe(picom_running, yes),
    observe(cursor_hider_process, none),
    observe(cursor_theme_resolves, yes),
    \+ hypothesis(pointer_hidden_compositor_cursor_plane),
    \+ hypothesis(pointer_hidden_by_idle_hider),
    \+ hypothesis(pointer_hidden_cursor_theme_unresolved),
    \+ hypothesis(pointer_hidden_chromium_rendering),
    \+ hypothesis(pointer_hidden_x_sprite_lost).

% H11: amdgpu hardware cursor sprite lost under a live compositor
% (2026-11-25 live signature: picom restart + xsetroot did not restore).
test(amdgpu_cursor_sprite_after_restart_failure) :-
    reset_facts,
    observe(invisible_scope, everywhere),
    observe(picom_running, yes),
    observe(gpu_driver, amdgpu),
    observe(compositor_restart_failed, yes),
    hypothesis(pointer_hidden_amdgpu_cursor_sprite),
    next_probe(pointer_hidden_amdgpu_cursor_sprite, toggle_vt_then_set_swcursor_permanent),
    verification(pointer_hidden_amdgpu_cursor_sprite, cursor_visible_after_vt_toggle_and_swcursor_config).

test(no_amdgpu_sprite_chain_before_restart_failure, [fail]) :-
    reset_facts,
    observe(invisible_scope, everywhere),
    observe(picom_running, yes),
    observe(gpu_driver, amdgpu),
    observe(compositor_restart_failed, no),
    hypothesis(pointer_hidden_amdgpu_cursor_sprite).

test(no_amdgpu_sprite_chain_for_other_gpu, [fail]) :-
    reset_facts,
    observe(invisible_scope, everywhere),
    observe(picom_running, yes),
    observe(gpu_driver, nvidia),
    observe(compositor_restart_failed, yes),
    hypothesis(pointer_hidden_amdgpu_cursor_sprite).

% Quiet desktop: centered pointer on primary, recently active, helper
% present - nothing should fire.
test(no_hypothesis_for_healthy_desktop) :-
    reset_facts,
    observe(pointer_x, 2880),
    observe(pointer_y, 540),
    observe(edge_distance, 540),
    observe(monitor_count, 3),
    observe(pointer_monitor_index, 2),
    observe(primary_monitor_index, 2),
    observe(window_under_pointer, focused),
    observe(pointer_over_desktop, no),
    observe(idle_known, yes),
    observe(idle_seconds, 5),
    observe(locate_helper, warpd),
    findall(H, hypothesis(H), []).

:- end_tests(dotfiles_mouse_locator_expert).

:- initialization(main, main).
main :- (run_tests -> halt(0) ; halt(1)).
