% cluster_ops_infra.pl -- hand-managed cluster-ops units on the flake host.
% These units live OUTSIDE Home Manager (FragmentPath
% ~/.config/systemd/user/...) and point at worktree scripts under
% ~/starintel/.cluster-ops/, so HM rebuilds neither detect nor repair them.

% 2026-12-07: cluster-ops-couchdb-migration.service failed 203/EXEC.
% Root cause: watch-couchdb-migration.sh had lost its exec bit on
% 2026-11-14 (-rw-r--r--). chmod +x + systemctl start restored it
% (oneshot: inactive/success/exit 0). The user manager then reported
% `running` instead of degraded after reset-failed.
infra_quirk(cluster_ops_hand_managed_units, [
    failure_mode(exec_bit_lost, '203/EXEC from ~/starintel/.cluster-ops scripts; check ls -l before suspecting missing files'),
    repair_recipe(exec_bit, 'chmod +x <script>; systemctl --user start <unit>; systemctl --user reset-failed'),
    invariant(not_hm_owned, 'never expect an hm switch to fix or break these units; they survive generations unchanged')]).

% zara-pair transient failure during HM activation (2026-12-07, first
% ade switch): listed as failed mid-restart during unit redefinition,
% then recovered on its own (exit 0, NRestarts 0). Matches the KB
% startup observation that pair may fail before the control socket
% exists; only investigate if it stays failed after activation settles.
infra_quirk(zara_pair_activation_transient, [
    failure_mode(failed_during_activation, 'unit redefinition race during home-manager switch'),
    repair_recipe(wait_and_check, 'sleep, then systemctl --user is-active zara-pair.service; expect active with exit 0')]).
