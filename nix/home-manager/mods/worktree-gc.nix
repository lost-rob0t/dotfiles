{
  config,
  pkgs,
  ...
}:
let
  # worktree-gc: report/remove stale merged worktrees under ~/git/worktrees.
  # Signals: stale age, merged into the remote default branch (git ancestry or
  # a merged forge PR via tea/gh), branch still on the main checkout.
  worktree-gc = pkgs.writeShellApplication {
    name = "worktree-gc";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.findutils
      pkgs.git
      pkgs.gawk
      pkgs.gnused
      pkgs.jq
      pkgs.gh
      pkgs.tea
    ];
    text = builtins.readFile ../../../scripts/worktree-gc;
  };
in
{
  home.packages = [ worktree-gc ];
}
