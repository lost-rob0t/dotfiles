{ lib, pkgs, config, inputs, ... }:

let
  gitSync = pkgs.writeShellApplication {
    name = "git-sync";
    runtimeInputs = [ pkgs.git ];
    text = builtins.readFile ../../../.config/bash/git-sync.sh;
  };

  dotfilesSync = pkgs.writeShellApplication {
    name = "dotfiles-sync";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.git
      pkgs.openssh
      pkgs.util-linux
      config.emacs.package
    ];
    text = builtins.readFile ../../../scripts/dotfiles-sync;
  };

  archiveProlog = pkgs.writeShellApplication {
    name = "archive-prolog";
    runtimeInputs = [ pkgs.coreutils pkgs.findutils pkgs.gnutar pkgs.gzip ];
    text = builtins.readFile ../../../.local/bin/archive-prolog;
  };

  # Distro release-engineering CLI (literate source: scripts/distro.org).
  # Engine contract needs git, swipl, python3 and coreutils tools.
  distro = pkgs.writeShellApplication {
    name = "distro";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.git
      pkgs.python3
      pkgs.swi-prolog
    ];
    text = builtins.readFile ../../../scripts/distro;
  };

  # Worktree-first guard for distro mutations (literate source:
  # scripts/distro-worktree.org).  The primary checkout is read-only for
  # agents; distro calls this before every mutating subcommand.
  distro-worktree = pkgs.writeShellApplication {
    name = "distro-worktree";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.git
      pkgs.python3
    ];
    text = builtins.readFile ../../../scripts/distro-worktree;
  };

  # merge-on-green: merge exactly the verified PR head after CI is green.
  # Canonical script source: the pinned skills input (the same content
  # deployed as the opencode merge-on-green skill).  distro ship hands
  # the ensured PR number to it.
  merge-on-green = pkgs.writeShellApplication {
    name = "merge-on-green";
    runtimeInputs = [ pkgs.git ];
    text = ''exec ${pkgs.python3}/bin/python3 ${
      inputs.skills.lib.skills."merge-on-green" + "/scripts/merge-on-green"
    } "$@"'';
  };

  # Canonical ZARA expert shell CLI (repo-local packs + REPL/query interface).
  zaraExpert = (import ../../../.zara/experts { inherit pkgs; }).cli;
in
{
  options = {
    base.enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Enable the base module which provides coreutils";
    };
  };

  config = lib.mkIf config.base.enable {
    home.packages = (with pkgs; [
      nixpkgs-fmt
      git
      stow # until i have nix handles it
      grc
      htop
      jq
      fzf
      rar
      zip
      coreutils-full
      progress
      starship
      curl
      tea # Forgejo CLI for git.starintel.actor
      forgejo-cli

    ]) ++ [ gitSync dotfilesSync archiveProlog distro distro-worktree merge-on-green zaraExpert ];
  };
}
