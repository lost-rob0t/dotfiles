{ lib, pkgs, config, ... }:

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
      gh # GitHub CLI for gptel devlog
      tea # Forgejo CLI for git.starintel.actor
      swi-prolog # symbolic devlog/KB queries
      forgejo-cli

    ]) ++ [ gitSync dotfilesSync archiveProlog distro ];
  };
}
