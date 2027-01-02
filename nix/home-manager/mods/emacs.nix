{
  lib,
  pkgs,
  config,
  inputs,
  ...
}:
let
  starintelAdmin = pkgs.callPackage ../../packages/starintel-admin { };
  aspellWithDicts = pkgs.aspellWithDicts (ds: with ds; [ en ]);
  doomEmacsWrapper = pkgs.writeShellScript "emacs-doom-default" ''
    set -euo pipefail

    real_emacs=${config.programs.emacs.finalPackage}/bin/emacs

    # Explicit profile/init-directory requests are intentional overrides.  Keep
    # those routed to the real Emacs binary unchanged so Chemacs, Android and
    # debugging profiles remain usable.
    for arg in "$@"; do
      case "$arg" in
        --with-profile|--with-profile=*|--init-directory|--init-directory=*)
          exec "$real_emacs" "$@"
          ;;
      esac
    done

    # Desktop Emacs is Doom by default.  Point Emacs at the Doom core checkout
    # directly instead of relying on profile routing for the normal entry point;
    # ~/.doom.d remains the authoritative user configuration.
    export DOOMDIR="''${DOOMDIR:-${config.home.homeDirectory}/.doom.d}"
    export EMACS_SERVER_NAME="''${EMACS_SERVER_NAME:-doom}"
    exec "$real_emacs" \
      --init-directory "${config.home.homeDirectory}/.config/emacs" \
      "$@"
  '';
in
{
  imports = [
    ./gpt-todos.nix
  ];

  options = with lib; {
    emacs = {
      enable = mkOption {
        type = types.bool;
        description = "Enable emacs";
        default = true;
      };
      package = mkOption {
        type = types.package;
        default = pkgs.emacs;
        description = "Which emacs package to use?";
      };
      gitUser = mkOption {
        type = types.str;
        default = config.home.username;
        description = "Configure Git to use this username";
      };
      gitEmail = mkOption {
        type = types.str;
        description = "Configure Git to use this email.";
      };
      diredXDG = {
        enable = mkOption {
          type = types.bool;
          default = true;
          description = "Create XDG associations for file management via dired.";
        };

        pkg = mkOption {
          type = types.package;
          description = "Desktop/XDG association for files in emacs.";
        };
      };
      extraPackages = mkOption {
        type = types.listOf types.package;
        default = [ ];
        description = "Extra packages to install ontop of the base ones included with this module";
      };
    };
  };

  config = with lib; mkIf config.emacs.enable {
    # The literate Doom operator UI invokes this portable control-plane client.
    # Install it in the Home Manager profile so both Emacs and the shell resolve
    # the same pinned executable through PATH.
    # aspellWithDicts provides a wrapped aspell (ASPELL_CONF with dict-dir) and
    # the en_US dictionary directory for both shell tools and Emacs ispell.
    home.packages = [
      starintelAdmin
      aspellWithDicts
    ];

    home.sessionVariables = {
      # TEMPORARY until feature/editorial-tracker merges into the primary
      # checkout: the editorial shipping board lives on this worktree. Revert
      # to starintel/starintel-social-presence once it lands there.
      STARINTEL_SOCIAL_ROOT =
        "${config.home.homeDirectory}/git/worktrees/starintel-social-presence-feature-editorial-tracker";
      # Existing shell aliases and $EDITOR/$VISUAL invoke emacsclient without an
      # explicit socket.  Keep them attached to the Doom server by default.
      EMACS_SOCKET_NAME = "doom";
    };

    # ~/.local/bin is intentionally first in PATH in bash.org.  Keep the Nix
    # Emacs package available as the implementation, but make the user-facing
    # `emacs` command launch Doom unless an explicit alternate profile is given.
    home.file.".local/bin/emacs" = {
      source = doomEmacsWrapper;
      executable = true;
      force = true;
    };

    emacs.diredXDG.pkg = pkgs.makeDesktopItem {
      name = "dired";
      desktopName = "Dired";
      exec = "emacsclient --eval \"(dired \"%f\")\"";
      terminal = false;
      mimeTypes = [
        "application/x-directory"
        "inode/directory"
      ];
    };

    programs.git = {
      enable = true;
      settings = {
        user = {
          name = config.emacs.gitUser;
          email = config.emacs.gitEmail;
        };
        merge.conflictStyle = "diff3";
      };
    };

    # programs.gpg.enable = true;
    programs.emacs = {
      enable = true;
      package = config.emacs.package;
      extraPackages = epkgs: [
        (inputs.emacs-auto-research.lib.mkPackage { inherit pkgs epkgs; })
        pkgs.shfmt
        epkgs.khoj
        epkgs.vterm
        epkgs.direnv
        epkgs.lsp-pyright
        epkgs.pylint
        epkgs.w3m
        epkgs.pandoc
        epkgs.xclip
        aspellWithDicts
        pkgs.libnotify # for alert.el
        pkgs.xdotool # for emacs everywhere
        pkgs.ffmpegthumbnailer # Video thumbnails
        pkgs.imagemagick # photo thumbnails
        pkgs.mediainfo # audio previews
        pkgs.mpv # for bongo
        pkgs.pyright
        # TODO we need a single source of truth for python versions!
        pkgs.python311
        pkgs.python311Packages.flake8
        # Notifications
        pkgs.libnotify
        pkgs.coreutils
        pkgs.zip
        pkgs.rar
        pkgs.ripgrep
        pkgs.bashInteractive
        pkgs.recoll
        # For emacs everywhere which seemly only works on xorg rn
        pkgs.xwininfo
        pkgs.xdotool
        pkgs.fd
      ];
    };

    xdg = mkIf config.emacs.diredXDG.enable {
      mimeApps = {
        enable = true;
        associations.added = {
          "application/x-directory" = [ "$config.emacs.diredXDG.pkg" ];
          "inode/directory" = [ "$config.emacs.diredXDG.pkg" ];
        };
        defaultApplications = {
          "application/x-directory" = [ "$config.emacs.diredXDG.pkg" ];
          "inode/directory" = [ "$config.emacs.diredXDG.pkg" ];
        };
      };
    };
  };
}
