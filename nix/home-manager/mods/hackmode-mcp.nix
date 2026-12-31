{ config, lib, pkgs, ... }:

let
  cfg = config.hackmodeMcp;

  # Hackmode MCP stdio server (hm-mcp), built by the HackOS flake
  # (nsaspy/hackos, pkgs/hackmode). The VM previously got this binary only
  # via a manual closure import into /usr/local/bin; this module makes it a
  # declarative Home Manager package + MCP registration so a fresh
  # `home-manager switch` provides it. The flake input is pinned in
  # flake.lock; bump it deliberately like the other inputs.
  hackmodeMcpPackage =
    let
      # SSH transport: Forgejo requires auth for writes but anonymous HTTPS
      # fetch fails in non-interactive eval ("could not read Username");
      # the operator's SSH key is available to Nix fetches. Same reason the
      # dotfiles `origin` remote is ssh, not https.
      #
      # On hosts where the default ssh identity misses (archlinux VM: the
      # forgejo key is ~/.ssh/id_ed25519_forgejo, registered as
      # "archvm-forgejo", but default ssh offers no identity for this host),
      # set GIT_SSH_COMMAND / SSH_AUTH_SOCK to that key when switching.
      hackos = builtins.getFlake "git+ssh://forgejo@git.starintel.actor/nsaspy/hackos?rev=534d328f4c72f02dd18b3204edcf7aa0acadaa3b";
    in
    hackos.packages.${pkgs.stdenv.hostPlatform.system}.hm-mcp;
in
{
  options.hackmodeMcp = {
    enable = lib.mkEnableOption "Hackmode MCP stdio server (hm-mcp) for OpenCode";
  };

  config = lib.mkIf cfg.enable {
    home.packages = [ hackmodeMcpPackage ];

    programs.mcp = {
      enable = true;
      servers.hackmode = {
        command = "${hackmodeMcpPackage}/bin/hm-mcp";
        enabled = true;
      };
    };

    programs.opencode = {
      enable = lib.mkDefault true;
      enableMcpIntegration = true;
    };
  };
}
