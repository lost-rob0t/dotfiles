# symbolic-design MCP: one merged server for the symbolic AI stack
# (audit/red-team gate, ADADR design loop, machine decision records,
# language KB). Canonical source is the live checkout
# ~/starintel/symbolic-design (see its README); HM registers the server,
# it does not vendor it. Only `node` comes from the Nix store.
{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.symbolicDesignMcp;
in
{
  options.symbolicDesignMcp = {
    enable = lib.mkEnableOption "symbolic-design MCP server for OpenCode";

    root = lib.mkOption {
      type = lib.types.path;
      default = "${config.home.homeDirectory}/starintel/symbolic-design";
      defaultText = "~/starintel/symbolic-design";
      description = "symbolic-design checkout providing bin/symbolic-design.mjs.";
    };
  };

  config = lib.mkIf cfg.enable {
    programs.mcp = {
      enable = true;
      servers."symbolic-design" = {
        command = lib.getExe pkgs.nodejs;
        args = [ "${cfg.root}/bin/symbolic-design.mjs" ];
        enabled = true;
      };
    };

    programs.opencode = {
      enable = lib.mkDefault true;
      enableMcpIntegration = true;
    };
  };
}
