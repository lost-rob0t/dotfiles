{
  config,
  lib,
  ...
}:
let
  cfg = config.opencodeAgentEnforcement;
in
{
  options.opencodeAgentEnforcement.enable = lib.mkEnableOption "agent + git-worktree enforcement for OpenCode (agentworktree plugin)";

  config = lib.mkIf cfg.enable {
    opencode.hookPlugins.agentworktree = ../../../opencode/plugins/agentworktree/index.ts;
  };
}
