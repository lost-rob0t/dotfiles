{
  config,
  lib,
  ...
}:
let
  cfg = config.opencodeKblog;
in
{
  options.opencodeKblog.enable = lib.mkEnableOption "end-of-turn session KB serialization (kblog hook plugin)";

  config = lib.mkIf (cfg.enable && config.opencode.enable && config.kbRoam.enable) {
    opencode.hookPlugins.kblog = ../../../opencode/plugins/kblog/index.ts;
  };
}
