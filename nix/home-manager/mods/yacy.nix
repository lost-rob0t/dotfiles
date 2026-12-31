{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.yacy;
in
{
  options.yacy = {
    enable = lib.mkEnableOption "the local YaCy search peer";

    checkout = lib.mkOption {
      type = lib.types.path;
      default = "${config.home.homeDirectory}/starintel/yacy";
      description = "YaCy checkout containing startYACY.sh and DATA/.";
    };

    heap = lib.mkOption {
      type = lib.types.str;
      default = "Xmx8g";
      description = "JVM heap argument passed through YACY_JAVASTART_XMX.";
    };
  };

  config = lib.mkIf cfg.enable {
    systemd.user.services.yacy = {
      Unit = {
        Description = "YaCy local search peer";
        Documentation = "https://yacy.net/";
        After = [ "network-online.target" ];
        Wants = [ "network-online.target" ];
      };

      Service = {
        Type = "simple";
        WorkingDirectory = cfg.checkout;
        Environment = [
          "YACY_JAVASTART_XMX=${cfg.heap}"
          "PATH=${pkgs.jdk21}/bin:${config.home.profileDirectory}/bin:/run/wrappers/bin:/usr/bin:/bin"
        ];
        ExecStart = "${cfg.checkout}/startYACY.sh --foreground";
        ExecStop = "${cfg.checkout}/stopYACY.sh";
        Restart = "on-failure";
        RestartSec = 10;
      };

      Install.WantedBy = [ "default.target" ];
    };
  };
}
