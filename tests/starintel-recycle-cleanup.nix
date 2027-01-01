{
  homeConfigurations,
  lib,
  pkgs,
}:

let
  flakeHome = homeConfigurations."unseen@flake";
  desktopHome = homeConfigurations."unseen@desktop";
  service = flakeHome.config.systemd.user.services.starintel-recycle-cleanup;
  timer = flakeHome.config.systemd.user.timers.starintel-recycle-cleanup;
in
pkgs.runCommand "starintel-recycle-cleanup-check"
  {
    nativeBuildInputs = [ pkgs.gnugrep ];
  }
  ''
    test ${lib.escapeShellArg timer.Timer.OnCalendar} = "*-*-01 04:00:00"
    test ${lib.escapeShellArg timer.Timer.Unit} = "starintel-recycle-cleanup.service"
    test ${lib.escapeShellArg service.Service.Type} = "oneshot"
    test -x ${lib.escapeShellArg service.Service.ExecStart}
    grep -Fq '.recycle' ${lib.escapeShellArg service.Service.ExecStart}
    grep -Fq 'starintel-recycle-cleanup.lock' ${lib.escapeShellArg service.Service.ExecStart}
    ${lib.optionalString (desktopHome.config.systemd.user.timers ? starintel-recycle-cleanup) ''
      echo 'desktop profile must not enable the share recycle timer' >&2
      exit 1
    ''}
    touch $out
  ''
