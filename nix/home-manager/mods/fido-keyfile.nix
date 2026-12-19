{
  config,
  lib,
  pkgs,
  ...
}:
let
  pythonEnv = pkgs.python3.withPackages (ps: [ ps.fido2 ]);

  fido2-keyfile = pkgs.writeShellApplication {
    name = "fido2-keyfile";
    runtimeInputs = [ pythonEnv ];
    text = ''
      exec ${pythonEnv}/bin/python ${./../files/fido2-keyfile/fido2-keyfile.py} "$@"
    '';
  };

  # Keep gnome-keyring's secret service from claiming the bus on hosts where
  # KeePassXC serves org.freedesktop.secrets instead.  D-Bus activation is
  # pointed at /bin/false and the XDG autostart entry is hidden; ssh agent and
  # pkcs11 components are left alone.
  keyringOverrides = {
    xdg.configFile."autostart/gnome-keyring-secrets.desktop".text = ''
      [Desktop Entry]
      Type=Application
      Name=gnome-keyring-secrets
      Hidden=true
    '';
    xdg.dataFile."dbus-1/services/org.freedesktop.secrets.service".text = ''
      [D-BUS Service]
      Name=org.freedesktop.secrets
      Exec=/bin/false
    '';
    xdg.dataFile."dbus-1/services/org.gnome.keyring.service".text = ''
      [D-BUS Service]
      Name=org.gnome.keyring
      Exec=/bin/false
    '';
  };
in
{
  options.fidoKeyfile = {
    enable = lib.mkEnableOption "FIDO2 hmac-secret keyfile tool";

    defaultSlot = lib.mkOption {
      type = lib.types.str;
      default = "keepassxc";
      description = "Default slot name for fido2-keyfile state and keyfiles.";
    };

    disableGnomeKeyring = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Block gnome-keyring's secret service from owning the bus.";
    };
  };

  config = lib.mkMerge [
    (lib.mkIf config.fidoKeyfile.enable {
      home.packages = [ fido2-keyfile ];
      home.sessionVariables.FIDO2_KEYFILE_SLOT = config.fidoKeyfile.defaultSlot;
    })
    (lib.mkIf (config.fidoKeyfile.enable && config.fidoKeyfile.disableGnomeKeyring) keyringOverrides)
  ];
}
