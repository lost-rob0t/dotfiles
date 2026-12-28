{
  home-manager,
  lib,
  pkgs,
}:

let
  module = ../nix/home-manager/mods/starintel-server.nix;

  mockStarServer = pkgs.stdenv.mkDerivation {
    pname = "star-server";
    version = "0";
    phases = "installPhase";
    installPhase = ''
      mkdir -p $out/bin
      printf '#!/bin/sh\necho fake\n' > $out/bin/star-server
      chmod +x $out/bin/star-server
    '';
  };

  mkFixture =
    extraStarIntelServer:
    home-manager.lib.homeManagerConfiguration {
      inherit pkgs;
      modules = [
        module
        {
          home.username = "test";
          home.homeDirectory = "/home/test";
          home.stateVersion = "23.11";
          starintelServer = {
            enable = true;
          }
          // extraStarIntelServer;
        }
      ];
    };

  # Default-shape fixture: no package, no service content to check against.
  fixture = mkFixture {
    actors = [ "/var/lib/starintel/actors/acme.lisp" ];
    addons = [
      "starintel-observability"
      "my-addon"
    ];
    leaseStoreBackend = "valkey";
    slynkPort = 4009;
    httpPublicMode = false;
    httpBulkMaxDocuments = 100;
    ingestWorkers = 8;
  };

  initText = fixture.config.xdg.configFile."starintel/init.lisp".text;
  serviceExec = lib.concatStringsSep " " fixture.config.systemd.user.services.starintel-server.Service.ExecStart;

  # Packaged fixture: a nix-provided package flows through home.packages and
  # the service exec.
  packagedFixture = mkFixture {
    package = mockStarServer;
  };
  packagedExec = lib.concatStringsSep " " packagedFixture.config.systemd.user.services.starintel-server.Service.ExecStart;
  packagedHomePackages = packagedFixture.config.home.packages;

  packagedAssertions =
    assert lib.assertMsg
      (
        lib.hasInfix "bin/star-server" packagedExec
        && lib.hasInfix "starintel/init.lisp" packagedExec
        && lib.elem mockStarServer packagedHomePackages
      )
      "starintel-server: a packaged instance must render the packaged binary, the init path, and home.packages";
    true;

  check = pkgs.runCommand "starintel-server-check" { nativeBuildInputs = [ pkgs.gnugrep ]; } ''
        cat > init.lisp <<'INIT'
    ${initText}
    INIT
        grep -F -- '(in-package :star)' init.lisp
        grep -F -- '(setf *couchdb-host* "127.0.0.1"' init.lisp
        grep -F -- '*couchdb-port* 5984' init.lisp
        grep -F -- '(uiop:getenv "COUCHDB_PASSWORD")' init.lisp
        grep -F -- '*rabbit-address* "127.0.0.1"' init.lisp
        grep -F -- '*http-api-port* 5000' init.lisp
        grep -F -- '*public-mode* nil' init.lisp
        grep -F -- '*bulk-max-documents* 100' init.lisp
        grep -F -- '*ingest-workers* 8' init.lisp
        grep -F -- '(load #P"/var/lib/starintel/actors/acme.lisp")' init.lisp
        grep -F -- '(load-addon :starintel-observability)' init.lisp
        grep -F -- '(load-addon :my-addon)' init.lisp
        grep -F -- '(setf *lease-store-backend* "valkey")' init.lisp
        grep -F -- '(setf *slynk-port* 4009)' init.lisp
        grep -F -- '(start-debugger)' init.lisp
        if grep -F -- '*couchdb-password* "' init.lisp; then
          echo 'password must never be embedded in the init file' >&2
          exit 1
        fi
        if grep -F -- 'memory' init.lisp; then
          echo 'memory backend must not appear when valkey is selected' >&2
          exit 1
        fi
        exec_text="${serviceExec}"
        grep -F -- 'star-server' <<<"$exec_text"
        grep -F -- '--init' <<<"$exec_text"
        grep -F -- 'starintel/init.lisp' <<<"$exec_text"
        touch $out
  '';
in
builtins.seq packagedAssertions check
