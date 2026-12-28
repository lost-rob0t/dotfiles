{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.starintelServer;
  lisp = import ../../lib/lisp.nix { inherit lib; };

  initPath = "${config.xdg.configHome}/starintel/init.lisp";

  # Never embed secrets here: the Lisp runtime reads the credentials at boot
  # from these environment variables, which the operator provisions outside the
  # Nix store (never in this file).
  couchdbPassword = "(or (uiop:getenv ${lisp.string cfg.couchdbPasswordEnv}) \"\")";
  rabbitmqPassword = "(or (uiop:getenv ${lisp.string cfg.rabbitmqPasswordEnv}) \"\")";

  httpMode = if cfg.httpPublicMode then "t" else "nil";

  loggingLog = "${cfg.loggingDirectory}/${cfg.loggingFile}";

  sections = builtins.filter (s: s != "") [
    (''
      ;;; CouchDB
      (setf *couchdb-host* ${lisp.string cfg.couchdbHost}
            *couchdb-port* ${toString cfg.couchdbPort}
            *couchdb-scheme* ${lisp.string cfg.couchdbScheme}
            *couchdb-user* ${lisp.string cfg.couchdbUser}
            *couchdb-password* ${couchdbPassword}
            *couchdb-default-database* ${lisp.string cfg.couchdbDefaultDatabase}
            *couchdb-event-log-database* ${lisp.string cfg.couchdbEventLogDatabase})
    '')
    (''
      ;;; RabbitMQ
      (setf *rabbit-address* ${lisp.string cfg.rabbitmqAddress}
            *rabbit-port* ${toString cfg.rabbitmqPort}
            *rabbit-user* ${lisp.string cfg.rabbitmqUser}
            *rabbit-password* ${rabbitmqPassword})
    '')
    (''
      ;;; HTTP
      (setf *http-api-address* ${lisp.string cfg.httpListenAddress}
            *http-api-port* ${toString cfg.httpPort}
            *public-mode* ${httpMode}
            *bulk-max-documents* ${toString cfg.httpBulkMaxDocuments})
    '')
    (''
      ;;; Concurrency
      (setf *ingest-workers* ${toString cfg.ingestWorkers}
            star.actors:*publish-timeout-seconds* ${toString cfg.publishTimeoutSeconds})
    '')
    (''
      ;;; Logging
      (ensure-directories-exist ${lisp.absolutePath cfg.loggingDirectory})
      (log:config ${lisp.keyword cfg.loggingBackend} ${lisp.string loggingLog} :file2 :sane)
    '')
    (
      if cfg.actors == [ ] then
        ""
      else
        (''
          ;;; Optional local actors
          ${lib.concatStringsSep "\n" (map (a: "(load ${lisp.absolutePath a})") cfg.actors)}
        '')
    )
    (
      if cfg.addons == [ ] then
        ""
      else
        (''
          ;;; Optional addons
          ${lib.concatStringsSep "\n" (map (a: "(load-addon ${lisp.keyword a})") cfg.addons)}
        '')
    )
    (
      if cfg.leaseStoreBackend == "memory" then
        ""
      else
        (''
          ;;; Optional durable target leases
          (setf *lease-store-backend* ${lisp.string cfg.leaseStoreBackend})
        '')
    )
    (
      if cfg.slynkPort == null then
        ""
      else
        (''
          ;;; Optional SLYNK debugger — remote code execution; loopback/SSH
          ;;; forwarding only. Never expose it on a public interface.
          (setf *slynk-port* ${toString cfg.slynkPort})
          (start-debugger)
        '')
    )
  ];

  renderedInit = ''
    ;; StarIntel server init file -- GENERATED, do not edit by hand.
    ;; Change the starintelServer.* Home Manager options instead
    ;; (see nix/home-manager/mods/starintel-server.nix).
    ;; Rendered via nix/lib/lisp.nix from this Nix configuration.
    (in-package :star)

    ${lib.concatStringsSep "\n\n" sections}

    (format t "~&StarIntel configuration loaded.~%")
  '';

  packaged = cfg.package != null;

  starServerBin = if packaged then "${lib.getExe' cfg.package "star-server"}" else cfg.command;

  # ExecStart is a list of arguments (systemd does not strip shell quoting),
  # so space-containing paths pass through as a single argument.
  serviceExec = [
    starServerBin
    "start"
    "--init"
    initPath
  ];

  workingDirectory = cfg.workingDirectory;
in
{
  options.starintelServer = {
    enable = lib.mkEnableOption "StarIntel server instance (nix -> lisp init file + systemd user service)";

    # Installation ---------------------------------------------------------
    package = lib.mkOption {
      type = lib.types.nullOr lib.types.package;
      default = null;
      description = ''
        Optional nix package providing bin/star-server. When set, the package is
        added to home.packages and the service runs the packaged binary. When
        null, `command` is used (e.g. a star-server already on PATH).
      '';
    };

    command = lib.mkOption {
      type = lib.types.str;
      default = "star-server";
      description = "star-server executable used when no package is provided. Expected on PATH (Home Manager's profile bin directory is added to the service PATH).";
    };

    # Service ---------------------------------------------------------------
    service.enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Run the instance as a systemd user service. The init file is always generated; only the service is optional.";
    };

    workingDirectory = lib.mkOption {
      type = lib.types.str;
      default = "${config.home.homeDirectory}/.local/state/starintel";
      description = "Directory the server runs from (log files and relative actor paths resolve here). Created owner-only by an activation step.";
    };

    # CouchDB ----------------------------------------------------------------
    couchdbHost = lib.mkOption {
      type = lib.types.str;
      default = "127.0.0.1";
      description = "CouchDB host.";
    };

    couchdbPort = lib.mkOption {
      type = lib.types.port;
      default = 5984;
      description = "CouchDB port.";
    };

    couchdbScheme = lib.mkOption {
      type = lib.types.enum [
        "http"
        "https"
      ];
      default = "http";
      description = "CouchDB scheme.";
    };

    couchdbUser = lib.mkOption {
      type = lib.types.str;
      default = "admin";
      description = "CouchDB user. Credentials stay out of the store: the password is read from the environment (see couchdbPasswordEnv).";
    };

    couchdbPasswordEnv = lib.mkOption {
      type = lib.types.str;
      default = "COUCHDB_PASSWORD";
      description = "Environment variable the server reads the CouchDB password from at boot. The password is never written into the Nix store or the init file.";
    };

    couchdbDefaultDatabase = lib.mkOption {
      type = lib.types.str;
      default = "starintel";
      description = "Default database name.";
    };

    couchdbEventLogDatabase = lib.mkOption {
      type = lib.types.str;
      default = "starintel-event-source";
      description = "Event log database name.";
    };

    # RabbitMQ -------------------------------------------------------------
    rabbitmqAddress = lib.mkOption {
      type = lib.types.str;
      default = "127.0.0.1";
      description = "RabbitMQ address.";
    };

    rabbitmqPort = lib.mkOption {
      type = lib.types.port;
      default = 5672;
      description = "RabbitMQ port.";
    };

    rabbitmqUser = lib.mkOption {
      type = lib.types.str;
      default = "guest";
      description = "RabbitMQ user. The password is read from the environment (see rabbitmqPasswordEnv).";
    };

    rabbitmqPasswordEnv = lib.mkOption {
      type = lib.types.str;
      default = "RABBITMQ_PASSWORD";
      description = "Environment variable the server reads the RabbitMQ password from at boot. The password is never written into the Nix store or the init file.";
    };

    # HTTP ------------------------------------------------------------------
    httpListenAddress = lib.mkOption {
      type = lib.types.str;
      default = "127.0.0.1";
      description = "HTTP API listen address. Loopback by default; only expose on a network when the HTTP contract is understood.";
    };

    httpPort = lib.mkOption {
      type = lib.types.port;
      default = 5000;
      description = "HTTP API port.";
    };

    httpPublicMode = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "StarIntel public mode (public-read /api/v1/search and /api/v1/stats). Set false for authenticated-only deployments.";
    };

    httpBulkMaxDocuments = lib.mkOption {
      type = lib.types.int;
      default = 500;
      description = "Bulk-ingest document ceiling (>= 1).";
    };

    # Concurrency ------------------------------------------------------------
    ingestWorkers = lib.mkOption {
      type = lib.types.int;
      default = 4;
      description = "Number of ingest workers (>= 1).";
    };

    publishTimeoutSeconds = lib.mkOption {
      type = lib.types.float;
      default = 5.0;
      description = "Actor publish timeout in seconds (> 0).";
    };

    # Logging ----------------------------------------------------------------
    loggingDirectory = lib.mkOption {
      type = lib.types.str;
      default = "${config.home.homeDirectory}/.local/state/starintel/logs";
      description = "Absolute directory holding the server log files. Created by the init file when the server starts.";
    };

    loggingFile = lib.mkOption {
      type = lib.types.str;
      default = "star-server.log";
      description = "Log file name under loggingDirectory.";
    };

    loggingBackend = lib.mkOption {
      type = lib.types.str;
      default = "daily";
      description = "log:config backend keyword (e.g. daily, monthly, sane).";
    };

    # Optional local actors --------------------------------------------------
    actors = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "Absolute paths to custom actor definition .lisp files, rendered as (load #P\"...\") forms in the init file.";
    };

    # Optional addons --------------------------------------------------------
    addons = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "Addon names to load via (load-addon :name), e.g. [ \"starintel-observability\" ]. Addons are trusted operator code; the export gate is controlled at runtime by STAR_OBSERVABILITY_* env vars.";
    };

    # Durable target leases --------------------------------------------------
    leaseStoreBackend = lib.mkOption {
      type = lib.types.enum [
        "memory"
        "valkey"
      ];
      default = "memory";
      description = "Durable lease backend (memory = in-process, no external dependency; valkey = Valkey lease store).";
    };

    # SLYNK debugger ---------------------------------------------------------
    slynkPort = lib.mkOption {
      type = lib.types.nullOr lib.types.port;
      default = null;
      description = "Optional SLYNK debugger port. SLYNK is remote code execution and must be loopback/SSH-forwarded only. Null disables the debugger entirely.";
    };
  };

  config = lib.mkIf cfg.enable {
    home.packages = lib.optional packaged cfg.package;

    xdg.configFile."starintel/init.lisp".text = renderedInit;

    systemd.user.services.starintel-server = lib.mkIf cfg.service.enable {
      Unit = {
        Description = "StarIntel server instance";
        After = [ "network-online.target" ];
      };

      Service = {
        ExecStart = serviceExec;
        WorkingDirectory = workingDirectory;
        Restart = "on-failure";
        RestartSec = "5s";
        # Operator-controlled envs (COUCHDB_PASSWORD, RABBITMQ_PASSWORD,
        # VALKEY_*) reach the server through the operator's own EnvironmentFile;
        # nothing is written into the unit or the init file here.
        Environment = "PATH=${config.home.profileDirectory}/bin:/run/current-system/sw/bin:/usr/bin";
      };

      Install.WantedBy = [ "default.target" ];
    };

    # Owner-only working directory, created at activation time.
    home.activation.starintelServerMkdir = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
      $DRY_RUN_CMD mkdir -p ${lib.escapeShellArg workingDirectory}
      $DRY_RUN_CMD chmod 700 ${lib.escapeShellArg workingDirectory}
    '';
  };
}
