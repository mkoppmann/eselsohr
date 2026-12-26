# The NixOS module, which runs Eselsohr as a service and installs commands for its collections.
{ self }:
{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (lib) mkOption types;
  cfg = config.services.eselsohr;

  dataDirectory = "/var/lib/eselsohr";
  backupDirectory = "/var/lib/eselsohr-backup";

  environment = {
    ESELSOHR_DATA_DIR = dataDirectory;
    ESELSOHR_LISTEN = "systemd";
    ESELSOHR_PUBLIC_ORIGIN = cfg.publicOrigin;
  }
  // lib.optionalAttrs (cfg.collectionQuota != null) {
    ESELSOHR_COLLECTION_QUOTA = toString cfg.collectionQuota;
  };

  # Reads the sections of a unit file. A setting with several lines becomes a list, as in the options of NixOS.
  # A line that is neither a setting nor a comment, such as the rest of a continued one, is an error.
  readUnit =
    file:
    let
      isSetting = line: line != "" && !lib.hasPrefix "#" line;
      readSetting =
        line:
        let
          setting = builtins.match "([A-Za-z]+)=(.*)" line;
          value = lib.last setting;
        in
        {
          ${lib.head setting} = if value == "true" then true else value;
        };
      join = _: values: if lib.length values == 1 then lib.head values else values;
      readSection =
        section:
        let
          lines = lib.splitString "\n" section;
        in
        {
          name = lib.removeSuffix "]" (lib.head lines);
          value = lib.zipAttrsWith join (map readSetting (lib.filter isSetting (lib.tail lines)));
        };
    in
    lib.listToAttrs (
      map readSection (lib.tail (lib.splitString "\n[" ("\n" + builtins.readFile file)))
    );

  serviceFile = readUnit ../contrib/systemd/eselsohr.service;
  socketFile = readUnit ../contrib/systemd/eselsohr.socket;
  backupFile = readUnit ../contrib/systemd/eselsohr-backup.service;

  # On NixOS, the variables come from the options, and the programs are in other places.
  withoutVariables =
    unit:
    removeAttrs unit [
      "Environment"
      "EnvironmentFile"
    ];
  service = withoutVariables serviceFile.Service // {
    ExecStartPre = "${pkgs.coreutils}/bin/${serviceFile.Service.ExecStartPre}";
    ExecStart = "${lib.getExe cfg.package} serve";
  };

  # The commands run with the same user, directories, and restrictions.
  # Settings that a server adds to the unit of the service itself don’t reach them.
  shared = removeAttrs service [
    "ExecStart"
    "Restart"
    "RestartSec"
    "Type"
  ];

  # SQLite acts on files that a compromised service could have written, so the cleanup can only read the backups.
  # systemd creates their directory if it is missing.
  cleanup = shared // {
    inherit (backupFile.Service) StateDirectory;
    BindReadOnlyPaths = [
      shared.BindReadOnlyPaths
      backupDirectory
    ];
  };

  # A transient unit takes its settings as arguments, where a list becomes several assignments.
  settings =
    unit:
    lib.mapAttrsToList (name: value: "--setenv=${name}=${value}") environment
    ++ lib.concatLists (
      lib.mapAttrsToList (
        name: value:
        map (item: "--property=${name}=${if item == true then "true" else item}") (lib.toList value)
      ) unit
    );

  # systemd passes the standard input and output of a command to the unit, so a restore can read its backup, and neither the owner URL nor a backup or an export reaches the journal.
  # With another type of service, a backup that systemd stops early would count as a success.
  commandIn =
    unit: name: description: arguments:
    pkgs.writeShellScriptBin name ''
      exec ${config.systemd.package}/bin/systemd-run --quiet --pipe --wait --collect --service-type=oneshot \
        --description=${lib.escapeShellArg description} \
        ${lib.escapeShellArgs (settings unit)} \
        ${lib.getExe cfg.package} ${arguments}
    '';
  command = commandIn shared;
in
{
  # Without this, a server on which two modules import this one would fail with options that are declared twice.
  key = toString ./module.nix;
  imports = [ ./reverse-proxy.nix ];

  options.services.eselsohr = {
    enable = lib.mkEnableOption "Eselsohr, a bookmark manager without user accounts";

    package = mkOption {
      type = types.package;
      default = self.packages.${pkgs.stdenv.hostPlatform.system}.default;
      defaultText = lib.literalMD "the package of the flake";
      description = "The package that provides Eselsohr.";
    };

    publicOrigin = mkOption {
      type = types.str;
      example = "https://bookmarks.example.org";
      description = ''
        The origin under which browsers reach Eselsohr, and with which every link starts, without a trailing slash.
        It needs `https`, except for a loopback host.
      '';
    };

    listen = mkOption {
      # systemd would also accept a port alone, which is open on every address, and an abstract socket, which every user can connect to.
      type = types.strMatching "/.+|[0-9.]+:[0-9]+|\\[[0-9a-fA-F:.]+]:[0-9]+";
      default = "/run/eselsohr/socket";
      example = "[::1]:6979";
      description = ''
        The Unix socket on which Eselsohr listens, or an IP address and a port.
        Only root and the group `eselsohr` can connect to the socket.
        A port is open to every user of the server, and Eselsohr offers no TLS there.
      '';
    };

    collectionQuota = mkOption {
      type = types.nullOr types.ints.positive;
      default = null;
      example = 20000;
      description = "The number of articles at which a collection is full, or null for the default of Eselsohr.";
    };

    backup = {
      enable = lib.mkEnableOption "a daily backup of all collections to `${backupDirectory}`, at the time in `systemd.services.eselsohr-backup.startAt`";

      days = mkOption {
        type = types.ints.positive;
        default = 30;
        description = ''
          The number of days for which one can go back to an earlier state of a collection.
          A backup is deleted once the next one is older than this, so an existing collection always keeps its newest one.
        '';
      };
    };
  };

  config = lib.mkIf cfg.enable {
    environment.systemPackages = [
      (command "eselsohr-create-collection" "Create an Eselsohr collection" "create-collection")
      (command "eselsohr-backup" "Back up an Eselsohr collection" ''backup "$@"'')
      (command "eselsohr-restore" "Restore an Eselsohr collection" ''restore "$@"'')
      (command "eselsohr-export" "Export the articles of an Eselsohr collection" ''export "$@"'')
      (command "eselsohr-reset-owner" "Reset the owner of an Eselsohr collection" ''reset-owner "$@"'')
      # It also looks for backups if the daily ones are off, because older ones can remain.
      (commandIn cleanup "eselsohr-cleanup" "Remove deleted Eselsohr collections"
        ''cleanup --backups ${backupDirectory} "$@"''
      )
    ];

    users.users.eselsohr = {
      isSystemUser = true;
      group = "eselsohr";
    };
    users.groups.eselsohr = { };

    systemd = {
      sockets.eselsohr = {
        unitConfig = lib.mapAttrs (_: lib.toList) socketFile.Unit;
        listenStreams = [ cfg.listen ];
        socketConfig = removeAttrs socketFile.Socket [ "ListenStream" ];
      };

      services.eselsohr = {
        # A server can add to a list, for example to After.
        unitConfig = lib.mapAttrs (_: lib.toList) serviceFile.Unit;
        # A switch only opens another socket if the service changes too.
        restartTriggers = [ cfg.listen ];
        wantedBy = [ serviceFile.Install.WantedBy ];
        inherit environment;
        serviceConfig = service;
      };

      services.eselsohr-backup = lib.mkIf cfg.backup.enable {
        unitConfig = lib.mapAttrs (_: lib.toList) backupFile.Unit;
        startAt = lib.mkDefault "daily";
        inherit environment;
        serviceConfig =
          shared
          // withoutVariables backupFile.Service
          // {
            ExecStart = "${lib.getExe cfg.package} backup-all --days ${toString cfg.backup.days} ${backupDirectory}";
            BindPaths = [
              shared.BindPaths
              backupDirectory
            ];
          };
      };
      # Catches up on a run during which the machine was off.
      timers.eselsohr-backup = lib.mkIf cfg.backup.enable { timerConfig.Persistent = true; };
    };
  };
}
