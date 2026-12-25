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

  # The service and the commands run with the same user, directories, and restrictions.
  # Settings that a server adds to the unit of the service itself don’t reach the commands.
  shared = {
    User = "eselsohr";
    Group = "eselsohr";
    # systemd only creates the outer directory. It acts as root, and the service could replace the inner one by a link.
    StateDirectory = "eselsohr";
    StateDirectoryMode = "0700";
    UMask = "0077";
    ExecStartPre = "${pkgs.coreutils}/bin/mkdir -p ${dataDirectory}/collections";

    # The memory contains bearers.
    LimitCORE = 0;

    # The data directory is the only place to write to.
    # ProtectSystem leaves parts of the first three directories writable, and the others can contain files of other programs.
    ProtectSystem = "strict";
    InaccessiblePaths = [
      "/dev/mqueue"
      "/dev/shm"
      "/sys/fs/cgroup"
      "/tmp"
      "/var/tmp"
    ];
    # Nothing else in this directory is visible, also if it is created later, such as the one with the backups.
    TemporaryFileSystem = "/var/lib:ro";
    BindPaths = [ dataDirectory ];
    PrivateDevices = true;
    ProtectHome = true;

    CapabilityBoundingSet = "";
    LockPersonality = true;
    MemoryDenyWriteExecute = true;
    NoNewPrivileges = true;
    PrivateIPC = true;
    PrivateUsers = true;
    ProcSubset = "pid";
    ProtectClock = true;
    ProtectControlGroups = true;
    ProtectHostname = true;
    ProtectKernelLogs = true;
    ProtectKernelModules = true;
    ProtectKernelTunables = true;
    ProtectProc = "invisible";
    RestrictAddressFamilies = [
      "AF_INET"
      "AF_INET6"
    ];
    RestrictNamespaces = true;
    RestrictRealtime = true;
    RestrictSUIDSGID = true;
    SystemCallArchitectures = "native";
    SystemCallErrorNumber = "EPERM";
    # RestrictAddressFamilies doesn’t see the sockets that socketpair and io_uring, a part of @aio, open.
    SystemCallFilter = [
      "@system-service"
      "~@privileged @resources @aio socketpair"
    ];
  };

  # systemd also creates the directory of the backups.
  withBackups = shared // {
    StateDirectory = [
      shared.StateDirectory
      "eselsohr-backup"
    ];
  };

  # A transient unit takes its settings as arguments, where a list becomes several assignments.
  settings =
    unit:
    lib.mapAttrsToList (name: value: "--setenv=${name}=${value}") environment
    ++ lib.concatLists (
      lib.mapAttrsToList (
        name: value:
        map (
          item: "--property=${name}=${if lib.isBool item then lib.boolToString item else toString item}"
        ) (lib.toList value)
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
      # SQLite acts on files that a compromised service could have written, so this command can only read the backups.
      # It also looks for them if the daily backups are off, because older ones can remain.
      (commandIn (withBackups // { BindReadOnlyPaths = [ backupDirectory ]; }) "eselsohr-cleanup"
        "Remove deleted Eselsohr collections"
        ''cleanup --backups ${backupDirectory} "$@"''
      )
    ];

    users.users.eselsohr = {
      isSystemUser = true;
      group = "eselsohr";
    };
    users.groups.eselsohr = { };

    # systemd opens the socket, so the service needs no access to Unix sockets or to their directory.
    systemd.sockets.eselsohr = {
      description = "Socket of Eselsohr";
      # Otherwise, a request would start a stopped service, for example during a restore.
      partOf = [ "eselsohr.service" ];
      listenStreams = [ cfg.listen ];
      socketConfig = {
        SocketGroup = "eselsohr";
        SocketMode = "0660";
        # A program that still has the old socket then receives no more requests.
        RemoveOnStop = true;
        # An address other than the loopback one may only exist some time after the start.
        FreeBind = true;
      };
    };

    systemd.services.eselsohr = {
      description = "Eselsohr";
      requires = [ "eselsohr.socket" ];
      after = [ "network.target" ];
      # A switch only opens another socket if the service changes too.
      restartTriggers = [ cfg.listen ];
      wantedBy = [ "multi-user.target" ];
      inherit environment;
      serviceConfig = shared // {
        ExecStart = "${lib.getExe cfg.package} serve";
        Type = "exec";
        Restart = "on-failure";
        # Without this pause, systemd would give up after five attempts.
        RestartSec = 5;
        # Each connection needs a descriptor, and the usual limit of 1024 is meant for programs that call select.
        LimitNOFILE = 16384;
      };
    };

    systemd.services.eselsohr-backup = lib.mkIf cfg.backup.enable {
      description = "Back up all Eselsohr collections";
      startAt = lib.mkDefault "daily";
      inherit environment;
      serviceConfig = withBackups // {
        ExecStart = "${lib.getExe cfg.package} backup-all --days ${toString cfg.backup.days} ${backupDirectory}";
        Type = "oneshot";
        # A run that doesn’t end would prevent all later ones.
        TimeoutStartSec = "1h";
        BindPaths = shared.BindPaths ++ [ backupDirectory ];
        PrivateNetwork = true;
      };
    };
    # Catches up on a run during which the machine was off.
    systemd.timers.eselsohr-backup = lib.mkIf cfg.backup.enable { timerConfig.Persistent = true; };
  };
}
