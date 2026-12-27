# Runs the NixOS module in a virtual machine that is configured like a server.
{ pkgs, module }:
let
  inherit (pkgs) lib;

  # Takes the place of Eselsohr and prints its user, whether it can read the backups, the sockets of other services that it can connect to, and every file and directory that it may write to.
  # It leaves out the files of its own process and the Nix store, which is read-only and too large for an emulated machine.
  probe = pkgs.writeShellScriptBin "eselsohr" ''
    export PATH=${pkgs.coreutils}/bin:${pkgs.findutils}/bin
    id --user --name
    if ls /var/lib/eselsohr-backup >/dev/null 2>&1; then echo readable; fi
    ${lib.getExe pkgs.python3} ${connect}
    find / '(' -path /proc -o -path '/nix/*store' ')' -prune -o '(' -type d -o -type f ')' -writable -print 2>/dev/null || true
  '';

  # Prints which of two sockets that are open to every user it can connect to.
  connect = pkgs.writeText "connect.py" ''
    from socket import AF_UNIX, SOCK_DGRAM, SOCK_STREAM, socket, socketpair

    for open_socket, path in [
        (lambda: socket(AF_UNIX, SOCK_STREAM), "/run/dbus/system_bus_socket"),
        (lambda: socketpair(AF_UNIX, SOCK_DGRAM)[0], "/run/systemd/journal/socket"),
    ]:
        try:
            open_socket().connect(path)
            print(path)
        except OSError:
            pass
  '';

  # The block of docs/operating.md that begins with these commands.
  replace =
    let
      start = "systemctl stop eselsohr\n(umask 077; ";
      afterStart = lib.elemAt (lib.splitString "\n```shell\n${start}" (builtins.readFile ../docs/operating.md)) 1;
    in
    pkgs.writeText "replace" "${start}${lib.head (lib.splitString "```" afterStart)}";
in
pkgs.testers.runNixOSTest {
  name = "eselsohr";

  # Without KVM, the machine is emulated, which takes much longer.
  requiredFeatures.kvm = false;

  nodes.machine =
    { lib, ... }:
    {
      # Several modules of a server can import it.
      imports = [
        module
        module
      ];

      services.eselsohr = {
        enable = true;
        publicOrigin = "https://bookmarks.example.org";
        collectionQuota = 1;
        backup = {
          enable = true;
          days = 7;
        };
      };

      users = {
        users.alice.isNormalUser = true;
        users.proxy = {
          isSystemUser = true;
          group = "proxy";
          extraGroups = [ "eselsohr" ];
        };
        groups.proxy = { };
      };
      environment.systemPackages = [ pkgs.sqlite ];

      specialisation = {
        port.configuration.services.eselsohr.listen = "[::1]:7000";
        malformed.configuration.services.eselsohr.publicOrigin =
          lib.mkForce "https://bookmarks.example.org/";
        probe.configuration.services.eselsohr.package = probe;
      };
    };

  testScript = { nodes, ... }: ''
    origin = "https://bookmarks.example.org"
    collections = "/var/lib/eselsohr/collections"
    backups = "/var/lib/eselsohr-backup"
    socket = "/run/eselsohr/socket"


    def owner_url(command: str) -> str:
        output = machine.succeed(command)
        [url] = [line for line in output.splitlines() if line.startswith(origin)]
        return url.removeprefix(origin)


    def curl(arguments: str, user: str = "proxy", group: str = "proxy") -> str:
        # runuser would write its arguments to the journal, which must not contain the owner URL.
        return f"setpriv --reuid {user} --regid {group} --init-groups curl --silent --show-error --fail --unix-socket {socket} http://localhost{arguments}"


    def request(arguments: str) -> str:
        return machine.succeed(curl(arguments))


    machine.wait_for_unit("eselsohr.service")

    with subtest("The service opens a new collection and stores articles up to the quota"):
        owner = owner_url("eselsohr-create-collection")
        assert "Migratory birds" not in request(owner)
        request(f"{owner}/add --data-urlencode url=https://example.org/birds --data-urlencode title='Migratory birds'")
        assert "Migratory birds" in request(owner)
        machine.fail(curl(f"{owner}/add --data-urlencode url=https://example.org/fish --data title=Fish"))

    with subtest("The owner URL doesn’t reach the journal"):
        secret = owner.split(".")[-1]
        journal = machine.succeed("journalctl --boot --output=json")
        assert "Create an Eselsohr collection" in journal
        assert secret not in journal

    file = machine.succeed(f"ls {collections}/*.sqlite").strip()
    collection = file.removeprefix(f"{collections}/").removesuffix(".sqlite")

    with subtest("Root gets a backup that doesn’t reach the journal"):
        machine.succeed(f"eselsohr-backup {collection} >/root/backup.sqlite")
        assert machine.succeed("sqlite3 /root/backup.sqlite 'SELECT title FROM article'") == "Migratory birds\n"
        machine.succeed("journalctl --sync", "journalctl --boot --output=export >/root/journal")
        machine.succeed("grep --text 'Back up an Eselsohr collection' /root/journal")
        machine.fail("grep --text 'Migratory birds' /root/journal")

    with subtest("Root gets an export that doesn’t reach the journal"):
        machine.succeed(f"eselsohr-export {collection} >/root/bookmarks.html")
        assert ">Migratory birds</A>" in machine.succeed("cat /root/bookmarks.html")
        machine.succeed("journalctl --sync", "journalctl --boot --output=export >/root/journal")
        machine.succeed("grep --text 'Export the articles of an Eselsohr collection' /root/journal")
        machine.fail("grep --text 'Migratory birds' /root/journal")

    with subtest("A failed backup or export gives a message, a failing status, and no output"):
        for command in ["eselsohr-backup", "eselsohr-export"]:
            message = machine.fail(f"{command} 00000000-0000-4000-8000-000000000000 2>&1 >/root/none")
            assert "There is no collection with this identifier." in message, message
            assert machine.succeed("cat /root/none") == ""

    with subtest("A backup that systemd stops is a failure"):
        machine.succeed(f"(echo 'BEGIN EXCLUSIVE;'; exec sleep 60) | sqlite3 {file} >/dev/null 2>&1 &")
        machine.wait_until_fails(f"sqlite3 {file} 'SELECT 1 FROM article'")
        machine.succeed(f"(status=0; eselsohr-backup {collection} || status=$?; echo $status >/root/status) >/root/none 2>/root/message &")
        machine.wait_until_succeeds("systemctl show --property=ExecMainPID --value 'run-*.service' | grep '^[1-9]'")
        machine.succeed("systemctl stop 'run-*.service'")
        assert machine.wait_until_succeeds("grep . /root/status") != "0\n"
        # Otherwise, the command would only have waited in vain for the collection.
        message = machine.succeed("cat /root/message")
        assert "Another program" not in message, message
        machine.succeed("pkill sqlite3")

    with subtest("Root can’t replace a collection by its backup while the service runs"):
        before = machine.succeed(f"ls -l --inode {file}")
        message = machine.fail(f"eselsohr-restore --replace {collection} 2>&1 </root/backup.sqlite")
        assert "Eselsohr or one of its commands is using the collections." in message, message
        assert machine.succeed(f"ls -l --inode {file}") == before

    with subtest("The documented commands replace a collection and keep its previous contents"):
        machine.succeed(
            f"sqlite3 {file} \"UPDATE article SET title = 'Native birds'\"",
            f"sed -e s/COLLECTION/{collection}/ -e s/PREVIOUS/previous.sqlite/ -e s/BACKUP/backup.sqlite/ ${replace} >/root/replace",
            "cd /root && sh -e replace",
            # A repetition keeps the previous contents too.
            "cd /root && sh -e replace",
        )
        assert machine.succeed("sqlite3 /root/previous.sqlite 'SELECT title FROM article'") == "Native birds\n"
        assert "Migratory birds" in request(owner)

    with subtest("Root replaces a damaged collection by its backup, which doesn’t reach the journal"):
        machine.succeed("systemctl stop eselsohr.service", f"truncate --size=1000 {file}")
        # Otherwise, a request could start the service.
        machine.fail(f"nc -z -U {socket}")
        message = machine.fail("eselsohr-restore 2>&1 </root/backup.sqlite")
        assert f"add --replace {collection}" in message, message
        assert collection in machine.succeed(f"eselsohr-restore --replace {collection} </root/backup.sqlite")
        assert machine.succeed(f"stat --format='%U %a' {file}") == "eselsohr 600\n"
        # The directory of the backups doesn’t exist yet.
        machine.fail(f"ls {backups}")
        assert machine.succeed("eselsohr-cleanup") == "There are no files of deleted collections.\n"
        machine.succeed("systemctl start eselsohr.service")
        assert "Migratory birds" in request(owner)
        machine.succeed("journalctl --sync", "journalctl --boot --output=export >/root/journal")
        machine.succeed("grep --text 'Restore an Eselsohr collection' /root/journal")
        machine.fail(f"grep --text -e 'Migratory birds' -e {secret} /root/journal")

    with subtest("Other users can’t read the collections, back one up, export one, restore one, create one, reset its owner, or clean up"):
        machine.succeed("runuser -u alice -- true")
        machine.fail("runuser -u alice -- ls /var/lib/eselsohr")
        machine.fail(f"runuser -u alice -- ls {collections}")
        machine.fail(f"runuser -u alice -- cat {file}")
        for command in [f"eselsohr-backup {collection}", f"eselsohr-export {collection}", "eselsohr-restore", "eselsohr-create-collection", f"eselsohr-reset-owner {collection}", "eselsohr-cleanup"]:
            message = machine.fail(f"runuser -u alice -- {command} 2>&1")
            assert "Failed to start transient service unit" in message, message
        assert machine.succeed(f"ls {collections}/*.sqlite").strip() == file

    with subtest("The timer catches up on the daily backup, which only root and the user of the service can read"):
        doomed = owner_url("eselsohr-create-collection")
        machine.succeed(
            "systemctl stop eselsohr-backup.timer",
            "touch --date='2 days ago' /var/lib/systemd/timers/stamp-eselsohr-backup.timer",
            "systemctl start eselsohr-backup.timer",
        )
        machine.wait_until_succeeds(f"[ $(ls {backups}/*.sqlite | wc --lines) = 2 ]")
        machine.wait_until_succeeds("systemctl show --property=ActiveState --value eselsohr-backup.service | grep --line-regexp inactive")
        machine.succeed("systemctl stop eselsohr-backup.timer")
        assert machine.succeed(f"stat --format='%U %a' {backups} {backups}/*").splitlines() == ["eselsohr 700", "eselsohr 600", "eselsohr 600"]
        assert machine.succeed(f"sqlite3 {backups}/{collection}.*.sqlite 'SELECT title FROM article'") == "Migratory birds\n"
        machine.fail(f"runuser -u alice -- ls {backups}")
        machine.succeed("journalctl --sync", "journalctl --boot --output=export >/root/journal")
        machine.succeed("grep --text 'Back up all Eselsohr collections' /root/journal")
        machine.fail("grep --text 'Migratory birds' /root/journal")

    with subtest("A daily backup that fails deletes nothing, and the next one deletes what is old"):
        stored = machine.succeed(f"cd {backups} && ls {collection}.*").split()
        older = [machine.succeed(f"date --utc --date='{days} days ago' +{collection}.%FT%H-%M-%SZ.sqlite").strip() for days in [10, 8]]
        machine.succeed(*[f"install --owner=eselsohr /dev/null {backups}/{name}" for name in older])
        machine.succeed(f"cp {file} /root/undamaged.sqlite", f"truncate --size=-1 {file}")
        # Two backups of a collection can’t begin in the same second.
        machine.succeed("sleep 1")
        machine.fail("systemctl start eselsohr-backup.service")
        machine.succeed("journalctl --sync")
        message = machine.succeed("journalctl --unit=eselsohr-backup.service --output=cat")
        assert f"There is no new backup of collection {collection}" in message, message
        assert machine.succeed(f"cd {backups} && ls {collection}.*").split() == older + stored
        machine.succeed(f"cat /root/undamaged.sqlite >{file}", "sleep 1", "systemctl start eselsohr-backup.service")
        [first, second, _] = machine.succeed(f"cd {backups} && ls {collection}.*").split()
        assert [first, second] == [older[1], *stored]
        assert machine.succeed("systemctl show --property=TimeoutStartUSec --value eselsohr-backup.service") == "1h\n"

    with subtest("The running service doesn’t see the backups, even if their directory is created again"):
        machine.succeed(f"rm -r {backups}", "systemctl start eselsohr-backup.service", f"ls {backups}/{collection}.*.sqlite")
        service = machine.succeed("systemctl show --property=MainPID --value eselsohr.service").strip()
        assert machine.succeed(f"nsenter --target {service} --mount ls /var/lib") == "eselsohr\n"

    with subtest("Only members of the group reach the socket, and they can’t replace it or read the collections"):
        assert "Migratory birds" in request(owner)
        message = machine.fail(f"{curl(owner, user='alice', group='users')} 2>&1")
        assert "Failed to connect" in message, message
        machine.succeed(f"runuser -u proxy -- ls {socket}")
        machine.fail(f"runuser -u proxy -- rm {socket}")
        machine.fail("runuser -u proxy -- ls /var/lib/eselsohr")

    with subtest("Root removes the file of a deleted collection once the service and the backups are gone"):
        [deleted] = [name for name in machine.succeed(f"cd {collections} && ls *.sqlite").split() if collection not in name]
        deleted = deleted.removesuffix(".sqlite")
        request(f"{doomed}/delete-collection --data confirm=yes")
        message = machine.fail("eselsohr-cleanup 2>&1")
        assert "Eselsohr or one of its commands is using the collections." in message, message
        machine.succeed("systemctl stop eselsohr.service")
        assert f"Kept the file of the deleted collection {deleted}" in machine.succeed("eselsohr-cleanup")
        machine.succeed(f"rm {backups}/{deleted}.*")
        assert f"Removed the file of the deleted collection {deleted}" in machine.succeed("eselsohr-cleanup")
        assert machine.succeed(f"ls {collections}/*.sqlite").strip() == file
        machine.succeed("sleep 1", "systemctl start eselsohr-backup.service eselsohr.service")

    with subtest("Root can’t leave files in the directory of the service"):
        machine.succeed("install --directory --owner=eselsohr /srv/moved /srv/moved/collections")
        variables = f"ESELSOHR_DATA_DIR=/srv/moved ESELSOHR_PUBLIC_ORIGIN={origin}"
        output = machine.fail(f"{variables} ${lib.getExe nodes.machine.services.eselsohr.package} create-collection 2>&1")
        assert "belongs to another user" in output, output
        assert machine.succeed("ls --almost-all /srv/moved/collections") == ""

    with subtest("A crash stores no memory of the service, which then starts again"):
        machine.succeed("systemctl kill --signal=SEGV eselsohr.service")
        machine.wait_until_succeeds("journalctl --boot | grep -e RLIMIT_CORE -e 'without generating a coredump'")
        machine.fail("ls /var/lib/systemd/coredump/*")
        assert "Migratory birds" in machine.wait_until_succeeds(curl(owner))

    with subtest("The owner URL survives a restart of the server"):
        machine.shutdown()
        machine.start()
        # A switch only starts the service if this target is active.
        machine.wait_for_unit("multi-user.target")
        assert "Migratory birds" in request(owner)

    with subtest("Root replaces the owner link while the service runs, and the new one doesn’t reach the journal"):
        renewed = owner_url(f"eselsohr-reset-owner {collection}")
        assert "Migratory birds" in request(renewed)
        assert "404" in machine.fail(f"{curl(owner)} 2>&1")
        machine.succeed("journalctl --sync")
        journal = machine.succeed("journalctl --boot --output=json")
        assert "Reset the owner of an Eselsohr collection" in journal
        assert renewed.split(".")[-1] not in journal

    with subtest("The service ends successfully"):
        machine.succeed("systemctl stop eselsohr.service")
        result = machine.succeed("systemctl show --property=ExecMainCode,ExecMainStatus eselsohr.service")
        # The code 1 means that the process ended by itself.
        assert sorted(result.split()) == ["ExecMainCode=1", "ExecMainStatus=0"], result

    with subtest("Collections can be created and restored before the first start"):
        machine.succeed("rm -r /var/lib/eselsohr")
        machine.succeed("eselsohr-restore </root/backup.sqlite")
        machine.succeed("rm -r /var/lib/eselsohr")
        first = owner_url("eselsohr-create-collection")
        machine.succeed("eselsohr-restore </root/backup.sqlite")
        machine.succeed("systemctl start eselsohr.service")
        request(first)
        assert "Migratory birds" in request(owner)

    with subtest("Another listener is in use after a switch, and the executable can also open one itself"):
        machine.succeed("/run/booted-system/specialisation/port/bin/switch-to-configuration test")
        assert "Migratory birds" in machine.succeed(f"curl --silent --show-error --fail 'http://[::1]:7000'{owner}")
        machine.fail(f"nc -z -U {socket}")
        variables = f"--setenv=ESELSOHR_DATA_DIR=/srv/own --setenv=ESELSOHR_LISTEN='[::1]:7001' --setenv=ESELSOHR_PUBLIC_ORIGIN={origin}"
        machine.succeed(
            "install --directory /srv/own/collections",
            f"systemd-run {variables} ${lib.getExe nodes.machine.services.eselsohr.package} serve",
        )
        machine.wait_for_open_port(7001, "::1")

    with subtest("A malformed option stops the service, and the journal names it"):
        # This command only fails if it notices the failure of the service in time.
        machine.execute("/run/booted-system/specialisation/malformed/bin/switch-to-configuration test")
        machine.wait_until_succeeds("journalctl --unit=eselsohr.service | grep ESELSOHR_PUBLIC_ORIGIN")
        machine.wait_until_fails("systemctl is-active eselsohr.service")

    with subtest("The service and the commands can only write to the data directory and connect to no other service, only the daily backup can write to the backups, and only the cleanup can read them too"):
        machine.succeed("/run/booted-system/specialisation/probe/bin/switch-to-configuration test")
        machine.wait_until_fails("systemctl is-active eselsohr.service")
        # Other distributions have such a directory, and ProtectSystem doesn’t cover it.
        machine.succeed("install --directory --mode=1777 /run/lock")
        files = machine.succeed(f"ls {collections}/*").split()
        expected = sorted(["eselsohr", "/var/lib/eselsohr", collections, *files])


        def journal_of(unit: str) -> str:
            invocation = machine.succeed(f"systemctl show --property=InvocationID --value {unit}").strip()
            machine.succeed("journalctl --sync")
            return machine.succeed(f"journalctl --output=cat _SYSTEMD_INVOCATION_ID={invocation}")


        sockets = machine.succeed("runuser -u alice -- ${lib.getExe pkgs.python3} ${connect}").split()
        assert len(sockets) == 2, sockets
        for output in [
            journal_of("eselsohr.service"),
            machine.succeed("eselsohr-create-collection"),
            machine.succeed(f"eselsohr-backup {collection}"),
            machine.succeed(f"eselsohr-export {collection}"),
            machine.succeed(f"eselsohr-reset-owner {collection}"),
            machine.succeed("eselsohr-restore"),
        ]:
            assert sorted(output.split()) == expected, output
        output = machine.succeed("eselsohr-cleanup")
        assert sorted(output.split()) == sorted([*expected, "readable"]), output
        machine.succeed("systemctl start eselsohr-backup.service")
        output = journal_of("eselsohr-backup.service")
        assert sorted(output.split()) == sorted([*expected, "readable", backups, *machine.succeed(f"ls {backups}/*").split()]), output

    with subtest("The service has no system calls that get around its restrictions"):
        allowed = machine.succeed("systemctl show --property=SystemCallFilter --value eselsohr.service").split()
        assert "read" in allowed and not any(call == "socketpair" or call.startswith("io_") for call in allowed), allowed

    with subtest("The service can’t make systemd change a directory of root"):
        machine.succeed(
            "mkdir --mode=755 /srv/private",
            f"mv {collections} /var/lib/eselsohr/moved",
            f"ln --symbolic /srv/private {collections}",
            "eselsohr-create-collection",
            "systemctl start eselsohr.service",
        )
        assert machine.succeed("stat --format='%U %a' /srv/private") == "root 755\n"
  '';
}
