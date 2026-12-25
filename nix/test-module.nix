# Runs the NixOS module in a virtual machine that is configured like a server.
{ pkgs, module }:
let
  inherit (pkgs) lib;

  # Takes the place of Eselsohr and prints its user and every file and directory that it may write to.
  # It leaves out the files of its own process and the Nix store, which is read-only and too large for an emulated machine.
  probe = pkgs.writeShellScriptBin "eselsohr-v2" ''
    export PATH=${pkgs.coreutils}/bin:${pkgs.findutils}/bin
    id --user --name
    find / '(' -path /proc -o -path '/nix/*store' ')' -prune -o '(' -type d -o -type f ')' -writable -print 2>/dev/null || true
  '';

  # The script of the README that backs up all collections.
  readme = builtins.readFile ../README.md;
  afterFirstLine = lib.elemAt (lib.splitString "\n```shell\n#!/bin/sh\n" readme) 1;
  backUpAll = pkgs.writeShellScript "back-up-all" (lib.head (lib.splitString "```" afterFirstLine));
in
pkgs.testers.runNixOSTest {
  name = "eselsohr";

  # Without KVM, the machine is emulated, which takes much longer.
  requiredFeatures.kvm = false;

  nodes.machine =
    { lib, ... }:
    {
      imports = [ module ];

      services.eselsohr = {
        enable = true;
        publicOrigin = "https://bookmarks.example.org";
        listen = "[::1]:7000";
        collectionQuota = 1;
      };

      users.users.alice.isNormalUser = true;
      environment.systemPackages = [ pkgs.sqlite ];

      specialisation = {
        malformed.configuration.services.eselsohr.publicOrigin =
          lib.mkForce "https://bookmarks.example.org/";
        probe.configuration.services.eselsohr.package = probe;
      };
    };

  testScript = { nodes, ... }: ''
    origin = "https://bookmarks.example.org"
    collections = "/var/lib/eselsohr/collections"
    backups = "/var/backups/eselsohr"


    def create_collection() -> str:
        output = machine.succeed("eselsohr-create-collection")
        [url] = [line for line in output.splitlines() if line.startswith(origin)]
        return url.removeprefix(origin)


    def request(arguments: str) -> str:
        return machine.succeed(f"curl --silent --show-error --fail 'http://[::1]:7000'{arguments}")


    machine.wait_for_unit("eselsohr.service")
    machine.wait_for_open_port(7000, "::1")

    with subtest("The service opens a new collection and stores articles up to the quota"):
        owner = create_collection()
        assert "Migratory birds" not in request(owner)
        request(f"{owner}/add --data-urlencode url=https://example.org/birds --data-urlencode title='Migratory birds'")
        assert "Migratory birds" in request(owner)
        machine.fail(f"curl --fail 'http://[::1]:7000'{owner}/add --data-urlencode url=https://example.org/fish --data title=Fish")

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

    with subtest("A failed backup gives a message, a failing status, and no output"):
        message = machine.fail("eselsohr-backup 00000000-0000-4000-8000-000000000000 2>&1 >/root/none")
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

    with subtest("Other users can’t read the collections, back one up, or create one"):
        machine.succeed("runuser -u alice -- true")
        machine.fail("runuser -u alice -- ls /var/lib/eselsohr")
        machine.fail(f"runuser -u alice -- ls {collections}")
        machine.fail(f"runuser -u alice -- cat {file}")
        for command in [f"eselsohr-backup {collection}", "eselsohr-create-collection"]:
            message = machine.fail(f"runuser -u alice -- {command} 2>&1")
            assert "Failed to start transient service unit" in message, message
        assert machine.succeed(f"ls {collections}/*.sqlite").strip() == file

    with subtest("The script of the README keeps the previous backup of a damaged collection"):
        create_collection()
        machine.succeed("${backUpAll}")
        assert machine.succeed(f"stat --format=%a {backups} {backups}/*").split() == ["700", "600", "600"]
        previous = machine.succeed(f"sha256sum {backups}/{collection}.sqlite")
        machine.succeed(
            f"find {backups} -type f -not -name {collection}.sqlite -delete",
            f"cp {file} /root/undamaged.sqlite",
            f"truncate --size=-1 {file}",
        )
        message = machine.fail("${backUpAll} 2>&1")
        assert message.count("There is no new backup") == 1 and collection in message, message
        assert machine.succeed(f"sha256sum {backups}/{collection}.sqlite") == previous
        assert len(machine.succeed(f"ls {backups}").split()) == 2
        machine.succeed(f"cat /root/undamaged.sqlite >{file}")

    with subtest("Root can’t leave files in the directory of the service"):
        machine.succeed("install --directory --owner=eselsohr /srv/moved /srv/moved/collections")
        variables = f"ESELSOHR_DATA_DIR=/srv/moved ESELSOHR_PUBLIC_ORIGIN={origin}"
        output = machine.fail(f"{variables} ${lib.getExe nodes.machine.services.eselsohr.package} create-collection 2>&1")
        assert "belongs to another user" in output, output
        assert machine.succeed("ls --almost-all /srv/moved/collections") == ""

    with subtest("A crash stores no memory of the service"):
        machine.succeed("systemctl kill --signal=SEGV eselsohr.service")
        machine.wait_until_succeeds("journalctl --identifier=systemd-coredump | grep -e 'dumped core' -e 'without generating a coredump'")
        machine.fail("ls /var/lib/systemd/coredump/*")

    with subtest("The owner URL survives a restart of the server"):
        machine.shutdown()
        machine.start()
        machine.wait_for_open_port(7000, "::1")
        assert "Migratory birds" in request(owner)

    with subtest("A collection can be created before the first start"):
        machine.succeed("systemctl stop eselsohr.service", "rm -r /var/lib/eselsohr")
        first = create_collection()
        machine.succeed("systemctl start eselsohr.service")
        machine.wait_for_open_port(7000, "::1")
        request(first)

    with subtest("A malformed option stops the service, and the journal names it"):
        # This command only fails if it notices the failure of the service in time.
        machine.execute("/run/booted-system/specialisation/malformed/bin/switch-to-configuration test")
        machine.wait_until_succeeds("journalctl --unit=eselsohr.service | grep ESELSOHR_PUBLIC_ORIGIN")
        machine.wait_for_closed_port(7000, "::1")

    with subtest("The service and the commands can only write to the data directory"):
        machine.succeed("/run/booted-system/specialisation/probe/bin/switch-to-configuration test")
        machine.wait_until_fails("systemctl is-active eselsohr.service")
        files = machine.succeed(f"ls {collections}/*").split()
        expected = sorted(["eselsohr", "/var/lib/eselsohr", collections, *files])
        invocation = machine.succeed("systemctl show --property=InvocationID --value eselsohr.service").strip()
        for output in [
            machine.succeed("eselsohr-create-collection"),
            machine.succeed(f"eselsohr-backup {collection}"),
            machine.succeed(f"journalctl --output=cat _SYSTEMD_INVOCATION_ID={invocation}"),
        ]:
            assert sorted(output.split()) == expected, output

    with subtest("The service has no io_uring, which would get around its restrictions"):
        allowed = machine.succeed("systemctl show --property=SystemCallFilter --value eselsohr.service").split()
        assert "read" in allowed and not any(call.startswith("io_") for call in allowed), allowed

    with subtest("The service can’t make systemd change a directory of root"):
        machine.succeed(
            "mkdir --mode=700 /srv/private",
            f"mv {collections} /var/lib/eselsohr/moved",
            f"ln --symbolic /srv/private {collections}",
            "eselsohr-create-collection",
        )
        assert machine.succeed("stat --format=%U /srv/private").strip() == "root"
  '';
}
