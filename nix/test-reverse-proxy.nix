# Opens Eselsohr from another machine through the reverse proxy of the NixOS module, which also serves a second website.
{ pkgs, module }:
let
  inherit (pkgs) lib;

  origin = "https://bookmarks.example.org";

  # What a server needs for the proxy apart from the option.
  proxied = publicOrigin: {
    imports = [ module ];

    services.eselsohr = {
      enable = true;
      reverseProxy = "nginx";
      inherit publicOrigin;
    };
    security.acme = {
      acceptTerms = true;
      defaults.email = "admin@example.org";
    };
    networking.firewall.allowedTCPPorts = [
      80
      443
    ];
  };

  # The messages with which NixOS refuses to build a server with this origin.
  refusals =
    publicOrigin:
    map (assertion: assertion.message) (
      lib.filter (assertion: !assertion.assertion)
        (pkgs.nixos {
          imports = [ (proxied publicOrigin) ];
          boot.loader.grub.enable = false;
          fileSystems."/" = {
            device = "/dev/vda";
            fsType = "ext4";
          };
          system.stateVersion = lib.trivial.release;
        }).config.assertions
    );

  # Sends its standard input to a port of the server, with TLS if a name follows, and prints the response, for which it only waits some seconds.
  raw = pkgs.writers.writePython3Bin "raw" { } ''
    import socket
    import ssl
    import sys

    port, *names = sys.argv[1:]
    connection = socket.create_connection(("server", int(port)), timeout=30)
    if names:
        context = ssl._create_unverified_context()
        connection = context.wrap_socket(connection, server_hostname=names[0])
    connection.sendall(sys.stdin.buffer.read())
    connection.settimeout(10)
    try:
        sys.stdout.buffer.write(connection.recv(65536))
    except TimeoutError:
        print("no response")
  '';
in
assert refusals origin == [ ];
assert lib.all
  (publicOrigin: lib.any (lib.hasInfix "services.eselsohr.reverseProxy") (refusals publicOrigin))
  [
    "http://localhost"
    "https://bookmarks.example.org:8443"
    "https://[::1]"
  ];
pkgs.testers.runNixOSTest {
  name = "eselsohr-reverse-proxy";

  # Without KVM, the machines are emulated, which takes much longer.
  requiredFeatures.kvm = false;

  nodes = {
    server = {
      imports = [ (proxied origin) ];

      # Without a certificate authority, nginx keeps the certificates that NixOS signs itself at first.
      services.nginx = {
        recommendedBrotliSettings = true;
        recommendedGzipSettings = true;
        recommendedProxySettings = true;
        virtualHosts."another.example.org" = {
          addSSL = true;
          enableACME = true;
          locations = {
            "/".extraConfig = ''
              default_type text/html;
              return 200 "${lib.concatStrings (lib.genList (_: "Another website. ") 100)}";
            '';
            "/unavailable".proxyPass = "http://localhost:1";
          };
        };
      };

      networking.interfaces.eth1.ipv6.addresses = [
        {
          address = "2001:db8::1";
          prefixLength = 32;
        }
      ];
    };

    client =
      { nodes, ... }:
      {
        environment.systemPackages = [ raw ];
        networking = {
          hosts.${nodes.server.networking.primaryIPAddress} = [
            "bookmarks.example.org"
            "another.example.org"
          ];
          # The first two belong to one client.
          interfaces.eth1.ipv6.addresses =
            map
              (address: {
                inherit address;
                prefixLength = 32;
              })
              [
                "2001:db8:0:1::1"
                "2001:db8:0:1::2"
                "2001:db8:0:2::1"
              ];
        };
      };
  };

  testScript = ''
    import datetime
    import shlex

    origin = "${origin}"
    another = "https://another.example.org"


    def curl(arguments: str) -> str:
        return f"curl --silent --show-error --cacert /root/authority.pem --max-time 60 {arguments}"


    def status(arguments: str) -> str:
        """The statuses of all requests, where 000 stands for one without a response."""
        return client.succeed(curl(f"--output /dev/null --write-out '%{{http_code}} ' {arguments} 2>/dev/null || true")).strip()


    def headers(arguments: str) -> str:
        return client.succeed(curl(f"--output /dev/null --dump-header - {arguments}")).lower()


    def send(request: str, port: int, name: str = "") -> str:
        return client.succeed(f"printf %b {shlex.quote(request)} | raw {port} {name}")


    start_all()
    server.wait_for_unit("nginx.service")
    server.wait_for_unit("eselsohr.service")
    server.wait_for_open_port(443)
    client.wait_for_unit("multi-user.target")

    authority = server.succeed("cat /var/lib/acme/.minica/cert.pem")
    client.succeed(f"echo {shlex.quote(authority)} >/root/authority.pem")
    [owner] = [line for line in server.succeed("eselsohr-create-collection").splitlines() if line.startswith(origin)]
    path = owner.removeprefix(origin)
    secret = owner.split(".")[-1]

    with subtest("Another machine opens an owner URL over HTTPS and adds an article"):
        added = client.succeed(curl(f"--fail --location --include {owner}/add --data url=https://example.org/ --data-urlencode title='Migratory birds'"))
        assert "Migratory birds" in added, added
        assert added.lower().count("strict-transport-security: max-age=31536000") == 2, added
        assert "Migratory birds" in client.succeed(curl(f"--fail '{owner}?search=migratory'"))

    with subtest("nginx redirects HTTP to HTTPS, except for the challenges of the certificate authority"):
        redirect = headers(f"'{owner.replace('https', 'http')}?tag=ornithology'")
        assert f"location: {owner}?tag=ornithology\r\n".lower() in redirect, redirect
        server.succeed("install -D --mode=644 <(echo response) /var/lib/acme/acme-challenge/.well-known/acme-challenge/token")
        assert client.succeed(curl("http://bookmarks.example.org/.well-known/acme-challenge/token")) == "response\n"

    with subtest("The other website is compressed, and gets none of the settings of Eselsohr"):
        assert "strict-transport-security" not in headers(f"{another}/")
        for encoding in ["br", "gzip"]:
            assert f"content-encoding: {encoding}" in headers(f"--header 'Accept-Encoding: {encoding}' {another}/")
            assert "content-encoding" not in headers(f"--header 'Accept-Encoding: {encoding}' {owner}")

    with subtest("Failed requests get a response"):
        query = f"{path}?tag=ornithology"
        host = "Host: bookmarks.example.org\\r\\n"
        client.succeed("head --bytes=160K /dev/zero >/tmp/full", "head --bytes=163841 /dev/zero >/tmp/larger")
        for expected, arguments in [
            # Eselsohr reads this form and misses its fields.
            ("422", f"--data-binary @/tmp/full '{owner}/add?tag=ornithology'"),
            ("414", f"--http1.1 '{origin}{query}{'x' * 9000}'"),
            # nginx closes a connection with HTTP/2 instead of answering this request.
            ("000", f"'{origin}{query}{'x' * 20000}'"),
            ("501", f"--header 'Transfer-Encoding: unknown' --http1.1 '{origin}{query}'"),
            ("405", f"--request TRACE '{origin}{query}'"),
        ]:
            t.assertEqual((arguments, status(arguments)), (arguments, expected))
        for expected, request in [
            ("400", f"GET {query} HTTP/1.1\\r\\n{host}{host}\\r\\n"),
            ("400", f"POST {query} HTTP/1.1\\r\\n{host}Content-Length: many\\r\\n\\r\\n"),
            ("505", f"GET {query} HTTP/9.1\\r\\n{host}\\r\\n"),
        ]:
            t.assertIn(f" {expected} ", send(request, 443, "bookmarks.example.org"))
        # nginx expects TLS on this port.
        t.assertIn(" 400 ", send(f"GET {query} HTTP/1.1\\r\\n{host}\\r\\n", 443))
        # The rest of this form never arrives.
        send(f"POST {query} HTTP/1.1\\r\\n{host}Content-Length: 100\\r\\n\\r\\nurl=", 443, "bookmarks.example.org")

    with subtest("A client with several addresses has a limited number of requests at once"):
        def from_address(address: str, arguments: str) -> str:
            return f"--interface 2001:db8:0:{address} --resolve 'bookmarks.example.org:443:[2001:db8::1]' {arguments}"


        server.succeed("systemctl kill --signal=STOP eselsohr.service")
        # Without a link, so that they don’t wait for each other in Eselsohr.
        many = "--parallel --parallel-max 60 --output /dev/null --write-out '%{http_code}\\n'"
        many = from_address("1::1", f"{many} '{origin}?number=[1-60]'")
        client.succeed(f"stdbuf --output=L {curl(many)} >/tmp/statuses 2>&1 &")
        # Once nginx rejects one of them, the others keep all places until Eselsohr continues.
        client.wait_until_succeeds("grep 429 /tmp/statuses", timeout=datetime.timedelta(seconds=30))
        t.assertEqual(status(from_address("1::2", f"--max-time 5 '{owner}?tag=ornithology'")), "429")
        t.assertEqual(status(from_address("2::1", f"--max-time 5 '{owner}?tag=ornithology'")), "000")
        server.succeed("systemctl kill --signal=CONT eselsohr.service")
        client.wait_until_fails("pgrep --exact curl", timeout=datetime.timedelta(seconds=60))
        t.assertEqual(sorted(client.succeed("cat /tmp/statuses").split()), ["404"] * 50 + ["429"] * 10)

    with subtest("nginx rejects a large form and many requests in a row itself"):
        server.succeed("systemctl stop eselsohr.service")
        t.assertEqual(status(f"--data-binary @/tmp/larger '{owner}/add?tag=ornithology'"), "413")
        statuses = status(from_address("2::1", f"--parallel --parallel-max 10 '{owner}?tag=ornithology&number=[1-300]'"))
        t.assertEqual(set(statuses.split()), {"429", "502"})

    with subtest("Only the other website is in a log"):
        t.assertEqual([status(f"{another}/{name}") for name in ["other-path", "unavailable"]], ["200", "502"])
        server.succeed(
            "journalctl --sync",
            "journalctl --boot --output=export >/root/logs",
            "cat /var/log/nginx/* >>/root/logs",
            "grep --text /other-path /root/logs",
            "grep --text 'connect() failed.*/unavailable' /root/logs",
        )
        server.fail(f"grep --text --ignore-case -e {secret} -e /b/ -e ornithology -e migratory /root/logs")
  '';
}
