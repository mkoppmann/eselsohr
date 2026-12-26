# Opens Eselsohr from another machine through nginx or Caddy, configured by the NixOS module, which also serves other websites.
{
  pkgs,
  module,
  proxy,
}:
let
  inherit (pkgs) lib;

  origin = "https://bookmarks.example.org";

  # Caddy writes more to such a log than with the default level of NixOS.
  generalLog = ''
    level INFO
    exclude http.log.error.eselsohr http.log.access.eselsohr
    format filter {
      request>uri regexp /(b|%62)/.* /b/
    }
  '';

  # What a server needs for the proxy apart from the option.
  proxied = {
    imports = [ module ];

    services.eselsohr = {
      enable = true;
      reverseProxy = proxy;
      publicOrigin = lib.mkDefault origin;
    };
    security.acme = lib.mkIf (proxy == "nginx") {
      acceptTerms = true;
      defaults.email = "admin@example.org";
    };
    networking.firewall.allowedTCPPorts = lib.mkIf (proxy == "nginx") [
      80
      443
    ];
    services.caddy.openFirewall = true;
  };

  configure =
    settings:
    (pkgs.nixos {
      imports = [
        proxied
        settings
      ];
      boot.loader.grub.enable = false;
      fileSystems."/" = {
        device = "/dev/vda";
        fsType = "ext4";
      };
      system.stateVersion = lib.trivial.release;
    }).config;

  # The messages with which NixOS refuses to build a server with these settings.
  refusals =
    settings:
    map (assertion: assertion.message) (
      lib.filter (assertion: !assertion.assertion) (configure settings).assertions
    );

  # The configuration of Caddy without another website.
  alone =
    (configure {
      services.caddy = {
        globalConfig = "local_certs";
        logFormat = generalLog;
      };
    }).services.caddy.configFile;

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
assert refusals { } == [ ];
assert lib.all
  (settings: lib.any (lib.hasInfix "services.eselsohr.reverseProxy") (refusals settings))
  (
    map (publicOrigin: { services.eselsohr = { inherit publicOrigin; }; }) [
      "http://localhost"
      "https://bookmarks.example.org:8443"
      "https://[::1]"
    ]
    ++ lib.optional (proxy == "caddy") { services.caddy.logFormat = "level INFO"; }
  );
pkgs.testers.runNixOSTest {
  name = "eselsohr-${proxy}";

  # Without KVM, the machines are emulated, which takes much longer.
  requiredFeatures.kvm = false;

  nodes = {
    server = {
      imports = [ proxied ];

      # Without a certificate authority, nginx keeps the certificates that NixOS signs itself at first.
      services.nginx = lib.mkIf (proxy == "nginx") {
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

      services.caddy = {
        # Caddy signs its certificates itself.
        globalConfig = ''
          local_certs
          log second {
            output file /var/log/caddy/second.log
            ${generalLog}
          }
        '';
        logFormat = generalLog;
        virtualHosts = {
          "another.example.org".extraConfig = ''
            encode zstd gzip
            header Content-Type text/html
            respond / "${lib.concatStrings (lib.genList (_: "Another website. ") 100)}"
            reverse_proxy /unavailable localhost:1
          '';
          # This website also matches the host of Eselsohr.
          "http://*.example.org" = {
            serverAliases = [ "https://*.example.org" ];
            extraConfig = "respond Any";
          };
        };
      };

      # An interrupted response doesn’t fit into the buffer of the connection.
      boot.kernel.sysctl."net.ipv4.tcp_wmem" = "4096 16384 16384";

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
            "any.example.org"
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

    proxy = "${proxy}"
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
    server.wait_for_unit(f"{proxy}.service")
    server.wait_for_unit("eselsohr.service")
    server.wait_for_open_port(443)
    client.wait_for_unit("multi-user.target")

    certificate = {
        "nginx": "/var/lib/acme/.minica/cert.pem",
        "caddy": "/var/lib/caddy/.local/share/caddy/pki/authorities/local/root.crt",
    }[proxy]
    authority = server.succeed(f"cat {certificate}")
    client.succeed(f"echo {shlex.quote(authority)} >/root/authority.pem")
    # Caddy opens its port before it has a certificate.
    client.wait_until_succeeds(curl(origin), timeout=datetime.timedelta(seconds=60))
    [owner] = [line for line in server.succeed("eselsohr-create-collection").splitlines() if line.startswith(origin)]
    path = owner.removeprefix(origin)
    secret = owner.split(".")[-1]

    with subtest("Another machine opens an owner URL over HTTPS and adds an article"):
        added = client.succeed(curl(f"--fail --location --include {owner}/add --data url=https://example.org/ --data-urlencode title='Migratory birds'"))
        assert "Migratory birds" in added, added
        assert added.lower().count("strict-transport-security: max-age=31536000") == 2, added
        assert "Migratory birds" in client.succeed(curl(f"--fail '{owner}?search=migratory'"))

    with subtest("The proxy redirects HTTP to HTTPS, and nginx answers the challenges of the certificate authority"):
        redirect = headers(f"'{owner.replace('https', 'http')}?tag=ornithology'")
        assert f"location: {owner}?tag=ornithology\r\n".lower() in redirect, redirect
        if proxy == "nginx":
            server.succeed("install -D --mode=644 <(echo response) /var/lib/acme/acme-challenge/.well-known/acme-challenge/token")
            assert client.succeed(curl("http://bookmarks.example.org/.well-known/acme-challenge/token")) == "response\n"

    with subtest("The other website is compressed, and gets none of the settings of Eselsohr"):
        assert "strict-transport-security" not in headers(f"{another}/")
        for encoding in {"nginx": ["br", "gzip"], "caddy": ["zstd", "gzip"]}[proxy]:
            assert f"content-encoding: {encoding}" in headers(f"--header 'Accept-Encoding: {encoding}' {another}/")
            assert "content-encoding" not in headers(f"--header 'Accept-Encoding: {encoding}' {owner}")

    with subtest("Failed requests get a response"):
        query = f"{path}?tag=ornithology"
        host = "Host: bookmarks.example.org\\r\\n"
        client.succeed("head --bytes=160K /dev/zero >/tmp/full", "head --bytes=163841 /dev/zero >/tmp/larger")
        for expected, arguments in [
            # Eselsohr reads this form and misses its fields.
            ("422", f"--data-binary @/tmp/full '{owner}/add?tag=ornithology'"),
            # Caddy passes this request on, and Eselsohr answers it.
            ({"nginx": "414", "caddy": "200"}[proxy], f"--http1.1 '{origin}{query}{'x' * 9000}'"),
            # The connection with HTTP/2 ends without an answer.
            ("000", f"'{origin}{query}{'x' * 20000}'"),
            ("501", f"--header 'Transfer-Encoding: unknown' --http1.1 '{origin}{query}'"),
            ({"nginx": "405", "caddy": "404"}[proxy], f"--request TRACE '{origin}{query}'"),
        ]:
            t.assertEqual((arguments, status(arguments)), (arguments, expected))
        for expected, request in [
            ("400", f"GET {query} HTTP/1.1\\r\\n{host}{host}\\r\\n"),
            ("400", f"POST {query} HTTP/1.1\\r\\n{host}Content-Length: many\\r\\n\\r\\n"),
            ("505", f"GET {query} HTTP/9.1\\r\\n{host}\\r\\n"),
        ]:
            t.assertIn(f" {expected} ", send(request, 443, "bookmarks.example.org"))
        # The proxy expects TLS on this port.
        t.assertIn(" 400 ", send(f"GET {query} HTTP/1.1\\r\\n{host}\\r\\n", 443))

    with subtest("A form takes no connection to Eselsohr before it has arrived"):
        # The kernel lists the socket itself and its connections.
        one_connection = "[ $(grep --count /run/eselsohr/socket /proc/net/unix) = 2 ]"
        server.succeed("systemctl kill --signal=STOP eselsohr.service")
        client.succeed(f"{curl(f"'{owner}?tag=ornithology'")} >/dev/null 2>&1 &")
        server.wait_until_succeeds(one_connection, timeout=datetime.timedelta(seconds=30))
        # The rest of this form never arrives.
        send(f"POST {query} HTTP/1.1\\r\\n{host}Content-Length: 100\\r\\n\\r\\nurl=", 443, "bookmarks.example.org")
        server.succeed(one_connection, "systemctl kill --signal=CONT eselsohr.service")

    with subtest("A client can leave before it has received the whole page"):
        article = f"--data url=https://example.org/$number --data title={'%22' * 490}"
        client.succeed(f"for number in $(seq 30); do {curl(f'--fail {article} {owner}/add')}; done")
        # Eselsohr also understands the second notation.
        for page in [path, path.replace("/b/", "/%62/")]:
            t.assertIn(" 200 ", send(f"GET {page} HTTP/1.1\\r\\n{host}\\r\\n", 443, "bookmarks.example.org"))
        if proxy == "caddy":
            interrupted = "journalctl --unit=caddy.service | grep --count 'aborting with incomplete response' | grep 2"
            server.wait_until_succeeds(interrupted, timeout=datetime.timedelta(seconds=30))

    if proxy == "nginx":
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

    if proxy == "caddy":
        with subtest("Only root and Caddy itself can read and change the configuration of Caddy"):
            configuration = "curl --silent --fail --output /dev/null --unix-socket /run/caddy/admin.sock http://localhost/config/"
            server.succeed("systemctl reload caddy.service", configuration)
            server.fail(f"setpriv --reuid=nobody --regid=nogroup --clear-groups {configuration}")
            server.fail("curl --silent http://localhost:2019/config/")

    with subtest("The proxy itself rejects a large form, and nginx also many requests in a row"):
        server.succeed("systemctl stop eselsohr.service")
        t.assertEqual(status(f"--data-binary @/tmp/larger '{owner}/add?tag=ornithology'"), "413")
        if proxy == "nginx":
            statuses = status(from_address("2::1", f"--parallel --parallel-max 10 '{owner}?tag=ornithology&number=[1-300]'"))
            t.assertEqual(set(statuses.split()), {"429", "502"})
        else:
            t.assertEqual(status(f"--output /dev/null '{owner}?tag=ornithology' {origin}/ornithology"), "502 502")
            # Caddy accepts this notation of the host.
            t.assertIn(" 502 ", send("GET /ornithology HTTP/1.1\\r\\nHost: [bookmarks.example.org]\\r\\n\\r\\n", 443, "bookmarks.example.org"))
            # Without the log of another website, Caddy handles its messages differently.
            server.succeed("${lib.getExe pkgs.caddy} reload --adapter caddyfile --address unix//run/caddy/admin.sock --config ${alone}")
            t.assertEqual(status(f"--output /dev/null '{owner}?tag=ornithology' {origin}/ornithology"), "502 502")
            server.succeed("systemctl reload caddy.service")

    with subtest("Only the other websites are in a log"):
        t.assertEqual([status(f"{another}/{name}") for name in ["other-path", "unavailable"]], ["200", "502"])
        client.succeed(curl("http://any.example.org/any-path"))
        server.succeed(
            "journalctl --sync",
            "journalctl --boot --output=export >/root/logs",
            f"cat /var/log/{proxy}/* >>/root/logs",
            "grep --text /other-path /root/logs",
            "grep --text /any-path /root/logs",
            "grep --text 'connect.*/unavailable' /root/logs",
        )
        # Caddy shortens the path of an interrupted response to its beginning.
        server.fail(f"grep --text --ignore-case -e {secret} -e '/b/[^\"]' -e ornithology -e migratory /root/logs")
  '';
}
