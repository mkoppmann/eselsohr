# Opens Eselsohr from another machine through nginx or Caddy, which also serve other websites.
# The NixOS module configures them, or the commands of docs/operating.md install the file for other servers.
{
  pkgs,
  module,
  proxy,
  fromFile ? false,
}:
let
  inherit (pkgs) lib;

  # The files for other servers contain another example.
  origin = "https://links.example.org";

  # Another website of the proxy.
  another =
    let
      page = lib.concatStrings (lib.genList (_: "Another website. ") 100);
    in
    {
      nginx = ''
        location / {
          default_type text/html;
          return 200 "${page}";
        }
        location /unavailable {
          proxy_pass http://localhost:1;
        }
      '';
      caddy = ''
        encode zstd gzip
        header Content-Type text/html
        respond / "${page}"
        reverse_proxy /unavailable localhost:1
      '';
    }
    .${proxy};

  # Caddy writes more to such a log than with the default level of NixOS.
  generalLog = ''
    level INFO
    exclude http.log.error.eselsohr http.log.access.eselsohr
    format filter {
      request>uri regexp /(b|%62)/.* /b/
    }
  '';

  # Caddy signs its certificates itself.
  caddyOptions = ''
    local_certs
    log second {
      output file /var/log/caddy/second.log
      ${generalLog}
    }
  '';

  # What a server needs for the proxy apart from the option.
  withModule = {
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
        withModule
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

  # The settings of the module for an address that isn’t the example in the files.
  withPort =
    let
      websites = (configure { services.eselsohr.listen = "[::1]:7000"; }).services.${proxy}.virtualHosts;
      read =
        website:
        website.extraConfig
        + lib.concatMapStrings (location: location.extraConfig) (lib.attrValues website.locations or { });
    in
    lib.concatMapStrings read (lib.attrValues websites);

  # The configuration of Caddy without another website.
  alone =
    if fromFile then
      pkgs.writeText "Caddyfile" (
        lib.replaceStrings [ "bookmarks.example.org" ] [ "links.example.org" ] (caddyfileWith "local_certs")
      )
    else
      (configure {
        services.caddy = {
          globalConfig = "local_certs";
          logFormat = generalLog;
        };
      }).services.caddy.configFile;

  # Debian and Ubuntu, and the package of Caddy, have these users.
  user =
    {
      nginx = "www-data";
      caddy = "caddy";
    }
    .${proxy};

  # The file for Caddy with further options, which can only be in one block.
  caddyfileWith =
    options:
    lib.replaceStrings [ "\n{\n" ] [ "\n{\n${options}\n" ] (
      builtins.readFile ../contrib/caddy/Caddyfile
    );

  # The files of the repository with other websites of Caddy.
  repository = pkgs.runCommand "repository" { } ''
    mkdir $out
    cp -r --no-preserve=mode ${../contrib} $out/contrib
    cp ${pkgs.writeText "Caddyfile" ''
      ${caddyfileWith caddyOptions}
      another.example.org {
        log {
          output file /var/log/caddy/another.log
        }
        ${another}
      }
      http://*.example.org, https://*.example.org {
        log {
          output file /var/log/caddy/any.log
        }
        respond Any
      }
    ''} $out/contrib/caddy/Caddyfile
  '';

  # The block of docs/operating.md that begins with this command.
  install =
    let
      start = "usermod --append --groups eselsohr ${user}";
      afterStart = lib.elemAt (lib.splitString "\n```shell\n${start}" (builtins.readFile ../docs/operating.md)) 1;
    in
    pkgs.writeText "install" (
      start
      + lib.replaceStrings [ "HOST" ] [ "links.example.org" ] (
        lib.head (lib.splitString "```" afterStart)
      )
    );

  # An authority and its certificate for both websites.
  certificates = pkgs.runCommand "certificates" { nativeBuildInputs = [ pkgs.minica ]; } ''
    mkdir $out
    cd $out
    minica --domains links.example.org,another.example.org
  '';

  # A server whose proxy runs like the one of these packages, with a main process of nginx that belongs to root.
  withFile = {
    imports = [ module ];

    services.eselsohr = {
      enable = true;
      publicOrigin = origin;
    };
    networking.firewall.allowedTCPPorts = [
      80
      443
    ];

    users = {
      groups.${user} = { };
      users.${user} = {
        isSystemUser = true;
        group = user;
        home = "/var/lib/${user}";
        createHome = true;
      };
    };

    systemd = {
      packages = lib.optional (proxy == "caddy") pkgs.caddy;
      services.${proxy} = {
        wantedBy = [ "multi-user.target" ];
        serviceConfig = {
          LogsDirectory = proxy;
        }
        // lib.optionalAttrs (proxy == "nginx") {
          Type = "forking";
          ExecStart = "${lib.getExe pkgs.nginx} -c /etc/nginx/nginx.conf";
          ExecReload = "${lib.getExe pkgs.nginx} -c /etc/nginx/nginx.conf -s reload";
        };
      };
    };

    environment.etc = {
      # The package of Caddy contains such a file, which the commands replace.
      "caddy/Caddyfile" = {
        text = "";
        mode = "0644";
      };
      "letsencrypt/live/links.example.org/fullchain.pem".source =
        "${certificates}/links.example.org/cert.pem";
      "letsencrypt/live/links.example.org/privkey.pem".source =
        "${certificates}/links.example.org/key.pem";
      "nginx/nginx.conf".text = ''
        user ${user};
        events { }
        http {
          gzip on;
          include /etc/nginx/conf.d/*.conf;
        }
      '';
      "nginx/conf.d/another.conf".text = ''
        server {
          listen 80;
          listen [::]:80;
          listen 443 ssl;
          listen [::]:443 ssl;
          server_name another.example.org;
          ssl_certificate /etc/letsencrypt/live/links.example.org/fullchain.pem;
          ssl_certificate_key /etc/letsencrypt/live/links.example.org/privkey.pem;
          ${another}
        }
      '';
    };
  };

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
assert fromFile || refusals { } == [ ];
assert
  fromFile
  || lib.all (settings: lib.any (lib.hasInfix "services.eselsohr.reverseProxy") (refusals settings)) (
    map (publicOrigin: { services.eselsohr = { inherit publicOrigin; }; }) [
      "http://localhost"
      "https://links.example.org:8443"
      "https://[::1]"
    ]
  );
# The message contains the lines that the operator has to add.
assert
  fromFile
  || proxy == "nginx"
  || lib.any (lib.hasInfix "request>uri regexp") (refusals {
    services.caddy.logFormat = "level INFO";
  });
assert fromFile || lib.hasInfix "[::1]:7000" withPort && !lib.hasInfix "/run/" withPort;
pkgs.testers.runNixOSTest {
  name = "eselsohr-${proxy}${lib.optionalString fromFile "-file"}";

  # Without KVM, the machines are emulated, which takes much longer.
  requiredFeatures.kvm = false;

  nodes = {
    server = {
      imports = [ (if fromFile then withFile else withModule) ];

      # Without a certificate authority, nginx keeps the certificates that NixOS signs itself at first.
      services.nginx = {
        recommendedBrotliSettings = true;
        recommendedGzipSettings = true;
        recommendedProxySettings = true;
        virtualHosts."another.example.org" = {
          addSSL = true;
          enableACME = true;
          extraConfig = another;
        };
      };

      services.caddy = {
        globalConfig = caddyOptions;
        logFormat = generalLog;
        virtualHosts = {
          "another.example.org".extraConfig = another;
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
            "links.example.org"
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
    from_file = ${if fromFile then "True" else "False"}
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
    if from_file:
        server.wait_for_unit("multi-user.target")
        server.succeed("cd ${repository} && sh -e ${install}")
    server.wait_for_unit(f"{proxy}.service")
    server.wait_for_unit("eselsohr.service")
    server.wait_for_open_port(443)
    client.wait_for_unit("multi-user.target")

    certificate = {
        "nginx": "${certificates}/minica.pem" if from_file else "/var/lib/acme/.minica/cert.pem",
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

    with subtest("The proxy redirects HTTP to HTTPS, and nginx on NixOS answers the challenges of the certificate authority"):
        redirect = headers(f"'{owner.replace('https', 'http')}?tag=ornithology'")
        assert f"location: {owner}?tag=ornithology\r\n".lower() in redirect, redirect
        if proxy == "nginx" and not from_file:
            server.succeed("install -D --mode=644 <(echo response) /var/lib/acme/acme-challenge/.well-known/acme-challenge/token")
            assert client.succeed(curl("http://links.example.org/.well-known/acme-challenge/token")) == "response\n"

    with subtest("The other website is compressed, and gets none of the settings of Eselsohr"):
        assert "strict-transport-security" not in headers(f"{another}/")
        encodings = {"nginx": ["gzip"] if from_file else ["br", "gzip"], "caddy": ["zstd", "gzip"]}
        for encoding in encodings[proxy]:
            assert f"content-encoding: {encoding}" in headers(f"--header 'Accept-Encoding: {encoding}' {another}/")
            assert "content-encoding" not in headers(f"--header 'Accept-Encoding: {encoding}' {owner}")

    with subtest("Failed requests get a response"):
        query = f"{path}?tag=ornithology"
        host = "Host: links.example.org\\r\\n"
        client.succeed("head --bytes=160K /dev/zero >/tmp/full", "head --bytes=163841 /dev/zero >/tmp/larger")
        for expected, arguments in [
            # Eselsohr reads this form and misses its fields.
            ("422", f"--data-binary @/tmp/full '{owner}/add?tag=ornithology'"),
            # Caddy passes this request on, and Eselsohr answers it.
            ({"nginx": "414", "caddy": "200"}[proxy], f"--http1.1 '{origin}{query}{'x' * 9000}'"),
            # The connection with HTTP/2, which the file for nginx leaves out, ends without an answer.
            ("414" if proxy == "nginx" and from_file else "000", f"'{origin}{query}{'x' * 20000}'"),
            ("501", f"--header 'Transfer-Encoding: unknown' --http1.1 '{origin}{query}'"),
            ({"nginx": "405", "caddy": "404"}[proxy], f"--request TRACE '{origin}{query}'"),
        ]:
            t.assertEqual((arguments, status(arguments)), (arguments, expected))
        for expected, request in [
            ("400", f"GET {query} HTTP/1.1\\r\\n{host}{host}\\r\\n"),
            ("400", f"POST {query} HTTP/1.1\\r\\n{host}Content-Length: many\\r\\n\\r\\n"),
            ("505", f"GET {query} HTTP/9.1\\r\\n{host}\\r\\n"),
        ]:
            t.assertIn(f" {expected} ", send(request, 443, "links.example.org"))
        # The proxy expects TLS on this port.
        t.assertIn(" 400 ", send(f"GET {query} HTTP/1.1\\r\\n{host}\\r\\n", 443))

    with subtest("A form takes no connection to Eselsohr before it has arrived"):
        # The kernel lists the socket itself and its connections.
        one_connection = "[ $(grep --count /run/eselsohr/socket /proc/net/unix) = 2 ]"
        server.succeed("systemctl kill --signal=STOP eselsohr.service")
        client.succeed(f"{curl(f"'{owner}?tag=ornithology'")} >/dev/null 2>&1 &")
        server.wait_until_succeeds(one_connection, timeout=datetime.timedelta(seconds=30))
        # The rest of this form never arrives.
        send(f"POST {query} HTTP/1.1\\r\\n{host}Content-Length: 100\\r\\n\\r\\nurl=", 443, "links.example.org")
        server.succeed(one_connection, "systemctl kill --signal=CONT eselsohr.service")

    with subtest("An imported file can be larger than other forms, and passes on while it arrives"):
        client.succeed(
            "echo '<!DOCTYPE NETSCAPE-Bookmark-file-1><A HREF=https://example.org/imported>Imported</A>' >/tmp/bookmarks",
            "head --bytes=15M /dev/zero >>/tmp/bookmarks",
            "head --bytes=17M /dev/zero >/tmp/larger-file",
        )
        server.succeed("touch /root/before")
        assert "1 article was added" in client.succeed(curl(f"--fail --form file=@/tmp/bookmarks {owner}/import"))
        t.assertEqual(status(f"--form file=@/tmp/larger-file {owner}/import"), "413")
        t.assertEqual(status(f"--form file=@/tmp/bookmarks {owner}/imports"), "413")
        # Eselsohr rejects this link long before the file has arrived.
        t.assertEqual(status(f"--limit-rate 50k --max-time 30 --form file=@/tmp/bookmarks {owner}x/import"), "404")

    with subtest("A client can leave before it has received the whole page"):
        article = f"--data url=https://example.org/$number --data title={'%22' * 490}"
        client.succeed(f"for number in $(seq 30); do {curl(f'--fail {article} {owner}/add')}; done")
        # Eselsohr also understands the second notation.
        for page in [path, path.replace("/b/", "/%62/")]:
            t.assertIn(" 200 ", send(f"GET {page} HTTP/1.1\\r\\n{host}\\r\\n", 443, "links.example.org"))
        if proxy == "caddy":
            interrupted = "journalctl --unit=caddy.service | grep --count 'aborting with incomplete response' | grep 2"
            server.wait_until_succeeds(interrupted, timeout=datetime.timedelta(seconds=30))

    if proxy == "nginx":
        with subtest("nginx writes no form, no imported file, and no page for a slow browser to a temporary file"):
            # A temporary file changes the time of its directory, even once it is deleted.
            t.assertEqual(status(f"--data-binary @/tmp/full {owner}/add"), "422")
            t.assertEqual(status(f"--limit-rate 1k --max-time 10 {owner}"), "200")
            directories = server.succeed("find /tmp /var -type d -path '*nginx*' '(' -name '*proxy*' -o -name '*client_body*' ')'").split()
            assert len(directories) >= 2, directories
            t.assertEqual(server.succeed(f"find {' '.join(directories)} -newer /root/before"), "")

        with subtest("A client with several addresses has a limited number of requests at once"):
            def from_address(address: str, arguments: str) -> str:
                return f"--interface 2001:db8:0:{address} --resolve 'links.example.org:443:[2001:db8::1]' {arguments}"


            server.succeed("systemctl kill --signal=STOP eselsohr.service")
            # Without a link, so that they don’t wait for each other in Eselsohr.
            # With HTTP/1.1, curl would otherwise wait for the first response before it opens another connection.
            many = "--parallel --parallel-immediate --parallel-max 60 --output /dev/null --write-out '%{http_code}\\n'"
            many = from_address("1::1", f"{many} '{origin}?number=[1-60]'")
            client.succeed(f"stdbuf --output=L {curl(many)} >/tmp/statuses 2>&1 &")
            # Once nginx rejects one of them, the others keep all places until Eselsohr continues.
            client.wait_until_succeeds("grep 429 /tmp/statuses", timeout=datetime.timedelta(seconds=30))
            t.assertEqual(status(from_address("1::2", f"--max-time 5 '{owner}?tag=ornithology'")), "429")
            t.assertEqual(status(from_address("2::1", f"--max-time 5 '{owner}?tag=ornithology'")), "000")
            server.succeed("systemctl kill --signal=CONT eselsohr.service")
            client.wait_until_fails("pgrep --exact curl", timeout=datetime.timedelta(seconds=60))
            t.assertEqual(sorted(client.succeed("cat /tmp/statuses").split()), ["200"] * 50 + ["429"] * 10)

    if proxy == "nginx" and from_file:
        with subtest("nginx changes only the owner of its log files when it opens them again"):
            server.succeed("rm /var/log/nginx/access.log", "systemctl kill --signal=USR1 --kill-whom=main nginx.service")
            server.wait_until_succeeds("stat --format=%U /var/log/nginx/access.log | grep www-data", timeout=datetime.timedelta(seconds=30))
            t.assertEqual(server.succeed("stat --format=%U /dev/null"), "root\n")

    if proxy == "caddy":
        with subtest("Only root and Caddy itself can read and change the configuration of Caddy"):
            administration = "/var/lib/caddy/admin.sock" if from_file else "/run/caddy/admin.sock"
            configuration = f"curl --silent --fail --output /dev/null --unix-socket {administration} http://localhost/config/"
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
            t.assertIn(" 502 ", send("GET /ornithology HTTP/1.1\\r\\nHost: [links.example.org]\\r\\n\\r\\n", 443, "links.example.org"))
            # Without the log of another website, Caddy handles its messages differently.
            server.succeed(f"${lib.getExe pkgs.caddy} reload --adapter caddyfile --address unix/{administration} --config ${alone}")
            # Caddy now gets a new certificate for this host, which a client rejects while its clock is behind.
            client.wait_until_succeeds(curl(origin), timeout=datetime.timedelta(seconds=60))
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
