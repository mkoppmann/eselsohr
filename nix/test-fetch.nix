# Runs Eselsohr with the network of the operating system, beside a name server and a website that try to lead it to internal hosts.
#
# The tests in v2/test-fetch replace the resolver, the addresses of the server, or the connection, because they have no network of their own.
# Here, none of them is replaced, and the firewall records each TCP connection that the user of Eselsohr attempts, and everything that it sends through UDP.
{ pkgs, module }:
let
  inherit (pkgs) lib;

  certificates = pkgs.runCommand "certificates" { nativeBuildInputs = [ pkgs.minica ]; } ''
    minica --domains site.test
    mv site.test $out
    mv minica.pem $out/authority.pem
  '';

  # The names that belong to public websites, and the one of the public origin, which leads to a proxy beside them.
  answers = lib.mapAttrs (_: addresses: [ addresses ]) forbiddenNames // {
    "site.test" = [
      [
        "1.2.3.10"
        "2a00:1234:0:2::10"
      ]
    ];
    "ipv6.test" = [ [ "2a00:1234:0:2::10" ] ];
    "untrusted.test" = [ [ "1.2.3.10" ] ];
    "eselsohr.test" = [ [ "1.2.3.200" ] ];
    "silent.test" = [ null ];
    # Whoever asks twice gets another address.
    "rebinding.test" = [
      [ "1.2.3.10" ]
      [ "127.0.0.1" ]
    ];
  };

  forbiddenNames = {
    "loopback.test" = [ "127.0.0.1" ];
    "loopback6.test" = [ "::1" ];
    "mapped.test" = [ "::ffff:127.0.0.1" ];
    "private.test" = [ "10.0.0.10" ];
    "metadata.test" = [ "169.254.169.254" ];
    "metadata-azure.test" = [ "168.63.129.16" ];
    "mixed.test" = [
      "1.2.3.10"
      "10.0.0.10"
    ];
    "mixed6.test" = [
      "1.2.3.10"
      "::1"
    ];
    "server.test" = [ "1.2.3.1" ];
    "second.test" = [ "1.2.3.2" ];
    "server6.test" = [ "2a00:1234:0:1::1" ];
    "neighbor.test" = [ "2a00:1234:0:1::99" ];
    "proxy.test" = [ "1.2.3.200" ];
  };

  # Each of these leads to a page if a program doesn’t check it.
  forbidden = map (host: "http://${host}/") (
    lib.attrNames forbiddenNames
    ++ [
      "localhost"
      "127.0.0.1"
      "127.1"
      "2130706433"
      "0x7f000001"
      "0177.0.0.1"
      "0.0.0.0"
      "[::1]"
      "[::ffff:127.0.0.1]"
      "10.0.0.10"
      "169.254.169.254"
      "168.63.129.16"
      "1.2.3.1"
      "1.2.3.2"
      "16909058"
      "[2a00:1234:0:1::1]"
      "eselsohr.test"
    ]
  );

  names = pkgs.writers.writePython3Bin "names" {
    libraries = [ pkgs.python3Packages.dnslib ];
    flakeIgnore = [ "E501" ];
  } (builtins.readFile ./test-fetch/names.py);

  # A page with this title on every address of the machine.
  website = title: {
    services.nginx = {
      enable = true;
      virtualHosts.default = {
        default = true;
        addSSL = true;
        sslCertificate = "${certificates}/cert.pem";
        sslCertificateKey = "${certificates}/key.pem";
        locations = {
          "/".extraConfig = ''
            default_type text/html;
            return 200 "<!doctype html><title>${title}</title>";
          '';
          "= /article".return = "302 https://site.test/";
        }
        // lib.listToAttrs (
          lib.imap0 (number: url: {
            name = "= /forbidden/${toString number}";
            value.return = "302 ${url}";
          }) forbidden
        );
      };
    };
  };

  address = value: prefix: {
    address = value;
    prefixLength = prefix;
  };
in
pkgs.testers.runNixOSTest {
  name = "eselsohr-fetch";

  # Without KVM, the machines are emulated, which takes much longer.
  requiredFeatures.kvm = false;

  nodes = {
    server =
      { lib, ... }:
      {
        imports = [
          module
          (website "Internal")
        ];

        services.eselsohr = {
          enable = true;
          publicOrigin = "https://eselsohr.test";
          listen = "127.0.0.1:6979";
        };
        # Eselsohr has to ignore these variables.
        systemd.services.eselsohr.environment = lib.genAttrs [
          "http_proxy"
          "https_proxy"
          "HTTP_PROXY"
          "HTTPS_PROXY"
        ] (_: "http://1.2.3.2");
        security.pki.certificateFiles = [ "${certificates}/authority.pem" ];

        networking = {
          firewall.enable = false;
          nameservers = lib.mkForce [ "1.2.3.10" ];
          # A fetch has to end before the resolver does.
          resolvconf.extraOptions = [ "timeout:30" ];
          interfaces.eth1 = {
            ipv4.addresses = lib.mkForce [
              (address "1.2.3.1" 24)
              (address "1.2.3.2" 24)
              (address "10.0.0.1" 24)
            ];
            ipv4.routes = [
              (address "169.254.169.254" 32)
              (address "168.63.129.16" 32)
            ];
            ipv6.addresses = lib.mkForce [ (address "2a00:1234:0:1::1" 64) ];
            ipv6.routes = [ (address "2a00:1234:0:2::" 64) ];
          };

          nftables = {
            enable = true;
            # The check doesn’t know the user.
            checkRuleset = false;
            tables.attempts = {
              family = "inet";
              content = ''
                set ipv4 {
                  type inet_proto . ipv4_addr . inet_service
                  flags dynamic
                }
                set ipv6 {
                  type inet_proto . ipv6_addr . inet_service
                  flags dynamic
                }
                chain output {
                  type filter hook output priority 0
                  meta skuid eselsohr ct state new add @ipv4 { meta l4proto . ip daddr . th dport }
                  meta skuid eselsohr ct state new add @ipv6 { meta l4proto . ip6 daddr . th dport }
                }
              '';
            };
          };
        };
      };

    website =
      { lib, ... }:
      {
        imports = [ (website "Website") ];

        networking = {
          firewall.enable = false;
          interfaces.eth1 = {
            ipv4.addresses = lib.mkForce [
              (address "1.2.3.10" 24)
              (address "1.2.3.200" 24)
              (address "10.0.0.10" 24)
              (address "169.254.169.254" 32)
              (address "168.63.129.16" 32)
            ];
            ipv6.addresses = lib.mkForce [
              (address "2a00:1234:0:2::10" 64)
              (address "2a00:1234:0:1::99" 64)
            ];
          };
        };

        systemd.services.names = {
          wantedBy = [ "multi-user.target" ];
          serviceConfig.ExecStart = "${lib.getExe names} ${pkgs.writeText "answers.json" (builtins.toJSON answers)}";
        };
      };
  };

  testScript = ''
    import html
    import json
    import re
    import shlex

    forbidden = json.loads(${builtins.toJSON (builtins.toJSON forbidden)})


    def fetched_title(url: str, seconds: float = 4.5) -> str:
        """Add a URL without a title, and return the title of the new article.

        A fetch that reaches its limit of five seconds would prove nothing about the checks, so it fails unless the test expects it.
        """
        fields = shlex.join(["--data-urlencode", f"url={url}", "--data", "title="])
        server.succeed(f"curl --silent --show-error --fail --max-time {seconds} {collection}/add {fields}")
        page = server.succeed(f"curl --silent --show-error --fail {collection}")
        [title] = re.findall(f'href="{re.escape(html.escape(url))}"[^>]*>([^<]*)</a>', page)
        return html.unescape(title)


    def attempts() -> set[tuple[str, str, int]]:
        """The protocols, addresses, and ports that the user of Eselsohr tried to reach."""
        found = set()
        for name in ["ipv4", "ipv6"]:
            [_, listed] = json.loads(server.succeed(f"nft --json list set inet attempts {name}"))["nftables"]
            found |= {tuple(element["concat"]) for element in listed["set"].get("elem", [])}
        return found


    start_all()
    website.wait_for_unit("nginx.service")
    website.wait_for_open_port(53, "1.2.3.10")
    server.wait_for_unit("nginx.service")
    server.wait_for_open_port(6979)
    server.wait_until_succeeds("ping -c 1 2a00:1234:0:2::10")

    owner = re.findall("https://eselsohr.test(/b/.*)", server.succeed("eselsohr-create-collection"))[0]
    collection = f"http://127.0.0.1:6979{owner}"

    with subtest("The titles of public websites arrive"):
        for url in ["http://site.test/", "https://site.test/", "http://ipv6.test/", "http://1.2.3.10/", "http://site.test/article"]:
            t.assertEqual((url, fetched_title(url)), (url, "Website"))
        t.assertEqual(fetched_title("https://untrusted.test/"), "https://untrusted.test/")

    with subtest("A second answer of the name server isn’t used"):
        t.assertEqual(fetched_title("http://rebinding.test/first"), "Website")
        website.succeed("journalctl --sync; test 1 = $(journalctl --unit=names --output=cat | grep --count --line-regexp 'rebinding.test A')")
        t.assertEqual(fetched_title("http://rebinding.test/second"), "http://rebinding.test/second")

    with subtest("No internal address is fetched"):
        for number, url in enumerate(forbidden):
            t.assertEqual(fetched_title(url), url)
            redirect = f"http://site.test/forbidden/{number}"
            t.assertEqual((url, fetched_title(redirect)), (url, redirect))

    with subtest("Eselsohr reached only the website and its name server"):
        website_ports = {("tcp", address, port) for address in ["1.2.3.10", "2a00:1234:0:2::10"] for port in [80, 443]}
        t.assertEqual(attempts(), {("udp", "1.2.3.10", 53), *website_ports})

    with subtest("A name server that doesn’t answer ends the fetch, but not the addition"):
        t.assertEqual(fetched_title("http://silent.test/", seconds=25), "http://silent.test/")

    with subtest("All requests share the limits of the server"):
        # The lookups of these eight outlast their fetches, so none is left for another one.
        server.succeed(f"seq 8 | xargs -P 8 -I @ curl --silent --show-error --fail --retry 5 --max-time 25 {collection}/add --data url=http://silent.test/@ --data title=")
        t.assertEqual(fetched_title("http://site.test/shared"), "http://site.test/shared")

    with subtest("A public origin that can’t be resolved is reported once"):
        server.succeed(
            "mkdir --parents /run/systemd/system/eselsohr.service.d",
            "printf '[Service]\\nEnvironment=ESELSOHR_PUBLIC_ORIGIN=https://unknown.test\\n' > /run/systemd/system/eselsohr.service.d/origin.conf",
            "systemctl daemon-reload",
            "systemctl restart eselsohr.service",
        )
        server.wait_for_open_port(6979)
        for url in ["http://site.test/first", "http://site.test/second"]:
            t.assertEqual(fetched_title(url), url)
        server.succeed("journalctl --sync")
        [message] = re.findall(".*cannot be resolved.*", server.succeed("journalctl --unit=eselsohr --output=cat"))
        t.assertIn("ESELSOHR_PUBLIC_ORIGIN", message)

    with subtest("Without the checks, each forbidden URL leads to a page"):
        redirects = [f"http://site.test/forbidden/{number}" for number in range(len(forbidden))]
        for url in [*forbidden, *redirects, "http://rebinding.test/"]:
            page = server.succeed(f"runuser --user=eselsohr -- curl --silent --show-error --fail --location --max-time 10 {shlex.quote(url)}")
            assert "<title>" in page, (url, page)
        for address in ["127.0.0.1", "::1", "1.2.3.1", "1.2.3.2", "1.2.3.200", "10.0.0.10", "169.254.169.254", "168.63.129.16", "2a00:1234:0:1::1", "2a00:1234:0:1::99"]:
            t.assertIn(("tcp", address, 80), attempts())
  '';
}
