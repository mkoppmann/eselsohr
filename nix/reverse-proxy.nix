# The option of the NixOS module that lets nginx or Caddy offer Eselsohr under its public origin.
{
  config,
  lib,
  options,
  ...
}:
let
  cfg = config.services.eselsohr;
  nginx = config.services.nginx;
  caddy = config.services.caddy;

  # A list that begins with the host, or null if the proxy can’t serve this origin.
  host = builtins.match "https://([a-z0-9]([a-z0-9.-]*[a-z0-9])?)" cfg.publicOrigin;
  isSocket = lib.hasPrefix "/" cfg.listen;

  # nginx rejects the directives of modules that it doesn’t contain.
  compressions = [
    "gzip"
  ]
  ++ lib.intersectLists [ "brotli" "zstd" ] (lib.catAttrs "pname" nginx.package.modules);

  # The general log of Caddy contains failed requests, and also interrupted responses, which it doesn’t separate by website.
  # Eselsohr also understands an encoded b.
  withoutRequests = "exclude http.log.error.eselsohr http.log.access.eselsohr";
  withShortPaths = "request>uri regexp /(b|%62)/.* /b/";
  redactions = ''
    ${withoutRequests}
    format filter {
      ${withShortPaths}
    }
  '';
in
{
  options.services.eselsohr.reverseProxy = lib.mkOption {
    type = lib.types.nullOr (
      lib.types.enum [
        "nginx"
        "caddy"
      ]
    );
    default = null;
    description = ''
      The reverse proxy that this module configures for the host of the public origin, or null for none.
      It gets a certificate through ACME and needs the ports 80 and 443, which you open in the firewall.
      If another website of the proxy has its own `listenAddresses`, this one needs them too, or the other one gets its requests and logs them.
      With Caddy, this concerns two websites, with and without `http://` before the host.

      For nginx, you accept the terms of the certificate authority with `security.acme`.
      To use another certificate, turn off `services.nginx.virtualHosts.<name>.enableACME`.
      nginx answers requests for unknown hosts with the first website in alphabetical order, unless another one has the option `default`.

      Caddy accepts these terms itself, and doesn’t limit the requests of a client.
      Its general log shortens each path with `/b/`, also those of other websites, but can contain links to Eselsohr at the level DEBUG.
      A website for a host such as `*.example.org` also gets the failed requests to Eselsohr if it has the directive `handle_errors`, and can log them.
      A general log that you add to `services.caddy.globalConfig` needs the lines that this module adds to `services.caddy.logFormat`.
      The administration of Caddy moves from a port, which every user of the server could use to read these links, to the socket `/run/caddy/admin.sock`, unless `services.caddy.globalConfig` sets its address.
    '';
  };

  config = lib.mkIf (cfg.enable && cfg.reverseProxy != null) {
    assertions = [
      {
        assertion = host != null;
        message = "services.eselsohr.reverseProxy needs a services.eselsohr.publicOrigin with https and a domain, but without a port, such as https://bookmarks.example.org.";
      }
      {
        assertion =
          cfg.reverseProxy == "caddy"
          -> lib.all (line: lib.hasInfix line caddy.logFormat) [
            withoutRequests
            withShortPaths
          ];
        message = ''
          services.eselsohr.reverseProxy needs these lines in services.caddy.logFormat, or Caddy logs links to Eselsohr:
          ${redactions}'';
      }
    ];

    services.nginx = lib.mkIf (cfg.reverseProxy == "nginx") {
      enable = true;

      # A client with IPv6 usually has a network of 64 bits, so its first eight bytes count.
      # An address that begins with zero can stand for one of IPv4.
      commonHttpConfig = ''
        map $binary_remote_addr $eselsohr_client {
          "~^(?s)(?!\x00)(?<eselsohr_network>.{8})" $eselsohr_network;
          default $binary_remote_addr;
        }
        limit_req_zone $eselsohr_client zone=eselsohr_requests:10m rate=5r/s;
        limit_conn_zone $eselsohr_client zone=eselsohr_connections:10m;
      '';

      virtualHosts = lib.mkIf (host != null) {
        ${lib.head host} = {
          enableACME = lib.mkDefault true;
          # forceSSL would redirect in a server block of its own, which ignores the settings below and logs the paths.
          addSSL = true;

          locations."/" = {
            proxyPass = "http://${lib.optionalString isSocket "unix:"}${cfg.listen}";
            extraConfig = ''
              if ($scheme = http) {
                return 301 ${cfg.publicOrigin}$request_uri;
              }
            '';
          };

          extraConfig = ''
            # Whoever knows a path has access to its page.
            # Messages about failed requests contain it too.
            access_log off;
            error_log /dev/null emerg;

            # The length of a compressed page could reveal parts of the bearer in it.
            ${lib.concatMapStringsSep "\n" (name: "${name} off;") compressions}

            add_header Strict-Transport-Security "max-age=31536000" always;

            # Eselsohr speaks no HTTP/2, and ends connections that wait for a slow browser.
            proxy_http_version 1.1;
            proxy_request_buffering on;
            proxy_buffering on;

            # The limit of Eselsohr, which rejects a larger form before it arrives, so that nginx could answer with 502.
            client_max_body_size 160k;

            limit_req zone=eselsohr_requests burst=100 nodelay;
            limit_req_status 429;
            limit_conn eselsohr_connections 50;
            limit_conn_status 429;
          '';
        };
      };
    };

    services.caddy = lib.mkIf (cfg.reverseProxy == "caddy") {
      enable = true;
      logFormat = lib.mkDefault (options.services.caddy.logFormat.default + redactions);

      virtualHosts = lib.mkIf (host != null) {
        ${lib.head host} = {
          logFormat = null;
          extraConfig = ''
            # Whoever knows a path has access to its page.
            # The general log leaves out what belongs to this one.
            log eselsohr {
              output discard
            }
            # Caddy would choose the log by the host as the client writes it, and could find another one.
            log_name eselsohr

            header Strict-Transport-Security max-age=31536000

            # The limit of Eselsohr, which rejects a larger form before it arrives, so that Caddy could answer with 502.
            request_body {
              max_size 160KiB
            }

            # Eselsohr ends connections that wait for a slow browser, so Caddy has room for the largest form and page.
            reverse_proxy ${lib.optionalString isSocket "unix/"}${cfg.listen} {
              request_buffers 200KiB
              response_buffers 8MiB
            }
          '';
        };

        # Caddy would redirect by itself, but let a website for other hosts log the path.
        "http://${lib.head host}" = {
          logFormat = null;
          extraConfig = ''
            log_name eselsohr
            redir ${cfg.publicOrigin}{uri} permanent
          '';
        };
      };
    };

    # The group lets the proxy open the socket of Eselsohr.
    systemd.services = {
      nginx = lib.mkIf (cfg.reverseProxy == "nginx") {
        serviceConfig.SupplementaryGroups = [ "eselsohr" ];
      };
      caddy = lib.mkIf (cfg.reverseProxy == "caddy") {
        # Every user of the server can connect to the default port, and let Caddy log the paths.
        environment.CADDY_ADMIN = "unix//run/caddy/admin.sock";
        serviceConfig = {
          RuntimeDirectory = [ "caddy" ];
          SupplementaryGroups = [ "eselsohr" ];
        };
      };
    };
  };
}
