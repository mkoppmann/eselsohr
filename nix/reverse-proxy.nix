# The option of the NixOS module that lets nginx offer Eselsohr under its public origin.
{ config, lib, ... }:
let
  cfg = config.services.eselsohr;
  nginx = config.services.nginx;

  # A list that begins with the host, or null if nginx can’t serve this origin.
  host = builtins.match "https://([a-z0-9]([a-z0-9.-]*[a-z0-9])?)" cfg.publicOrigin;

  # nginx rejects the directives of modules that it doesn’t contain.
  compressions = [
    "gzip"
  ]
  ++ lib.intersectLists [ "brotli" "zstd" ] (lib.catAttrs "pname" nginx.package.modules);
in
{
  options.services.eselsohr.reverseProxy = lib.mkOption {
    type = lib.types.nullOr (lib.types.enum [ "nginx" ]);
    default = null;
    description = ''
      The reverse proxy that this module configures for the host of the public origin, or null for none.
      It gets a certificate through ACME, whose terms you accept with `security.acme`, and needs the ports 80 and 443, which you open in the firewall.
      To use another certificate, turn off `services.nginx.virtualHosts.<name>.enableACME`.
      If another website of nginx has its own `listenAddresses`, this one needs them too, or nginx gives its requests to the other one, which logs them.
      nginx answers requests for unknown hosts with the first website in alphabetical order, unless another one has the option `default`.
    '';
  };

  config = lib.mkIf (cfg.enable && cfg.reverseProxy == "nginx") {
    assertions = [
      {
        assertion = host != null;
        message = "services.eselsohr.reverseProxy needs a services.eselsohr.publicOrigin with https and a domain, but without a port, such as https://bookmarks.example.org.";
      }
    ];

    services.nginx = {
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
            proxyPass = "http://${lib.optionalString (lib.hasPrefix "/" cfg.listen) "unix:"}${cfg.listen}";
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

    # Lets nginx open the socket.
    systemd.services.nginx.serviceConfig.SupplementaryGroups = [ "eselsohr" ];
  };
}
