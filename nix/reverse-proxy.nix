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

  # The files for other servers contain the settings of both proxies, with their reasons and with examples for the host and the socket.
  adapt =
    builtins.replaceStrings
      [
        "bookmarks.example.org"
        "unix:/run/eselsohr/socket"
        "unix//run/eselsohr/socket"
      ]
      [
        (lib.head host)
        "${lib.optionalString isSocket "unix:"}${cfg.listen}"
        "${lib.optionalString isSocket "unix/"}${cfg.listen}"
      ];

  # The content of a block, which ends with a brace that is indented like its beginning.
  block =
    file: indentation: name:
    let
      afterStart = lib.elemAt (lib.splitString "\n${indentation}${name} {\n" file) 1;
    in
    lib.head (lib.splitString "\n${indentation}}\n" afterStart);

  nginxFile = builtins.readFile ../contrib/nginx/eselsohr.conf;
  caddyFile = builtins.readFile ../contrib/caddy/Caddyfile;

  # The settings before the next block, without the first paragraph, which only concerns other servers.
  nginxSettings =
    text: nextBlock:
    lib.concatStringsSep "\n\n" (
      lib.tail (lib.splitString "\n\n" (lib.head (lib.splitString "\n${nextBlock} {\n" text)))
    );

  # nginx rejects the directives of modules that it doesn’t contain.
  compressions = lib.intersectLists [ "brotli" "zstd" ] (lib.catAttrs "pname" nginx.package.modules);

  # Without two of these settings, the general log of Caddy contains links to Eselsohr.
  redactions = block caddyFile "\t" "log";
  isRedaction = line: builtins.match "(exclude|request>uri) .*" line != null;
  redactingLines = lib.filter isRedaction (map lib.trim (lib.splitString "\n" redactions));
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
          cfg.reverseProxy == "caddy" -> lib.all (line: lib.hasInfix line caddy.logFormat) redactingLines;
        message = ''
          services.eselsohr.reverseProxy needs these lines in services.caddy.logFormat, or Caddy logs links to Eselsohr:
          ${redactions}'';
      }
    ];

    services.nginx = lib.mkIf (cfg.reverseProxy == "nginx") {
      enable = true;
      commonHttpConfig = nginxSettings nginxFile "server";

      virtualHosts = lib.mkIf (host != null) {
        ${lib.head host} = {
          enableACME = lib.mkDefault true;
          # forceSSL would redirect in a server block of its own, which ignores the settings of this one and logs the paths.
          addSSL = true;
          extraConfig =
            lib.concatMapStrings (name: "${name} off;\n") compressions
            + nginxSettings (block nginxFile "" "server") "    location /";
          locations = lib.genAttrs [ "/" "~ ^/b/[^/]+/import$" ] (path: {
            extraConfig = adapt (block nginxFile "    " "location ${path}");
          });
        };
      };
    };

    services.caddy = lib.mkIf (cfg.reverseProxy == "caddy") {
      enable = true;
      logFormat = lib.mkDefault (options.services.caddy.logFormat.default + redactions);

      virtualHosts = lib.mkIf (host != null) {
        ${lib.head host} = {
          logFormat = null;
          extraConfig = adapt (block caddyFile "" "bookmarks.example.org");
        };
        "http://${lib.head host}" = {
          logFormat = null;
          extraConfig = adapt (block caddyFile "" "http://bookmarks.example.org");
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
