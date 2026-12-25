# The container image, as an archive for `docker load`.
# It contains Eselsohr and the packages it refers to, but no shell.
# dockerTools.streamLayeredImage would save the archive, but its script never ends if `docker load` fails.
{ pkgs, package }:
let
  # The number that distroless images also use for an unprivileged user.
  user = "65532:65532";
in
pkgs.dockerTools.buildLayeredImage {
  name = "eselsohr-v2";
  tag = "latest";
  contents = [ package ];

  # A new volume copies this directory with its owner.
  fakeRootCommands = ''
    mkdir --parents data/collections
    chmod --recursive 700 data
    chown --recursive ${user} data
  '';

  config = {
    Entrypoint = [ "/bin/eselsohr-v2" ];
    Cmd = [ "serve" ];
    User = user;
    Env = [
      "ESELSOHR_DATA_DIR=/data"
      # The loopback address of a container can’t be reached from outside.
      "ESELSOHR_LISTEN=0.0.0.0:6979"
      # Eselsohr looks for the certificates of a system in directories that the image doesn’t have.
      "SSL_CERT_FILE=${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt"
    ];
    ExposedPorts."6979/tcp" = { };
    Volumes."/data" = { };
    # The first process of a container ignores SIGTERM unless it handles it, which only the server does. The runtime of GHC handles SIGINT for the other commands.
    StopSignal = "SIGINT";
  };
}
