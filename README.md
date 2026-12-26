# Eselsohr

![Badge for CI workflow status](https://github.com/mkoppmann/eselsohr/actions/workflows/ci.yml/badge.svg)
[![OpenSSF Scorecard](https://api.securityscorecards.dev/projects/github.com/mkoppmann/eselsohr/badge)](https://api.securityscorecards.dev/projects/github.com/mkoppmann/eselsohr)

Eselsohr is a self-hostable bookmark manager for storing web articles.
Read them later or share access to your collection.
It’s still in an early stage of development and not ready for production.

There are no user accounts: whoever has a link has its access.
The owner URL of a collection allows everything, so keep it as safe as a password.
With it, you can create links that allow less, for example only reading for a week or adding a single article, and revoke them again.
Whoever opens a one-time link gets a new address, and the sent one stops working, so nobody can use it later from the history of a chat.

These screenshots show the page of an owner, the form for a new link, and what this link opens on a phone with dark colors:

<p>
<img src="docs/screenshots/phone-light.webp" width="32%" alt="A collection with a search, unread articles, and buttons to mark each one as read, to share it, and to edit it">
<img src="docs/screenshots/share-phone-light.webp" width="32%" alt="A form with a checkbox for each permission, of which only reading is checked, with fields for the number of articles to add and for the days until the link expires, and with the choice of a one-time link">
<img src="docs/screenshots/shared-phone-dark.webp" width="32%" alt="The same collection with the date on which the link expires, and without any button to change an article">
</p>

This page describes Eselsohr 2, a rewrite that can’t open the collections of version 1.
[Version 1](https://github.com/mkoppmann/eselsohr/tree/0ea57063ffea77251e83331b81a1fe87cf4294f0) shows the code base before LLMs touched it.

## Try Eselsohr

If you have [Nix installed](https://nixos.org/download.html) with [Flakes support](https://nixos.wiki/wiki/Flakes), these commands start Eselsohr on your own machine:

```shell
export ESELSOHR_DATA_DIR=$HOME/eselsohr-data ESELSOHR_PUBLIC_ORIGIN=http://127.0.0.1:6979
mkdir -p "$ESELSOHR_DATA_DIR/collections"
nix run github:mkoppmann/eselsohr -- create-collection
nix run github:mkoppmann/eselsohr -- serve
```

The first build takes some minutes, because Nix compiles most of the dependencies.
Once the server runs, open the owner URL that `create-collection` printed.

## Deploy Eselsohr

Eselsohr runs on [NixOS](#nixos), in a [container](#container-image), or as an [executable](#executable), and needs a [reverse proxy](OPERATING.md#reverse-proxy) for HTTPS.
Replace `https://bookmarks.example.org` below by the origin under which browsers will reach it.

In each case, one command creates a collection and prints its name and its owner URL, which can’t be shown again.
Note who owns this collection, because you can [replace a lost or stolen owner URL](OPERATING.md#replacing-the-owner-link), but nothing else tells you whose it is.

[Operating Eselsohr](OPERATING.md) also describes backups, updates, and other tasks.

### NixOS

The flake contains a module, which runs Eselsohr as a service.
This example also sets up a daily backup, and nginx with a certificate from Let’s Encrypt, whose terms you accept with `security.acme`:

```nix
{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    eselsohr.url = "github:mkoppmann/eselsohr";
  };

  outputs =
    { nixpkgs, eselsohr, ... }:
    {
      nixosConfigurations.server = nixpkgs.lib.nixosSystem {
        modules = [
          ./configuration.nix
          eselsohr.nixosModules.default
          {
            services.eselsohr = {
              enable = true;
              publicOrigin = "https://bookmarks.example.org";
              reverseProxy = "nginx";
              backup.enable = true;
            };
            security.acme = {
              acceptTerms = true;
              defaults.email = "admin@example.org";
            };
            networking.firewall.allowedTCPPorts = [
              80
              443
            ];
          }
        ];
      };
    };
}
```

As root, `eselsohr-create-collection` creates a collection.
The collections are stored in `/var/lib/eselsohr`, and the backups in `/var/lib/eselsohr-backup`.

With `reverseProxy = "caddy"`, `services.caddy.openFirewall = true` replaces the options for certificates and the firewall, because Caddy accepts the terms of the certificate authority itself.
Without `reverseProxy`, another proxy finds Eselsohr on the Unix socket `/run/eselsohr/socket`, to which only root and the group `eselsohr` can connect.
All options are described in [nix/module.nix](nix/module.nix) and [nix/reverse-proxy.nix](nix/reverse-proxy.nix).

### Container image

`nix build` has to run on Linux with the same architecture as the server, which doesn’t need Nix itself if you copy the archive `result` to it:

```shell
nix build github:mkoppmann/eselsohr#image
docker load --input result
docker network create eselsohr
docker run --detach --name eselsohr --restart unless-stopped --read-only --ulimit core=1 \
  --network eselsohr --publish 127.0.0.1:6979:6979 --volume eselsohr:/data \
  --env ESELSOHR_PUBLIC_ORIGIN=https://bookmarks.example.org eselsohr
docker exec eselsohr eselsohr create-collection
```

With `docker run` instead of `docker exec`, the owner URL would end up in the log of the container.
To try Eselsohr without a reverse proxy, use `http://127.0.0.1:6979` as the origin.

Keep the address in `--publish`, because Docker otherwise opens the port to the network, even if a firewall such as ufw blocks it.
Before version 28, Docker lets other machines in the network of the host reach it anyway.
The container has a Docker network of its own, because other containers in the default one could read the requests.

Every user of the host can connect to this port.
If only the reverse proxy should, prepare a directory for a Unix socket, here for the group `www-data`, with `install -d -m 2750 -o 65532 -g www-data /srv/eselsohr-socket`.
Then replace `--publish 127.0.0.1:6979:6979` by `--volume /srv/eselsohr-socket:/run/eselsohr --env ESELSOHR_LISTEN=/run/eselsohr/socket`, and connect the proxy to `/srv/eselsohr-socket/socket`.

The image isn’t in any registry.
The collections stay in the volume `eselsohr`, also after an [update](OPERATING.md#updating-eselsohr).
To use the directory `/srv/eselsohr` instead, prepare it with `install -d -m 700 -o 65532 -g 65532 /srv/eselsohr /srv/eselsohr/collections`, and write `--volume /srv/eselsohr:/data`.

### Executable

Download the archive of a [release](https://github.com/mkoppmann/eselsohr/releases) into an empty directory.
It contains the executable for x86-64 Linux with the glibc of Ubuntu 24.04, Debian 13, or later.
As long as Eselsohr 2 has no release, build the executable as described below.

```shell
tar -xzf eselsohr-*-linux.tar.gz
cd eselsohr-*-linux/
```

For other systems, build the executable in this repository with [GHC](https://www.haskell.org/ghc/) 9.12.5, [Cabal](https://www.haskell.org/cabal/), and the headers of GMP and zlib:

```shell
cabal update
cabal install --install-method=copy --overwrite-policy=always --installdir=. exe:eselsohr
```

Both executables need GMP and zlib, and on Linux a glibc at least as new as the one they were built with.

On a server with systemd, root then installs the service with these commands:

```shell
useradd --system --user-group --shell /usr/sbin/nologin eselsohr
install -m 755 eselsohr /usr/local/bin/
install -m 644 contrib/systemd/eselsohr* /etc/systemd/system/
echo ESELSOHR_PUBLIC_ORIGIN=https://bookmarks.example.org > /etc/eselsohr.conf
systemctl enable --now eselsohr
```

`journalctl --unit eselsohr` shows whether it runs, or why not.
As on NixOS, it stores the collections in `/var/lib/eselsohr`, can’t write anywhere else, and listens on the Unix socket `/run/eselsohr/socket` for root and the group `eselsohr`.
For a port instead, which is open to every user of the server, run `systemctl edit eselsohr.socket`, set `ListenStream` in the section `[Socket]` first to nothing and then to an address such as `127.0.0.1:6979`, and run `systemctl restart eselsohr`.

This function, which root needs in each new shell, runs a command as the user and with the variables of the service, but without write access to the stored backups:

```shell
as_service() {
  systemd-run --description="Eselsohr command" --pipe --wait --collect --service-type=oneshot \
    --uid=eselsohr --property=EnvironmentFile=/etc/eselsohr.conf --setenv=ESELSOHR_DATA_DIR=/var/lib/eselsohr \
    --property=ProtectSystem=strict --property=ReadWritePaths=/var/lib/eselsohr --property=LimitCORE=1 "$@"
}
```

`as_service eselsohr create-collection` then creates a collection.

On Linux without systemd, root installs Eselsohr with these commands instead:

```shell
install -m 755 eselsohr /usr/local/bin/
useradd --system --user-group --shell /usr/sbin/nologin eselsohr
install -d -m 700 -o eselsohr -g eselsohr /srv/eselsohr /srv/eselsohr/collections
echo ESELSOHR_PUBLIC_ORIGIN=https://bookmarks.example.org > /etc/eselsohr.conf
```

In each new shell, this function then takes the place of the one above, but it doesn’t protect the stored backups.
It also prevents core dumps, because they contain the paths of pages, and thereby links:

```shell
as_service() {
  prlimit --core=1 setpriv --reuid=eselsohr --regid=eselsohr --init-groups \
    env ESELSOHR_DATA_DIR=/srv/eselsohr $(cat /etc/eselsohr.conf) "$@"
}
```

`as_service eselsohr create-collection` creates a collection here too.
Let your init system run the command in this function itself, with `/usr/local/bin/eselsohr serve` instead of `"$@"`, because a signal to a shell around it wouldn’t reach the server.

Every user of the machine can connect to the port of the server.
If only the reverse proxy should, prepare a directory with `install -d -m 750 -o eselsohr -g eselsohr /srv/eselsohr-socket`, and add the line `ESELSOHR_LISTEN=/srv/eselsohr-socket/socket` to `/etc/eselsohr.conf`.
In `/run`, this directory would be gone after a reboot.

### Configuration

These variables configure the server and all commands.
On NixOS, the options of the module set them, and the container image already contains the data directory and the listener.

* `ESELSOHR_DATA_DIR` (required): the data directory, which only one server may use.
* `ESELSOHR_PUBLIC_ORIGIN` (required): the origin of all links, with `https` unless its host is a loopback one.
* `ESELSOHR_LISTEN`: the host and port of the server, `127.0.0.1:6979` by default, the absolute path of a Unix socket, or `systemd` for the socket that a socket unit of systemd passes.
* `ESELSOHR_COLLECTION_QUOTA`: the number of articles at which a collection is full, `5000` by default.

Any other variable that starts with `ESELSOHR_` is an error, because it is probably misspelled.
The service file for systemd sets the data directory and the listener itself, so `/etc/eselsohr.conf` must only contain the others, and a change there needs a restart.

SIGTERM or SIGINT stops the server within nine seconds, of which running requests have six to end.

## Architecture

Eselsohr is used as a research playground for [capability-based security](https://en.wikipedia.org/wiki/Capability-based_security) in the context of web applications.

Common web applications use authentication with cookies or HTTP headers to enable identity-based authorization.
This has certain disadvantages, some of them are listed in the description of the [Waterken Server](http://waterken.sourceforge.net/web-key/).

In Eselsohr, authorization works with capabilities.
A capability is a shareable, unforgeable token that references a collection or one of its articles, including the associated set of access rights.
Each link contains such a token, of which the server only stores a hash.
A new link can’t have more rights, a wider scope, or a longer lifetime than the one it was created with, and revoking a link also ends all links that were created with it.

The application tries to incorporate the [Principle of Least Privilege](https://en.wikipedia.org/wiki/Principle_of_least_privilege) wherever it can.
Each collection is stored in its own SQLite database, so in theory, an SQL injection would only reach the collection of the link that an attacker has.

Eselsohr is written in the programming language [Haskell](https://www.haskell.org/).
Although it’s never explicitly called one, Haskell is a great language to implement capability-based techniques, as functions are pure and global state is rarely used.
But within the IO data type, any side-effect can happen.
The libraries of Eselsohr 2 therefore never choose the clock, the network, or a directory themselves, but get them as arguments.
This limits mistakes, but doesn’t stop somebody who controls the whole process.

These pages explain more:

* [Architecture](docs/architecture.md): how the parts of the application work together.
* [Security model](docs/security-model.md): how links are checked and protected, and what this can’t prevent.
* [Repository structure](docs/repository-structure.md): where to find everything, and where to start reading.

The [specs](openspec/specs/) describe the behavior of Eselsohr 2 in detail.
[AGENTS.md](AGENTS.md) explains how to work on the code.
