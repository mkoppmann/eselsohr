# Eselsohr

![Badge for CI workflow status](https://github.com/mkoppmann/eselsohr/actions/workflows/rewrite.yml/badge.svg)
[![OpenSSF Scorecard](https://api.securityscorecards.dev/projects/github.com/mkoppmann/eselsohr/badge)](https://api.securityscorecards.dev/projects/github.com/mkoppmann/eselsohr)

Eselsohr is a self-hostable bookmark manager for storing web articles.
Read them later or share access to your collection.
It’s still in an early stage of development and not ready for production.

## Build Eselsohr

Pre-built binary releases are provided as CI artifacts.

To build the project manually, you’ll need [GHC](https://en.wikipedia.org/wiki/Glasgow_Haskell_Compiler) and the [Cabal](https://www.haskell.org/cabal/) build tool.
Download this repository and change your working directory into it.
You can then install the executable with:

```shell
cabal install --install-method=copy --overwrite-policy=always
```

By default, the resulting binary gets stored in `~/.cabal/bin/eselsohr-exe`.

### Nix support

If you have [Nix installed](https://nixos.org/download.html) with [Flakes support](https://nixos.wiki/wiki/Flakes), `nix build` builds the rewrite in `v2/` with its pinned dependencies and runs its tests, and `nix run . -- --version` prints its version.
The first build takes some minutes, because Nix compiles most of the dependencies.

## Deploy Eselsohr

This part describes version 1, and the parts from [NixOS](#nixos) on the rewrite in `v2/`.

Eselsohr is distributed as a single binary.
It can be configured by using [env vars](https://en.wikipedia.org/wiki/Environment_variable) or by using a configuration file (`eselsohr --config-file /path/to/file`).
The folder with the static resources is also required.
By default it looks for an `.env` file and a `static/` directory in the current working directory.

The following values can be set:

* `DATA_FOLDER`: File path where data is getting persisted.
    Defaults to [XdgData](https://hackage.haskell.org/package/directory-1.3.6.1/docs/System-Directory.html#v:XdgData).
* `BASE_URL`: Base URL to generate HTML links.
    Defaults to `http://localhost`.
* `LOG_LEVEL`: Level for the built-in logger.
    Defaults to [Error](https://hackage.haskell.org/package/co-log-core-0.2.1.1/docs/Colog-Core-Severity.html#t:Severity).
* `PORT`: Port number on which the web server will listen.
    Defaults to `6979`.
* `LISTEN_ADDR`: Address where the web server will listen.
    Defaults to `127.0.0.1`.
* `HTTPS`: Send `HSTS` HTTP header.
    Automatically enabled when `X-Forwarded-Proto` HTTP header is set to `https`.
    Defaults to `False`.
* `DISABLE_HSTS`: Do not send `HSTS` HTTP header, when `HTTPS` is set.
    Defaults to `False`.
* `CERT_FILE`: File path to the TLS certificate file.
    Not set by default.
* `KEY_FILE`: File path to the TLS key file.
    Not set by default.
* `DEPLOYMENT_MODE`: The mode the application is running in.
    Can be `Prod`, `Test`, or `Dev`.
    Defaults to `Prod`.
* `PUBLIC_COLLECTION_CREATION`: Wether the creation of collection should be public.
    Defaults to `False`.
* `STATIC_FOLDER_PATH`: The path to the folder with static resources.
    Defaults to `static/`.

Currently, all configuration parameters are optional.
Starting Eselsohr can be as simple as executing the Eselsohr binary in a directory along with the static resources.
If you don’t allow the public creation of collections, you can generate accesstokens for collections by running `eselsohr-exe collection new`.

The `dist` directory in this repository provides deployment relevant files, like an example `rc` file for FreeBSD or a service file for systemd-based Linux distributions.

### NixOS

The flake contains a NixOS module, which runs the rewrite in `v2/` as a service.
It needs the origin under which browsers will reach it:

```nix
{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    eselsohr.url = "github:mkoppmann/eselsohr/rewrite";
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
            };
          }
        ];
      };
    };
}
```

As root, `eselsohr-create-collection` creates a collection and prints its name and its owner URL, which can’t be shown again.
The collections are stored in `/var/lib/eselsohr`.

Eselsohr leaves TLS to a [reverse proxy](#reverse-proxy).
These options configure nginx for the host of the public origin, with a certificate from Let’s Encrypt, whose terms you accept with them:

```nix
{
  services.eselsohr.reverseProxy = "nginx";
  security.acme = {
    acceptTerms = true;
    defaults.email = "admin@example.org";
  };
  networking.firewall.allowedTCPPorts = [
    80
    443
  ];
}
```

For Caddy, which accepts the terms of the certificate authority itself, these options are enough:

```nix
{
  services.eselsohr.reverseProxy = "caddy";
  services.caddy.openFirewall = true;
}
```

Another reverse proxy finds Eselsohr on the Unix socket `/run/eselsohr/socket`, to which only root and the group `eselsohr` can connect.

The options are described in [nix/module.nix](nix/module.nix) and [nix/reverse-proxy.nix](nix/reverse-proxy.nix).

### Container image

For other Linux servers, the flake builds a container image with the rewrite in `v2/`.
`nix build` has to run on Linux with the same architecture, but the archive that it writes can be copied to a server without Nix.
These commands start the image with Docker:

```shell
nix build .#image
docker load --input result
docker network create eselsohr
docker run --detach --name eselsohr --restart unless-stopped --read-only --ulimit core=1 \
  --network eselsohr --publish 127.0.0.1:6979:6979 --volume eselsohr:/data \
  --env ESELSOHR_PUBLIC_ORIGIN=https://bookmarks.example.org eselsohr-v2
docker exec eselsohr eselsohr-v2 create-collection
```

The last command creates a collection and prints its name and its owner URL, which can’t be shown again.
`docker run` can also create one, but writes this URL to the log of its container.

Browsers on other machines need a [reverse proxy](#reverse-proxy).
To try Eselsohr without one, use `http://127.0.0.1:6979` as the origin.
Keep the address in `--publish`, because Docker otherwise opens the port to the network, even if a firewall such as ufw blocks it.
Before version 28, Docker lets neighbors in the same network reach it anyway.
The container has a Docker network of its own, because the others in the default one could read the requests.

Every user of the host can connect to the published port.
If only the reverse proxy should, prepare a directory for a Unix socket, here for the group `www-data`, with `install -d -m 2750 -o 65532 -g www-data /srv/eselsohr-socket`.
Then replace `--publish 127.0.0.1:6979:6979` by `--volume /srv/eselsohr-socket:/run/eselsohr --env ESELSOHR_LISTEN=/run/eselsohr/socket`, and connect the proxy to `/srv/eselsohr-socket/socket`.

The image isn’t in any registry, so an update, also of its C libraries and certificates, means to build and load it again, and then to replace the container.
The collections stay in the volume `eselsohr`.
To use the directory `/srv/eselsohr` instead, prepare it with `install -d -m 700 -o 65532 -g 65532 /srv/eselsohr /srv/eselsohr/collections`.

### Executable

Without NixOS and without a container, download the archive of a [release](https://github.com/mkoppmann/eselsohr/releases) into an empty directory.
It contains the executable for x86-64 Linux with the glibc of Ubuntu 24.04, Debian 13, or later.
No version of the rewrite in `v2/` has been released yet.

```shell
tar -xzf eselsohr-v2-*.tar.gz
cd eselsohr-v2-*/
```

For other systems, build the executable with GHC 9.12.5, Cabal, and the headers of GMP and zlib:

```shell
cabal update
cabal install --project-file=cabal-v2.project --install-method=copy --overwrite-policy=always --installdir=. exe:eselsohr-v2
```

On Linux, it then needs a glibc at least as new as the one it was built with.
Both executables need GMP and zlib.

On a server with systemd, root installs it with the files in [v2/contrib/systemd](v2/contrib/systemd) by these commands, with the origin under which browsers will reach it:

```shell
useradd --system --user-group --shell /usr/sbin/nologin eselsohr
install -m 755 eselsohr-v2 /usr/local/bin/
install -m 644 v2/contrib/systemd/eselsohr* /etc/systemd/system/
echo ESELSOHR_PUBLIC_ORIGIN=https://bookmarks.example.org > /etc/eselsohr.conf
systemctl enable --now eselsohr
```

`systemctl status eselsohr` then shows whether it runs, or why not.

As on NixOS, Eselsohr stores the collections in `/var/lib/eselsohr`, can’t write anywhere else, and listens on the Unix socket `/run/eselsohr/socket`.
Only root and the group `eselsohr`, to which you add the user of the [reverse proxy](#reverse-proxy), can connect to it.
For a port instead, which is open to every user of the server, run `systemctl edit eselsohr.socket`, set `ListenStream` in the section `[Socket]` first to nothing and then to an address such as `127.0.0.1:6979`, and run `systemctl restart eselsohr`.

This function, which root needs in each new shell, runs a command as the user and with the variables of the service, but without write access to the stored backups:

```shell
as_service() {
  systemd-run --pipe --wait --collect --service-type=oneshot \
    --uid=eselsohr --property=EnvironmentFile=/etc/eselsohr.conf --setenv=ESELSOHR_DATA_DIR=/var/lib/eselsohr \
    --property=ProtectSystem=strict --property=ReadWritePaths=/var/lib/eselsohr --property=LimitCORE=1 "$@"
}
```

`as_service eselsohr-v2 create-collection` then creates a collection and prints its name and its owner URL, which can’t be shown again.

Without systemd, root installs the executable, and prepares the data directory for the user of the server, here `eselsohr`:

```shell
install -m 755 eselsohr-v2 /usr/local/bin/
install -d -m 700 -o eselsohr -g eselsohr /srv/eselsohr /srv/eselsohr/collections
```

This user then creates a collection and starts the server:

```shell
export ESELSOHR_DATA_DIR=/srv/eselsohr
export ESELSOHR_PUBLIC_ORIGIN=https://bookmarks.example.org
eselsohr-v2 create-collection
eselsohr-v2 serve
```

Every user of the machine can connect to a port, but only the user and the group of a Unix socket can connect to it.
Put the socket into its own directory, which belongs to the user and the group of the server and has the mode `750`, and add the user of the reverse proxy to this group.
Disable core dumps, because they contain the paths of pages.

These variables configure the server and all commands:

* `ESELSOHR_DATA_DIR` (required): the data directory.
* `ESELSOHR_PUBLIC_ORIGIN` (required): the origin of all links, with `https` unless its host is a loopback one.
* `ESELSOHR_LISTEN`: the host and port of the server, `127.0.0.1:6979` by default, the absolute path of a Unix socket, or `systemd` for the socket that a socket unit of systemd passes.
* `ESELSOHR_COLLECTION_QUOTA`: the number of articles at which a collection is full, `5000` by default.

Any other variable that starts with `ESELSOHR_` is an error, because it is probably misspelled.
The service file sets the data directory and the listener itself, so `/etc/eselsohr.conf` must only contain the others, and a change there needs a restart.

SIGTERM or SIGINT stops the server, which lets running requests end and takes up to nine seconds for this.
Run only one server for each data directory.

### Reverse proxy

A reverse proxy offers Eselsohr to other machines over HTTPS.
On NixOS, the module configures nginx or Caddy, and other servers can use one of the following files.

nginx answers with the status 429 if a client sends more than five requests per second for a while, or more than 50 at once, where all IPv6 addresses with the same first 64 bits count as one client.
Caddy doesn’t limit clients, so nginx is the better choice if strangers can reach the server.
Whoever knows the path of a page has access to it, so neither proxy logs these paths, except at the level DEBUG and for malformed requests, which it can’t assign to a website.

For nginx, get a certificate first, for example with `certbot certonly --nginx -d HOST`, where `HOST` is the host of the public origin.
Don’t leave out `certonly`, because certbot otherwise changes the configuration, and nginx then logs paths.
On Debian and Ubuntu, root then installs [v2/contrib/nginx/eselsohr.conf](v2/contrib/nginx/eselsohr.conf), which expects the certificate where certbot stores it, by these commands:

```shell
usermod --append --groups eselsohr www-data
sed 's/bookmarks.example.org/HOST/' v2/contrib/nginx/eselsohr.conf > /etc/nginx/conf.d/eselsohr.conf
systemctl reload nginx
```

Caddy gets the certificate itself, and thereby accepts the terms of the certificate authority.
It needs at least version 2.8, which [its own packages](https://caddyserver.com/docs/install) contain, but not those of Debian 13 and Ubuntu 24.04.
These commands replace its configuration by [v2/contrib/caddy/Caddyfile](v2/contrib/caddy/Caddyfile):

```shell
usermod --append --groups eselsohr caddy
sed 's/bookmarks.example.org/HOST/' v2/contrib/caddy/Caddyfile > /etc/caddy/Caddyfile
systemctl restart caddy
```

If Caddy already serves other websites, add each block of the file to its configuration by hand instead of the second command.
Without the settings of the first block, Caddy logs paths, and every user of the server can change its configuration.

With the container, leave out `usermod`, and write the address of its port or the path of its socket into the file, as a comment there shows.

Any other proxy has to:

* offer HTTPS with [HSTS](https://en.wikipedia.org/wiki/HTTP_Strict_Transport_Security), and speak HTTP/1.1 to Eselsohr
* log no paths and queries, also not in messages about failed requests, and write no page to a temporary file
* leave the pages uncompressed, because their length could reveal parts of the path
* reject forms of more than 160 KiB, and connect to Eselsohr only once it has received the whole form, whose `Content-Length` it passes on
* read a page without waiting for the browser, because Eselsohr ends slow connections
* limit the requests of each client if strangers can reach the server

### Titles of articles

If an article is added without a title, the rewrite in `v2/` fetches its page and takes the title from there.
If it finds none, the URL becomes the title.
The server needs outgoing connections to the ports 80 and 443, DNS, and the certificates of trusted authorities, which the container image already contains.
It reads those of the system at its start, or instead those that `SSL_CERT_FILE` or `SSL_CERT_DIR` names.
Without any certificate, it says so, and every new article needs a title.

The server also has to be able to resolve the host of its public origin.
Otherwise, it can’t tell which addresses are its own, and doesn’t fetch any title.
It reports this once, when it first keeps a page from being fetched.

It never connects to a private address, but takes a host in your network with a public address for a website.
Behind NAT, as in a container, this also applies to public addresses of the server to which the public origin doesn’t lead.
If they offer something that isn’t public, block the connections to them with a firewall.

### Backups

One command backs up all collections, also while Eselsohr runs, and deletes old backups.
On NixOS, this option runs it every day as the service `eselsohr-backup`, which stores them in `/var/lib/eselsohr-backup`:

```nix
services.eselsohr.backup.enable = true;
```

With the container, prepare a directory with `install -d -m 700 -o 65532 -g 65532 /var/backups/eselsohr`, and let root run a second container every day, for example by a script in `/etc/cron.daily`:

```shell
docker run --rm --read-only --ulimit core=1 --network none --log-driver none \
  --volumes-from eselsohr --volume /var/backups/eselsohr:/backups \
  --env ESELSOHR_PUBLIC_ORIGIN=https://bookmarks.example.org eselsohr-v2 backup-all /backups
```

With the executable and its service file, `systemctl enable --now eselsohr-backup.timer` does the same as on NixOS.
Without systemd, prepare the directory with `install -d -m 700 -o eselsohr -g eselsohr /var/lib/eselsohr-backup`, and run `eselsohr-v2 backup-all /var/lib/eselsohr-backup` every day as the user and with the variables of the server.

Every installation needs its own directory.
If it is on another disk or a network drive, use one below the mount point, so that the command fails while it isn’t mounted, and a file system with permissions, so that other users can’t read the backups.

Each backup is an SQLite database with a name like `COLLECTION.2026-12-25T20-14-01Z.sqlite`, where `COLLECTION` is the name of the collection and the rest its time in UTC.
It is deleted once the next one is older than 30 days, so you can go back this far, and an existing collection always keeps its newest backup.
The directory therefore needs about 30 times the space of the collections.
The option `services.eselsohr.backup.days`, or `--days` in front of the directory, changes this number, but a lower one takes effect over several runs, because each deletes at most two backups of a collection.

If a collection has no new backup, for example because it is damaged, the command keeps the old ones, names the collection, and ends with a failing status, which `systemctl status eselsohr-backup` shows on NixOS and with the service file.
Once the owner deletes a collection, its last backup is deleted 30 days later, while its file stays until a [cleanup](#removing-deleted-collections).
If you remove or move a collection yourself, do the same with its backups, or the command fails.
If a collection lost its file in another way, restore its newest backup.
If you end the daily backups, delete the stored ones yourself.

These commands write a backup of a single collection to standard output:

* on NixOS, as root: `eselsohr-backup COLLECTION`
* with the container: `docker exec eselsohr eselsohr-v2 backup COLLECTION`
* with the executable, as the user and with the variables of the server: `eselsohr-v2 backup COLLECTION`

If you send it through a pipe, for example to encrypt it, use Bash with `set -o pipefail`, or a failed backup counts as a success.
Don’t copy the files in the directory `collections` while Eselsohr runs, because a copy that is made during a write can be damaged.
For a moment, each backup needs as much memory as the file of the collection, and as much space beside it, or beside the stored backups.

Whoever can read a backup can read all articles in it, but it contains only the hashes, names, and permissions of the links.
Save the directory with the backups to another machine, in case this one is lost or somebody takes it over.
Deleted articles, deleted collections, and revoked links stay in earlier backups and come back when one is restored, so delete these copies and single backups after 30 days too.

### Restoring a backup

A restore checks a backup and then puts it in the place of the collection.
Eselsohr has to be stopped for this, which pauses all collections, and so has everything else that uses the directory `collections`, because a program that still has the previous file open could damage the new one.

If the [owner link was replaced](#replacing-the-owner-link) since the backup, for example because it was stolen, replace it again before the last of the following commands, with Docker by `offline reset-owner COLLECTION`.

On NixOS, run these commands as root, where `BACKUP` is the file of the backup and `PREVIOUS` a new one for the present collection:

```shell
umask 077
set -C
systemctl stop eselsohr
eselsohr-backup COLLECTION > PREVIOUS &&
  eselsohr-restore --replace COLLECTION < BACKUP
systemctl start eselsohr
```

With `set -C`, a repetition can’t overwrite `PREVIOUS`.
`systemctl stop` may call the socket of Eselsohr still active, but stops it too.

`docker exec` needs a running container, so with Docker, a second one with the same volume does this while the first one is stopped:

```shell
offline() {
  docker run --rm --interactive --read-only --ulimit core=1 --network none --log-driver none \
    --volumes-from eselsohr --env ESELSOHR_PUBLIC_ORIGIN=https://bookmarks.example.org eselsohr-v2 "$@"
}

umask 077
set -C
docker stop eselsohr
offline backup COLLECTION > PREVIOUS &&
  offline restore --replace COLLECTION < BACKUP
docker start eselsohr
```

The option `--log-driver none` keeps the new backup out of Docker’s log.
With the executable, use `eselsohr-v2 backup` and `eselsohr-v2 restore` in the same way, as the user and with the variables of the server.

If the backup of the present collection fails, nothing is restored.
Repeat the commands then, but instead of this backup, copy `COLLECTION.sqlite` and `COLLECTION.sqlite-journal`, if they exist, from the directory `collections` to one that only root can open.
Even a damaged file can contain articles that the backup lacks.
A failed restore leaves an intact collection as it was, unless the message says that it was restored.
An interrupted one leaves either the previous collection or the complete backup, and on NixOS or with `as_service`, it continues in the background after Ctrl+C.
Start over then, with another file as `PREVIOUS`, or run a [cleanup](#removing-deleted-collections), because the copy of the backup can remain in the directory `collections`.

A restore discards every change since the backup.
Links that were created since then stop working, and links that were revoked since then work again, so ask the owner to look through the list of links afterward.
A collection that its owner deleted comes back with its links too.

As long as the rewrite is in development, an update can change the format of the collections, and a restore then refuses earlier backups.

### Moving a collection

A backup also moves a collection to another server, where its links keep their permissions and deadlines.
If the origin changes, replace it at the start of each link.

1. Stop Eselsohr on the old server, and then back up the collection to a new file, like `PREVIOUS` above.
   A backup also succeeds while Eselsohr runs, but lacks what changes afterward.
2. If the backup succeeded, move `COLLECTION.sqlite` and, if it exists, `COLLECTION.sqlite-journal` from the directory `collections` to one that only root can open, and also the daily backups of this collection.
   Then start Eselsohr again if the old server has other collections.
3. Copy the backup to the new server, stop Eselsohr there, and restore the backup without `--replace COLLECTION`, so that it can’t replace anything.
4. Once the owner can open the collection on the new server, delete the moved files, but the backups only after 30 days.

Never let both servers have the collection, because each accepts all of its links, even those that are revoked on the other one.
If the new server already has the collection, an earlier attempt succeeded, or its copy is older and has to be replaced.
If it refuses the backup for another reason, restore it on the old server again.

### Replacing the owner link

If an owner link is lost or stolen, one of these commands replaces it while Eselsohr runs:

* on NixOS, as root: `eselsohr-reset-owner COLLECTION`
* with the container: `docker exec eselsohr eselsohr-v2 reset-owner COLLECTION`
* with the executable, as the user and with the variables of the server: `eselsohr-v2 reset-owner COLLECTION`

First make sure that the request comes from the owner, by other means than a link, because every link contains the name of the collection.
So note whose it is when you create a collection.

The command ends every previous link to the collection, also the shared ones, and prints a new owner URL.
Only restoring an earlier backup brings the previous links back, also a stolen one.

After Ctrl+C, the command can continue in the background, so wait half a minute before you run it again.

### Removing deleted collections

When an owner deletes a collection, its file stays as large as before, but without the articles and links.
A command removes such files while Eselsohr is stopped, on NixOS as root:

```shell
systemctl stop eselsohr
eselsohr-cleanup
systemctl start eselsohr
```

With Docker, a second container does this while the first one is stopped:

```shell
docker stop eselsohr
docker run --rm --read-only --ulimit core=1 --network none --log-driver none \
  --volumes-from eselsohr --mount type=bind,source=/var/backups/eselsohr,target=/backups,readonly \
  --env ESELSOHR_PUBLIC_ORIGIN=https://bookmarks.example.org eselsohr-v2 cleanup --backups /backups
docker start eselsohr
```

With the executable, use `eselsohr-v2 cleanup --backups /var/lib/eselsohr-backup` in the same way, as the user and with the variables of the server.

A file stays until the last backup of its collection is gone, by default 30 days after the deletion, so run the command again then.
Outside NixOS, `--backups` names the directory that `backup-all` writes to.
With another one, or without the option, `backup-all` fails afterward until you delete the backups of the removed collections yourself.
If you store no backups, leave out `--backups`, and with Docker also `--mount`.

The command prints which files it removed or kept.
If it can’t check a collection, for example because it is damaged, it keeps the file, names the collection, and ends with a failing status.

### Exporting the articles

These commands write all articles of a collection to a file that browsers and bookmark managers can import, also while Eselsohr runs:

* on NixOS, as root: `eselsohr-export COLLECTION > bookmarks.html`
* with the container: `docker exec eselsohr eselsohr-v2 export COLLECTION > bookmarks.html`
* with the executable, as the user and with the variables of the server: `eselsohr-v2 export COLLECTION > bookmarks.html`

Run `umask 077` first, so that other users of the machine can’t read the new file.
Delete the file if the command fails, because it may be incomplete.

Unread and read articles are in two folders, and Chromium ignores the tags.
The file doesn’t name the collection, so check the titles before you pass it on.

### Docker-based

Alternatively, a Docker image of the previous version is provided.
You can build and run it like so:

```shell
sudo docker build -t eselsohr .
sudo docker run -p 6979:6979 -v eselsohr-data:/data eselsohr
```

## Architecture

The app is based on the [Three Layer Cake architecture](https://www.parsonsmatt.org/2018/03/22/three_layer_haskell_cake.html).
It is similar to the [Hexagonal](https://en.wikipedia.org/wiki/Hexagonal_architecture_(software)), or [Clean](https://blog.cleancoder.com/uncle-bob/2012/08/13/the-clean-architecture.html) Architecture.
The initial code was based on the [three-layer](https://github.com/Holmusk/three-layer) project.

Eselsohr is used as a research playground for [capability-based security](https://en.wikipedia.org/wiki/Capability-based_security) in the context of web applications.

Common web applications use authentication with cookies or HTTP headers to enable identity-based authorization.
This has certain disadvantages, some of them are listed in the description of the [Waterken Server](http://waterken.sourceforge.net/web-key/).

In Eselsohr authorization works with capabilities.
A capability is a shareable, unforgeable token that references a piece of data, including the associated set of access rights.
In our case, authorized requests work with access tokens, [Base32](https://en.wikipedia.org/wiki/Base32) encoded binary data, which are transmitted either over HTTP query strings or in an HTML body.
An access token points to a `Capability`, which points to a data structure called `ObjectReference`.
They can also have some additional, optional properties like a petname, or an expiration date.
An object reference gives access to a collection or a single resource and has the associated permissions encoded within.

Object references are required for accessing the global state, like fetching an article with a specific ID.
This is enforced by authorized actions: a data type which corresponds to user actions like creating a new article, or changing an article’s title.
To obtain such an authorized action token one has to pass a object reference and in some cases the ID, on which the action will be performed, to functions which evaluate if the required permissions are set in the object reference.
This forces us to do authorization checks and we can’t forget to do them.

The application tries to incorporate the [Principle of Least Privilege](https://en.wikipedia.org/wiki/Principle_of_least_privilege) wherever it can.
Instead of using one single data storage for everything, each article collection is stored as a separate resource in the system.
In theory, if Eselsohr would have a vulnerability like a SQL Injection, an attacker could only access their own data, because they do not have a reference to the other resources.
Because access tokens are encoded binary data that point to an ID of a resource and the ID of a capability they work across multiple server instances, as long as the server has access to that resource.

Eselsohr is written in the programming language [Haskell](https://en.wikipedia.org/wiki/Haskell_(programming_language)).
Although it’s never explicitly called one, Haskell is a great language to implement capability-based techniques, as functions are pure and data has to be explicitly passed as arguments to other functions and global state is rarely used.
Side-effects in Haskell are explicit and are normally done within the IO data type.
But IO alone means that any side-effect can happen.
Eselsohr uses [type classes](https://www.haskell.org/tutorial/classes.html) in a way that [represent access to certain IO actions](https://chrispenner.ca/posts/monadio-considered-harmful).
A function that wants to e.g. scrap a website, needs to have the `MonadScraper` constraint in its signature.
All side-effects are therefore explicit and only effects that are wrapped this way can be used.
