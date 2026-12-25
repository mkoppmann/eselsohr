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

Eselsohr listens on `127.0.0.1:6979` and leaves TLS to a reverse proxy, which the module doesn’t configure.
This proxy has to speak HTTP/1.1 to Eselsohr.
It must not log the paths of requests, because whoever knows the path of a page has access to it, and must not compress the pages, because their length could reveal parts of this path.
The remaining options are described in [nix/module.nix](nix/module.nix).

### Container image

For other Linux servers, the flake builds a container image with the rewrite in `v2/`.
`nix build` has to run on Linux with the same architecture, but the archive that it writes can be copied to a server without Nix.
These commands start the image with Docker:

```shell
nix build .#image
docker load --input result
docker network create eselsohr
docker run --detach --name eselsohr --restart unless-stopped --read-only --ulimit core=0 \
  --network eselsohr --publish 127.0.0.1:6979:6979 --volume eselsohr:/data \
  --env ESELSOHR_PUBLIC_ORIGIN=https://bookmarks.example.org eselsohr-v2
docker exec eselsohr eselsohr-v2 create-collection
```

The last command creates a collection and prints its name and its owner URL, which can’t be shown again.
`docker run` can also create one, but writes this URL to the log of its container.

The reverse proxy needs the same settings as on NixOS.
To try Eselsohr without one, use `http://127.0.0.1:6979` as the origin.
Keep the address in `--publish`, because Docker otherwise opens the port to the network, even if a firewall such as ufw blocks it.
Before version 28, Docker lets neighbors in the same network reach it anyway.
The container has a Docker network of its own, because the others in the default one could read the requests.

The image isn’t in any registry, so an update, also of its C libraries and certificates, means to build and load it again, and then to replace the container.
The collections stay in the volume `eselsohr`.
To use the directory `/srv/eselsohr` instead, prepare it with `install -d -m 700 -o 65532 -g 65532 /srv/eselsohr /srv/eselsohr/collections`.

### Executable

Without NixOS and without a container, build the executable with GHC 9.12.5, Cabal, and the headers of GMP and zlib:

```shell
cabal update
cabal install --project-file=cabal-v2.project --install-method=copy --overwrite-policy=always --installdir=. exe:eselsohr-v2
```

As root, install it, and prepare the data directory for the user of your service, here `eselsohr`:

```shell
install -m 755 eselsohr-v2 /usr/local/bin/
install -d -m 700 -o eselsohr -g eselsohr /srv/eselsohr /srv/eselsohr/collections
```

As this user, create a collection, whose owner URL can’t be shown again, and start the server:

```shell
export ESELSOHR_DATA_DIR=/srv/eselsohr
export ESELSOHR_PUBLIC_ORIGIN=https://bookmarks.example.org
eselsohr-v2 create-collection
eselsohr-v2 serve
```

These variables configure the server and all commands:

* `ESELSOHR_DATA_DIR` (required): the data directory.
* `ESELSOHR_PUBLIC_ORIGIN` (required): the origin of all links, with `https` unless its host is a loopback one.
* `ESELSOHR_LISTEN`: the host and port of the server, `127.0.0.1:6979` by default, or the absolute path of a Unix socket.
* `ESELSOHR_COLLECTION_QUOTA`: the number of articles at which a collection is full, `5000` by default.

Any other variable that starts with `ESELSOHR_` is an error, because it is probably misspelled.

Every user of the machine can connect to a port, but only the user and the group of a Unix socket can connect to it.
Put the socket into its own directory, which belongs to the user and the group of the server and has the mode `750`, and add the user of the reverse proxy to this group.

On Linux, the executable needs GMP, zlib, and a glibc at least as new as the one it was built with.
The reverse proxy needs the same settings as on NixOS.
Run only one server for each data directory, and disable core dumps, because they contain the paths of pages.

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

The rewrite in `v2/` can back up a collection while it is in use.
The backup is an SQLite database, which one of these commands writes to standard output:

* on NixOS, as root: `eselsohr-backup COLLECTION`
* with the container: `docker exec eselsohr eselsohr-v2 backup COLLECTION`
* with the executable, as the user and with the variables of the server: `eselsohr-v2 backup COLLECTION`

`COLLECTION` is the name of a file in the directory `collections`, without `.sqlite`.
Don’t copy this file itself while Eselsohr runs, because a copy that is made during a write can be damaged.

On NixOS, root can back up all collections with this script:

```shell
#!/bin/sh
set -eu
collections=/var/lib/eselsohr/collections
backup() { eselsohr-backup "$1"; }
target=/var/backups/eselsohr

umask 077
mkdir -p "$target"
rm -f "$target"/new.* # from an interrupted run
failed=0
for file in "$collections"/*.sqlite; do
  # Eselsohr can write to this directory, so the names could contain anything.
  collection=$(basename "$file" .sqlite | tr -cd '0-9a-f-')
  new=$(mktemp "$target/new.XXXXXX")
  if backup "$collection" > "$new"; then
    sync "$new"
    mv "$new" "$target/$collection.sqlite"
  else
    echo "There is no new backup of $collection." >&2
    rm "$new"
    failed=1
  fi
done
exit "$failed"
```

With the container, run it as root too, because it looks for the files in the volume, and replace the lines of `collections` and `backup`:

```shell
collections=$(docker volume inspect --format '{{.Mountpoint}}' eselsohr)/collections
backup() { docker exec eselsohr eselsohr-v2 backup "$1"; }
```

If the container uses the directory `/srv/eselsohr` instead of a volume, the files are in `/srv/eselsohr/collections`.

A backup that fails leaves the previous one in place, and the script ends with a failing status.
This happens with a damaged collection, and also with one that its owner deleted, whose file no command removes yet.

With the executable, schedule this command every day, as the user and with the variables of the server, who has to own the existing directory:

```shell
eselsohr-v2 backup-all /var/backups/eselsohr
```

It gives each backup a new name with its time, and deletes it once the next one of this collection is older than 30 days, or than another number of days after the option `--days`.
Only two old backups of each collection are deleted in a run, because the clock could be wrong, so a lower number takes effect over several runs.
A collection that has no new backup keeps the old ones, and the command names it and ends with a failing status.
Once the owner deletes a collection, its last backup goes 30 days later, but if you remove or move a collection yourself, you also have to delete its backups.
If the directory is on another disk, use one below its mount point, so that the command fails while the disk is missing.

If you send a backup through a pipe, for example to encrypt it, use Bash with `set -o pipefail`, or the script takes a failed one for a success.
For a moment, each backup needs as much memory, and as much space in the data directory, as the file of the collection.

Whoever can read a backup can read all articles in it, so only root has access to those of the script.
It doesn’t contain the links to the collection, only their hashes, names, and permissions.
The script keeps the latest backup of each collection, and a backup program can save this directory to go back further.
Deleted articles, deleted collections, and revoked links stay in earlier backups and come back when one is restored.
With the script, delete every backup after 30 days, also the last one of a deleted or moved collection.

### Restoring a backup

A restore checks a backup and then puts it in the place of the collection.
Eselsohr has to be stopped for this, which pauses all collections, and so has everything else that uses the directory `collections`, because a program that still has the previous file open could damage the new one.

On NixOS, run these commands as root, where `PREVIOUS` is a new file for a backup of the present collection:

```shell
umask 077
systemctl stop eselsohr
eselsohr-backup COLLECTION > PREVIOUS &&
  eselsohr-restore --replace COLLECTION < BACKUP
systemctl start eselsohr
```

`docker exec` needs a running container, so with Docker, a second one with the same volume does this while the first one is stopped:

```shell
offline() {
  docker run --rm --interactive --read-only --ulimit core=0 --network none --log-driver none \
    --volumes-from eselsohr --env ESELSOHR_PUBLIC_ORIGIN=https://bookmarks.example.org eselsohr-v2 "$@"
}

umask 077
docker stop eselsohr
offline backup COLLECTION > PREVIOUS &&
  offline restore --replace COLLECTION < BACKUP
docker start eselsohr
```

The option `--log-driver none` keeps the new backup out of Docker’s log.
With the executable, use `eselsohr-v2 backup` and `eselsohr-v2 restore` in the same way, as the user and with the variables of the server.

If the present collection is damaged, deleted, or missing, its backup fails, and the restore has to run alone.
A failed restore leaves the collection as it was, unless the message says that it was restored.
An interrupted one leaves either the previous collection or the complete backup, and on NixOS, it continues in the background after Ctrl+C.
Start over then, with another file as `PREVIOUS`.

A restore discards every change since the backup.
Links that were created since then stop working, and links that were revoked since then work again, so ask the owner to look through the list of links afterward.
If the [owner link was replaced](#replacing-the-owner-link) since then, replace it again before you start Eselsohr, with Docker by `offline reset-owner COLLECTION`.
A collection that its owner deleted comes back with its links too.

As long as the rewrite is in development, an update can change the format of the collections, and a restore then refuses earlier backups.

### Moving a collection

A backup also moves a collection to another server, where its links keep their permissions and deadlines.
If the origin changes, replace it at the start of each link.

1. Stop Eselsohr on the old server, and then back up the collection to a new file, like `PREVIOUS` above.
   A backup also succeeds while Eselsohr runs, but lacks what changes afterward.
2. If the backup succeeded, move `COLLECTION.sqlite` and, if it exists, `COLLECTION.sqlite-journal` from the directory `collections` to one that only root can open.
   Then start Eselsohr again if the old server has other collections.
3. Copy the backup to the new server, stop Eselsohr there, and restore the backup without `--replace COLLECTION`, so that it can’t replace anything.
4. Once the owner can open the collection on the new server, delete the moved files, and after 30 days the backups on the old server.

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
