# Operating Eselsohr

## Reverse proxy

On NixOS, the module configures nginx or Caddy as a reverse proxy, and other servers can use one of the following files.
Whoever knows the path of a page has access to it, so neither proxy logs these paths, except at the level DEBUG and for malformed requests, which it can’t assign to a website.

If strangers can reach the server, choose nginx, because Caddy doesn’t limit clients.
nginx answers with the status 429 if a client sends more than five requests per second for a while, or more than 50 at once, and counts IPv6 addresses with the same first 64 bits as one client.

Run the commands below as root in a clone of this repository or in the directory of the release, where `HOST` is the host of the public origin.
With the container, without systemd, or if the service uses a port instead of its socket, first write the address of the port or the path of the socket into the file, as a comment there shows.
Without systemd, replace each `systemctl` by the command of your init system, such as `service nginx reload`.

### nginx

Get a certificate first, for example with `certbot certonly --nginx -d HOST`.
Don’t leave out `certonly`, because certbot otherwise changes the configuration, and nginx then logs paths.
On Debian and Ubuntu, these commands then install [eselsohr.conf](../contrib/nginx/eselsohr.conf), which expects the certificate where certbot stores it:

```shell
usermod --append --groups eselsohr www-data  # not with the container
sed 's/bookmarks.example.org/HOST/' contrib/nginx/eselsohr.conf > /etc/nginx/conf.d/eselsohr.conf
systemctl reload nginx
```

If nginx answers with the status 502, check this group and the address in the file, because no log names the cause.

### Caddy

Caddy gets the certificate itself, and thereby accepts the terms of the certificate authority.
It needs at least version 2.8, which [its own packages](https://caddyserver.com/docs/install) contain, but not those of Debian 13 and Ubuntu 24.04.
If it already serves other websites, add each block of this [Caddyfile](../contrib/caddy/Caddyfile) to its configuration by hand.
Without the settings of the first block, Caddy logs paths, and every user of the server can change its configuration.
If it serves no others, these commands replace its configuration:

```shell
usermod --append --groups eselsohr caddy  # not with the container
sed 's/bookmarks.example.org/HOST/' contrib/caddy/Caddyfile > /etc/caddy/Caddyfile
systemctl restart caddy
```

### Other proxies

Any other proxy has to:

* belong to the group `eselsohr` if it connects to the Unix socket
* offer HTTPS with [HSTS](https://en.wikipedia.org/wiki/HTTP_Strict_Transport_Security), and speak HTTP/1.1 to Eselsohr
* log no paths, queries, or `Location` headers, also not in messages about failed requests, and write no page to a temporary file
* leave the pages uncompressed, because their length could reveal parts of the path
* reject forms of more than 160 KiB, and connect to Eselsohr only once it has received the whole form, whose `Content-Length` it passes on
* read a page without waiting for the browser, because Eselsohr ends slow connections
* limit the requests of each client if strangers can reach the server

## Titles of articles

If an article is added without a title, Eselsohr fetches its page and takes the title from there, or uses the URL if it finds none.
This needs outgoing connections to the ports 80 and 443, DNS, and the certificates of trusted authorities, which the container image already contains.
Eselsohr reads those of the system at its start, or instead those that `SSL_CERT_FILE` or `SSL_CERT_DIR` names.
Without any, it says so, and every new article needs a title.

If the server can’t resolve the host of its public origin, it can’t tell which addresses are its own, so it fetches no title, and reports this once.

Eselsohr never connects to a private address, but takes a host in your network with a public address for a website.
Behind NAT, as in a container, this also applies to public addresses of the server to which the public origin doesn’t lead.
If they offer something that isn’t public, block the connections to them with a firewall.

## Running commands

The following sections only name the command itself, such as `backup COLLECTION`, where `COLLECTION` is the name that `create-collection` printed.
How to run it depends on the installation:

* on NixOS, as root: `eselsohr-backup COLLECTION`, and the others in the same way
* with the container: `docker exec eselsohr eselsohr backup COLLECTION`
* with the executable, as root: `as_service eselsohr backup COLLECTION`, with the function from the [installation](installing.md#executable) with or without systemd

Only `backup-all` runs in another way, see [Backups](#backups).

Each collection is a file in the directory `collections` below the data directory, which is:

* on NixOS and with the service for systemd: `/var/lib/eselsohr`
* with the container: the path that `docker volume inspect --format '{{.Mountpoint}}' eselsohr` prints, or the directory that you use instead of the volume
* without systemd: the value of `ESELSOHR_DATA_DIR`

`docker exec` needs a running container.
While it is stopped, this function, which each new shell needs, runs a command in a second one with the same volume, as in `offline backup COLLECTION`:

```shell
offline() {
  docker run --rm $([ -t 0 ] || echo --interactive) --read-only --ulimit core=1 --network none --log-driver none \
    --volumes-from eselsohr --mount type=bind,source=/var/backups/eselsohr,target=/backups,readonly \
    --env ESELSOHR_PUBLIC_ORIGIN=https://bookmarks.example.org eselsohr "$@"
}
```

Replace the origin, and also `source` if the [backups](#backups) are in another directory.
If you store none, leave out `--mount` with its value.
The option `--log-driver none` keeps backups and owner links out of Docker’s log.

## Backups

`backup-all` backs up all collections, also while Eselsohr runs, and deletes old backups.
Let it run every day:

* On NixOS, `services.eselsohr.backup.enable = true` does this with the service `eselsohr-backup`, which stores the backups in `/var/lib/eselsohr-backup`.
* With the service for systemd, `systemctl enable --now eselsohr-backup.timer` does the same.
* With the container, prepare a directory with `install -d -m 700 -o 65532 -g 65532 /var/backups/eselsohr`, and let root run this command, for example by an executable script in `/etc/cron.daily`, whose name must not contain a dot:

  ```shell
  docker run --rm --read-only --ulimit core=1 --network none --log-driver none \
    --volumes-from eselsohr --volume /var/backups/eselsohr:/backups \
    --env ESELSOHR_PUBLIC_ORIGIN=https://bookmarks.example.org eselsohr backup-all /backups
  ```

* Without systemd, prepare one with `install -d -m 700 -o eselsohr -g eselsohr /var/lib/eselsohr-backup`, and let root run `as_service /usr/local/bin/eselsohr backup-all /var/lib/eselsohr-backup`.
  An executable script in `/etc/cron.daily`, whose name must not contain a dot, also has to define this [function](installing.md#executable).

Every installation needs its own directory.
If it is on another disk or a network drive, use one below the mount point, so that the command fails while it isn’t mounted, and a file system with permissions, so that other users can’t read the backups.

Each backup is an SQLite database named `COLLECTION.TIME.sqlite`, with its time in UTC.
It is deleted once a newer one is older than 30 days, so you can go back this far, and an existing collection always keeps its newest backup.
The directory therefore needs about 30 times the space of the collections.
The option `services.eselsohr.backup.days`, or `--days` in front of the directory, changes this number, but a lower one takes effect over several runs, because each deletes at most two backups of a collection.

If a collection has no new backup, for example because it is damaged, the command keeps the old ones, names the collection, and ends with a failing status, which `systemctl status eselsohr-backup` shows on NixOS and with the service file.
If you remove or move a collection yourself, do the same with its backups, or the command fails.
If a collection lost its file in another way, restore its newest backup.

Once the owner deletes a collection, its last backup is deleted 30 days later, while its file stays until a [cleanup](#removing-deleted-collections).
If you end the daily backups, delete the stored ones yourself.

The [command](#running-commands) `backup COLLECTION` writes a backup of a single collection to standard output.
If you store it in a file, use `umask 077` as [below](#restoring-a-backup), so that other users of the machine can’t read it.
If you send it through a pipe, for example to encrypt it, use Bash with `set -o pipefail`, or a failed backup counts as a success.
Don’t copy the files in the directory `collections` while Eselsohr runs, because a copy that is made during a write can be damaged.
For a moment, each backup needs as much memory as the file of the collection, and as much space beside it, or beside the stored backups.

Whoever can read a backup can read all articles in it, and the names, permissions, and limits of the links, but can’t use these links on the server.
Save the directory with the backups to another machine, in case this one is lost or somebody takes it over.
Deleted articles, deleted collections, and revoked links stay in earlier backups and come back when one is restored, so delete these copies and single backups after 30 days too.

## Restoring a backup

A restore discards every change since the backup.
Links that were created since then stop working, and links that were revoked since then work again.
A one-time link that was opened since then is unopened again, so its new address stops working, and whoever has the sent one can open it.
A link that can add only a limited number of articles gets back the additions that it has used since then.
So ask the owner to look through the list of links afterward and to revoke those that should no longer work.
The list can’t show that a one-time link was opened after the backup, so the owner should also revoke each one that it calls unopened and create another, unless nobody can have opened it.
A collection that its owner deleted comes back with its links too.
If the [owner link was replaced](#replacing-the-owner-link) since the backup, for example because it was stolen, replace it again before you start Eselsohr, with Docker by `offline reset-owner COLLECTION`.

The following commands stop Eselsohr, which pauses all collections.
Also stop everything else that uses the directory `collections`, because a program that still has the previous file open could damage the new one.

On NixOS, run these commands as root, where `BACKUP` is the file of the backup and `PREVIOUS` a new one for the present collection, which a repetition can’t overwrite because of `set -C`:

```shell
systemctl stop eselsohr
(umask 077; set -C; eselsohr-backup COLLECTION > PREVIOUS) &&
  eselsohr-restore --replace COLLECTION < BACKUP
systemctl start eselsohr
```

`systemctl stop` may call the socket of Eselsohr still active, but stops it too.
With Docker, use the function [`offline`](#running-commands), without `--mount` if you store no backups:

```shell
docker stop eselsohr
(umask 077; set -C; offline backup COLLECTION > PREVIOUS) &&
  offline restore --replace COLLECTION < BACKUP
docker start eselsohr
```

With the executable, write `as_service eselsohr backup` instead of `eselsohr-backup`, and `as_service eselsohr restore` instead of `eselsohr-restore`.
Without systemd, stop and start the server yourself.

If the backup of the present collection fails, nothing is restored.
Repeat the commands then, but instead of this backup, copy `COLLECTION.sqlite` and `COLLECTION.sqlite-journal`, if they exist, from the directory `collections` to one that only root can open.
Even a damaged file can contain articles that the backup lacks.

A failed restore leaves an intact collection as it was, unless the message says that it was restored.
An interrupted one leaves either the previous collection or the complete backup, and can continue in the background after Ctrl+C.
After an interruption, start over with another file as `PREVIOUS`, or run a [cleanup](#removing-deleted-collections), because the copy of the backup can remain in the directory `collections`.

A restore refuses the backups of a version whose collections have [another format](#updating-eselsohr).

## Updating Eselsohr

An update also brings fixes of the libraries that Eselsohr contains, and new certificates for the container, which nothing else updates.
An [executable](installing.md#executable) without Nix uses libraries of the system, such as SQLite, so after an update of them, run `systemctl restart eselsohr`.

1. Back up all collections with `systemctl start eselsohr-backup`.
   On NixOS, this service only exists with `backup.enable`.
   With the container or without systemd, use the command for the daily [backups](#backups) instead.
   Continue only if the backup succeeds.
2. Install the new version as described below.
   If you installed a file for [nginx or Caddy](#reverse-proxy), compare it with the new one.
3. Open a collection, and repeat the backup, with which the new version checks the format of all collections.
   If one of them fails, look for the reason in the output of the command or in the messages of Eselsohr, which `journalctl --unit 'eselsohr*'` or `docker logs eselsohr` shows, or go back to the previous version.

An update can change the format of the collections without converting them.
The second backup then says that their tables differ, and only the previous version can use them, so go back to it, for example to [export](#exporting-the-articles) the articles.

After going back, the previous version opens the present collections with all their changes.
Only if it can’t open one anymore, [restore](#restoring-a-backup) the first backup, which discards the changes since then and lets revoked links work again.

### NixOS

Keep the present `flake.lock` for the way back, for example in Git, and run these commands in the directory of your configuration, here for the server `server`:

```shell
nix flake update eselsohr
nixos-rebuild switch --flake .#server
```

Without the name, the first one updates all inputs, also Eselsohr, so make a backup before that too.
To go back, restore the previous `flake.lock`, and repeat the second one.

### Container

Build and load the image as for the [installation](installing.md#container-image).
These commands then stop the container and keep it for the way back:

```shell
docker rename eselsohr eselsohr-previous &&
  docker stop eselsohr-previous
```

Start a new container with the `docker run` of the installation and the same options as before, but with `--volumes-from eselsohr-previous` instead of each `--volume`, so that it uses the same collections.

These commands go back, and let `eselsohr:latest` name the previous image again:

```shell
docker inspect eselsohr-previous > /dev/null && {
  docker stop eselsohr
  docker rm eselsohr
  docker rename eselsohr-previous eselsohr
}
docker tag "$(docker inspect --format '{{.Image}}' eselsohr)" eselsohr:latest
docker start eselsohr
```

Before the next update, remove the previous container with `docker rm eselsohr-previous`, and then its image with `docker image prune`.

### Executable

Download or build the new version as for the [installation](installing.md#executable), but in another directory than the previous one, which you keep.
With systemd, root runs these commands in the new directory instead of those of the installation, or in the previous one to go back:

```shell
install -m 755 eselsohr /usr/local/bin/ &&
  install -m 644 contrib/systemd/eselsohr* /etc/systemd/system/ &&
  systemctl daemon-reload &&
  systemctl restart eselsohr
```

Without systemd, only the first one is necessary, and you restart the server yourself.

## Moving a collection

A backup also moves a collection to another server, where its links keep their permissions and deadlines.
If the origin changes, replace it at the start of each link.

1. Stop Eselsohr on the old server, and then back up the collection with the same command as for `PREVIOUS` above.
   A backup also succeeds while Eselsohr runs, but lacks what changes afterward.
2. If the backup succeeded, move `COLLECTION.sqlite` and, if it exists, `COLLECTION.sqlite-journal` from the directory `collections` to one that only root can open, and also the daily backups of this collection.
   Then start Eselsohr again if the old server has other collections.
3. Copy the backup to the new server, stop Eselsohr there, and restore the backup without `--replace COLLECTION`, so that it can’t replace anything.
4. Once the owner can open the collection on the new server, delete the moved files, but the backups only after 30 days.

Never let both servers have the collection, because each accepts all of its links, even those that are revoked or were opened on the other one.
If the new server already has the collection, an earlier attempt succeeded, or its copy is older and has to be replaced.
If it refuses the backup for another reason, restore it on the old server again.

## Replacing the owner link

If an owner link is lost or stolen, the [command](#running-commands) `reset-owner COLLECTION` replaces it while Eselsohr runs.
It ends every previous link to the collection, also the shared ones, and prints a new owner link.

First make sure that the request comes from the owner, by other means than a link, because every link contains the name of the collection, encoded in Base64.
[Restoring](#restoring-a-backup) an earlier backup brings the previous links back, also a stolen one.
After Ctrl+C, the command can continue in the background, so wait half a minute before you run it again.

## Removing deleted collections

When an owner deletes a collection, its file stays as large as before, but without the articles and links.
`cleanup` removes such files while Eselsohr is stopped, on NixOS as root:

```shell
systemctl stop eselsohr
eselsohr-cleanup
systemctl start eselsohr
```

In the other installations, `--backups` names the directory that `backup-all` writes to.
Leave out this option with its value only if you have never run `backup-all`, not even before an update.
If you leave it out or name another directory although there are backups, `backup-all` fails afterward until you delete those of the removed collections yourself.

With Docker, use the function [`offline`](#running-commands), and if there are no backups, leave out its `--mount`, and `--backups /backups` below:

```shell
docker stop eselsohr
offline cleanup --backups /backups
docker start eselsohr
```

With the executable, write `as_service eselsohr cleanup --backups /var/lib/eselsohr-backup` instead of `eselsohr-cleanup`.
Without systemd, stop and start the server yourself.

The command prints which files it removed or kept.
A file stays until the last backup of its collection is gone, by default 30 days after the deletion, so run the command again then.
If it can’t check a collection, for example because it is damaged, it keeps the file, names the collection, and ends with a failing status.

## Exporting the articles

The [command](#running-commands) `export`, for example `(umask 077; eselsohr-export COLLECTION > bookmarks.html)` on NixOS, writes all articles of a collection to a file that browsers and bookmark managers can import, also while Eselsohr runs.
With `umask 077`, other users of the machine can’t read the file.
Delete it if the command fails, because it may be incomplete.

Unread and read articles are in two folders, and Chromium ignores the tags.
The file doesn’t name the collection, so check the titles before you pass it on.
