# Design

## Context

The [README](https://github.com/mkoppmann/eselsohr/blob/0ea57063ffea77251e83331b81a1fe87cf4294f0/README.md) of version 1 says Eselsohr is distributed as a single binary without other dependencies, yet it also requires a static resources directory, and its [Dockerfile](https://github.com/mkoppmann/eselsohr/blob/0ea57063ffea77251e83331b81a1fe87cf4294f0/Dockerfile) copies shared libraries next to the executable.
Its [server](https://github.com/mkoppmann/eselsohr/blob/0ea57063ffea77251e83331b81a1fe87cf4294f0/src/Lib/Ui/Server.hs) trusts a forwarded client-IP header without a configured trusted-proxy boundary.
Its [configuration](https://github.com/mkoppmann/eselsohr/blob/0ea57063ffea77251e83331b81a1fe87cf4294f0/src/Config.hs) silently falls back for several malformed values, clears the entire process environment, and confuses file and directory paths.

Eselsohr 2 already avoids most of this:

- The [NixOS module](../../../nix/module.nix) and the [container image](../../../nix/image.nix) run it as an unprivileged user with one writable directory, and tests check their restrictions; see the design of [add-nix-flake](../archive/2026-12-26-add-nix-flake/design.md).
- [Backups and restores](../archive/2026-12-26-add-offline-maintenance/design.md) have commands and a guide for both.
- Its [configuration](../../specs/runtime-configuration/spec.md) consists of four environment variables, and a malformed value stops the start.
- Links start with the configured public origin, plain HTTP is only accepted for loopback hosts, and no forwarded header is trusted; see the [web interface](../../specs/web-interface/spec.md).
- The pages contain their stylesheet, so there is no directory for static files.

## Goals / Non-Goals

**Goals:**

- A server that an operator can configure, start, stop, and update without surprises.
- Documentation whose commands and configuration files are the ones that tests ran.

**Non-Goals:**

- A static or dependency-free binary.
- Protection against the operator, root, or other processes of the same user.

## Decisions

### Three ways to run on a server

NixOS uses the module, and other Linux servers use the container image, or a binary with a service file for systemd.
Everyone else can build the executable with Cabal, and the README names the variables, directories, and libraries that it needs.
The [script for FreeBSD](https://github.com/mkoppmann/eselsohr/blob/0ea57063ffea77251e83331b81a1fe87cf4294f0/contrib/freebsd/rc.d/eselsohr) of version 1 gets no successor, because nobody could test it.

The service file is the only place for the restrictions of the service.
The NixOS module reads them from this file for the service, its commands, and the daily backup, and sets only the paths of programs and the variables itself, so both can’t drift apart, and an operator without Nix gets a file with comments.
A file generated from the module was rejected, because only someone with Nix could change it, and two files with a test that compares them, because they would say everything twice.

Outside of NixOS, an operator sets the variables in `/etc/eselsohr.conf`, which the service and the daily backup read, and so does a function in the README that runs the commands.
A drop-in for the unit wouldn’t reach the commands.
The backup and this function don’t repeat the restrictions, because no request reaches them.
The function only keeps the stored backups from changes, since the commands act on files that the service wrote.
The backup is a timer, because a small server often has no cron, and because systemd shows a failed one.

The test installs the files with the commands of the README on the runner of the workflow, which is an Ubuntu server with systemd that is thrown away afterward.
NixOS in a virtual machine wouldn’t show whether these commands work, because it has no writable directory for units and other paths for programs.

### Binaries for a version

A workflow builds the executable for a tag such as `v2.0.0`, and attaches one archive with it, the files for systemd and the reverse proxies, and the licenses of all libraries to the draft of a GitHub release.
Before that, it installs this archive with the commands of the README, which are the same as for an executable that the operator built, because the archive has the layout of the repository.
The author raises the version, sets the tag, tries the draft, which nobody else sees, and publishes it.
Without a tag, it only builds and tests, for a pull request that changes the workflow, these files, or the libraries, and whenever someone starts it.
Only the job that creates the draft may write to the repository, and it runs no code of the project.
The build uses no cache, since every other workflow on the default branch could change the binary through it, and therefore takes longer.

The binary comes from the runner of `gate`, so it needs the glibc of Ubuntu 24.04 or a later one, which Debian has since version 13.
A fix in one of its Haskell libraries or in SQLite needs a new version, while the C libraries come from the system.

| Alternative | Why not |
| --- | --- |
| A static executable | It needs another C library, which resolves names differently and with which nothing else is tested. |
| The package of the flake | It looks for its libraries in the Nix store. |
| An older glibc, or ARM | The container image runs there, and nobody has asked for more yet. |
| Artifacts of the workflow without a release | They need a GitHub account and expire. |

### Variables only for what differs between servers

Environment variables stay the only mechanism, because systemd, NixOS, and containers can all set them without a file format of our own.
A setting becomes a variable if the right value depends on the server, like the directory, the listener, the origin, and the quota.
Limits that follow from the code, such as those of links, fetches, and requests, stay constants, since an operator couldn’t choose a better value without reading it.

A variable whose name starts with `ESELSOHR_` and that Eselsohr doesn’t know stops the start, for the server and for every command.
Otherwise, a misspelled `ESELSOHR_COLLECTION_QUOTA` would leave the default in place.
A warning was rejected, because nobody reads the log of a service that runs.
The cost is that Kubernetes sets such variables itself for a service named `eselsohr`, which its option `enableServiceLinks` turns off.

The executable passes only the variables with this prefix to the configuration, so that this code never sees the rest of the environment.

### Unix socket

`ESELSOHR_LISTEN` also accepts an absolute path and the value `systemd`, which can’t be mistaken for `host:port`.
With a path, the server listens on a Unix socket, which only processes with access to its directory and to the socket itself can reach, while every user of a server can connect to a loopback port.

The socket gets the mode 0660, so the reverse proxy needs the group of the socket, which also comes from a directory with the setgid bit.
On NixOS, this group is `eselsohr`, whose members still can’t open the data directory.
The path consists of at most 103 visible ASCII characters, because macOS allows no longer ones, and `network` cuts every character to one byte.

The server gives the socket its mode before it listens, so nobody can connect earlier.
The umask would need no second step, but it applies to the whole process.
`bindPath` of `streaming-commons` does it the other way round, and removes any file at the path.
The `bind` of `Network.Socket` also removes files, so the server uses the one of `Network.Socket.Address`.

A server that ended leaves its socket behind.
The next one connects to it first and removes it only if the operating system refuses the connection, which it does if nobody listens.
After any other result, such as a connection, a full queue, or a path that names something else than a socket, it fails.
Two gaps remain: of two servers that start at the same moment, one can replace the socket of the other, and macOS refuses a connection to a full queue too.
A lock file would close both, but a deployment runs only one server, and macOS is only for development.

With the value `systemd`, the server takes over a socket that systemd opened, on NixOS and with the files for systemd.
The service then needs neither the address family of Unix sockets, with which it could reach other services, nor a directory in `/run`, and it can’t replace the socket to which the proxy connects.
The same socket file also works for a port.
The server doesn’t detect such a socket by itself, because it would otherwise open a port if the socket is missing by mistake.

The service still starts with the system and not with the first request, so a mistake in its configuration shows at once.
Its socket stops with it, because a request would otherwise start it again, for example during a restore.
The cost is that a restart still refuses connections for a moment.

Docker can’t pass a socket on, so containers need the path.
The executable keeps the loopback port as its default, because it needs no preparation.
Under systemd, the Unix socket is the default, also on NixOS.

### Graceful shutdown

SIGTERM and SIGINT start the same shutdown: the server stops accepting connections, closes those without a running request, and lets the others end.
After 6 seconds, it cancels what is left, waits until open transactions are rolled back and the databases closed, and then ends with the status 0.
It ends after 9 seconds in any case, for example if the disk is slow or nobody reads its messages, and SQLite then rolls back at the next access.
Fetching a title takes up to 5 seconds, so a request that isn’t stuck can end, and Docker kills a container after 10 seconds.
Warp has a limit for this time too, but it doesn’t wait for the requests that it cancels, and doesn’t notice the shutdown while it waits for a free descriptor, so the server limits the time itself and waits for them.
A connection that the server hasn’t accepted yet is rejected, like one after the shutdown.
A second signal changes nothing, because SIGKILL already exists.
If the server can’t accept connections anymore, the running requests have the same time, but it then ends with a failure, so that systemd starts it again.

Linux ignores SIGTERM for the first process of a container unless this process handles it, which `serve` then does.
The other commands keep the behavior of the runtime, which handles only SIGINT: an interrupted backup fails, and an interrupted restore leaves the previous collection or the complete backup.
The image therefore keeps SIGINT as its stop signal.

### Messages for the operator

A missing file means an invalid link, but a missing collections directory, for example after its volume was unmounted, is a fault that the operator has to know about.
If the file of a collection is missing, the server therefore looks for the lock file of the directory, which it keeps open since its start.
If the path no longer leads to this file, the storage is unavailable, with the response and the operator message that belong to it.
Every identifier without a file gets the same response.
The device and the inode of the directory itself wouldn’t be enough, because a new directory can get the numbers of a removed one.

A server that can’t resolve its own public origin fetches no titles, so every article gets its URL as a title.
One message says so, the first time this happens; a check at the start was rejected, because a server often starts before its network works.

There is no address for health checks: a page without a bearer answers with 404 from the running server, which is enough for a check from outside.

### Connections

The server handles at most 200 connections at once and accepts further ones when another ends.
Until then, they wait in the queue of the operating system.
A connection needs one descriptor, and up to three more for the database, its journal, and their directory, so 200 stay below the usual limit of 1,024, also if each uses another collection and titles are fetched.
Warp counts its connections until their sockets are closed, so the server needs no count of its own.
The wait for a free place also ends with a shutdown, since Warp doesn’t interrupt it.

A connection ends if the header of its request takes longer than about 10 seconds to arrive, or the body another 10.
It also ends if the other side takes this long to read a part of the response.
The time is longer than the one for a shutdown, so that a request can use all of the latter.

### Turns for the requests to one collection

SQLite lets one writer at a time change a collection and has no order for those who wait.
Inside the server, the operations on one collection therefore run one after another, in the order in which they get a place, and each presented bearer has only one.
An operation with a place waits for at most one operation of each other bearer, however many requests their holders send.
The others with the same bearer wait for this place, and report a busy collection after five seconds, in which the server answers about 25 requests for the slowest pages.
They keep their connections meanwhile, which requests to other collections need too.
A new request therefore reports a busy collection immediately once the operations of its bearer and those of the whole collection together reach 100.
One bearer alone can thus have 50, a quarter of all connections, and several of the same collection about half of them.
Up to four requests with one bearer always wait, so that many unknown bearers can’t turn away those of a holder.
The later operations of a request always wait too, because refusing them would waste what it has already done.
Collections don’t wait for each other.

| Alternative | Why not |
| --- | --- |
| Turns only for writes | A write also waits for the reads that started before it. |
| A longer wait for the lock of SQLite | It gives no order. |
| Several places for each bearer | They delay the other holders without making this one faster, because the operations never run at the same time. |
| A limit for the wait with a place | A revocation beside many links could fail, and the number of bearers before it already limits this wait. |
| A limit for each client in the application | It only sees the proxy, and would have to trust a header that names the client. The proxy knows its clients, so this limit belongs there. |

A bearer that isn’t accepted only takes the time to look for its grant.
The cost is that two readers of one collection no longer run in parallel, which matters less for a bookmark manager than for a public website.
Another process, such as a backup, still competes through the locks of SQLite, and an operation that waits for them keeps its turn meanwhile.
This is one more reason to run only one server for a data directory.

### Reverse proxy

The option `reverseProxy` of the NixOS module configures `"nginx"` or `"caddy"` for the host of the public origin, so an operator sets the domain once.
It is a single option, because both proxies need the same ports, and it is off by default, because the proxy can be another one or run elsewhere.
For other servers, `v2/contrib/` contains a tested configuration for each.
The module takes its settings from these files, like the restrictions from the service file, so almost every setting is in one place together with its reason.

The proxy joins the group of the socket.
The module opens no port in the firewall, and with nginx, the operator has to accept the terms of the certificate authority, because a module shouldn’t do either silently.
Caddy accepts these terms itself, which the README says.

Any proxy has to do the following:

- offer HTTPS with HSTS and speak HTTP/1.1 to Eselsohr, which speaks no HTTP/2
- read a form completely before it connects to Eselsohr, which Caddy only does with `request_buffers`, and pass on its `Content-Length`, since a chunked form receives 411
- reject a form of more than 160 KiB itself, because Eselsohr answers before such a form has arrived, and this response can get lost
- accept a page as fast as Eselsohr sends it, even if the browser reads slowly, since the connection could otherwise end before
- compress no page, also not with Brotli, because the length of a compressed page could reveal parts of its bearer; see [add-page-design](../archive/2026-12-25-add-page-design/design.md)
- write neither paths nor queries to any log: a path contains a bearer, and a query a tag or a searched text
- keep forms and pages in the memory, because a temporary file would bring their bearers to the disk
- limit the connections and requests of each client

The defaults of both proxies write paths to a log in more places than the access log of the website:

- nginx logs failed requests, and NixOS puts the redirect from HTTP into a server block of its own, which ignores the settings of the website.
- nginx writes a failed allocation to the error log even at its lowest level, and gives the file `/dev/null` to its own user when it opens its logs again, so these messages go to a socket that can’t exist.
- NixOS turns on an access log for each website of Caddy, and Caddy writes failed requests to its general log, even if the website discards its own.
- At the levels WARN and INFO, this log also contains interrupted responses, and Caddy can’t leave out only those of one website.
- A website of Caddy for `http://*.example.org` logs the redirects of a host without a website of its own for HTTP.

The module and the file therefore shorten the paths in the general log of Caddy from `/b/` on, with which every page begins, also for other websites.
An operator who changes this log has to repeat these settings, and NixOS doesn’t build a configuration without them.

Caddy offers its administration on a port, to which every user of the server can connect, for example to let Caddy log the paths.
The module and the file move it to a socket that only Caddy and root can open, unless the operator sets another address.

Three cases remain:

- At the level DEBUG, both proxies can log the paths of all websites together.
- A website of Caddy with `handle_errors` for `*.example.org` also gets the failed requests of the other hosts, and can log them.
  With such a directive for Eselsohr, Caddy would log the failed requests of all websites only at the level DEBUG.
- Both proxies can log a request that is malformed or doesn’t name the host of Eselsohr, for Caddy also one with a dot at its end.

By default, nginx writes a page to a temporary file if it doesn’t fit into 32 or 64 KiB of memory and the browser reads slowly, and also every form of more than 16 KiB.
Its buffers therefore have room for 8 MiB, like those for Caddy, which writes no such files.
The largest page that we measured has 2.4 MB.

nginx accepts five requests per second from each client, and up to 100 more in a row, but handles only 50 of them at the same time, which are a quarter of the connections that Eselsohr handles.
A page takes one request, so a browser can open 50 of them at once.
With IPv6, a customer usually gets a network of 64 bits, whose addresses therefore count as one client.

Caddy limits no clients, and `v2/OPERATING.md` says so.
The plugin [caddy-ratelimit](https://github.com/mholt/caddy-ratelimit) needs a Caddy built for it, with a hash that changes with every version, so the module would delay the updates of a program that also serves other websites.
An operator can still add it, and the limits inside of Eselsohr apply with every proxy.

### Runtime requirements

The documentation lists the libraries, certificates, and connections that the executable needs, instead of claiming that there are none.
SQLite is part of the executable under D4.
On NixOS and in the container, the package brings its libraries along.

### Updates

An update is a new version of the flake input, of the image, or of the executable with its files for systemd, and a restart.
Until somebody uses Eselsohr 2, it can change the format of collections without a migration.
The schema version stays the same then, so the server still opens such a collection, and only some requests fail.
`backup-all` compares the tables of each collection with those of its own version, so the guide runs it before the update and again afterward, instead of a command of its own for this check.

The way back uses the present collections, because a restore would discard the changes since the backup, and let revoked links work again.
Each installation therefore keeps its previous version: on NixOS through the previous lock file, with Docker in the stopped container, whose options come back with it, and otherwise in the directory of the release.

## Risks / Trade-offs

- [An unknown variable stops a server that ran before an update] → The message names the variable and those that exist.
- [The configurations of the proxies get outdated] → Tests run the files that `v2/OPERATING.md` links to.
- [A later version of a proxy logs paths in a new place] → The tests look for the bearer in all logs of the machine, and run again with every update of nixpkgs.
- [A holder of many links has places for each of them in the order of a collection] → The owner can revoke the link from which they come.
- [The time of a request tells its holder that somebody else uses the collection at this moment, and how long their operation takes] → This is accepted, because it names neither the link nor the content.
- [A rehearsal on a test deployment misses what differs on a real server] → [tasks.md](tasks.md#7-exit-review) lists what nobody has tried.
- [Restoring a backup restores revoked authority] → The guide of `add-offline-maintenance` says so.
