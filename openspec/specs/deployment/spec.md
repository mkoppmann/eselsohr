# deployment Specification

## Purpose
Defines how the server stops and shares its capacity, how a reverse proxy and a service for systemd protect it, what a release contains, and what the documentation tells operators about runtime requirements and updates.

## Requirements

### Requirement: Bounded graceful shutdown
On SIGTERM or SIGINT, the server SHALL stop accepting connections, close those without a running request, and end with a successful status within 10 seconds.
A request that ends within 6 seconds receives its response, and the server MUST cancel every other one, roll back its transaction, and close its database.
If a slow disk delays this, the server still ends in time, and SQLite rolls back once the collection is opened again.
This also holds if the server is the first process of a container.

#### Scenario: Stop with a request that is about to end
- **WHEN** the server receives SIGTERM while it answers a request that ends a second later
- **THEN** the client receives the complete response, and the server then ends with a successful status

#### Scenario: Stop with a request that doesn’t end
- **WHEN** the server receives SIGTERM while a client sends its form one byte at a time
- **THEN** the server ends within 10 seconds with a successful status, and the collection is unchanged

#### Scenario: Stop without requests
- **WHEN** the server receives SIGTERM while a client keeps a connection open without sending a request
- **THEN** the server ends within 3 seconds

#### Scenario: Stop with blocked messages
- **WHEN** the server receives SIGTERM while nobody reads its messages, so that it can’t write another one
- **THEN** the server ends within 10 seconds with a successful status

#### Scenario: Restart
- **WHEN** the server starts again after a shutdown
- **THEN** it opens the existing collections

### Requirement: Limited connections
The server SHALL handle at most 200 connections at the same time, and leave further ones waiting until another one ends.
It MUST need no more descriptors for this than the usual limit of 1,024 allows, and end a connection whose request takes longer than a fixed time to arrive.

#### Scenario: More connections than the limit
- **WHEN** clients open more connections than the server handles at once, and some of them end
- **THEN** the server answers the ones that waited, and writes no operator message

#### Scenario: Idle connections
- **WHEN** a client opens 200 connections without sending a request, and another one sends a request
- **THEN** the server ends the idle ones, and then answers this request

### Requirement: Turns for the requests to one collection
Within one server, the operations on one collection SHALL run one after another in the order in which they get a place.
A presented bearer MUST NOT have more than one place, so an operation with a place waits for at most one operation of each other bearer.
Further ones with it wait for a short, limited time, and new requests not at all if too many wait; both then report a busy collection.
Collections don’t wait for each other, and other processes are not part of this order.

#### Scenario: Requests while one link is busy
- **WHEN** the holder of one link sends requests in many parallel loops, and the holder of another link of the same collection sends one
- **THEN** the latter waits for at most one operation of the first link before each of its own, and succeeds

#### Scenario: Too many requests with one link
- **WHEN** the holder of a link sends more requests at once than may wait, or than the server can answer in this time
- **THEN** the remaining ones receive the response of a busy collection, and a request with another link still gets its turn

#### Scenario: Another collection
- **WHEN** the operations on one collection take a long time
- **THEN** requests to another collection don’t wait for them

### Requirement: Message about an unresolvable origin
When the server fetches no title because it can’t resolve the host of its public origin, it SHALL write one operator message that names the variable, only the first time after its start.
The message MUST NOT contain the URL of an article or a bearer.

#### Scenario: Several additions
- **WHEN** holders add several articles without a title while the host of the public origin can’t be resolved
- **THEN** each article gets its URL as title, and the server writes one message

### Requirement: Documented reverse proxy
The documentation SHALL link to a complete configuration of nginx and one of Caddy for the host of the server, which offer HTTPS with HSTS.
Other hosts MUST reach the server only through this proxy, which applies to the published port of a container too, from version 28 of Docker.
Tests run both configurations; with another proxy, the operator has to check what the documentation lists.

#### Scenario: Request from another host
- **WHEN** another host connects to the server without the documented proxy
- **THEN** it reaches nothing

#### Scenario: Page through the proxy
- **WHEN** a client opens an owner URL through either documented proxy and adds an article
- **THEN** it receives both pages over HTTPS with the header of HSTS

### Requirement: Reverse proxy on NixOS
If the operator chooses nginx or Caddy in the NixOS module, the module SHALL configure this proxy for the host of the public origin, with the same properties as the documented configuration.
The module MUST leave the settings of the other websites as they are, except that the general log of Caddy shortens their paths from `/b/` on, and configure no proxy unless the operator chooses one.
The operator still opens the firewall and, for nginx, accepts the terms of the certificate authority.

#### Scenario: New website
- **WHEN** an operator sets the public origin, chooses a proxy, opens the ports for HTTP and HTTPS, and, for nginx, accepts these terms
- **THEN** a browser on another host opens an owner URL over HTTPS, without any other preparation

#### Scenario: Another website
- **WHEN** the chosen proxy also serves another website with an access log and compression
- **THEN** this website is still logged and compressed

#### Scenario: Origin that the proxy can’t serve
- **WHEN** the operator chooses a proxy for a public origin with plain HTTP or a port
- **THEN** the configuration isn’t built, and the message names the option

### Requirement: Administration of the reverse proxy
With the NixOS module and the documented configurations, other users of the server MUST NOT have access to the administration of the running proxy, unless the operator opens it to them.

#### Scenario: Another user of the server
- **WHEN** a user who is neither root nor that of Caddy connects to the administration of Caddy
- **THEN** the connection is refused

### Requirement: Limits for clients
The configurations of nginx SHALL limit the connections and requests of each client, which is an address of IPv4 or a network of 64 bits of IPv6.
The documentation MUST say that Caddy has no such limits.

#### Scenario: Client with many requests
- **WHEN** a client sends more requests than the limit of nginx allows
- **THEN** nginx rejects some of them without asking the server

#### Scenario: Client with many addresses
- **WHEN** a client that has reached the limit sends requests from another address of its IPv6 network
- **THEN** nginx rejects them too

### Requirement: Redacted proxy logs
The documented reverse proxies and those of the NixOS module MUST NOT log the path, the query, or the form of a request, because these contain bearers, tags, and searched texts.
This includes redirected, failed, and rejected requests.
For an interrupted response, Caddy MAY log the path without what follows `/b/`.
It doesn’t cover requests that are malformed or don’t name the host, and, as documented, the level DEBUG and some settings of other websites and logs of the proxy.

#### Scenario: Request with a bearer URL
- **WHEN** a client opens a bearer URL with a tag in its query and submits a form of this page through the proxy
- **THEN** the logs of the proxy contain neither a part of the bearer nor the tag

#### Scenario: Request without TLS
- **WHEN** a client opens a bearer URL with `http` instead of `https`
- **THEN** the proxy redirects it, and its logs contain no part of the bearer

#### Scenario: Server that doesn’t answer
- **WHEN** a client opens a bearer URL while the server is stopped, or nginx rejects this request because of its limits
- **THEN** the logs of the proxy contain no part of the bearer

#### Scenario: Interrupted response
- **WHEN** a client disconnects while it receives a page through Caddy, whose log has the level INFO
- **THEN** the logs of the proxy contain no part of the bearer

#### Scenario: Changed log of Caddy
- **WHEN** the operator changes `services.caddy.logFormat` on NixOS without the settings that redact the general log
- **THEN** the configuration isn’t built, and the message contains these settings

### Requirement: No temporary files with pages
The documented reverse proxies and those of the NixOS module MUST NOT write a page, a form, or an imported or exported file to a temporary file, because the pages contain bearers and the files private bookmarks.

#### Scenario: Slow browser
- **WHEN** a browser slowly reads a page that is larger than the usual buffers of nginx
- **THEN** nginx writes no temporary file

#### Scenario: Import
- **WHEN** a browser sends a bookmark file that is larger than a usual form
- **THEN** the proxy writes no temporary file

### Requirement: Larger request for an import
The documented reverse proxies and those of the NixOS module SHALL accept a larger request only at the address for an import, and pass it on while it arrives, because they can’t tell whether the link permits an import.
Everywhere else, they MUST reject a request with more than the largest form.

#### Scenario: Large request at another address
- **WHEN** a client sends 200 KB to the address of the add form
- **THEN** the proxy rejects it

#### Scenario: Large request with an invalid link
- **WHEN** a browser sends a file of 15 MB for an invalid link
- **THEN** it receives the invalid-link response through the proxy before the whole file has arrived

### Requirement: Uncompressed pages
The documented reverse proxies and those of the NixOS module SHALL NOT compress the pages of the server, because the length of a compressed page can reveal parts of the bearer it contains to someone who adds titles and observes the traffic.

#### Scenario: Client that accepts compression
- **WHEN** a client that accepts compression opens a page through the proxy
- **THEN** it receives the page uncompressed

### Requirement: Documented runtime requirements
The documentation SHALL name the variables, the directories, the libraries, the certificates, and the outgoing connections that the executable needs if it runs without NixOS and without a container.
It MUST NOT claim that the executable has no dependencies.
A deployment runs one server for a data directory, because the order of requests and the limits of fetches only apply within one process.

#### Scenario: Compare the documentation with the executable
- **WHEN** the dynamic dependencies of an executable that Cabal built on x86-64 Linux are listed
- **THEN** each of these libraries appears in the documentation

### Requirement: Service for systemd
The repository SHALL contain a service file and a socket file with which systemd runs an installed executable on Linux servers without NixOS, under an unprivileged user and with the restrictions of the NixOS module, and a timer that backs up all collections every day once the operator enables it.
Every restriction of the service file MUST also apply to the service of the module, its commands, and its daily backup.

#### Scenario: Server without NixOS
- **WHEN** an operator installs the executable and both files as documented and sets the public origin
- **THEN** Eselsohr starts with the system and answers on its Unix socket

#### Scenario: Write outside of the data directory
- **WHEN** a process with the user and the restrictions of this service writes outside of its data directory
- **THEN** the write is denied

#### Scenario: Command beside the service
- **WHEN** root runs a command in the documented way
- **THEN** it uses the user and the variables of the service, can’t change the stored backups, and its output doesn’t reach the journal

#### Scenario: Daily backup
- **WHEN** the operator enables the timer
- **THEN** systemd stores a backup of each collection every day in a directory that only root and the user of the service can read, and the service itself can’t

### Requirement: Binaries for a version
For a tag with the version of the executable, a workflow SHALL build the executable for x86-64 Linux, test it, and attach an archive with it, the files for systemd and the reverse proxies, and the licenses of its libraries to the draft of a GitHub release.
The build MUST NOT use a cache, through which another workflow could change the executable.
Only the author creates such a tag and publishes the draft.

#### Scenario: Version tag
- **WHEN** the author pushes a tag with the version of the executable
- **THEN** a draft that only maintainers can see contains the archive that the workflow installed and tested

#### Scenario: Tag with another version
- **WHEN** the tag differs from the version that the executable prints
- **THEN** the workflow fails and creates no draft

#### Scenario: Run without a tag
- **WHEN** a contributor starts the workflow for a branch
- **THEN** it builds and tests the executable and creates no draft

### Requirement: Rehearsed procedures
The documented commands for the installation, an update, the way back from it, and a restore SHALL be the ones that were run on a test deployment, on NixOS, with the container image, and with the service file.

#### Scenario: Update
- **WHEN** an operator follows the documented update from one version to a later one with the same format of collections
- **THEN** an existing owner URL still opens its collection, and requests that were running have ended or were cancelled without a partial change

#### Scenario: Update with another format
- **WHEN** an operator follows the documented update to a version with another format of collections
- **THEN** a documented command names the collections that this version can’t use, and the previous version still opens them after the way back
