## Purpose

Defines how the server stops and shares its capacity, and what its documentation tells operators about the reverse proxy, the runtime requirements, and updates.

## ADDED Requirements

### Requirement: Bounded graceful shutdown
On SIGTERM or SIGINT, the server SHALL stop accepting connections, close those without a running request, and end with a successful status within 10 seconds.
A request that ends within 6 seconds receives its response, and the server MUST cancel every other one, roll back its transaction, and close its database.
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

#### Scenario: Restart
- **WHEN** the server starts again after a shutdown
- **THEN** it opens the existing collections

### Requirement: Limited connections
The server SHALL handle at most a fixed number of connections at the same time, and leave further ones waiting until another one ends.
It MUST need no more descriptors for this than the usual limit of 1,024 allows.

#### Scenario: More connections than the limit
- **WHEN** clients open more connections than the server handles at once, and some of them end
- **THEN** the server answers the ones that waited, and writes no operator message

### Requirement: Turns for the requests to one collection
Within one server, the operations on one collection SHALL run one after another in the order in which they arrive.
A presented bearer MUST NOT take more than a fixed number of places in this order; its further requests wait, and receive the response of a busy collection if none of these places becomes free in time.
Operations on different collections don’t wait for each other.
Requests that another process handles are not part of this order.

#### Scenario: Requests while one link is busy
- **WHEN** the holder of one link sends requests in many parallel loops, and the holder of another link of the same collection sends one
- **THEN** the latter waits only for the operations that hold a place before it, and succeeds

#### Scenario: Another collection
- **WHEN** the operations on one collection take a long time
- **THEN** requests to another collection don’t wait for them

### Requirement: Message about an unresolvable origin
When the server fetches no title because it can’t resolve the host of its public origin, it SHALL write one operator message that names the variable, only the first time after its start.
The message MUST NOT contain the URL of an article or a bearer.

#### Scenario: Several additions
- **WHEN** holders add several articles without a title while the host of the public origin can’t be resolved
- **THEN** each article gets the host of its URL as title, and the server writes one message

### Requirement: Documented reverse proxy
The documentation SHALL contain a complete configuration of a reverse proxy on the same host as the server, which offers HTTPS with HSTS and limits the connections and requests of each client.
Other hosts MUST reach the server only through this proxy, which applies to the published port of a container too.
A test runs this configuration on NixOS; with another proxy, or on another system, the operator has to check it.

#### Scenario: Request from another host
- **WHEN** another host connects to the server without the documented proxy
- **THEN** it reaches nothing

#### Scenario: Page through the proxy
- **WHEN** a client opens an owner URL through the documented proxy and adds an article
- **THEN** it receives both pages over HTTPS with the header of HSTS

#### Scenario: Client with many requests
- **WHEN** a client sends more requests than the documented limit allows
- **THEN** the proxy rejects some of them without asking the server

### Requirement: Redacted proxy logs
The documented reverse proxy MUST NOT write the path, the query, or the form of a request to any of its logs, because these contain bearers, tags, and searched texts.
This includes its messages about failed and rejected requests.

#### Scenario: Request with a bearer URL
- **WHEN** a client opens a bearer URL with a tag in its query and submits a form of this page through the documented proxy
- **THEN** the logs of the proxy contain neither a part of the bearer nor the tag

#### Scenario: Server that doesn’t answer
- **WHEN** a client opens a bearer URL while the server is stopped, or the proxy rejects this request because of its limits
- **THEN** the logs of the proxy contain no part of the bearer

### Requirement: Uncompressed pages
The documented reverse proxy SHALL NOT compress the pages of the server, because the length of a compressed page can reveal parts of the bearer it contains to someone who adds titles and observes the traffic.

#### Scenario: Client that accepts compression
- **WHEN** a client that accepts compression opens a page through the documented proxy
- **THEN** it receives the page uncompressed

### Requirement: Documented runtime requirements
The documentation SHALL name the variables, the directories, the libraries, the certificates, and the outgoing connections that the executable needs if it runs without NixOS and without a container.
It MUST NOT claim that the executable has no dependencies.
A deployment runs one server for a data directory, because the order of requests and the limits of fetches only apply within one process.

#### Scenario: Compare the documentation with the executable
- **WHEN** the dynamic dependencies of an executable that Cabal built on x86-64 Linux are listed
- **THEN** each of these libraries appears in the documentation

### Requirement: Rehearsed procedures
The documented commands for the installation, an update, and a restore SHALL be the ones that were run on a test deployment, on NixOS and with the container image.

#### Scenario: Update
- **WHEN** an operator follows the documented update from one version to a later one with the same format of collections
- **THEN** an existing owner URL still opens its collection, and requests that were running have ended or were cancelled without a partial change
