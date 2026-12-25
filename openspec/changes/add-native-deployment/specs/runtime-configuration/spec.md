## ADDED Requirements

### Requirement: Unknown variables fail
If the environment contains a variable that starts with `ESELSOHR_` and that Eselsohr doesn’t read, the server and every command that reads the configuration SHALL fail before doing anything else.
The message MUST name this variable and the ones that Eselsohr reads, but not the value.

#### Scenario: Misspelled variable
- **WHEN** the operator sets `ESELSOHR_COLECTION_QUOTA` to `20000`
- **THEN** the server doesn’t start, and its message names this variable and `ESELSOHR_COLLECTION_QUOTA`

#### Scenario: Variable of another program
- **WHEN** the environment contains a variable whose name doesn’t start with `ESELSOHR_`
- **THEN** it has no influence on the start

### Requirement: Listener on a Unix socket
If `ESELSOHR_LISTEN` is an absolute path of at most 103 visible ASCII characters, the server SHALL listen on a Unix socket with this path, which only its user and its group can open.
A socket without a server, which an earlier start by the same user left there, MUST be replaced.
If another process listens on this socket, or if the path leads to something else than a socket, the server doesn’t start and leaves it unchanged.

#### Scenario: Requests through the socket
- **WHEN** the operator sets `ESELSOHR_LISTEN` to `/run/eselsohr/socket` and a process of the same group connects to this path
- **THEN** it receives the same pages as through a port

#### Scenario: Another user
- **WHEN** a process with another user and without this group connects to the path
- **THEN** the operating system denies the connection

#### Scenario: Start after a crash
- **WHEN** the server was killed and starts again with the same path
- **THEN** it listens there

#### Scenario: Second server
- **WHEN** a second server starts with the path on which the first one listens
- **THEN** the second one fails, and the first one still answers

#### Scenario: File in the way
- **WHEN** the path leads to a regular file
- **THEN** the server fails, and the file is unchanged

## MODIFIED Requirements

### Requirement: Malformed explicit values fail
When a configuration value is set but malformed, the command SHALL fail before doing anything else.
It MUST NOT silently fall back to a default for that value.

#### Scenario: Malformed public origin
- **WHEN** the operator supplies a public origin that is not a valid origin
- **THEN** the command does not start

#### Scenario: Malformed listener
- **WHEN** the operator supplies a listener that is neither a valid host and port nor a valid absolute path
- **THEN** the server does not start

### Requirement: Listener format
`ESELSOHR_LISTEN` SHALL have the form `host:port`, where the host is a name, a dotted IPv4 address, or an IPv6 address enclosed in brackets, or be an absolute path.
A host name MUST be resolved when the server starts, and a name that cannot be resolved stops the server.

#### Scenario: IPv6 loopback
- **WHEN** the operator sets `ESELSOHR_LISTEN` to `[::1]:6979`
- **THEN** the server listens on the IPv6 loopback address at port 6979

#### Scenario: Unresolvable host name
- **WHEN** the operator sets `ESELSOHR_LISTEN` to a name that does not resolve
- **THEN** the server does not start

#### Scenario: Relative path
- **WHEN** the operator sets `ESELSOHR_LISTEN` to `eselsohr/socket`
- **THEN** the server does not start, and its message names the variable
