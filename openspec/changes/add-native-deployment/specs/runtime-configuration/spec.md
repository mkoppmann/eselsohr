## ADDED Requirements

### Requirement: Unknown variables fail
If the environment contains a variable that starts with `ESELSOHR_` and that Eselsohr doesn’t read, the server and every command that reads the configuration SHALL fail before doing anything else.
The message MUST name this variable and the ones that Eselsohr reads, but not the value.
The executable SHALL pass only variables with this prefix to the code that validates the configuration, because others can contain secrets.

#### Scenario: Misspelled variable
- **WHEN** the operator sets `ESELSOHR_COLECTION_QUOTA` to `20000`
- **THEN** the server doesn’t start, and its message names this variable and `ESELSOHR_COLLECTION_QUOTA`

#### Scenario: Variable of another program
- **WHEN** the environment contains a variable whose name doesn’t start with `ESELSOHR_`
- **THEN** the validation of the configuration ignores it

### Requirement: Listener on a Unix socket
If `ESELSOHR_LISTEN` is an absolute path, the server SHALL listen on a Unix socket with this path, which only its user and its group can open.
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

### Requirement: Listener from systemd
If `ESELSOHR_LISTEN` is `systemd`, the server SHALL listen on the socket that systemd passes to its process, and name the address of this socket at the start.
If it doesn’t receive exactly one socket, the server MUST fail.

#### Scenario: Passed socket
- **WHEN** systemd starts the server with a Unix socket or with a port on which it listens
- **THEN** the server answers there

#### Scenario: Start without a socket
- **WHEN** the operator sets `ESELSOHR_LISTEN` to `systemd` and starts the server in a shell
- **THEN** the server doesn’t start, and its message says that systemd has to pass a socket

## MODIFIED Requirements

### Requirement: Listener format
`ESELSOHR_LISTEN` SHALL have the form `host:port`, where the host is a name, a dotted IPv4 address, or an IPv6 address in brackets, or be an absolute path of at most 103 visible ASCII characters or the word `systemd`.
A name MUST be resolved at the start, and the server doesn’t start if this fails.

#### Scenario: IPv6 loopback
- **WHEN** the operator sets `ESELSOHR_LISTEN` to `[::1]:6979`
- **THEN** the server listens on the IPv6 loopback address at port 6979

#### Scenario: Relative path
- **WHEN** the operator sets `ESELSOHR_LISTEN` to `eselsohr/socket`
- **THEN** the server doesn’t start, and its message names the variable
