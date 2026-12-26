# runtime-configuration Specification

## Purpose
How Eselsohr reads its configuration from environment variables, and what it checks before it starts.

## Requirements

### Requirement: Environment variables as the one mechanism
The server and every command that uses collections SHALL read their configuration only from the environment variables `ESELSOHR_DATA_DIR`, `ESELSOHR_LISTEN`, `ESELSOHR_PUBLIC_ORIGIN`, and `ESELSOHR_COLLECTION_QUOTA`.
There is no configuration file, no command-line option for one of these values, and no log level.
The variables that name trusted certificates belong to the system, because other programs use them too.

#### Scenario: Configure the application
- **WHEN** an operator sets these variables
- **THEN** all these commands use the same values

### Requirement: Required values and defaults
`ESELSOHR_DATA_DIR` and `ESELSOHR_PUBLIC_ORIGIN` SHALL be required.
`ESELSOHR_LISTEN` defaults to `127.0.0.1:6979`, and `ESELSOHR_COLLECTION_QUOTA` to `5000`.

#### Scenario: Missing public origin
- **WHEN** a command starts without `ESELSOHR_PUBLIC_ORIGIN`
- **THEN** it fails

### Requirement: Malformed explicit values fail
A command SHALL fail before doing anything else if a variable of Eselsohr is set to a malformed or empty value, and MUST NOT use the default instead.
Its message names the variable.

#### Scenario: Malformed listener
- **WHEN** the operator sets `ESELSOHR_LISTEN` to a malformed value
- **THEN** the server does not start

### Requirement: Listener format
`ESELSOHR_LISTEN` SHALL have the form `host:port`, where the host is a name, a dotted IPv4 address, or an IPv6 address in brackets, or be an absolute path of at most 103 visible ASCII characters or the word `systemd`.
A name MUST be resolved at the start, and the server doesn’t start if this fails.

#### Scenario: IPv6 loopback
- **WHEN** the operator sets `ESELSOHR_LISTEN` to `[::1]:6979`
- **THEN** the server listens on the IPv6 loopback address at port 6979

#### Scenario: Relative path
- **WHEN** the operator sets `ESELSOHR_LISTEN` to `eselsohr/socket`
- **THEN** the server doesn’t start, and its message names the variable

### Requirement: Public origin format
`ESELSOHR_PUBLIC_ORIGIN` SHALL consist of the scheme `http` or `https`, a host name or IP literal, and maybe a port, all in lowercase ASCII and without anything else, such as a slash at the end, and it is not normalized.
The scheme `http` MUST be accepted only for the loopback hosts `localhost`, `127.0.0.0/8`, and `::1`.
A host name MUST be one that IDNA 2008 allows, like the host of an article, because both are compared before a title is fetched.

#### Scenario: Trailing slash
- **WHEN** the operator sets the public origin to `https://example.org/`
- **THEN** the command fails

#### Scenario: Plain HTTP for a public host
- **WHEN** the operator sets the public origin to `http://example.org`
- **THEN** the command fails

### Requirement: Collection quota format
`ESELSOHR_COLLECTION_QUOTA` SHALL set the number of articles that each collection can hold, as a positive whole number of any size in decimal digits, without a sign, leading zeros, or separators.

#### Scenario: Zero
- **WHEN** the operator sets `ESELSOHR_COLLECTION_QUOTA` to `0`
- **THEN** the command fails

### Requirement: Existing data directories
`ESELSOHR_DATA_DIR` SHALL name an existing directory that contains a directory `collections` for the files of the collections.
Like the directories in the arguments of a command, its value SHALL be used byte for byte, whatever the locale is and even if it isn’t UTF-8.
If one of the directories is missing or is a file, the command MUST fail without creating or changing anything in its place.

#### Scenario: Missing collections directory
- **WHEN** the data directory contains no `collections` directory
- **THEN** the command fails and creates no directory

#### Scenario: Name with an umlaut
- **WHEN** the name of the data directory contains an umlaut and the environment sets no locale
- **THEN** the commands use this directory

#### Scenario: Name that isn’t UTF-8
- **WHEN** the name of the data directory contains a byte that isn’t UTF-8
- **THEN** the commands use this directory

### Requirement: Process environment preserved
Reading the configuration MUST NOT change or unset variables that do not belong to Eselsohr.

#### Scenario: Unrelated variables
- **WHEN** the application starts with variables of other programs in its environment
- **THEN** they remain unchanged in its process

### Requirement: Open output streams
Every command SHALL fail before doing anything else if its standard output or standard error isn’t open for writing.
Otherwise it could wait forever, because the runtime takes the descriptor of a closed stream for itself.

#### Scenario: Closed standard output
- **WHEN** the operator creates a collection with standard output closed
- **THEN** the command fails with a message on standard error and creates no collection

### Requirement: Certificates of trusted authorities
For fetching titles, the server SHALL trust the authorities whose certificates are in the file that `SSL_CERT_FILE` names and in the directories that `SSL_CERT_DIR` names, and only if both are unset or empty, those of the operating system.
Except on macOS, `SYSTEM_CERTIFICATE_PATH` can name another place for the latter.
The certificates are read once at the start, so a change needs a restart.
If there are none, the server SHALL report this on standard error and run without fetching titles.

#### Scenario: No certificates
- **WHEN** `SSL_CERT_FILE` names a file that doesn’t exist
- **THEN** the server starts and says that no titles are fetched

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
