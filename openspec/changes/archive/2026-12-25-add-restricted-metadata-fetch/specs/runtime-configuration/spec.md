## ADDED Requirements

### Requirement: Certificates of trusted authorities
The server SHALL trust, when it fetches titles, the authorities whose certificates are in the file that `SSL_CERT_FILE` names or in the directories that `SSL_CERT_DIR` names, or, if neither variable is set, those that the operating system trusts.
Except on macOS, `SYSTEM_CERTIFICATE_PATH` can name another place for the latter.
These variables belong to the system rather than to the configuration of Eselsohr, and other programs use them too.
It reads them once at its start, so a later change needs a restart.
If it finds none, the server SHALL report this on standard error and run without fetching titles.

#### Scenario: Certificates of the operating system
- **WHEN** the server starts on a system that has certificates of authorities, without either variable
- **THEN** a holder can add an article without a title, and the title of a page whose certificate one of them issued is fetched

#### Scenario: No certificates
- **WHEN** `SSL_CERT_FILE` names a file that doesn’t exist
- **THEN** the server starts, its message says that no titles are fetched, and an addition without a title receives 422

## MODIFIED Requirements

### Requirement: Public origin format
`ESELSOHR_PUBLIC_ORIGIN` SHALL consist exactly of a lowercase scheme `http` or `https`, a lowercase ASCII host name or IP literal, and an optional port, without a trailing slash, path, query, fragment, or user information.
The value is not normalized, and the scheme `http` MUST be accepted only for the loopback hosts `localhost`, `127.0.0.0/8`, and `::1`.
A host name MUST be one that IDNA 2008 allows, like the host in the URL of an article, because Eselsohr compares both before it fetches a title.

#### Scenario: Origin with a path
- **WHEN** the operator supplies `https://example.org/eselsohr` as the public origin
- **THEN** the command does not start

#### Scenario: Trailing slash
- **WHEN** the operator supplies `https://example.org/` as the public origin
- **THEN** the command does not start, and its message names the variable

#### Scenario: Plain HTTP for a public host
- **WHEN** the operator supplies `http://example.org` as the public origin
- **THEN** the command does not start

#### Scenario: Host name that IDNA 2008 forbids
- **WHEN** the operator supplies `https://ab--cd.example` as the public origin
- **THEN** the command does not start, and its message names the variable and the rule
