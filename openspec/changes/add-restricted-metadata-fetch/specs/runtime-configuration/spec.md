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
