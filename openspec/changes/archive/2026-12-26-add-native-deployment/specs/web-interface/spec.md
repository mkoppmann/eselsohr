## MODIFIED Requirements

### Requirement: Bearer URLs kept out of logs and errors
Bearers and their secrets MUST NOT appear in the logs and operator messages of the application, in analytics, in exception messages, or on an error page.
The application SHALL keep no access log, and its operator messages on standard error contain no request lines or paths.
The [deployment spec](../deployment/spec.md) covers the logs of the documented reverse proxies, while the browser history and copies of the holder are outside of Eselsohr’s control.

#### Scenario: Malformed request line with a bearer
- **WHEN** a client sends a malformed request line that contains a bearer URL
- **THEN** the operator messages do not contain the bearer

### Requirement: HTTPS for deployed bearer URLs
Bearer URLs of a deployed instance SHALL use HTTPS, so the application MUST NOT start with a plain HTTP origin unless its host is loopback.
TLS, HTTP/2, and HSTS belong to the reverse proxy.
The application speaks no HTTP/2 itself and trusts no forwarded header.

#### Scenario: HTTP/2 without a proxy
- **WHEN** a client opens an HTTP/2 connection to the application
- **THEN** it receives an HTTP/1.1 error, and no operator message is written
