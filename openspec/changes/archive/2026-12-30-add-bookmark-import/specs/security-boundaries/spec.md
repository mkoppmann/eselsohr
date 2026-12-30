## MODIFIED Requirements

### Requirement: Threats
The design SHALL protect article contents, bearer secrets, the relationships of grants, and the integrity and availability of each collection against malicious requests, stolen URLs, leaked logs and referrers, malformed databases and bookmark files, races, hostile websites whose titles are fetched, and server-side request forgery.

#### Scenario: A hostile website
- **WHEN** a website whose title is fetched redirects to a private address
- **THEN** the server does not connect to this address
