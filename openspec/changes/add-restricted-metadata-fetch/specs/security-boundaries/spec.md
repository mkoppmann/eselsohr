## MODIFIED Requirements

### Requirement: Threats and trust assumptions
The design SHALL protect article contents, bearer secrets, grant relationships, and each collection’s integrity and availability against malicious requests, stolen URLs, leaked logs and referrers, malformed databases, hostile websites whose titles are fetched, races, and server-side request forgery.
It trusts the operator, the operating system, the host clock, the collections directory and its writers, the cryptographic implementation, and an adequately maintained SQLite and TLS stack, and for the titles of HTTPS pages also the authorities whose certificates the server trusts.
Setting the clock back revives expired grants, and setting it forward expires them early.

#### Scenario: A clock set back
- **WHEN** the host clock is set to a time before an expired grant’s deadline
- **THEN** that grant authorizes again until the clock passes its deadline
