## MODIFIED Requirements

### Requirement: Link defaults and deadlines
A link that the owner issues for one of their own devices SHALL by default expire 90 days after issuance and have every permission on the whole collection except Delegate, InspectLinks, and RevokeLinks.
A link to share SHALL by default expire seven days after issuance and have only ReadArticles, or no permission if the presenting link lacks it.
Holders MAY choose other values within the limits of the presenting link, and a default MUST NOT exceed its deadline.
Every child link MUST have a finite deadline, and a link is expired when the current time equals or passes its deadline.
The purpose of a link only selects the defaults of its form; it is neither stored nor checked later.

#### Scenario: Link for an own device
- **WHEN** the owner issues a link for a device without choosing a lifetime or permissions
- **THEN** the link expires 90 days after issuance and can read, add, edit, and delete articles, but not issue, inspect, or revoke links

#### Scenario: Link to share
- **WHEN** a holder issues a link to share without choosing a lifetime
- **THEN** the link expires seven days after issuance

#### Scenario: Presenting link expires earlier
- **WHEN** a holder whose own link expires in three days issues a link without choosing a lifetime
- **THEN** the new link expires together with the presenting link

#### Scenario: At the deadline
- **WHEN** a request presents a link exactly at its deadline
- **THEN** the request is denied
