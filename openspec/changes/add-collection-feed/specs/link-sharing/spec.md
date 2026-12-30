## MODIFIED Requirements

### Requirement: Defaults for new links
By default, a new link SHALL have this lifetime and these permissions:

- for a device of the owner: 90 days, and every permission on the whole collection except Delegate, InspectLinks, and RevokeLinks
- for a feed: 90 days, and only ReadArticles on the whole collection
- to share: seven days, and only ReadArticles, or none if the presented link lacks it

The holder MAY choose anything else within the limits of the presented link.
The purpose of a link is neither stored nor checked later.

#### Scenario: Share without changing the form
- **WHEN** a holder with ReadArticles submits the form for a link to share as the page offers it
- **THEN** the new link can only read, and it expires after seven days, or with the presented link if this is earlier
