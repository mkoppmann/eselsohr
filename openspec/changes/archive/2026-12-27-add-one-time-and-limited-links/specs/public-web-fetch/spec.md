## MODIFIED Requirements

### Requirement: Bounded fetch concurrency
At most eight fetches SHALL be in progress at once on the whole server, and a further one MUST fail at once instead of waiting.
Only a limit of additions restricts a single link, and until it is used up, simultaneous submissions can all fetch, so its holder can still take all places, and other articles without a title then get their URL as one.

#### Scenario: Many simultaneous add requests
- **WHEN** twenty holders add articles without a title at the same time
- **THEN** no more than eight fetches are in progress at any time, and each article whose fetch found no place gets its URL as its title

### Requirement: Authorization before and after fetching
An addition SHALL check its permission, additions left, and the quota before the fetch, and again in the transaction that inserts the article.
No transaction is open during the fetch, and an addition that fails the first check MUST NOT use the network.
Unless the link is used up or the collection full, holders with ReadArticles SHALL learn without a fetch that a URL is stored.
For any other holder, a stored URL MUST be fetched like a new one, or the site and the response time would reveal it.

#### Scenario: Grant revoked during the fetch
- **WHEN** the presented grant or one of its ancestors is revoked during a fetch, whether it finds a title or not
- **THEN** the request is denied, and no article is stored

#### Scenario: Last place taken during the fetch
- **WHEN** another addition takes the last free place of the collection during a fetch
- **THEN** the collection is full, and no article is stored

#### Scenario: Last addition used during the fetch
- **WHEN** another submission uses the last addition of the link during a fetch
- **THEN** the link is used up, and the article of this addition is not stored
