# public-web-fetch Specification

## Purpose
How Eselsohr gets the title of a public website for a new article, without giving application code arbitrary access to the network.

## Requirements

### Requirement: Metadata-only network authority
Application code SHALL only be able to ask for the title behind a URL, and receives either the title or the information that there is none.
It MUST NOT get a connection, a raw response, the reason of a failure, or any other access to the network.
The title is untrusted text from a possibly hostile website, and meets the same rules as one that a holder enters.

#### Scenario: Unreachable site
- **WHEN** a holder adds a URL without a title, and the site doesn’t answer
- **THEN** application code only learns that there is no title, and the article is stored as the [article-management spec](../article-management/spec.md) defines it

### Requirement: Accepted URL forms
A fetch SHALL only request HTTP and HTTPS URLs without userinfo, on the default port of their scheme.
It MUST refuse a URL with the host of the configured public origin, because such a URL can contain a bearer.

#### Scenario: A page of Eselsohr
- **WHEN** the host of a URL is the one of the public origin, also in other letter case or with a trailing dot
- **THEN** the fetch fails without a DNS lookup or connection

### Requirement: Public destinations only
Before it connects, a fetch SHALL resolve the host and classify every address.
It MUST NOT connect to loopback, private, link-local, multicast, reserved, cloud metadata, or other special-purpose addresses, whether DNS returns them or they are the host of the URL, in any notation that the resolver accepts.
Of IPv6, only global unicast addresses outside the special-purpose blocks count as public.

#### Scenario: Unusual notation of a loopback address
- **WHEN** a URL has the host `127.1` or `2130706433`
- **THEN** the fetch fails without a connection

#### Scenario: Cloud metadata address
- **WHEN** a URL names or resolves to a cloud metadata address, such as `169.254.169.254` or `168.63.129.16`
- **THEN** the fetch fails without a connection

### Requirement: Addresses of the server
A fetch MUST NOT connect to an address of an interface of its server, to another address in the IPv6 `/64` from which it would connect, or to an address of the host in the public origin.
If it can’t determine these addresses, it MUST fail.
It can’t recognize other public addresses of the operator’s network, nor a public address of a server behind NAT to which the public origin doesn’t lead.

#### Scenario: Unknown address of the public origin
- **WHEN** the host in the configured public origin can’t be resolved
- **THEN** the fetch fails without a connection

### Requirement: Mixed answers and embedded addresses
A DNS answer MUST be rejected as a whole if a fetch may not connect to one of its addresses, be it special-purpose or one of the server.
IPv4-mapped, IPv4-compatible, 6to4, and Teredo addresses and those with the NAT64 prefixes `64:ff9b::/96` and `64:ff9b:1::/48` SHALL never count as public, whatever IPv4 address they contain.
A NAT64 prefix that a network chose from its own addresses can’t be recognized.

#### Scenario: Mixed DNS answer
- **WHEN** a host resolves to both public and private addresses
- **THEN** the fetch fails without a connection

### Requirement: Redirect checks
Every target of a redirect SHALL pass the same checks as the first URL before a fetch connects to it.
A fetch MUST follow at most five redirects.

#### Scenario: Redirect to a private address
- **WHEN** a public site redirects to a URL whose host resolves to a private address
- **THEN** the fetch fails without connecting to that address

### Requirement: Connections pinned to validated addresses
A fetch SHALL connect only to the addresses that it validated for this request, and MUST NOT look up the host again between the check and the connection.

#### Scenario: DNS answer changes after validation
- **WHEN** the DNS answer for a host changes to a forbidden address after the fetch validated the earlier one
- **THEN** the connection uses only the validated address

### Requirement: TLS hostname verification
An HTTPS fetch MUST verify that a trusted authority issued the certificate, that it has not expired, and that it is valid for the requested host name.
SNI SHALL contain this name without a dot at its end.
If the URL names an address instead, the certificate MUST be valid for this address, and no SNI is sent.

#### Scenario: Certificate for another name
- **WHEN** a server at a validated address presents a certificate for another name
- **THEN** the fetch fails

### Requirement: Bounded time, response size, and memory
A fetch SHALL have one time limit, which includes the DNS lookups, all redirects, and reading the body, and MUST limit its memory, what it receives before the body, and how much of the body it reads.
If the body is too long, it uses the beginning, and at any other limit or if it is cancelled, it fails.
In each case, it MUST release its connection.
It MUST NOT decompress a body.

#### Scenario: Endless body
- **WHEN** a server sends a body, or trailers after it, that exceed the limit of the body before the time is over
- **THEN** the fetch closes the connection and uses the beginning of the body

#### Scenario: Response that needs much memory
- **WHEN** a response within the other limits needs more memory than a fetch may have, for example because it consists of tiny chunks
- **THEN** the fetch fails and releases its connection

### Requirement: HTML metadata only
A fetch SHALL look for a title only in a response with status 200 whose `Content-Type` is HTML or XHTML.
It MUST NOT request images, scripts, or other linked resources.

#### Scenario: Error page
- **WHEN** a server responds with an HTML page and a status that reports an error
- **THEN** the fetch fails

### Requirement: Title of a page
The title of a page SHALL be the text of its first `title` element, with the usual references to characters replaced.
Titles in comments, attribute values, scripts, and embedded images MUST NOT be taken for it.
There is no title if the text isn’t UTF-8, if the end of the element is missing, or if an article can’t have it.
The search for it MUST NOT take disproportionately more time or memory for a hostile page.

#### Scenario: Title in a script
- **WHEN** a script before the title of a page contains the text of another title element
- **THEN** the title of the page is returned

### Requirement: No credentials in outbound requests
A request to a website MUST NOT contain cookies, an authorization header, a referrer, or a bearer that Eselsohr added to its URL or headers.
A fetch SHALL ignore the proxy settings of the process environment.
A holder can still submit a URL of another site that contains a secret, for example a link of another Eselsohr, which nothing can recognize.

#### Scenario: Add through a capability-bearing page
- **WHEN** a holder adds an article without a title from a page whose URL contains a bearer
- **THEN** the outbound request contains no part of that bearer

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

### Requirement: Release gate for automatic fetching
Eselsohr SHALL only fetch titles while tests against the real resolver and connector show that forbidden destinations are rejected, also through redirects and changed DNS answers.
Tests against a fake HTTP handler are not enough.
Without this evidence, Eselsohr MUST NOT fetch, and holders enter every title.

#### Scenario: Connector tests do not demonstrate rejection
- **WHEN** the connector tests can’t show that forbidden destinations are rejected
- **THEN** fetching is not shipped, and adding with an entered title remains available
