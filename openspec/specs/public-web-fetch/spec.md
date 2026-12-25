# public-web-fetch Specification

## Purpose
Defines how Eselsohr retrieves the title of a public website when adding an article, without giving application code arbitrary network access.

## Requirements

### Requirement: Metadata-only network authority
The `PublicWeb` interface SHALL grant only retrieval of the title of a public website, not arbitrary HTTP.
Application code MUST NOT obtain a connection, a raw response, the reason of a failure, or other network access through it.
A returned title is untrusted text from a possibly hostile website, and meets the same rules as one that a holder enters.

#### Scenario: Fetch returns a title or none
- **WHEN** application code requests the title for a URL through `PublicWeb`
- **THEN** it receives either the title or the information that there is none, and no connection or raw response

### Requirement: Accepted URL forms
The fetch handler SHALL request only absolute HTTP and HTTPS URLs without userinfo, on the default port of their scheme.
It MUST refuse a URL whose host is the one of the configured public origin, because such a URL can contain a bearer.
URL syntax validation alone does not establish that a destination is safe to fetch.

#### Scenario: Userinfo is rejected
- **WHEN** a URL to fetch contains userinfo
- **THEN** the fetch fails without a DNS lookup or connection

#### Scenario: Unsupported scheme or port is rejected
- **WHEN** a URL to fetch uses a scheme other than HTTP or HTTPS, or another port than the default one of its scheme
- **THEN** the fetch fails without a connection

#### Scenario: A page of Eselsohr
- **WHEN** a holder submits a URL whose host is the one of the configured public origin, also in other letter case or with a trailing dot
- **THEN** the fetch fails without a DNS lookup or connection

### Requirement: Public destinations only
The fetch handler SHALL resolve the host and classify every IPv4 and IPv6 address before connecting.
It MUST NOT connect to loopback, private, link-local, multicast, reserved, cloud metadata, or other special-purpose addresses, whether the URL names them literally, in any notation that the resolver accepts, or through DNS.
Of IPv6, only global unicast addresses outside the special-purpose blocks count as public.
It also MUST NOT connect to an address of an interface of the server on which it runs, to another address in the IPv6 `/64` from which it would connect, or to an address of the host in the configured public origin.
If it can’t determine these addresses, the fetch MUST fail.
It can’t recognize other public addresses of the operator’s network, nor a public address of a server behind NAT to which the public origin doesn’t lead.

#### Scenario: Name resolving to loopback
- **WHEN** a URL's hostname resolves only to a loopback address
- **THEN** the fetch fails without a connection

#### Scenario: Literal private address
- **WHEN** a URL names a private IPv4 or IPv6 address literally
- **THEN** the fetch fails without a connection

#### Scenario: Unusual notation of a loopback address
- **WHEN** a URL has the host `127.1` or `2130706433`
- **THEN** the fetch fails without a connection

#### Scenario: Cloud metadata address
- **WHEN** a URL names or resolves to a cloud metadata address, such as `169.254.169.254` or `168.63.129.16`
- **THEN** the fetch fails without a connection

#### Scenario: Public address of the server
- **WHEN** the host of a URL resolves to a public address of an interface of the server
- **THEN** the fetch fails without a connection

#### Scenario: Unknown address of the public origin
- **WHEN** the host in the configured public origin can’t be resolved
- **THEN** the fetch fails without a connection

### Requirement: Mixed answers and embedded addresses
The fetch handler SHALL reject every IPv4-mapped, IPv4-compatible, 6to4, and Teredo address and those with the NAT64 prefixes `64:ff9b::/96` and `64:ff9b:1::/48`, whatever IPv4 address they contain.
It can’t recognize a NAT64 prefix that a network chose from its own addresses.
It MUST reject a DNS answer that contains an address that isn’t public, also if it contains public ones.

#### Scenario: Mapped loopback address
- **WHEN** a URL's hostname resolves to an IPv4-mapped IPv6 loopback address
- **THEN** the fetch fails without a connection

#### Scenario: Mixed DNS answer
- **WHEN** a URL's hostname resolves to both public and private addresses
- **THEN** the fetch fails without a connection

### Requirement: Redirect checks
The fetch handler SHALL apply the same URL and destination checks to every redirect target before connecting to it.
It MUST follow at most five redirects.

#### Scenario: Redirect to a private address
- **WHEN** a public site redirects to a URL whose host resolves to a private address
- **THEN** the fetch fails without connecting to that address

#### Scenario: Relative redirect
- **WHEN** a site redirects to a relative reference
- **THEN** the handler resolves it against the URL that it requested and checks the result

#### Scenario: Too many redirects
- **WHEN** a site answers the sixth request of a fetch with another redirect
- **THEN** the fetch fails

### Requirement: Connections pinned to validated addresses
The fetch handler SHALL connect only to the addresses it validated for that request.
It MUST NOT perform a second, uncontrolled DNS lookup between validation and connection.

#### Scenario: DNS answer changes after validation
- **WHEN** a hostname's DNS answer changes to a forbidden address after the handler validated its earlier answer
- **THEN** the connection uses only the validated address

### Requirement: TLS hostname verification
HTTPS fetches over a pinned connection SHALL send the requested host name, without a dot at its end, through SNI and MUST verify the server certificate against it.
If the URL names an address instead, no SNI is sent, and the certificate MUST be valid for this address.

#### Scenario: Certificate for another name
- **WHEN** an HTTPS server at a validated address presents a certificate that does not match the requested hostname
- **THEN** the fetch fails

### Requirement: Bounded time, response size, and memory
Each fetch SHALL have a total time budget that includes DNS resolution and body reading.
It MUST limit what it receives before the response body, how much it receives of this body, and the memory that it needs for them.
Exceeding the time, the memory, or the limit before the body, or cancelling the fetch, fails it and releases its connection.
Of a longer body, only the beginning is used.
The handler MUST NOT decompress a body.

#### Scenario: Slow server
- **WHEN** a server sends its response more slowly than the time budget allows
- **THEN** the fetch fails within the budget and releases its connection

#### Scenario: Endless response before the body
- **WHEN** a server keeps sending headers or interim responses
- **THEN** the fetch fails and releases its connection

#### Scenario: Endless body
- **WHEN** a server never ends the body of its response or the trailers after it
- **THEN** the handler closes the connection at the limit and uses what it received before

#### Scenario: Response that needs much memory
- **WHEN** a response within the other limits needs more memory than a fetch may have, for example because it consists of tiny chunks
- **THEN** the fetch fails and releases its connection

#### Scenario: Cancelled fetch
- **WHEN** the request that started a fetch is cancelled
- **THEN** the fetch stops and releases its connection

### Requirement: HTML metadata only
The fetch handler SHALL look for a title only in a response with status 200 whose type is HTML or XHTML.
It MUST NOT fetch images, scripts, or other linked resources.

#### Scenario: Non-HTML response
- **WHEN** a server responds with a content type other than HTML or XHTML
- **THEN** the fetch fails

#### Scenario: Error page
- **WHEN** a server responds with an HTML page and a status that reports an error
- **THEN** the fetch fails

#### Scenario: Page with linked resources
- **WHEN** an HTML page references images, scripts, or stylesheets
- **THEN** the handler makes no further request for them

### Requirement: Title of a page
The title of a page SHALL be the text of its first `title` element, with the usual references to characters replaced.
Titles in comments, attribute values, scripts, and embedded images MUST NOT be taken for it.
There is no title if the text isn’t UTF-8, if the end of the element is missing, or if an article can’t have it.
The search for it MUST NOT take disproportionately more time or memory for a hostile page.

#### Scenario: Title in a script
- **WHEN** a script before the title of a page contains the text of another title element
- **THEN** the title of the page is returned

#### Scenario: Title that an article can’t have
- **WHEN** the title of a page is empty, contains control characters, or is longer than a title may be
- **THEN** there is no title

#### Scenario: Unfinished page
- **WHEN** a page ends within its title
- **THEN** there is no title

### Requirement: No forwarded credentials or proxy settings
Outbound metadata requests MUST NOT carry cookies, authorization headers, or referrers.
The fetch handler MUST ignore proxy settings from the process environment.

#### Scenario: Proxy variables in the environment
- **WHEN** the process environment names an HTTP proxy
- **THEN** the handler connects directly to the validated address and sends no cookie, authorization, or referrer header

### Requirement: No bearer URLs in outbound requests
The application MUST NOT add a bearer to an outbound metadata request, neither to its URL nor to its headers.
A holder can still submit a URL of another site that contains a secret, for example a link of another Eselsohr installation, which the handler can’t recognize.

#### Scenario: Add through a capability-bearing page
- **WHEN** a holder adds an article with fetching from a page whose URL contains a bearer
- **THEN** the outbound request contains no part of that bearer

### Requirement: Bounded fetch concurrency
At most eight fetches SHALL be in progress at once on the whole server.
A further one MUST fail at once instead of waiting.
No limit applies to a single link, so its holder can cause any number of requests and take all places, and other articles without a title then get their URL as one.

#### Scenario: Many simultaneous add requests
- **WHEN** twenty holders submit additions without a title at the same time
- **THEN** no more than eight fetches are in progress at any time, and each article whose fetch found no place gets its URL as its title

### Requirement: Authorization before and after fetching
Adding an article with fetched metadata SHALL check Add permission and the collection quota before fetching, perform the fetch outside any database transaction, and repeat both checks in the insertion transaction.
A request that fails the first check MUST NOT reach the network.
For a holder without ReadArticles, a stored URL MUST be fetched like a new one, because the site and the response time would otherwise show whether it is stored.
If the collection has a free place and already stores the URL before the fetch, a holder with ReadArticles SHALL learn this without a fetch.

#### Scenario: Holder without Add permission
- **WHEN** a holder without AddArticles on the whole collection submits a URL for fetching
- **THEN** the request is denied and no fetch occurs

#### Scenario: Stored URL from an add-only holder
- **WHEN** a holder with only AddArticles submits a stored URL for fetching
- **THEN** it is fetched, and nothing changes

#### Scenario: Stored URL from a reader
- **WHEN** a holder with AddArticles and ReadArticles submits a stored URL for fetching, and the collection has a free place
- **THEN** it learns that the URL is already stored, and no fetch occurs

#### Scenario: Quota exhausted before fetching
- **WHEN** the collection quota is already reached
- **THEN** the request is rejected and no fetch occurs

### Requirement: Revocation during a fetch
Revocation of the presented grant or one of its ancestors that commits while a fetch is in progress SHALL prevent the final insert.

#### Scenario: Grant revoked during the fetch
- **WHEN** the presented grant is revoked after the first check and before the insertion transaction
- **THEN** the insertion transaction denies access and stores no article

#### Scenario: Last place taken during the fetch
- **WHEN** another addition takes the last free place of the collection while a fetch is in progress
- **THEN** the insertion transaction finds the collection full and stores no article

### Requirement: Manual title skips fetching
When the holder supplies a title, adding an article SHALL NOT fetch metadata.

#### Scenario: Add with a title
- **WHEN** a holder adds an article with a URL and a valid title
- **THEN** the article is stored with that title and no outbound request is made

### Requirement: Fetch failure does not prevent bookmarking
If a fetch ends without a title, the article SHALL be added with its URL as the title, as the [article-management spec](../article-management/spec.md) defines it, whether the page has none, the site can’t be reached, or a limit ended the fetch.
The addition MUST still repeat the checks of its insertion transaction.

#### Scenario: Unreachable site
- **WHEN** a holder submits a URL without a title, and the site doesn’t answer
- **THEN** the article is stored with the URL as its title

#### Scenario: Grant revoked while the site doesn’t answer
- **WHEN** the presented grant is revoked during a fetch that finds no title
- **THEN** the request is denied, and no article is stored

### Requirement: Release gate for automatic fetching
Eselsohr SHALL only fetch titles while tests against the real resolver and connector show that forbidden destinations are rejected, including through redirects and changed DNS answers.
Otherwise the application MUST retain manual bookmarking only.
Tests against a fake HTTP handler do not satisfy this gate.

#### Scenario: Connector tests do not demonstrate rejection
- **WHEN** the connector tests cannot demonstrate that forbidden destinations are rejected
- **THEN** automatic fetching is not shipped and manual adding remains available
