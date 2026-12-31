# web-interface Specification

## Purpose
How browsers use Eselsohr: one page for each link, plain HTML forms without JavaScript, and no other credential than the bearer in the address.
A one-time link, which the [link-sharing spec](../link-sharing/spec.md) defines, first shows a page that opens it and leads to its new address.

## Requirements

### Requirement: Escaped server-rendered HTML without scripts
Pages SHALL be rendered on the server, work with plain HTML forms, and contain no JavaScript.
Stored and submitted text MUST be escaped, and the characters of a title, a tag, the name of a link, or a searched text MUST NOT change how the text around them is shown.
Nothing can prevent this in the title of a page, so there a searched text and a tag come last, before only the name of the application.

#### Scenario: Markup
- **WHEN** a title, a tag, the name of a link, or a searched text contains `"><script>`
- **THEN** the page shows it as text and contains no script element

#### Scenario: Characters that affect their surroundings
- **WHEN** a title, a tag, the name of a link, or a searched text contains U+202E, alone or after U+2069, or dozens of accents on one letter
- **THEN** the text around it is still shown from left to right, and no accent covers it

### Requirement: One page per bearer
Each bearer URL SHALL lead to one page, which only shows what the permissions and the scope of its grant allow, and MUST offer only the forms that the grant permits.
The forms for links, the list of issued links, the form for an import, and the one that deletes the collection have pages of their own for the holders who can use them.
The server renders every address, so a holder never has to construct one, except to fill the add form.

#### Scenario: Add-only holder
- **WHEN** a holder with only AddArticles on the whole collection and no limit opens its bearer URL
- **THEN** the page shows the add form and no article, count, or other form

### Requirement: Links about the whole collection
On the page of a collection, the links for sharing SHALL stand above the list, and all others about the whole collection below it, because few visits need them.
Unless the list is empty, another link beside those for sharing leads to its end.

#### Scenario: Owner who came to read
- **WHEN** the owner of a collection with articles opens its page
- **THEN** the links to import and export bookmarks, to create a feed link, and to delete the collection stand after the last article, where “More” above the list leads

### Requirement: No operation without a capability
Every request SHALL present a well-formed bearer in its path, except for the start page and the public notices after a deletion.
Any other request MUST receive the invalid-link response before a collection is opened, whatever its method or path, unless its body is rejected first.

#### Scenario: Unknown action under a valid bearer
- **WHEN** a request appends an unknown segment to a valid bearer URL
- **THEN** it receives the invalid-link response and nothing changes

### Requirement: Start page
The address of the server without a path SHALL show a public page, which says that a collection opens only with a link and contains nothing from the request or a collection.
Feeds name it as their website.

#### Scenario: Website of a feed
- **WHEN** somebody opens the website of a feed whose link still works
- **THEN** the page doesn’t say that a link is invalid

### Requirement: Bearer URL form
A bearer URL SHALL consist of the configured public origin, `/b/`, and the bearer.
Each path MUST have exactly one spelling, except that a percent-encoded character counts as the character itself.
A GET request for the target of a form SHALL receive the page with this form if it has one of its own that the grant permits, and otherwise the holder’s page, because browsers keep this address if the response is no redirect.

#### Scenario: Trailing slash
- **WHEN** a request appends a slash to a valid bearer URL
- **THEN** it receives the invalid-link response instead of a redirect that contains the bearer

### Requirement: Query parameters
The query SHALL only select what a page or feed shows, and never more than the grant permits: `all`, `tag`, and `search` select the list of articles, `page` its page or that of the issued links, `article` the article to share, `added`, `opened`, and `revoked` with `name` and `next` the notice after an addition, opening, or revocation, and `url` and `title` the texts in the add form.
Of these, only `tag` and `search` affect the feed.
Other parameters are ignored, and no query leads to an error.

#### Scenario: Malformed values
- **WHEN** a holder opens its page with an unknown parameter, a page number that is no number, a tag that is too long, or a searched text that shows nothing
- **THEN** it receives the page without them, with status 200

### Requirement: Add form filled by an address
If the address of the holder’s page contains the parameter `url`, and maybe `title`, the add form SHALL be unfolded and contain these texts, so that a phone or a browser can hand over a web page without running code in it.
Only the submission of the form adds the article, and it validates the texts like typed ones.
A holder without this form receives its usual page.

#### Scenario: Web page from the share menu
- **WHEN** a phone opens the URL of an add-only link followed by `?url=https%3A%2F%2Fexample.org%2F%3Fa%3D1%26b%3D2`
- **THEN** the add form contains `https://example.org/?a=1&b=2`, and the collection contains this article only after the holder submits the form

### Requirement: Links to the feed
The page of a link that has a [feed](../collection-feed/spec.md) SHALL link to it, with the tag and the searched text that limit the shown list, and name the same address in its head, where feed readers look for it.
Beside this link, it says that whoever runs the feed reader can read the collection too.
The response with a new link SHALL also show the address of its feed, if it has one and is no one-time link, with the limits of the list from which the holder came.

#### Scenario: Subscribe to a tag
- **WHEN** a holder whose link only allows reading the collection opens the list of a tag and gives the address of this page to a feed reader
- **THEN** the feed reader finds the feed of the articles with this tag

### Requirement: Changes only through POST
Every change SHALL need a POST request to a route of its own, and parameters such as `_method` MUST NOT select another method.
GET and HEAD requests MUST NOT change stored state, and a HEAD request receives the status and the headers of the same GET request, but no body.

#### Scenario: Prefetching a page
- **WHEN** a browser or a proxy repeats any GET or HEAD request
- **THEN** no article, grant, or collection changes

### Requirement: Server-generated redirects
After an accepted submission, the server SHALL redirect to an address that it generates, which MUST contain nothing from the request besides the bearer or its replacement and, normalized and percent-encoded, the list, its page and limits, and a revoked link’s identifier, name, and next link.
If a deletion removed the holder’s own grant, it leads to a notice, whose address and text contain nothing from the request.
A new link and an import’s report stay out of addresses and are shown directly.

#### Scenario: Tag with characters that have a meaning in addresses
- **WHEN** a holder edits an article in the list of the tag `c++ & co#1`
- **THEN** the response redirects to the list of this tag, and its address contains no other parameters

### Requirement: Canonical public origin
The URL of a new link, the address of its feed, and the website of a feed SHALL start with the configured public origin, and all other links to pages of Eselsohr are root-relative.
None of these addresses may depend on the Host header or a forwarded header.

#### Scenario: Spoofed Host header
- **WHEN** a request for a new link arrives with a Host or forwarded header that names another origin
- **THEN** the URL of the new link starts with the configured public origin, and no address in the response names the other one

### Requirement: Explicit bearer credentials
Authorization MUST depend only on the bearer in the requested URL, the current stored state, and for a repeated opening of a one-time link the submitted value, and not on cookies or on the Origin, Referer, or Fetch Metadata headers.
No response SHALL set a cookie.

#### Scenario: Form with a null Origin
- **WHEN** a browser submits a form with `Origin: null`, as browsers do under the no-referrer policy
- **THEN** the request is authorized by its bearer alone

### Requirement: Response security headers
Every response SHALL forbid caching, referrers, and content-type sniffing, ask crawlers not to index or follow it, and carry a content security policy, also after a malformed request or an uncaught exception.
The policy MUST allow no scripts, no styles except the fixed stylesheet of the pages, no other resources, no base URL, and no framing, and restrict forms to the same origin.

#### Scenario: Inspect response headers
- **WHEN** any page or error response is requested
- **THEN** it carries no-store, no-referrer, nosniff, `X-Robots-Tag: noindex, nofollow`, and this policy

#### Scenario: Unsplittable request line
- **WHEN** a client sends a request line that the server can’t split into method, path, and version
- **THEN** the server closes the connection without a response and writes no operator message

### Requirement: Storage faults
A denial SHALL produce the invalid-link response, a busy collection 503 with `Retry-After: 1` and a page that asks the holder to try again, and corrupt or unavailable storage 500 with an error page.
Of these, only corrupt or unavailable storage causes an operator message, which names the fault and the collection identifier and MUST NOT contain the bearer.
Each operator message MUST be a line of its own, also when several requests fail at the same time.

#### Scenario: Corrupt collection
- **WHEN** a holder opens a page that contains a corrupt article or is next to one
- **THEN** the response is 500, and the operator message names the collection identifier but not the bearer

### Requirement: Complete and limited request bodies
A body larger than 160 KiB, or than 16 MiB for an import, SHALL be rejected before its fields are decoded, and the first limit admits every title, URL, and list of tags within its own limits.
A form MUST only be processed if as many bytes as declared arrived, and bytes beyond this length are ignored.
Only `&` separates the fields of a form, so a raw semicolon belongs to its value, while an import has to consist of exactly one file.

#### Scenario: Form without a declared length
- **WHEN** a client submits a form with chunked transfer encoding
- **THEN** the response is 411, and nothing changes

#### Scenario: Form cut off before its declared length
- **WHEN** the body of a form ends before the declared length
- **THEN** nothing changes, and the client receives 400 or no response

### Requirement: One request per connection
The server SHALL close the connection after its first response and MUST NOT answer anything that follows on it.
Otherwise, a reverse proxy that sends the requests of several holders over one connection could disagree with the server on where a request ends, and a part of one holder’s request would become the start of the next one.

#### Scenario: Two declared lengths
- **WHEN** a request declares two different body lengths, or a body length together with chunked transfer encoding
- **THEN** the response is 400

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

### Requirement: One response for invalid bearers
A malformed, oversized, unknown, expired, or revoked bearer SHALL receive the same invalid-link response, whether or not its collection exists and also while another connection writes to it, and MUST NOT create a file.
If a fault prevents this check, a body or field is rejected before it, or an opening is repeated, the response is the one for this case.
Such a fault confirms to anyone who knows its identifier that a collection exists, which is accepted because it is random and grants nothing.

#### Scenario: Unknown secret for a busy collection
- **WHEN** a request presents an unknown secret for a collection that another connection holds exclusively for longer than the storage waits
- **THEN** it receives the response of a busy collection, as the holder of a valid bearer does

### Requirement: Buttons for sharing
A holder SHALL find a button that opens the form for a link to its whole scope, and one at each article of a list for a link to this article, but only if it can issue this link and the page of the new link would offer something.
At the address of a form that it can’t use, a holder receives its own page.

#### Scenario: Holder who can’t issue links
- **WHEN** a holder without Delegate, or with a link at the last depth, opens the address of the forms for links
- **THEN** it receives its own page, which has no button for sharing

### Requirement: Page with the forms for links
The page SHALL say whether the link is about the collection or one article, that it works for everyone who has it, unless it is one-time, that each person should get one, and when the holder’s own link expires, which it can’t outlive.
It offers a lifetime, a name, and only permissions that a page can use, and says what each allows and that readers see tags.
For the collection, the owner also gets a form for a device.
Each form MUST show and start with the [defaults](../link-sharing/spec.md).

#### Scenario: Holder who can’t pass on everything
- **WHEN** a holder without ReadArticles opens the form
- **THEN** the form offers no permission that needs reading too, such as changing titles

### Requirement: Form for a link to one article
If the address of the forms contains a malformed identifier, or a holder with ReadArticles opens it for an article that no longer exists, the page MUST have no form, because one for the collection would share more than the holder chose.
Without ReadArticles, the page MUST be the same whether the article exists or not, and contain no title.

#### Scenario: Share one article
- **WHEN** a holder opens the form from the button at an article and submits it
- **THEN** the new link shows only this article, and the way back leads to its place in the list

### Requirement: Form for a feed
A holder who can issue a link that reads the collection SHALL find a form for a feed on the page with the forms for links, and its own page SHALL link to this form.
The form asks for a lifetime and a name, and says that the new link only allows reading and that whoever runs the feed reader can use it.
It creates an ordinary link, so that each person can get one that is revoked alone.
If a tag or a searched text limits this list, the form says that the link allows reading the other articles too.

#### Scenario: Feeds for two friends
- **WHEN** an owner creates a link for the feed of each of two friends and revokes one of them
- **THEN** the feed of the other one still works

### Requirement: Requests for links
A request for a link SHALL name its scope, its lifetime, and each permission, and MAY contain a name, the choice of a one-time link, and a limit of additions.
If the scope or the lifetime is missing, repeated, or malformed, the name is repeated or malformed, or a permission is unknown, the request MUST receive 400 and store nothing, because a default could give the link more than the holder chose.
A request without permissions is valid, and its link permits nothing.

#### Scenario: Two scopes
- **WHEN** a request for a link names both the collection and an article as its scope
- **THEN** the response is 400, and no link is stored

### Requirement: Choice of a one-time link
Each form for a link, except the one for a feed, since a feed reader can’t open a one-time link, SHALL offer to make it a one-time link, without choosing this itself, and say that it then only works for whoever opens it first, and that a preview doesn’t open it.
A malformed or repeated choice MUST receive 400 and store nothing.

#### Scenario: Form without a change
- **WHEN** a holder submits a form for a link as the page offers it
- **THEN** the new link is no one-time link

### Requirement: Choice of a limit
The form to share SHALL offer a number of articles that the link can add if it offers AddArticles, and an empty number means no limit.
Together with AddArticles, it warns that the link also shows the articles as long as ReadArticles is chosen.
A browser that supports it shows both only once AddArticles is chosen, or while the number is invalid.
A malformed or repeated number MUST receive 400 and store nothing.

#### Scenario: Number out of range
- **WHEN** a request for a link limits its additions to 0, to 1,001, or to a text that is no number
- **THEN** the response is 400, and no link is stored

### Requirement: Response with a new link
The response to a successful request for a link SHALL be the only one that shows its URL, but opening a one-time link leads to another one.
This URL opens in a new tab, because a browser can’t return to this page.
It also shows its scope, deadline, and name, and in the words of the form what it permits, so that the holder can check them before passing it on.

#### Scenario: Link that permits nothing
- **WHEN** a holder requests a link whose permissions allow nothing, such as only adding to one article or changing titles without ReadArticles
- **THEN** the response says that whoever has the link can do nothing with it

#### Scenario: Reopened address
- **WHEN** a holder opens the address that its browser shows after issuing a link, for example from its history
- **THEN** it receives the forms for links without the new URL, and no other link is issued

### Requirement: Links that can’t be created
If the article of a requested link no longer exists, or the collection has no place for another link, the response SHALL be 409 with the holder’s page and this reason, and in the second case the advice to revoke other links.

#### Scenario: No place left
- **WHEN** a holder requests a link in a collection that has reached the limit of links
- **THEN** the response is 409, and the page advises to revoke other links

### Requirement: Page of issued links
At `/b/<bearer>/links`, a holder who can inspect links SHALL get the list of those below its own, 50 on a page and each before those issued below it, and anyone else its own page.
The holder’s page links to it if it also has a button for sharing.
An entry says what its link permits and when it expires, in the words of the response with a new link, and how many links depend on it.
It refers to the entry of the link below which it was issued, also on another page, unless this is the holder’s own.

#### Scenario: Number after the last page
- **WHEN** a holder opens the third page of a list of 60 links
- **THEN** it receives the second one

### Requirement: Lost addresses and equal names
The list of issued links SHALL say that no address can be shown again, and that a link whose address was lost should be revoked and replaced.
If several links have the same name, or several have none, each of their entries SHALL say how many there are and which place it has among them by age, also if they stand on different pages.
The descriptions of the controls for assistive technology contain this too.

#### Scenario: Address lost before it was sent
- **WHEN** an owner creates a link “Anna”, loses its address, creates another link “Anna”, and opens the list
- **THEN** the entry of the lost link says that it is the oldest of 2 links with the same name

### Requirement: Descriptions of one-time and limited links
The response with a new link and its entry in the list of issued links SHALL say whether it is a one-time link, how many articles it can add if this is limited, and, without ReadArticles, that a URL counts too if the collection already contains it, unless none can be added anymore.
The list also says whether a one-time link was opened, that whoever opened it got a new address, and until it expires, that it should be revoked if this wasn’t the intended person or the new address was lost.

#### Scenario: Link that was opened
- **WHEN** a holder opens the list of links after a one-time link was opened
- **THEN** the entry says so, but not when

### Requirement: Revocation form
Each entry of the list of issued links SHALL offer a holder with RevokeLinks a form, which says how many links end and makes the browser ask for a confirmation.
Links created below the revoked one after the page was loaded end too, although this number lacks them.
The page MUST say that a revocation can’t take back what someone has already read or copied.

#### Scenario: Second submission
- **WHEN** a holder submits the same revocation again
- **THEN** it receives the same redirect, as for any link that doesn’t exist, and nothing changes

#### Scenario: Malformed or foreign link
- **WHEN** a holder submits a revocation without exactly one well-formed identifier, and another one for an existing link that is not below its own
- **THEN** the first one receives 400 and the second one the invalid-link response

#### Scenario: Holder without RevokeLinks
- **WHEN** a holder without RevokeLinks submits a revocation
- **THEN** it receives the invalid-link response, whether the link exists or not

### Requirement: Notice after a revocation
After a revocation, the browser SHALL continue at a notice before the link that followed in the list, or at the end of a page if this no longer exists, which names the revoked link and says that it no longer works.
The notice also says how many other links with the same name remain, if there are some.
There MUST be no notice about a link that the list still contains, whatever the address says.

#### Scenario: Revoke the link of one friend
- **WHEN** an owner revokes the link “Ben”, which stands between two others
- **THEN** a notice between these two says that the link “Ben” was revoked, and nothing marks another link

#### Scenario: Address of a revocation that failed
- **WHEN** a revocation receives 503, because the collection is busy, and the owner then opens the address of this response
- **THEN** the page shows the link and no notice

### Requirement: Page of an unopened link
Every GET request with the bearer of an unopened link to an address that exists for bearers SHALL receive the same page, except for the random value in its form.
It says that only its button opens the link, and only once, and leads to another address, which has to be saved and expires with the link, and that a recipient in a chat application should first go to the browser for using it.
It MUST NOT tell what the link permits, because applications show such pages to others as a preview.

#### Scenario: Address of another page
- **WHEN** a recipient appends `/links` to the URL of an unopened link that can inspect links
- **THEN** it receives the page of the unopened link

### Requirement: Form that opens a link
An opening, and a repetition of it as long as the new URL is valid, SHALL redirect to the new URL, whose page then shows a notice to keep this address.
The notice MUST also be true at a later visit, because a bookmark can contain it.
A submission without exactly one well-formed value MUST receive 400, and any other denied one the invalid-link response, and neither opens the link.
For a busy collection or a fault, the response says to reload and resend the form, because the link could be open.

#### Scenario: Repeated opening
- **WHEN** a browser submits the form of an unopened link twice
- **THEN** both responses redirect to the same URL

#### Scenario: Busy collection
- **WHEN** an opening waits too long for another operation, so the link stays unopened
- **THEN** the response says that the collection is busy, and not that the link is invalid

#### Scenario: Link that can’t be opened
- **WHEN** a holder submits the form under the bearer of a link that is no one-time link, or of one that was opened from another page
- **THEN** nothing changes, and it receives the invalid-link response
