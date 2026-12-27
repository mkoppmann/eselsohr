## ADDED Requirements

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

### Requirement: Choice of a one-time link
Each form for a link SHALL offer to make it a one-time link, without choosing this itself, and say that it then only works for whoever opens it first, and that a preview doesn’t open it.
A malformed or repeated choice MUST receive 400 and store nothing.

#### Scenario: Form without a change
- **WHEN** a holder submits a form for a link as the page offers it
- **THEN** the new link is no one-time link

### Requirement: Choice of a limit
The form to share SHALL offer a number of articles that the link can add if it offers AddArticles, and an empty number means no limit.
A malformed or repeated number MUST receive 400 and store nothing.

#### Scenario: Number out of range
- **WHEN** a request for a link limits its additions to 0, to 1,001, or to a text that is no number
- **THEN** the response is 400, and no link is stored

### Requirement: Descriptions of one-time and limited links
The response with a new link and its entry in the list of issued links SHALL say whether it is a one-time link, how many articles it can add if this is limited, and, without ReadArticles, that a URL counts too if the collection already contains it.
The list also says whether a one-time link was opened, that whoever opened it got a new address, and until it expires, that it should be revoked if this wasn’t the intended person or the new address was lost.

#### Scenario: Link that was opened
- **WHEN** a holder opens the list of links after a one-time link was opened
- **THEN** the entry says so, but not when

## MODIFIED Requirements

### Requirement: One page per bearer
Each bearer URL SHALL lead to one page, which only shows what the permissions and the scope of its grant allow, and MUST offer only the forms that the grant permits.
The forms for links, the list of issued links, and the form that deletes the collection have pages of their own for the holders who can use them.
The server renders every address, so a holder never has to construct one.

#### Scenario: Add-only holder
- **WHEN** a holder with only AddArticles on the whole collection and no limit opens its bearer URL
- **THEN** the page shows the add form and no article, count, or other form

### Requirement: Query parameters
The query SHALL only select what a page shows, and never more than the grant permits: `all`, `tag`, and `search` select the list of articles, `page` its page or that of the issued links, `article` the article to share, `added` the notice after an addition, and `opened` the one after the opening of a one-time link.
Other parameters are ignored, and no query leads to an error.

#### Scenario: Malformed values
- **WHEN** a holder opens its page with an unknown parameter, a page number that is no number, a tag that is too long, or a searched text that shows nothing
- **THEN** it receives the page without them, with status 200

### Requirement: Server-generated redirects
After an accepted submission, the server SHALL redirect to an address that it generates itself, which MUST contain nothing from the request besides the bearer or its replacement, the list, its page number, and its limits in normalized and percent-encoded form.
If a deletion removed the holder’s own grant, it redirects to a public notice, whose address and text contain nothing from the request.
Only an issued link is shown directly, because a redirect would need the secret of someone else.

#### Scenario: Tag with characters that have a meaning in addresses
- **WHEN** a holder edits an article in the list of the tag `c++ & co#1`
- **THEN** the response redirects to the list of this tag, and its address contains no other parameters

### Requirement: One response for invalid bearers
A malformed, oversized, unknown, expired, or revoked bearer SHALL receive the same invalid-link response, whether or not its collection exists and also while another connection writes to it, and MUST NOT create a file.
If a fault prevents this check, a body or field is rejected before it, or an opening is repeated, the response is the one for this case.
Such a fault confirms to anyone who knows its identifier that a collection exists, which is accepted because it is random and grants nothing.

#### Scenario: Unknown secret for a busy collection
- **WHEN** a request presents an unknown secret for a collection that another connection holds exclusively for longer than the storage waits
- **THEN** it receives the response of a busy collection, as the holder of a valid bearer does

### Requirement: Explicit bearer credentials
Authorization MUST depend only on the bearer in the requested URL, the current stored state, and for a repeated opening of a one-time link the submitted value, and not on cookies or on the Origin, Referer, or Fetch Metadata headers.
No response SHALL set a cookie.

#### Scenario: Form with a null Origin
- **WHEN** a browser submits a form with `Origin: null`, as browsers do under the no-referrer policy
- **THEN** the request is authorized by its bearer alone

### Requirement: Page with the forms for links
The page SHALL say whether the link is about the collection or one article, that it works for everyone who has it, unless it is one-time, and when the holder’s own link expires, which it can’t outlive.
It offers a lifetime, a name, and only permissions that a page can use, and says what each allows, and that readers see the tags.
For the collection, the owner gets a second form for a device.
Each form MUST start with the defaults of the [link-sharing spec](../link-sharing/spec.md) and show them.

#### Scenario: Holder who can’t pass on everything
- **WHEN** a holder without ReadArticles opens the form
- **THEN** the form offers no permission that needs reading too, such as changing titles
