## ADDED Requirements

### Requirement: Start page
The address of the server without a path SHALL show a public page, which says that a collection opens only with a link and contains nothing from the request or a collection.
Feeds name it as their website.

#### Scenario: Website of a feed
- **WHEN** somebody opens the website of a feed whose link still works
- **THEN** the page doesn’t say that a link is invalid

### Requirement: Links to the feed
The page of a link that has a [feed](../collection-feed/spec.md) SHALL link to it, with the tag and the searched text that limit the shown list, and name the same address in its head, where feed readers look for it.
Beside this link, it says that whoever runs the feed reader can read the collection too.
The response with a new link SHALL also show the address of its feed, if it has one and is no one-time link, with the limits of the list from which the holder came.

#### Scenario: Subscribe to a tag
- **WHEN** a holder whose link only allows reading the collection opens the list of a tag and gives the address of this page to a feed reader
- **THEN** the feed reader finds the feed of the articles with this tag

### Requirement: Form for a feed
A holder who can issue a link that reads the collection SHALL find a form for a feed on the page with the forms for links, and a link to this form below its list.
The form asks for a lifetime and a name, and says that the new link only allows reading and that whoever runs the feed reader can use it.
It creates an ordinary link, so that each person can get one that is revoked alone.
If a tag or a searched text limits this list, the form says that the link allows reading the other articles too.

#### Scenario: Feeds for two friends
- **WHEN** an owner creates a link for the feed of each of two friends and revokes one of them
- **THEN** the feed of the other one still works

## MODIFIED Requirements

### Requirement: No operation without a capability
Every request SHALL present a well-formed bearer in its path, except for the start page and the public notices after a deletion.
Any other request MUST receive the invalid-link response before a collection is opened, whatever its method or path, unless its body is rejected first.

#### Scenario: Unknown action under a valid bearer
- **WHEN** a request appends an unknown segment to a valid bearer URL
- **THEN** it receives the invalid-link response and nothing changes

### Requirement: Query parameters
The query SHALL only select what a page or feed shows, and never more than the grant permits: `all`, `tag`, and `search` select the list of articles, `page` its page or that of the issued links, `article` the article to share, `added` the notice after an addition, `opened` the one after the opening of a one-time link, and `url` and `title` the texts in the add form.
Of these, only `tag` and `search` have an effect on the feed.
Other parameters are ignored, and no query leads to an error.

#### Scenario: Malformed values
- **WHEN** a holder opens its page with an unknown parameter, a page number that is no number, a tag that is too long, or a searched text that shows nothing
- **THEN** it receives the page without them, with status 200

### Requirement: Canonical public origin
The URL of a new link, the address of its feed, and the website of a feed SHALL start with the configured public origin, and all other links to pages of Eselsohr are root-relative.
None of these addresses may depend on the Host header or a forwarded header.

#### Scenario: Spoofed Host header
- **WHEN** a request for a new link arrives with a Host or forwarded header that names another origin
- **THEN** the URL of the new link starts with the configured public origin, and no address in the response names the other one

### Requirement: Page with the forms for links
The page SHALL say whether the link is about the collection or one article, that it works for everyone who has it, unless it is one-time, and when the holder’s own link expires, which it can’t outlive.
It offers a lifetime, a name, and only permissions that a page can use, and says what each allows, and that readers see the tags.
For the collection, the owner also gets a form for a device.
Each form MUST start with the defaults of the [link-sharing spec](../link-sharing/spec.md) and show them.

#### Scenario: Holder who can’t pass on everything
- **WHEN** a holder without ReadArticles opens the form
- **THEN** the form offers no permission that needs reading too, such as changing titles

### Requirement: Choice of a one-time link
Each form for a link, except the one for a feed, since a feed reader can’t open a one-time link, SHALL offer to make it a one-time link, without choosing this itself, and say that it then only works for whoever opens it first, and that a preview doesn’t open it.
A malformed or repeated choice MUST receive 400 and store nothing.

#### Scenario: Form without a change
- **WHEN** a holder submits a form for a link as the page offers it
- **THEN** the new link is no one-time link
