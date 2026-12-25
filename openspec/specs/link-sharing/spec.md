# link-sharing Specification

## Purpose
Defines how holders share access by issuing bounded child links, how long those links live, and how holders inspect and revoke the links descending from their own.

## Requirements

### Requirement: Child link issuance
Issuing a child link SHALL validate the presenting grant, its ancestors, and the child in the write transaction that stores the child’s metadata, permissions, and hash.
The holder chooses the permissions, the whole collection or one article, a lifetime in whole days, from 1 to 36,500, and maybe a name.
The child MUST NOT gain permissions, widen its scope, outlive its parent, or exceed the delegation depth.
A request beyond the permissions, the scope, or the depth is denied, while a lifetime beyond the deadline of the presenting link ends at this deadline.
The web interface also denies every well-formed request of a holder whose own link allows nothing besides managing links, because its links could do nothing either and would only use up places.
An authorized request for an article that no longer exists MUST store nothing, and its response SHALL say so, which also tells a holder without ReadArticles whether an article exists whose random identifier it already knows.

#### Scenario: Issue a narrower link
- **WHEN** a holder with Delegate requests a child with a subset of its permissions, a scope within its own, and a lifetime that ends before its own link
- **THEN** the child is stored and its URL is shown

#### Scenario: Link for contributors
- **WHEN** the owner issues a link to the whole collection with AddArticles, but without ReadArticles
- **THEN** its holder can add articles, but sees none, and no link that it issues can read them

#### Scenario: Request more than the presenting link allows
- **WHEN** a holder requests a child with a permission that it lacks, with the whole collection although its link is limited to one article, or below a link at depth four
- **THEN** issuance is denied and no child is stored

#### Scenario: Presenting link that can do nothing
- **WHEN** a holder requests a child below a link that has only Delegate, or only Delegate and permissions without an effect, such as ChangeTitles without ReadArticles
- **THEN** issuance is denied and no child is stored

#### Scenario: Longer lifetime than the presenting link
- **WHEN** a holder whose own link expires in three days requests a child with a lifetime of 30 days
- **THEN** the child expires together with the presenting link, and the response shows this deadline

#### Scenario: Revocation during issuance
- **WHEN** an ancestor of the presenting grant is revoked before the issuance transaction begins
- **THEN** issuance is denied and no child is stored

#### Scenario: Article deleted before issuance
- **WHEN** a holder requests a child for an article within its scope that no longer exists
- **THEN** no child is stored, and the response says that the article is gone

### Requirement: Names of links
A link MAY have a name of at most 100 characters, so that the holders who manage it can tell it apart from others with the same settings.
Issuing the link checks and normalizes the name like the title of an article.
The name has no effect on what the link permits, and is stored in clear text.
Whoever presents the link MUST NOT receive its name.

#### Scenario: Link with a name
- **WHEN** a holder issues a link with the name “Book club”
- **THEN** the name is stored with the link, and the holder of the link doesn’t see it

### Requirement: Limit of links
A collection SHALL store at most 1,000 links, including the owner link and expired links, and only the owner can issue one if there are 900 or more.
An authorized request beyond this limit MUST store nothing, and its response SHALL say that the limit is reached, also if the article of the new link no longer exists.
A holder can use up the places of all holders except the owner, until an ancestor revokes its links, and learn from the limit how many links there are and when one is revoked.

#### Scenario: Last free place
- **WHEN** two holders request links at the same time in a collection with one free place
- **THEN** the collection stores one of them, and the other request is told that the limit is reached, or that the collection is busy

#### Scenario: Places of the owner
- **WHEN** a holder of a child link has used up all places that it can get
- **THEN** the owner can still issue links

#### Scenario: Excessive request to a full collection
- **WHEN** a holder requests a permission that it lacks in a collection that has reached the limit
- **THEN** issuance is denied, as it is below the limit

### Requirement: Fresh link secrets
Each issued link's secret SHALL consist of 256 bits from a cryptographically secure random generator, generated in trusted issuance code.
Parsing or round-trip tests cannot establish this entropy.

#### Scenario: Two issued links
- **WHEN** a holder issues two links with identical settings
- **THEN** they have independently generated secrets and different grant IDs

### Requirement: One-time link display
A newly issued URL SHALL be shown once, in the response to the request that issued it.
Sending this request again issues another link.
Storage MUST keep only the secret's hash, and later management can display metadata, revoke a link, or issue a replacement, but MUST NOT recover the original URL.

#### Scenario: Return to the management page
- **WHEN** a holder views the link list after issuing a link
- **THEN** the list shows the link's metadata and no usable bearer URL

### Requirement: No recoverable bearer after an interrupted response
An interrupted issuance response MUST NOT cause Eselsohr to store or later reveal a recoverable bearer.
The holder can issue another link, and a holder who may inspect and revoke links below the presenting one can revoke the unseen grant.

#### Scenario: Response lost after commit
- **WHEN** the connection drops after the issuance transaction commits and before the holder sees the URL
- **THEN** the stored grant has only its hash, and the owner can revoke it through the link list

### Requirement: Link defaults and deadlines
A link that the owner issues for one of their own devices SHALL by default expire 90 days after issuance and have the five article permissions on the whole collection, but not Delegate, InspectLinks, or RevokeLinks.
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

### Requirement: Time left until a deadline
Wherever a page shows the deadline of a link, it SHALL show it in UTC, together with the time that was left when the Store read the link, or with a note that the link has expired.
The time left SHALL be rounded down to whole days, below a day to whole hours, and below an hour to whole minutes, and the last minute is shown as less than a minute.
It does not change while the page stays open, and only the deadline decides whether the link is valid.

#### Scenario: Several days left
- **WHEN** a holder opens its page three days and twenty hours before its link expires
- **THEN** the page shows the deadline in UTC and that three days are left

#### Scenario: Last minute
- **WHEN** a holder opens its page thirty seconds before its link expires
- **THEN** the page shows the deadline in UTC and that less than a minute is left

#### Scenario: Expired descendant
- **WHEN** the link list contains a link whose deadline has passed
- **THEN** its entry shows the deadline and says that the link has expired

### Requirement: Delegation controls issuance, not copying
Delegate SHALL control only the issuance of new links.
Copying an existing bearer URL remains possible without Delegate and grants exactly that URL's authority.

#### Scenario: Holder without Delegate
- **WHEN** a holder without Delegate requests a child link
- **THEN** issuance is denied

### Requirement: Descendant metadata inspection
Inspecting links SHALL require InspectLinks and SHALL show metadata only for proper descendants of the presenting grant, including expired ones.
For each of these links, the list SHALL show its name, if any, name the permissions, the scope, and the deadline, and show below which link it was issued, so the holder can decide which links to revoke.
The title of an article to which a link is limited MUST appear only if the holder may read this article.
Inspection MUST NOT reconstruct bearer URLs or return the presenting grant, its ancestors, or its siblings.

#### Scenario: Delegated holder inspects links
- **WHEN** a delegated holder with InspectLinks opens its link list
- **THEN** it sees metadata for its descendants and nothing about its ancestors, its siblings, or itself

#### Scenario: Links with different permissions
- **WHEN** the owner opens the link list of a collection with an add-only link and a link that reads one article
- **THEN** the list shows that the first one may only add articles to the collection, that the second one may only read this article, and when each of them expires

#### Scenario: Inspection grants no Read
- **WHEN** a holder with InspectLinks but without ReadArticles opens its link list, which contains a link to one article
- **THEN** no article content is shown, and the list names the scope of this link only as one article

### Requirement: Subtree revocation
Revoking a link SHALL require RevokeLinks and a proper descendant relationship, and SHALL delete the selected grant and all its descendants in one transaction.
The root cannot be revoked through this operation.

#### Scenario: Revoke an intermediate link
- **WHEN** a holder revokes a descendant that has children of its own
- **THEN** the descendant and every link below it stop authorizing requests, and other links remain unchanged

#### Scenario: Attempt to revoke an ancestor
- **WHEN** a delegated holder attempts to revoke its own grant, an ancestor, or a sibling
- **THEN** the request is denied and nothing is deleted

### Requirement: Revocation ordering
An operation whose protected authorization occurs after a revocation commits MUST fail.
An operation ordered before the revocation may finish, and revocation cannot recall data already delivered.

#### Scenario: Edit after revocation
- **WHEN** a revocation of a link's ancestor commits and the link's holder then submits an edit
- **THEN** the edit is denied

### Requirement: Immutable parent links
Stored grants SHALL keep the parent they were issued under.
Operations, including revocation, MUST NOT change a stored grant's parent.

#### Scenario: Revocation leaves other parents unchanged
- **WHEN** a subtree is revoked
- **THEN** every remaining grant keeps its original parent
