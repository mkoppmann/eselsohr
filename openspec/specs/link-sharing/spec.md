# link-sharing Specification

## Purpose
How holders share access through links below their own, how long these links live, and how holders inspect and revoke them.

## Requirements

### Requirement: Child link issuance
Issuing a link SHALL require Delegate, and the holder chooses the whole collection or one article, the permissions, a lifetime of 1 to 36,500 days, and maybe a name.
If this lifetime passes the deadline of the presented link, the new link MUST end with it.
A request for more permissions, a wider scope, or a depth beyond four MUST be denied.
The presented link, its ancestors, and the new link are checked in the transaction that stores it.

#### Scenario: Link for contributors
- **WHEN** the owner issues a link to the whole collection with AddArticles, but without ReadArticles
- **THEN** its holder can add articles, but sees none, and no link that it issues can read them

#### Scenario: Request more than the presenting link allows
- **WHEN** a holder requests a permission that it lacks, the whole collection although its link is limited to one article, or a link below one at depth four
- **THEN** the request is denied and no link is stored

#### Scenario: Longer lifetime than the presenting link
- **WHEN** a holder whose own link expires in three days requests a link with a lifetime of 30 days
- **THEN** both links expire at the same time, and the response shows this deadline

### Requirement: Useless links
The web interface SHALL deny every well-formed request for a link below one that allows nothing besides managing links, because the new one could do nothing either and would only use up a place.

#### Scenario: Presenting link that can do nothing
- **WHEN** a holder requests a link below one that has only Delegate, or only Delegate and permissions without an effect, such as ChangeTitles without ReadArticles
- **THEN** the request is denied and no link is stored

### Requirement: Link to a missing article
A permitted request for a link to an article that no longer exists MUST store nothing, and its response SHALL say so, unless the limit of links is reached.
So a holder without ReadArticles can find out whether an article exists, but only if it already knows the random identifier.

#### Scenario: Article deleted in the meantime
- **WHEN** a holder requests a link to an article that was deleted after its form was loaded
- **THEN** no link is stored, and the response says that the article no longer exists

### Requirement: Names of links
A link MAY have a name of at most 100 characters, by which the holders who manage it recognize it.
It is checked and normalized like the title of an article, stored in clear text, and has no effect on what the link permits.
Whoever presents the link MUST NOT receive its name.

#### Scenario: Link with a name
- **WHEN** a holder issues a link with the name “Book club”
- **THEN** the name is stored with the link, and the holder of the link doesn’t see it

### Requirement: Limit of links
A collection SHALL store at most 1,000 links, including the owner link and expired links, and only the owner can issue one if there are 900 or more.
A permitted request at this limit MUST store nothing, and its response says that the limit is reached.
So a holder can use up the places of everyone except the owner, until links are revoked, and only by reaching the limit can it learn how many links there are and when one is revoked.

#### Scenario: Last free place
- **WHEN** two holders request links at the same time in a collection with one free place
- **THEN** the collection stores one of them, and the other request is told that the limit is reached, or that the collection is busy

#### Scenario: Excessive request to a full collection
- **WHEN** a holder requests a permission that it lacks in a collection that has reached the limit
- **THEN** the request is denied, just as in a collection with free places

### Requirement: One-time link display
The secret of each link SHALL consist of 256 new bits that trusted code takes from a cryptographically secure random generator, although no test can establish this.
The URL of an issued link is shown once, in the response to the request, and sending this request again issues another link.
Storage MUST keep only the hash of the secret, so no page or command can show this URL later, even if the response was interrupted.

#### Scenario: Response lost after commit
- **WHEN** the connection drops after the link is stored and before the holder sees the URL
- **THEN** a holder who can inspect and revoke this link can revoke it, but nobody can see its URL

### Requirement: Defaults for new links
By default, a link for a device of the owner SHALL expire after 90 days and have every permission on the whole collection except Delegate, InspectLinks, and RevokeLinks.
By default, a link to share SHALL expire after seven days and have only ReadArticles, or no permission if the presented link lacks it.
The holder MAY choose anything else within the limits of the presented link.
The purpose of a link is neither stored nor checked later.

#### Scenario: Share without changing the form
- **WHEN** a holder with ReadArticles submits the form for a link to share as the page offers it
- **THEN** the new link can only read, and it expires after seven days, or with the presented link if this is earlier

### Requirement: Time left until a deadline
A page that shows the deadline of a link SHALL show it in UTC, together with the time that was left when the Store read the link, or with a note that it has expired.
The time left SHALL be rounded down to days, below a day to hours, and below an hour to minutes, and the last minute is shown as less than a minute.
It does not change while the page stays open, and only the deadline decides whether the link is valid.

#### Scenario: Several days left
- **WHEN** a holder opens its page three days and twenty hours before its link expires
- **THEN** the page shows the deadline in UTC and that three days are left

### Requirement: Delegation controls issuance, not copying
Delegate SHALL control only who can issue new links.
Copying a bearer URL needs no permission, and the copy grants the same authority.
A copy of the URL that was sent for a one-time link works until somebody opens it.

#### Scenario: Holder without Delegate
- **WHEN** a holder without Delegate requests a link
- **THEN** the request is denied

### Requirement: Descendant metadata inspection
Inspecting links SHALL require InspectLinks and show the links below the presented one, also expired ones, and no others.
Each appears with its name, permissions, scope, and deadline, and with the listed link below which it was issued, if any, so the holder can decide what to revoke.
The title of an article to which a link is limited MUST appear only if the holder may read this article.
Inspection MUST NOT reveal a bearer URL or anything about the presented link, its ancestors, or its siblings.

#### Scenario: Inspection grants no Read
- **WHEN** a holder with InspectLinks but without ReadArticles opens a list that contains a link to one article
- **THEN** the list shows nothing of the article and names the scope only as one article

### Requirement: Subtree revocation
Revoking a link SHALL require RevokeLinks and delete this link and all links below it in one transaction.
It MUST only reach links below the presented one, and so never the owner link.
After the commit, every operation of a deleted link that reads or changes data MUST be denied, while one that was ordered before may finish, and nothing recalls data that was already delivered.
All other links stay as they are, and no operation ever changes the parent of a stored link.

#### Scenario: Attempt to revoke an ancestor
- **WHEN** a holder tries to revoke its own link, an ancestor, or a sibling
- **THEN** the request is denied and nothing is deleted

#### Scenario: Edit after revocation
- **WHEN** an ancestor of a link is revoked, and the holder of this link then submits an edit
- **THEN** the edit is denied
