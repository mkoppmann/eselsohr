# link-sharing Specification

## Purpose
How holders share access through links below their own, how long these links live, what one-time links and limits of additions do, and how holders inspect and revoke links.

## Requirements

### Requirement: Child link issuance
Issuing a link SHALL require Delegate, and the holder chooses the whole collection or one article, the permissions, a lifetime of 1 to 36,500 days, and maybe a name, a limit of additions, and that it is a one-time link.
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

### Requirement: One-time links
Every link except the owner’s MAY be a one-time link, which permits nothing until it is opened.
Opening it SHALL replace its secret, so the sent URL stops working for good and a new one works, and change nothing else: the link keeps its name, permissions, scope, deadline, and parent, and takes no additional place.
Revoking the link or an ancestor therefore ends it, whether or not it was opened.

#### Scenario: Open a link
- **WHEN** a recipient opens a one-time link that can read the collection and expires in three days
- **THEN** the new URL can read the collection until this deadline and do nothing else, and the sent one receives the invalid-link response

#### Scenario: Opened after the list was loaded
- **WHEN** a holder loads the list of links, a one-time link in it is then opened, and the holder revokes it from this list
- **THEN** the new URL stops working

### Requirement: Opening needs a submission
Only the submission of the form on its page SHALL open a one-time link, and no GET or HEAD request, because applications for chats and mail request links on their own.
A program that also submits forms opens the link.

#### Scenario: Preview in a chat
- **WHEN** a chat application requests the page of a one-time link before the recipient does
- **THEN** the recipient can still open the link

### Requirement: Competing and repeated openings
If a one-time link is opened from several requested pages, exactly one of them SHALL lead to a new URL that works, or none if the link ends before or the storage fails.
A repetition of the successful submission MUST lead to the same URL again, for example after a double click or a lost response, as long as this URL is valid.
A recipient who can’t repeat it has lost the access, and the sender has to revoke the link and create another.

#### Scenario: Two people at the same moment
- **WHEN** two people request the page of a one-time link and submit its form at the same moment
- **THEN** one of them gets a URL that works, and the other the invalid-link response, or that of a busy collection

#### Scenario: Double click
- **WHEN** a browser sends the same submission twice and only shows the second response
- **THEN** this response leads to the URL that works, or, if the collection is busy, says to send the form again, which does

### Requirement: Limits of one-time links
A one-time link SHALL NOT be described as proof of who opened it.
Whoever has the sent URL can open it first, which the recipient notices, since the URL then doesn’t work, and a sender with InspectLinks in the list of links.
The new URL works for everyone who has it, like that of any link.
Nothing stores when a link was opened, but whoever has the sent URL or can inspect the link finds out by looking repeatedly.

#### Scenario: Pretend that nobody opened it
- **WHEN** someone opens a one-time link and then tries to make the sent URL work again, for example through another one-time link
- **THEN** the sent URL still receives the invalid-link response

#### Scenario: Someone else was faster
- **WHEN** a recipient reports that a one-time link doesn’t work, and the list says that it was opened
- **THEN** a sender with RevokeLinks can revoke it, which ends the access of whoever opened it

### Requirement: Links with limited additions
A link with AddArticles MAY be limited to a number of articles from 1 to 1,000 that it can add, and nobody can increase this number later.
A link below it MUST NOT have AddArticles, because it could add more.
If a request names a number but not AddArticles, the link can’t add anything, and the number is not stored.
For a link to one article, which can’t add anything either, the number has no other effect, and no page shows it.

#### Scenario: Link for one article
- **WHEN** a holder issues a link that can add one article, and its holder adds one and then submits another
- **THEN** only the first one is stored

### Requirement: Counted additions
Every successful addition SHALL count, also if a fault hides the success, in the transaction that stores the article, and no other submission.
Without ReadArticles, this includes one with a stored URL, because the number would otherwise reveal that it is stored, and so a repeated submission.
A deleted article gives no addition back.
Everyone who has the link sees the number, and so when others use it.
Once none is left, the link is used up, and an addition MUST store and fetch nothing.

#### Scenario: Stored URL without ReadArticles
- **WHEN** a holder with only AddArticles and two additions left submits a stored URL
- **THEN** one addition is left, just as after a new URL

#### Scenario: Stored URL with ReadArticles
- **WHEN** a holder with ReadArticles and two additions left submits a stored URL and is told that nothing was added
- **THEN** two additions are left

#### Scenario: Two submissions for the last addition
- **WHEN** two different URLs are submitted at the same moment through a link with one addition left
- **THEN** at most one of them is stored

### Requirement: Useless links
The web interface SHALL deny every well-formed request for a link below one that can pass on nothing besides managing links, because the new one could do nothing either and would only use up a place.

#### Scenario: Presenting link that can do nothing
- **WHEN** a holder requests a link below one that has only Delegate, or only Delegate and permissions without an effect, such as ChangeTitles without ReadArticles
- **THEN** the request is denied and no link is stored

#### Scenario: Presenting link with limited additions
- **WHEN** a holder requests a link below one that has only Delegate and AddArticles with three additions left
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

### Requirement: URL shown once
The secret of each issued link SHALL consist of 256 new bits that trusted code takes from a cryptographically secure random generator, although no test can establish this.
The URL of an issued link is shown once, in the response to the request, and sending this request again issues another link.
Storage MUST keep only the hash of the secret, so no page or command can show this URL later, even if the response was interrupted.

#### Scenario: Response lost after commit
- **WHEN** the connection drops after the link is stored and before the holder sees the URL
- **THEN** a holder who can inspect and revoke this link can revoke it, but nobody can see its URL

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

### Requirement: Time left until a deadline
A page that shows the deadline of a link SHALL show it in UTC, together with the time that was left when the Store read the link, or with a note that it has expired.
The time left SHALL be shown as an upper limit in whole days, for the last two days in hours, and for the last two hours in minutes.
It does not change while the page stays open, and only the deadline decides whether the link is valid.

#### Scenario: Several days left
- **WHEN** a holder opens its page three days and twenty hours before its link expires
- **THEN** the page shows the deadline in UTC and that it expires within four days

### Requirement: Delegation controls issuance, not copying
Delegate SHALL control only who can issue new links.
Copying a bearer URL needs no permission, and the copy grants the same authority.
A copy of the URL that was sent for a one-time link works until somebody opens it.

#### Scenario: Holder without Delegate
- **WHEN** a holder without Delegate requests a link
- **THEN** the request is denied

### Requirement: Descendant metadata inspection
Inspecting links SHALL require InspectLinks and show only the links below the presented one, also expired ones.
Each appears with its name, its place by age among equal names, permissions, scope, deadline, and additions left, whether a one-time link was opened, and the listed link below which it was issued, if any.
The title of a link’s article MUST appear only if the holder may read it.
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
