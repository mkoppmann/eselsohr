# Design

## Context

The pure operation policy decides IssueChild, InspectLink, RevokeLink, and DeleteCollection, and structural validation allows management of expired descendants whose parent links and delegation limits remain valid.
The schema stores grants with an immutable parent ID, a nullable article scope, a finite deadline for children, an optional petname, and a 32-byte token hash.
Deleting a grant cascades to its descendants and permission rows, and a unique index allows at most one root.
Bearers use the canonical `v2.<base64url-uuid>.<base64url-secret>` format, and storage keeps only the collection-bound SHA-256 digest of the secret.
Migrations are deferred.

### Legacy evidence

The old model has `SharedRef` as a category, not an immutable parent relation; see [Capability.hs](https://github.com/mkoppmann/eselsohr/blob/0ea57063ffea77251e83331b81a1fe87cf4294f0/src/Lib/Domain/Capability.hs).
There is no grant tree establishing descendant ownership, inherited expiration, or cascading revocation, and UI restrictions on resharing do not supply that model.

In [Page.Shared](https://github.com/mkoppmann/eselsohr/blob/0ea57063ffea77251e83331b81a1fe87cf4294f0/src/Lib/Ui/Web/Page/Shared.hs), `getSharedLinks` filters capabilities by a caller-supplied category predicate.
In [ShareArticle.query](https://github.com/mkoppmann/eselsohr/blob/0ea57063ffea77251e83331b81a1fe87cf4294f0/src/Lib/Ui/Web/Page/ShareArticle.hs), authorization to share one article is followed by `getSharedLinks colId Cap.isSharedArticleRef`, whose predicate does not restrict the results to that article or the issuing capability.
[UnlockLink.fromDomain](https://github.com/mkoppmann/eselsohr/blob/0ea57063ffea77251e83331b81a1fe87cf4294f0/src/Lib/Ui/Web/Page/ViewModel/UnlockLink.hs) reconstructs usable bearer links.
This is an authority-discovery concern, not merely a presentation defect: access to another grant can defeat attenuation or the intended effect of revoking the originally presented grant.

[Accesstoken.hs](https://github.com/mkoppmann/eselsohr/blob/0ea57063ffea77251e83331b81a1fe87cf4294f0/src/Lib/Ui/Dto/Accesstoken.hs) encodes collection and capability UUIDs as CBOR and Base32, with no independent hash-only secret store.
Its `Show` instance emits the bearer representation.
`decodeFromBase32` checks the outer encoding, but `toReference` later uses partial `deserialise`, so a syntactically valid Base32 string is not necessarily a valid token payload.

`Page.Shared.lookupReferences` loads a collection's capabilities, resolves the supplied ID, and checks expiration.
`capStillValid` treats equality with the deadline as valid, whereas the replacement uses the approved strict `now < expiresAt` rule.
That check is separate from later reads and writes, so it does not make a previously issued witness fresh at mutation time.

`Command.createUnlockLink` in [Command.hs](https://github.com/mkoppmann/eselsohr/blob/0ea57063ffea77251e83331b81a1fe87cf4294f0/src/Lib/App/Command.hs) constructs a capability with `defaultArticlesRef`.
Permission to create such links therefore carries indirect article authority; describing it as only administrative authority hides what the holder can obtain.

| Existing mechanism | Classification | Reason |
| --- | --- | --- |
| Bearer capabilities | KEEP | Preserve possession-based sharing, but replace encoding/storage and add ancestry, bounded attenuation, revocation semantics. |
| SharedRef categories and reusable-link discovery | REPLACE | Immutable parent graph, descendant metadata only, one-time secrets. |

## Goals / Non-Goals

**Goals:**

- Real issuance, inspection, revocation, and deletion whose negative paths and races are tested with real transactions and HTTP boundaries.
- Link management that never becomes a way to discover other usable authority.

**Non-Goals:**

- Preventing holders from copying their own bearer URLs; possession is authority until expiration or revocation.
- Rollback protection against restored backups, which would need external trusted state.

## Decisions

### Owner link, device links, and shared links

Keep a long-lived, bookmarkable owner link for management and for issuing the links that are used every day.
The root has all eight permissions and no expiration; every child has a finite deadline, with equality to that deadline already expired.

The owner gets two forms, one for a link to a device of the owner and one for a link to share.
Both issue a link through the same operation and accept the same lifetimes, but they start with different values:

| Form | Lifetime | Permissions and scope |
| --- | --- | --- |
| Own device | 90 days | the five article permissions on the whole collection; the owner can add Delegate, InspectLinks, and RevokeLinks |
| Share | seven days | ReadArticles, if the presenting link has it; the holder chooses the scope and further permissions among its own |

A device link that expires every week would push the owner back to the owner link, which is the one to protect.
A lost device then exposes the articles for up to 90 days, unless the owner revokes its link, but by default no way to issue or manage links.
Two forms are used, because without JavaScript a single form couldn’t change the lifetime that it shows with the selected purpose.
The purpose isn’t stored and has no effect after issuance, unlike the legacy `SharedRef` categories.
A delegated holder only gets the form to share, and a default never exceeds the deadline of the presenting link.
The attenuation validator knows none of these defaults and accepts any finite deadline no later than the parent’s.

The owner can manage descendants; root revocation and replacement belong to the future CLI reset, which revokes the old tree and issues a new one-time owner URL.

### The page with the forms

`GET /b/<bearer>/link` shows the forms, and with the parameter `article` the form for a link to one article.
Browsers keep this address after a link was issued, so opening it again leads to the forms and not to the new URL.

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Place | a page of its own; folded forms on the holder’s page | A page of its own. A form for each listed article would add about 1 KB for each of 50 articles, and the link list of slice 5 needs a page anyway. It costs one more tap. |
| Selection of an article | a button at each article; a list of titles in the form | A button, because the form can then use words for one article, and nobody has to find a title twice. |
| Markup of this button | a button that belongs to one form for the whole page; a link | One form, whose buttons only contain the identifier of their article. A link would repeat the bearer and exceed the size that the design of the pages allows. |
| Permissions in the share form | a checkbox for each article permission, and one for the three about links; eight checkboxes; presets such as “read only” | A checkbox for each article permission, since every combination of them can make sense. InspectLinks and RevokeLinks only reach links below the holder’s own, so they add nothing to what Delegate already exposes, and three checkboxes would need three explanations. A request can still name them separately. |
| Permissions that need another one | an explanation in the form; a rejection | An explanation. Changing titles or the read state needs reading too, but the policy accepts a link that has one without the other, and the page of the new link shows what it permits. |
| Permissions that no new link could use | leave them out; show them disabled | Leave them out: AddArticles in the form for one article, the changes that need reading if the holder can’t pass on ReadArticles, and the permissions about links if nothing else remains. |
| Lifetime | a number field with a minimum and maximum; a list of lifetimes | A number field, which allows every lifetime and shows the default. The browser checks the value, so a value beyond the limits reaches the server only from other clients, which get the page for an undecodable form. |

The page of the bearer opens this page with a form that uses GET, because it only shows something, and the form contains the list and its page as hidden fields.
To make room for a button at each of 50 articles, the identifiers of the titles are shorter, and the read state is the value of its button instead of a hidden field.

The words of the form complete the sentence “Whoever has the link can …”, because a link works for everyone who has it, and that is what a holder has to understand before sharing one.
They say that the read state is the same for everyone, since readers of other applications expect one of their own.

A holder whose own link is limited to one article gets the form for this article, whatever the address says.
A holder without ReadArticles sees no articles and therefore no buttons at them, but can share the whole scope of its link.
If the article in the address no longer exists, or the identifier is malformed, the page says so and has no form, because a form for the collection in its place would share more than the holder chose.
Without ReadArticles, the page can’t know whether the article exists, so it shows the form, and the request then fails.
A holder who can’t issue links, or whose links would allow nothing, gets its own page at this address, like at the targets of the other forms.

The address also contains the list and its page, so that the way back leads to the same place.
A request that creates no link, because the article is gone or the limit is reached, still leads to the holder’s page with a message and not back to the form, since no other input would help.

### Permissions without effect

A grant without Delegate, or at depth four, can’t have links below it, so Delegate, InspectLinks, and RevokeLinks have no effect there.
The description of a grant leaves them out, and it also names the permissions that a link below this grant could have, from which the forms take their choices.

| Alternative | Reason against it |
| --- | --- |
| Return the depth | The page would have to know the rule about the depth, which belongs to the policy. |
| Reject such permissions during issuance | The policy would depend on more than the bounds of the parent, and a request for all permissions would fail only at the last depth. |
| Offer them and explain that they have no effect | Every holder would have to read about a limit that hardly anyone reaches. |

With this, a holder who can issue links can tell whether its own is at depth three.
This is accepted, because it could already find out its depth by issuing links below each other.
Nobody else learns anything, since the description of a grant at depth four is the same as without Delegate.

The Store doesn’t judge the other permissions, whose use depends on the scope and on the page.
The page leaves out those that need another permission or the whole collection.
If only permissions about links remain, the link can do nothing, and neither can any link below it.

### Names of links

Two links with the same settings look alike in the link list, so a holder can give each one a name, such as “Phone” or “Book club”.
It follows the rules of a title, so it has a visible character and no control characters, but it is limited to 100 characters, because it stands beside the permissions on a phone.
The name goes into the `petname` column, and no operation returns it to the holder of the link, for whom it could be an unwelcome surprise.
A link without a name stays valid, because a required one would only be filled with something meaningless.

### Collection quota

An add-only link lets its holder add articles without seeing them, and without a limit it could fill the disk and slow down every page of the owner, for which the database counts and orders all articles.
A collection therefore holds at most 5,000 articles, unless the operator sets another quota in `ESELSOHR_COLLECTION_QUOTA`.
Since titles and URLs have their own limits, this also bounds the space that articles take.
A default of 1,000 would be too low, since a single owner seems likely to reach it over the years.

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Who sets it | the operator, for all collections; a constant; the operator, for each collection | The operator, for all collections, because the right number depends on the machine. A quota for each collection would need a place to store it and a command to change it. |
| Accepted values | any positive number; also zero for no limit; a range | Any positive number, read without a fixed size, because a large one could otherwise wrap around. Zero could mean no additions or no limit, so it is malformed. An upper bound would only restrict the operator, who is trusted. |
| Collection above the quota | reject additions; refuse to start; delete articles | Reject additions until enough articles are deleted. Refusing to start would lock out every owner because of one collection, and the operator can’t know which articles matter. |
| What is counted | articles per collection; articles per link | Per collection. A limit per link would need a stored origin for every article, and issuing more links would raise the total. The cost is that a contributor can use up the quota, until the owner revokes the link and deletes articles. |
| Order of the checks | authority, quota, stored URL; authority, stored URL, quota | Quota before the stored URL. Otherwise a full collection would accept a stored URL and reject a new one, which tells an add-only holder which URLs are stored. |
| Response | 409 with the holder’s page; the usual receipt | 409 with a message and the submitted values. A receipt for an article that was not stored would mislead the contributor. |

The count and the insertion run in the same write transaction, so simultaneous additions can’t exceed the quota.
The executable passes the quota to the Store in the `CollectionHost`, next to the directory, the clock, and the random generator, so web code can’t choose it and tests can use a small one.
A holder without ReadArticles learns from one response only whether the collection is full.
With enough additions it learns more: it can count the free places, which gives the number of articles if it knows the quota, and at the last free place, it can test URLs until one of them isn’t stored.
This works again whenever a place becomes free, through a deletion or a higher quota.
It is accepted, because the owner sees the articles that fill the collection, although not the URLs that were guessed correctly, and hiding it would need a separate allowance for every link.
The Store reports a full collection as a result of the addition, like a stored URL, but to every holder who may add.
A separate kind of failure would need its own type, because no other operation can fail this way.

The time of the count grows with the number of articles, to less than 0.1 ms for 5,000 articles with ordinary URLs.
An add-only holder who submits its own URL again and again can therefore estimate from many times how many articles there are, and the owner doesn’t see it.
This is accepted too, because an estimate reveals neither titles nor URLs, and a stored counter would be a second value that every change of the articles has to keep correct.

### Issuance

One write transaction loads the acting grant, proposes the child, validates the whole chain with it, and stores its metadata, permissions, and hash.
Only the response to this request contains the new URL.
The secret has 256 bits from a CSPRNG; a password-style slow hash is unnecessary for a uniformly random secret.
Secret and ID generation stay within the trusted issuance operation, which receives the generator from the executable; application code gets no capability for random values.
An interrupted response does not justify storing a recoverable bearer: the holder can issue another link, and whoever may inspect and revoke links below the presenting one can remove the unseen grant.
Parent and child IDs used by the interface are metadata, not secrets.
Issuance follows D3 with its own sealed request, and the policy validates the complete proposed chain, including rejection of any reused ancestor ID.

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Input | permissions, the whole collection or one article, a lifetime, and an optional name; a complete grant | The caller can’t choose what only the transaction knows: the parent, the depth, the deadline, the identifier, and the secret. The policy still checks the finished grant, so a mistake in the proposal can’t store a wider one. |
| Lifetime | whole days from 1 to 36,500; a deadline | Days, because the web component has no clock, and a date would need a timezone. The upper bound keeps the year of each deadline at four digits. The deadline counts from the time of the transaction in whole microseconds, since storage can’t represent a finer one and the checked grant has to be the stored one. |
| Lifetime beyond the presenting link | shorten it; reject it | Shorten it to the deadline of the presenting link, and show the resulting deadline. A holder with a link of seven days would otherwise be rejected with the default of seven days, because its own link is always a little older. Permissions and scope aren’t reduced silently: a request beyond them is denied. |
| Scope in the request | a required choice between the collection and one article; an article or nothing | A required choice, because a lost or malformed article would otherwise widen the link to the collection. |
| Missing article | a result of its own; a denial | A result, because the holder may have read the page before someone deleted the article. A holder without ReadArticles can thus test whether an article exists, but only one whose random identifier it already knows. |

### Number of links

A holder with Delegate can issue links as fast as the server answers, and each one takes space, prolongs deletions, and appears in the list of its ancestors.
A collection therefore stores at most 1,000 links, including the owner link and expired ones, which stay until someone revokes them.
The last 100 places are left to the owner, so that no other holder can keep the owner from issuing links.
Both numbers are constants, because the right ones depend less on the machine than the quota of articles does.
One new link a day reaches the limit after almost three years.
If expired links didn’t count, a holder could fill the disk with short-lived ones, and removing them automatically would hide them from the list.

They count the links of a collection, since a limit for the children of each link would still allow its fourth power over four levels.
The cost is that one holder can use up the places of all others, and each place that becomes free, until the owner revokes its link, which removes everything below it.
The link list therefore shows below which link each one was issued, because this holder is otherwise hard to find among 900 similar entries.

A holder whose own link can do nothing gets no links either, although it has Delegate.
The page that showed this link to its issuer said that it can do nothing, and using up the places of others would contradict that.
The web component decides this, because it depends on the use of the other permissions, which the Store doesn’t judge.

Like the quota of articles, the limit is checked after the authorization in the transaction that stores the link, and before the lookup of the article.
A holder who reaches it can tell from the number of its own links how many others there are, and notices whenever one of them is revoked.
By issuing links below each other until this is denied, a holder also learns the depth of its own link.
Both are accepted, because they tell nothing about the holders or the permissions of other links.

### The page with the new link

The response to the POST request shows the URL directly, unlike the other mutations, which redirect.
A redirect would need the secret in its address or in storage.
Reloading this page sends the form again and issues another link, about which browsers warn.
The URL is formed from the public origin and never from the Host header.

The page also describes the grant that the Store returned, in the words of the form, so that a holder notices a wrong choice before passing the link on.
Only the name comes from the request, since the Store doesn’t return it.
The title of the article is missing for the same reason, and the heading only says that the link is about one article.
The page leaves out what a link can’t do for lack of another permission, such as changing titles without reading, because the list would otherwise promise something that the policy denies.

### Delegate and copying

Delegate allows issuance of a subset; it never creates a right absent from the parent.
Copying the parent's own bearer URL remains possible without Delegate.
A holder who can mint a Read capability can obtain Read authority, even if an interface calls this only management; the single permission set keeps that explicit, unlike the legacy unlock link.

### Add-only contribution

The owner can issue a link with AddArticles alone, for contributors who submit articles without reading others.
The contribution uses the protected add and add-only receipt from `add-manual-bookmark-web`, and an add-only grant cannot issue a child containing Read.
Such a link needs no form, page, or stored purpose of its own, because the owner can choose adding without reading in the form to share, and the page of a bearer shows only what its grant permits.

The receipt is the same for a new and a stored URL.
The accepted differences that a contributor can still notice are described under [Collection quota](#collection-quota), [Issuance](#issuance), and [Number of links](#number-of-links), and in the [risks of `add-manual-bookmark-web`](../2026-12-25-add-manual-bookmark-web/design.md#risks--trade-offs).

### Inspection

Link lists return only permitted target metadata, without reconstructing bearers or returning ancestor or sibling grants as reusable alternatives.
InspectLinks permits viewing grant metadata, and neither it nor RevokeLinks grants article Read or recovery of the original URL.

The legacy pages list shared links without their permissions, so nobody can tell from the list what a link allows.
The list therefore names the permissions, the scope, and the deadline of each link.
A link to one article is shown with the title of this article only if the presenting link may read it, and otherwise as a link to one article.

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Shape | a tree, each link above those issued below it; a flat list that names the parents | A tree. It shows what a revocation removes, and since its top level consists of the links issued with the presenting link, nothing has to name this link. |
| Order | the newest first, by the order of the stored rows; by a stored time; by deadline | The newest first, so that a link whose URL never arrived is easy to find. A column for the time would only serve this order. |
| Owner link | left out; the first entry | Left out. The owner’s page already describes it, and it can’t be revoked. The policy lets the owner inspect it, but no operation does. |
| Amount | all links at once; one page from the database | All, because there are at most 999 of them, and the policy needs their paths and the page their numbers. The page shows 50 at a time. |
| Tree on the page | nested lists; one sequence, in which a link names the one it was created with | One sequence. Nested lists take width from a phone, and a page could begin in the middle of a tree. |
| Malformed link | fail the list as corrupt; leave the link out | Fail, as with a malformed article. Its chain is invalid, so nobody can use the link, but leaving it out would hide that it takes a place. |

The policy decides about every link that the query returns, so a link outside the subtree would fail the list instead of appearing in it.
It doesn’t know the titles of articles, so only the query and its tests ensure that each one belongs to its link and that the presenting link may read it.
Whether the presenting link can inspect links at all, and whether it can revoke them, are separate decisions, which come before any link is loaded, and which deny a link without Delegate or at depth four, in whose description these permissions don’t appear either.

### Time left

A deadline in UTC is exact, but most holders have to convert it, and a page knows their timezone only with JavaScript or a stored setting.
Pages therefore show “expires in 3 days” beside the exact deadline.
The time left is rounded down, since a link that ends earlier than announced is worse than one that lasts longer.

Every Store operation that returns a deadline also returns the time of its transaction, from which the page computes the time left.
For a new link, this is the time in whole microseconds from which its deadline was computed, since the time left would otherwise be a fraction of a microsecond below the chosen days and round down to one day less.
A clock for the web component was rejected, because this component has no other use for one, and a later reading would show a new link of seven days with six days left.
Whoever opens this link a moment later does read six days, which is accepted, because the exact deadline beside it stays the same.

### Revocation

Check descendant management authority and delete the selected subtree transactionally, relying on the schema's cascading parent references.
Apply the strict deadline rule, `now < expiresAt`; equality is expired.
An operation ordered before revocation may finish; one whose protected authorization occurs after revocation commits must fail.
Reload and check the grants for each operation, and do not change parent IDs automatically.
Revocation cannot recall bytes already delivered.

Revoking a link that no longer exists succeeds like the deletion of a missing article, because a second click would otherwise tell the owner that their own link is invalid.
A link that exists elsewhere in the collection is denied instead, so a holder could test whether an identifier exists.
This is accepted, since identifiers are random and appear only in the lists of the holders above a link.

The form of a revocation is folded at each entry of the list, like that of a deletion, and its checkbox says how many links end.
A page of its own could name these links, but it would cost another request for each revocation, and the list already shows them after the entry.

SQLite looks for the children of a deleted grant and for the grants scoped to a deleted article, and without an index on `parent_id` and `scope_article_id` it reads all grants for each of them.
The slice that issues links adds both indexes first, because it is the first that lets the number of grants grow.
The schema version stays 1, since nothing has been released.
Collections from before work without the indexes, only slower, but `add-offline-maintenance` compares the whole schema, so it will be able to neither migrate nor restore them, and their owners have to create them again.

### D5: a collection without grants and articles is deleted

An owner-only POST removes every article and every grant of the collection in one write transaction, and its receipt doesn’t depend on the owner URL, which is unknown from then on like any other bearer of the collection.
The file stays, with its identity and schema version, until an offline cleanup of `add-offline-maintenance` removes it.

There is no other mark of a deleted collection, because no other operation of the application leaves an intact file without grants:

- Creation installs the schema and the owner grant in one transaction, and an interrupted creation leaves at most a file without an identity and schema version.
- Revocation refuses the root, and deleting an article only removes the grants scoped to it, which the root never is.
- The root reset replaces the grant tree in one transaction and refuses a collection without a root.

A file that has articles but no grants was therefore damaged and not deleted, and the cleanup leaves it alone.
Deletion removes all rows of articles, grants, and permissions instead of relying on the cascade from the root, so it also reaches malformed rows and grants that no chain connects to the root.
SQLite follows a chain of at most 1,000 grants, so a longer one makes the deletion fail without any change; only a file edited outside the application can contain one.

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Mark of a deleted collection | absent grants and articles; a column or a schema version of its own | Their absence. A separate mark needs a schema change, and it could contradict the grants that authorization reads. Every operation that writes grants has to keep one root instead. |
| Removal of the file | offline cleanup; drain the requests, then delete at once | Offline cleanup. Deleting at once depends on proving that every handle is closed. The file stays longer, but without articles and grants. |

There is no time to undo a deletion, because the articles go with its transaction; only a backup can bring them back.
It uses the write settings of the other protected operations, since a power loss could otherwise restore the journal and with it the collection.
Like for them, durability after a power loss isn’t verified.
Never unlink a live database while other requests may still hold it.
File removal and backup retention must be explained separately from logical deletion.

### The page for the deletion

`GET /b/<bearer>/delete-collection` shows the owner what a deletion does, with the form that posts to the same address.
Any other holder gets its own page there, like at the targets of the other forms.

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Place | a page of its own, to which a link below the list leads; a folded form on the owner’s page | A page of its own. A folded form would look like those that delete a single article, and there is no room on the owner’s page to explain the difference. |
| Confirmation | a checkbox that the server requires; one that only the browser checks, as for an article; typing something | A checkbox that the server requires, because text browsers ignore the attribute that makes it mandatory, and nothing brings the articles back. Typing is tedious on a phone and adds little to a separate page. |
| Recognizing the collection | the number of its articles; a name | The number, because collections have no name, and an owner of several could otherwise choose the wrong one. |
| Receipt | a redirect to a public page; a page in the response | A redirect. Reloading a page in the response would send the form again, which is denied and looks as if the deletion had failed. It also replaces the owner URL in the address bar. |

A submission without the confirmation receives the page again, with 422 and a message at the checkbox, because a browser that ignores the attribute doesn’t say what is missing.
A second submission, for example after a double click, is denied, and the browser may then show the invalid-link page instead of the receipt.
This can’t be avoided, because a deleted collection can’t tell its former owner from anyone else, so the text of this page names a deletion as one of the possible reasons for everyone.
The number comes from the list of articles, so a damaged article on its first page makes the page of the deletion fail like that of the owner, although the deletion itself would succeed.
Damaged collections are left to the operator, who can remove the file.

## Risks / Trade-offs

- [A stolen link acts as its holder until expiration or revocation] → Default lifetimes, device links without link permissions, and descendant revocation; no account identity can distinguish a thief.
- [Revocation cannot retract downloaded data] → State the limit in the interface and operator guidance.
- [Restoring an old backup restores revoked links or a deleted collection] → Explain this limit; preventing rollback needs external trusted state that this design does not supply.
- [Link lists become an authority-discovery channel, as in the legacy application] → Return descendant metadata only and never reconstruct bearers.
- [A later operation leaves a collection without grants by mistake, and the cleanup removes its file] → The cleanup also requires that no articles are left, and the operations that write grants are tested to keep one root.
- [A delegated holder uses up the links of a collection] → The owner keeps places of its own and revokes this holder’s link, which makes room at once.
- [A deletion needs free space on the disk, up to about the size of the collection’s file] → The deleted contents are overwritten, so the database first copies them to its journal, from which it undoes an interrupted deletion. With too little space, the deletion fails without any change, and the operator has to make room first.
- [Races between revoke, edit, delegate, and delete] → Test them with barriers between real connections and authorize each operation inside its own transaction.

## Open Questions

- How an owner who loses the owner link recovers access, beyond the CLI root reset, is an open human choice.
- What backup retention operators should expect remains open.
