# Design

## Context

Feed readers request an address again and again, some every few minutes, and show what is new.
Many run on the server of a company, others on a phone or on a server of the user.
They all store the address, and pass on parts of a feed, for example when their user shares an entry.

In Eselsohr, the address of a page is the only credential, and it expires.

## Goals / Non-Goals

**Goals:**

- Whoever learns the address of a feed can do no more than read the collection.
- The feed reader tells its user when a subscription has ended, and before a deadline also in advance.
- People can use a collection while many feed readers request it.

**Non-Goals:**

- Keeping the articles secret from the operator of a feed reader.
- Telling the sender of a link whether somebody subscribed.

## Decisions

### Links that only read

The feed belongs to the bearer that the feed reader presents, so it needs no other credential, and revoking the link also ends the subscription.
Only a link that permits reading the whole collection and nothing else has one, because many feed readers run on the server of somebody else.

| Alternative | Reason against it |
| --- | --- |
| Every link that can read the collection has a feed | Somebody who subscribes with the owner link would hand the collection to the operator of the feed reader, who could delete it. |
| A permission for reading only the feed | It would be a tenth one in the schema and the forms, and hide little more than the read state and older articles. |

This needs no new operation of the Store: the feed is the first page of the list of all articles, and `Eselsohr.Web.Offer` decides whether the link has one.
A link to one article has none, because nothing new appears there.

### A feed for each person

Whoever can pass on reading the collection finds “Create a feed link” below the list, and only enters a name and a lifetime.
The new link is an ordinary one that only reads, so the list of created links names it, and revoking it ends the feed of this person alone.
The page with the new link shows its URL and the address of its feed, because both give the same access in two representations.
This also applies to such a link from the form for sharing, unless it is a one-time link, which a feed reader couldn’t open.

From the list of a tag, the address of the feed keeps this tag.
The form says that the link still allows reading the other articles, because leaving the tag out of the address shows them.

The link expires after 90 days by default, like one for a device, because the feed reader has to get another one afterward.

### Atom

Atom declares whether a title is plain text or HTML, and requires a stable identifier and a time for each entry.
RSS leaves the first one open, so a feed reader has to guess and could take a title for markup.
JSON Feed is supported by fewer feed readers.

XML forbids U+FFFE and U+FFFF even as references, but titles and tags can contain them.
The feed replaces them with U+FFFD, because one title would otherwise break the whole feed.

### Read and unread articles

The feed contains the newest articles whether they are read or not.
With only the unread ones, a feed reader would miss what somebody marks before its next request, and a second feed of all articles would ask people to choose between two that look the same.

### Times

An entry has the exact time at which its article was added, although the page only shows the day.
Feed readers sort the entries of all feeds by it, so with the day alone, a new article would stand below older ones that they have already shown.
It is also the time of the last change, because nothing stores when an article was edited.
A feed without entries has a fixed time, since that of the request would change its `ETag` each time.

### Website and identifiers

If a feed names no website, Miniflux takes the address of the feed and shows it next to a shared entry.
The feed therefore names the start page, and leaves out its own address, which Atom only recommends.
Without a page there, the website would tell subscribers that their link isn’t valid.

The identifier of the collection is a part of each bearer, and that of an article is all that a link which only deletes articles lacks for deleting this one.
The identifiers in the feed are therefore SHA-256 hashes of that of the collection and what distinguishes the feed or entry, written as URIs of the scheme `ni` ([RFC 6920](https://www.rfc-editor.org/rfc/rfc6920)).
They are the same for every link to the collection.

### The end of a subscription

Seven days before the deadline, an entry appears that names it and says how to continue.
Feed readers show an entry once, so its text and time depend only on the deadline and don’t say how much time is left.
A link for seven days, the default, has this entry from the beginning.

After the deadline or a revocation, the address receives the invalid-link response with 404, which feed readers show as an error of this subscription.

| Alternative | Reason against it |
| --- | --- |
| 410 instead of 404, after which some feed readers stop asking | It would tell whoever tries an address that this link existed. |
| A feed with a last entry | It would need the grants of expired links and a second response for invalid bearers, and revoked links couldn’t have it. |

### Frequent requests

The `ETag` is a hash of the feed, so it needs no stored state and can’t be outdated.
A request with the current one still runs the whole operation, because the link has to be checked anyway, and only saves the transfer.

`Cache-Control: no-store` stays as on every page.
Miniflux and FreshRSS send `If-None-Match` nevertheless.

A feed takes as long as the page with the same articles, and the existing limits apply to it too.
Many requests with one link delay an operation of another link by at most one of theirs, and beyond about fifty at the same moment, they receive 503.
Requests with many links delay it by one of each, which is about a second for 200 links to a collection with 5,000 articles.
Other collections don’t notice this as long as the server has connections left.
A limit of its own would have to reject the feeds of some links to spare a holder this second.

## Risks / Trade-offs

- [The operator of a feed reader has the link and can read the collection] → The page says so beside the feed, and `docs/security-model.md` advises a link for each feed reader, which can be revoked alone.
- [A subscriber overlooks the entry about the end] → Until then, the page of the link shows its deadline, and afterward, the feed reader shows an error.
- [More than 50 articles are added between two requests] → A feed reader misses the older ones, which the collection still lists.
- [Whoever can add articles can add one whose title looks like the entry about the end, or enough of them to push out others] → They can mislead readers of the page in the same way, and the owner can revoke their link.
- [Some feed readers stop asking after a few errors, such as 503] → Only more than fifty requests with the same link at the same moment lead to them.
