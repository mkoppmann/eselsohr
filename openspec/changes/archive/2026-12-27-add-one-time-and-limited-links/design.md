# Design

## Context

A grant stores the hash of its secret, its parent, its scope, its permissions, its deadline, and maybe a name.
Every operation loads the grant with its ancestors and checks them in its own transaction, and a write transaction excludes other writes.
Whoever holds only AddArticles must not find out which URLs a collection contains.

Applications for chats and mail request a link to show a preview or to look for malware, so a GET request says nothing about whether a person has seen the page.

## Goals / Non-Goals

**Goals:**

- The address in a sent message is worthless once the recipient has opened it, and the recipient notices if someone else was faster.
- A contributor can add as many articles as the sender allows, and not more by creating links or submitting twice at the same moment.

**Non-Goals:**

- Proving who opened a link, or preventing its recipient from passing on the new address.
- Counting views, edits, or deletions.

## Decisions

### One-time links

#### The same grant with another secret

Opening a one-time link replaces the hash of its secret and marks it as opened.
Everything else about the grant stays, so the access gets no more permissions, no wider scope, and no more time.

| Alternative | Reason against it |
| --- | --- |
| A child of the one-time link | It would need Delegate and one of the four levels, and the used link would keep a place among the 1,000. |
| A sibling, which replaces the one-time link | It would have another identifier, so a sender who revokes the one-time link from a list loaded before the opening would miss the new one. |

So the link has one entry in the list, and revoking it or an ancestor ends it, whether or not it was opened.

#### An unopened link permits nothing

The operation policy denies an unopened grant every operation except describing itself and being opened, and the grant can’t be the parent of another.
Because the policy decides, a page that forgets this state fails instead of showing articles.
The description of an unopened grant is a value of its own that contains only the deadline, so the compiler asks every page what to do with it.

Any link except the owner’s can be a one-time link, not only one for reading.
This needs no additional rule, and the link for a phone is also sent through a chat.

#### Repeated submissions

In Chromium, a double click on the button sends two submissions, and the browser shows the answer to the second one, unless the first arrives before the second click.
If the second submission were only denied, a double click on a slow connection would cost the recipient the link.

Therefore, the form on the page contains a random value of 32 bytes, which nothing stores.
The opening derives the new secret from this value with the HMAC of the library that already computes the stored hashes, keyed with the presented secret, and with a fixed prefix of its own.
For everyone who has the sent link, this value is the only secret, so it comes from the generator of the bearers and has no text representation either.
The same submission thus leads to the same access again, after a double click as well as after a lost response.
If two people open the link, their pages contain different values, so one of them gets the access, and the other the page for invalid links.

| Alternative | Reason against it |
| --- | --- |
| Deny the second submission | A double click can cost the link, as described above. |
| Offer the new secret itself in the page | Whoever opens the sent link first could submit its old secret when opening another one. The sent link would then seem to work, and its recipient would notice nothing. |
| Keep the sent link valid for another minute | Someone else could take over the access in this minute, and the check of every bearer would have to look for a second hash. |
| Remember the new secret in memory | The server would keep a usable secret beyond its response, and a restart would lose it. |

If the response is lost and the recipient closed the page, the access is lost too.
The list then shows an opened link, exactly as if someone else had opened it, and the answer is the same: revoke it and create another.

Two capabilities of the Store have three functions for this:

```haskell
-- For every page:
offerOpening :: Eff e OpeningValue

-- Only for the submission of the form:
openLink :: OpeningValue -> Eff e (Either Failure Text)
openedLink :: OpeningValue -> Eff e (Either Failure Text)
```

An `OpeningValue` is parsed like an identifier, so a malformed one receives 400 before any call of the Store.
`openLink` and `openedLink` return the new bearer, and the second one only describes its grant and changes nothing.
The handler of the submission describes the presented link first.
It opens an unopened one, and denies one that is usable already.
If the bearer is denied or the opening fails for any reason, it calls `openedLink`, so a repetition succeeds also beside the first submission, and so does an opening that was stored although its commit reported a fault.
If both fail, a fault of the opening wins over a denial, because the link may still be unopened.
An invalid bearer never waits for the write lock.

If the collection is busy or a fault remains, the page says to send the form again by reloading, because the link could be open already, and only this form then leads to the new address.

#### Redirect to the new address

After the opening, the browser is redirected to the new address, where a notice asks the recipient to save it, for example as a bookmark.
A page that only shows the new address, like that of a created link, would need another click, and its own address would be the one that no longer works.
Redirects already contain bearers, and nothing of Eselsohr or the documented proxies logs them.

Some chat applications open links in a browser of their own, from which the new address is easily lost.
The page of the unopened link therefore says that its button leads to a new address, and advises recipients in a chat application to go to their browser first.
It doesn’t say what the link permits, because a preview would show this to everyone in the chat.

An opened link gets the same page as every other invalid one, which also names this reason and asks to tell the sender if somebody else was faster, because keeping the old hash only for another page isn’t worth a second lookup.

#### One deadline

The access ends when the one-time link would have, because the sender chooses and sees one deadline, and one that depends on the opening would tell when this happened.
The address in the chat already stops working with the opening, and a sender who wants a shorter access can choose one day.

#### Whether, but not when

The list says whether a one-time link was opened, because a sender has to know this if the recipient couldn’t open it.
The time of the opening would help little and tell more about the recipient, so it isn’t stored, although whoever keeps looking at the list can find it out.

### Limited additions

#### A counter for each link

A grant with AddArticles can have a number of additions that are left, from 1 to 1,000 at first, and each addition decreases it in the transaction that stores the article.
Two submissions at the same moment run one after the other, so only one gets the last addition.

| Alternative | Reason against it |
| --- | --- |
| Count the articles that a link added | Each article would have to store its link, which tells the owner who added what, and a deleted article would give its place back. |
| Limit all submissions | Editing the same article ten times isn’t what a sender wants to prevent. |
| Remove AddArticles after the last addition | The holder’s page couldn’t explain why the form is gone. |

#### What counts

| Submission | Counts |
| --- | --- |
| New article | Yes |
| Stored URL, without ReadArticles | Yes, because the number would otherwise reveal that the collection contains the URL. |
| Stored URL, with ReadArticles | No, since the holder is told that nothing was added. |
| Invalid value, full collection, busy or damaged storage | No, unless a fault is reported although the article was stored |
| The same submission again, such as a double click, without ReadArticles | Yes, like the first one |

So everything counts that the holder’s page reports as received.
Once no addition is left, the Store says so before it looks at the quota or the URL, and nothing is fetched.
Like a full collection, this is a result of the Store and not a denial by the policy, which only knows that the grant is limited.

After a double click with a link for one article, a contributor sees the page of the used-up link.
It therefore says that another submission used the last addition, and shows the submitted URL and title, because this can also have been another person with the same link.

Not counting a repeated submission would need a record of what the link has added.

#### No AddArticles below a limited link

A link below a limited one can’t have AddArticles, so attenuation treats this permission as one that the parent lacks.

| Alternative | Reason against it |
| --- | --- |
| Count an addition for every limited ancestor | The number would then reveal the additions through other links, and not only those through copies of the same one. |
| Move a part of the number to the new link | It needs a second change of the parent and an answer to what a revocation gives back. |

The pages therefore refuse every link below a limited one that could only pass on AddArticles, as below one that can do nothing.

### Stored state and backups

Two columns of the grants contain the state of a one-time link and the additions that are left, both empty for other links, and always for the owner’s.
The schema changes without a new version, since nobody depends on stored collections yet.
An earlier Eselsohr must not serve these collections, because it opens them and ignores both columns.

A restored backup contains the state from its time.
A link that was opened since then works again at the sent address and can be opened by whoever has it, while the new address doesn’t work, and additions since then don’t count anymore.
Only trusted state outside of the backup could prevent this, as for revoked links, so [docs/operating.md](../../../../docs/operating.md#restoring-a-backup) has to say it.

## Risks / Trade-offs

- [A mail filter that also presses buttons uses the link up] → The recipient finds an invalid link, and the sender revokes it and creates another.
- [Someone who knows the sent link opens it first] → The recipient notices, and the list shows that it was opened.
  A sender whose own link can’t inspect or revoke links has to ask someone who can, as for every other link.
- [Someone who knows the sent link lures the recipient to a form with a value of their own, and so knows the new address] → They could as well open the link and send the new address, so this gives them nothing more.
- [The policy, the description, and the pages each have to know the unopened state] → The policy alone is enough to deny, and the tests try every operation with an unopened link.
