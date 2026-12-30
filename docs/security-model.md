# Security model

Eselsohr has no accounts, so everything depends on the links: what they permit, how they are checked, and how they stay secret.
The [security-boundaries spec](../openspec/specs/security-boundaries/spec.md) states the threat model.

## Links

A link looks like `https://bookmarks.example.org/b/v2.<collection>.<secret>`.
The part after `/b/` is called a bearer, because whoever has it can use it.

- The collection is a random identifier, which only names the file and permits nothing.
- The secret consists of 256 random bits, which nobody can guess.

Instead of the secret, the file of the collection contains only a SHA-256 hash of both, so Eselsohr can show a new link only once.
Nothing in the file is encrypted, so whoever steals a backup can read all articles in it, and the names and permissions of the links.
The hash only keeps them from using the links on the server, for example to read later additions or to delete articles.

There are no cookies either.
Another website can therefore not use the access of its visitors, because it would need to know their link.

## Grants

The hash belongs to a grant, which says what the link permits:

- its permissions, a subset of `ReadArticles`, `AddArticles`, `ChangeTitles`, `ChangeTags`, `ChangeReadState`, `DeleteArticles`, `Delegate`, `InspectLinks`, and `RevokeLinks`
- its scope, which is the whole collection or one article
- its deadline
- for a one-time link, whether somebody has opened it
- if its additions are limited, how many are left
- its parent, the grant of the link with which it was created

No permission includes another, and changing an article also needs `ReadArticles`.
`InspectLinks` and `RevokeLinks` only reach the links below the one that has them.
The form for a new link offers these two only together with `Delegate`, as one choice to create further links.

The owner’s grant has every permission, no deadline, and no parent, and only it can delete the collection.
Every other link is somewhere below it:

- Owner: everything
  - Phone: everything except managing links, for 90 days
  - Book club: read articles and create links, for 30 days
    - Alice: read one article, for 7 days

Only a link with `Delegate` can create others, at most four levels below the owner.
A new link never has more permissions, a wider scope, or a later deadline than its parent, and can’t add articles if the additions of its parent are limited.
Revoking a link also ends those below it, so without the link of the book club, the one of Alice doesn’t work either.

[`Capability`](../src/Eselsohr/Capability.hs) contains the rules between a link and its parent, and [`Authorization`](../src/Eselsohr/Authorization.hs) decides what a link may do.
Both are pure, so the tests can try any grant at any time.

## Checking a link

Everything that a link can do is an operation, such as adding an article or listing the links, and runs in one SQLite transaction:

1. Check that the file is the one of the collection in the bearer, find the grant by the hash, and load its ancestors up to the owner’s grant.
2. Check that none of them has expired, and that none permits more than its parent.
3. Decide whether the grant permits this operation on this article or collection.
4. Seal the checked values in a request, whose type allows only this transaction to execute it.
5. Execute the request.

[`Authority`](../persistence/Eselsohr/Store/SQLite/Internal/Authority.hs) contains the first three steps, and for example [`Articles`](../persistence/Eselsohr/Store/SQLite/Articles.hs) the others.
An operation without any check doesn’t compile, or the lint check refuses it.
That it asks for the right permission is the task of its tests.
All steps see the same state, so nothing changes between the check and the execution.
The next operation checks the link again, so a revoked one can only finish what it has already begun.
The web interface also asks in advance what a link permits, for example to leave out forms, but this answer never replaces the check.

A malformed, unknown, expired, or revoked link gets the same page as one that submits something it doesn’t permit, and this page doesn’t tell the reason.
If the collection is busy or damaged, all of them get an error page instead, which confirms that the collection exists.

## One-time links

A sent link stays in the history of a chat or a mailbox, where it works for everyone who finds it.
A one-time link is worthless there once somebody has opened it, unless a backup from before is restored.

Until then, it permits nothing except opening it.
Only the button on its page opens it, so the preview of a chat doesn’t use it up, but a mail filter that presses buttons does.
The button replaces the hash of the secret, so of two people only one gets access, and leads to a new address with the same permissions and deadline.
The new secret is derived from the previous one and a random value in the page, which is another one each time the page is loaded, so only the same submission leads to the same address again, for example after a double click.

Whoever has the sent link can still be faster than the recipient, who then finds an invalid link.
The list of links says that somebody opened it, but not who, and revoking it ends this access too.
The new address works for everyone who has it, like any other link.

## Links that only add

With only `AddArticles`, somebody can contribute to a collection without seeing it.
The page shows no articles, and the response to an addition doesn’t tell whether the collection already contained the URL.
Many additions can still reveal something, for example through their times roughly how many articles there are, or whether a whole list of URLs is stored.
Whoever fills the collection also learns how many places were free, and at the last one, whether a certain URL is stored.

A link that adds articles can be limited to a number of them, for example to one.
The number belongs to the link, so everyone who has it shares the additions that are left, and sees when others use them.
The transaction that stores an article also decreases the number, so two people can’t both use the last addition.
Without `ReadArticles`, a URL that the collection already contains counts like a new one, because the number would otherwise reveal it.

## Feeds

A feed reader stores the address of a feed, often on the server of somebody else, and this address contains a link.
So only a link that permits reading the whole collection and nothing else has a feed, and whoever can pass on reading creates such a link for it.
Whoever runs the feed reader can still read the collection with it, also what is added later, until the link expires or is revoked.
If each person has a feed link of their own, revoking one doesn’t affect the others.

Feed readers show parts of a feed to others, for example a shared entry.
Apart from what the articles contain, a feed therefore contains neither its own address nor the identifiers of the collection and the articles, but hashes of these identifiers.
It tells at what time an article was added, while the page shows only the day.

## Keeping links secret

A link is an address, so it could end up wherever addresses are stored or sent:

- The server writes no access log, its messages never contain a link, and the documented reverse proxies don’t log the paths of its pages, with the exceptions in [the guide](operating.md#reverse-proxy).
- The pages forbid the browser to cache them and to send their address to other websites.
- The pages contain the link too, so these proxies don’t compress them, because their length could reveal a part of it, and write none to a temporary file.
- The content security policy allows no scripts and no resources from other addresses.
- The server doesn’t start with a public origin without HTTPS, unless its host is the machine itself, such as `localhost`.

A bookmarklet would show its link to the visited website, so [a phone or a browser](saving-pages.md) opens the filled add form instead.

The history of the browser, chat applications that show a preview of a link, and copies that people make are beyond the control of Eselsohr.
A link for each device, which expires and can be revoked, is therefore safer than the owner link, and a [one-time link](#one-time-links) is safer to send.

## Input from others

- Titles, URLs, tags, and names have types of their own, which only accept valid values, and the pages escape them.
- The text of all SQL statements is fixed, and values are only passed as parameters.
- Rows from a file are validated again, and a malformed grant permits nothing.
- The entries of an imported file have to fulfill the same rules as a submitted form, and the server only reads this file if the link permits the import.

If an article is added without a title, the server requests a page that somebody else chose, which could lead it to an internal service.
Therefore, [`Visit`](../src/Eselsohr/Fetch/Visit.hs) and [`Address`](../src/Eselsohr/Fetch/Address.hs) check each URL and all addresses of its host, also for every redirect, and only a checked address is connected to.
A fetch has limits for its time, size, and memory, and the rest of the code only learns the title, or that there is none.
A server in the operator’s network that has a public address still looks like any other website.

## What this can’t prevent

- Whoever gets a link can use it until it expires or somebody revokes it, or until somebody else has opened it if it is a one-time link.
  If this is the owner link, the operator can [replace it](operating.md#replacing-the-owner-link).
- Revoking a link doesn’t take back what somebody has already read, and restoring a backup undoes the revocations, the openings of one-time links, and the limited additions since then.
- The operator can read and change every collection, and so can an attacker who controls the process or the data directory.
  Types and separate files only limit mistakes.
  The NixOS module, the service for systemd, and the container keep such a process from changing other files, but not from using the network.
- The server can’t tell clients apart, so its limits for articles, links, connections, fetches, and imports apply to all of them together.
  Limiting a single client is left to the [reverse proxy](operating.md#reverse-proxy), which nginx does and Caddy doesn’t.
- If the clock of the server is set back, expired links work again.
