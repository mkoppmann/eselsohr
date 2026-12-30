# Architecture

Eselsohr is one executable, which answers requests with HTML pages or feeds and stores each collection in an SQLite file of its own.
It needs no database server and no JavaScript, and leaves HTTPS to a reverse proxy.

The [security model](security-model.md) explains how links are checked and protected, and the [repository structure](repository-structure.md) where to find everything else.
The reasons for this design are in the `design.md` of each [archived change](../openspec/changes/archive/), of which a later one can replace an earlier one.

## Components

Each of these directories is a component of the package, and Cabal lets it import only those to which an arrow leads:

```mermaid
flowchart TD
    app --> web & fetch & runtime & persistence & src
    web --> runtime & src
    runtime --> persistence & src
    persistence --> sqlite & src
    fetch --> src
```

- `src/`, the main library, contains the domain, such as articles, URLs, and the rules for links, as pure functions.
  It also defines the interfaces to storage and websites, [`Eselsohr.Store`](../src/Eselsohr/Store.hs) and [`Eselsohr.Fetch`](../src/Eselsohr/Fetch.hs).
- `sqlite/` contains bindings to the SQLite library of the system, which are the only calls to C in the application’s own code.
- `persistence/` reads and writes the SQLite files, and makes and restores backups.
- `runtime/` implements the interface to storage for the link of a request.
- `fetch/` implements the interface to websites, which finds the title of a page.
- `web/` turns requests into calls of these interfaces, and the results into pages and feeds, and validates the configuration.
  It doesn’t depend on `persistence/`, so it never sees SQL or a database connection.
- `app/` contains the commands, such as `serve` and `backup`.

## Capabilities in the code

The code follows the same idea as the links: whoever wants to do something needs a capability for it.
Importing a module gives no authority, so a function gets everything that it may use as an argument, and its type shows what this is.
For example, this function from [`Eselsohr.Web.Handler`](../web/Eselsohr/Web/Handler.hs) collects the content of a page:

```haskell
showPage :: (e <: es) => ArticleReader e -> View -> Maybe Focus -> DescribedGrant -> Eff es (Either Failure PageContent)
```

It knows what the presented link permits and can read articles, but it can’t change anything, open a file, or use the network.
The type `Eff` comes from the library [Bluefin](https://hackage.haskell.org/package/bluefin), and keeps a capability from being used after the request for which it was made.

Only [`Main`](../app/Main.hs) chooses the clock, the random generator, the network, and the directories, and passes them on.
Unrestricted `IO` is limited to it and to the modules that talk to SQLite, the network, and the web server.
Cabal, GHC, and the rules for HLint in [module-rules.yaml](../scripts/module-rules.yaml) check a part of this, and reviews have to find the rest, as the [module-authority spec](../openspec/specs/module-authority/spec.md) describes.

## From a request to a page

Adding an article without a title takes the longest way:

1. [`Server`](../web/Eselsohr/Web/Server.hs) receives the request from the web server Warp, and [`Route`](../web/Eselsohr/Web/Route.hs) finds the action for its path, here `/b/<bearer>/add`.
2. [`Runtime`](../runtime/Eselsohr/Store/Runtime.hs) turns the bearer, which is the part of the link after `/b/`, into the capabilities of the Store, such as `ArticleReader` and `ArticleWriter`.
3. [`Answer`](../web/Eselsohr/Web/Answer.hs) decodes the form, and passes on only the capabilities that this action needs.
4. [`Handler`](../web/Eselsohr/Web/Handler.hs) asks the Store what the link permits, and validates the values of the form.
5. [`Addition`](../src/Eselsohr/Fetch/Addition.hs) asks the Store whether it would accept the article, fetches the title of the page, and then adds the article.
6. The response is a redirect to the page of the link, or this page with a message and the submitted values if one of them is invalid or the article can’t be added.
   A denial or a fault of the storage gives an error page instead.

Each operation on a collection opens its file, runs one transaction that checks the link again, and closes the file.
So no transaction is open during the fetch, and a link that is revoked meanwhile adds nothing.

## Storage

The link names the file of its collection, so there is no index of all collections.
Besides articles and tags, a file contains the grants, which say what each link permits.
[`Schema`](../persistence/Eselsohr/Store/SQLite/Schema.hs) defines the tables, and [`Codec`](../persistence/Eselsohr/Store/SQLite/Codec.hs) converts their rows to values of the domain and rejects malformed ones instead of repairing them.

Instead of using dependencies with unknown maintenance guarantees, we write our own minimal [bindings](../sqlite/Eselsohr/SQLite.hs) to SQLite that only provide what we need.
In return, we have to maintain them ourselves, and a mistake in one of these calls to C could corrupt memory, for which tests and reviews look in particular.
SQLite itself comes from the system, which also updates it.

Each article has a revision, which every change increases.
The forms that change an article contain the revision that their page showed, so one from an outdated page leads to a conflict and overwrites nothing.
Only a deletion ignores the revision.

The operations on one collection run one after another, and each link has only one place in this [order](../runtime/Eselsohr/Store/Runtime/Turns.hs), so a busy link delays each operation of another one by at most one of its own.
An import or an export of all articles needs more memory than a page, so only two of them [run at the same time](../web/Eselsohr/Web/Transfers.hs).

The other commands work on the same files, also while the server runs.
Only `restore` and `cleanup` need the collections for themselves, because they replace and remove files, and a [lock](../persistence/Eselsohr/Store/SQLite/Lock.hs) makes sure of this.
