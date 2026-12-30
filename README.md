# Eselsohr

[![CI](https://github.com/mkoppmann/eselsohr/actions/workflows/ci.yml/badge.svg)](https://github.com/mkoppmann/eselsohr/actions/workflows/ci.yml)
[![OpenSSF Scorecard](https://api.securityscorecards.dev/projects/github.com/mkoppmann/eselsohr/badge)](https://api.securityscorecards.dev/projects/github.com/mkoppmann/eselsohr)

Eselsohr, German for dog-ear, is a self-hostable bookmark manager for web articles.
Read them later or share access to your collection, which contains their URLs, titles, and tags, but not their text.
You can import the bookmarks of a browser or another bookmark manager, and export them again.
It’s meant as a research playground and showcase for [capability-based security](https://en.wikipedia.org/wiki/Capability-based_security) in web applications, so don’t use it in production.

[Version 1](https://github.com/mkoppmann/eselsohr/tree/0ea57063ffea77251e83331b81a1fe87cf4294f0) shows the code base before LLMs touched it, and Eselsohr can’t open its collections.

There are no user accounts: whoever has a link has its access.
The owner link of a collection allows everything, so keep it as safe as a password.
With it, you can create links that allow less, for example only reading for a week or adding a single article, and revoke them again.
A one-time link only works for whoever opens it first and gets a new address, so nobody can use the sent one later from the history of a chat.
You can also give each of your friends a feed link, with which they see new articles in their feed reader.

These screenshots show the page of an owner, the form for a new link, and what this link opens on a phone with dark colors:

<p>
<img src="docs/screenshots/phone-light.webp" width="32%" alt="A collection with a search, unread articles, and buttons to mark each one as read, to share it, and to edit it">
<img src="docs/screenshots/share-phone-light.webp" width="32%" alt="A form with a checkbox for each permission, of which only reading is checked, and with a field for the days until the link expires">
<img src="docs/screenshots/shared-phone-dark.webp" width="32%" alt="The same collection with the date on which the link expires, and without any button to change an article">
</p>

## Capabilities instead of accounts

Common web applications use authentication with cookies or HTTP headers to enable identity-based authorization.
This has certain disadvantages, for example that another website can misuse the cookies that its visitors have for the application, and the description of the [Waterken Server](http://waterken.sourceforge.net/web-key/) lists more.

In Eselsohr, authorization works with capabilities.
A capability is a shareable, unforgeable token that references a collection or one of its articles, including the associated set of access rights.
Each link contains such a token, of which the server only stores a hash.
A new link can’t have more rights, a wider scope, or a longer lifetime than the one it was created with, and revoking a link also ends all links that were created with it.

The application tries to incorporate the [Principle of Least Privilege](https://en.wikipedia.org/wiki/Principle_of_least_privilege) wherever it can.
Each collection is stored in its own SQLite database, so in theory, an SQL injection would only reach the collection of the link that an attacker has.

The code follows the same principle.
Eselsohr is written in [Haskell](https://www.haskell.org/), which suits capabilities well, as functions are pure and global state is rarely used.
But within the IO data type, any side effect can happen.
The libraries of Eselsohr therefore never choose the clock, the network, or a directory themselves, but get them as arguments.
This limits mistakes, but doesn’t stop somebody who controls the whole process.

Instead of using dependencies with unknown maintenance guarantees, we write our own minimal [bindings to SQLite](docs/architecture.md#storage) that only provide what we need.

## Try Eselsohr

If you have [Nix](https://nixos.org/download/) with [Flakes](https://wiki.nixos.org/wiki/Flakes), these commands start Eselsohr on your own machine:

```shell
export ESELSOHR_DATA_DIR="${XDG_DATA_HOME:-$HOME/.local/share}/eselsohr"
export ESELSOHR_PUBLIC_ORIGIN=http://127.0.0.1:6979
mkdir -p "$ESELSOHR_DATA_DIR/collections"
nix run github:mkoppmann/eselsohr -- create-collection
nix run github:mkoppmann/eselsohr -- serve
```

The first build takes some minutes, because Nix compiles most of the dependencies.
Once the server runs, open the owner link that `create-collection` printed.

Without Nix, install the tools for building the [executable](docs/installing.md#executable), run `cabal update` in a clone of this repository, and use `cabal run eselsohr --` instead of `nix run github:mkoppmann/eselsohr --`.

## Documentation

* [Saving pages](docs/saving-pages.md): from the share menu of an iPhone or the address bar of a browser.
* [Installing](docs/installing.md): on NixOS, in a container, or as an executable.
* [Operating](docs/operating.md): reverse proxy, backups, updates, and other tasks.
* [Architecture](docs/architecture.md): how the parts of the application work together.
* [Security model](docs/security-model.md): how links are checked and protected, and what this can’t prevent.
* [Repository structure](docs/repository-structure.md): where to find everything, and where to start reading.
* [Specs](openspec/specs/): the behavior of Eselsohr in detail.
* [AGENTS.md](AGENTS.md): the commands and rules for working on the code, for people and agents.
