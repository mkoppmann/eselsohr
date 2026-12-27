# Eselsohr

![Badge for CI workflow status](https://github.com/mkoppmann/eselsohr/actions/workflows/ci.yml/badge.svg)
[![OpenSSF Scorecard](https://api.securityscorecards.dev/projects/github.com/mkoppmann/eselsohr/badge)](https://api.securityscorecards.dev/projects/github.com/mkoppmann/eselsohr)

Eselsohr is a self-hostable bookmark manager for storing web articles.
Read them later or share access to your collection.
It’s still in an early stage of development and not ready for production.

There are no user accounts: whoever has a link has its access.
The owner URL of a collection allows everything, so keep it as safe as a password.
With it, you can create links that allow less, for example only reading for a week or adding a single article, and revoke them again.
Whoever opens a one-time link gets a new address, and the sent one stops working, so nobody can use it later from the history of a chat.

These screenshots show the page of an owner, the form for a new link, and what this link opens on a phone with dark colors:

<p>
<img src="docs/screenshots/phone-light.webp" width="32%" alt="A collection with a search, unread articles, and buttons to mark each one as read, to share it, and to edit it">
<img src="docs/screenshots/share-phone-light.webp" width="32%" alt="A form with a checkbox for each permission, of which only reading is checked, and with fields for the number of articles to add and for the days until the link expires">
<img src="docs/screenshots/shared-phone-dark.webp" width="32%" alt="The same collection with the date on which the link expires, and without any button to change an article">
</p>

This page describes Eselsohr 2, a rewrite that can’t open the collections of version 1.
[Version 1](https://github.com/mkoppmann/eselsohr/tree/0ea57063ffea77251e83331b81a1fe87cf4294f0) shows the code base before LLMs touched it.

## Try Eselsohr

If you have [Nix installed](https://nixos.org/download.html) with [Flakes support](https://nixos.wiki/wiki/Flakes), these commands start Eselsohr on your own machine:

```shell
export ESELSOHR_DATA_DIR=$HOME/eselsohr-data ESELSOHR_PUBLIC_ORIGIN=http://127.0.0.1:6979
mkdir -p "$ESELSOHR_DATA_DIR/collections"
nix run github:mkoppmann/eselsohr -- create-collection
nix run github:mkoppmann/eselsohr -- serve
```

The first build takes some minutes, because Nix compiles most of the dependencies.
Once the server runs, open the owner URL that `create-collection` printed.

[Installing Eselsohr](docs/installing.md) and [operating Eselsohr](docs/operating.md) describe how to run it on a server.

## Architecture

Eselsohr is used as a research playground for [capability-based security](https://en.wikipedia.org/wiki/Capability-based_security) in the context of web applications.

Common web applications use authentication with cookies or HTTP headers to enable identity-based authorization.
This has certain disadvantages, some of them are listed in the description of the [Waterken Server](http://waterken.sourceforge.net/web-key/).

In Eselsohr, authorization works with capabilities.
A capability is a shareable, unforgeable token that references a collection or one of its articles, including the associated set of access rights.
Each link contains such a token, of which the server only stores a hash.
A new link can’t have more rights, a wider scope, or a longer lifetime than the one it was created with, and revoking a link also ends all links that were created with it.

The application tries to incorporate the [Principle of Least Privilege](https://en.wikipedia.org/wiki/Principle_of_least_privilege) wherever it can.
Each collection is stored in its own SQLite database, so in theory, an SQL injection would only reach the collection of the link that an attacker has.

Eselsohr is written in the programming language [Haskell](https://www.haskell.org/).
Although it’s never explicitly called one, Haskell is a great language to implement capability-based techniques, as functions are pure and global state is rarely used.
But within the IO data type, any side-effect can happen.
The libraries of Eselsohr 2 therefore never choose the clock, the network, or a directory themselves, but get them as arguments.
This limits mistakes, but doesn’t stop somebody who controls the whole process.

These pages explain more:

* [Architecture](docs/architecture.md): how the parts of the application work together.
* [Security model](docs/security-model.md): how links are checked and protected, and what this can’t prevent.
* [Repository structure](docs/repository-structure.md): where to find everything, and where to start reading.

The [specs](openspec/specs/) describe the behavior of Eselsohr 2 in detail.
[AGENTS.md](AGENTS.md) explains how to work on the code.
