# Design

## Context

The legacy application fetches a submitted URL and extracts the first `h1`, not an article archive; see [the scraper](https://github.com/mkoppmann/eselsohr/blob/0ea57063ffea77251e83331b81a1fe87cf4294f0/src/Lib/Infra/Adapter/Scraper.hs).
`Command.createArticle` in [Command.hs](https://github.com/mkoppmann/eselsohr/blob/0ea57063ffea77251e83331b81a1fe87cf4294f0/src/Lib/App/Command.hs) calls the scraper before `canCreateArticles`, so an unauthorized add attempt can reach the network-fetch path.
[Uri.hs](https://github.com/mkoppmann/eselsohr/blob/0ea57063ffea77251e83331b81a1fe87cf4294f0/src/Lib/Domain/Uri.hs) checks schemes, ports, literal addresses, and the name `localhost`, but does not bind a DNS result to the actual socket.
It also exports its constructor and `unfilteredUri`, and the [controller](https://github.com/mkoppmann/eselsohr/blob/0ea57063ffea77251e83331b81a1fe87cf4294f0/src/Lib/Ui/Web/Controller/ArticleList.hs) uses unfiltered parsing in Dev and Test modes.
The validation even permits a missing scheme.

The production scraper calls Scalpel's ordinary `scrapeURL` with `MonadIO`.
The inspected code does not establish redirect revalidation, DNS-rebinding protection, public-address socket pinning, or application-specific response limits.
Literal-address validation tests cannot establish those properties.
The [HTTP test setup](https://github.com/mkoppmann/eselsohr/blob/0ea57063ffea77251e83331b81a1fe87cf4294f0/test/Test/Ui/Web/Controller/Shared.hs) starts asynchronous servers on fixed port 6980 without retaining and cancelling their handles, and bypasses production URI validation.
The legacy suite therefore does not establish the fetcher's restrictions.

The replacement’s `WebUrl` requires an absolute HTTP(S) URL with a nonempty host, no userinfo, and an omitted or default port; see [validated values](../../../specs/validated-values/spec.md).
It accepts local and private hosts without DNS or address classification, because URL syntax does not establish a safe network destination.
Protected operations check authority inside the transaction that executes their sealed request, as D3 requires.
Application code receives its authority as Bluefin capabilities, and the [module-authority spec](../../../specs/module-authority/spec.md) limits unrestricted IO to the executable and the adapters, of which the network handler becomes one.

## Goals / Non-Goals

**Goals:**

- Metadata for new articles without giving application code arbitrary network IO.
- Evidence from the real resolver and connector, not from a policy-only fake.

**Non-Goals:**

- Making URL parsing responsible for destination safety.
- A general HTTP client for other features.
- Reusing connections: a title rarely needs a second request to the same site, and each connection belongs to addresses that were checked for one request.

## Decisions

### A restricted PublicWeb interface

Expose metadata retrieval through a capability like those of the Store, with one operation:

```haskell
fetchTitle :: (e <: es) => PublicWeb e -> WebUrl -> Eff es (Maybe Title)
```

Application code never receives a connection manager or arbitrary `IO`.
It doesn’t learn either why there is no title, because it treats all reasons alike, and naming one would help a holder to explore the network of the operator.
The response time can still tell something about it.
The modules of the handler return a small ADT for the expected failures, on which its tests rely.

| Module | Content |
| --- | --- |
| `Eselsohr.Fetch` | the capability |
| `Eselsohr.Fetch.Address` and `Eselsohr.Fetch.Visit` | the pure policy of the next two sections, in the main library like the operation policy |
| `Eselsohr.Fetch.Title` | the search for the title, also pure and in the main library |
| `Eselsohr.Fetch.Addition` | the addition of an article with a fetched title, which uses this capability and the one to write articles |
| `Eselsohr.Fetch.Network` | the three actions of the operating system that reach the network, in a private library of its own, which the web component doesn’t depend on |
| `Eselsohr.Fetch.Connect` | connections to checked addresses, in the same library |
| `Eselsohr.Fetch.Http` | a whole fetch with its redirects and limits, and the handler of the capability, in the same library |

The modules of the private library are adapters in the sense of the module rules, so they have entries in `v2/.hlint.yaml`, which also restricts `Network.Socket` and the modules of the HTTP and TLS libraries to them.
The executable constructs the handler and gives it the network, the clock, and the certificates of the trusted authorities, since reading these takes the environment and the file system.
It also gives the web component the handler, or none if there are no such certificates, and the web component turns it into the capability of each request.

Do not catch all exceptions as success or fallback, and do not dump raw HTTP exceptions containing URLs and parameters into logs.
This replaces the legacy scraper’s broad network authority, classified REPLACE: a restricted PublicWeb handler with actual connector tests.

### Which URLs are visited

A visit starts with the submitted URL and continues with each redirect target, and both have to be a `WebUrl`.
This type already excludes other schemes, userinfo, and every port except the default one of the scheme, so there is no second parser whose rules could differ from the first.
A relative redirect target is resolved against the URL that answered with it, and every target is parsed like a submitted URL.

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Ports | 80 for HTTP and 443 for HTTPS; both for each scheme; any | The default of the scheme, because a `WebUrl` can’t express another one. A site on another port can’t be bookmarked either. |
| Redirect from HTTPS to HTTP | follow; fail | Follow. The title is untrusted text either way, and the site itself discloses the target. |
| The host of Eselsohr | refuse; fetch | Refuse it in the submitted URL and in redirects, compared with the host of the public origin. Such a URL usually contains a bearer, which must not leave the application. Another notation of the same IPv6 address is only refused after the lookup, as an address of the public origin. A URL that contains a bearer for another installation can’t be recognized. |

### Which addresses are public

The handler asks the resolver for every host, also for a literal address, and only classifies the resulting addresses.
The resolver accepts notations such as `http://127.1/` and `http://2130706433/`, so a check of the literal text would have to know all of them.

An IPv6 address is public if it is in `2000::/3`, from which all global addresses are assigned, but not in one of its special-purpose blocks.
This excludes local and multicast addresses together with those that contain an IPv4 address: mapped, compatible, and NAT64 addresses are outside of this range, and 6to4 and Teredo are special-purpose blocks in it.
IPv4 has no such range, so there every address is public that isn’t in a special-purpose block, multicast, or reserved.

The blocks are those of the IANA registries for [IPv4](https://www.iana.org/assignments/iana-ipv4-special-registry/) and [IPv6](https://www.iana.org/assignments/iana-ipv6-special-registry/), including the few that these call globally reachable.
None of them is meant for websites, and `192.0.0.9`, for example, reaches the nearest router that opens ports.
The metadata services of cloud platforms are in these blocks or in `fc00::/7`, with one known exception that needs an entry of its own: Azure uses the public address [`168.63.129.16`](https://learn.microsoft.com/en-us/azure/virtual-network/what-is-ip-address-168-63-129-16).

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Answer with public and other addresses | reject the name; connect to the public ones | Reject it. A private address shows that the host is part of an internal network, where its public address may be reachable without passing the firewall, which is common for IPv6. The cost is a missing title for sites with a misconfigured record. |
| NAT64 with one of the standard prefixes | reject; accept if the contained IPv4 address is public | Reject. A server that has only IPv6 and reaches the rest of the web through NAT64 gets no titles from sites without IPv6. |
| Source of the blocks | a table in the code; a library | A table of about 25 entries. `iproute` offers prefixes but no classification, and a new special-purpose block appears every few years. |
| Representation | a separate type; the one of `network` | A separate type, so that the policy needs no library that opens connections. The handler connects only to the value that the policy returns, whose constructor is private. |

The addresses of the server are refused too, and for IPv6 all others in the same `/64` as one of its interfaces, because services on the server or beside it may trust it, or be reachable for it without passing a firewall.
A redirect can name them easily, since every website learns the public address from which the server connects.
Of the public origin, only the addresses themselves are refused, since it can lead to a proxy elsewhere whose network contains unrelated websites.
The policy receives these addresses as an argument, so that one pure function makes the whole decision and the type of its result means that nothing is left to check.

This can’t recognize other public addresses in the operator’s own network.
For IPv4, these are all hosts beside the server.
For IPv6, these are other subnets, and the prefix of a NAT64 gateway if it isn’t one of the standard ones; such a gateway can translate it to private IPv4 addresses.
The same applies to services that a cloud platform offers only to its own servers under a public address, such as the [endpoints of Google Cloud](https://docs.cloud.google.com/vpc/docs/configure-private-google-access) for its APIs, but a fetch sends them no credentials.
Where this matters, the operator has to restrict outgoing connections.

### Enforce restrictions at the actual connection

The handler must enforce destination restrictions at the actual connection, including redirects and DNS behavior.
Parsing a URL does not establish that fetching it is safe.
It resolves the host of each visited URL once, connects only to the addresses the policy returned for this answer, and keeps the host name for SNI, the verification of the certificate, and the `Host` header; a second uncontrolled DNS lookup defeats the check.
These requirements are informed by the [OWASP SSRF guidance](https://cheatsheetseries.owasp.org/cheatsheets/Server_Side_Request_Forgery_Prevention_Cheat_Sheet.html), not a claim that a URL validator or stock HTTP manager establishes them.

The addresses of the server come from three sources:

- The address from which the operating system would connect to a destination. Connecting a UDP socket tells it and sends nothing.
- The destination itself, if a UDP socket can be bound to it. This works for every address of the server, also for one that isn’t the source of a connection.
- The addresses of the host in the public origin. Behind NAT, the server itself doesn’t have its public address, and this name usually leads to it.

`network` can’t list the interfaces of the server, and the package that can hasn’t been updated for years and doesn’t return the size of a network.
The first source therefore covers the `/64` of the interface from which the server would connect.
This is the one of the destination if it is beside the server, unless the address of the server in this network is deprecated or a route prescribes another source.
A network that is only routed to the server itself (AnyIP) isn’t recognized for IPv6.
A public address of a server behind NAT stays unknown if the public origin doesn’t lead to it.

If the public origin can’t be resolved, the fetch fails.
The resolver doesn’t tell if it got only the IPv4 or only the IPv6 addresses because a name server failed.
The handler therefore remembers every address that the public origin had since the start of Eselsohr.
Asking for each kind on its own would show a failure, but only in the text of the error message.
A destination to which the operating system has no route, such as an IPv6 address on a server without IPv6, adds no address of the server, since no connection could reach it either.
Any other error, for example because the process has no descriptors left, fails the fetch instead of leaving an address out.
On Linux, the settings `net.ipv4.ip_nonlocal_bind` and `net.ipv6.ip_nonlocal_bind` make every address of their kind look like one of the server, so a fetch from it fails.

The lookup of a name is a call into the C library, which nothing can interrupt, and with an unresponsive name server it can take half a minute.
It therefore runs in a thread of its own, and the handler gives up waiting for it at the end of the time limit.
At most eight lookups run at once, including those that nobody waits for anymore, and a further fetch fails.
So whoever controls a slow name server can keep others from fetching titles for a while, but not start any number of threads.
A resolver written in Haskell could be interrupted, but it would parse the answers of foreign name servers itself and ignore the configuration of the system.

An answer with more than 32 addresses is refused, since every one of them is compared with those of the server and can cost an attempt to connect.
The handler tries the accepted addresses in the order of the answer and gives each one except the last a second.
Otherwise, a single address that doesn’t answer would use up the time limit, for example on a server whose IPv6 network is broken.
Trying them at the same time would be faster, but takes more code and several connections per fetch.

SNI and the verification of the certificate use the host name without a dot at its end.
A host that is an address, in any notation, is verified as the address that the resolver returned, without SNI, which only allows names.
The standard for URLs reads a host as an IPv4 address if its last part is a decimal or hexadecimal number, and the handler does the same.

`tls` takes two things from its environment that the handler replaces.
Its defaults write the keys of every connection to the file that the variable `SSLKEYLOGFILE` names, and compare the validity of a certificate with the clock of the system instead of the one that the executable passes.

Two mistakes of the libraries need a workaround, and a test for each shows whether it still works.
`crypton-x509` evaluates the certificates of the authorities during a handshake, and if this handshake is cancelled, it stores the cancellation in their place, so every later one fails until a restart; the handler evaluates them at its start.
The connections of `http-client` have a finalizer that can close the socket while the last chunk is still awaited, so the handler makes the connections itself.

The libraries are `http-client`, with connections that the handler opens itself, and `tls`.
The author chose `tls` to avoid depending on too much C, although OpenSSL would add fewer packages.
Our own parser for responses would replace four packages, but such parsers are a frequent source of weaknesses.

### Requests and redirects

One function of `Eselsohr.Fetch.Http` runs a whole fetch.
It starts the visit, requests its URL over a connection of its own, and continues with the visit that `followRedirect` returns, so no caller can start again and get five more redirects.
The connection to a site that redirects is closed before the next one is opened.

The handler writes the request itself, since it always consists of the same lines, and a reader can then see everything that a website learns.
`http-client` only reads the response, through the function below its connection manager.
The manager would resolve names, reuse connections, follow redirects, store cookies, and read proxies from the environment, and each of these would need a setting that turns it off.
This function is in the internal module of the library, so an update can change it, which the compiler or the tests of the limits show.

### Pages

The last response contains a page if its status is 200 and its type HTML or XHTML.
A page with an error has a title too, such as “Not Found”, which isn’t the one that the holder wants.

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Compression | ask for none; decompress up to a limit | Ask for none, which removes a second limit and a decoder of untrusted input. A site that compresses regardless gets no title, because the handler takes the body as it is. None of 17 public sites did this in a trial, most of them about software. |
| A body beyond the limit | take the title from its beginning; fail | Take it from the beginning, since the title is near the start of a page, and longer pages exist: the front page of bitbucket.org has 1.1 MiB, with the title in the first one. The same applies to a body whose connection fails, so that the limit and a failed connection are treated alike. Only a last chunk without its end is lost, since `http-client` doesn’t return it. |
| The end of reading | read until the body ends; stop at the title | Read until it ends. Stopping would save time for long pages, but the search would have to start again with every chunk or remember its state. A site that sends its page slowly can exceed the time limit although its title has arrived. |

The limit replaces the one before the body at the same place, below TLS and HTTP, since `http-client` reads the trailers of a body in one call, however many there are.

### The title

The title is the text of the first `title` element, which browsers show too.
The legacy scraper uses the first `h1`, which a page can lack or use for the name of the site.

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Finding the element | a search of our own; `tagsoup`; a complete HTML parser | A search of about 70 lines that knows tags, attributes, comments, images, templates, and the elements whose content isn’t markup. It doesn’t repair pages with mistakes as browsers do, so these can lose their title or get another one. A wrong title is the worst that a mistake in it can cause, since every title is untrusted text and has to pass `mkTitle`. A library would be another dependency that turns the page into tags or a tree, of which only one element matters. |
| Encoding | UTF-8 only; the declared one | UTF-8 only, whatever the page declares. About [one percent of all sites](https://w3techs.com/technologies/overview/character_encoding) uses another encoding, and these only get a title if it consists of ASCII characters. Guessing would give unreadable titles, and the declared encodings need tables. |
| Character references | numbers and common names; all names of HTML | Numbers, and the names for the characters of XML and Latin-1 and for the usual punctuation. The numbers from 128 to 159 mean Windows-1252 as in browsers, because old pages write quotation marks and dashes this way. Another name stays in the title as it was written. |

The result is a `Title`, so the same rules apply as to one that a holder enters, and a page whose title breaks them has none.

### Random bytes

`tls` needs `crypton`, which also supplies the secrets of all links.
Its usual function, `getRandomBytes`, doesn’t return the bytes of the operating system unchanged: it expands a fresh key with ChaCha20, and any library can switch the whole process to a generator that stays in memory.
The executable therefore uses `getEntropy`, and `v2/.hlint.yaml` forbids the modules with other generators.

In version 2.3.6, `getEntropy` returns what the system call `getrandom` on Linux or `getentropy` on macOS writes.
Without this call, it reads `/dev/random` and `/dev/urandom`, and without any of them, it throws an exception instead of returning fewer bytes.
It doesn’t check that these files are devices, which only matters where `/dev` is wrong and the call is missing too, and Eselsohr trusts the operating system.
It never asks the processor itself, as version 1 did unless a flag turned this off.

No test can tell where random bytes come from, so an update of `crypton` needs another look at `Crypto.Random.Entropy` and its C code.
On Linux, `strace -xx -s 64 -e trace=getrandom` shows the secret of a new owner URL as the result of a single call.

### What the server needs at its start

The certificates of the authorities and the own host are the only things that fetching needs from the operator, and most servers already have both.

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Source of the certificates | `crypton-x509-system`; a list of usual paths in the executable; certificates inside of the executable | The library, which adds no other package. It knows the paths of Linux distributions and FreeBSD, asks macOS for the authorities that it trusts, and uses the certificates that `SSL_CERT_FILE` and `SSL_CERT_DIR`, or on Linux also `SYSTEM_CERTIFICATE_PATH`, name instead of those of the system. Certificates inside of the executable would only change with a new version of Eselsohr. They are read once, which takes less than a tenth of a second, so a new authority needs a restart. |
| No certificates | run without fetching titles; stop; fetch from sites without TLS only | Run and report it. Eselsohr is useful without titles, and the form then asks for one, whereas nearly every article would otherwise get the host. |
| Public origin with a host that no article could have | reject it for every command; run without fetching titles | Reject it. The two parsers only differ for names that IDNA 2008 forbids, and one rule for both means that the own host is always known. A server under such a name, for example one with an emoji, needs another one. |

There is no variable that turns fetching off, because a holder decides about each fetch by leaving the title empty.

### Limits

The numbers are constants for now, since a failed fetch only costs the title and nobody has asked for others: five redirects, five seconds in total including DNS and body reading, 100 response headers of up to 16 KiB each, 64 KiB before the body, one MiB of the body, 32 MiB of memory, and eight fetches at once.
Five redirects are enough for a shortened link to a site that first redirects to HTTPS, then to `www`, and then to the article.
`http-client` allows headers of 4 KiB by default, which a long content security policy can exceed.
A long page takes about 6 MiB of memory with TLS, and each redirect about 3.

The limit of 64 KiB belongs to the handler, because `http-client` counts neither interim responses nor lines that aren’t headers, and keeps the headers of any number of early hints.
It counts the bytes at the socket instead of those that a library returns, because `tls` and `http-client` also receive bytes that they handle themselves, and a limit must not depend on how they do it.

The connector counts the fetches, as it does with the lookups, so one connector for the whole process limits all of them together.
A ninth fetch fails at once instead of waiting for a place, since the holder would wait for it on top of the fetch itself, and whoever fills the places can fill a queue too.

Bytes don’t limit memory, because a website also chooses how its response is split and what its certificates contain, and the libraries can need many times the size of a tiny chunk or name.
The handler therefore uses the limit of GHC for what a thread allocates.
It counts memory that is free again too, so it has to be higher than what a fetch needs at any moment, but it covers whatever the libraries do in this thread.
`tls` would receive in another one after a website has asked for a certificate, unless it can stop waiting for the socket, so the handler offers it this function too.
A process of its own for each fetch could have an exact limit, but would need its own executable or arguments and a way to pass the certificates and the result.

The status codes 301, 302, 303, 307, and 308 redirect if the response has a `Location` header.
Accept HTML and XHTML for metadata, and fetch no images, scripts, or linked resources.
Each request contains `Host`, `User-Agent` with the value `Eselsohr`, `Accept` for these two types, `Accept-Encoding` with the value `identity`, and `Connection: close`, and nothing else.
Do not forward cookies, authorization, referrers, or environment proxy settings.

### Authorization around the fetch

Adding with metadata first asks the Store for a preview, which is what an addition of the URL would return, fetches through PublicWeb outside of any transaction, and then adds the article with the protected operation that also stores a title entered by hand.
This operation checks everything again, so a revocation during the fetch prevents the insert, though not the requests for the remaining redirects.
The preview keeps unauthorized requests away from the network, unlike the legacy order.
Only an accepted addition leads to a fetch, and a fault doesn’t, because the Store can report a busy collection before it has checked the bearer.
If there is no title, the article is added with another one, as the next section describes, so every fetch is followed by these checks.

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Authority across the fetch | repeat the checks in the insertion transaction; a fetch permit; fetch inside the transaction | Repeat the checks, so that no transaction waits for the network. A permit with a private constructor could show that the first check took place, but the later ones would remain necessary, and only one function fetches at all. |
| Preview | a protected operation of its own; the description of the grant and a listing | An operation of its own, since only a holder with ReadArticles may list articles and see how many there are. It decides by the same policy as the addition and returns the same type, so there is no second set of rules. |
| Stored URL | report it at once to a holder with ReadArticles; fetch in any case | Report it, because the addition would do the same after a fetch that is of no use. For every other holder it is fetched like a new one, since the site and the response time would otherwise show that it is stored. |

### Additions without a title

Under D2, manual bookmarking remains the baseline, and a title that the holder enters avoids the fetch.
If Eselsohr can fetch titles, the add form doesn’t require one and says what happens without it; otherwise the form and its checks stay as they are.
A title that shows nothing, such as a space, counts as none, like a name of a link that shows nothing.
One that shows something but breaks another rule, such as the limit of its length, is still rejected, because the holder probably wanted it.

If a page has no title, the article gets its URL as one.
The author chose this after the change was finished, whose other files still name the host.
A URL consists of visible ASCII characters, so its first 500 are always a valid title.

| Choice | Alternatives | Reason and cost |
| --- | --- | --- |
| Telling the holder that no title was found | say nothing; a notice after the redirect | Say nothing. The form names the URL as the last resort, and a holder with ReadArticles sees the new article at the top of its list. A notice would need another flag in the address, and an add-only holder can’t correct the title anyway. |
| Page without a title | add the article; show the form again with a suggested title | Add it, because whoever closes the form too early would lose the bookmark. |
| Fallback title | the URL; the host | The URL, because all articles of a website would otherwise have the same title. |
| URL that is too long for a title | keep its first 500 characters; use the host; allow longer titles | Keep these characters. The link still contains the whole URL, and neither a second fallback nor another limit is needed. |
| Form that starts a fetch | the add form with an empty title; a second button | An empty title. A button would make the holder decide before each addition, and an empty field has no other meaning. |

If tests cannot demonstrate that the connector rejects forbidden destinations, retain manual bookmarking and do not ship automatic fetching.

### Egress filtering

Egress filtering is an additional operational control, not a substitute for the handler’s checks.
It is the only protection for hosts with public addresses that the handler can’t tell apart from websites, as described [above](#which-addresses-are-public).
The security model trusts the operating system and the process’s trusted handlers; effects do not sandbox a compromised process.

### Real connector tests

The production fetch handler needs actual resolver and connector tests for forbidden destinations, redirects, TLS hostnames, the limits, and timeout cleanup.
Review real forbidden-destination, redirect, rebinding, size, timeout, and cancellation tests before enabling automatic fetching.
Integration tests need scoped lifetimes, ephemeral ports where a real listener is necessary, and the actual handlers.
A policy-only fake is insufficient evidence.

The handler refuses every server that a test can start, since these listen on a local address.
It therefore receives three actions from its caller, which resolve a host, name the addresses of the server for a destination, and open a TCP connection to a checked address, and the executable passes those of the operating system.
Tests of forbidden destinations use all three, with a record of each attempt to connect, because a `WebUrl` can’t name the port of a listener that a test starts.
They expect that no attempt was made and that the destination was refused, not that its name was unknown.
The other tests replace the actions, so that a connection to a public address reaches a local listener; the policy, TLS, HTTP, and the limits stay those of production.
A flag that turns the policy off would be simpler, but it could be set in production.

The tests of the suite can’t cover an answer of a real name server or a second address of an interface, because both need a network of their own.
Two virtual machines offer one: a server, and a website with a name server that answers as a hostile one could.
A check of the flake runs them, since the release gate asks for the real resolver, on x86-64 Linux like the test of the NixOS module.

The server runs Eselsohr with the service of this module, and the test adds articles through HTTP, so nothing between the form and the network is replaced.
The firewall records every address and port to which the user of Eselsohr opens a TCP connection or sends a UDP packet, and the test compares the whole record with the addresses of the website and its name server.
Eight additions whose name server stays silent then leave no place for the lookup of another one, so all requests share the limits of the server.
At the end, `curl` requests the same forbidden URLs and redirects as this user and gets a page from each, which shows that only the checks of Eselsohr kept it from doing so, and that the record contains such addresses.

## Risks / Trade-offs

- [A stock HTTP client resolves the name again or follows redirects internally] → Pin the connection to the validated addresses, apply the checks to each redirect in the handler, and test with the real connector.
- [The connector cannot demonstrate rejection of forbidden destinations] → Keep manual bookmarking and do not ship automatic fetching.
- [The network of the operator uses public addresses, so an internal host looks like a website] → The handler refuses the addresses of the server and its IPv6 subnet, and only egress filtering covers the rest.
- [A new special-purpose block is assigned] → The exit review compares the table with the registries. For IPv6, only a block inside `2000::/3` matters.
- [A hostile site returns slow or large responses] → Bound the total time and the bytes that a connection receives, don’t decompress, and treat the title as untrusted text.
- [Authority can change while the fetch runs outside the transaction] → Repeat Add permission and quota checks in the insertion transaction.
- [One link that may add can keep all eight places taken with a slow site, and all other additions without a title then get their URL as one] → Nothing is lost, and a limit for each link could be added later.
- [A second tap on the button while the title is fetched sends the URL again, and a holder with ReadArticles then sees that it is already stored] → The message links to the article, so nothing is lost, and only a script could keep the button from being used twice.
- [The HTTP and TLS libraries bring about 20 packages that parse untrusted input] → The nightly comparison with advisories covers them.
- [Application checks do not confine a compromised process] → Egress filtering adds an operational layer; neither replaces the other.

## Open Questions

None.
