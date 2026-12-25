# The libraries for fetching titles

Which libraries speak HTTP and TLS when Eselsohr fetches the title of a website?
Both parse what a possibly hostile site sends, and the handler has to open each connection itself, so that it only reaches addresses it has checked.

- `http-client` and `tls`: everything is written in Haskell and becomes part of the executable. `http-client` accepts connections that its caller opens, limits headers, and follows no redirects if told so. Together they add 19 packages, most of them for certificates.
- `http-client` and `HsOpenSSL`: this adds only 6 packages and uses OpenSSL, which is far more widely used and gets its fixes from the operating system or Nix. The build and the deployment then need OpenSSL, and each platform has another version.
- `tls` and our own HTTP client: this saves four packages, but the parser for responses would be ours, and it is a frequent source of weaknesses.

Assumption: `http-client` and `tls`, without `http-client-tls`, whose connections resolve names themselves.
It keeps the executable free of libraries that the operator has to install, for the same reason as the SQLite in it (D4).
The packages for certificates had three advisories in 2026.
All have fixes, and `tls` 2.7 with the pinned `crypton` 2.3 accepts the fixed versions.
The nightly comparison with advisories covers all of these packages, while it wouldn’t cover OpenSSL.

Changing it later means replacing the module `Eselsohr.Fetch.Connect` of the private library, and its tests.
The policy, the interface for the application, and the pages name none of these libraries.

Relied on by: slice 2 of the change [add-restricted-metadata-fetch](../changes/add-restricted-metadata-fetch/design.md#enforce-restrictions-at-the-actual-connection), whose modules `Eselsohr.Fetch.Network` and `Eselsohr.Fetch.Connect` are implemented.
