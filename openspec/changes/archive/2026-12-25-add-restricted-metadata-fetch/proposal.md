# Proposal

## Why

D2 lets the first usable version store manually entered URLs and titles, but automatic metadata fetching remains intended functionality.
Fetching a submitted URL from the server invites server-side request forgery (SSRF): a hostile website or DNS answer can direct the request at loopback, private, or cloud metadata addresses.
This change covers milestone M8: add metadata without broadening application code to arbitrary network IO.

## What Changes

- Add a restricted `PublicWeb` interface that grants retrieval of bounded public-site metadata, not arbitrary HTTP.
- Admit only absolute HTTP and HTTPS URLs on the default port of their scheme, without userinfo and with a host other than that of Eselsohr, whose resolved IPv4 and IPv6 addresses are all public; redirects undergo the same checks.
- Pin each connection to the validated addresses while retaining TLS hostname verification and SNI.
- Bound the time of a fetch and the size of a response, accept only HTML and XHTML, and fetch no linked resources.
- Forward no cookies, authorization, referrers, environment proxy settings, or bearer URLs.
- Check Add permission and the collection quota before fetching outside the transaction, and again in the insertion transaction, so that revocation during a fetch prevents the insert.
- Keep manual bookmarking: a supplied title avoids fetching, and an article whose page has no title gets the host of its URL as one.
- Enable automatic fetching only after real connector tests show that forbidden destinations are rejected, and only on a server that has the certificates of trusted authorities.

## Capabilities

### New Capabilities

- `public-web-fetch`: restricted retrieval of public-site metadata when adding an article, and the authorization checks around that fetch.

### Modified Capabilities

- `protected-article-operations` and `application-store`: application code can preview an addition, before anything is fetched.
- `article-management`: a holder can leave the title empty once automatic fetching is enabled, and the quota then also applies before the fetch.
- `runtime-configuration`: the server reads the certificates of trusted authorities, and the public origin needs a host that the URL of an article could have.
- `module-authority`: the executable also chooses the network and the certificates.
- `security-boundaries`: hostile websites are a threat, and the authorities behind the certificates are trusted.
- `validated-values`: the host of a URL is a title without being checked again.

## Non-goals

- A crawler, a body archive, or a production flag that bypasses the destination checks.
- Fetching images, scripts, or other linked resources.
- Claims based solely on a fake HTTP handler or on URL validation.
- Replacing manual bookmarking; it remains usable if the experiment fails.
- Egress firewall rules, which are an additional operational control rather than a substitute for these checks.

## Dependencies and approval gates

The address, connector, and response experiment can start after `establish-replacement-package` (M1).
Integration into adding articles needs `add-scoped-store-effects` (M5), `add-manual-bookmark-web` (M6), and the collection quota of `add-link-sharing-and-owner-lifecycle` (M7), but not the rest of that change.
This change consumes D2, which keeps automatic fetching from blocking manual bookmarking, and D3, whose sealed requests apply to the final insert.
It doesn’t consume D5.

Three decisions of the author are open and have assumptions: [fetch-libraries](../../../decisions/fetch-libraries.md), on which slices 2, 3, and 6 rely, [fetch-limits](../../../decisions/fetch-limits.md), whose numbers slices 1 to 3 and 5 use, and [missing-title](../../../decisions/missing-title.md), on which slice 5 relies.
The design settles the others that this change left open: connections aren’t reused, and there is no fetch permit.
The exit review of slice 6 preceded the task that enables automatic fetching.

## Impact

- New `Eselsohr.Fetch` interface with its policy, and a network handler in a private library, which only the executable supplies with network access.
- The Add operation and its web form gain an optional fetch path; manual adding keeps working without it.
- New HTTP and TLS dependencies in slice 2, for which `crypton` moves to version 2, and one for the certificates of the system in slice 6; the resolver is the one of the operating system, and the search for the title needs no library.
- Fetching needs the certificates of trusted authorities, outgoing connections, and DNS at runtime; the container image contains the certificates, and the restrictions of the NixOS module allow the rest.
