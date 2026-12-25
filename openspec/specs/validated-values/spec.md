# validated-values Specification

## Purpose
Validated identifiers, titles, tags, searched texts, and web URLs that the rest of Eselsohr 2 can rely on without checking them again.

## Requirements

### Requirement: Distinct identifier kinds
Collection, article, and capability identifiers SHALL be distinct types that cannot be substituted for one another.
An identifier MUST NOT be treated as evidence of existence or authority.

#### Scenario: An identifier grants nothing
- **WHEN** a request names a valid collection or article identifier without a valid bearer
- **THEN** the identifier alone supplies no access

### Requirement: Canonical UUIDv4 identifiers
Identifier parsers SHALL accept only lowercase, hyphenated UUIDv4 text with the standard variant, which rendering returns unchanged.

#### Scenario: Reject a noncanonical identifier
- **WHEN** the parser receives upper-case text, a version 1 UUID, the nil UUID, or text with surrounding whitespace
- **THEN** it returns an input error

### Requirement: No unvalidated construction
Identifier, title, tag, URL, and searched-text values SHALL only be constructible through their parsers, which return a value or an error without the submitted text.
The one exception is a validated URL, whose first 500 characters become a title without a parser, because every rule for titles allows them.

#### Scenario: Construction requires the parser
- **WHEN** an external consumer tries to build a title, tag, URL, searched text, or identifier with a constructor, `Read`, a string literal, or generic reconstruction
- **THEN** compilation fails

### Requirement: Title normalization and bounds
Title validation SHALL collapse each run of Unicode whitespace to one space and trim both ends.
The result MUST contain 1–500 Unicode code points and no control characters, and the input at most 4,096 code points.
At least one code point MUST be visible, which excludes spaces, Unicode’s default ignorable code points, the interlinear annotation characters, and the blank braille pattern.
Case and normalization form are kept.

#### Scenario: Collapse whitespace
- **WHEN** a title contains leading, trailing, and repeated Unicode whitespace
- **THEN** the validated title has single spaces between words and none at either end

#### Scenario: Reject an invalid title
- **WHEN** a title is empty after trimming, consists of invisible characters such as zero-width spaces, exceeds a limit, or contains a control character that is not whitespace
- **THEN** validation returns an input error

### Requirement: Web URL syntax
URL validation SHALL accept only absolute HTTP and HTTPS URLs with a host, without userinfo, literal whitespace, controls, or backslashes, and with no port other than the scheme’s default, which rendering omits.
The input and the rendered URL are limited to 8,192 characters each.

#### Scenario: Remove a default port
- **WHEN** validation receives `https://example.org:443/a`
- **THEN** the URL renders as `https://example.org/a`

#### Scenario: Reject unsupported URLs
- **WHEN** validation receives a relative URL, another scheme, userinfo, a nondefault port, a backslash, or an oversized URL
- **THEN** it returns an input error

### Requirement: Canonical URL rendering
Domain hosts SHALL pass strict IDNA2008 checks after their case and normalization form are mapped, and render as lowercase punycode.
Of the bracketed literals, only IPv6 addresses without a zone identifier are accepted.
Unicode in paths, queries, and fragments becomes UTF-8 percent encoding, while existing escapes, path separators, query order, and fragments are preserved.
Rendering MUST be explicit: a URL has no other text representation, so a value that contains one, such as an article, can’t be logged by accident.

#### Scenario: Render an internationalized URL
- **WHEN** validation receives a URL with upper-case non-ASCII letters in its host and its path
- **THEN** the host renders as lowercase punycode and the path as percent encoding of the same letters

#### Scenario: Reject invalid hosts
- **WHEN** a host is an emoji domain, contains a malformed label, or is an IPv6 literal with a zone identifier
- **THEN** validation returns an input error

### Requirement: URL syntax is not destination safety
A validated URL SHALL establish only syntax, not a safe network destination.
Local and private hosts are accepted, so whatever fetches the page of a URL checks the destination itself, as the [public-web-fetch spec](../public-web-fetch/spec.md) requires.

#### Scenario: Accept a private host
- **WHEN** validation receives `http://127.0.0.1/`
- **THEN** it accepts the URL

### Requirement: Tags of an article
A tag SHALL follow the rules of a title, be written in lower case, and in this form contain at most 50 code points and no comma.
Several tags are read from one text of at most 4,096 code points in which commas separate them, where places that show nothing and repeated tags don’t count.
An article MUST NOT have more than 10 tags.
Rendering joins them in a fixed order, and reading the result gives the same tags.

#### Scenario: Read several tags
- **WHEN** the text `Security,  functional  programming,,security` is read
- **THEN** the tags are `functional programming` and `security`

#### Scenario: Reject invalid tags
- **WHEN** one of the tags has more than 50 code points or contains a control character that is not whitespace, or there are more than 10 different ones
- **THEN** validation returns an input error for the whole text

#### Scenario: No tags
- **WHEN** the text is empty or consists of whitespace, invisible characters, and commas
- **THEN** there are no tags
