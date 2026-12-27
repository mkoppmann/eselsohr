# validated-values Specification

## Purpose
Validated identifiers, titles, tags, searched texts, and web URLs that the rest of Eselsohr 2 can rely on without checking them again.

## Requirements

### Requirement: Distinct identifier kinds
Collection, article, and capability identifiers SHALL have distinct types, so that none can stand for another.
An identifier MUST NOT be treated as evidence of existence or authority.

#### Scenario: Mixed up identifiers
- **WHEN** code passes an article identifier where a collection identifier is expected
- **THEN** it does not compile

### Requirement: Canonical UUIDv4 identifiers
Identifier parsers SHALL accept only lowercase, hyphenated UUIDv4 text with the standard variant, which rendering returns unchanged.

#### Scenario: Reject a noncanonical identifier
- **WHEN** the parser receives upper-case text, a version 1 UUID, the nil UUID, or text with surrounding whitespace
- **THEN** it returns an input error

### Requirement: No unvalidated construction
Identifiers, titles, tags, URLs, and searched texts SHALL only come from their parsers, whose errors don’t contain the submitted text.
The one exception is that the first 500 characters of a validated URL become a title without a parser, because every rule for titles allows them.

#### Scenario: Construction requires the parser
- **WHEN** an external consumer tries to build one of these values with a constructor, `Read`, a string literal, or generic reconstruction
- **THEN** compilation fails

### Requirement: Title normalization and bounds
Title validation SHALL collapse each run of Unicode whitespace to one space and trim both ends, and keep case and normalization form.
It MUST reject, instead of shortening or cleaning it, an input with more than 4,096 code points or a control character that is not whitespace, and a result with more than 500 code points or no visible one.
Spaces, Unicode’s default ignorable code points, the interlinear annotation characters, and the blank braille pattern count as invisible.

#### Scenario: Collapse whitespace
- **WHEN** a title contains leading, trailing, and repeated Unicode whitespace
- **THEN** the validated title has single spaces between words and none at either end

### Requirement: Web URL syntax
URL validation SHALL accept only absolute HTTP and HTTPS URLs with a host, without userinfo, literal whitespace, controls, or backslashes, and with no port other than the scheme’s default, which rendering omits.
It MUST reject a URL with more than 8,192 characters, as entered or as rendered.

#### Scenario: Remove a default port
- **WHEN** validation receives `https://example.org:443/a`
- **THEN** the URL renders as `https://example.org/a`

### Requirement: Canonical hosts
Host names SHALL be mapped to one case and normalization form, pass strict IDNA2008 checks, and render as lowercase punycode.
In brackets, only an IPv6 address without a zone identifier is accepted.

#### Scenario: Render an internationalized URL
- **WHEN** validation receives a URL with upper-case non-ASCII letters in its host
- **THEN** the host renders as lowercase punycode

#### Scenario: Reject invalid hosts
- **WHEN** a host is an emoji domain, contains a malformed label, or is an IPv6 literal with a zone identifier
- **THEN** validation returns an input error

### Requirement: Canonical URL rendering
After the host, non-ASCII characters, brackets, braces, `|`, `^`, and `` ` ``, which browsers show in addresses, SHALL become UTF-8 percent encoding.
Everything else stays as it is, such as upper-case letters and existing escapes.
A URL MUST have no text representation besides explicit rendering, so a value that contains one, such as an article, can’t be logged by accident.

#### Scenario: Address copied from a browser
- **WHEN** validation receives `https://example.org/?tag[]=a|b`
- **THEN** the URL renders as `https://example.org/?tag%5B%5D=a%7Cb`

### Requirement: URL syntax is not destination safety
A validated URL SHALL prove only its syntax, so local and private hosts are accepted.
Whatever fetches its page checks the destination itself, as the [public-web-fetch spec](../public-web-fetch/spec.md) requires.

#### Scenario: Accept a private host
- **WHEN** validation receives `http://127.0.0.1/`
- **THEN** it accepts the URL

### Requirement: Tags of an article
A tag SHALL follow the rules of a title, be written in lower case, and then contain at most 50 code points and no comma.
Commas separate several tags in one text of at most 4,096 code points, in which repeated tags and places that show nothing don’t count.
An article MUST NOT have more than 10 tags.
Rendering joins them in a fixed order, and reading the result gives the same tags.

#### Scenario: Read several tags
- **WHEN** the text `Security,  functional  programming,,security` is read
- **THEN** the tags are `functional programming` and `security`

#### Scenario: Reject invalid tags
- **WHEN** one of the tags is too long or contains a control character that is not whitespace, or there are more than 10 different ones
- **THEN** validation returns an input error for the whole text
