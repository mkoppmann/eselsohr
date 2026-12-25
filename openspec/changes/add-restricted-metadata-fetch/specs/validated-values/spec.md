## MODIFIED Requirements

### Requirement: No unvalidated construction
Identifier, title, tag, URL, and searched-text values SHALL only be constructible through their parsers, which return a value or an error without the submitted text.
The one exception is the host of a validated URL, which becomes a title without a parser, because every rule for titles allows it.

#### Scenario: Construction requires the parser
- **WHEN** an external consumer tries to build a title, tag, URL, searched text, or identifier with a constructor, `Read`, a string literal, or generic reconstruction
- **THEN** compilation fails

### Requirement: URL syntax is not destination safety
A validated URL SHALL establish only syntax, not a safe network destination.
Local and private hosts are accepted, so whatever fetches the page of a URL checks the destination itself, as the [public-web-fetch spec](../public-web-fetch/spec.md) requires.

#### Scenario: Accept a private host
- **WHEN** validation receives `http://127.0.0.1/`
- **THEN** it accepts the URL
