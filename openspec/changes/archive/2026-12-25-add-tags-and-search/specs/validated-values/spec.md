## MODIFIED Requirements

### Requirement: No unvalidated construction
Identifier, title, tag, URL, and searched-text values SHALL only be constructible through their parsers, which return a value or an error without the submitted text.

#### Scenario: Construction requires the parser
- **WHEN** an external consumer tries to build a title, tag, URL, searched text, or identifier with a constructor, `Read`, a string literal, or generic reconstruction
- **THEN** compilation fails

## ADDED Requirements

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
