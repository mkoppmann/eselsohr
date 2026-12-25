## ADDED Requirements

### Requirement: Tags stored with their article
The schema SHALL store each tag of an article once, reject a tag with a comma, which separates tags when an article is read, and delete the tags with their article.
The deletion of a collection MUST also delete tags that belong to no article.
Decoding an article MUST reject stored tags that are not in the form that validation gives them, or that are too many.

#### Scenario: Delete an article with tags
- **WHEN** an article that has tags is deleted
- **THEN** the database contains none of them for this article, and the tags of other articles are unchanged

#### Scenario: A stored tag with a comma
- **WHEN** a statement writes the tag `haskell, security`
- **THEN** the database rejects it, so it can’t be read as two tags

#### Scenario: A noncanonical stored tag
- **WHEN** a stored tag contains an upper-case letter or surrounding whitespace
- **THEN** decoding its article fails instead of normalizing the tag

### Requirement: Folded titles
Beside each title, the schema SHALL store the same title after Unicode’s case folding, so that a search can ignore the case of letters outside of ASCII.
Every operation that writes a title MUST write both.

#### Scenario: Title with an umlaut
- **WHEN** an article is stored with the title `Über Straßen`
- **THEN** the folded title is `über strassen`, and reading the article returns `Über Straßen`

#### Scenario: Folded title after an edit
- **WHEN** the title of an article is changed
- **THEN** the folded title is that of the new title
