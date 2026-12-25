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
Reading an article doesn’t compare them, so a folded title that doesn’t belong to its title only changes what a search finds.

#### Scenario: Title with an umlaut
- **WHEN** an article is stored with the title `Über Straßen`
- **THEN** the folded title is `über strassen`, and reading the article returns `Über Straßen`

#### Scenario: Folded title after an edit
- **WHEN** the title of an article is changed
- **THEN** the folded title is that of the new title

## MODIFIED Requirements

### Requirement: Storage constraints
The schema SHALL enforce the limits of articles and grants that SQLite can express as constraints, allow at most one root grant, and delete the descendants of a deleted grant and the grants scoped to a deleted article.
It MUST NOT be relied on for canonical identifiers, titles, tags, and URLs, the number of tags, the permissions of the root, cycles, attenuation, deadlines, or the existence of a root, which decoding and the grant checks validate.

#### Scenario: A second root
- **WHEN** trusted SQL inserts a second grant without a parent
- **THEN** the database rejects it

### Requirement: Stored rows are validated
Rows SHALL only decode to values that validation accepts, without normalizing them.
They have no text representation, and errors contain no stored values.
A revision is stored beside its article as a nonnegative signed 64-bit number that starts at zero.
Decoding a grant accepts expired ones, so that they can be managed, and establishes neither its ancestry nor possession of its bearer.
A grant may have a petname, which is the name of its link.
Decoding a grant doesn’t validate it, because only listing links reads the stored name, and validates it then.

#### Scenario: A noncanonical stored title
- **WHEN** a stored title has surrounding whitespace
- **THEN** decoding fails instead of normalizing it

#### Scenario: A root missing a permission row
- **WHEN** one permission row of a stored root grant is missing
- **THEN** decoding fails

#### Scenario: A foreign grant
- **WHEN** a grant scoped to another collection is encoded
- **THEN** encoding fails
