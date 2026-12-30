## MODIFIED Requirements

### Requirement: Required permissions
An operation on articles SHALL be allowed only if the acting grant has the permission for it and its scope includes the target, which is the whole collection for a list, an addition, or an import, and one article for everything else.
Reading needs ReadArticles, adding AddArticles, and deleting only DeleteArticles.
An edit needs ReadArticles, because its response shows the article, and ChangeTitles, ChangeTags, or ChangeReadState for each field that it sets.

#### Scenario: A one-article grant asks for the collection
- **WHEN** a grant with every permission on one article requests to read the collection, to add an article, or to import bookmarks
- **THEN** the decision denies it

#### Scenario: Title without tags
- **WHEN** a grant with ReadArticles and ChangeTitles but without ChangeTags requests a change of the tags
- **THEN** the decision denies it, while it allows one of the title

### Requirement: Number of additions left
The number of additions left SHALL NOT change the decision about an addition, even if it is zero, so whoever stores the article has to check it.

#### Scenario: Grant that has none left
- **WHEN** a grant that can’t add any more articles requests to add one
- **THEN** the decision allows it, but the transaction that would store the article refuses it

## ADDED Requirements

### Requirement: Permissions of an import
An import SHALL need ReadArticles, AddArticles, ChangeTags, and ChangeReadState on the whole collection.
A grant with a limit of additions is denied, whatever is left.

#### Scenario: Import without tags
- **WHEN** a grant with every permission except ChangeTags requests an import
- **THEN** the decision denies it, also if the file contains no tags
