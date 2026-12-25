## MODIFIED Requirements

### Requirement: Required permissions
An operation on articles SHALL be allowed only if the acting grant has the permissions of this table and its scope includes the target:

| Operation | Permissions | Target |
| --- | --- | --- |
| Read | ReadArticles | the requested article or the whole collection |
| Add an article | AddArticles | the whole collection |
| Change the title and the tags | ReadArticles and ChangeTitles | the article |
| Change the read state | ReadArticles and ChangeReadState | the article |
| Delete an article | DeleteArticles | the article |

An edit needs ReadArticles even if it changes nothing, because its response shows the article.
A deletion does not need it.

#### Scenario: A one-article reader asks for the collection
- **WHEN** a one-article grant with ReadArticles requests the whole collection
- **THEN** the decision denies it

#### Scenario: A one-article grant cannot add
- **WHEN** a one-article grant with AddArticles requests an addition
- **THEN** the decision denies it

#### Scenario: A write permission without Read
- **WHEN** a grant with ChangeTitles but without ReadArticles requests a change of the title or the tags
- **THEN** the decision denies it

#### Scenario: An article in another collection
- **WHEN** a grant for one collection requests an operation on the same article identifier in another collection
- **THEN** the decision denies it
