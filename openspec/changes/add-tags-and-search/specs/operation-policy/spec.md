## MODIFIED Requirements

### Requirement: Required permissions
An operation on articles SHALL be allowed only if the acting grant has the permissions of this table and its scope includes the target:

| Operation | Permissions | Target |
| --- | --- | --- |
| Read | ReadArticles | the requested article or the whole collection |
| Add an article | AddArticles | the whole collection |
| Change the title | ReadArticles and ChangeTitles | the article |
| Change the tags | ReadArticles and ChangeTags | the article |
| Change the read state | ReadArticles and ChangeReadState | the article |
| Delete an article | DeleteArticles | the article |

An edit needs ReadArticles even if it changes nothing, because its response shows the article.
A deletion does not need it.
An edit that replaces both the title and the tags needs the permissions for both.

#### Scenario: A one-article reader asks for the collection
- **WHEN** a one-article grant with ReadArticles requests the whole collection
- **THEN** the decision denies it

#### Scenario: A one-article grant cannot add
- **WHEN** a one-article grant with AddArticles requests an addition
- **THEN** the decision denies it

#### Scenario: A write permission without Read
- **WHEN** a grant with ChangeTitles and ChangeTags but without ReadArticles requests a change of the title or the tags
- **THEN** the decision denies it

#### Scenario: Title without tags
- **WHEN** a grant with ReadArticles and ChangeTitles but without ChangeTags requests a change of the tags
- **THEN** the decision denies it, while it allows one of the title

#### Scenario: An article in another collection
- **WHEN** a grant for one collection requests an operation on the same article identifier in another collection
- **THEN** the decision denies it

### Requirement: Owner-only operations
Only the root grant SHALL be able to inspect the root’s metadata and delete the whole collection, and no child gains this, even with every permission.
The root MUST NOT be revocable through link revocation, because its replacement belongs to an operator command.

#### Scenario: A delegated full permission set
- **WHEN** a child with every permission requests the deletion of the collection
- **THEN** the decision denies it

#### Scenario: The owner tries to revoke the root
- **WHEN** the root grant requests its own revocation
- **THEN** the decision denies it
