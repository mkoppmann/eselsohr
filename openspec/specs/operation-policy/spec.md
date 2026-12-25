# operation-policy Specification

## Purpose
The pure decision whether a validated grant chain may perform an operation on its target.

## Requirements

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

### Requirement: The actor is checked at decision time
Every decision SHALL validate the acting chain again at the supplied time, before it examines the operation.

#### Scenario: The actor expired after validation
- **WHEN** a chain that was validated earlier is decided at or after the expiration of the acting grant
- **THEN** the decision denies every operation

### Requirement: Issuing a child
Issuance SHALL require Delegate and a valid chain with the proposed child in front, which MUST NOT reuse the identifier of an ancestor.
Whether the article exists and the identifier is unused elsewhere is left to the transaction.

#### Scenario: An add-only grant cannot mint Read
- **WHEN** a grant with only AddArticles and Delegate requests a child with ReadArticles
- **THEN** the decision denies it

### Requirement: Managing descendant links
Inspecting a link SHALL require InspectLinks and revoking it RevokeLinks, and both only reach proper descendants of the acting grant, never the grant itself, its ancestors, or its siblings, except that the root may inspect itself.
The path from the target to the root MUST contain the acting grant and all its ancestors with identical fields.
The target and the grants between may be expired, but the acting grant may not.
Every parent on the path holds Delegate, so these permissions have no effect without it, and neither allows reading articles.
Whether a grant can inspect links at all, and whether it can revoke them, are decisions without a target, which SHALL deny a grant without the permission for it, without Delegate, or at depth four.

#### Scenario: Revoke an expired descendant
- **WHEN** an unexpired grant with RevokeLinks targets an expired proper descendant
- **THEN** the decision allows it

#### Scenario: Matching identifiers with different fields
- **WHEN** a target path contains the acting grant’s identifier with other permissions, another scope, or another deadline
- **THEN** the decision denies the request

#### Scenario: A path without the permission
- **WHEN** a grant without InspectLinks requests an inspection with a malformed path
- **THEN** the denial reveals nothing about the path

#### Scenario: A grant that can’t have links below it
- **WHEN** a grant with InspectLinks and RevokeLinks but without Delegate asks whether it can inspect or revoke links
- **THEN** both decisions deny it, as without these permissions

### Requirement: Owner-only operations
Only the root grant SHALL be able to inspect the root’s metadata and delete the whole collection, and no child gains this, even with every permission.
The root MUST NOT be revocable through link revocation, because its replacement belongs to an operator command.

#### Scenario: A delegated full permission set
- **WHEN** a child with every permission requests the deletion of the collection
- **THEN** the decision denies it

#### Scenario: The owner tries to revoke the root
- **WHEN** the root grant requests its own revocation
- **THEN** the decision denies it

### Requirement: Monotone policy
Removing permissions from a grant SHALL never enable an operation.
An ancestor MUST be allowed every operation that its descendant is allowed, except issuing a child below that descendant.

#### Scenario: Ancestors dominate descendants
- **WHEN** a descendant in a generated grant tree is allowed an operation on articles, the collection, or links
- **THEN** each of its ancestors is allowed it too

### Requirement: Policy inputs are not authority
The decision SHALL depend only on the grants and the time that its caller supplies, and MUST NOT be treated as authorization on its own.
It can’t tell a revoked grant from a stored one, so callers supply only grants that they loaded in the current transaction.
Errors contain no submitted grants, identifiers, or article values.

#### Scenario: A revoked grant supplied as policy data
- **WHEN** a caller supplies a grant that was revoked in storage
- **THEN** the decision evaluates it like any other grant

### Requirement: Describing the acting grant
Describing the acting grant to its holder SHALL require only a valid acting chain at the decision time, and no permission.
The decision returns no data, and the protected operation limits what a description reveals.

#### Scenario: A grant without permissions
- **WHEN** a valid grant with no permissions requests its own description
- **THEN** the decision allows it

#### Scenario: An expired grant
- **WHEN** a grant requests its own description at or after its expiration
- **THEN** the decision denies it
