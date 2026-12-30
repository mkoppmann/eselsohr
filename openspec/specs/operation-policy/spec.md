# operation-policy Specification

## Purpose
The pure decision whether a validated grant chain may perform an operation on its target.

## Requirements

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

### Requirement: Only validated chains act
The acting grant SHALL be supplied as a validated chain, and every decision applies to the time at which this chain was validated.
A transaction therefore validates the chain itself before it decides, and never takes one from an earlier transaction.

#### Scenario: The actor has expired
- **WHEN** the acting grant expires at or before the time of the transaction
- **THEN** there is no chain with which anything could be decided

### Requirement: Issuing a child
Issuance SHALL require Delegate and a valid chain with the proposed child in front.
A one-time child MUST be unopened, and no child may reuse the identifier of an ancestor.
Whether the article exists and whether another grant has the identifier is left to the transaction.

#### Scenario: An add-only grant cannot mint Read
- **WHEN** a grant with only AddArticles and Delegate requests a child with ReadArticles
- **THEN** the decision denies it

### Requirement: Managing descendant links
Inspecting a link SHALL require InspectLinks and revoking it RevokeLinks, and both only reach descendants of the acting grant, which excludes the grant itself.
The path from the target to the root MUST contain the acting grant and all its ancestors with identical fields.
The target and the grants between may have expired, but not the acting grant.
Neither permission allows reading articles.

#### Scenario: Revoke an expired descendant
- **WHEN** a valid grant with RevokeLinks targets an expired grant below it
- **THEN** the decision allows it

#### Scenario: Matching identifiers with different fields
- **WHEN** a target path contains the acting grant’s identifier with other permissions, another scope, or another deadline
- **THEN** the decision denies the request

### Requirement: Whether links can be managed
Without a target, the policy SHALL decide whether a grant can inspect links at all, and whether it can revoke them.
It denies both to a grant without Delegate or at depth four, which can have no links below it, and each to one without its permission.
A missing permission MUST be denied before the path is looked at, so the denial reveals nothing about it.

#### Scenario: A path without the permission
- **WHEN** a grant without InspectLinks requests an inspection with a malformed path
- **THEN** the denial reveals nothing about the path

### Requirement: Owner-only operations
Only the root grant SHALL be able to delete the whole collection, and no child gains this, even with every permission.
Revoking a link MUST NOT reach the root, which only an operator command replaces.

#### Scenario: A delegated full permission set
- **WHEN** a child with every permission requests the deletion of the collection
- **THEN** the decision denies it

### Requirement: Monotone policy
Removing permissions from a grant SHALL never enable an operation.
An ancestor MUST be allowed everything that its descendant is allowed, except opening this descendant and issuing a child below it.

#### Scenario: Ancestors dominate descendants
- **WHEN** a descendant in a generated grant tree is allowed an operation on articles, the collection, or links
- **THEN** each of its ancestors is allowed it too

### Requirement: Policy inputs are not authority
A decision SHALL depend only on the supplied chain and operation, and MUST NOT be treated as authorization on its own.
It can’t tell a revoked grant from a stored one, so callers load every grant except a proposed child in the current transaction.
Errors contain no submitted grants, identifiers, or article values.

#### Scenario: A revoked grant supplied as policy data
- **WHEN** a caller supplies a grant that was revoked in storage
- **THEN** the decision evaluates it like any other grant

### Requirement: Describing the acting grant
Describing the acting grant to its holder SHALL require a valid chain but no permission.

#### Scenario: A grant without permissions
- **WHEN** a valid grant with no permissions requests its own description
- **THEN** the decision allows it

### Requirement: Opening a one-time link
Only an unopened grant SHALL be able to be opened, and only by itself, not by an ancestor.
Until then, every other operation except describing itself MUST be denied, whatever permissions it has.

#### Scenario: Read with an unopened grant
- **WHEN** an unopened grant with every permission requests any operation on articles, links, or the collection
- **THEN** the decision denies it

#### Scenario: Open twice
- **WHEN** a grant that is opened already, or was never one-time, requests to be opened
- **THEN** the decision denies it

### Requirement: Number of additions left
The number of additions left SHALL NOT change the decision about an addition, even if it is zero, so whoever stores the article has to check it.

#### Scenario: Grant that has none left
- **WHEN** a grant that can’t add any more articles requests to add one
- **THEN** the decision allows it, but the transaction that would store the article refuses it

### Requirement: Permissions of an import
An import SHALL need ReadArticles, AddArticles, ChangeTags, and ChangeReadState on the whole collection.
A grant with a limit of additions is denied, whatever is left.

#### Scenario: Import without tags
- **WHEN** a grant with every permission except ChangeTags requests an import
- **THEN** the decision denies it, also if the file contains no tags
