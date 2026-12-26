## ADDED Requirements

### Requirement: Values for opening links
One capability, which can’t open the link, SHALL give application code a new random value for each page that offers an opening, which is stored nowhere and has no text representation besides explicit rendering.
The value comes from the random generator alone, so it proves nothing about the bearer.

#### Scenario: Value for a denied bearer
- **WHEN** application code asks for a value through a bearer that is denied everything, and then opens the link with it
- **THEN** it receives a value, but the opening is denied

### Requirement: Results of opening a link
With another capability, opening the bound link with such a value SHALL return the new bearer or a failure.
Its other operation, which changes nothing, returns the same bearer if the link was opened with this value and is still valid, otherwise a denial, or a fault if the storage can’t tell.
Besides these and issuing a link, no operation returns a bearer.
After a fault of the opening, the link can be open nevertheless.

#### Scenario: Open and ask again
- **WHEN** application code opens an unopened link with a value and then asks for the result of this opening
- **THEN** both return the same bearer, which can do what the link permits, while the bound one is denied

#### Scenario: Another value
- **WHEN** application code asks for the result of an opening with another value than the one that opened the link
- **THEN** it receives a denial

### Requirement: Description of an unopened grant
The description of an unopened grant SHALL contain only its expiration and the time of the transaction, and be another kind of result than that of a usable grant, so that application code can’t confuse them.

#### Scenario: Unopened grant
- **WHEN** application code describes an unopened grant with every permission
- **THEN** the result contains neither permissions nor a scope

## MODIFIED Requirements

### Requirement: Collection opened per operation
Each operation SHALL open the collection, run in one transaction, and close the connection before it returns or passes on an exception, except the one that only gives a value for opening a one-time link.
So two operations can see different states of the collection, or another file.

#### Scenario: Collection file replaced between operations
- **WHEN** the operator replaces a collection file between two operations of one binding
- **THEN** the second operation opens and checks the new file

### Requirement: Separate read and write interfaces
Describing the bound grant, reading articles, writing them, issuing links, offering an opening, opening the bound link, listing links, revoking them, and deleting the collection SHALL be separate capabilities, and a function can use only those that its caller passes.
Code with only the first two MUST NOT be able to change anything or to list links, whatever the bearer permits.
Previewing an addition belongs to writing, which alone needs it.
The compiler enforces this for cooperating code.

#### Scenario: Read-only composition
- **WHEN** an application function receives only the capabilities to describe the grant and to read articles
- **THEN** it compiles only if it uses no other operation

### Requirement: Own-grant description
The description of a usable grant SHALL contain its permissions, scope, expiration, and additions left, if any, the permissions that a link below it could have, and the time of the transaction.
It MUST leave out Delegate, InspectLinks, and RevokeLinks for a grant or link that can’t issue links itself, and every permission of a link below a grant that can’t.
It MUST NOT reveal the petname, the ancestors, or another grant.
Only a holder who can issue links learns whether its depth is three.

#### Scenario: Grant that can issue one more level
- **WHEN** application code describes a grant at depth three with every permission
- **THEN** it receives all of them for the grant, and all except Delegate, InspectLinks, and RevokeLinks for a link below it

### Requirement: Results of issuing links
Issuing a link SHALL take its permissions, the whole collection or one article, its lifetime, maybe a name and a limit of additions, and whether it is a one-time link, and nothing else.
It returns the new bearer, the description of the link, for a one-time link as it will be after the opening, but neither its name nor whether it is one-time, and the time from which its deadline was computed, or tells that the article is missing or that the limit of links is reached.

#### Scenario: Present an issued link
- **WHEN** application code issues a link to read one article for seven days and presents the returned bearer
- **THEN** it can only read this article and describe its grant, for exactly seven days after the returned time, if the parent expires later

### Requirement: Results of listing links
Listing links SHALL return the time and the links below the bound grant, also expired ones, as trees, siblings newest first.
An entry has the identifier, name, deadline, additions left, and the permissions the link describes once usable, and tells if a one-time link was opened and whether it reaches one article, with its title only if the bound grant may read it.
The result MUST NOT contain a bearer, a hash, an article’s identifier, or anything about the bound grant, its ancestors, or siblings.

#### Scenario: Link to an article that the holder can’t read
- **WHEN** application code lists links through a bearer without ReadArticles, and one of them reaches one article
- **THEN** the entry says so without the title or the identifier of the article
