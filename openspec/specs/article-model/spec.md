# article-model Specification

## Purpose
The article and its pure state transitions, independent of storage and authorization.

## Requirements

### Requirement: New articles start unread
An article SHALL consist of an identifier, a validated title, a validated URL, a read state of Unread or Read, and a creation time.
A new article keeps the supplied values, including the time, and starts Unread.

#### Scenario: Create an article
- **WHEN** an article is created from an identifier, title, URL, and time
- **THEN** it has those exact values and is Unread

### Requirement: Field-preserving edits
Renaming and setting the read state SHALL each change only their own field, and assigning the current value changes nothing.
There is no URL editing operation.

#### Scenario: Rename an article
- **WHEN** an article is renamed
- **THEN** only its title changes

#### Scenario: Assign the current value
- **WHEN** an article is assigned its current title or read state
- **THEN** the result equals the original article

### Requirement: Persistence ignorance
Articles and their transitions SHALL carry no revision metadata, concurrency errors, or database limits, and MUST NOT require or grant storage authority.

#### Scenario: Edit without storage
- **WHEN** code renames an article value in memory
- **THEN** no authorization, revision, or storage input is required, and nothing is persisted
