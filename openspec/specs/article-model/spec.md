# article-model Specification

## Purpose
The article and its pure state transitions, independent of storage and authorization.

## Requirements

### Requirement: New articles start unread
An article SHALL consist of an identifier, a validated title and URL, its tags, a read state of Unread or Read, and a creation time.
A new article keeps the supplied values, has no tags, and is Unread.

#### Scenario: Create an article
- **WHEN** an article is created from an identifier, title, URL, and time
- **THEN** it has those exact values, has no tags, and is Unread

### Requirement: Field-preserving edits
Renaming, replacing the tags, and setting the read state SHALL each change only their own field, and assigning the current value changes nothing.
The URL can’t be edited.

#### Scenario: Replace the tags
- **WHEN** an article gets other tags
- **THEN** it has exactly these tags, and nothing else changes

### Requirement: Persistence ignorance
Articles and their transitions SHALL know no revisions, concurrency errors, or database limits, and MUST NOT require or grant authority over storage.

#### Scenario: Edit without storage
- **WHEN** code renames an article in memory
- **THEN** it needs neither authorization nor a revision, and nothing is stored
