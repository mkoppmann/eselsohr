## ADDED Requirements

### Requirement: Restored one-time links and additions
In a restored collection, a one-time link that was opened after the backup SHALL be unopened again at the sent URL, while the new URL doesn’t work, and a link with limited additions has as many left as at the time of the backup.
Preventing this needs external trusted state, as for revoked links, and operator guidance SHALL state it.

#### Scenario: Restore after an opening
- **WHEN** a backup taken before the opening of a one-time link is restored
- **THEN** the list shows the link as not opened, and whoever has the sent URL can open it
