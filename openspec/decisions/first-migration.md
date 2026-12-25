# The first migration

Should Eselsohr get a command that migrates collections before there is a second schema version?

- Wait: the change that introduces schema version 2 adds the command, together with the conversion of version 1.
- Now: the command and its tests are written against an invented version 2, so that the mechanism is reviewed before anyone depends on it.

Assumption: wait.
Nobody depends on stored collections yet, so the schema of version 1 may change without a migration, and earlier collections have to be created again.
It becomes final once the author says that somebody depends on them, and the next change of the schema then needs version 2.
Until then, the command would have nothing to do, and its tests would show little about the real change.
What a later migration needs from this version is built now: a lock that reveals a running application, and a restore, whose way of checking and replacing a file the migration reuses.
The milestone `add-offline-maintenance` planned the command, so waiting makes it smaller than agreed.

Changing it later costs one slice, which needs the restore first.

Relied on by: the change [add-offline-maintenance](../changes/add-offline-maintenance/design.md#migration-waits-for-the-second-schema-version).
