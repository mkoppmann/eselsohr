# How long to keep backups

What should the guidance for operators say about old backups?
A deleted article, a deleted collection, and a revoked link live on in every backup from before, and restoring one brings them back.

- Number: delete backups after 30 days. Owners can then be told when deleted data is gone.
- No number: explain what old backups contain, and leave the time to the operator.
- Command: Eselsohr stores backups in a directory and deletes the old ones itself.

Assumption: a number, 30 days.
It is long enough to notice a loss, and an operator who needs another time can choose one.
Eselsohr writes a backup to standard output and never sees it again, so it can’t enforce the time.
A command that deletes files would need a schedule, a place, and names for them, which backup programs already have.

Changing the number costs a sentence.
The command would be a slice of its own, and the backup itself would stay as it is.

Relied on by: the operator guidance in the [README](../../README.md#backups), and the design of [add-offline-maintenance](../changes/add-offline-maintenance/design.md#backup).
