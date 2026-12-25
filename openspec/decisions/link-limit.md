# The number of links

How many links may a collection have, and who decides this?
A holder with Delegate can issue them as fast as the server answers, and each one takes space, prolongs deletions, and appears in the link list.

- Constant: 1,000 links for every collection, including the owner link and expired ones, which stay until someone revokes them. Only the owner can issue the last 100, so that no other holder can keep the owner from issuing links.
- Operator: the same limit, but a variable like `ESELSOHR_COLLECTION_QUOTA` changes it for all collections.
- Valid links only: expired ones don’t count, so nobody has to remove them, but a holder can fill the disk with links that expire after a day.
- None: a holder with Delegate can fill the disk.

Assumption: a constant of 1,000.
One new link a day reaches it after almost three years, and the owner can make room by revoking old ones.
Removing expired links automatically would hide them from the link list, and a clock that is wrong for a moment would remove valid ones.
The right number depends less on the machine than the quota of articles does, so another variable seems not worth its explanation yet.

Changing the numbers later changes two constants and a sentence in the link-sharing spec.
A variable costs an entry in the configuration and a field in the host of the Store.

Relied on by: tasks 2.2 and 2.3 of the change [add-link-sharing-and-owner-lifecycle](../changes/archive/2026-12-25-add-link-sharing-and-owner-lifecycle/design.md#number-of-links).
