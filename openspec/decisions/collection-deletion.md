# Deletion of a whole collection (D5)

What happens to the database file when an owner deletes a collection?

- Tombstone: one transaction marks the collection deleted and removes its articles and grants. The file stays until an offline cleanup removes it.
- Drain and delete: the application waits until no request uses the collection, then deletes the file.

Assumption: tombstone, which `design.md` of [add-link-sharing-and-owner-lifecycle](../changes/add-link-sharing-and-owner-lifecycle/design.md) already prefers.
It doesn’t depend on proving that every database handle is closed.

Changing it later costs a schema change and the cleanup command in `add-offline-maintenance`.

Relied on by: nothing yet.
