# Reach of the module rules

How far do the object-capability rules for modules reach?

- Boundary: the storage adapter keeps `IO` and its transaction types inside. It receives the directory, the clock, and the random generator as arguments, and everything above it uses Bluefin capabilities.
- Everything: the adapter also runs in `Eff`, with the connection and the transaction as Bluefin capabilities.

Assumption: boundary, as described in `design.md` of [adopt-bluefin-capabilities](../changes/adopt-bluefin-capabilities/design.md).
The transaction types seal a checked request more strictly than Bluefin’s scopes do, so they would have to stay either way, and the adapter’s rollback and cancellation are tested in their current form.

Changing it later costs another port of the adapter and its tests, without changes to the code above it.

Relied on by: [#537](https://github.com/mkoppmann/eselsohr/pull/537), [#559](https://github.com/mkoppmann/eselsohr/pull/559), [#562](https://github.com/mkoppmann/eselsohr/pull/562).
