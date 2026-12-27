# Replacement of the SQLite libraries

What should replace `direct-sqlite` and `sqlite-simple`?

- Own: small bindings of our own, with the SQLite of the system.
- Dani: `dani-sqlite`, a maintained fork of both, also with the SQLite of the system.
- Copy: small bindings of our own, with a copy of SQLite in the repository.

Assumption: own.
Eselsohr uses about 25 functions of SQLite, and `dani-sqlite` also depends on a single person.
Systems update their SQLite, while every fix for a copy would need a release of Eselsohr.

Changing it later costs the component `sqlite`, because only this one knows the C functions.

Relied on by: [replace-sqlite-bindings](../changes/replace-sqlite-bindings/design.md).
