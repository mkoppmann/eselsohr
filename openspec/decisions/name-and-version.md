# Name and version of Eselsohr 2

Should Eselsohr 2 be called `eselsohr` with the version 2.0.0, instead of `eselsohr-v2` with the version 0.1.0.0?

- Yes: the package, the executable, and the container image get this name and version.
- Name: they get the name, but keep the version until the first release.
- No: only the files move to the root.

Assumption: yes.
Nobody uses the old name yet, and version 1 is also `eselsohr` 0.1.0.0, so the name alone would be ambiguous.

Changing it later costs a commit, and after the first release also new units and commands for operators.

Relied on by: the last pull request of [cut-over-to-root-package](../changes/cut-over-to-root-package/design.md#name-and-version), which the author merges.
