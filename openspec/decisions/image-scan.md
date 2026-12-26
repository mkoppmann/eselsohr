# A scanner for the container image

Should a nightly run compare the C libraries of the container image, such as glibc and zlib, with published advisories?

- No: they get fixed by `nix flake update` in each health pass.
- Yes: somebody has to review the matches every few weeks.

Assumption: no.
The scanners of version 1 don’t understand the new image.
The advisories of Debian match a current nixpkgs 99 times, because they don’t know which problems nixpkgs has fixed.
The nightly comparison still covers the Haskell packages and SQLite.

Changing it later costs a script and the first review.

Relied on by: [remove-version-1](../changes/archive/2026-12-26-remove-version-1/design.md#no-scan-of-the-new-image), which removes the old scan and the requirement of a scanner.
