# macOS in the gate

Should a pull request wait until its tests have also passed on macOS?

- No: `gate` stays with Linux. macOS is tested every night, after a push to `rewrite` that changes the pins or the tools, and by hand for changes that depend on the platform.
- Yes: `gate` also requires a macOS run if the code, the pins, or the tools change. A pull request that fails there isn’t merged, and nobody has to judge anymore whether a change depends on the platform.

Assumption: no, because a slow or unreliable run would hold up every pull request.
With filled caches, macOS takes 2.5 minutes and Linux 1.6, but only one run has shown this so far.
After a change of the pins, macOS takes 7 to 16 minutes.
Storage tests with time limits failed there twice, and their correction is only a few hours old.

For yes speaks that most pull requests so far had a macOS run by hand anyway.
It makes sense once a few weeks of nightly runs have only failed because of defects in the code.

Changing it later costs a job in `rewrite.yml`, the push trigger of `macos.yml`, the command `macos` in `scripts/pull-request.sh`, and the texts about them in `AGENTS.md` and the development-workflow spec.

Relied on by: `rewrite.yml`, `macos.yml`, and `scripts/pull-request.sh`.
