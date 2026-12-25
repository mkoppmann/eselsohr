## MODIFIED Requirements

### Requirement: Cache keys reflect build inputs
The replacement workflows that build with Cabal SHALL key their cache of GHC by the operating system, architecture, and compiler version, and their cache of the dependencies also by the Cabal version and the dependency inputs, which are `cabal-v2.project` and `cabal-v2.project.freeze`.
They MUST use the committed dependency pins rather than updating or freezing dependencies before restoring a cache.
A key MUST NOT name inputs, such as a compiler matrix, that the workflow does not have.
Both keys leave out the C compiler and the system libraries of the runner, which GitHub updates under an unchanged name.
No run has used a cache from before such an update yet.
The Nix workflow SHALL key its cache of the dependencies by the platform, `flake.lock`, and the Nix files that describe them, which also decide about the compiler and the C libraries.

#### Scenario: Dependency pins change
- **WHEN** a commit changes the freeze file or the project file
- **THEN** the run uses a different key for the dependencies and does not reuse a build produced from the old pins

#### Scenario: Warm run
- **WHEN** a run follows another with unchanged inputs on the same platform
- **THEN** it restores GHC and the dependencies and still builds and tests the current source
