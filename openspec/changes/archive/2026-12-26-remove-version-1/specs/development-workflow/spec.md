## ADDED Requirements

### Requirement: One Cabal package
The repository SHALL contain a single Cabal package, `eselsohr-v2`, which builds and passes its tests through `cabal-v2.project` with GHC 9.12.5 and Cabal 3.16.1.0.

#### Scenario: Build and test the package
- **WHEN** a contributor runs `cabal build --project-file=cabal-v2.project all` and `cabal test --project-file=cabal-v2.project all --test-show-details=direct` from the repository root
- **THEN** both commands succeed

### Requirement: Required check
A pull request SHALL only be merged into the default branch once `gate` has passed for its last commit.
`gate` MUST fail if the job for the build and the tests or the one for the formatting, the lints, and the specs fails, is cancelled, or is skipped.

#### Scenario: A job is skipped
- **WHEN** one of these jobs doesn’t run for a pull request
- **THEN** `gate` fails, and GitHub refuses the merge

### Requirement: Version 1 stays available
The README SHALL link to the last commit of version 1, `0ea57063ffea77251e83331b81a1fe87cf4294f0`, for readers who want to see the code base before LLMs touched it.

#### Scenario: Look at version 1
- **WHEN** a reader follows the link in the README
- **THEN** GitHub shows the files of version 1, which the default branch no longer contains

## MODIFIED Requirements

### Requirement: Editor integration
The root `hie.yaml` SHALL let HLS 2.15.0.0 typecheck every Haskell source.
Its behavior inside an editor is not verified.

#### Scenario: Typecheck every replacement source
- **WHEN** a contributor runs `rg --files v2 -g '*.hs' -0 | xargs -0 haskell-language-server-wrapper -j 2`
- **THEN** HLS reports every v2 file worked and zero failures

## REMOVED Requirements

### Requirement: Independent replacement package
**Reason**: There is no legacy package anymore from which it could be independent.
**Migration**: “One Cabal package” takes its place.

### Requirement: Scoped legacy jobs
**Reason**: Without the legacy application and its image, `gate` requires the same jobs for every pull request.
**Migration**: “Required check” keeps what it said about `gate`.

### Requirement: Scans of the legacy image
**Reason**: The scanned `Dockerfile` is gone, and its scanners don’t understand the image of the flake.
**Migration**: None.
