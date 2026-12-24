## MODIFIED Requirements

### Requirement: Formatting and linting
Every Haskell source in `v2/` SHALL pass Fourmolu 0.20.1.0 in check mode with the root `fourmolu.yaml` and HLint 3.10 with its default hints.
The sources of the libraries and the executable SHALL also pass HLint with `v2/.hlint.yaml`, which names the modules and functions that only certain modules may use, as the module-authority spec requires.
The checks MUST NOT rely on broad suppressions, and they cover neither generated files nor legacy code.

#### Scenario: Check the replacement sources
- **WHEN** a contributor runs `rg --files v2 -g '*.hs' -0 | xargs -0 fourmolu-0.20.1.0 --mode check`, `hlint-3.10 v2`, and `hlint-3.10 --hint=v2/.hlint.yaml v2/app v2/persistence v2/runtime v2/src v2/web` from the repository root, or the unversioned `fourmolu` and `hlint` when their `--version` matches
- **THEN** all commands succeed

#### Scenario: A violation fails the check
- **WHEN** a v2 source contains a formatting or lint violation
- **THEN** the corresponding check fails

#### Scenario: A restricted import
- **WHEN** a library module or the executable uses a restricted module or function outside the modules named for it
- **THEN** the lint check fails
