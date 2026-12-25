## MODIFIED Requirements

### Requirement: Formatting and linting
Every Haskell source in `v2/` SHALL pass Fourmolu 0.20.1.0 with the root `fourmolu.yaml` and HLint 3.10 with its default hints, without broad suppressions.
The sources of the libraries and the executable SHALL also pass HLint with `v2/.hlint.yaml`, which names the modules and functions that only certain modules may use, as the module-authority spec requires.
A comment or pragma in a module MUST NOT turn these restrictions off.

#### Scenario: A violation fails the check
- **WHEN** a v2 source contains a formatting or lint violation
- **THEN** `scripts/check.sh quality` fails

#### Scenario: A restricted import
- **WHEN** a library module or the executable uses a restricted module or function outside the modules named for it
- **THEN** `scripts/check.sh quality` fails
