## MODIFIED Requirements

### Requirement: Limits of the module rules
The rules SHALL be described as limiting mistakes of cooperating code, not as containing a compromised process.
Types and the dependencies between components enforce a part of them, GHC rejects orphan instances, foreign imports outside of the bindings to SQLite, and top-level functions without a complete signature, and the lint check covers the modules and functions that its configuration names.
Any other authority that a dependency offers is only found by review.

#### Scenario: An unlisted function
- **WHEN** a module with unrestricted IO calls a function of a dependency that the lint configuration doesn’t name
- **THEN** the lint check passes, and the review of the change has to notice it

#### Scenario: A foreign import outside of the bindings
- **WHEN** a module of any other component of the application imports a C function
- **THEN** GHC rejects it
