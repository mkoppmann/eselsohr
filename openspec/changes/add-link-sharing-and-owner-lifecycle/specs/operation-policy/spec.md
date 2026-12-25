## MODIFIED Requirements

### Requirement: Managing descendant links
Inspecting a link SHALL require InspectLinks and revoking it RevokeLinks, and both only reach proper descendants of the acting grant, never the grant itself, its ancestors, or its siblings, except that the root may inspect itself.
The path from the target to the root MUST contain the acting grant and all its ancestors with identical fields.
The target and the grants between may be expired, but the acting grant may not.
Every parent on the path holds Delegate, so these permissions have no effect without it, and neither allows reading articles.
Whether a grant can inspect links at all, and whether it can revoke them, are decisions without a target, which SHALL deny a grant without the permission for it, without Delegate, or at depth four.

#### Scenario: Revoke an expired descendant
- **WHEN** an unexpired grant with RevokeLinks targets an expired proper descendant
- **THEN** the decision allows it

#### Scenario: Matching identifiers with different fields
- **WHEN** a target path contains the acting grant’s identifier with other permissions, another scope, or another deadline
- **THEN** the decision denies the request

#### Scenario: A path without the permission
- **WHEN** a grant without InspectLinks requests an inspection with a malformed path
- **THEN** the denial reveals nothing about the path

#### Scenario: A grant that can’t have links below it
- **WHEN** a grant with InspectLinks and RevokeLinks but without Delegate asks whether it can inspect or revoke links
- **THEN** both decisions deny it, as without these permissions
