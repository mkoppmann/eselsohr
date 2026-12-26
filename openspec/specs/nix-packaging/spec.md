# nix-packaging Specification

## Purpose
Defines what the Nix flake offers to users, contributors, NixOS servers, and container hosts, and how its builds relate to those of Cabal, which work without Nix.

## Requirements

### Requirement: Package for three platforms
The flake SHALL offer the `eselsohr` executable as its default package for x86-64 Linux, ARM Linux, and Apple Silicon macOS.
It MUST be possible to evaluate the package for one platform on another without building anything.

#### Scenario: Run Eselsohr with Nix
- **WHEN** someone with Nix runs `nix run . -- --version` in the repository
- **THEN** the executable prints its version

#### Scenario: Evaluate the Linux package on a Mac
- **WHEN** the package for x86-64 Linux is evaluated on Apple Silicon macOS without a Linux builder
- **THEN** the evaluation succeeds

### Requirement: Same dependencies as Cabal
The flake SHALL build Eselsohr with the versions and flags in `cabal.project.freeze`, from the unpatched sources on Hackage, and with the version bounds of every package.
GHC, the packages that come with it, and the C libraries apart from the bundled SQLite come from nixpkgs instead, and the comparison with the Haskell advisories doesn’t cover them.
The checks of the flake MUST fail if a version or flag differs, or if `cabal.project` contains a setting that Nix would ignore.

#### Scenario: A pin changes without its Nix expression
- **WHEN** the freeze file names another version or flag of a dependency than the flake uses
- **THEN** the checks of the flake fail and name the package and the difference

#### Scenario: The manifest changes without its Nix expression
- **WHEN** `eselsohr.cabal` gains or loses a dependency and `nix/eselsohr.nix` stays the same
- **THEN** the checks of the flake fail

### Requirement: Tests during the build
The Nix build of Eselsohr SHALL run its test suites, and fail if one of them fails.

#### Scenario: A test fails
- **WHEN** a test fails while Nix builds the package
- **THEN** the build fails and installs nothing

### Requirement: Nix workflow outside of the gate
A workflow SHALL build the checks of the flake on x86-64 Linux, ARM Linux, and Apple Silicon macOS every night, on demand, and for a pull request or a push to the default branch that changes the Nix files, the pins, the manifest, the executable, the code that fetches titles, or the files for systemd and proxies.
On Linux, it also runs the container image and the service without NixOS.
`gate` does not wait for it.
It keeps dependencies only in the cache of the workflows, and publishes nothing.

#### Scenario: A pull request changes only Haskell code
- **WHEN** a pull request changes modules that neither belong to the executable nor fetch titles, and neither the manifest nor the pins
- **THEN** the Nix workflow doesn’t run for it

#### Scenario: Run with unchanged inputs
- **WHEN** a run follows another one with the same Nix files and pins
- **THEN** it builds and tests Eselsohr itself, but none of its dependencies

### Requirement: Checked Nix files
Every Nix file SHALL have the format of nixfmt, and pass statix and deadnix with their default rules unless `scripts/update-nix.sh` generates it.
The Nix workflow checks this with the versions in the pinned nixpkgs.

#### Scenario: Unused code
- **WHEN** a handwritten Nix file contains a binding that nothing uses
- **THEN** the check `lints` of the flake fails and names the line

### Requirement: NixOS module
The flake SHALL offer a NixOS module that runs Eselsohr as a service under its own unprivileged user, with the public origin, the listener, and the quota of a collection as options.
The service MUST start with the system.
The module MUST NOT open a port in the firewall, and it configures a reverse proxy with TLS only if the operator chooses one.
It is only tested on x86-64 Linux.

#### Scenario: Service on a new server
- **WHEN** an operator enables the module with a public origin and activates the configuration
- **THEN** Eselsohr answers on its listener, without any other preparation

#### Scenario: Malformed option
- **WHEN** the public origin has a trailing slash
- **THEN** the service doesn’t start, and the journal names the variable

#### Scenario: Restart
- **WHEN** the server restarts
- **THEN** an existing owner URL still opens its collection

### Requirement: Restrictions of the service on NixOS
The service MUST keep its collections in one directory that only its user and root can access, and have no write access elsewhere.
Its memory contains bearers, so a crash MUST NOT leave a copy of it on the disk.

#### Scenario: Another user reads the data
- **WHEN** an unprivileged user of the server tries to list or read the collections
- **THEN** the access is denied

#### Scenario: Write outside of the data directory
- **WHEN** a process with the user and the restrictions of the service writes outside of its data directory
- **THEN** the write is denied

#### Scenario: Link in the data directory
- **WHEN** a process with the user of the service replaces a directory in the data directory by a link to a directory of root, and the service or the command starts
- **THEN** the owner and the permissions of the directory of root stay as they are

#### Scenario: Crash
- **WHEN** the service crashes on a server that stores core dumps
- **THEN** no core dump of it is stored

### Requirement: Socket on NixOS
By default, the service SHALL listen on the Unix socket `/run/eselsohr/socket`, to which only root and the group of the service can connect.
A member of this group MUST NOT be able to open the collections.
Neither this member nor the service SHALL be able to replace the socket, and the service and its commands MUST NOT be able to connect to the Unix sockets of other services.
A request MUST NOT start a service that root stopped.

#### Scenario: Reverse proxy
- **WHEN** a process with another user and the group of the service connects to the socket and lists the data directory
- **THEN** it receives the pages of Eselsohr, but no access to the data directory

#### Scenario: Another user connects
- **WHEN** a process with another user and without this group connects to the socket
- **THEN** the connection is denied

#### Scenario: Command beside the service
- **WHEN** a command of the module ends while the service runs
- **THEN** the service still answers on the socket

#### Scenario: Socket of another service
- **WHEN** a process with the user and the restrictions of the service or a command connects to a Unix socket that is open to every user
- **THEN** the connection is denied

#### Scenario: Stopped service
- **WHEN** root stops the service and a member of the group connects to the socket
- **THEN** the connection is refused, and the service stays stopped

### Requirement: Collections on NixOS
The module SHALL install a command with which root creates a collection as the user of the service, with its configuration and restrictions.
The owner URL MUST only appear on the standard output of this command, not in the journal.

#### Scenario: Create a collection
- **WHEN** root runs the command while the service is running
- **THEN** it prints an owner URL that the service opens at once, and the journal contains neither this URL nor its bearer

#### Scenario: Create a collection before the first start
- **WHEN** root runs the command on a server on which the service has never run
- **THEN** it creates the collection, which the service opens after its start

### Requirement: Container image
The flake SHALL offer a container image with its package for x86-64 and ARM Linux, as an archive that `docker load` accepts.
It listens on all IPv4 addresses of the container, whose loopback address can’t be reached from outside, so the operator decides where to publish the port, or mounts a directory for a Unix socket.
The public origin MUST be the only setting that the operator has to supply.
The image SHALL contain the certificates that nixpkgs trusts, with which Eselsohr fetches titles.

#### Scenario: Title of a page
- **WHEN** a holder adds an article without a title through a container that can reach its website
- **THEN** the article gets the title of the page

#### Scenario: Container on a new host
- **WHEN** an operator starts the image with a public origin, a new volume, and a read-only root file system
- **THEN** Eselsohr answers on the published port, without any other preparation

#### Scenario: Unix socket in a mounted directory
- **WHEN** the operator mounts a directory with the setgid bit, to which the user of the image can write, and names a path in it as the listener
- **THEN** Eselsohr creates a socket there that only its user and the group of the directory can open

#### Scenario: Missing public origin
- **WHEN** the image starts without a public origin
- **THEN** the container ends with a failure, and its log names the variable

#### Scenario: Stop the container
- **WHEN** an operator stops the container
- **THEN** Eselsohr lets running requests end, and ends with a successful status without being killed

#### Scenario: Replace the container
- **WHEN** the container is removed and another one starts with the same volume
- **THEN** an existing owner URL still opens its collection

### Requirement: Restrictions of the container image
The image SHALL run Eselsohr under an unprivileged user that can change no file of the image outside of its volume.
It MUST NOT contain a shell or a program that runs with the rights of another user.
The image can’t prevent core dumps, which contain bearers, so the documented command limits them.

#### Scenario: Write outside of the volume
- **WHEN** a process with the user of the image writes to a file or directory of the image outside of its volume
- **THEN** the write is denied, also without a read-only root file system

#### Scenario: Look for programs
- **WHEN** the files of the image are searched for a shell and for programs with a setuid or setgid bit
- **THEN** there is none

### Requirement: Collections in a container
The image SHALL allow an operator to create a collection in the running container, with the settings and the volume of this container.
The owner URL MUST only appear on the standard output of this command, not in the log of the container.

#### Scenario: Create a collection in the running container
- **WHEN** the operator executes `eselsohr create-collection` in the running container
- **THEN** it prints an owner URL that the server opens at once, and the log of the container contains neither this URL nor its bearer
