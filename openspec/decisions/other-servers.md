# Servers without NixOS and containers

What should Eselsohr offer for servers that use neither NixOS nor containers?

- Nothing: whoever wants this builds the executable with Cabal and writes a service for it. The README names the variables, directories, and libraries that it needs.
- Unit: also a systemd unit with the restrictions of the NixOS module, for an executable that the operator installs.
- Binaries: also the unit, and a workflow that builds the executable for Linux from each version tag, which the author checks and publishes.

Assumption: nothing.
The container image runs on every Linux server, and nobody has asked for another way yet.
A unit repeats about 30 settings of the module and needs its own test, or both drift apart.
A binary only runs on systems whose glibc is recent enough, and has to be built and published again for every fix of a library.

With this assumption, `cut-over-to-root-package` removes `contrib/` with the units of the legacy package for systemd and FreeBSD.
Adding a unit or binaries later leaves everything else as it is.

Relied on by: the changes [add-native-deployment](../changes/add-native-deployment/design.md#two-ways-to-run-on-a-server) and [cut-over-to-root-package](../changes/cut-over-to-root-package/tasks.md).
