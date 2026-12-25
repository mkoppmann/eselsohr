# The container image in a registry

Should the container image be published, for example on `ghcr.io`?

- No: whoever wants the image builds it with Nix, which compiles the dependencies for some minutes. A server without Nix gets it as an archive from another machine.
- Yes, by hand: the author pushes the image of a release, as with the optional binaries of `add-native-deployment`.
- Yes, by a workflow: `docker run` finds the image without Nix, and it can be built again every night, which also updates its C libraries after an update of `flake.lock`. This workflow needs write access to the packages of the repository, with which a compromised action could replace the image.

Assumption: no, because there is no release of Eselsohr 2 yet, and agents publish nothing.
For someone who uses Docker, but not Nix, the image only becomes useful once it is published, so this is worth deciding before the first release.

Changing it later costs a job in `nix.yml` or a paragraph for the author, and a few lines in the README and the spec.

Relied on by: the change [add-nix-flake](../changes/add-nix-flake/proposal.md).
