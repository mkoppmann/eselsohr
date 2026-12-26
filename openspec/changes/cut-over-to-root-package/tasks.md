# Tasks

These are outlined slices; before /opsx:apply, expand the next slice into bounded tasks naming scope, non-goals, likely files, completion checks, and security constraints, and settle the decisions it consumes.
Work on a dedicated cutover branch and avoid parallel branches that change paths.

## 1. Move without behavior changes

- [ ] 1.1 Move the replacement package, its project and freeze files, the HLS configuration, and the paths and names in the Nix files to the root with the accepted executable name and unchanged pins; verified by root build, test, and `cabal run eselsohr -- --version`, Quality, HLS, `nix flake check`, and a solved plan whose dependency versions match the previous freeze file.

## 2. Remove legacy code

- [ ] 2.1 Remove the legacy `src/`, `app/`, `test/`, `eselsohr.cabal`, `Dockerfile`, and both files in `contrib/` once no consumer remains, and move the files of `v2/contrib/` there and `v2/OPERATING.md` to the root; verified by root build and test, Quality, HLS, and a search showing no remaining reference to the legacy `Lib` tree.

## 3. Prune dependencies, scripts, and workflows

- [ ] 3.1 Remove dependencies, scripts, and workflows used only by the legacy package, keeping the checks the replacement needs, and settle how the image of the flake is scanned instead of the legacy one; verified by root build and test and by inspecting each removed file's consumers.

## 4. Update documentation and specs

- [ ] 4.1 Update `AGENTS.md`, the README, `OPERATING.md`, and the verification vocabulary in `openspec/config.yaml`, and remove documentation that no longer describes the code; verified by a search for `v2/`, `cabal-v2.project`, and `eselsohr-v2`, and Diff checks.
- [ ] 4.2 Extend this change's `development-workflow` delta from the main spec as it stands at cutover: MODIFIED requirements for `Version command`, `Pinned dependency resolution`, `Formatting and linting`, `Editor integration`, and any requirement archived since, such as those from `add-native-ci`, that names `v2/`, `cabal-v2.project`, or `eselsohr-v2`, a RENAMED entry for `Independent replacement package`, and the same for `nix-packaging`; verified by `openspec show cut-over-to-root-package`, the same search over the delta, and the Specs check.
- [ ] 4.3 Point readers of the README who want to see the version before LLMs touched the code base to the tag `eselsohr-1`; verified by reading the link, whose target exists only after 5.2.

## 5. Exit review

- [ ] 5.1 Review the cutover against the accepted end-to-end flows; verified by root `cabal test` and `cabal run eselsohr`, Quality, HLS, Specs, and Diff checks.
- [ ] 5.2 Ask the author in the description of the pull request to set the tag `eselsohr-1` on `0ea57063ffea77251e83331b81a1fe87cf4294f0` before the merge; verified by `git ls-remote --tags origin` and by following the link in the README.
