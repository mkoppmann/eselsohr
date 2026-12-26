# Design

## Context

Without version 1, most of the switch is `git mv` and a replacement of names and paths, with an unchanged freeze file.
Three things need more:

- HLint reads `.hlint.yaml` in the root by itself, so the restrictions of `v2/.hlint.yaml` would also apply to the tests, which break them.
- The Nix source of the package is `v2/`. The whole repository in its place would build Eselsohr again after every change of a text.
- cabal2nix reads a directory with the manifest, not the manifest alone.

## Goals / Non-Goals

**Goals:**

- The commands of a usual Cabal project work in the root.
- Other work doesn’t wait for the author.

**Non-Goals:**

- Fewer directories. `app`, `src`, `web`, and the others keep their names next to `nix`, `openspec`, and `scripts`.

## Decisions

### One last pull request for the author

`AGENTS.md` lets this change end as a pull request that the author merges.
It contains the name, the version, the move, and the specs with the archived change, each as a commit of its own, so that the author approves the switch as a whole and the specs never describe a state in between.
It also removes this sentence from the limits in `AGENTS.md`, and the merge answers the decision about the name.

Separate pull requests for names and paths would touch most of these lines twice, and the first one would already contain the name that the author hasn’t confirmed.

Other pull requests can still be merged while this one waits.
A rebase then moves their changes too, and a search for `v2` finds what they added.

### Name and version

Version 1 is also called `eselsohr` and has the version 0.1.0.0, so the new name comes with the version 2.0.0.
The other options were the name alone, which would be ambiguous until the first release, and only the move, which would keep a name that nothing requires anymore.
Changing either later costs a commit, and after the first release also new units and commands for operators.

### Restrictions of modules in `scripts/`

The restrictions move to `scripts/module-rules.yaml`, where only `scripts/check.sh` finds them.
In the root, a second configuration would have to turn them off for the tests again.

### The Nix source as a list

The source contains the manifest, the license, and the directories that the manifest names.
A list of exceptions, as for `v2/`, would have to grow with each new file in the root.

### Any name of the default branch

The workflows start for both `main` and `rewrite`, `scripts/pull-request.sh` asks GitHub for the default branch, and texts call it by this name.
So the author can rename the branch before or after the last pull request, or never, and the next health pass removes the unused name.
A pull request with the new name would have to be merged at the same moment instead.

### What only the author can do

1. Set a tag on version 1, at any time:
   `git fetch origin && git tag eselsohr-1 0ea57063ffea77251e83331b81a1fe87cf4294f0 && git push origin eselsohr-1`
2. Merge the last pull request.
3. At any time before the renaming, change the setup script of the cloud environment: clone without `--branch rewrite`, and let the rule in `autoMode` allow merges into the default branch, also if this is `main`.
   Otherwise, new sessions can’t merge after the renaming, and lack the tools once the cache is rebuilt.
4. Rename the branch in the settings of the repository, once the tag exists and 1.1 is merged:
   - Wait until no pull request merges automatically, which `scripts/pull-request.sh list` shows, because GitHub may merge it without `gate` while the ruleset is disabled.
   - Let the ruleset “rewrite: frozen” apply only to `openspec-migration`.
   - Disable “rewrite: integration”, which forbids the renaming, and let it apply to the default branch.
   - Delete `main`, whose commits `rewrite` contains, and rename `rewrite` to `main`. GitHub changes the base of open pull requests.
   - Enable “rewrite: integration” again.

A flake that names the branch, as in `github:mkoppmann/eselsohr/rewrite`, then has to leave it out.
Moving `main` forward to `rewrite` and changing the default branch would work too, but open pull requests would keep the old base.

## Risks / Trade-offs

- [A wrong pattern in `scripts/check.sh` checks no files and passes] → The task tries a formatting error, a hint, and each kind of restriction.
- [A replacement of `v2` also changes bearers, their hashes, or a test of them] → The hash of a stored bearer in the tests must stay the same.
- [The caches of the workflows belong to the old name of the branch] → The first runs after the renaming take some minutes longer.
- [Nobody has tried the renaming] → GitHub shows a refusal at once, and no step loses a commit.
