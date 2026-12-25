#!/usr/bin/env bash
# Write the Nix expressions of Eselsohr and of its dependencies to nix/.
#
# Run this after a change of v2/eselsohr-v2.cabal, cabal-v2.project, its freeze file, or flake.lock.
# It needs Nix and the package index of Hackage, which `cabal update` downloads.
set -euo pipefail

cd "$(dirname "$0")/.."
index=${1:-${XDG_CACHE_HOME:-$HOME/.cache}/cabal/packages/hackage.haskell.org/01-index.tar}
[ -f "$index" ] || {
    echo "$index is missing. Run cabal update, or call this script with the absolute path of the index." >&2
    exit 1
}

tools=$(nix build --no-link --print-out-paths --inputs-from . \
    nixpkgs#cabal2nix-unwrapped nixpkgs#jq.bin nixpkgs#libarchive nixpkgs#nixfmt)
while read -r path; do PATH=$path/bin:$PATH; done <<<"$tools"

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

system=$(nix eval --raw --impure --expr builtins.currentSystem)
nix eval --json ".#checks.$system.generated.pins" >"$work/pins.json"
state=$(jq -r '."index-state"' "$work/pins.json")

# bsdtar doesn’t read the format of Cabal, and leaves out the given second.
time=$(tr TZ '  ' <<<"$state")UTC
newest=$(bsdtar -cf - --newer-mtime "$time -1 second" "@$index" | bsdtar -tf - | wc -l)
[ "$newest" -gt 0 ] || {
    echo "$index is older than the index state $state. Run cabal update." >&2
    exit 1
}

# cabal2nix reads the whole index again for each package, which takes seconds and a gigabyte of memory.
# So it gets an index with nothing but the pinned packages, and with the revisions that Cabal knows.
{
    jq -r '.packages | keys[] | "--include=\(.)/*"' "$work/pins.json"
    echo "@$index"
} | tr '\n' '\0' | xargs -0 bsdtar -cf "$work/index.tar" --older-mtime "$time 1 second"

# The system is fixed, because a Mac would write other files.
{
    echo "# Written by scripts/update-nix.sh."
    echo "{ index-state = \"$state\"; packages = {"
    jq -r '.packages | to_entries[]
        | [.key, (.value.flags[] | "--flag=\(.)"), "cabal://\(.key)-\(.value.version)"]
        | join(" ")' "$work/pins.json" |
        while read -r name arguments; do
            echo "$name ="
            # shellcheck disable=SC2086 # The arguments are separated by spaces.
            cabal2nix --system x86_64-linux --hackage-db "$work/index.tar" --no-check --no-haddock $arguments
            echo ";"
        done
    echo "}; }"
} | nixfmt - >"$work/hackage.nix"
cabal2nix --system x86_64-linux --src-expression ../v2 v2 | nixfmt - >"$work/eselsohr-v2.nix"

cp "$work/hackage.nix" "$work/eselsohr-v2.nix" nix/

# Nix ignores files that Git doesn’t know.
git add --intent-to-add nix
git status --short nix
