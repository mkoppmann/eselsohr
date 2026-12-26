#!/usr/bin/env bash
# Install Fourmolu, HLint, OpenSpec, and Markdownlint on x86-64 Linux into the directory $1.
set -euo pipefail

target=${1:?usage: scripts/install-tools.sh DIRECTORY}
# shellcheck source=scripts/versions.env
. "$(dirname "$0")/versions.env"

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
mkdir -p "$target"

fetch() { # URL SHA256 FILE
    curl -fsSL --retry 3 --max-time 120 -o "$work/$3" "$1"
    echo "$2  $work/$3" | sha256sum --check --quiet
}

fourmolu="fourmolu-$FOURMOLU_VERSION-linux-x86_64"
fetch "https://github.com/fourmolu/fourmolu/releases/download/v$FOURMOLU_VERSION/$fourmolu.zip" \
    "$FOURMOLU_SHA256" fourmolu.zip
unzip -q "$work/fourmolu.zip" -d "$work"
install -m 755 "$work/$fourmolu/fourmolu" "$target/fourmolu"

fetch "https://github.com/ndmitchell/hlint/releases/download/v$HLINT_VERSION/hlint-$HLINT_VERSION-x86_64-linux.tar.gz" \
    "$HLINT_SHA256" hlint.tar.gz
tar -xzf "$work/hlint.tar.gz" -C "$work"
# HLint finds its data directory next to the executable.
rm -rf "$target/.hlint-$HLINT_VERSION"
cp -R "$work/hlint-$HLINT_VERSION" "$target/.hlint-$HLINT_VERSION"
ln -sf ".hlint-$HLINT_VERSION/hlint" "$target/hlint"

npm install --silent --no-fund --no-audit --ignore-scripts \
    --prefix "$target/.npm" "@fission-ai/openspec@$OPENSPEC_VERSION" "markdownlint-cli2@$MARKDOWNLINT_CLI2_VERSION"
ln -sf .npm/node_modules/.bin/{openspec,markdownlint-cli2} "$target/"
