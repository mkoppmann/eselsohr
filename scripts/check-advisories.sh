#!/usr/bin/env bash
# Compare the pinned packages, GHC, and Cabal with the published advisories for Haskell.
#
# This needs x86-64 Linux and the network, so it isn’t part of scripts/check.sh.
# scripts/osv-scanner.toml lists the advisories that don’t affect the replacement.
set -euo pipefail

cd "$(dirname "$0")/.."
# shellcheck source=scripts/versions.env
. scripts/versions.env
freeze=cabal-v2.project.freeze

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

scanner=$work/osv-scanner
curl -fsSL --retry 2 --max-time 60 -o "$scanner" \
    "https://github.com/google/osv-scanner/releases/download/v$OSV_SCANNER_VERSION/osv-scanner_linux_amd64"
echo "$OSV_SCANNER_SHA256  $scanner" | sha256sum --check --quiet
chmod +x "$scanner"

package() { # ECOSYSTEM NAME VERSION
    echo "{\"package\": {\"ecosystem\": \"$1\", \"name\": \"$2\", \"version\": \"$3\"}}"
}

# The scanner downloads all advisories and compares them here.
# It exits with 1 if one of them applies, and with another status if it can’t tell.
scan() { # FREEZE-FILE GHC-VERSION CABAL-VERSION
    local pins=$1 ghc=${2:?} cabal=${3:?}
    # The freeze file names neither the compiler with its runtime system nor the tool cabal and its library.
    echo "{\"results\": [{\"packages\": [
        $(package GHC ghc "$ghc"), $(package GHC rts "$ghc"),
        $(package Hackage cabal-install "$cabal"), $(package Hackage Cabal "$cabal"), $(package Hackage Cabal-syntax "$cabal")
    ]}]}" >"$work/tools.json"
    timeout 60 "$scanner" scan source --config scripts/osv-scanner.toml \
        --offline-vulnerabilities --download-offline-databases --local-db-path "$work" \
        --lockfile "cabal.project.freeze:$pins" --lockfile "osv-scanner:$work/tools.json"
}

# The scanner skips what it can’t read, and a scan that finds nothing looks the same as one that doesn’t work.
# So the same pins with old versions of Warp, GHC, and Cabal have to fail first,
# and each version in the freeze file has to count as a package.
sed 's/any\.warp ==[0-9.]*/any.warp ==3.4.16/' "$freeze" >"$work/old.freeze"
status=0
report=$(scan "$work/old.freeze" 9.12.1 3.10.1.0 2>&1) || status=$?
versions=$(grep -o '==' "$freeze" | wc -l)
for expected in "found $versions packages" osv.dev/{HSEC-2026-0013,HSEC-2025-0001,HSEC-2023-0015}; do
    if [ "$status" != 1 ] || [[ $report != *"$expected"* ]]; then
        printf '%s\n' "$report" "The scan of old versions ended with status $status. Expected 1 and: $expected" >&2
        exit 2
    fi
done

scan "$freeze" "$GHC_VERSION" "$CABAL_VERSION"
