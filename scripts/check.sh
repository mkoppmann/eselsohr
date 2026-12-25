#!/usr/bin/env bash
# The checks that CI runs, for local use: quality, specs, build, or all.
set -euo pipefail

cd "$(dirname "$0")/.."
export LANG=C.UTF-8 OPENSPEC_TELEMETRY=0
project=--project-file=cabal-v2.project

quality() {
    git ls-files -z --cached --others --exclude-standard 'v2/*.hs' | xargs -0 fourmolu --mode check
    hlint v2
    # Compared with the empty tree, so that committed whitespace errors fail too.
    # The excluded files belong to the legacy package and have such errors.
    git diff --check "$(git hash-object -t tree /dev/null)" -- . \
        ':!bin/format' ':!.github/workflows/code-scanning.yml' ':!.github/workflows/scorecards.yml'
}

specs() {
    openspec validate --all --strict
}

build() {
    cabal build "$project" all
    cabal test "$project" all --test-show-details=direct
    cabal run -v0 "$project" eselsohr-v2 -- --version
}

case ${1:-all} in
    quality) quality ;;
    specs) specs ;;
    build) build ;;
    all)
        quality
        specs
        build
        ;;
    *)
        echo "usage: scripts/check.sh [quality|specs|build|all]" >&2
        exit 2
        ;;
esac
