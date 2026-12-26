#!/usr/bin/env bash
# The checks that CI runs, for local use: quality, specs, build, or all.
#
# build uses a copy in dist-check, so the sources can be edited meanwhile.
set -euo pipefail

cd "$(dirname "$0")/.."
export LANG=C.UTF-8 OPENSPEC_TELEMETRY=0
project=--project-file=cabal-v2.project
sources=$PWD/dist-check/sources
copy=$PWD/dist-check/build

die() {
    echo "$*" >&2
    exit 1
}

quality() {
    git ls-files -z --cached --others --exclude-standard 'v2/*.hs' | xargs -0 fourmolu --mode check
    hlint v2
    module_rules
    # Compared with the empty tree, so that committed whitespace errors fail too.
    git diff --check "$(git hash-object -t tree /dev/null)"
}

# Check the restrictions of v2/.hlint.yaml in everything except the tests.
# With --show, a comment in a module can’t turn them off, and --only hides the default hints.
module_rules() {
    local kind only=()
    for kind in module identifiers function extensions flags; do
        only+=(--only="Avoid restricted $kind")
    done
    git ls-files -z --cached --others --exclude-standard 'v2/*.hs' ':!v2/test*' |
        xargs -0 hlint --hint=v2/.hlint.yaml --show "${only[@]}"
}

specs() {
    openspec validate --all --strict
    # OpenSpec only remarks on long requirements.
    # Those of active changes are shortened when they become part of the specs.
    # Perl also only warns if it can’t read a file.
    perl -CSD -0777 -ne '
        BEGIN { $SIG{__WARN__} = sub { die @_ } }
        while (/^### Requirement: (\N+)\s+(.*?)\s*^#+ /gms) {
            my ($name, $text) = ($1, $2);
            next if length $text <= 500;
            print STDERR "$ARGV: \"$name\" has ", length $text, " characters, and 500 are allowed.\n";
            $failed = 1;
        }
        END { $? ||= $failed }' openspec/specs/*/spec.md
}

# Copy the sources, and enter the copy.
enter_copy() {
    mkdir -p "$copy"
    # Child processes inherit this lock, so it also holds while one of them outlives a stopped check.
    exec 9>dist-check/lock
    perl -MFcntl=:flock -e 'open my $lock, ">&=", 9 or die $!; exit !flock $lock, LOCK_EX | LOCK_NB' ||
        die "Another check still uses dist-check."
    rm -rf "$sources"
    mkdir "$sources"
    { git ls-files -z --cached --others --exclude-standard && printf 'cabal-v2.project.local\0'; } |
        perl -0lne 'print if -f' | tar --null -T - -cf - | tar -xf - -C "$sources"
    cd "$copy"
    restore_copy
}

# Undo every change of the copy except for the results of earlier builds.
# Every file gets a new time, so Cabal compares its content instead of relying on a time that an edit may have kept.
restore_copy() {
    find . -mindepth 1 -maxdepth 1 ! -name dist-newstyle -exec rm -rf {} +
    cp -R "$sources/." .
}

build() {
    enter_copy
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
