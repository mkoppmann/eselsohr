#!/usr/bin/env bash
# The checks that CI runs, for local use: quality, specs, build, or all.
#
# build uses a copy in dist-check, so the sources can be edited meanwhile.
#
# mutations SUITE COMMAND... breaks this copy with one COMMAND after the other, and shows which mistakes the tests of SUITE notice.
# TASTY_PATTERN limits these tests, for example:
#   TASTY_PATTERN=days scripts/check.sh mutations eselsohr-test 'perl -pi -e "s/days >= 1/days >= 2/" src/Eselsohr/Link.hs'
set -euo pipefail

cd "$(dirname "$0")/.."
export LANG=C.UTF-8 OPENSPEC_TELEMETRY=0
sources=$PWD/dist-check/sources
copy=$PWD/dist-check/build

die() {
    echo "$*" >&2
    exit 1
}

# Print the names of the Haskell files that Git doesn’t ignore, each followed by a zero byte.
haskell_files() { # [PATHSPEC...]
    git ls-files -z --cached --others --exclude-standard '*.hs' "$@"
}

quality() {
    haskell_files | xargs -0 fourmolu --mode check
    haskell_files | xargs -0 hlint -j
    module_rules
    markdownlint-cli2
    relative_links
    # Compared with the empty tree, so that committed whitespace errors fail too.
    git diff --check "$(git hash-object -t tree /dev/null)"
}

# Check the restrictions of scripts/module-rules.yaml in everything except the tests.
# With --show, a comment in a module can’t turn them off, and --only hides the default hints.
module_rules() {
    local kind only=()
    for kind in module identifiers function extensions flags; do
        only+=(--only="Avoid restricted $kind")
    done
    haskell_files ':!test*' | xargs -0 hlint -j --hint=scripts/module-rules.yaml --show "${only[@]}"
}

# Check that every relative link in a Markdown file, also that of an image, leads to a file or directory, and to a heading if it names one.
# Markdownlint checks the links to headings of the same file.
relative_links() {
    git ls-files -z --cached --others --exclude-standard '*.md' ':!.agents' ':!.claude' | xargs -0 perl -CSD -0777 -ne '
        # The inode stands for a file, since links from different directories name different paths.
        my $inode = (stat $ARGV)[1];
        my $directory = $ARGV =~ s{[^/]*$}{}r;
        s/^ *```.*?^ *```$//gms;
        for (/^#+ (.+)/gm) {
            # GitHub also numbers repeated headings, so a link to the second one fails here.
            my $anchor = lc s/\]\(.*?\)//gr;
            $anchor =~ s/[^\w -]//g;
            $anchor =~ tr/ /-/;
            $targets{"$inode#$anchor"} = 1;
        }
        s/`.*?`//g;
        while (/(?:\]\(|^\[(?!\^).*?\]: |\bsrc=")(?![a-z]+:)([^\s)"#]+)(#[^\s)"]*)?/gm) {
            my $linked = (stat "$directory$1")[1];
            $targets{$linked} = 1 if $linked;
            push @links, [$linked . $2, "$ARGV: The link to $1$2 leads nowhere.\n"];
        }
        END {
            for (@links) {
                my ($target, $message) = @$_;
                next if $targets{$target};
                print STDERR $message;
                $? = 1;
            }
        }'
}

specs() {
    # OpenSpec only remarks on a delta that doesn’t fit the specs.
    openspec validate --all --strict 2>&1 | awk '{ print } /Archive would refuse/ { refused = 1 } END { exit refused }'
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
    { git ls-files -z --cached --others --exclude-standard && printf 'cabal.project.local\0'; } |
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
    # Without all:tests, Cabal builds some suites while others already run, and load can exceed their time limits.
    cabal build all all:tests
    cabal test all --test-show-details=direct
    cabal run -v0 eselsohr -- --version
}

mutations() {
    [ $# -ge 2 ] || usage
    local suite=$1 command problems=0 log=$PWD/dist-check/mutations.log
    shift
    enter_copy
    cabal build -v1 "$suite"
    cabal test "$suite" >"$log" 2>&1 || die "The tests already fail without a mistake, see $log."
    for command; do
        printf '\n%s\n' "$command"
        restore_copy
        GIT_CEILING_DIRECTORIES=${copy%/*} bash -euo pipefail -c "$command" || die "This command failed."
        ! diff -r -U0 -x dist-newstyle "$sources" . || die "This command changed nothing in $copy, where it ran."
        if ! cabal build "$suite" >"$log" 2>&1; then
            echo "DOESN’T COMPILE:"
            tail -n 20 "$log"
        elif cabal test "$suite" >"$log" 2>&1; then
            echo "NOT NOTICED"
        elif grep -E '^ .* (FAIL|TIMEOUT)' "$log"; then
            echo "noticed"
            continue
        else
            echo "NO TEST FAILED, BUT THE RUN DID:"
            tail -n 20 "$log"
        fi
        problems=$((problems + 1))
    done
    [ "$problems" = 0 ]
}

usage() {
    echo "usage: scripts/check.sh [quality|specs|build|all|mutations SUITE COMMAND...]" >&2
    exit 2
}

# The status gets lost in a pipe or before another command, but this line doesn’t.
# A signal also ends the script here, but with the status of the last command, so only its end counts as success.
part=${1:-all}
result=FAILED
trap 'echo "check.sh $part: $result" >&2' EXIT
case $part in
    quality | specs | build) "$part" ;;
    all)
        quality
        specs
        build
        ;;
    mutations) "$@" ;;
    *) usage ;;
esac
result=passed
