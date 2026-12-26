#!/usr/bin/env bash
# Pack the executable of `scripts/check.sh build` with the files for systemd and the reverse proxies, and the licenses, and print the path of the archive.
# This executable is in the copy that check.sh builds, so call dist-check/build/scripts/pack-release.sh right after it.
# The archive has the layout of the repository, so that the same documented commands install from both.
set -euo pipefail

cd "$(dirname "$0")/.."
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

executable=$(cabal list-bin --project-file=cabal-v2.project exe:eselsohr-v2)
version=$("$executable" --version)
name=${version/ /-}-$(uname -m)-linux
mkdir -p "$work/$name/v2"
install -m 755 --strip "$executable" "$work/$name/eselsohr-v2"
cp -r v2/contrib "$work/$name/v2/"
cp LICENSE "$work/$name/"

# The executable contains its libraries, whose licenses require a copy of their text, and those of the tests do no harm.
# The library rts isn’t on Hackage and has the same license as base.
libraries=$(sed -n 's/.*any\.\([^ ]*\) ==\([0-9.]*\).*/\1-\2/p' cabal-v2.project.freeze | grep -v '^rts-')
cabal get -v0 --destdir="$work/libraries" $libraries
(
    cd "$work/libraries"
    # Without such a file, the pattern of a library stays as it is, and ls fails.
    ls $(printf '%s/LICENSE* ' $libraries) >/dev/null
    find . -name 'LICENSE*' ! -name '*.gz' | sort | xargs tail -n +1
    # Some C code from elsewhere has its license only at the beginning of a file.
    # Perl only warns if it can’t read a file.
    find . -name '*.[ch]' | sort | xargs perl -0777 -ne '
        BEGIN { $SIG{__WARN__} = sub { die @_ } }
        my ($notice) = m{\A\s*(/\*.*?\*/)}s or next;
        print "\n==> $ARGV <==\n$notice\n" if $notice =~ /copyright/i and !$seen{$notice}++'
) >"$work/$name/LICENSES-OF-LIBRARIES"

archive=$PWD/dist-newstyle/$name.tar.gz
# With the user of the runner as their owner, the files could belong to another user of the server.
tar -czf "$archive" -C "$work" --owner=root:0 --group=root:0 "$name"
echo "$archive"
