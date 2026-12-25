#!/usr/bin/env bash
# Prepare a cloud environment (Ubuntu 24.04, root) for the replacement.
#
# The environment is only cached when its setup ends within about five minutes.
# The toolchain comes first, and the dependencies are built in the time that is left.
set -uo pipefail

budget=270
cd "$(dirname "$0")/.." || exit 1
# shellcheck source=scripts/versions.env
. scripts/versions.env
export LANG=C.UTF-8
bin=/usr/local/bin

note() { echo "[cloud-setup ${SECONDS}s] $*"; }

system_packages() {
    apt-get update -qq
    DEBIAN_FRONTEND=noninteractive apt-get install -y -qq \
        build-essential curl libffi-dev libgmp-dev libncurses-dev pkg-config unzip xz-utils zlib1g-dev
}

# Unpack the archive at URL with the checksum SHA256 into the directory TARGET.
unpack() { # URL SHA256 TARGET [TAR-OPTION...]
    local archive target=$3
    archive=$(mktemp)
    curl -fsSL --retry 3 --retry-max-time 120 --max-time 120 -o "$archive" "$1" &&
        echo "$2  $archive" | sha256sum --check --quiet &&
        mkdir -p "$target" &&
        xz --decompress --stdout --threads=0 "$archive" | tar --extract --no-same-owner --directory "$target" "${@:4}"
    local unpacked=$?
    rm -f "$archive"
    return "$unpacked"
}

cabal_install() {
    unpack "https://downloads.haskell.org/~cabal/cabal-install-$CABAL_VERSION/cabal-install-$CABAL_VERSION-x86_64-linux-ubuntu24_04.tar.xz" \
        "$CABAL_SHA256" "$bin" cabal &&
        timeout 120 cabal update
}

# GHC runs from its unpacked archive, because installing it takes more than a minute.
# Its documentation and the libraries for profiling are left out.
ghc() {
    local target=/opt/ghc-$GHC_VERSION
    unpack "https://downloads.haskell.org/~ghc/$GHC_VERSION/ghc-$GHC_VERSION-x86_64-ubuntu20_04-linux.tar.xz" \
        "$GHC_SHA256" "$target" --strip-components=1 \
        --exclude='*/doc' --exclude='*_p.a' --exclude='*.p_hi' --exclude='*_p.so' --exclude='*.p_dyn_hi' || return 1
    (
        cd "$target" &&
            ./configure --disable-ld-override &&
            rm lib/settings &&
            make lib/settings
    ) || return 1
    ln -sf "$target"/bin/* "$bin/"
}

system_packages >/tmp/cloud-setup-apt.log 2>&1 || note "apt failed, see /tmp/cloud-setup-apt.log"
note "system packages done"

scripts/install-tools.sh "$bin" >/tmp/cloud-setup-tools.log 2>&1 &
tools=$!
cabal_install >/tmp/cloud-setup-cabal.log 2>&1 &
cabal=$!
ghc >/tmp/cloud-setup-ghc.log 2>&1 || note "GHC failed, see /tmp/cloud-setup-ghc.log"
wait "$cabal" || note "Cabal or its package index failed, see /tmp/cloud-setup-cabal.log"
note "Haskell toolchain done"
wait "$tools" || note "tools failed, see /tmp/cloud-setup-tools.log"

left=$((budget - SECONDS))
if command -v cabal >/dev/null && [ "$left" -gt 30 ]; then
    timeout "$left" cabal build --project-file=cabal-v2.project --enable-tests --only-dependencies \
        --semaphore all >/tmp/cloud-setup-dependencies.log 2>&1 ||
        note "dependencies incomplete, the first build finishes them"
fi
note "finished"
exit 0
