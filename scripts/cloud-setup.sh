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
export LANG=C.UTF-8 GHCUP_INSTALL_BASE_PREFIX=/opt
bin=/usr/local/bin

note() { echo "[cloud-setup ${SECONDS}s] $*"; }

system_packages() {
    apt-get update -qq
    DEBIAN_FRONTEND=noninteractive apt-get install -y -qq \
        build-essential curl libffi-dev libgmp-dev libncurses-dev pkg-config unzip xz-utils zlib1g-dev
}

haskell() {
    curl -fsSL --retry 3 -o "$bin/ghcup" \
        "https://downloads.haskell.org/~ghcup/$GHCUP_VERSION/x86_64-linux-ghcup-$GHCUP_VERSION" || return 1
    echo "$GHCUP_SHA256  $bin/ghcup" | sha256sum --check --quiet || {
        rm -f "$bin/ghcup"
        return 1
    }
    chmod 755 "$bin/ghcup"
    ghcup install cabal "$CABAL_VERSION" --set || return 1
    timeout 120 /opt/.ghcup/bin/cabal update &
    index=$!
    # Without its documentation, GHC installs in about two thirds of the time.
    ghcup install ghc "$GHC_VERSION" --set \
        --install-targets "install_bin install_lib update_package_db"
    local installed=$?
    ln -sf /opt/.ghcup/bin/* "$bin/"
    return "$installed"
}

system_packages >/tmp/cloud-setup-apt.log 2>&1 || note "apt failed, see /tmp/cloud-setup-apt.log"
note "system packages done"

scripts/install-tools.sh "$bin" >/tmp/cloud-setup-tools.log 2>&1 &
tools=$!
haskell >/tmp/cloud-setup-haskell.log 2>&1 || note "Haskell failed, see /tmp/cloud-setup-haskell.log"
note "Haskell toolchain done"
wait "$tools" || note "tools failed, see /tmp/cloud-setup-tools.log"
[ -z "${index:-}" ] || wait "$index" || note "the package index is missing, run cabal update"

left=$((budget - SECONDS))
if command -v cabal >/dev/null && [ "$left" -gt 30 ]; then
    timeout "$left" cabal build --project-file=cabal-v2.project --enable-tests --only-dependencies \
        --semaphore all >/tmp/cloud-setup-dependencies.log 2>&1 ||
        note "dependencies incomplete, the first build finishes them"
fi
note "finished"
exit 0
