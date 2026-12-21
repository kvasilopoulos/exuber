#!/usr/bin/env bash
# Vendors a pinned exubercore tag or commit sha into src/vendor/exubercore/.
# VERSION records `git describe`, e.g. v0.7.0 or v0.7.0-2-g1a2b3c4.
# Run before `R CMD build` -- CRAN tarballs must be self-contained, so this
# is a release-time step, not something the build itself does.
set -euo pipefail

TAG="${1:-v0.1.0}"
REPO="https://github.com/kvasilopoulos/exubercore.git"
PKG_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
DEST="$PKG_ROOT/src/vendor/exubercore"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

echo "Fetching exubercore@$TAG..."
git clone --quiet "$REPO" "$TMP"
git -C "$TMP" -c advice.detachedHead=false checkout --quiet "$TAG"

rm -rf "$DEST"
mkdir -p "$DEST"
cp -r "$TMP/include" "$DEST/include"
cp -r "$TMP/src" "$DEST/src"
git -C "$TMP" describe --tags --always > "$DEST/VERSION"

echo "Vendored exubercore $TAG into src/vendor/exubercore/"
