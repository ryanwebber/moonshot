#!/bin/sh
# Builds yaYUL (assembler) and yaAGC (emulator) from the pinned Virtual AGC source into
# .agc-tools/bin, where the moonshot test harness and `moonshot run` look for them.
# yaAGC gets the patches in scripts/yaagc-patches/ (see docs/architecture.md, 11.4).
# It also keeps a listing of Luminary099, assembled from the same source, whose symbol table
# `moonshot scenario` reads (docs/nassp.md, 4).
#
# Usage: scripts/install-agc-tools.sh [--force] [DEST]
#   DEST defaults to <repo>/.agc-tools. Needs curl, tar, patch, make and a C compiler.
#   Skips the build if DEST already holds tools built from the pinned commit and patches.

set -eu

repo=$(cd "$(dirname "$0")/.." && pwd)
. "$repo/scripts/virtualagc.env"

force=no
if [ "${1:-}" = "--force" ]; then
    force=yes
    shift
fi
dest=${1:-"$repo/.agc-tools"}
stamp="$dest/VIRTUALAGC_COMMIT"

sha256() {
    if command -v sha256sum >/dev/null 2>&1; then
        sha256sum "$@" | cut -d' ' -f1
    else
        shasum -a 256 "$@" | cut -d' ' -f1
    fi
}

# The stamp names the commit and the patches, so changing either rebuilds.
patches=$(ls "$repo"/scripts/yaagc-patches/*.patch)
version="$VIRTUALAGC_COMMIT patches $(cat $patches | sha256) luminary099"

if [ "$force" = no ] && [ -x "$dest/bin/yaYUL" ] && [ -x "$dest/bin/yaAGC" ] \
    && [ -f "$dest/bin/Luminary099.lst" ] \
    && [ "$(cat "$stamp" 2>/dev/null)" = "$version" ]; then
    echo "yaYUL and yaAGC are up to date in $dest/bin"
    exit 0
fi

work=$(mktemp -d "${TMPDIR:-/tmp}/moonshot-agc-tools.XXXXXX")
trap 'rm -rf "$work"' EXIT

url="https://github.com/virtualagc/virtualagc/archive/$VIRTUALAGC_COMMIT.tar.gz"
echo "Downloading Virtual AGC $VIRTUALAGC_COMMIT"
curl -sSfL -o "$work/virtualagc.tar.gz" "$url"

actual=$(sha256 "$work/virtualagc.tar.gz")
if [ "$actual" != "$VIRTUALAGC_SHA256" ]; then
    echo "Checksum mismatch for $url" >&2
    echo "  expected $VIRTUALAGC_SHA256" >&2
    echo "  got      $actual" >&2
    exit 1
fi

tar -xzf "$work/virtualagc.tar.gz" -C "$work"
src="$work/virtualagc-$VIRTUALAGC_COMMIT"

for p in $patches; do
    echo "Applying $(basename "$p")"
    patch -s -p1 -d "$src" < "$p"
done

echo "Building yaYUL and yaAGC (log: $dest/build.log)"
mkdir -p "$dest/bin"
if ! make -C "$src" yaYUL yaAGC > "$dest/build.log" 2>&1; then
    tail -n 30 "$dest/build.log" >&2
    echo "Build failed; full log in $dest/build.log" >&2
    exit 1
fi

# Remove the old binaries before copying: macOS caches a binary's code signature by file, so
# overwriting one in place gets the new one killed (SIGKILL) the first time it runs.
rm -f "$dest/bin/yaYUL" "$dest/bin/yaAGC"
cp "$src/yaYUL/yaYUL" "$src/yaAGC/yaAGC" "$dest/bin/"

# yaYUL writes the listing to stdout, and the rope beside MAIN.agc.
echo "Assembling Luminary099 for its symbol table"
if ! (cd "$src/Luminary099" && "$dest/bin/yaYUL" MAIN.agc > "$dest/bin/Luminary099.lst"); then
    echo "yaYUL failed on Luminary099; listing in $dest/bin/Luminary099.lst" >&2
    exit 1
fi
echo "$version" > "$stamp"
echo "Installed yaYUL, yaAGC and Luminary099.lst into $dest/bin"
