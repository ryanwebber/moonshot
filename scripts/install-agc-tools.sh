#!/bin/sh
# Builds yaYUL (assembler) and yaAGC (emulator) from the pinned Virtual AGC source into
# .agc-tools/bin, where the moonshot test harness and `moonshot run` look for them.
#
# Usage: scripts/install-agc-tools.sh [--force] [DEST]
#   DEST defaults to <repo>/.agc-tools. Needs curl, tar, make and a C compiler.
#   Skips the build if DEST already holds tools built from the pinned commit.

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

if [ "$force" = no ] && [ -x "$dest/bin/yaYUL" ] && [ -x "$dest/bin/yaAGC" ] \
    && [ "$(cat "$stamp" 2>/dev/null)" = "$VIRTUALAGC_COMMIT" ]; then
    echo "yaYUL and yaAGC are up to date in $dest/bin"
    exit 0
fi

work=$(mktemp -d "${TMPDIR:-/tmp}/moonshot-agc-tools.XXXXXX")
trap 'rm -rf "$work"' EXIT

url="https://github.com/virtualagc/virtualagc/archive/$VIRTUALAGC_COMMIT.tar.gz"
echo "Downloading Virtual AGC $VIRTUALAGC_COMMIT"
curl -sSfL -o "$work/virtualagc.tar.gz" "$url"

if command -v sha256sum >/dev/null 2>&1; then
    actual=$(sha256sum "$work/virtualagc.tar.gz" | cut -d' ' -f1)
else
    actual=$(shasum -a 256 "$work/virtualagc.tar.gz" | cut -d' ' -f1)
fi
if [ "$actual" != "$VIRTUALAGC_SHA256" ]; then
    echo "Checksum mismatch for $url" >&2
    echo "  expected $VIRTUALAGC_SHA256" >&2
    echo "  got      $actual" >&2
    exit 1
fi

tar -xzf "$work/virtualagc.tar.gz" -C "$work"
src="$work/virtualagc-$VIRTUALAGC_COMMIT"

echo "Building yaYUL and yaAGC (log: $dest/build.log)"
mkdir -p "$dest/bin"
if ! make -C "$src" yaYUL yaAGC > "$dest/build.log" 2>&1; then
    tail -n 30 "$dest/build.log" >&2
    echo "Build failed; full log in $dest/build.log" >&2
    exit 1
fi

cp "$src/yaYUL/yaYUL" "$src/yaAGC/yaAGC" "$dest/bin/"
echo "$VIRTUALAGC_COMMIT" > "$stamp"
echo "Installed yaYUL and yaAGC into $dest/bin"
