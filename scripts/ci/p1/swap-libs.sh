#!/bin/bash
# Puts the core libraries of an android-emu core artifact (android-core-arm64-v8a.tar.gz from build-core.sh) into an
# APK in place of its libsimplex.so and libsupport.so; the output is unsigned, for repack.sh.
# Usage: swap-libs.sh <in.apk> <core .tar.gz> <out.apk>
set -euo pipefail
in=$(realpath "$1"); core=$(realpath "$2"); out=$(realpath -m "$3")
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
mkdir -p "$tmp/core" "$tmp/x/lib/arm64-v8a"
tar -C "$tmp/core" -xzf "$core"
ls -l "$tmp/core"
cp "$in" "$out"
cp "$tmp/core/libsimplex.so" "$tmp/core/libsupport.so" "$tmp/x/lib/arm64-v8a/"
(cd "$tmp/x" && zip -X -q "$out" lib/arm64-v8a/libsimplex.so lib/arm64-v8a/libsupport.so)
unzip -l "$out" | grep 'lib/arm64-v8a/'
