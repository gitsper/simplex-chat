#!/usr/bin/env bash
# Builds GHC with position-independent static libraries and installs it into the directory $1,
# for scripts/desktop/build-lib-linux.sh to link one self-contained libsimplex.so on x86_64:
# the static libraries of GHC's x86_64 bindists are not position-independent, so they cannot go into a shared object.
# The installed ghc compiles everything with -fPIC, so it needs its own cabal store.
# Takes about 30 minutes on a GitHub runner; needs the build dependencies of GHC and a GHC >= 9.2 on PATH
# (Dockerfile.build has them except autoconf and automake).

set -euo pipefail
# GHC's build reads UTF-8 sources; the build image has no locale set.
export LANG=C.UTF-8 LC_ALL=C.UTF-8

GHC_VERSION=9.6.3
GHC_SRC_HASH=dfcde67b4aa550a0b8a1a9bb8105835dc999fad6397cce33d72fd55d21eb77f5

prefix=$(mkdir -p "$1" && cd "$1" && pwd)
build_dir=$(mktemp -d)
trap 'rm -rf "$build_dir"' EXIT
cd "$build_dir"

curl --proto '=https' --tlsv1.2 -sSfL -o ghc-src.tar.xz "https://downloads.haskell.org/~ghc/$GHC_VERSION/ghc-$GHC_VERSION-src.tar.xz"
echo "$GHC_SRC_HASH  ghc-src.tar.xz" | sha256sum -c -
tar -xJf ghc-src.tar.xz
cd "ghc-$GHC_VERSION"

# The no_dynamic_libs flavour transformer of GHC 9.6 keeps the dynamic RTS ways, and the build then fails
# registering the dynamic RTS; remove them like no_profiled_libs does with the profiled ones.
sed -i 's/^  flavour { libraryWays = prune \$ libraryWays flavour$/&, rtsWays = prune $ rtsWays flavour/' hadrian/src/Flavour.hs
grep -q 'libraryWays flavour, rtsWays = prune' hadrian/src/Flavour.hs
# Without libnuma, which the library would otherwise need on users' systems.
# CONF_CC_OPTS_STAGE1 also goes to the build of libffi, which GHC links into the RTS: position-independent too.
CONF_CC_OPTS_STAGE1=-fPIC ./configure --disable-numa
# Hadrian's dependencies go to a temporary cabal store, not to the one of the project.
printf '#!/bin/sh\nexec cabal --store-dir="%s/hadrian-store" "$@"\n' "$build_dir" > "$build_dir/cabal"
chmod +x "$build_dir/cabal"
# Only the ways the library uses: no profiling and no dynamic libraries; ghc itself is then linked statically
# and loads Template Haskell code with its own linker.
CABAL="$build_dir/cabal" hadrian/build -j --flavour=perf+no_profiled_libs+no_dynamic_ghc+no_dynamic_libs --docs=none binary-dist-dir \
    '*.*.ghc.hs.opts += -fPIC' '*.*.ghc.c.opts += -fPIC'

cd _build/bindist/ghc-$GHC_VERSION-*/
./configure --prefix="$prefix"
make install

# Code compiled with this ghc, the dependencies of the library included, is position-independent too.
wrapper=$(readlink -f "$prefix/bin/ghc")
sed -i 's/ -B"\$libdir" / -B"$libdir" -fPIC /' "$wrapper"
grep -q -- ' -fPIC ' "$wrapper"
"$prefix/bin/ghc" --info | grep -E '"(GHC Dynamic|RTS ways)"'
