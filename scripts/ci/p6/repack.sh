#!/bin/bash
# (copy of scripts/ci/p2/repack.sh from core/p2-size, deflating at level 5 like build-android.sh)
# Repacks an APK with a chosen storage of native libs and dex, optionally flips extractNativeLibs, re-signs it.
# Usage: repack.sh <in.apk> <out.apk> <libs: deflate|store> <dex: deflate|store> <extractNativeLibs: keep|true|false> <keystore>
# res/ and resources.arsc stay stored, as in the release. Native libs are 16 KB page-aligned (zipalign -P 16).
set -euo pipefail
in=$(realpath "$1"); out=$(realpath -m "$2"); libs=$3; dex=$4; extract=$5; ks=$(realpath "$6")
here=$(dirname "$(realpath "$0")")
bt=$(find "${ANDROID_HOME:-$HOME/Android/Sdk}/build-tools" -maxdepth 1 -mindepth 1 -type d | sort -V | tail -n 1)
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
mkdir "$tmp/x"; (cd "$tmp/x" && unzip -q "$in" && rm -rf META-INF/*.SF META-INF/*.RSA META-INF/*.EC META-INF/*.DSA META-INF/MANIFEST.MF)
[ "$extract" = keep ] || python3 -I "$here/manifest-flag.py" "$tmp/x/AndroidManifest.xml" "$extract"
(
  cd "$tmp/x"
  find . -type f ! -path './res/*' ! -name resources.arsc ! -path './lib/*' ! -name '*.dex' -printf '%P\n' | sort | zip -X -q -5 -@ "$tmp/u.apk"
  find res resources.arsc -type f | sort | zip -X -q -0 -@ "$tmp/u.apk"
  find lib -type f | sort | zip -X -q $([ "$libs" = store ] && echo -0 || echo -5) -@ "$tmp/u.apk"
  find . -maxdepth 1 -name '*.dex' -printf '%P\n' | sort | zip -X -q $([ "$dex" = store ] && echo -0 || echo -5) -@ "$tmp/u.apk"
)
"$bt/zipalign" -P 16 -f 4 "$tmp/u.apk" "$tmp/a.apk"
"$bt/apksigner" sign --ks "$ks" --ks-pass pass:p6size --key-pass pass:p6size --out "$out" "$tmp/a.apk"
rm -f "$out.idsig"
ls -l "$out"
