#!/bin/bash
# (copy of scripts/ci/p3/size.sh from core/p3-size, plus pm path, the mapped core library and whether the app still runs)
# Installs each APK variant in the booted emulator (root adb) and records the installed code size after install,
# after a first start plus speed-profile compile (what background dexopt does), and after a full "speed" compile.
# Usage: size.sh <out dir> <label>=<apk> ...
set -uo pipefail
out=$1; shift; mkdir -p "$out"
pkg=chat.simplex.app
adb root > /dev/null; sleep 3; adb wait-for-device
adb shell getprop | grep -E 'ro.build.version.(sdk|release)\]|dalvik.vm.isa|pm.dexopt|native.bridge\]' | tee "$out/props.txt"

measure() { # label stage
  local dir
  dir=$(adb shell pm path $pkg | head -n 1 | tr -d '\r' | sed 's/^package://; s#/base.apk$##')
  {
    echo "== $1 $2 ($dir)"
    adb shell "cd $dir && du -k -a . | sort -k2"
    adb shell "du -k -s $dir" | sed "s#$dir#TOTAL#"
    adb shell dumpsys package $pkg | grep -A4 -E 'Dexopt state' | head -n 8
  } | tee -a "$out/sizes.txt"
}

for v in "$@"; do
  label=${v%%=*}; apk=${v#*=}
  adb uninstall $pkg > /dev/null 2>&1
  adb install -t "$apk" || { echo "== $label install failed" | tee -a "$out/sizes.txt"; continue; }
  measure "$label" install
  adb shell pm path $pkg | tee -a "$out/sizes.txt"
  adb shell am start -W -n $pkg/.MainActivity | tee -a "$out/sizes.txt" || true
  sleep 40
  pid=$(adb shell pidof $pkg | tr -d '\r')
  {
    echo "== $label running after 40 s: pid ${pid:-none}"
    [ -n "$pid" ] && adb shell "grep -E 'libsimplex|base.apk' /proc/$pid/maps | awk '{print \$2, \$6}' | sort | uniq -c | sort -rn | head -n 12"
  } | tee -a "$out/sizes.txt"
  adb shell am force-stop $pkg
  adb shell cmd package compile -m speed-profile -f $pkg
  measure "$label" speed-profile
  adb shell cmd package compile -m speed -f $pkg
  measure "$label" speed
done
adb uninstall $pkg > /dev/null 2>&1 || true
