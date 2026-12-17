#!/usr/bin/env bash
# Build the arm64 APK and sign it with KEYSTORE and KEYSTORE_PASS (defaulting
# to the Android debug key). We sign outside Nix so the key doesn't end up in
# the Nix store.
#
# Usage: nix/build-apk.sh OUT.apk
set -euo pipefail

out=$(realpath -m "$1")
here=$(cd "$(dirname "$0")" && pwd)
apk=$(nix-build --no-out-link "$here/apk.nix")
sdk=$(nix-build --no-out-link "$here/apk.nix" -A androidSdk)
jdk=$(nix-build --no-out-link "$here/apk.nix" -A jdk)
tools=$(ls -d "$sdk"/libexec/android-sdk/build-tools/* | sort -V | tail -1)
PATH="$jdk/bin:$PATH" "$tools/apksigner" -J-enable-native-access=ALL-UNNAMED sign \
  --ks "${KEYSTORE:-$HOME/.android/debug.keystore}" --ks-pass "pass:${KEYSTORE_PASS:-android}" \
  --out "$out" "$apk/htox.apk"
