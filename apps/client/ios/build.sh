#!/usr/bin/env bash
# Build hTox for iPhones and for the simulator, on an Apple silicon Mac with
# Xcode and Nix.
#
# Usage: ios/build.sh OUT [device|simulator]...
#
# This makes OUT/htox.ipa for iPhones and OUT/htox.app for the simulator, by
# default both. The IPA isn't signed. iPhones only install it after you sign it.
set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
hatter=$here/../../../../third_party/hatter
mkdir -p "$1"
out=$(cd "$1" && pwd)
shift
[ $# -gt 0 ] || set -- simulator device

# Keep going after an error to see all of them in one run.
parts() { nix-build --no-out-link --keep-going "$here/../nix/ios.nix" "$@"; }
xcodegen=$(parts -A xcodegen)
assets=$(parts -A assets)

# The simulator doesn't run extensions for pushes from a script. We test the code here.
xcrun swiftc -o "$out/push-test" "$here/PushExtension/Preview.swift" "$here/PushTest/main.swift"
"$out/push-test" "$here/../../../../hs-toxsync/test/conformance/preview.json"

for platform in "$@"; do
  case $platform in
    device) sdk=iphoneos simulator=false sign=NO ;;
    # An unsigned app can't use the Keychain.
    simulator) sdk=iphonesimulator simulator=true sign=YES ;;
    *) echo "unknown platform: $platform" >&2 && exit 1 ;;
  esac
  library=$(parts -A library --arg simulator "$simulator")

  # Copy the sources because Xcode writes next to the project.
  work=$out/$platform
  rm -rf "$work"
  mkdir -p "$work"
  cp -R "$hatter/ios/Hatter" "$hatter/ios/hatter.yml" \
    "$here/project.yml" "$here/hTox.entitlements" "$here/PushExtension" "$work/"
  cp -R "$assets" "$work/Assets.xcassets"
  chmod -R u+w "$work"
  ln -s "$library/lib" "$library/include" "$work/"
  "$xcodegen/bin/xcodegen" generate --spec "$work/project.yml"
  xcodebuild build -project "$work/hTox.xcodeproj" -scheme hTox -configuration Release \
    -sdk "$sdk" -derivedDataPath "$work/build" ARCHS=arm64 ONLY_ACTIVE_ARCH=NO \
    CODE_SIGN_IDENTITY=- CODE_SIGNING_ALLOWED=$sign -IDEBuildingContinueBuildingAfterErrors=YES
  app=$work/build/Build/Products/Release-$sdk/hTox.app

  # iPhones install an IPA, a zip of the app in Payload/.
  if [ "$platform" = device ]; then
    mkdir "$work/Payload"
    cp -R "$app" "$work/Payload/"
    rm -f "$out/htox.ipa"
    (cd "$work" && zip -qry "$out/htox.ipa" Payload)
  else
    rm -rf "$out/htox.app"
    cp -R "$app" "$out/htox.app"
  fi
done
