# Unsigned APK for arm64 phones.
let
  hatter = import ./hatter.nix;
  lib = import "${hatter.src}/nix/lib.nix" { inherit (hatter) sources; };
in
lib.mkApk {
  sharedLibs = [{ lib = import ./android.nix { }; abiDir = "arm64-v8a"; }];
  androidSrc = ../platform;
  baseJavaSrc = "${hatter.src}/android/java";
  # Signing is done outside Nix by nix/build-apk.sh.
  sign = false;
  apkName = "htox.apk";
  name = "htox-apk";
}
