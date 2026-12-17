# APK for arm64 phones.
let
  hatter = import ./hatter.nix;
  lib = import "${hatter.src}/nix/lib.nix" { inherit (hatter) sources; };
in
lib.mkApk {
  sharedLibs = [{ lib = import ./android.nix { }; abiDir = "arm64-v8a"; }];
  androidSrc = ../platform;
  baseJavaSrc = "${hatter.src}/android/java";
  # Reuse a fixed debug key to install new builds over older builds.
  keystore = ./debug.keystore;
  apkName = "htox.apk";
  name = "htox-apk";
}
