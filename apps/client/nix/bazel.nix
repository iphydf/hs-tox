# The compilers and libraries of the Android app in the form that the rules of
# Bazel expect.
let
  app = import ./android.nix { };
  inherit (app) androidPkgs haskellPackages;
  inherit (haskellPackages.ghc) targetPrefix version;
  pkgs = androidPkgs.buildPackages;
  inherit (pkgs.lib) getDev getLib;
  # These have the same names as in //third_party/haskell.
  ghc = haskellPackages.ghcWithPackages (p: with p; [
    MonadRandom
    QuickCheck
    aeson
    base16-bytestring
    base64-bytestring
    casing
    clock
    cryptohash-sha1
    cryptohash-sha256
    data-binary-ieee754
    data-fix
    hashable
    lens-family
    monad-validate
    network
    prettyprinter
    qrcode-core
    quickcheck-instances
    random
    saltine
    scientific
    split
    sqlite-simple
    transformers-compat
    unordered-containers
    unwitch
    uuid-types
    vector
  ]);
in
{
  # Bazel calls clang with -no-canonical-prefixes. Then clang doesn't find its own
  # headers. The wrapper has no strip, which is another name for objcopy. Our
  # .bazelrc turns on newer warnings than this clang knows. It also uses Zig's
  # names for processors. Android's headers don't look at _XOPEN_SOURCE.
  cc = androidPkgs.stdenv.cc.override (old: {
    extraBuildCommands = (old.extraBuildCommands or "") + ''
      resources=$($out/bin/${targetPrefix}cc -print-resource-dir)
      echo "-resource-dir=$resources -Wno-unknown-warning-option -Wno-unused-macros" >> $out/nix-support/cc-cflags
      ln -s $(readlink -f $out/bin/${targetPrefix}objcopy) $out/bin/${targetPrefix}strip
      echo 'params=("''${params[@]/#-march=generic/-march=armv8-a}")' >> $out/nix-support/cc-wrapper-hook
    '';
  });
  # The rules look for tools without the prefix of the target. A cross compiler has
  # no runghc and no hpc. We only need them for Setup.hs and coverage.
  ghc = pkgs.runCommand "ghc-android-${version}" { } ''
    mkdir -p $out/bin $out/lib
    for tool in ${ghc}/bin/${targetPrefix}*; do
      ln -s "$tool" "$out/bin/''${tool##*/${targetPrefix}}"
    done
    for tool in runghc hpc; do
      ln -sf ${pkgs.coreutils}/bin/false $out/bin/$tool
    done
    ln -s ${ghc}/lib/${targetPrefix}ghc-${version} $out/lib/ghc-${version}
  '';
  # The Android tools and shared libraries for the APK.
  apk = pkgs.runCommand "android-apk-tools" { } ''
    mkdir -p $out/bin $out/lib
    ln -s ${app.androidSdk}/libexec/android-sdk $out/sdk
    ln -s ${app.androidLibs} $out/libraries
    ln -s ${pkgs.jdk17_headless}/bin/{java,javac} ${pkgs.stdenv.cc.bintools}/bin/readelf \
      ${pkgs.gawk}/bin/gawk ${pkgs.unzip}/bin/unzip ${pkgs.zip}/bin/zip $out/bin
    ln -s ${app.androidGmp}/lib/libgmp.so ${app.androidLibffi}/lib/libffi.so $out/lib
  '';
  # We compile the engine itself with Bazel.
  lean = app.lean-toxcore.runtime;
  libs = pkgs.buildEnv {
    name = "android-libs";
    paths = pkgs.lib.concatMap (lib: [ (getLib lib) (getDev lib) ]) app.libs;
    pathsToLink = [ "/include" "/lib" ];
  };
}
