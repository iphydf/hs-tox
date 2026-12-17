# Build the library and icons of the iOS app on an Apple silicon Mac.
# ios/build.sh makes the app from them.
{ simulator ? false }:
let
  hatter = import ./hatter.nix;
  inherit (hatter) sources pkgs;
  lib = import "${hatter.src}/nix/lib.nix" { inherit sources; };
  hatterSrc = import "${hatter.src}/nix/hatter-src.nix" { inherit sources; };
  crossDeps = import "${hatter.src}/nix/ios-deps.nix" {
    inherit sources hatterSrc;
    hpkgs = pkgs.lib.composeExtensions (import ../../../nix/packages.nix pkgs) (self: super: {
      direct-sqlite = import ./sqlcipher.nix { inherit pkgs; inherit (pkgs) openssl; link = true; } super.direct-sqlite;
      htox = with pkgs.haskell.lib; import ./version.nix pkgs [ ../ios hatter.src ]
        (disableLibraryProfiling (dontHaddock (dontCheck (self.callCabal2nix "htox" (hatter.app pkgs) { }))));
    });
    consumerCabal2Nix = import ./main.nix;
  };
  # The app links these static libraries. The Haskell packages build against the
  # shared ones.
  static = drv: drv.overrideAttrs { dontDisableStatic = true; };
  openssl = pkgs.openssl.override { static = true; };
  libopus = pkgs.libopus.overrideAttrs (old: {
    mesonFlags = old.mesonFlags ++ [ "-Ddefault_library=static" "-Dextra-programs=disabled" "-Dtests=disabled" ];
  });
  # By default, FFmpeg uses macOS frameworks that iOS doesn't have. Its tests
  # don't compile without the parts we leave out.
  ffmpeg = (pkgs.callPackage ./ffmpeg.nix { }).overrideAttrs (old: {
    configureFlags = old.configureFlags ++ [ "--disable-autodetect" ];
    doCheck = false;
  });
in
{
  inherit (pkgs) xcodegen;

  # Static library with everything but the UI, for iPhones or the simulator.
  library = lib.mkIOSLib {
    pname = "htox-ios";
    mainModule = ../app/Main.hs;
    inherit hatterSrc crossDeps simulator;
    # Needed for the Tox threads.
    threadedRts = true;
    extraArchives = [
      "${pkgs.callPackage ../../../nix/c-toxcore.nix { }}/lib/libtoxcore.a"
      "${pkgs.callPackage ../../../nix/lean-toxcore.nix { }}/lib/libtoxengine.a"
      "${static pkgs.libsodium}/lib/libsodium.a"
      "${static pkgs.libuv}/lib/libuv.a"
      "${openssl.out}/lib/libcrypto.a"
      "${ffmpeg.lib}/lib/libavcodec.a"
      "${ffmpeg.lib}/lib/libavutil.a"
      "${pkgs.libvpx.out}/lib/libvpx.a"
      "${libopus}/lib/libopus.a"
    ];
  };

  # Asset catalog with the app icon and the icons in the app.
  assets = pkgs.runCommand "htox-ios-assets" { nativeBuildInputs = [ pkgs.python3 pkgs.librsvg ]; } ''
    python3 ${../ios/assets.py} ${../platform/res/drawable} $out launcher.svg
    rsvg-convert -w 1024 -h 1024 launcher.svg -o $out/AppIcon.appiconset/icon.png
  '';
}
