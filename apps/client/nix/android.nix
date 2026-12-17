# The app's shared library for Android.
{ androidArch ? "aarch64" }:
let
  hatter = import ./hatter.nix;
  inherit (hatter) sources;
  lib = import "${hatter.src}/nix/lib.nix" { inherit sources androidArch; };
  hatterSrc = import "${hatter.src}/nix/hatter-src.nix" { inherit sources; };
  inherit (lib) androidPkgs;
  # Link into the app library because Android provides no libsodium.
  libsodium = androidPkgs.libsodium.overrideAttrs
    (old: {
      dontDisableStatic = true;
      configureFlags = (old.configureFlags or [ ]) ++ [ "--with-pic" ];
    });
  # Build call codecs statically. Nixpkgs configures libvpx for Linux and adds
  # -lpthread, but Android provides pthreads in libc. We disable the libvpx
  # executables because the Android target links them with -static.
  libvpx = androidPkgs.libvpx.overrideAttrs (old: {
    env = (old.env or { }) // { NIX_LDFLAGS = ""; };
    outputs = [ "out" "dev" ];
    postPatch = (old.postPatch or "") + ''
      sed -i 's/check_add_ldflags -static/true/' build/make/configure.sh
    '';
    configureFlags = map
      (f: {
        "--target=arm64-linux-gcc" = "--target=arm64-android-gcc";
        "--enable-shared" = "--disable-shared";
      }.${f} or f)
      old.configureFlags
    ++ [ "--disable-examples" "--disable-tools" "--disable-unit-tests" ];
  });
  libopus = androidPkgs.libopus.overrideAttrs (old: {
    mesonFlags = old.mesonFlags ++ [ "-Ddefault_library=static" "-Dextra-programs=disabled" "-Dtests=disabled" ];
  });
  ffmpeg = (androidPkgs.ffmpeg-headless.override {
    inherit libvpx;
    withHeadlessDeps = false;
    withSmallDeps = false;
    buildAvcodec = true;
    buildAvutil = true;
    withVpx = true;
    withStatic = true;
    withShared = false;
  }).overrideAttrs (old: {
    # Override Linux target.
    configureFlags = map (f: if f == "--target_os=linux" then "--target_os=android" else f) old.configureFlags
      ++ [ "--enable-pic" ];
  });
  # hs-tox's C backend: the toxcore all our Android apps use, static like the
  # others.
  c-toxcore = (import ../../../../c-toxcore/other/android { }).prefixes.${
    { aarch64 = "arm64-v8a"; armv7a = "armeabi-v7a"; }.${androidArch}
  };
  # For SQLCipher. We only use libcrypto, and kernel TLS doesn't build for
  # Android.
  openssl = (androidPkgs.openssl.override { static = true; }).overrideAttrs (old: {
    configureFlags = (old.configureFlags or [ ]) ++ [ "no-ktls" "no-tests" ];
  });
  crossDeps = import "${hatter.src}/nix/cross-deps.nix" {
    inherit sources androidArch hatterSrc;
    # Disable profiling to match Hatter and avoid requiring Hatter profiling
    # libraries.
    hpkgs = hatter.pkgs.lib.composeExtensions (import ./packages.nix hatter.pkgs)
      (self: super:
      let
        version = builtins.substring 0 8 (builtins.hashString "sha256" (toString [
          (hatter.app hatter.pkgs)
          ../platform
          hatter.src
          self.toxcore.drvPath
          self.toxsync.drvPath
          self.tox.drvPath
          self.toxav.drvPath
          self.toxcore-c.drvPath
          self.tox-c.drvPath
        ]));
      in {
        saltine = super.saltine.override { inherit libsodium; };
        direct-sqlite = import ./sqlcipher.nix { pkgs = hatter.pkgs; inherit openssl; } super.direct-sqlite;
        toxcore-c = super.toxcore-c.override { toxcore = c-toxcore; };
        toxav = super.toxav.override {
          libavcodec = ffmpeg;
          inherit ffmpeg;
          opus = libopus;
        };
        htox = with hatter.pkgs.haskell.lib; disableLibraryProfiling (dontCheck (overrideCabal
          (self.callCabal2nix "htox" (hatter.app hatter.pkgs) { })
          (old: {
            postPatch = (old.postPatch or "") + ''
              substituteInPlace src/HTox/Version.hs --replace-fail '"dev"' '"${version}"'
            '';
          })));
      });
    # Only Main.hs is built outside the package.
    consumerCabal2Nix = { mkDerivation, base, lib, htox, tox, tox-c }:
      mkDerivation {
        pname = "htox-main";
        version = "0.1.0";
        libraryHaskellDepends = [ base htox tox tox-c ];
        license = lib.licenses.gpl3Only;
      };
  };
in
lib.mkAndroidLib {
  inherit hatterSrc crossDeps;
  pname = "htox";
  mainModule = ../app/Main.hs;
  javaPackageName = "chat.tox.hstox";
  # Each bubble and avatar is a few native views, more than the fixed pool.
  dynamicNodePool = true;
  # Enable threaded RTS for Tox threads.
  threadedRts = true;
  # Run Haskell on four cores, so a render on the UI thread doesn't wait for
  # Tox or sync work. Each core gets the default 4MB nursery. A bigger one makes
  # minor GCs rarer but longer, because new sync events survive them. The
  # non-moving collector keeps major GCs short: copying a large sync store
  # stops all threads for about 100ms.
  # -T is for the debug screen's heap and GC numbers. No -hT: with a heap
  # profile, the non-moving collector stops all threads while it marks too.
  rtsOpts = "-N4 -qn2 --nonmoving-gc -T";
  extraLinkObjects = [
    "${c-toxcore}/lib/libtoxcore.a"
    "${libsodium}/lib/libsodium.a"
    "${openssl.out}/lib/libcrypto.a"
    "${ffmpeg.lib or ffmpeg}/lib/libavcodec.a"
    "${ffmpeg.lib or ffmpeg}/lib/libavutil.a"
    "${libvpx}/lib/libvpx.a"
    "${libopus}/lib/libopus.a"
    "-lmediandk"
  ];
  # Remove copied Hatter sources because we build against Hatter from the
  # package database.
  extraModuleCopy = ''
    rm -r Hatter.hs Hatter
  '';
}
